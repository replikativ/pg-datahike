(ns datahike.pg.sql
  "SQL → Datahike Datalog translator.

   Parses SQL strings using JSqlParser and translates the AST into Datahike
   Datalog queries that can be executed by `datahike.api/q`.

   The core mapping: attribute namespace prefixes become virtual table names.
     :person/name  → table 'person', column 'name'
     :person/age   → table 'person', column 'age'

   Main entry points:
     (parse-sql sql schema)  → {:type :select :query {...} :args [...]}
                              | {:type :insert :tx-data [...]}
                              | {:type :system :result QueryResult}
                              | {:type :error :message str}"
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [datahike.api :as d]
            [datahike.query :as dq]
            [datahike.db.interface :as dbi]
            [datahike.pg.arrays :as pg-arr]
            [datahike.pg.bits :as pg-bits]
            [datahike.pg.catalog.basis :as catalog-basis]
            [datahike.pg.catalog.objects :as catalog-objects]
            [datahike.pg.catalog.regoid :as regoid]
            [datahike.pg.constraints.row :as row-constraints]
            [datahike.pg.datetime.in :as datetime-in]
            [datahike.pg.errors :as errors]
            [datahike.pg.sql.cast :as sql-cast]
            [datahike.pg.sql.classify :as cls]
            [datahike.pg.sql.copy :as copy]
            [datahike.pg.sql.database :as database]
            [datahike.pg.sql.types :as user-types]
            [datahike.pg.sql.rewrite :as rw]
            [datahike.pg.sql.assignment-rewrite :as assignment-rewrite]
            [datahike.pg.sql.assignment-target :as assignment-target]
            [datahike.pg.schema :as pgs]
            [datahike.pg.sql.catalog :as catalog]
            [datahike.pg.sql.catalog-read :as catalog-read]
            [datahike.pg.sql.ctx :as ctx]
            [datahike.pg.sql.ddl :as ddl]
            [datahike.pg.sql.expr :as expr]
            [datahike.pg.sql.index-predicate :as index-predicate]
            [datahike.pg.sql.grouping-validation :as grouping-validation]
            [datahike.pg.jsonb]
            [datahike.pg.sql.oid-infer :as oid]
            [datahike.pg.sql.params :as params]
            [datahike.pg.sql.stmt :as stmt]
            [datahike.pg.sql.anchor-binding :as anchor]
            [datahike.pg.sql.template :as template]
            [datahike.pg.sql.virtual-db :as virtual-db]
            [datahike.pg.types :as types])
  (:import [net.sf.jsqlparser.parser CCJSqlParserUtil]
           [net.sf.jsqlparser.statement.select
            PlainSelect SelectItem AllColumns Join OrderByElement
            ParenthesedSelect SetOperationList TableStatement Values
            UnionOp IntersectOp ExceptOp]
           [net.sf.jsqlparser.schema Column Table]
           [net.sf.jsqlparser.expression.operators.relational
            ParenthesedExpressionList]
           [net.sf.jsqlparser.expression
            BooleanValue Function LongValue DoubleValue StringValue NullValue
            SignedExpression
            CaseExpression CastExpression ArrayConstructor]
           [net.sf.jsqlparser.statement.create.table CreateTable ColumnDefinition Index$ColumnParams]
           [net.sf.jsqlparser.statement.create.view CreateView]
           [net.sf.jsqlparser.statement.insert Insert]
           [net.sf.jsqlparser.statement.update Update]
           [net.sf.jsqlparser.statement.delete Delete]
           [net.sf.jsqlparser.statement.drop Drop]
           [net.sf.jsqlparser.statement.alter
            Alter AlterExpression AlterExpression$ColumnDataType
            AlterExpression$ColumnSetDefault AlterExpression$ColumnDropDefault]
           [net.sf.jsqlparser.statement ExplainStatement SavepointStatement RollbackStatement Commit]
           [net.sf.jsqlparser.statement.create.index CreateIndex]))

(set! *warn-on-reflection* true)

(declare parse-sql ^:dynamic *parse-cache* ^:dynamic *ast-cache*)
(def ^:private unquote-ident params/unquote-ident)

(def ^:private view-name-attr :datahike.pg/view-name)
(def ^:private view-definition-attr :datahike.pg/view-definition)
(def ^:private view-columns-attr :datahike.pg/view-columns)

(defn- alter-column-nullability [^AlterExpression expression]
  (when-let [^AlterExpression$ColumnDataType column (first (.getColDataTypeList expression))]
    (let [data-type (.getColDataType column)
          specs (mapv (comp str/upper-case str) (.getColumnSpecs column))
          tokens (if data-type (into [(str/upper-case (str data-type))] specs) specs)
          operation ({["SET" "NOT" "NULL"] :set-not-null
                      ["DROP" "NOT" "NULL"] :drop-not-null} tokens)]
      (when operation
        {:op operation :name (unquote-ident (.getColumnName column))}))))

(defn- alter-added-column [column]
  (let [^ColumnDefinition definition
        (if (instance? ColumnDefinition column)
          column
          (let [^AlterExpression$ColumnDataType data column]
            (ColumnDefinition. (.getColumnName data) (.getColDataType data)
                               (.getColumnSpecs data))))]
    {:name (unquote-ident (.getColumnName definition))
     ;; Keep quoted type names distinct from built-ins.
     :type (str (.getColDataType definition))
     :primary-key? (ddl/column-is-primary-key? definition)
     :unique? (ddl/column-is-unique? definition)
     :not-null? (ddl/column-is-not-null? definition)
     :default (ddl/column-default-spec definition)}))

(defn- alter-column-default [^AlterExpression expression]
  (if-let [^AlterExpression$ColumnSetDefault set-default
           (first (.getColumnSetDefaultList expression))]
    (let [definition (doto (ColumnDefinition.)
                       (.setColumnSpecs ["DEFAULT" (.getDefaultValue set-default)]))]
      {:op :alter-default
       :name (unquote-ident (.getColumnName set-default))
       :default (ddl/column-default-spec definition)})
    (when-let [^AlterExpression$ColumnDropDefault drop-default
               (first (.getColumnDropDefaultList expression))]
      {:op :alter-default :name (unquote-ident (.getColumnName drop-default))})))

(defn- alter-column-type [^AlterExpression expression using-expressions]
  (when-let [^AlterExpression$ColumnDataType column (first (.getColDataTypeList expression))]
    (when (and (.getColDataType column) (re-find #"(?i)\sTYPE\s" (str expression)))
      (let [name (unquote-ident (.getColumnName column))]
        {:op :alter-type
         :name name
         :type (str (.getColDataType column))
         :using (get using-expressions name)}))))

(defn- create-index-options
  "Normalize JSqlParser's `WITH (...)` tail into a keyword map.  PostgreSQL's
   HNSW knobs are integer-valued today; retaining non-integers as strings
   keeps this parser forward-compatible without guessing their types."
  [^CreateIndex ci]
  (let [tail (mapv str (or (.getTailParameters ci) []))
        body (when (= "WITH" (some-> (first tail) str/upper-case))
               (second tail))]
    (if-let [[_ content] (and body (re-matches #"\s*\((.*)\)\s*" body))]
      (into {}
            (map (fn [part]
                   (let [[k v] (map str/trim (str/split part #"=" 2))]
                     [(keyword (str/lower-case k))
                      (if (re-matches #"[+-]?\d+" v)
                        (Long/parseLong v)
                        v)])))
            (remove str/blank? (str/split content #",")))
      {})))

(defn- cast-expression-typmod [^CastExpression cast]
  (let [type-str (str (.getColDataType cast))
        base (-> type-str
                 (str/replace #"\s*\([^)]*\)" "")
                 str/trim str/lower-case)]
    (cond
      (= "numeric" base)
      (when-let [[precision scale] (sql-cast/numeric-typmod type-str)]
        (types/encode-numeric-typmod precision scale))

      (contains? #{"char" "character" "bpchar"
                   "varchar" "character varying"} base)
      (when-let [[_ n] (re-find #"\(\s*(\d+)\s*\)" type-str)]
        (+ 4 (Long/parseLong n)))

      :else nil)))

(defn- registered-column-typmod [db table-name column-name]
  (when db
    (ffirst
     (d/q '{:find [?typmod]
            :in [$ ?table-name ?column-name]
            :where [[?relation :datahike.pg.object/class-oid 1259]
                    [?relation :datahike.pg.object/name ?table-name]
                    [?column :datahike.pg.column/relation ?relation]
                    [?column :datahike.pg.column/name ?column-name]
                    [?column :datahike.pg.column/dropped? false]
                    [(get-else $ ?column :datahike.pg.column/typmod -1) ?typmod]]}
          db table-name column-name))))

(defn- source-column-typmod [db table-name column-name]
  (long (or (registered-column-typmod db table-name column-name)
            (params/pg-typmod-of-attr db (keyword table-name column-name))
            -1)))

(defn- view-select-typmods [^PlainSelect select db output-aliases]
  (let [from (.getFromItem select)
        ^Table from-table (when (instance? Table from) from)
        table-name (some-> from-table .getName unquote-ident)
        table-alias (some-> from-table .getAlias .getName unquote-ident)
        select-items (.getSelectItems select)
        star? (some (fn [^SelectItem item]
                      (instance? AllColumns (.getExpression item)))
                    select-items)
        item-typmods
        (mapv (fn [^SelectItem item]
                (let [expression (.getExpression item)]
                  (cond
                    (instance? CastExpression expression)
                    (or (cast-expression-typmod ^CastExpression expression) -1)

                    (and table-name (instance? Column expression))
                    (let [^Column column expression
                          qualifier (some-> (.getTable column) .getName unquote-ident)
                          source-table (if (or (nil? qualifier)
                                               (= qualifier table-alias)
                                               (= qualifier table-name))
                                         table-name qualifier)]
                      (long (or (params/pg-typmod-of-attr
                                 db (keyword source-table
                                             (unquote-ident (.getColumnName column))))
                                (registered-column-typmod
                                 db source-table
                                 (unquote-ident (.getColumnName column)))
                                -1)))

                    :else -1)))
              select-items)]
    (if star?
      ;; A star expands after parsing, so there is one SelectItem but several
      ;; validated output columns (including the one-column case, where counts
      ;; happen to match). For the common single-source form, recover
      ;; each modifier from the durable source descriptor. Unknown/joined
      ;; outputs stay at PostgreSQL's ordinary -1 modifier.
      (if table-name
        (mapv #(source-column-typmod db table-name %) output-aliases)
        (vec (repeat (count output-aliases) -1)))
      item-typmods)))

(defn- unwrap-view-select [select]
  (loop [body select]
    (if (instance? ParenthesedSelect body)
      (let [inner (.getSelect ^ParenthesedSelect body)]
        ;; Keep query modifiers such as a LIMIT outside the parentheses
        ;; attached to their own query level.
        (if (= (str body) (str "(" inner ")"))
          (recur inner)
          body))
      body)))

(defn- translate-create-view [^CreateView cv schema db]
  (let [^Table view (.getView cv)
        view-name (unquote-ident (if (= "public" (unquote-ident (.getSchemaName view)))
                                   (.getName view)
                                   (str view)))
        existing-eid (ffirst
                      (d/q '{:find [?e]
                             :in [$ ?name-attr ?view-name]
                             :where [[?e ?name-attr ?view-name]]}
                           db view-name-attr view-name))
        table-exists? (or (contains? schema (pgs/row-marker-attr view-name))
                          (some #(and (keyword? %)
                                      (= view-name (namespace %)))
                                (keys schema)))
        replace? (.isOrReplace cv)
        if-not-exists? (.isIfNotExists cv)
        select (unwrap-view-select (.getSelect cv))]
    (when (seq (.getColumnNames cv))
      (throw (errors/pg-error :feature-not-supported
                              {:feature "CREATE VIEW column name lists"})))
    (when (and table-exists? (not existing-eid))
      (throw (if replace?
               (ex-info (str "\"" view-name "\" is not a view")
                        {:error :wrong-object-type :sqlstate "42809"})
               (ex-info (str "relation \"" view-name "\" already exists")
                        {:error :duplicate-table :table view-name
                         :sqlstate "42P07"}))))
    (when (and existing-eid (not replace?) (not if-not-exists?))
      (throw (ex-info (str "relation \"" view-name "\" already exists")
                      {:error :duplicate-table :table view-name :sqlstate "42P07"})))
    (when-not (instance? PlainSelect select)
      (throw (errors/pg-error :feature-not-supported
                              {:feature "CREATE VIEW with a non-plain SELECT"})))
    ;; Validate now; execute the stored definition against the then-current
    ;; snapshot whenever the view is read.
    (let [^net.sf.jsqlparser.statement.select.Select owned-statement
          (CCJSqlParserUtil/parse (str select))
          ^PlainSelect owned-select (.getPlainSelect owned-statement)
          validated (binding [stmt/*freeze-view-stars?* true
                              *ast-cache* nil
                              *parse-cache* nil]
                      (stmt/translate-select owned-select schema db))
          aliases (:find-aliases validated)
          typmods (view-select-typmods owned-select db aliases)
          definition (str owned-select)
          existing-view (when (and replace? existing-eid) (d/entity db existing-eid))
          existing-definition (get existing-view view-definition-attr)
          existing-columns (some-> (get existing-view view-columns-attr) edn/read-string)
          existing-expression-oids
          (delay (when existing-definition
                   (if (= definition existing-definition)
                     (:select-item-oids validated)
                     (binding [params/*analysis-only?* true]
                       (:select-item-oids (parse-sql existing-definition schema db))))))
          columns (mapv (fn [index name oid typmod]
                          (let [existing (nth existing-columns index nil)
                                enum-as-text? (and (= name (:name existing))
                                                   (= types/oid-text (:oid existing))
                                                   (pgs/enum-name-for-oid db oid)
                                                   (= oid (nth @existing-expression-oids index nil)))]
                            {:name name
                             :oid (long (if enum-as-text? types/oid-text (or oid types/oid-text)))
                             :typmod typmod}))
                        (range) aliases (:select-item-oids validated) typmods)
          duplicate-name (some (fn [[name n]] (when (> n 1) name))
                               (frequencies aliases))]
      (when duplicate-name
        (throw (ex-info (str "column \"" duplicate-name
                             "\" specified more than once")
                        {:error :duplicate-column :sqlstate "42701"
                         :column duplicate-name})))
      (if (and existing-eid if-not-exists? (not replace?))
        {:type :ddl-create-view :noop? true :view-name view-name :tx-data []}
        {:type :ddl-create-view
         :view-name view-name
         :replace? replace?
         :columns columns
         :tx-data (cond-> []
                    (not (contains? schema view-name-attr))
                    (conj {:db/ident view-name-attr
                           :db/valueType :db.type/string
                           :db/cardinality :db.cardinality/one
                           :db/unique :db.unique/identity})
                    (not (contains? schema view-definition-attr))
                    (conj {:db/ident view-definition-attr
                           :db/valueType :db.type/string
                           :db/cardinality :db.cardinality/one})
                    (not (contains? schema view-columns-attr))
                    (conj {:db/ident view-columns-attr
                           :db/valueType :db.type/string
                           :db/cardinality :db.cardinality/one})
                    true
                    (conj {:db/id (or existing-eid (str (gensym "view-")))
                           view-name-attr view-name
                           view-definition-attr definition
                           view-columns-attr (pr-str columns)}))}))))

;; Statement-level translation lives in datahike.pg.sql.stmt; parse-sql
;; dispatches to it through these private aliases.
(def ^:private translate-select    stmt/translate-select)
(def ^:private translate-insert    stmt/translate-insert)
(def ^:private translate-update    stmt/translate-update)
(def ^:private translate-delete    stmt/translate-delete)
(def ^:private select-item-alias   stmt/select-item-alias)

;; ============================================================================
;; Forward declarations
;; ============================================================================

(def ^:private catalog-cache-max-entries
  "Soft bound on the global catalog cache. A long-running server that
   sees many DDLs would otherwise accumulate stale enriched-db values
   indefinitely. LRU-evict oldest entries past this threshold."
  256)

(def ^:private global-catalog-cache
  "Server-wide cache: `{[schema-content-hash sorted-catalog-names] →
   enriched-db}`. Shared across every connection — Odoo's ~5000-row
   information_schema.columns now only builds once per user schema,
   not once per new connection.

   Bounded LRU: a synchronized LinkedHashMap with access-order so the
   least-recently-hit entry gets evicted when size > max. Content
   hash, not identity: two Datahike DBs with the same user schema
   (different in-memory IDs but same ident/type/card/unique shape)
   share the cache entry. Schema evolution via DDL changes the hash
   and naturally invalidates."
  (java.util.Collections/synchronizedMap
   (proxy [java.util.LinkedHashMap] [16 0.75 true]
     (removeEldestEntry [_]
       (> (.size ^java.util.LinkedHashMap this)
          catalog-cache-max-entries)))))

(def ^:dynamic *catalog-cache*
  "Tests can rebind this to an isolated `java.util.Map` to keep their
   data from polluting the global cache (or vice versa). Nil disables
   caching entirely. Defaults to the server-wide cache."
  global-catalog-cache)

(defn invalidate-catalog-cache!
  "Clear cached catalog schema fragments. Rows and enriched database snapshots
   are not cached: catalog extensions may read arbitrary current user data."
  []
  (.clear ^java.util.Map global-catalog-cache))

(defn- cache-get [^java.util.Map cache k]
  (when cache (.get cache k)))

(defn- cache-put! [^java.util.Map cache k v]
  (when cache (.put cache k v))
  v)

(defn translation-context
  "What a translation depends on besides its SQL, schema and catalog: the
   declared parameter types, the session's temp tables, whether the SQL is
   nested in a statement (see params/*nested-parse?*), search_path,
   DateStyle, TimeZone and the database. The cache is server-wide and its keys
   compare by value, so two databases built by the same DDL have equal
   schemas and an equal catalog basis; without the name they would share
   a plan.

   DateStyle belongs here because it is read at TRANSLATE time: a
   literal date is decoded and folded while translating, so
   `'8/10/2017'::date` is a different value under MDY and under DMY.
   Without it in the key the first execution's answer was served to the
   second, and `SET datestyle TO dmy` appeared to do nothing under any
   driver using the extended protocol -- psql's simple queries happened
   to miss the cache and looked correct."
  []
  [params/*declared-param-oids* params/*temp-table-map* params/*session-relations* params/*nested-parse?*
   ctx/*physical-table-names?* catalog-read/*execution-inputs?*
   params/*analysis-only?*
   (when params/*session-state*
     (select-keys @params/*session-state*
                  ;; TimeZone for the same reason as DateStyle: a
                  ;; timestamptz literal with no offset is interpreted
                  ;; in the session zone and FOLDED while translating,
                  ;; so without it in the key the first execution's
                  ;; value is served to a session in another zone.
                  [:search-path :db-name :date-style :time-zone]))])

(defn- translation-cache-key [sql schema db]
  ;; Keep exact values, not their hashes: native catalog transactions do not
  ;; necessarily change Datahike's schema object or the server's DDL token.
  ;; Access paths over a current DB may be invalid on filtered or temporal views.
  (into [::translation sql schema (class db) (catalog-basis/capture db)] (translation-context)))

(defn enrich-db-with-catalogs
  "Materialise the given catalog tables' schema + data on top of `db`,
   returning the enriched db (its `:schema` carries the catalog attrs).
   Returns `db` unchanged when `catalog-names` is empty.

   Only catalog schema fragments are cached. Catalog rows are derived from
   this exact input DB and materialized on top of it on every call. Thus a
   catalog join cannot accidentally inherit another call's user rows.
   `schema` is `db`'s user schema."
  [db schema catalog-names]
  (if (empty? catalog-names)
    db
    (let [existing (dbi/-schema db)
          ;; Skip catalogs already materialised on `db` (its row-marker attr
          ;; is present). Re-asserting a catalog's schema would fail — datahike
          ;; rejects "updating" an existing schema attr's custom metadata
          ;; (e.g. :pg/type on :pg_type/typtype) — and re-asserting its data
          ;; would duplicate rows. This makes nested enrichment idempotent:
          ;; a derived table / correlated subquery over pg_* runs against a db
          ;; whose outer scope already enriched the same catalogs.
          sorted-names (sort (remove #(contains? existing (pgs/row-marker-attr %))
                                     catalog-names))
          cache *catalog-cache*]
      (cond
        (empty? sorted-names) db
        :else
        (let [;; Include the actual registered schema fragments, so replacing
              ;; an extension does not depend on a global invalidation race.
              fragments (mapv catalog/catalog-schema-for sorted-names)
              cache-key [sorted-names fragments]
              combined-schema (or (cache-get cache cache-key)
                                  (cache-put! cache cache-key (vec (mapcat identity fragments))))
              combined-data (vec (mapcat #(catalog/catalog-data-for % schema db)
                                         sorted-names))
              spec-db (virtual-db/with-data db combined-schema)]
          (if (seq combined-data) (virtual-db/with-data spec-db combined-data) spec-db))))))

;; ============================================================================
;; parse-sql result cache
;; ============================================================================
;;
;; JSqlParser AST is the dominant per-row cost in parse-sql (~0.86 ms /
;; ~73% of total). Per-row pg-datahike translation adds another ~0.3 ms.
;; A workload that re-runs identical SQL — pgjdbc unnamed prepared
;; statements (default `prepareThreshold=5`), repeated `INSERT INTO log
;; VALUES (?)` calls, ORM-generated SELECT-by-id — pays this cost on
;; every Parse message.
;;
;; Translation keys contain exact schema/catalog inputs and parameter/session
;; bindings. Native metadata writes are visible without server invalidation.
;;
;; We do NOT cache results that depend on transient state:
;;   - :type :system            (current_user, now(), session GUCs)
;;   - :type :error             (transient parse failures shouldn't pin)
;;   - :enriched-db tagged maps (catalog data depends on db rows, not
;;                               just schema)
;;   - bound-param substitution (callers Bind via resolve-param-refs
;;                               on the cached map; we cache the
;;                               un-substituted shape)

(def ^:private parse-cache-max-entries
  "Soft bound on the parse-sql result cache. 4k entries comfortably
   covers Odoo / Metabase shapes (≈ a few hundred unique queries per
   schema) plus headroom for ORM-generated INSERT/UPDATE shapes."
  4096)

(def ^:private global-parse-cache
  (java.util.Collections/synchronizedMap
   (proxy [java.util.LinkedHashMap] [16 0.75 true]
     (removeEldestEntry [_]
       (> (.size ^java.util.LinkedHashMap this)
          parse-cache-max-entries)))))

(def ^:dynamic *parse-cache*
  "Server-wide cache for parse-sql results. Tests can rebind to an
   isolated map; nil disables caching entirely."
  global-parse-cache)

(defn catalog-basis-of
  "The exact catalog/schema comparison value of `db`, as the parse cache's
   own key takes it: what a cached translation is valid for."
  [db]
  (catalog-basis/capture db))

(defn cached-result
  "The value of (f), kept in the parse-sql result cache under `k`, with
   the same LRU bound and the same clearing on DDL. `k` must hold
   everything the value depends on. A result of :type :error, or one
   that reads a session value, is not kept."
  [k f]
  (let [cache *parse-cache*]
    (if-some [hit (cache-get cache k)]
      hit
      (let [v (f)]
        (if (or (= :error (:type v)) (:session-dependent? v))
          v
          (cache-put! cache k v))))))

(defn invalidate-parse-cache!
  "Clear the server-wide parse-sql result cache. Called from every DDL
   exec branch (via server/invalidate-schema-cache!). Exact cache keys also
   detect native catalog changes. The AST cache is untouched: JSqlParser
   output depends only on SQL text."
  []
  (.clear ^java.util.Map global-parse-cache))

;; ----------------------------------------------------------------------------
;; JSqlParser AST cache
;;
;; JSqlParser is the dominant per-call cost in parse-sql (~73%).
;; Templated SQL strings are stable across rows of the same INSERT
;; shape, so caching the AST turns every-row-but-the-first into a
;; sub-µs lookup. Translation (~0.3 ms / call) still runs per call,
;; which lets us bind `*bound-params*` to per-row literals and reach
;; the inline-resolution branch in `expr/extract-value` — that's
;; what makes the lexical-template fast path correct (translate-insert
;; never hides ParamRefs from `substitute-params`: every `:db.fn/call`
;; it emits takes its row maps as ARGS, not closure captures).
;;
;; Thread-safety: JSqlParser AST is read-only after parse for the
;; usages we have (all `.getXxx` / instance-of branches, no setters).
;; Concurrent translation against the same cached AST is safe.

(def ^:private ast-cache-max-entries 4096)

(def ^:private max-cacheable-sql-length
  "Statements longer than this are parsed but never cached. The parse
   and AST caches key on the (templated) SQL string and are bounded by
   ENTRY count, not bytes — a bulk `INSERT … VALUES (…)×5000` templates
   to a multi-MB string that would sit in the LRU as key + JSqlParser
   AST + parsed tx-data. 4096 such entries is a multi-GB heap. Bulk
   statements are exactly the ones that don't repeat verbatim, so
   skipping them costs ~nothing; the ORM/driver shapes the caches exist
   for are a few KB at most."
  65536)

(defn- cacheable-sql-size? [^String sql]
  (<= (.length sql) (int max-cacheable-sql-length)))

(def ^:private global-ast-cache
  (java.util.Collections/synchronizedMap
   (proxy [java.util.LinkedHashMap] [16 0.75 true]
     (removeEldestEntry [_]
       (> (.size ^java.util.LinkedHashMap this) ast-cache-max-entries)))))

(def ^:dynamic *ast-cache*
  "Server-wide JSqlParser AST cache, keyed on the preprocessed SQL
   string. Tests can rebind to an isolated map; nil disables caching."
  global-ast-cache)

(defn- ast-parse
  "JSqlParser parse with the result memoised in `*ast-cache*` keyed on
   the preprocessed SQL. Falls through to a direct parse when caching
   is disabled."
  [^String preprocessed]
  (if-let [cache (when (cacheable-sql-size? preprocessed) *ast-cache*)]
    (or (.get ^java.util.Map cache preprocessed)
        (let [ast (CCJSqlParserUtil/parse preprocessed)]
          (.put ^java.util.Map cache preprocessed ast)
          ast))
    (CCJSqlParserUtil/parse preprocessed)))

(defn- cacheable-parse?
  "True if this parse result can safely live in the cross-call cache.
   Excludes statements that read a session value (their translation
   closes over the session it was translated for -- see
   params/*session-dependent?*), session-dependent system queries,
   transient errors,
   results enriched against db rows, and parsed maps that carry
   mutable per-call state.

   The `:row-refs` exclusion in particular guards against the ON
   CONFLICT path: translate-insert allocates an atom there and the
   `:db.fn/call` closure appends per-row tempids/eids into it.
   Caching that atom and returning it on a subsequent identical SQL
   would leak prior-call state into the new tx-data — d/transact
   would see the accumulated entries from the previous run."
  [parsed]
  (and parsed
       (not (#{:system :error} (:type parsed)))
       (not (:enriched-db parsed))
       (not (:execution-materialization? parsed))
       (not (:session-dependent? parsed))
       ;; Materialised from a parameterised body: the relation in this
       ;; plan is EMPTY, because the body ran before Bind. Caching it
       ;; would hand the empty relation to every later execution.
       (not (:materialisation-params? parsed))
       (not (contains? parsed :row-refs))))

;; ============================================================================
;; Table alias tracking
;; ============================================================================

;; ============================================================================
;; Main entry point
;; ============================================================================

(defn- preprocess-sql
  "Preprocess SQL to handle constructs that JSqlParser can't parse.

   All rewrites are token-driven (`datahike.pg.sql.rewrite`) — a keyword
   the rule matches inside a string literal or comment is invisible to
   the matcher because those are `:string` / `:comment` tokens, not
   `:ident`s.

   Rules in `rw/default-rules`:
     - inline REFERENCES stripping + unsupported-action 0A000
     - CREATE [UNIQUE] INDEX ON … name injection
     - SELECT FROM … projection injection
     - reserved-keyword aliases (`AS select` → `AS \"select\"`)
     - COLLATE strip (qualified + bare)
     - OPERATOR(qual.op) → bare op
     - parser-only leading column for primary-key-only table bodies
     - ALTER TABLE … TYPE … USING half stripping
     - reserved column name (INDEX/KEY varchar) quoting
     - negative NUMERIC/DECIMAL scale packing for JSqlParser
     - integer literals wider than int8 routed through exact NUMERIC parsing

   ::regnamespace / ::regclass casts are handled in
   expr/translate-cast-expr, no preprocessing needed."
  [^String sql]
  (rw/rewrite sql rw/default-rules))

(defn prepared-parser-source
  "Internal normalized source for detached prepared-statement analysis."
  [sql]
  (preprocess-sql (or (cls/insert-system-override sql) sql)))

(defn- explain-prefix
  "Extract PostgreSQL EXPLAIN options that JSqlParser 5.2 cannot parse.
   Returns the inner statement plus a parser-compatible EXPLAIN spelling."
  [^String sql]
  (or
   (when-let [[_ opts inner]
              (re-matches #"(?is)^\s*EXPLAIN\s*\(([^)]*)\)\s*(.+?)\s*;?\s*$" sql)]
     (let [analyze-token (second (re-find #"(?i)(?:^|,)\s*ANALY[ZS]E(?:\s+(\w+))?"
                                          opts))]
       {:inner inner
        :parser-sql (str "EXPLAIN " inner)
        :analyze? (and (some? (re-find #"(?i)(?:^|,)\s*ANALY[ZS]E\b" opts))
                       (not (contains? #{"false" "off" "0"}
                                       (some-> analyze-token str/lower-case))))}))
   (when-let [[_ analyze inner]
              (re-matches #"(?is)^\s*EXPLAIN\s+(?:(ANALY[ZS]E)\s+)?(.+?)\s*;?\s*$" sql)]
     {:inner inner :parser-sql sql :analyze? (some? analyze)})))

(defn- explain-artifact
  "The lowered carrier and post-processing stages, without DB snapshots."
  [plan]
  (cond-> (select-keys plan [:type :query :literal-row :literal-rows
                             :op :set-ops :limit :offset :sql-limit :sql-offset
                             :sql-order-by :having :compound-exprs :window-specs
                             :project-set :project-order-by :project-limit :project-offset])
    (:sub-results plan) (assoc :sub-results (mapv explain-artifact (:sub-results plan)))))

(defn- stmt-with-items
  "Statement-agnostic WITH-list accessor. JSqlParser exposes
   `.getWithItemsList` separately on PlainSelect / SetOperationList /
   Insert / Update / Delete; everything else (DDL, COPY, …) has no
   WITH list. Returns the (possibly empty) Java List, or nil when the
   statement type doesn't carry one."
  [stmt]
  (cond
    (instance? PlainSelect stmt)       (.getWithItemsList ^PlainSelect stmt)
    (instance? SetOperationList stmt)  (.getWithItemsList ^SetOperationList stmt)
    (instance? Insert stmt)            (.getWithItemsList ^Insert stmt)
    (instance? Update stmt)            (.getWithItemsList ^Update stmt)
    (instance? Delete stmt)            (.getWithItemsList ^Delete stmt)
    :else                              nil))

(defn- translate-create-table-as
  "CREATE TABLE name AS <query>: the table's DDL plus the query's own
   translated plan, under `:ctas-select`. The query RUNS at execution,
   through the same row producers a client's SELECT goes through (see
   the server's `query-output`), and `ctas-finish` then builds one atomic
   schema+data transaction from its rows and result types.

   This used to run the query's Datalog itself, here at translation,
   and so skipped every pass that happens after it: HAVING kept every
   group, window functions and expressions over aggregates were dropped
   or named `__compound_1`, DISTINCT ON kept every row, an aggregate
   over no input stored no row, and set operations and CTEs were refused
   or mis-resolved. Each of those was a table holding rows the same
   SELECT would not have answered."
  [^CreateTable ct schema db]
  (let [base (ddl/translate-create-table ct db)
        inner (binding [params/*nested-parse?* (or params/*nested-parse?* params/*analysis-only?*)]
                (parse-sql (str (.getSelect ct)) schema db))]
    (if (= :error (:type inner))
      inner
      (cond-> (assoc base :ctas? true :ctas-select inner)
        (:execution-materialization? inner)
        (assoc :execution-materialization? true)))))

(defn ctas-finish
  "Complete a CREATE TABLE AS plan from its query's output: `rows` typed,
   `aliases` the output column names, `oids` their result OIDs (wire
   ints; -1 or nil where only the values can tell). Returns the plan
   with the columns' schema and the rows appended to its :tx-data."
  [{:keys [ctas-column-typmods] :as base} rows find-aliases oids db]
  (let [visible-rows (mapv (fn [row] (if (sequential? row) (vec row) [row])) rows)
        oids (vec (map #(when (and % (pos? (long %))) (long %)) (or oids [])))
        aliases (mapv (fn [idx alias]
                        (params/unquote-ident
                         (or alias (str "column" (inc idx)))))
                      (range) find-aliases)
        table-name (:table-name base)
        marker (pgs/row-marker-attr table-name)
        col-specs (mapv (fn [idx alias]
                          (let [oid (or (nth oids idx nil)
                                        (some->> visible-rows
                                                 (map #(nth % idx nil))
                                                 (remove #(or (nil? %) (= :__null__ %)))
                                                 first
                                                 types/infer-oid-from-value)
                                        types/oid-text)
                                vtype (if (contains? #{types/oid-timestamp types/oid-timestamptz} oid)
                                        :db.type/string
                                        (or (types/dh-type-for-oid oid) :db.type/string))
                                attr (keyword table-name alias)
                                pg-type (get types/oid->pg-type-marker oid)
                                enum-name (pgs/enum-name-for-oid db oid)
                                typmod (nth ctas-column-typmods idx nil)]
                            {:alias alias :attr attr :oid oid :vtype vtype :enum-name enum-name
                             :schema (cond-> {:db/ident attr
                                              :db/valueType vtype
                                              :db/cardinality :db.cardinality/one}
                                       pg-type (assoc :pg/type pg-type)
                                       enum-name (assoc :datahike.pg/enum-of enum-name)
                                       (and typmod (not= typmod -1)) (assoc :pg/typmod typmod)
                                       (:temp? base) (assoc :db/noHistory true))}))
                        (range) aliases)
        ctas-schema (into {} (map (fn [{:keys [attr schema]}] [attr schema])) col-specs)
        enum-columns (into {}
                           (keep (fn [{:keys [alias attr enum-name]}]
                                   (when enum-name
                                     [alias {:kind :enum :attr attr :enum-name enum-name
                                             :values (params/registered-enum-values db enum-name)
                                             :unsafe-values (params/unsafe-enum-values db enum-name)}])))
                           col-specs)
        enum-plan {:domain-enum enum-columns}
        data-tx (mapv (fn [row]
                        (let [entity (reduce (fn [entity [idx {:keys [attr]}]]
                                               (let [v (nth row idx nil)]
                                                 (if (or (nil? v) (= :__null__ v))
                                                   entity
                                                   (assoc entity attr
                                                          (stmt/coerce-insert-value
                                                           v attr ctas-schema db)))))
                                             {:db/id (str (gensym "ctas-")) marker true}
                                             (map-indexed vector col-specs))]
                          (when (seq enum-columns)
                            (row-constraints/validate-pre-arbiter! db table-name entity enum-plan nil nil))
                          entity))
                      visible-rows)]
    (-> base
        (assoc :column-order aliases)
          ;; PostgreSQL tags CTAS with the SELECT's row count ("SELECT 3"),
          ;; not "CREATE TABLE"; when IF NOT EXISTS skips the work it says
          ;; "CREATE TABLE AS". Both need to know this was a CTAS.
        (assoc :ctas? true :ctas-rows (count data-tx))
        (assoc :column-type-oids
               (into {} (map (juxt :alias :oid)) col-specs))
        (update :tx-data into (concat (mapv :schema col-specs) data-tx)))))

(defn- plain-selects-in
  "All PlainSelects reachable from a SELECT body, descending
   ParenthesedSelect wrappers and SetOperationList (UNION/…) parts.
   Used to walk WITH-CTE bodies for nested bind-param OIDs — asyncpg's
   type introspection puts `$1::oid[]` inside a WITH RECURSIVE anchor,
   which the top-level WHERE walk never sees."
  [body]
  (cond
    (instance? PlainSelect body)       [body]
    (instance? ParenthesedSelect body) (plain-selects-in (.getSelect ^ParenthesedSelect body))
    (instance? SetOperationList body)  (vec (mapcat plain-selects-in (.getSelects ^SetOperationList body)))
    :else                              []))

(defn- select-contains-with?
  "Whether a SELECT body carries a WITH list at any nested set-op level."
  [body]
  (or (seq (stmt-with-items body))
      (cond
        (instance? ParenthesedSelect body)
        (select-contains-with? (.getSelect ^ParenthesedSelect body))

        (instance? SetOperationList body)
        (some select-contains-with? (.getSelects ^SetOperationList body))

        :else false)))

(defn- cte-body-param-oids
  "Walk every WITH-CTE body of `stmt` for bind-param OIDs (WHERE / JOIN-ON /
   SELECT-list of each contained PlainSelect). Merged into the statement's
   param-oids so a param nested in a CTE (e.g. asyncpg's
   `WITH RECURSIVE … WHERE oid = ANY($1::oid[])`) is typed for
   ParameterDescription. Best-effort."
  [stmt schema]
  (try
    (apply merge
           (for [^net.sf.jsqlparser.statement.select.WithItem wi (or (stmt-with-items stmt) [])
                 :let [body (try (.getParenthesedStatement wi) (catch Throwable _ nil))]
                 ^PlainSelect ps (plain-selects-in
                                  (if (instance? ParenthesedSelect body)
                                    (.getSelect ^ParenthesedSelect body)
                                    body))
                 :let [from-item (.getFromItem ps)
                       tns (when (instance? Table from-item)
                             (params/inference-table-name from-item))
                       aliases (params/collect-table-aliases from-item (.getJoins ps))]]
             (merge (params/where-param-oids (.getWhere ps) schema tns aliases)
                    (apply merge
                           (for [^SelectItem si (or (.getSelectItems ps) [])]
                             (params/where-param-oids (.getExpression si) schema tns aliases))))))
    (catch Throwable _ nil)))

(defn cte-namespace
  "The synthetic storage namespace for the `n`th CTE named `cte-name`.

   Deterministic — a pure function of the SQL text — because the parse
   caches key on `[sql (hash schema)]`, and a gensym/nanoTime namespace
   would change the enriched schema on every parse and turn every CTE
   query into a total cache miss.

   The `__cte` prefix is reserved: `datahike.pg.schema/internal-attr?`
   filters it so a CTE can never surface as a table in pg_class or
   information_schema."
  [n cte-name]
  (str "__cte" n "__" cte-name))

(defn- materialize-withs!
  "Run the WITH-list fold for any statement type. Returns
   [enriched-db enriched-schema deferred-recursive-ctes] with the
   speculative db carrying `:<cte>/<col>` virtual attrs for each
   materialised CTE. `deferred-recursive-ctes` is a (possibly empty)
   vector of specs for parameterised recursive CTEs whose DATA must be
   materialised at Execute (after Bind) — see
   stmt/materialize-recursive-cte! and stmt/materialize-recursive-rows!.
   When `stmt` has no WITH list (or it's empty), returns [db schema []].

   - Non-recursive WITH items with a SELECT body go through
     `materialize-set-op!`.
   - Recursive WITH items in SELECT/INSERT/DELETE go through
     `materialize-recursive-cte!` (run the Datalog rule, persist rows).
     Recursive items in UPDATE are skipped here: the SET list is
     translated at Execute as a query carrying the same WITH clause,
     which materialises the CTE there. Running the fixed point here too
     would compute it twice, and would reject shapes that path serves.
   - Data-modifying CTE bodies (`WITH x AS (INSERT … RETURNING …)`) are
     skipped — JSqlParser's `WithItem.getSelect()` casts to
     ParenthesedSelect and crashes on them, and the feature is not
     implemented end-to-end yet."
  [stmt db schema]
  (let [withs (stmt-with-items stmt)]
    (if (and db (seq withs))
      (reduce
       (fn [[curr-db curr-schema deferred ns-map] ^net.sf.jsqlparser.statement.select.WithItem wi]
         (let [raw-name   (str/trim (str (.getAlias wi)))
               ;; Unquote + fold, so `WITH "MyCte"` and `WITH MyCte`
               ;; both reach `FROM mycte` the way PostgreSQL's identifier
               ;; rules say they should.
               cte-name   (params/unquote-ident raw-name)
               cte-ns     (cte-namespace (inc (count ns-map)) cte-name)
               ;; JSqlParser marks every item after WITH RECURSIVE as
               ;; recursive. PostgreSQL applies fixed-point semantics only to
               ;; items that actually reference themselves; ordinary items
               ;; must keep using normal CTE materialisation.
               recursive? (and (.isRecursive wi)
                               (stmt/recursive-cte-self-reference? wi))
               body       (try (.getParenthesedStatement wi)
                               (catch Throwable _ nil))
               inner      (cond
                            (instance? PlainSelect body)      body
                            (instance? SetOperationList body) body
                            (instance? ParenthesedSelect body)
                            (.getSelect ^ParenthesedSelect body)
                            :else nil)
               recursive-step
               (when (instance? SetOperationList inner)
                 (let [branches (.getSelects ^SetOperationList inner)]
                   (when (and (= 2 (count branches))
                              (instance? PlainSelect (second branches)))
                     (second branches))))
               demand-limited-recursion?
               (and recursive?
                    (instance? PlainSelect stmt)
                    (some? (.getLimit ^PlainSelect stmt))
                    recursive-step
                    (nil? (.getWhere ^PlainSelect recursive-step)))
               demand-plan
               (when (and recursive? (instance? PlainSelect stmt) (instance? SetOperationList inner)
                          (.getLimit ^PlainSelect stmt))
                 (stmt/recursive-demand-plan stmt wi cte-name cte-ns curr-db curr-schema))]
           (cond
             demand-plan
             [(:db demand-plan) (:schema demand-plan) [(:deferred demand-plan)] {cte-name cte-ns}]

             ;; `WITH RECURSIVE` marks every WithItem recursive in
             ;; JSqlParser, including INSERT/UPDATE/DELETE bodies that are
             ;; not select-shaped.  Detect those before recursive validation:
             ;; WithItem.getSelect() force-casts their ParenthesedInsert (etc.)
             ;; to ParenthesedSelect and otherwise leaks a ClassCastException.
             (or (instance? Insert body)
                 (instance? Update body)
                 (instance? Delete body))
             (throw (ex-info (str "WITH clause containing a data-modifying "
                                  "statement is not supported")
                             {:error :unsupported-feature
                              :sqlstate "0A000"}))

             ;; Recursive WITH on UPDATE — leave to translate-update.
             (and recursive? (instance? Update stmt))
             [curr-db curr-schema deferred ns-map]

             recursive?
             (do
               ;; Capability fallbacks below deliberately catch translation
               ;; failures while probing two evaluators. Structural SQL
               ;; errors must be validated outside those catches, or an
               ;; invalid INTERSECT/EXCEPT recursion degrades into an unknown
               ;; CTE relation and may execute without a fixed point.
               (stmt/validate-recursive-cte-shape! wi)
               ;; PostgreSQL evaluates a recursive CTE on demand: an outer
               ;; LIMIT can stop an otherwise infinite recursive term. Our
               ;; CTE layer materializes the complete fixed point before the
               ;; outer SELECT runs, so this shape otherwise grows without
               ;; bound (the upstream `with.sql` corpus exhausted multiple
               ;; gigabytes on `SELECT n+1 FROM t LIMIT 10`). Reject the
               ;; structurally unbounded case before entering Datahike's
               ;; recursive-rule executor. A recursive term with a WHERE
               ;; predicate keeps the existing finite fixed-point path.
               (when (and demand-limited-recursion? (not params/*analysis-only?*))
                 (throw (errors/pg-error
                         :feature-not-supported
                         {:feature "demand-driven recursive CTE evaluation with LIMIT"})))
               (let [rule! #(try (stmt/materialize-recursive-cte! wi cte-name curr-db curr-schema)
                                 (catch Throwable e
                                   (when (= "57014" (first (errors/classify-exception e)))
                                     (throw e))
                                   nil))
                     iter! #(try (stmt/materialize-recursive-iterative! wi cte-name curr-db curr-schema)
                                 (catch Throwable e
                                   (when (= "57014" (first (errors/classify-exception e)))
                                     (throw e))
                                   nil))
                   ;; Parameterised CTEs: prefer the iterative evaluator (it
                   ;; defers a table-full param anchor to Execute and handles
                   ;; complex bodies — asyncpg's typeinfo_tree); it bails (nil)
                   ;; on a table-free param anchor so the rule path's B2
                   ;; ground-rule-params owns that. Non-parameterised: keep the
                   ;; proven single-rule path first, iteration as the fallback
                   ;; for bodies the rule can't represent (LEFT JOIN, etc.).
                     paramy? (boolean (seq (try (params/ast-param-indices wi)
                                                (catch Throwable _ nil))))
                     m (if params/*analysis-only?*
                         (stmt/materialize-recursive-analysis! wi cte-name curr-db curr-schema)
                         (or (when (and catalog-read/*execution-inputs?* (not params/*nested-parse?*)
                                        (not paramy?) (instance? PlainSelect stmt) (= 1 (count withs)))
                               (stmt/bound-working-plan stmt wi cte-name curr-db curr-schema))
                             (if paramy? (or (iter!) (rule!)) (or (rule!) (iter!)))))]
                 (if m
                 ;; A parameterised recursive CTE enriches only the schema
                 ;; now and carries a `:deferred` spec for Execute-time data.
                 ;; Recursive CTEs keep their own name as the namespace
                 ;; for now — the rule/iterative evaluators thread
                 ;; :target-name end-to-end into Execute, so relocating
                 ;; them is a larger change. Tracked separately.
                   [(:db m) (:schema m)
                    (cond-> deferred (:deferred m) (conj (:deferred m)))
                    (assoc ns-map cte-name cte-name)]
                   ;; Both fixed-point compilers declined the shape. Leaving
                   ;; the CTE unmaterialised lets its outer scan construct an
                   ;; invalid Datalog query ("Query for unknown vars"). Make
                   ;; the capability boundary explicit and SQLSTATE-bearing.
                   (throw (errors/pg-error
                           :feature-not-supported
                           {:feature (str "recursive CTE shape for " cte-name)})))))

             ;; materialize-set-op! translates set-operation branches
             ;; directly and does not recursively fold a WITH list attached to
             ;; the CTE body. Pretending the nested relation is absent yields
             ;; a misleading 42P01 (and formerly an invalid Datalog query).
             ;; Keep this uncommon, valid PostgreSQL shape as an explicit
             ;; capability boundary until nested folds can share this scope.
             (and (some? inner) (select-contains-with? inner))
             (throw (errors/pg-error
                     :feature-not-supported
                     {:feature "nested WITH inside a CTE body"}))

             (some? inner)
             ;; With the CTEs materialised SO FAR in scope. A WITH list is
             ;; sequential -- `WITH a AS (…), b AS (SELECT … FROM a)` is
             ;; ordinary SQL -- but the name->namespace map was only bound
             ;; after the whole list had been folded, so a CTE body could
             ;; not see the CTE before it and the query died with
             ;; `relation "a" does not exist`.
             (let [;; JSqlParser stores `WITH t(a,b) AS ...`'s column
                   ;; names on WithItem.getWithItemList, not on the Alias
                   ;; object (whose alias-column list is empty here).
                   alias-cols (some->> (.getWithItemList wi)
                                       (mapv #(params/unquote-ident (str %))))]
               (if-let [m (binding [ctx/*relation-namespaces*
                                    (merge ctx/*relation-namespaces* ns-map)
                                    stmt/*cte-namespaces*
                                    (merge stmt/*cte-namespaces* ns-map)]
                            (stmt/materialize-set-op! inner cte-ns curr-db curr-schema
                                                      cte-name alias-cols))]
                 [(:db m) (:schema m) deferred (assoc ns-map cte-name cte-ns)]
                 [curr-db curr-schema deferred ns-map]))

             ;; A data-modifying WITH body (INSERT/UPDATE/DELETE/MERGE,
             ;; with or without RETURNING). PostgreSQL runs these and
             ;; feeds RETURNING to the outer query; we don't implement
             ;; that. Skipping used to leave the CTE unmaterialised, so
             ;; `SELECT id FROM i` quietly returned zero rows — and once
             ;; unknown columns became an error it reported a missing
             ;; FROM-clause entry, which points at the wrong thing. Say
             ;; what is actually true.
             ;; A shape we don't recognise — skip rather than crash. The
             ;; outer translate-* will surface a clearer error if the
             ;; body's results are actually needed.
             :else
             [curr-db curr-schema deferred ns-map])))
       [db schema [] {}]
       withs)
      [db schema [] {}])))

(defn- jsqlparser-syntax-error
  "PostgreSQL's `syntax error at or near \"x\"`, when that is what a
   JSqlParser ParseException means.

   The raw exception named the Java class and then dumped its whole
   `Was expecting one of:` token list into the client's error message:

     ERROR:  SQL parse error: net.sf.jsqlparser.parser.ParseException:
             Encountered unexpected token: \"of\" \"OF\"
         at line 1, column 41.
     Was expecting one of:
         <EOF>
         <ST_SEMICOLON>
         ...

   PostgreSQL says one line, naming the token, and that is also what
   the regression harness compares against -- the grammar dump counted
   as several lines of divergence on top of the error itself.

   Only the message changes: an unparseable statement is 42601 either
   way, and a statement whose grammar this parser DOES know is
   unaffected."
  [^Throwable e]
  (let [^Throwable root (loop [t e] (if-let [c (.getCause t)] (recur c) t))]
    (when (instance? net.sf.jsqlparser.parser.ParseException root)
      (let [msg (or (.getMessage root) "")]
        (ex-info (if-let [[_ tok] (re-find #"Encountered unexpected token: \"([^\"]*)\"" msg)]
                   (str "syntax error at or near \"" tok "\"")
                   "syntax error")
                 {:error :syntax-error :sqlstate "42601"})))))

(defn- param-number-overflow
  "PostgreSQL's `parameter number too large`, when that is what a JVM
   NumberFormatException out of the parser means.

   A `$N` placeholder's index is an int, and the grammar parses it as
   one, so `SELECT $2147483648` came back as
   `java.lang.NumberFormatException: For input string: \"2147483648\"`
   -- the JVM's own sentence, under XX000. PostgreSQL's scanner says so
   in its own words and points at the token.

   Keyed on the failing input string appearing in THIS statement as a
   `$`-placeholder, so an overflow from anywhere else is left alone."
  [^Throwable e ^String sql]
  (let [^Throwable root (loop [t e] (if-let [c (.getCause t)] (recur c) t))]
    (when (instance? NumberFormatException root)
      (when-let [[_ digits] (re-find #"For input string: \"(\d+)\""
                                     (or (.getMessage root) ""))]
        (when (.contains sql (str "$" digits))
          (ex-info (str "parameter number too large at or near \"$" digits "\"")
                   {:error :syntax-error :sqlstate "42601"}))))))

(defn- table-targets [plan]
  (if-let [parts (:relation-parts plan)]
    (let [refs (mapv #(regoid/parse-qualified-name (str/join "." %)) parts)
          schemas (mapv #(when (> (count %) 1) (nth % (- (count %) 2))) refs)]
      (cond-> (assoc plan :tables (mapv peek refs))
        (some some? schemas) (assoc :table-schemas schemas)))
    plan))

(defn- parse-sql*
  "Inner parse-sql implementation — does the actual work. Public
   parse-sql wraps this with the LRU result cache."
  [^String sql schema db]
  (binding [params/*parse-db* db
            params/*inference-table-resolver* ctx/inference-table-name
            params/*only-table-marker* (params/only-table-marker sql)
            ctx/*table-name-overrides*
            (when-not ctx/*physical-table-names?*
              (let [scoped (catalog-objects/scoped-table-name-overrides db)
                    retired (pgs/retired-table-names db)
                    public (into {} (keep (fn [[[schema name] storage]]
                                            (when (= "public" schema) [name storage]))) scoped)]
                {:scoped scoped :logical->storage public
                 :nonpublic-names (into #{} (keep (fn [[[schema name] _]]
                                                    (when-not (= schema "public") name))) scoped)
                 :storage-names (set (vals scoped))
                 :retired-storage retired
                 :catalog-table? catalog/catalog-table?}))
            regoid/*db* db
            regoid/*relation-provider* catalog/relation-identity
            regoid/*relation-db* (or regoid/*relation-db* db)
            regoid/*relation-cache* (or regoid/*relation-cache* (atom nil))
            regoid/*database-name* (or (some-> params/*session-state* deref :db-name) "datahike")
            regoid/*temp-tables* (params/session-temp-tables)
            regoid/*search-path* (or (:search-path params/*session-relations*)
                                     (some-> params/*session-state* deref :search-path)
                                     ["$user" "public"])
            params/*parse-sql* (params/nested-parse-fn parse-sql)
            ;; Use datahike's query PLANNER (not the legacy engine) for all
            ;; parse-time materialisation (derived tables / set-ops / CTEs /
            ;; correlated-subquery per-row eval). The legacy engine
            ;; cross-products multiple or-join relations (SQL LEFT JOINs),
            ;; which made asyncpg's {typeinfo} introspection derived table
            ;; (3 LEFT JOINs over pg_type/pg_range) take ~3s and the full
            ;; recursive introspection hang; the planner runs the same query
            ;; in <10ms. server.execute already binds this false for the
            ;; execute-time path — this extends it to parse-time so the two
            ;; phases use the same (fast) engine. The planner is datahike's
            ;; default now (disable via DATAHIKE_QUERY_PLANNER=false), so this
            ;; binding is a defensive explicit per-parse no-op against any
            ;; caller that disabled it.
            dq/*disable-planner* false
             ;; Per-query memoisation for `schema-hints` /
             ;; `derive-virtual-tables`. Both are called by every
             ;; `catalog-data-for*` invocation against the same db /
             ;; schema; without this binding we walk the user schema
             ;; once per catalog table referenced. IdentityHashMap because
             ;; identity is what we want here — two structurally equal DB
             ;; snapshots are still separate parses — and because a
             ;; content-equality map would pay for equiv-db (a full datom
             ;; walk) on every lookup. Lifetime = this parse-sql call,
             ;; no leak.
             ;;
             ;; (This used to claim DB's Object.equals was broken and that
             ;; any WeakHashMap.get on a DB key threw. The throw was real
             ;; — defrecord's generated equals walked DB's custom seq
             ;; casting Datoms to Map.Entry — but it needed a hash-bucket
             ;; collision to surface, and it is fixed upstream as of
             ;; datahike 0.8.1770. Identity is the right choice on its own
             ;; merits regardless.)
            pgs/*catalog-tx-cache* (pgs/make-catalog-tx-cache)]
    (try
    ;; Check system queries first. The classifier's output carries the
    ;; structural data we need (savepoint :name, SET :var/:value,
    ;; advisory-lock :args, pg_sleep duration) so we merge it into the
    ;; parsed map and avoid re-regex in the handler.
    ;; Classify once; pass the result into the system-query check so we
    ;; don't re-tokenize the same SQL twice per statement.
      (let [cls-info (cls/classify sql)
            explain (explain-prefix sql)
            ;; Neither a row-scope expression list (row-eval) nor SQL
            ;; nested in a statement is a catalog probe or a sole system
            ;; call: `RETURNING now()` and `(SELECT nextval('s'))` are
            ;; expressions, projected by the translator.
            sys-type (when-not (or params/*statement-row-scope-tables*
                                   params/*nested-parse?*)
                       (catalog/system-query?* sql cls-info))]
        (cond
          (= :select-empty-projection (:kind cls-info))
          {:type :select :literal-row [] :find-aliases [] :select-item-oids []}

          sys-type
          (let [base (merge
                      (when (contains? catalog/classify-system-kinds sys-type) cls-info)
                      {:type :system :system-type sys-type :sql sql})]
            (case sys-type
              :create-database
              (try
                (let [toks (database/tokenize sql)
                      parsed (database/parse-create-database toks)]
                  (merge base parsed))
                (catch Throwable e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate "42601"}))

              :drop-database
              (try
                (let [toks (database/tokenize sql)
                      parsed (database/parse-drop-database toks)]
                  (merge base parsed))
                (catch Throwable e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate "42601"}))

              :copy-from-stdin
              (try
                (let [toks (copy/tokenize sql)
                      ;; The raw SQL goes with the tokens: a
                      ;; `COPY ( query ) TO` has to hand its query text
                      ;; to the real parser verbatim.
                      {:keys [table ns direction] :as parsed} (copy/parse-copy toks sql)
                      storage (when table (ctx/table-storage-name table ns))]
                  (when (and (= direction :from) (ctx/system-relation-schema? ns))
                    (throw (errors/pg-error :feature-not-supported
                                            {:feature "COPY FROM into system relations"})))
                  (cond-> (merge base parsed)
                    (not= table storage) (assoc :table storage :logical-target table)))
                (catch clojure.lang.ExceptionInfo e
                  (let [[state message fields] (errors/classify-exception e)]
                    {:type :error
                     :message message
                     :sqlstate state
                     :error-fields fields}))
                (catch Throwable e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate "XX000"}))

              :create-type-enum
              (try
                 ;; Skip the leading CREATE before passing to the parser —
                 ;; classify already consumed it conceptually.
                (let [toks (database/tokenize sql)
                      toks (drop-while (fn [t]
                                         (or (not= :ident (first t))
                                             (not= "create"
                                                   (clojure.string/lower-case
                                                    (second t)))))
                                       toks)
                      toks (rest toks) ;; past CREATE
                      parsed (user-types/parse-create-type-enum toks sql)]
                  (assoc base :type :ddl-create-enum
                         :type-name (:type-name parsed)
                         :values (:values parsed)
                         :original-sql sql))
                (catch Throwable e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate "42601"}))

              :create-type-composite
              (try
                (let [parsed (user-types/parse-create-type-composite sql)]
                  (assoc base :type :ddl-create-composite
                         :type-name (:type-name parsed)
                         :fields (:fields parsed)
                         :original-sql sql))
                (catch Throwable e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate "42601"}))

              :alter-type-enum
              (try
                (merge base {:type :ddl-alter-enum}
                       (user-types/parse-alter-type-enum sql))
                (catch clojure.lang.ExceptionInfo e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate (or (:sqlstate (ex-data e)) "42601")})
                (catch Throwable e
                  {:type :error :message (.getMessage e) :sqlstate "42601"}))

              :rename-type-enum
              (try
                (merge base {:type :ddl-rename-enum}
                       (user-types/parse-rename-type sql))
                (catch Throwable e
                  {:type :error :message (.getMessage e) :sqlstate "42601"}))

              :drop-type-enum
              (try
                (merge base {:type :ddl-drop-enum}
                       (user-types/parse-drop-type sql))
                (catch Throwable e
                  {:type :error :message (.getMessage e) :sqlstate (or (:sqlstate (ex-data e)) "42601")}))

              :drop-domain
              (try
                (merge base {:type :ddl-drop-domain}
                       (user-types/parse-drop-domain sql))
                (catch Throwable e
                  {:type :error :message (.getMessage e) :sqlstate (or (:sqlstate (ex-data e)) "42601")}))

              ;; TRUNCATE — fully token-classified (base carries
              ;; :tables / :restart-identity? / :cascade? from
              ;; cls-info). CASCADE would have to chase FK references
              ;; into unlisted tables — reject like other unsupported
              ;; features until that exists.
              :truncate
              (if (:cascade? cls-info)
                {:type :error
                 :message "TRUNCATE ... CASCADE is not supported by datahike pgwire"
                 :sqlstate "0A000"}
                (table-targets (assoc base :type :truncate)))

              ;; DROP TABLE a, b, … — same executor as single-name
              ;; :ddl-drop (exec-ddl-drop loops :tables when present).
              :drop-table-multi
              (table-targets (assoc base :type :ddl-drop))

              ;; CREATE FUNCTION … LANGUAGE sql. The classifier carries
              ;; the whole signature (:fn-name :params :returns :strict?
              ;; :body); every other language keeps its :reject-kind.
              :create-function-sql
              (assoc base :type :ddl-create-function)

              :drop-function-sql
              (assoc base :type :ddl-drop-function)

              ;; Materialized views: the classifier carries the view's
              ;; name and the SOURCE of its query, which the executor
              ;; runs through CREATE TABLE AS / INSERT … SELECT.
              ;; CREATE TABLE … (LIKE src): the executor needs the
              ;; source text and the spans the LIKE elements occupy.
              :create-table-like (assoc base :type :ddl-create-table-like)
              :create-table-as   (assoc base :type :ddl-create-table-as)

              :create-matview  (assoc base :type :ddl-create-matview)
              :refresh-matview (assoc base :type :ddl-refresh-matview)
              :drop-matview    (assoc base :type :ddl-drop-matview)

              :create-trigger-plpgsql
              (assoc base :type :ddl-create-trigger)

              :drop-trigger-plpgsql
              (assoc base :type :ddl-drop-trigger)

              :create-role-object
              (assoc base :type :ddl-create-role)

              :drop-role-object
              (assoc base :type :ddl-drop-role)

              :add-column-identity
              (table-targets (assoc base :type :ddl-add-column-identity
                                    :column (unquote-ident (:column base))))

              :move-table-schema
              (table-targets (assoc base :type :ddl-move-table-schema
                                    :new-schema (first (regoid/parse-qualified-name (:new-schema base)))))

              :schema-ddl
              (let [identifier (comp first regoid/parse-qualified-name)]
                (cond-> (assoc base :type :ddl-schema :names (mapv identifier (:names base)))
                  (:new-name base) (update :new-name identifier)))

              ;; CREATE / ALTER SEQUENCE — fully token-classified; the
              ;; option list arrives on cls-info as :seq-opts. Validation
              ;; (defaults, bounds, 42601/22023) runs in ddl and raises,
              ;; so it is caught here and surfaced with its own SQLSTATE.
              :create-sequence
              (try
                (cond-> (merge base (ddl/translate-create-sequence cls-info))
                  (:seq-schema cls-info) (update :seq-schema unquote-ident))
                (catch Throwable e
                  (let [[state msg _] (errors/classify-exception e)]
                    {:type :error :message msg :sqlstate state})))

              ;; ALTER validates against the sequence's CURRENT parameters,
              ;; which live in the db — so it only carries the options here
              ;; and the executor resolves them.
              :alter-sequence
              (cond-> (assoc base :type :ddl-alter-sequence
                             :seq-name (unquote-ident (:seq-name cls-info)))
                (:seq-schema cls-info) (update :seq-schema unquote-ident)
                (:rename-to cls-info) (update :rename-to unquote-ident))

              :create-domain
              (try
                (let [parsed (user-types/parse-create-domain sql)]
                  (assoc base :type :ddl-create-domain :domain parsed))
                (catch Throwable e
                  {:type :error
                   :message (.getMessage e)
                   :sqlstate (or (:sqlstate (ex-data e)) "42601")}))

              base))

          (and explain (:analyze? explain))
          {:type :error
           :message "EXPLAIN ANALYZE is not supported by datahike pgwire"
           :sqlstate "0A000"}

        ;; Reject authorization/RLS/extension/COPY DDL with a clean PG
        ;; error code (0A000 feature_not_supported). The classifier tags
        ;; these with :reject-kind + :tag; handler optionally swallows
        ;; via :silently-accept / :compat :permissive.
          (:reject-kind cls-info)
          {:type :error
           :message (str (:tag cls-info) " is not supported by datahike pgwire")
           :sqlstate "0A000"
           :reject-kind (:reject-kind cls-info)
           :reject-tag (:tag cls-info)}

          :else
        ;; Fall through to JSqlParser.

      ;; Parse with JSqlParser (AST-cached; see ast-parse).
          (let [index-declaration (when (:index-declaration? cls-info)
                                    (index-predicate/split-declaration sql))
                identity-options (cls/create-table-identity-options sql)
                system-override (cls/insert-system-override sql)
                target-rewrite (assignment-rewrite/normalize
                                (preprocess-sql (or (:sql identity-options) system-override (:parser-sql explain)
                                                    (:head index-declaration) sql)))
                ^String parser-sql (:sql target-rewrite)
                ;; Translation mutates some JSqlParser relation nodes while
                ;; materialising derived schemas. Validate this rare invalid
                ;; shape on an independent pristine AST, so neither the
                ;; validator nor later passes share cursor-like AST objects.
                _ (when (re-find #"(?is)\b(?:right|full)\s+(?:outer\s+)?join\s+lateral\b"
                                 parser-sql)
                    (stmt/validate-lateral-join-shapes!
                     (CCJSqlParserUtil/parse parser-sql)))
                ;; A FULL JOIN is rewritten IN PLACE into a LEFT JOIN
                ;; (`.setFull false`) before translation, and the AST cache
                ;; hands out the same mutable object for the same SQL. The
                ;; first execution therefore answered a FULL JOIN and every
                ;; later one a plain LEFT JOIN, silently dropping the
                ;; right-only rows -- which also made the behaviour depend
                ;; on cache state, and so on whether anything had run the
                ;; statement before. Such a statement gets its own AST.
                full-join-sql? (boolean (re-find #"(?is)\bfull\s+(?:outer\s+)?join\b"
                                                 parser-sql))
                stmt (if full-join-sql?
                       (CCJSqlParserUtil/parse parser-sql)
                       (ast-parse parser-sql))
                ;; Unsupported grouping syntax must not disappear into ordinary
                ;; grouping, or run CTE/derived producers before it is rejected.
                _ (grouping-validation/validate! stmt)
                target-annotations (assignment-rewrite/annotate stmt (:targets target-rewrite))
            ;; Catalog materialisation: find every catalog table ref
            ;; anywhere in the AST (top-level, derived tables, UNION
            ;; branches, WHERE subqueries, CTE bodies) and inject a
            ;; speculative db with their schema + rows. Each branch
            ;; below uses `db` (now enriched) as the base so nested
            ;; scopes see the same catalog data without re-walking.
            ;; `orig-db` holds the un-enriched reference so the
            ;; `(not= cte-db orig-db)` check further down tags the
            ;; result with :enriched-db for the server's executor.
            ;;
                orig-db db
                catalog-source (when (and db (identical? schema (dbi/-schema db))) db)
                ;; catalog-names-used: recorded on the parsed result so the
                ;; server can RE-RESOLVE the catalog enriched-db at execute
                ;; (prepared statements would otherwise reuse a stale
                ;; parse-time snapshot across a DDL).
                used-catalogs (when db (catalog/catalog-tables-in-stmt stmt))
                catalog-analysis (when (and catalog-source (seq used-catalogs)
                                            (not params/*analysis-only?*)
                                            (empty? stmt/*cte-relations*))
                                   (catalog-read/compile-input stmt db used-catalogs))
                catalog-names-used (seq (sort used-catalogs))
                db (cond catalog-analysis (:db catalog-analysis)
                         catalog-names-used (enrich-db-with-catalogs db schema used-catalogs)
                         :else db)
                schema (if catalog-names-used (:schema db) schema)
            ;; Top-level WITH-fold. Materialise every CTE body into a
            ;; speculative db (virtual `:<cte>/<col>` attrs) so all four
            ;; DML paths plus SELECT see the enriched db/schema before
            ;; their translator runs. Previously the fold lived inside
            ;; the PlainSelect branch only, so `WITH x AS (…)
            ;; UPDATE/DELETE/INSERT … FROM x` silently dropped the WITH
            ;; list and then surfaced an opaque "Cannot resolve any
            ;; more clauses" at execute time.
                pre-cte-db db
                ;; CTE names in scope (lowercased) — even those not
                ;; materialised (skipped data-modifying CTE bodies) — so the
                ;; undefined-table 42P01 check in translate-select exempts
                ;; `FROM <cte>`. See stmt/*cte-relations*.
                cte-relations (into #{}
                                    (keep (fn [^net.sf.jsqlparser.statement.select.WithItem wi]
                                            (some-> (.getAlias wi) str str/trim str/lower-case not-empty)))
                                    (stmt-with-items stmt))
                [db schema deferred-rec-ctes cte-ns-map] (materialize-withs! stmt db schema)
                ;; Did the CTE fold materialise anything? If not, the only
                ;; enrichment is catalog data — which the server can safely
                ;; re-resolve at execute (stale-prepared-statement fix). With
                ;; a CTE, the baked enriched-db carries query-scoped
                ;; `:<cte>/*` attrs we can't rebuild from catalog names alone,
                ;; so we keep the parse-time snapshot.
                cte-materialized? (not (identical? pre-cte-db db))
            ;; Count prepared-statement placeholders once at the AST
            ;; level — reused for INSERT/UPDATE/DELETE which don't
            ;; accumulate placeholders in a ctx (unlike translate-select).
            ;; Short-circuit when the SQL contains no `?` outside
            ;; quoted strings/comments — the reflection-based AST walk
            ;; was a measurable hot-spot on literal-only INSERTs (the
            ;; pg_dump load path).
                param-indices (if (params/has-param-marker? sql)
                                (params/ast-param-indices stmt)
                                #{})
                param-count   (if (empty? param-indices) 0 (apply max param-indices))
            ;; Best-effort param OID inference so Describe('S') emits a
            ;; real ParameterDescription — lets JDBC drivers pick the
            ;; right binary encoding for setObject(). Safe to leave as
            ;; empty: unknown params default to 0 (text, any type).
                inferred-oids
                (when (pos? param-count)
                  (binding [ctx/*relation-namespaces* (merge ctx/*relation-namespaces* cte-ns-map)]
                    (cond (instance? Insert stmt)
                          (binding [assignment-target/*omitted-bounds* target-annotations]
                            (params/insert-param-oids stmt schema db))
                          (instance? Update stmt)
                          (let [from-set (binding [assignment-target/*omitted-bounds* target-annotations]
                                           (params/update-param-oids stmt schema))
                                ^Table t (.getTable ^Update stmt)
                                tns (params/inference-table-name t)
                                joins (.getJoins ^Update stmt)
                                aliases (params/collect-table-aliases t joins)
                                join-oids (try
                                            (apply merge
                                                   (for [^Join j (or joins [])]
                                                     (params/where-param-oids (.getOnExpression j)
                                                                              schema tns aliases)))
                                            (catch Throwable _ nil))]
                            (merge (params/where-param-oids (.getWhere ^Update stmt) schema tns aliases)
                                   join-oids
                                   from-set))
                          (instance? Delete stmt)
                          (let [^Table t (.getTable ^Delete stmt)
                                tns (params/inference-table-name t)
                                aliases (params/collect-table-aliases t nil)]
                            (params/where-param-oids (.getWhere ^Delete stmt) schema tns aliases))
                          (instance? PlainSelect stmt)
                          (let [from-item (.getFromItem ^PlainSelect stmt)
                                tns (when (instance? Table from-item)
                                      (params/inference-table-name from-item))
                                joins (.getJoins ^PlainSelect stmt)
                                aliases (params/collect-table-aliases from-item joins)
                                where-oids (params/where-param-oids (.getWhere ^PlainSelect stmt)
                                                                    schema tns aliases)
                                join-oids (try
                                            (apply merge
                                                   (for [^Join j (or joins [])]
                                                     (params/where-param-oids (.getOnExpression j)
                                                                              schema tns aliases)))
                                            (catch Throwable _ nil))
                              ;; SELECT-list expressions can carry params too
                              ;; (e.g. `SELECT 1 = $1`, `SELECT $1::int`,
                              ;; `SELECT col = $1`). where-param-oids walks an
                              ;; arbitrary expression for `… OP $n` / CAST and
                              ;; borrows the comparand/literal/cast type, so
                              ;; reuse it per select item. Without this the
                              ;; param stays undetermined → TEXT, and a client
                              ;; binding e.g. an int fails to encode.
                                select-oids (try
                                              (apply merge
                                                     (for [^SelectItem si (or (.getSelectItems ^PlainSelect stmt) [])]
                                                       (params/where-param-oids (.getExpression si)
                                                                                schema tns aliases)))
                                              (catch Throwable _ nil))
                              ;; params nested in WITH-CTE bodies (asyncpg's
                              ;; `WITH RECURSIVE … oid = ANY($1::oid[])`)
                                cte-oids (cte-body-param-oids stmt schema)]
                            (merge cte-oids select-oids where-oids join-oids)))))
                attach-params #(cond-> (assoc % :param-count param-count)
                                 (seq inferred-oids) (assoc :param-oids inferred-oids))
                result
                ;; Expose CTE names to translate-select's undefined-table
                ;; (42P01) check so `FROM <cte>` is never mistaken for a
                ;; missing relation — including skipped data-modifying CTEs.
                ;; MERGE, don't replace: parse-sql recurses for IN /
                ;; EXISTS subqueries, and an inner statement with no WITH
                ;; list would otherwise clear the outer CTE mapping and
                ;; resolve `FROM <cte>` back to the base table. PostgreSQL
                ;; scopes a CTE to its own level AND all inner ones
                ;; (scanNameSpaceForCTE walks outward), so merging is the
                ;; faithful rule as well as the safe one.
                (binding [stmt/*cte-relations* (into stmt/*cte-relations* cte-relations)
                          stmt/*cte-namespaces* (merge stmt/*cte-namespaces* cte-ns-map)
                          ctx/*relation-namespaces* (merge ctx/*relation-namespaces* cte-ns-map)]
                  (cond
          ;; SELECT (may have CTEs — WITH ... AS)
                    (instance? PlainSelect stmt)
                    (let [;; Rewrite RIGHT JOIN → LEFT JOIN by swapping FROM and JOIN items
                          _ (stmt/validate-srf-row-count! stmt)
                ;; This ensures the proven LEFT JOIN path handles it correctly.
                          _ (when-let [joins (.getJoins ^PlainSelect stmt)]
                              (doseq [^Join j joins]
                                (when (.isRight j)
                                  (let [from-item (.getFromItem ^PlainSelect stmt)
                                        join-item (.getRightItem j)]
                                    (.setFromItem ^PlainSelect stmt join-item)
                                    (.setRightItem j from-item)
                                    (.setLeft j true)
                                    (.setRight j false)))))
                ;; Detect FULL JOIN → handled as two LEFT JOIN queries in server
                ;; Also rewrite FULL→LEFT for the first query
                          has-full-join? (when-let [joins (.getJoins ^PlainSelect stmt)]
                                           (let [has-full? (some #(.isFull ^Join %) joins)]
                                             (when has-full?
                                               (doseq [^Join j joins]
                                                 (when (.isFull j)
                                                   (.setLeft j true)
                                                   (.setFull j false))))
                                             has-full?))
                ;; CTE materialisation already happened at parse-sql*'s
                ;; outer scope (see `materialize-withs!` below the
                ;; catalog enrichment block). `db`/`schema` here are the
                ;; enriched values; the local `cte-db`/`cte-schema`
                ;; names are kept for the downstream references that
                ;; still use them.
                          cte-db db
                          cte-schema schema

;; Table-free SELECT (e.g. SELECT 1+2, SELECT CASE WHEN 1>2 THEN 3 END)
                ;; Evaluate expressions directly without going through the query engine.
                ;; BUT only if there's no WHERE clause — a WHERE gate (e.g.
                ;; SELECT 'x' WHERE EXISTS (...)) needs the full translator.
                          trivial-table-free-item?
                          (fn [^SelectItem item]
                           ;; Plain literal / NULL / CASE / simple CAST of
                           ;; literal / ParenthesedSelect are handled by
                           ;; the direct-evaluation branch below. Anything
                           ;; more (Function, ArrayExpression, nested
                           ;; ArrayConstructor-in-CAST) must flow through
                           ;; translate-select.
                            (let [e (.getExpression item)
                                  simple-cast? (fn [^CastExpression c]
                                                 (let [inner (.getLeftExpression c)
                                                      ;; `(expr)::T` wraps the operand in a
                                                      ;; single-element ParenthesedExpressionList,
                                                      ;; and a negative literal is a
                                                      ;; SignedExpression -- so `(-1)::bool` looked
                                                      ;; non-trivial, took the full translator, and
                                                      ;; reached the cast as the TEXT "-1".
                                                       inner (if (and (instance? ParenthesedExpressionList inner)
                                                                      (= 1 (count ^ParenthesedExpressionList inner)))
                                                               (first ^ParenthesedExpressionList inner)
                                                               inner)
                                                       inner (if (instance? SignedExpression inner)
                                                               (.getExpression ^SignedExpression inner)
                                                               inner)]
                                                   (or (instance? LongValue inner)
                                                       (instance? DoubleValue inner)
                                                       (instance? StringValue inner)
                                                       (instance? NullValue inner)
                                                       (instance? net.sf.jsqlparser.expression.BooleanValue inner))))
                                  _ nil]
                              (or (instance? LongValue e)
                                  (instance? DoubleValue e)
                                  (instance? StringValue e)
                                  (instance? NullValue e)
                                  (and (instance? CastExpression e) (simple-cast? e))
                                  (instance? net.sf.jsqlparser.statement.select.ParenthesedSelect e)
                                  (and (instance? net.sf.jsqlparser.schema.Column e)
                                       (nil? (.getTable ^net.sf.jsqlparser.schema.Column e))
                                       (contains? #{"true" "false"}
                                                  (some-> (.getColumnName ^net.sf.jsqlparser.schema.Column e)
                                                          clojure.string/lower-case)))
                                  (instance? net.sf.jsqlparser.expression.BooleanValue e))))
                          gs-single-item?
                          (fn [^SelectItem item]
                           ;; SELECT generate_series(a,b[,c]) — a set-returning
                           ;; function in the target list (PG's legacy SRF-in-
                           ;; projection idiom, e.g. asyncpg's
                           ;; `SELECT generate_series(0, 20)`). Table-free,
                           ;; constant-arg forms expand into literal-rows via
                           ;; the same materialiser the FROM-clause SRF uses.
                            (let [e (.getExpression item)]
                              (and (instance? Function e)
                                   (= "generate_series" (str/lower-case (.getName ^Function e))))))
                          table-free? (and (not params/*analysis-only?*)
                                           (nil? (.getFromItem ^PlainSelect stmt))
                                           (nil? (.getWhere ^PlainSelect stmt))
                                           (let [items (.getSelectItems ^PlainSelect stmt)]
                                             ;; Target-list SRFs use the general
                                             ;; ProjectSet lowering even when no
                                             ;; FROM relation exists. The former
                                             ;; one-item shortcut could not zip
                                             ;; multiple SRFs and skipped SQL
                                             ;; ORDER BY / OFFSET / LIMIT.
                                             (every? trivial-table-free-item? items)))
                ;; Narrow support for PG's set-returning-function idiom
                ;;   SELECT unnest(array_fill(expr, ARRAY[count]))  — N rows of expr
                ;;   SELECT unnest(ARRAY[e1,e2,e3])                 — N distinct rows
                ;; both produce `count` literal rows. Matches only fully-
                ;; constant forms (no FROM, no params); the general
                ;; table-function path is a follow-up.
                          [unnest-val unnest-count unnest-alias unnest-elts?]
                          (when (and table-free? (identical? db pre-cte-db))
                            (let [items (.getSelectItems ^PlainSelect stmt)]
                              (when (= 1 (count items))
                                (let [^SelectItem it (first items)
                                      alias-str (select-item-alias it)
                                      expr (.getExpression it)]
                                  (when (and (instance? Function expr)
                                             (= "unnest" (str/lower-case (.getName ^Function expr))))
                                    (let [params (some-> (.getParameters ^Function expr) .getExpressions)
                                          arg (when (= 1 (count params)) (first params))]
                                      (cond
                                       ;; unnest(array_fill(v, ARRAY[n])) — one distinct value repeated N times
                                        (and (instance? Function arg)
                                             (= "array_fill" (str/lower-case (.getName ^Function arg))))
                                        (let [args (some-> (.getParameters ^Function arg) .getExpressions)]
                                          (when (= 2 (count args))
                                            (let [val-expr (first args)
                                                  dim-expr (second args)]
                                              (when (instance? ArrayConstructor dim-expr)
                                                (let [dims (.getExpressions ^ArrayConstructor dim-expr)]
                                                  (when (and (= 1 (count dims))
                                                             (instance? LongValue (first dims)))
                                                    [val-expr
                                                     (.getValue ^LongValue (first dims))
                                                     (or alias-str "unnest")
                                                     false]))))))
                                       ;; unnest(ARRAY[e1,e2,...]) — emit each element as its own row
                                        (instance? ArrayConstructor arg)
                                        [(vec (.getExpressions ^ArrayConstructor arg))
                                         nil
                                         (or alias-str "unnest")
                                         true])))))))
                        ;; SELECT generate_series(...) in the target list:
                        ;; materialise the (constant-arg) SRF into literal rows
                        ;; via the shared FROM-clause table-function expander.
                        ;; nil when args aren't constant — falls through to the
                        ;; normal translator (which today errors, as before).
                          gs-materialized
                          (when (and table-free? (identical? db pre-cte-db))
                            (let [items (.getSelectItems ^PlainSelect stmt)]
                              (when (= 1 (count items))
                                (let [^SelectItem it (first items)
                                      e (.getExpression it)]
                                  (when (and (instance? Function e)
                                             (= "generate_series" (str/lower-case (.getName ^Function e))))
                                    (when-let [m (let [tf (net.sf.jsqlparser.statement.select.TableFunction. ^Function e)]
                                                   (if params/*analysis-only?*
                                                     (stmt/materialize-table-function tf nil nil {:schema schema :db db})
                                                     (stmt/materialize-table-function tf)))]
                                      (assoc m :alias (or (select-item-alias it)
                                                          (first (:aliases m))))))))))
                          literal-eval (fn [e]
                                         (cond
                                           (instance? LongValue e)    (.getValue ^LongValue e)
                                           (instance? DoubleValue e)  (.getValue ^DoubleValue e)
                                           (instance? StringValue e)  (expr/string-value-text ^StringValue e)
                                           (instance? NullValue e)    :__null__
                                           :else (str e)))
                          result (cond
                                  ;; unnest(ARRAY[e1,e2,e3]) — N rows, one per element.
                                  ;; PG flattens ALL dimensions, so for multi-dim
                                  ;; literals we route through stmt/extract-value
                                  ;; (which builds a typed PgArray, recursing on
                                  ;; nested ArrayConstructors) and read leaves via
                                  ;; pg-arr/flat-elements. literal-eval still
                                  ;; handles the scalar-only cases for the common
                                  ;; 1-D path.
                                   (and unnest-val unnest-elts?)
                                  ;; Multi-dim flatten: PG `unnest` walks
                                  ;; ALL leaves (`arrayfuncs.c:6255`).
                                  ;; Recurse into nested ArrayConstructor
                                  ;; children before evaluating each leaf
                                  ;; literal.
                                   (let [extract-leaves
                                         (fn extract-leaves [exprs]
                                           (mapcat (fn [e]
                                                     (if (instance? ArrayConstructor e)
                                                       (extract-leaves (.getExpressions ^ArrayConstructor e))
                                                       [(literal-eval e)]))
                                                   exprs))
                                         vs (vec (extract-leaves unnest-val))]
                                     {:type :select
                                      :query {:find [] :where []}
                                      :find-aliases [unnest-alias]
                                      :has-aggregates? false
                                      :has-distinct? false
                                      :in-args []
                                      :hidden-count 0
                                      :literal-rows (mapv vector vs)})

                                   unnest-val
                                   (let [;; Evaluate the fill expression once. CAST
                               ;; is the only complex form we need here;
                               ;; other literals fall back to raw text.
                                         v (cond
                                             (instance? CastExpression unnest-val)
                                             (let [c-expr ^CastExpression unnest-val
                                                   inner (.getLeftExpression c-expr)
                                                   type-str (types/normalize-sql-type-name
                                                             (str (.getColDataType c-expr)))
                                                   raw (cond
                                                         (instance? LongValue inner) (.getValue ^LongValue inner)
                                                         (instance? DoubleValue inner) (types/decimal-literal inner (.getValue ^DoubleValue inner))
                                                         (instance? StringValue inner) (expr/string-value-text ^StringValue inner)
                                                         :else (str inner))]
                                               (case (types/cast-category type-str)
                                                 :integer (long raw)
                                                 :float (double raw)
                                                 :text (str raw)
                                                 :boolean (Boolean/parseBoolean (str raw))
                                                 :date (expr/parse-timestamp-string (str raw))
                                                 :time (str raw)
                                                 :timestamp (expr/parse-timestamp-string (str raw))
                                                 raw))
                                             (instance? LongValue unnest-val) (.getValue ^LongValue unnest-val)
                                             (instance? DoubleValue unnest-val) (.getValue ^DoubleValue unnest-val)
                                             (instance? StringValue unnest-val) (expr/string-value-text ^StringValue unnest-val)
                                             :else (str unnest-val))
                                         n (long unnest-count)]
                                     {:type :select
                                      :query {:find [] :where []}
                                      :find-aliases [unnest-alias]
                                      :has-aggregates? false
                                      :has-distinct? false
                                      :in-args []
                                      :hidden-count 0
                                      :literal-rows (vec (repeat n [v]))})

                                   gs-materialized
                                   (let [{:keys [rows pg-types alias]} gs-materialized]
                                     {:type :select
                                      :query {:find [] :where []}
                                      :find-aliases [alias]
                                      :has-aggregates? false
                                      :has-distinct? false
                                      :in-args []
                                      :hidden-count 0
                                      :select-item-oids [(or (some-> ^String (first pg-types)
                                                                     types/pg-name->oid)
                                                             -1)]
                                      :literal-rows (mapv vec rows)})

                                   ;; A target-list SRF determines its row
                                   ;; count from bound values, so Parse can
                                   ;; only describe its shape. Execute reparses
                                   ;; this narrow form with *bound-params* in
                                   ;; scope and materialises the actual rows.
                                   (and table-free?
                                        (gs-single-item?
                                         (first (.getSelectItems ^PlainSelect stmt)))
                                        (pos? param-count)
                                        (nil? params/*bound-params*))
                                   {:type :select
                                    :query {:find [] :where []}
                                    :find-aliases [(or (select-item-alias
                                                        (first (.getSelectItems ^PlainSelect stmt)))
                                                       "generate_series")]
                                    :has-aggregates? false
                                    :has-distinct? false
                                    :in-args []
                                    :hidden-count 0
                                    :select-item-oids [types/oid-int4]
                                    :literal-rows []
                                    :reparse-with-bound-params? true}

                                   (and table-free?
                                        (zero? param-count)
                                        ;; Scalar subqueries need runtime
                                        ;; Datalog bindings for cardinality,
                                        ;; errors and execution snapshots;
                                        ;; the literal-row fast path would
                                        ;; freeze their result (or the result
                                        ;; variable's printed name).
                                        (not-any? (fn [^SelectItem item]
                                                    (let [expression (.getExpression item)]
                                                      (or (expr/contains-subquery? expression)
                                                          (expr/runtime-datetime-cast? expression))))
                                                  (.getSelectItems ^PlainSelect stmt))
                                        (identical? db pre-cte-db))
                         ;; Evaluate each SELECT expression as a Clojure expression
                                   (let [select-items (.getSelectItems ^PlainSelect stmt)
                                         fake-ctx (ctx/make-ctx cte-schema {} nil {:db cte-db :parse-sql parse-sql})
                                         vals-aliases
                                         (mapv (fn [^SelectItem item]
                                                 (let [expr (.getExpression item)
                                                       alias-str (select-item-alias item)
                                                       val (cond
                                                             (instance? LongValue expr) (.getValue ^LongValue expr)
                                                             (instance? DoubleValue expr) (types/decimal-literal expr (.getValue ^DoubleValue expr))
                                                            ;; Bit-string literals before StringValue —
                                                            ;; JSqlParser spells `B'1001000'` as a
                                                            ;; StringValue with prefix "B". Returning the
                                                            ;; bare digits here made `SELECT B'1001000'`
                                                            ;; a text value (issue #28) and skipped the
                                                            ;; digit validation, so `B'102'` came back as
                                                            ;; "102" instead of raising 22P02.
                                                             (pg-bits/bit-string-literal? expr)
                                                             (pg-bits/bit-string-literal-value expr)
                                                             (instance? StringValue expr) (expr/string-value-text ^StringValue expr)
                                                             (instance? NullValue expr) :__null__
                                                            ;; Bare TRUE/FALSE — JSqlParser 5.x emits a
                                                            ;; BooleanValue. Older versions emitted a
                                                            ;; Column with name "true"/"false". Return an
                                                            ;; actual Boolean so value inference reports
                                                            ;; BOOL (16), not TEXT, and value->string
                                                            ;; renders the PG text form 't'/'f'.
                                                             (instance? BooleanValue expr)
                                                             (.getValue ^BooleanValue expr)
                                                             (and (instance? net.sf.jsqlparser.schema.Column expr)
                                                                  (nil? (.getTable ^net.sf.jsqlparser.schema.Column expr))
                                                                  (#{"true" "false"}
                                                                   (some-> (.getColumnName ^net.sf.jsqlparser.schema.Column expr)
                                                                           str/lower-case)))
                                                             (Boolean/parseBoolean
                                                              (some-> (.getColumnName ^net.sf.jsqlparser.schema.Column expr)
                                                                      str/lower-case))
                                                             (instance? CaseExpression expr)
                                                             (let [_ (expr/translate-case-expr fake-ctx ^CaseExpression expr)
                                                                   in-args @(:in-args fake-ctx)
                                                                   fn-val (last in-args)]
                                                               (if fn-val (fn-val) :__null__))
                                                   ;; CAST / :: syntax
                                                             (instance? CastExpression expr)
                                                             (let [cdt (.getColDataType ^CastExpression expr)
                                                                   inner (.getLeftExpression ^CastExpression expr)
                                                                  ;; `(expr)::T` parses the operand as a
                                                                  ;; single-element ParenthesedExpressionList, which
                                                                  ;; none of the shape tests below match -- so
                                                                  ;; `(-1)::bool` fell through to `(str inner)` and
                                                                  ;; was cast as TEXT.
                                                                   inner (if (and (instance? ParenthesedExpressionList inner)
                                                                                  (= 1 (count ^ParenthesedExpressionList inner)))
                                                                           (first ^ParenthesedExpressionList inner)
                                                                           inner)
                                                                 ;; .getDataType is the BASE name ("int"); the `[]` is in
                                                                 ;; .getArrayData. (str cdt) carries the full "int[]".
                                                                   type-str (types/normalize-sql-type-name
                                                                             (str (.getDataType cdt)))
                                                                   full-str (types/normalize-sql-type-name (str cdt))
                                                                   _ (when (= :reg-oid (types/cast-category full-str))
                                                                       (params/session-dependent!))
                                                                   enum-values (when-not
                                                                                (or (contains? types/pg-name->oid full-str)
                                                                                    (contains? types/pg-name->oid type-str))
                                                                                 (params/registered-enum-values cte-db full-str))
                                                                   domain-spec (params/registered-domain-spec cte-db full-str)
                                                                   _ (when-not (pgs/sql-type-exists? cte-db full-str)
                                                                       (throw (errors/pg-error
                                                                               :undefined-object
                                                                               {:kind "type"
                                                                                :name full-str})))
                                                                   ad (.getArrayData cdt)
                                                                   array? (and ad (pos? (.size ^java.util.List ad)))
                                                                   _ (when (and array?
                                                                                (= :vector (types/cast-category type-str)))
                                                                       (throw (errors/pg-error
                                                                               :feature-not-supported
                                                                               {:message "vector arrays are not supported"})))
                                                                   raw (cond
                                                                         (instance? LongValue inner) (.getValue ^LongValue inner)
                                                                         (instance? DoubleValue inner) (types/decimal-literal inner (.getValue ^DoubleValue inner))
                                                                        ;; Before StringValue — see above. A bit
                                                                        ;; source also changes what the cast MEANS:
                                                                        ;; `B'101'::int` reinterprets the bits (5),
                                                                        ;; it does not read the digits as decimal
                                                                        ;; (101). cast-scalar already does that,
                                                                        ;; but only for a PgBit input.
                                                                         (pg-bits/bit-string-literal? inner)
                                                                         (pg-bits/bit-string-literal-value inner)
                                                                         (instance? StringValue inner) (expr/string-value-text ^StringValue inner)
                                                                        ;; NULL::t is NULL for every target type. Without
                                                                        ;; this the fallback stringified it and the cast
                                                                        ;; parsed the literal text: `NULL::bool` raised
                                                                        ;; "invalid input syntax for type boolean:
                                                                        ;; \"NULL\"" and `NULL::text` answered the STRING
                                                                        ;; 'NULL'. Only this table-free constant folder
                                                                        ;; was affected -- `SELECT NULL::bool FROM t`
                                                                        ;; goes through translate-cast-expr, which has
                                                                        ;; the same guard already.
                                                                        ;; A negative literal is a SignedExpression, not a
                                                                        ;; LongValue, so the fallback stringified it and the
                                                                        ;; cast saw TEXT. Numeric targets happen to reparse
                                                                        ;; that string, but bool must not: PostgreSQL accepts
                                                                        ;; the NUMBER `(-1)::bool` (nonzero -> true) while
                                                                        ;; rejecting the STRING `'-1'::bool`. Keep it numeric.
                                                                         (and (instance? SignedExpression inner)
                                                                              (let [ie (.getExpression ^SignedExpression inner)]
                                                                                (or (instance? LongValue ie)
                                                                                    (instance? DoubleValue ie))))
                                                                         (let [^SignedExpression se inner
                                                                               ie (.getExpression se)
                                                                               base (if (instance? LongValue ie)
                                                                                      (.getValue ^LongValue ie)
                                                                                      (types/decimal-literal
                                                                                       ie (.getValue ^DoubleValue ie)))]
                                                                           (if (= \- (.getSign se)) (- base) base))
                                                                         (instance? NullValue inner) :__null__
                                                                        ;; TRUE/FALSE reach the parser as a bare Column
                                                                        ;; (see the boolean-Column branch above), so the
                                                                        ;; fallback stringified them and `true::int`
                                                                        ;; raised "invalid input syntax for numeric".
                                                                         (instance? BooleanValue inner)
                                                                         (.getValue ^BooleanValue inner)
                                                                         (and (instance? net.sf.jsqlparser.schema.Column inner)
                                                                              (nil? (.getTable ^net.sf.jsqlparser.schema.Column inner))
                                                                              (#{"true" "false"}
                                                                               (some-> (.getColumnName ^net.sf.jsqlparser.schema.Column inner)
                                                                                       str/lower-case)))
                                                                         (Boolean/parseBoolean
                                                                          (some-> (.getColumnName ^net.sf.jsqlparser.schema.Column inner)
                                                                                  str/lower-case))
                                                                         :else (str inner))]
                                                               (cond
                                                              ;; Array-target cast: parse the canonical array text
                                                              ;; (incl. `[lo:hi]=` bounds + multi-dim) into a PgArray
                                                              ;; instead of numeric-coercing the whole string. Without
                                                              ;; this `'{1,2}'::int[]` / `'[1:3][-1:0]={{..}}'::int[]`
                                                              ;; threw "For input string".
                                                                 array?
                                                                 (if (or (nil? raw) (= :__null__ raw))
                                                                   :__null__
                                                                   (pg-arr/from-pg-text (str raw) (types/cast-array-elem-kw full-str)))
                                                                 domain-spec
                                                                 (params/cast-domain-value cte-db domain-spec raw)
                                                                 (or (nil? raw) (= :__null__ raw))
                                                                 :__null__
                                                                 enum-values
                                                                 (let [label (str raw)]
                                                                   (if (contains? enum-values label)
                                                                     (params/assert-enum-label-safe!
                                                                      cte-db full-str label)
                                                                     (throw
                                                                      (ex-info "invalid input value for enum"
                                                                               {:error :invalid-text-representation
                                                                                :enum? true :type full-str
                                                                                :value label}))))
                                                                 :else
                                                                 (sql-cast/cast-scalar
                                                                  raw full-str
                                                                  {:explicit? true
                                                                   :prefer-local-datetime? true
                                                                   :parse-timestamp expr/parse-timestamp-string})))
                                                             ;; Scalar subquery in projection —
                                                             ;; execute and take first value
                                                             (instance? ParenthesedSelect expr)
                                                             (if cte-db
                                                               (let [v (expr/translate-expr fake-ctx expr)]
                                                                 (if (or (nil? v) (= :__null__ v)) :__null__ v))
                                                               :__null__)
                                                   ;; ARRAY[…] / ARRAY[[…],[…]].
                                                   ;; `translate-expr` builds a real PgArray,
                                                   ;; which knows its element type -- so the
                                                   ;; elements canonicalise and the delimiter
                                                   ;; is the element type's typdelim. The
                                                   ;; formatter below is a SECOND renderer
                                                   ;; that did neither: it quoted every
                                                   ;; StringValue and always joined with a
                                                   ;; comma, so `ARRAY['(1,2),(3,4)'::box]`
                                                   ;; came out as
                                                   ;; `{"(1,2),(3,4)"}` here and as
                                                   ;; `{(3,4),(1,2)}` over a simple query --
                                                   ;; one protocol tested, two served. It is
                                                   ;; kept only for the no-db case, where
                                                   ;; pgjdbc's testgetBadBoolean still wants
                                                   ;; `{{1,0},{0,1}}` in the message.
                                                             (and (instance? ArrayConstructor expr) cte-db)
                                                             (let [v (expr/translate-expr fake-ctx expr)]
                                                               (if (or (nil? v) (= :__null__ v)) :__null__ v))

                                                             (instance? ArrayConstructor expr)
                                                             (let [fmt (fn fmt [e]
                                                                         (cond
                                                                           (instance? ArrayConstructor e)
                                                                           (str "{"
                                                                                (str/join ","
                                                                                          (map fmt (.getExpressions ^ArrayConstructor e)))
                                                                                "}")
                                                                           (instance? LongValue e) (str (.getValue ^LongValue e))
                                                                           (instance? DoubleValue e) (str (.getValue ^DoubleValue e))
                                                                           (instance? StringValue e)
                                                                           (str "\"" (expr/string-value-text ^StringValue e) "\"")
                                                                           (instance? NullValue e) "NULL"
                                                                           :else (str e)))]
                                                               (fmt expr))
                                                             :else (str expr))
                                                       ;; PG's naming rules, not the
                                                       ;; expression's SQL text — which is
                                                       ;; what gave `SELECT B'1001000'` the
                                                       ;; column name `B'1001000'`.
                                                       alias (or alias-str
                                                                 (stmt/figure-colname expr))]
                                                   [val alias]))
                                               select-items)]
                                     {:type :select
                                      :query {:find [] :where []}
                                      :find-aliases (mapv second vals-aliases)
                                     ;; Parse-time OID inference for the
                                     ;; Extended Query Describe path — see
                                     ;; datahike.pg.sql.oid-infer.
                                      :select-item-oids
                                      (mapv (fn [^SelectItem item]
                                              (oid/expr-oid (.getExpression item)
                                                            {:db cte-db
                                                             :schema cte-schema}))
                                            select-items)
                                      :has-aggregates? false
                                      :has-distinct? false
                                      :in-args []
                                      :hidden-count 0
                                      :literal-row (mapv first vals-aliases)})

                                   :else
                                   (translate-select ^PlainSelect stmt cte-schema cte-db))
                ;; Pass enriched db to server when the top-level catalog
                ;; materialisation or CTE processing produced a different
                ;; db from the user's original — but only if
                ;; translate-select didn't already tag a tighter
                ;; enriched-db (e.g. one containing a derived-table's
                ;; `:<alias>/*` attrs). `identical?` (reference equality)
                ;; is the right check against `orig-db` — Datahike's
                ;; `=` returns true on structurally equal DB snapshots
                ;; and would mask the distinction.
                        ;; Did translate-select tag a derived-table enriched-db
                        ;; (FROM (…) AS sub / table-fn / derived JOIN)? Captured
                        ;; BEFORE the catalog-only fallback below sets one, so we
                        ;; can tell "derived-table materialised" from "catalog
                        ;; enrichment only".
                          derived-table-edb? (some? (:enriched-db result))
                          result (if (and (nil? (:enriched-db result))
                                          (not (identical? cte-db orig-db)))
                                   (assoc result :enriched-db cte-db)
                                   result)
                          ;; CTE and derived-table rows belong to an
                          ;; execution snapshot.  Keep this distinct from
                          ;; catalog-only enrichment, whose existing execute
                          ;; path can cheaply rebuild just catalog relations.
                          result (if (or cte-materialized? derived-table-edb?)
                                   (assoc result :execution-materialization? true)
                                   result)
                        ;; Record the catalog tables so the server can
                        ;; re-resolve the enriched-db at execute (stale-
                        ;; prepared-statement fix) — but only when the
                        ;; enrichment is catalog-only. A CTE (cte-materialized?)
                        ;; or derived table (derived-table-edb?) carries
                        ;; query-scoped `:<alias>/*` attrs in :enriched-db that
                        ;; catalog re-resolution would discard, so skip those.
                          result (if (and (seq catalog-names-used)
                                          (not cte-materialized?)
                                          (not derived-table-edb?))
                                   (cond-> (assoc result :catalog-tables (vec catalog-names-used))
                                     catalog-analysis
                                     (assoc :catalog-read? true
                                            :catalog-plan (or (:plan catalog-analysis)
                                                              (when-let [children (catalog-read/lookup-plan (:query result))]
                                                                {:foreign-key-children children})))
                                     (and catalog-source
                                          (catalog/statement-stable-catalogs? catalog-names-used))
                                     (vary-meta assoc ::catalog-source catalog-source))
                                   result)
                        ;; Parameterised recursive CTEs: schema enriched at
                        ;; parse (above), but DATA must be materialised at
                        ;; Execute once `$n` is bound. Carry the specs so the
                        ;; server re-runs the rule with real params.
                          result (if (seq deferred-rec-ctes)
                                   (assoc result :deferred-recursive-ctes deferred-rec-ctes)
                                   result)]
                      (if has-full-join?
              ;; FULL JOIN: return two LEFT JOIN queries for server to combine
              ;; Query 1: already rewritten as LEFT JOIN above (all left + matched right)
              ;; Query 2: swap tables and do LEFT JOIN (all right + matched left)
                        (let [left-result (assoc result :type :select)
                    ;; Clone from original SQL and swap tables for RIGHT-side query
                              stmt2 (CCJSqlParserUtil/parse sql)
                              _ (doseq [^Join j (.getJoins ^PlainSelect stmt2)]
                                  (when (.isFull j)
                                    (let [from2 (.getFromItem ^PlainSelect stmt2)
                                          join2 (.getRightItem j)]
                                      (.setFromItem ^PlainSelect stmt2 join2)
                                      (.setRightItem j from2)
                                      (.setLeft j true)
                                      (.setFull j false))))
                              ;; The swapped half contributes ONLY the rows
                              ;; with no match: the matched ones are already
                              ;; in the first half, and pairing the halves by
                              ;; removing equal projections afterwards loses a
                              ;; right-only row that happens to look like a
                              ;; left one -- and loses duplicates outright.
                              right-result (assoc (binding [stmt/*unmatched-rows-only* true]
                                                    (translate-select ^PlainSelect stmt2 cte-schema cte-db))
                                                  :type :select)]
                          ;; A FULL JOIN is two queries whose rows are
                          ;; concatenated, so anything that has to see ALL
                          ;; the rows at once cannot be pushed into the
                          ;; halves: an aggregate was computed per half and
                          ;; answered TWICE (`count(*)` said 5 and 4 where
                          ;; PostgreSQL says 7), and LIMIT cut each half.
                          ;; Refuse those until the combination happens
                          ;; before aggregation. ORDER BY is left alone: its
                          ;; rows are right and only their order is not.
                          ;; PostgreSQL plans a FULL JOIN as a merge or a
                          ;; hash join, so its ON clause must contain an
                          ;; equality BETWEEN the relations -- or no column
                          ;; at all, `ON true` / `ON false`, which it plans
                          ;; as a cross join. Anything else, including a
                          ;; condition over one side alone (`ON (b.v IS
                          ;; NULL)`, `ON (b.k = 10)`), is 0A000 there, so it
                          ;; is 0A000 here: the nested-loop lowering could
                          ;; answer it, but answering where PostgreSQL
                          ;; refuses is its own divergence.
                          (when (or (:variable-nested-loop-join? left-result)
                                    (:variable-nested-loop-join? right-result))
                            (throw (errors/pg-error
                                    :feature-not-supported
                                    {:message (str "FULL JOIN is only supported with "
                                                   "merge-joinable or hash-joinable "
                                                   "join conditions")})))
                          (when-let [feature (cond
                                               (or (:has-aggregates? left-result)
                                                   (:has-aggregates? right-result))
                                               "an aggregate over a FULL JOIN"
                                               (or (:has-distinct? left-result)
                                                   (:has-distinct? right-result))
                                               "DISTINCT over a FULL JOIN"
                                               (or (:limit left-result) (:offset left-result))
                                               "LIMIT or OFFSET over a FULL JOIN")]
                            (throw (errors/pg-error :feature-not-supported
                                                    {:feature feature})))
                          (cond-> {:type :full-join
                                   :left-query left-result
                                   :right-query right-result
                                   :find-aliases (:find-aliases result)}
                            (or cte-materialized?
                                (:execution-materialization? left-result)
                                (:execution-materialization? right-result))
                            (assoc :execution-materialization? true)))
              ;; Regular SELECT (possibly with LEFT JOIN from RIGHT rewrite)
                        (cond-> (assoc result :type :select)
                          (= :bound-working (:kind (first deferred-rec-ctes)))
                          (-> (assoc :bound-working (first deferred-rec-ctes))
                              (dissoc :deferred-recursive-ctes :execution-materialization? :enriched-db)))))

                    ;; PostgreSQL's `TABLE relation` is exactly the
                    ;; shorthand `SELECT * FROM relation`. JSqlParser gives
                    ;; it a dedicated Select subtype, so lower it into the
                    ;; existing SELECT path rather than maintaining a second
                    ;; relation scanner/executor.
                    (instance? TableStatement stmt)
                    (parse-sql (str "SELECT * FROM "
                                    (.getTable ^TableStatement stmt))
                               schema db)

                    (instance? ParenthesedSelect stmt)
                    (let [inner (.getSelect ^ParenthesedSelect stmt)]
                      (cond
                        (instance? PlainSelect inner)
                        (let [result (translate-select ^PlainSelect inner schema db)]
                          (cond-> (assoc result :type :select)
                            (not (identical? db orig-db)) (assoc :enriched-db db)))

                        (instance? Values inner)
                        (stmt/translate-values inner schema db stmt)

                        :else
                        {:type :error :message (str "Unsupported nested select: " (type inner))}))

                    (instance? Values stmt)
                    (stmt/translate-values stmt schema db)

          ;; UNION / UNION ALL / INTERSECT / EXCEPT
                    (instance? SetOperationList stmt)
                    (let [^SetOperationList sol stmt
                          selects (.getSelects sol)
                          ;; JSqlParser attaches an unparenthesized trailing
                          ;; LIMIT/OFFSET to the final PlainSelect when the set
                          ;; operation has no ORDER BY. PostgreSQL applies that
                          ;; tail to the combined set. Parenthesized members
                          ;; retain their own local clauses.
                          ^PlainSelect tail-select
                          (when (instance? PlainSelect (last selects))
                            (last selects))
                          tail-limit (some-> tail-select .getLimit .getRowCount)
                          tail-offset (some-> tail-select .getOffset .getOffset)
                          lift-tail-limit? (and (nil? (.getLimit sol)) tail-limit)
                          lift-tail-offset? (and (nil? (.getOffset sol)) tail-offset)
                          limit-expr (or (some-> sol .getLimit .getRowCount)
                                         tail-limit)
                          offset-expr (or (some-> sol .getOffset .getOffset)
                                          tail-offset)
                          operations (.getOperations sol)
                ;; Parse each sub-select
                          sub-results-raw
                          (mapv (fn [s]
                                  (let [s (loop [s s]
                                            (if (instance? ParenthesedSelect s)
                                              (recur (.getSelect ^ParenthesedSelect s))
                                              s))]
                                    (cond
                                      (instance? PlainSelect s)
                                      (translate-select ^PlainSelect s schema db)
                                      (instance? Values s)
                                      (stmt/translate-literal-values s schema db)
                                      :else
                                      {:type :error
                                       :sqlstate "0A000"
                                       :message (str "Unsupported set operation member: "
                                                     (type s))})))
                                selects)
                          ;; Parenthesized set-operation members are nested
                          ;; SetOperationLists. They are not executable
                          ;; leaves yet: retaining an :error placeholder here
                          ;; lets exec-set-operation pass a nil query to
                          ;; Datahike, which leaks as an XX000 parse failure.
                          _ (when-let [error (some #(when (= :error (:type %)) %)
                                                   sub-results-raw)]
                              (throw (errors/pg-error
                                      :feature-not-supported
                                      {:message (:message error)})))
                          ;; Do not mutate the AST: it is shared by the AST
                          ;; cache, and removing its tail made a later prepared
                          ;; execution silently lose LIMIT/OFFSET. Translate
                          ;; first, then lift only the unparenthesized final
                          ;; member's post-processing into the combined plan.
                          sub-results
                          (if (or lift-tail-limit? lift-tail-offset?)
                            (update sub-results-raw (dec (count sub-results-raw))
                                    #(cond-> %
                                       lift-tail-limit? (dissoc :limit :sql-limit :project-limit)
                                       lift-tail-offset? (dissoc :offset :sql-offset :project-offset)))
                            sub-results-raw)
                          op-kind (fn [op]
                                    (cond
                                      (instance? UnionOp op)
                                      (if (.isAll ^UnionOp op) :union-all :union)
                                      (instance? IntersectOp op)
                                      (if (.isAll ^IntersectOp op) :intersect-all :intersect)
                                      (instance? ExceptOp op)
                                      (if (.isAll ^ExceptOp op) :except-all :except)
                                      :else :unknown))
                          operation-kinds (mapv op-kind operations)
                          ;; The executor historically combines every branch
                          ;; using the first operation. A mixed flat chain
                          ;; would therefore return plausible but incorrect
                          ;; rows.
                          _ (when (and (seq operation-kinds)
                                       (not (apply = operation-kinds)))
                              (throw (errors/pg-error
                                      :feature-not-supported
                                      {:message "mixed set operations are not implemented"})))
                          _ (when (and (some #(not= :union-all %) operation-kinds)
                                       (some #{types/oid-vector}
                                             (mapcat :select-item-oids
                                                     sub-results)))
                              (throw (errors/pg-error
                                      :feature-not-supported
                                      {:message (str "set operations that deduplicate "
                                                     "vector values are not supported")})))
                          set-limit (when limit-expr
                                      (let [value (stmt/extract-value limit-expr schema db)]
                                        (when-not (params/param-ref? value)
                                          (when (and (some? value) (not (integer? value)))
                                            (throw (errors/pg-error
                                                    :feature-not-supported
                                                    {:detail (str "LIMIT expression is not supported: "
                                                                  limit-expr)})))
                                          (when (and (integer? value) (neg? value))
                                            (throw (errors/pg-error
                                                    :invalid-row-count-in-limit-clause
                                                    {:message "LIMIT must not be negative"})))
                                          value)))
                          set-offset (when offset-expr
                                       (let [value (stmt/extract-value offset-expr schema db)]
                                         (when-not (params/param-ref? value)
                                           (when (and (some? value) (not (integer? value)))
                                             (throw (errors/pg-error
                                                     :feature-not-supported
                                                     {:detail (str "OFFSET expression is not supported: "
                                                                   offset-expr)})))
                                           (when (and (integer? value) (neg? value))
                                             (throw (errors/pg-error
                                                     :invalid-row-count-in-result-offset-clause
                                                     {:message "OFFSET must not be negative"})))
                                           value)))
                          ;; The top-level executor retains its historical
                          ;; first-op field; nested consumers inspect the full
                          ;; vector and reject shapes they cannot preserve.
                          op-type (case (first operation-kinds)
                                    :intersect-all :intersect
                                    :except-all :except
                                    (first operation-kinds))
                          ;; The trailing ORDER BY belongs to the WHOLE set
                          ;; operation, not to its last member, and it was
                          ;; being dropped: `… EXCEPT … ORDER BY 1` came back
                          ;; in whatever order set/difference produced, and
                          ;; `ORDER BY 1 DESC` was ignored outright.
                          ;;
                          ;; Resolved here against the FIRST member's output
                          ;; names, which is what PostgreSQL sorts by, into the
                          ;; [idx dir nulls] triples null-safe-order-cmp takes.
                          set-order-by
                          (let [obes (.getOrderByElements sol)
                                aliases (vec (:find-aliases (first sub-results)))]
                            (when (seq obes)
                              (vec (mapcat
                                    (fn [^OrderByElement obe]
                                      (let [e (.getExpression obe)
                                            idx (cond
                                                  (instance? LongValue e)
                                                  (dec (.getValue ^LongValue e))
                                                  (instance? Column e)
                                                  (let [nm (.getColumnName ^Column e)]
                                                    (first (keep-indexed
                                                            (fn [i a] (when (= a nm) i))
                                                            aliases)))
                                                  :else nil)
                                            nulls (condp = (str (.getNullOrdering obe))
                                                    "NULLS_FIRST" :first
                                                    "NULLS_LAST"  :last
                                                    nil)]
                                        (when (and idx (nat-int? idx))
                                          [idx (if (.isAsc obe) :asc :desc) nulls])))
                                    obes))))]
                      (cond-> {:type :set-operation
                               :op op-type
                               :set-ops operation-kinds
                               :sub-results sub-results
                               :runtime-subqueries?
                               (boolean (some :runtime-subqueries? sub-results))}
                        (seq set-order-by) (assoc :sql-order-by set-order-by)
                        (some? set-limit) (assoc :sql-limit set-limit)
                        (some? set-offset) (assoc :sql-offset set-offset)
                        (or cte-materialized?
                            (some :execution-materialization? sub-results))
                        (assoc :execution-materialization? true)
                       ;; Top-level catalog materialisation propagates
                       ;; to the server's set-operation executor via
                       ;; :enriched-db — each sub-query runs against it.
                        (not (identical? db orig-db))
                        (assoc :enriched-db db)))

          ;; EXPLAIN (non-ANALYZE): expose the actual lowered Datahike query.
                    (instance? ExplainStatement stmt)
                    (let [inner-sql (:inner explain)
                          inner (when inner-sql
                                  (binding [params/*nested-parse?* true]
                                    (parse-sql inner-sql schema db)))]
                      (cond
                        (nil? inner-sql)
                        {:type :error :message "invalid EXPLAIN statement" :sqlstate "42601"}
                        (= :error (:type inner)) inner
                        (not (contains? #{:select :set-operation} (:type inner)))
                        {:type :error
                         :message "EXPLAIN currently supports SELECT statements only"
                         :sqlstate "0A000"}
                        :else
                        {:type :select
                         :query {:find [] :where []}
                         :find-aliases ["QUERY PLAN"]
                         :select-item-oids [types/oid-text]
                         :has-aggregates? false
                         :has-distinct? false
                         :in-args []
                         :hidden-count 0
                         ;; This is deliberately a truthful engine plan,
                         ;; not a fabricated PostgreSQL Seq Scan tree.
                         :literal-row [(str "Datahike Query " (pr-str (explain-artifact inner)))]}))

          ;; INSERT
                    (instance? Insert stmt)
                    (let [result (binding [assignment-target/*omitted-bounds* target-annotations]
                                   (translate-insert ^Insert stmt schema db))]
                      (cond-> result
                        system-override (assoc :override-system? true)
                        (not (identical? db orig-db)) (assoc :enriched-db db)
                        (or cte-materialized?
                            (:execution-materialization? result)
                            (get-in result [:insert-source :source
                                            :execution-materialization?]))
                        (assoc :execution-materialization? true)))

          ;; UPDATE
                    (instance? Update stmt)
                    (let [result (binding [assignment-target/*omitted-bounds* target-annotations]
                                   (translate-update ^Update stmt schema db))]
                      (cond-> result
                        (not (identical? db orig-db)) (assoc :enriched-db db)
                        (or cte-materialized? (:execution-materialization? result))
                        (assoc :execution-materialization? true)
                      ;; UPDATE/DELETE re-translate their WHERE at EXECUTE
                      ;; time, outside this binding, so the CTE namespace
                      ;; map has to travel on the parsed map. Without it
                      ;; the re-translation resolves a CTE reference to
                      ;; the base table — which is how
                      ;; `WITH t AS (…) DELETE FROM t WHERE id IN
                      ;; (SELECT id FROM t)` deleted the real rows.
                        (seq cte-ns-map) (assoc :cte-namespaces cte-ns-map)))

          ;; DELETE
                    (instance? Delete stmt)
                    (let [result (translate-delete ^Delete stmt schema)]
                      (cond-> result
                        (not (identical? db orig-db)) (assoc :enriched-db db)
                        (or cte-materialized? (:execution-materialization? result))
                        (assoc :execution-materialization? true)
                        (seq cte-ns-map) (assoc :cte-namespaces cte-ns-map)))

          ;; CREATE VIEW
                    (instance? CreateView stmt)
                    (translate-create-view ^CreateView stmt schema db)

          ;; CREATE TABLE
                    (instance? CreateTable stmt)
                    (if (.getSelect ^CreateTable stmt)
                      (translate-create-table-as ^CreateTable stmt schema db)
                      ;; preprocess-sql lifted any PARTITION BY clause out
                      ;; for the parser; the executor decides what it means.
                      (let [plan (ddl/translate-create-table ^CreateTable stmt db)
                            options (:options identity-options)
                            tokens (cls/tokenize-all sql)
                            partition-by (rw/partition-by-clause tokens)
                            qualified-parents (when (seq (:inherits plan))
                                                (rw/qualified-inheritance-parents tokens))]
                        (cond-> plan
                          (seq qualified-parents)
                          (assoc :qualified-inheritance-parents qualified-parents)
                          (seq options)
                          (assoc :identity-options (update-keys options unquote-ident))
                          partition-by
                          (assoc :partition-by (:strategy partition-by)))))

          ;; DROP TABLE / DROP SEQUENCE
                    (instance? Drop stmt)
                    (let [^Drop d stmt
                          drop-type (when-let [t (.getType d)] (str/lower-case t))
                          obj-name (-> d .getName .getName)
                          cascade? (boolean (some #(= "cascade" (str/lower-case (str %))) (.getParameters d)))]
                      (case drop-type
                        "sequence" (let [schema (some-> d .getName .getSchemaName unquote-ident)]
                                     (cond-> {:type :ddl-drop-sequence
                                              :seq-name (unquote-ident obj-name)
                                              :if-exists? (.isIfExists d)
                                              :cascade? cascade?}
                                       schema (assoc :seq-schema schema)))
                        "index" {:type :ddl-drop-index
                                 :name (unquote-ident obj-name)
                                 :index-schema (some-> d .getName .getSchemaName unquote-ident)
                                 :if-exists? (.isIfExists d)}
                        "view" {:type :ddl-drop-view
                                :view-name (unquote-ident obj-name)
                                :if-exists? (.isIfExists d)
                                :cascade? cascade?}
                        {:type :ddl-drop :table obj-name
                         :table-schema (some-> d .getName .getSchemaName unquote-ident)
                         :if-exists? (.isIfExists d)
                         :cascade? cascade?}))

          ;; COMMIT (JSqlParser AST)
                    (instance? Commit stmt)
                    {:type :system :system-type :commit}

          ;; SAVEPOINT name
                    (instance? SavepointStatement stmt)
                    {:type :savepoint :name (.getSavepointName ^SavepointStatement stmt)}

          ;; ROLLBACK [TO SAVEPOINT name] / ROLLBACK WORK
                    (instance? RollbackStatement stmt)
                    (if (.isUsingSavepointKeyword ^RollbackStatement stmt)
                      {:type :rollback-to-savepoint :name (.getSavepointName ^RollbackStatement stmt)}
                      {:type :system :system-type :rollback})

          ;; CREATE INDEX. Ordinary B-tree declarations remain compatibility
          ;; no-ops, but retain the native AST detail required to materialize
          ;; pgvector HNSW secondary indices at execution time.
                    (instance? CreateIndex stmt)
                    (let [^CreateIndex ci stmt
                          idx (.getIndex ci)
                          table-schema (some-> (.getTable ci) .getSchemaName unquote-ident)
                          column-specs
                          (mapv (fn [^Index$ColumnParams column]
                                  {:name (unquote-ident (.getColumnName column))
                                   :params (mapv (comp str/lower-case str)
                                                 (or (.getParams column) []))})
                                (or (.getColumnWithParams idx) []))]
                      (cond-> {:type :ddl-create-index
                               :name (some-> (.getName idx) unquote-ident)
                               :table (some-> (.getTable ci) .getName unquote-ident)
                               :method (some-> (.getUsing idx) str/lower-case)
                               :unique? (= "UNIQUE" (some-> (.getType idx) str/upper-case))
                               :if-not-exists? (.isUsingIfNotExists ci)
                               :columns (if (seq column-specs)
                                          (mapv :name column-specs)
                                          (mapv (comp unquote-ident str)
                                                (or (.getColumnsNames idx) [])))
                               :column-specs column-specs
                               :tail-parameters (mapv str (or (.getTailParameters ci) []))
                               :options (create-index-options ci)}
                        table-schema (assoc :table-schema table-schema)
                        index-declaration (merge (select-keys index-declaration [:predicate :concurrently? :expression-keys]))))

          ;; ALTER TABLE — extract operations for ADD COLUMN support
                    (instance? Alter stmt)
                    (let [^Alter alter-stmt stmt
                          table-name (unquote-ident (.getName (.getTable alter-stmt)))
                          expressions (.getAlterExpressions alter-stmt)
                          using-expressions (rw/alter-type-using-expressions sql)
                          ops (mapv (fn [^AlterExpression exp]
                                      (let [op (str (.getOperation exp))]
                                        (cond
                                ;; ADD COLUMN
                                          (and (= op "ADD")
                                               (seq (.getColDataTypeList exp))
                                               (or (.hasColumn exp)
                                                   (nil? (.getIndex exp))))
                                          {:op :add-column
                                           :columns (mapv alter-added-column (.getColDataTypeList exp))}
                                ;; ADD [CONSTRAINT name] PRIMARY KEY / UNIQUE —
                                ;; Bare keys use getPkColumns/getUkColumns.
                                ;; Named UNIQUE constraints also carry the index name.
                                          (= op "ADD")
                                          (let [idx (.getIndex exp)
                                                idx-type (some-> idx .getType str/upper-case)
                                                pk-cols (seq (.getPkColumns exp))
                                                uk-cols (seq (.getUkColumns exp))]
                                            (cond
                                              (or pk-cols (= idx-type "PRIMARY KEY"))
                                              {:op :add-primary-key
                                               :columns (mapv unquote-ident
                                                              (or pk-cols (.getColumnsNames idx)))}
                                              (or uk-cols (= idx-type "UNIQUE"))
                                              {:op :add-unique
                                               :name (unquote-ident (or (.getUkName exp) (some-> idx .getName)))
                                               :options (into (mapv str (.getConstraints exp))
                                                              (concat (.getParameters exp)
                                                                      (some-> idx .getIndexSpec)))
                                               :columns (mapv unquote-ident
                                                              (or uk-cols (.getColumnsNames idx)))}
                                              ;; CHECK and FOREIGN KEY ride
                                              ;; along in getIndex as the same
                                              ;; CheckConstraint /
                                              ;; ForeignKeyIndex nodes CREATE
                                              ;; TABLE gets, so `ddl/alter-added-
                                              ;; constraint` reads them the one
                                              ;; way. They used to fall through
                                              ;; to `{:op :add-constraint}`,
                                              ;; which nothing consumed: the
                                              ;; statement answered ALTER TABLE
                                              ;; and added no constraint.
                                              :else
                                              (or (ddl/alter-added-constraint exp)
                                                  {:op :add-constraint})))
                                ;; DROP COLUMN
                                          (and (= op "DROP") (.getColumnName exp))
                                          {:op :drop-column
                                           :name (unquote-ident (.getColumnName exp))
                                           :if-exists? (.isUsingIfExists exp)
                                           :cascade? (boolean
                                                      (some #(= "cascade" (str/lower-case (str %)))
                                                            (.getParameters exp)))}
                                          (= op "RENAME_TABLE")
                                          (throw (errors/pg-error
                                                  :feature-not-supported
                                                  {:message "ALTER TABLE RENAME is not supported"}))
                                ;; RENAME COLUMN
                                          (= op "RENAME")
                                          {:op :rename-column
                                           :old-name (unquote-ident (.getColumnOldName exp))
                                           :new-name (unquote-ident (.getColumnName exp))}
                                ;; DROP CONSTRAINT. This fell into the
                                ;; compatibility no-op below, which was
                                ;; harmless while ALTER could not ADD a
                                ;; constraint either -- now a constraint
                                ;; can be added and never removed, so
                                ;; rows PostgreSQL accepts are refused
                                ;; forever.
                                          (and (= op "DROP")
                                               (.getConstraintName exp))
                                          {:op :drop-constraint
                                           :name (unquote-ident (.getConstraintName exp))
                                           :if-exists? (.isUsingIfExists exp)}
                                ;; Other DROP forms remain compatibility no-ops.
                                          (= op "DROP") {:op :drop}
                                ;; VALIDATE CONSTRAINT c. JSqlParser gives
                                ;; it no operation and no constraint name,
                                ;; so it fell into the `:other` no-op below
                                ;; and answered ALTER TABLE even for a
                                ;; constraint that does not exist. Every
                                ;; constraint here is already validated --
                                ;; NOT VALID is refused -- so the statement
                                ;; is a no-op once the name resolves, which
                                ;; is also what PostgreSQL does for an
                                ;; already-valid one.
                                          (re-matches #"(?i)\s*VALIDATE\s+CONSTRAINT\s+(\S+)\s*"
                                                      (str exp))
                                          {:op :validate-constraint
                                           :name (unquote-ident
                                                  (second (re-matches
                                                           #"(?i)\s*VALIDATE\s+CONSTRAINT\s+(\S+)\s*"
                                                           (str exp))))}
                                          (= op "ALTER")
                                          (or (when-let [change (alter-column-nullability exp)]
                                                (cond-> change (.isUseOnly alter-stmt) (assoc :only? true)))
                                              (alter-column-default exp)
                                              (alter-column-type exp using-expressions)
                                              {:op :other :raw (str exp)})
                                          :else {:op :other :raw (str exp)})))
                                    expressions)]
                      {:type :ddl-alter :table table-name
                       :table-schema (some-> alter-stmt .getTable .getSchemaName unquote-ident)
                       :operations ops})

                    :else
                    {:type :error :message (str "Unsupported SQL statement: " (type stmt))}))]
            (if (map? result) (attach-params result) result)))) ; close :else let, binding, cond, outer let
      (catch Exception e
        ;; This catch swallows the stack trace of EVERY translation
        ;; failure, and the message alone is often useless -- a bare
        ;; `class java.lang.String cannot be cast to class
        ;; clojure.lang.IFn` says nothing about which of thousands of
        ;; lines produced it. Opt-in, off unless asked for:
        ;;   (System/setProperty "pgdh.trace" "1")
        (when (System/getProperty "pgdh.trace")
          (.printStackTrace e))
         ;; Resolve the exception structurally: throw sites may carry
         ;; either :sqlstate (legacy / explicit override) or :error
         ;; (structured category). The errors namespace knows how to
         ;; map both to a (sqlstate, message, fields) tuple.
        (when-let [n (param-number-overflow e sql)]
          (throw n))
        (when-let [n (jsqlparser-syntax-error e)]
          (throw n))
        (let [data (ex-data e)
              [classified-code classified-msg classified-fields]
              (errors/classify-exception e)
               ;; Only prepend "SQL parse error:" when neither :sqlstate
               ;; nor a registered :error category was set — those came
               ;; from a real SQL-shape failure where the prefix is
               ;; useful diagnostic context. Structured throws already
               ;; produce PG-shaped messages.
              structured? (or (:sqlstate data)
                              (and (:error data)
                                   (contains? errors/error-categories
                                              (:error data))))
              msg (if structured?
                    classified-msg
                    (str "SQL parse error: " classified-msg))]
          {:type :error
           :message msg
           :sqlstate classified-code
           :error-fields classified-fields})))))

(defn- literal-upsert [{:keys [shape rows]} schema db clock-read? cache-key]
  (when (and cache-key (instance? datahike.db.DB db) (= :write (:schema-flexibility (dbi/-config db)))
             (empty? params/*temp-table-map*) (nil? params/*session-relations*)
             (not params/*analysis-only?*) (not params/*nested-parse?*))
    (let [key (assoc cache-key 1 [::upsert shape])
          program (or (cache-get *parse-cache* key)
                      (let [session? (atom false)
                            p (binding [stmt/*compile-upsert-values?* true
                                        params/*session-dependent?* session?]
                                (parse-sql* shape schema db))]
                        (when (and (:upsert-values p) (cacheable-parse? p)
                                   (not (:override-system? p)) (not @session?) (not @clock-read?))
                          (cache-put! *parse-cache* key
                                      (merge (:upsert-values p) (select-keys p [:returning :alias]))))))]
      (when program
        (try (stmt/bind-upsert-values program rows db)
             ;; Let the ordinary parser report invalid input on its original SQL.
             (catch Exception e
               (when (= "57014" (first (errors/classify-exception e))) (throw e))
               nil))))))

(defn- templated-parse
  "Lexical INSERT-VALUES fast path. Returns a parsed result on
   success, or nil if the templater rejected the SQL (caller falls
   through to parse-sql*).

   Two-tier fast path:

   1. Templater turns `INSERT INTO t (a, b) VALUES (1, 'x')` into
      `INSERT INTO t (a, b) VALUES (?, ?)` and captures the literals.
   2. We look up the templated SQL in the parse-sql result LRU.
      First row of an INSERT shape misses, falls through to
      parse-sql* (which produces a placeholder-shape parsed map with
      ParamRefs in row-attrs and outer entity-maps), and stores
      that in the result cache.
   3. Subsequent rows of the same shape hit the cache and run only
      `typed-substitute` — coerce-aware ParamRef substitution
      keyed on the column's `:db/valueType`. ~10 µs/row vs ~400 µs
      for translate-insert per call.

   Literal upserts bind an immutable target and conflict descriptor.

   Skip-conditions:
     - non-INSERT or INSERT … SELECT shapes (template-insert-sql
       returns nil),
     - SQL with existing `?` / `$N` placeholders (would scramble
       param indices),
     - empty literal capture (no win),
     - any literal token the parser can't safely reduce."
  [^String sql schema db clock-read? cache-key]
  (when (nil? params/*bound-params*)
    (when-not (params/has-param-marker? sql)
      (when-let [tem (template/template-insert-sql sql)]
        (if (:rows tem)
          (literal-upsert tem schema db clock-read? cache-key)
          (when (seq (:literals tem))
            (let [bound (mapv template/parse-literal-token (:literals tem))]
              (when-not (some template/templater-fail? bound)
                (try
                  (let [tem-sql (:templated tem)
                        cache (when (cacheable-sql-size? (:templated tem)) *parse-cache*)
                        cache-key (when cache (translation-cache-key tem-sql schema db))
                        placeholder-parsed
                        (or (when cache (cache-get cache cache-key))
                            (let [p (parse-sql* tem-sql schema db)]
                              (when (and cache (not @clock-read?) (cacheable-parse? p))
                                (cache-put! cache cache-key p))
                              p))]
                    (when (and placeholder-parsed
                               (= :insert (:type placeholder-parsed))
                               (not (contains? placeholder-parsed :insert-assignment-plans))
                               (vector? (:tx-data placeholder-parsed)))
                    ;; Enrich the schema with pg metadata (NUMERIC(p,s)
                    ;; scale, array-elem) so the fast-path literal coercion
                    ;; rounds/pads numerics to their declared scale — same as
                    ;; translate-insert's slow path. Memoised per schema.
                      (when-let [substituted (template/typed-substitute
                                              placeholder-parsed
                                              (:literals tem)
                                              (stmt/enrich-schema-with-pg-array-meta schema db))]
                      ;; Reset placeholder counts on the substituted result
                      ;; — pgjdbc parsed the ORIGINAL SQL (no `?`) and pre-
                      ;; sized its SimpleParameterList for that. If we
                      ;; report the templated form's `:param-count 1` via
                      ;; describeParams, the wire-layer ParameterDescription
                      ;; carries one OID and pgjdbc's `setResolvedType(0,…)`
                      ;; ArrayIndex-OOBs on its 0-length internal array.
                      ;; The templated SQL's placeholders are already bound
                      ;; (typed-substitute resolved them); from the client's
                      ;; perspective there are no params to describe.
                        (assoc substituted
                               :param-count 0
                               :param-oids {}))))
                  (catch Throwable _ nil))))))))))

(def ^:private unsupported-op-chars
  "Characters that can only appear in an OPERATOR position and that we
   have no operator for.

   `#` is PG's integer/bit XOR and the `#>` / `#>>` / `#-` jsonb path
   operators. `$` outside a `$N` placeholder or a `$…$` dollar-quoted
   string is not valid PG syntax at all.

   Neither is legal inside an unquoted PG identifier, but JSqlParser's
   lexer accepts both there — so `SELECT 42#` parsed as a COLUMN named
   `42#`, resolved to nothing, and answered zero rows instead of the
   syntax error PostgreSQL raises (issue #29). Catching it lexically
   also keeps a future `#` operator honest: the check is over `:op`
   tokens, so it disappears the moment one is implemented."
  #{\$})

(defn- unsupported-operator-error
  "An `{:type :error}` map when `sql` uses unsupported or malformed
   operator syntax, else nil.

   The tokeniser already excludes string literals, dollar-quoted
   strings, quoted identifiers and comments, and classifies `$N` as
   :param — so only a genuine operator position reaches here. Gated on
   a substring test first: tokenising every statement would put a scan
   on the hot path for a case that essentially never fires."
  [^String sql]
  (when (or (<= 0 (.indexOf sql "#"))
            (<= 0 (.indexOf sql "$"))
            (re-find #"(?i)\bxor\b" sql))
    (let [tokens (vec (remove #(= :comment (:type %)) (cls/tokenize-all sql)))
          clause-keywords #{"select" "from" "where" "group" "order" "having"
                            "limit" "offset" "join" "on" "as" "when" "then"
                            "else" "end" "and" "or" "not" "in" "is" "by"}
          raw-xor-infix? (fn [idx]
                           (let [prev (nth tokens (dec idx) nil)
                                 next (nth tokens (inc idx) nil)
                                 keyword? #(and (= :ident (:type %))
                                                (contains? clause-keywords
                                                           (str/lower-case (:text %))))]
                             (and prev next
                                  (not (keyword? prev))
                                  (not (keyword? next))
                                  (not (and (= :punct (:type prev))
                                            (contains? #{"(" "[" "{" "," ";"}
                                                       (:text prev))))
                                  (not (and (= :punct (:type next))
                                            (contains? #{")" "]" "}" "," ";"}
                                                       (:text next)))))))
          xor-infix? (fn [idx]
                       (let [prev (nth tokens (dec idx) nil)
                             next (nth tokens (inc idx) nil)]
                         (and prev next
                              (not (and (= :punct (:type prev))
                                        (contains? #{"(" "[" "{" "," ";"}
                                                   (:text prev))))
                              (not (= :op (:type prev)))
                              (not (and (= :punct (:type next))
                                        (contains? #{")" "]" "}" "," ";"}
                                                   (:text next))))
                              ;; Unary signs are valid starts; another # or
                              ;; a binary operator is not.
                              (not (and (= :op (:type next))
                                        (not (contains? #{"+" "-" "~"}
                                                        (:text next))))))))
          unclosed-dollar (first (filter #(and (:dollar-quoted? %)
                                               (false? (:closed? %)))
                                         tokens))
          bad (first
               (keep-indexed
                (fn [idx {:keys [type text] :as token}]
                  (when (or (and (= :ident type)
                                 (= "xor" (str/lower-case text))
                                 (raw-xor-infix? idx))
                            (and (= :op type)
                                 (or (some unsupported-op-chars text)
                                     (and (= "#" text) (not (xor-infix? idx)))
                                     (and (str/includes? text "#")
                                          (not (contains? #{"#" "#>" "#>>" "<#>"} text))))
                                 (not (contains? #{"#>" "#>>"} text))))
                    token))
                tokens))]
      (when (or unclosed-dollar bad)
        {:type :error
         :sqlstate "42601"
         :message (if unclosed-dollar
                    "unterminated dollar-quoted string"
                    (str "syntax error at or near \"" (:text bad) "\""))}))))

(defn simple-query-param-error
  "An `{:type :error}` map when `sql` uses a `$N` placeholder in the
   SIMPLE query protocol, else nil.

   Simple Query has no Bind step, so there is nothing a placeholder
   could refer to and PostgreSQL raises 42P02. We used to translate the
   statement anyway and let the unresolved placeholder reach the client:
   `SELECT $1` answered with the internal ParamRef record rendered as
   `{\"idx\":1}` — leaking a representation detail as if it were data.

   Only reachable from the simple path; the extended path resolves
   placeholders at Bind. Gated on an indexOf so statements without a
   `$` never pay for tokenising, and driven off the tokeniser's `:param`
   classification so a `$` inside a string, a dollar-quoted body or a
   quoted identifier doesn't count."
  [^String sql]
  (when (and (<= 0 (.indexOf sql "$"))
             ;; PREPARE/EXECUTE are the SQL-level prepared-statement
             ;; commands: `PREPARE p AS SELECT $1` is a placeholder in a
             ;; TEMPLATE, bound later by EXECUTE, and is legal in Simple
             ;; Query exactly as it is in PG.
             ;;
             ;; A function body is the same thing. `CREATE FUNCTION
             ;; f(int) RETURNS int RETURN $1 + 1` binds its $1 per call,
             ;; and the SQL-standard `RETURN expr` form leaves it BARE in
             ;; the statement text -- unlike `AS $$ ... $$`, where the
             ;; tokeniser sees a dollar-quoted string and no parameter at
             ;; all. So the two spellings of one function disagreed, and
             ;; the standard one was a 42P02.
             (not (contains? #{:prepare :execute-prepared :deallocate
                               :create-function :create-function-sql}
                             (:kind (cls/classify sql)))))
    (when-let [p (first (filter #(= :param (:type %)) (cls/tokenize-all sql)))]
      {:type :error
       :sqlstate "42P02"
       :message (str "there is no parameter " (:text p))})))

(defn parse-sql
  "Parse a SQL statement and return a translation result.

   Returns one of:
     {:type :select :query <datalog-map> :find-aliases [...] ...}
     {:type :insert :tx-data [...] :count N}
     {:type :update :table str :ns str :assignments [...] :where-expr expr}
     {:type :delete :table str :ns str :where-expr expr}
     {:type :ddl-create :tx-data [...]}
     {:type :system :system-type keyword}
     {:type :error :message str}

   Optional db parameter enables subquery execution during translation.

   Three cache levels stack:
     - **Result cache** (`*parse-cache*`) — for SQL strings re-issued
       verbatim (pgjdbc unnamed prepared statements, ORM select-by-id).
     - **Lexical INSERT-VALUES templating** + AST cache — for `INSERT
       INTO t [(cols)] VALUES (lit, …)` shapes the literals are
       captured, the SQL is normalised to `(? , …)`, and the resulting
       AST is reused across all rows of the same shape. Translation
       still runs per row with `*bound-params*` bound so JdbcParameter
       nodes resolve to concrete values inline (no ParamRef closure
       captures).
     - **AST cache** (`*ast-cache*`) — covers everything else that
       hits JSqlParser, repeated or not."
  ([^String sql schema] (parse-sql sql schema nil))
  ([^String sql schema db] (parse-sql sql schema db false))
  ([^String sql schema db execution-inputs?]
   (let [clock-read? (volatile! false)
         outer-clock-read datetime-in/*on-clock-read*]
   ;; A row scope (row-eval) belongs to this statement only: a subquery
   ;; parsed from here on sees the row as an outer relation.
     (binding [catalog-read/*execution-inputs?* execution-inputs?
               datetime-in/*on-clock-read* (fn []
                                             (vreset! clock-read? true)
                                             (when outer-clock-read (outer-clock-read)))
               params/*statement-row-scope-tables* params/*row-scope-tables*
               params/*row-scope-tables* nil
             ;; Enter before catalog/WITH/derived lowering, and inherit the
             ;; mode through every nested parse. Cache identity includes it.
               params/*analysis-only?* (boolean
                                        (or params/*analysis-only?*
                                            (when-let [explain (explain-prefix sql)]
                                              (not (:analyze? explain)))))]
       (let [;; A parse made under *from-bindings* (correlated subquery / LATERAL
         ;; per-row eval) resolves outer column refs to ROW-SPECIFIC constants,
         ;; so it must neither be served from nor written to the shared result
         ;; cache. Bypass caching entirely in
         ;; that case — otherwise the binding-free version (e.g. the parse done
         ;; for result-OID inference) poisons the entry and the correlated ref
         ;; collapses to an unbindable get-else ("Cannot resolve any clauses").
             cache (when (and (empty? params/*from-bindings*)
                              (nil? params/*bound-params*)
                              (cacheable-sql-size? sql))
                     *parse-cache*)
         ;; Schema-flexibility is part of the key because it changes the
         ;; TRANSLATION, not just the data: under :write an unknown
         ;; column is 42703, under :read it reads as NULL (a real column
         ;; need not be in the schema there). Two databases with
         ;; identical schemas but different flexibility would otherwise
         ;; share entries, and whichever parsed first would decide for
         ;; both.
         ;; The declared parameter types are part of the key, not
         ;; incidental context. `SELECT 1 + 1` and `SELECT 1.5 + 1`
         ;; template to the SAME `SELECT $1 + $2`, and what differs is not
         ;; only the reported OIDs: the RUNTIME OPERATOR is chosen at
         ;; translate time too (the width-checked integer add versus the
         ;; generic one), and it is baked into the cached :query. Sharing
         ;; one entry between them would hand the second statement the
         ;; first one's plan -- a silently wrong answer, which is worse
         ;; than the untyped behaviour this replaces.
         ;;
         ;; PostgreSQL keys a prepared plan on its declared parameter
         ;; types for the same reason.
             cache-key (when cache (translation-cache-key sql schema db))
             cached (when cache (cache-get cache cache-key))
             anchor-list (when (and cache (nil? cached) execution-inputs?
                                    (not params/*analysis-only?*) (not params/*nested-parse?*))
                           (anchor/literal-list sql))
             anchor-key (when anchor-list (assoc cache-key 1 (:shape anchor-list)))
             anchor-plan (when anchor-key (cache-get cache anchor-key))]
         (cond
           cached cached
           anchor-plan (anchor/bind-values anchor-plan (:values anchor-list))

           :else
       ;; Lexical validation runs BEFORE templating: parameterize-numbers
       ;; would rewrite `SELECT 42#` to `SELECT $1#` and hand JSqlParser
       ;; a shape whose `#` is even harder to see.
           (let [result (or (unsupported-operator-error sql)
                            (templated-parse sql schema db clock-read? cache-key)
                            (let [session? (atom false)
                                  mat-params? (atom false)
                   ;; `FROM ONLY t` excludes the tables that inherit from
                   ;; t. JSqlParser drops the word, so it is read here,
                   ;; before the parser, and the translator consults it.
                                  only-tables (params/only-tables-in (cls/tokenize-all sql))
                                  parsed (binding [params/*session-dependent?* session?
                                                   params/*materialisation-params?* mat-params?
                                                   params/*only-tables* only-tables]
                                           (parse-sql* sql schema db))
                   ;; A translation that reads a session value belongs to
                   ;; the session it was translated for.
                   ;; Also carried ON the parsed map, not only in the
                   ;; dynamic binding: UPDATE and DELETE build their
                   ;; row-matching query at EXECUTE time, when the
                   ;; binding is long gone.
                                  parsed (cond-> parsed
                                           (and (seq only-tables) (map? parsed))
                                           (assoc :only-tables only-tables)
                                           (and @session? (map? parsed))
                                           (assoc :session-dependent? true)
                            ;; A derived table or CTE whose body reads a
                            ;; `$n` was materialised EMPTY here, before
                            ;; Bind. The server re-parses at Execute with
                            ;; the values in scope; such a plan must not
                            ;; be cached, since it holds no rows.
                                           (and @mat-params? (map? parsed))
                                           (assoc :materialisation-params? true))]
                              (when (and cache (not @clock-read?) (cacheable-parse? parsed))
                                (if-let [program (when anchor-key (anchor/prepare parsed (:values anchor-list)))]
                                  (cache-put! cache anchor-key program)
                                  (cache-put! cache cache-key parsed)))
                              parsed))]
             (cond-> result @clock-read? (assoc :uses-input-clock? true)))))))))
