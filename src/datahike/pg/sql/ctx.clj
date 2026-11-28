(ns datahike.pg.sql.ctx
  "Translation context for the SQL → Datalog translator.

   The `ctx` is an immutable map of per-translation atoms that every
   `translate-*` fn threads through. Atoms capture the side-effecting
   state (fresh-var counter, collected where clauses, entity-var
   bindings, prepared-statement placeholders, …) while the outer map
   stays shareable with nested sub-translations.

   Fn inventory:

   - `resolve-column` / `resolve-inherited-attr` — map a JSqlParser
     `Column` reference to a Datahike attribute keyword, following the
     table-alias map and PostgreSQL INHERITS semantics.
   - `make-ctx` — build a fresh context.
   - `fresh-var!`, `entity-var!`, `add-clause!`, `col-var!` —
     primitives the translators call to allocate logic variables,
     assign entity bindings, append where clauses, and lazily
     produce `get-else`-backed column bindings.
   - `materialize-arg!` — bind a composite expression to a fresh var.
   - `null-guard-clauses` / `make-columns-optional!` — SQL
     3-valued-logic helpers.
   - `collect-vars` — recursively gather `?v`-style symbols out of
     a translated form.

   Fns originally marked `^:private` in sql.clj are promoted to
   public here so the extracted translate-* namespaces can reach
   them without re-exporting through the top-level sql ns."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [datahike.db.interface :as dbi]
            [datahike.pg.catalog.basis :as catalog-basis]
            [datahike.pg.catalog.objects :as catalog-objects]
            [datahike.pg.errors :as errors]
            [datahike.pg.schema :as pgs]
            [datahike.pg.sql.fns :as fns]
            [datahike.pg.sql.inheritance :as inheritance]
            [datahike.pg.sql.params :as params]
            [datahike.pg.types :as types])
  (:import [net.sf.jsqlparser.expression Alias]
           [net.sf.jsqlparser.schema Column Table]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Table alias resolution

(declare resolve-column*)

(defn resolve-column
  "Resolve a column reference to a Datahike attribute keyword.
   Uses table-aliases map {alias → table-name} and schema-tables for lookup.
   Handles table inheritance: if a column doesn't exist in the child table's
   namespace but does exist in an inherited parent's namespace, resolves to
   the parent namespace (PostgreSQL INHERITS semantics).

   Optional 4th arg `col-overrides` is `{table-name → {hinted-col-name → attr-ident}}`
   from `make-ctx`; when a column name appears there, the override wins
   over the default `(keyword table-name col-name)` construction. Makes
   `:datahike.pg/column` renames resolve on the read side too.

   Returns either:
     [:db-id alias-key]       — for db_id references
     [:aliased alias-key kw]  — for aliased column references (self-joins)
     :ns/col                  — for regular column references"
  ([^Column col table-aliases default-table]
   (resolve-column col table-aliases default-table {} nil))
  ([^Column col table-aliases default-table col-overrides]
   (resolve-column col table-aliases default-table col-overrides nil))
  ([^Column col table-aliases default-table col-overrides derived-aliases]
   (resolve-column col table-aliases default-table col-overrides derived-aliases nil))
  ([^Column col table-aliases default-table col-overrides derived-aliases ci]
   (let [rs params/*statement-row-scope-tables*
         q (some-> (.getTable col) ^Table (.getName) params/unquote-ident)
         ;; A row scope (row-eval) is no FROM item -- nothing enumerates
         ;; it, so it is never a whole-row value, an anchor or a relation
         ;; of `SELECT *` -- but resolution sees it as its table, so column
         ;; metadata (declared types, enums, storage forms) is that
         ;; table's. An unqualified name, with no FROM of the statement's
         ;; own, names the scope's column.
         scope (cond
                 (nil? rs) nil
                 q (when-not (contains? table-aliases q) (find rs q))
                 (and (nil? default-table) (= 1 (count rs))) (first rs))]
     (if scope
       (resolve-column* col (assoc table-aliases (key scope) (val scope))
                        (if q default-table (key scope))
                        col-overrides derived-aliases ci)
       (resolve-column* col table-aliases default-table col-overrides derived-aliases ci)))))

(defn- resolve-column*
  [^Column col table-aliases default-table col-overrides derived-aliases ci]
  (let [table-ref (.getTable col)
        table-alias (when table-ref (params/unquote-ident (.getName ^Table table-ref)))
        col-name0 (params/unquote-ident (.getColumnName col))
         ;; A relation alias may rename its output columns (`v AS v1(x1)`).
         ;; Those names do not exist in the schema's case-folded index, so
         ;; unqualified resolution must search alias-scoped overrides first.
         ;; Only relations IN SCOPE may claim the name: `col-overrides`
         ;; also carries make-ctx's schema-wide renames for every table
         ;; (e.g. `p.a` re-added after DROP COLUMN is stored as
         ;; `:p/pg$att3`), and letting an absent table win silently
         ;; cross-joined `p` into `SELECT a FROM zq`.
        relation-aliases (:relation-aliases (meta table-aliases))
        in-scope (or (seq relation-aliases) (conj (set (keys table-aliases)) default-table))
        override-owners (when (nil? table-alias)
                          (into #{}
                                (filter (fn [alias]
                                          (let [storage (get table-aliases alias alias)]
                                            (or (contains? (get col-overrides alias) col-name0)
                                                (contains? (get col-overrides storage) col-name0)))))
                                in-scope))
        override-owner (cond
                         (= 1 (count override-owners)) (first override-owners)
                         (> (count override-owners) 1)
                         (throw (ex-info (str "column reference \"" col-name0
                                              "\" is ambiguous")
                                         {:error :ambiguous-column
                                          :column col-name0}))
                         :else nil)
         ;; An UNQUALIFIED name is resolved against every relation in
         ;; scope, not just the default table. PostgreSQL searches all
         ;; FROM items and raises 42702 when more than one claims the
         ;; name; we only ever looked at `default-table`, so
         ;; `SELECT tid FROM t, c WHERE c.tid = t.id` answered
         ;; "column tid does not exist" — and worse, when BOTH relations
         ;; had the column we silently picked the default table's,
         ;; which is a wrong answer rather than an error.
         ;;
         ;; Only consulted when the name is unqualified and there is
         ;; more than one relation; a single-table query resolves
         ;; exactly as before. Relations absent from `ci` (catalog and
         ;; speculative tables) simply do not become candidates, so this
         ;; can only ever turn a failure into a resolution.
        ;; A column an INNER join MERGED is one column, not two
        ;; (transformJoinUsingAlias): the equality makes the two sides
        ;; the same value, so the left one answers.
        merged? (contains? (:merged-columns (meta table-aliases)) col-name0)
        owner (or override-owner
                  (when (and (nil? table-alias) ci (not= "db_id" col-name0)
                             (not merged?)
                             (or (> (count relation-aliases) 1)
                                 (> (count (set (vals table-aliases))) 1)))
                 ;; Group by the resolved ATTRIBUTE, not by alias.
                 ;; `table-aliases` registers BOTH `{alias -> name}` and
                 ;; `{name -> name}` for ONE from item, so `FROM pg_type t`
                 ;; yields two alias keys for a single relation — counting
                 ;; those as two candidates made every SQLAlchemy
                 ;; introspection query fail with `typnamespace is
                 ;; ambiguous`, a column that exists on pg_type alone.
                 ;;
                 ;; The cost is that a SELF-join (`FROM t a, t b`) is not
                 ;; reported ambiguous, because both sides resolve to the
                 ;; same attribute and we cannot tell one from-item
                 ;; registered twice from two of them. PostgreSQL does
                 ;; raise there. Narrow, and the alternative is a false
                 ;; positive on every aliased single-table query.
                    (let [by-attr (reduce (fn [m [ak tn]]
                                            (if-let [a (pgs/canonical-attr ci tn col-name0)]
                                              (if (pgs/ambiguous? a)
                                                m
                                                (update m a (fnil conj #{}) ak))
                                              m))
                                          {} table-aliases)
                           ;; A map cannot represent relation OCCURRENCES:
                           ;; `FROM t x, t y` has one distinct value (`t`),
                           ;; although an unqualified `col` is ambiguous.
                           ;; translate-select attaches the ordered aliases
                           ;; from the FROM list as metadata so self-joins are
                           ;; checked without mistaking `{t t, x t}` from one
                           ;; aliased occurrence for two relations.
                          occurrence-candidates
                          (when (seq relation-aliases)
                            (into []
                                  (keep (fn [ak]
                                          (let [tn (get table-aliases ak ak)]
                                            (when-let [a (pgs/canonical-attr ci tn col-name0)]
                                              (when-not (pgs/ambiguous? a) [ak a])))))
                                  relation-aliases))]
                      (cond
                        (= 1 (count occurrence-candidates))
                        (ffirst occurrence-candidates)

                        (> (count occurrence-candidates) 1)
                        (throw (ex-info (str "column reference \"" col-name0 "\" is ambiguous")
                                        {:error :ambiguous-column :column col-name0}))

                        (= 1 (count by-attr))
                        (let [aks (val (first by-attr))]
                       ;; Prefer the default table's own alias when it is
                       ;; one of them, so the emitted form stays the plain
                       ;; keyword rather than an `[:aliased …]` wrapper.
                       ;; Otherwise prefer a REAL alias over the storage
                       ;; name: one FROM item registers both, and picking
                       ;; between them with `first` on a SET is arbitrary
                       ;; -- for a virtual relation whose storage name
                       ;; differs from the user's alias that produced a
                       ;; SECOND entity var for the same relation, and the
                       ;; query cross-joined it with itself.
                          (cond
                            (contains? aks default-table) default-table
                            :else (or (first (sort (filter #(not= % (get table-aliases %)) aks)))
                                      (first (sort aks)))))

                        (> (count by-attr) 1)
                        (throw (ex-info (str "column reference \"" col-name0 "\" is ambiguous")
                                        {:error :ambiguous-column :column col-name0}))

                        :else nil))))
        alias-key (or table-alias owner default-table)
        table-name (get table-aliases alias-key alias-key)
        col-name (params/unquote-ident (.getColumnName col))
        derived? (contains? (or derived-aliases #{}) alias-key)]
    (cond
       ;; db_id on a real-table alias is the entity-id (special-cased
       ;; everywhere as the [:db-id alias] vector). On a derived alias,
       ;; db_id is just a projected value column on the speculative
       ;; entity — resolve to the regular `:<alias>/db_id` keyword.
      (and (= col-name "db_id") (not derived?))
      [:db-id alias-key]

      :else
       ;; Exact storage name first, then the case-folded index, then the
       ;; constructed keyword — which preserves NULL-for-unknown-column
       ;; when nothing claims the name. Exact-before-folded is what makes
       ;; a quoted identifier still select precisely: `"firstName"`
       ;; hits `:person/firstName` directly, and `"firstname"` hits
       ;; `:person/firstname` if that is what exists.
      (let [override (or (get-in col-overrides [alias-key col-name])
                         (get-in col-overrides [table-name col-name]))
            canonical (when-let [a (pgs/canonical-attr ci table-name col-name)]
                        (when-not (pgs/ambiguous? a) a))
            _ (when (and (not derived?)
                         (pgs/known-columns? ci table-name)
                          ;; A bare relation name is a whole-row reference;
                          ;; its lowering happens after column resolution.
                         (not (and (nil? table-alias)
                                   (or (contains? table-aliases col-name)
                                       (= default-table col-name))))
                         (nil? override)
                         (nil? canonical)
                         ;; For a CATALOG relation, only a QUALIFIED
                         ;; reference is decidable here. PostgreSQL
                         ;; resolves a bare name against every relation
                         ;; in scope -- inner first, then the enclosing
                         ;; query -- and a correlated subquery writes
                         ;; the outer column bare:
                         ;;
                         ;;   SELECT enumlabel FROM pg_enum WHERE NOT EXISTS
                         ;;     (SELECT 1 FROM pg_type WHERE pg_type.oid = enumtypid)
                         ;;
                         ;; `resolve-column` sees only this scope --
                         ;; correlation is detected later, in expr, from
                         ;; explicitly passed outer aliases -- so a bare
                         ;; name absent from THIS relation may still be
                         ;; defined, and reporting it would reject a
                         ;; valid query. A qualifier names its relation,
                         ;; so absence IS decidable.
                         ;;
                         ;; This is why the bare form stays permissive
                         ;; for catalogs; doc/backlog.md records it, and
                         ;; records that the same bare correlated
                         ;; reference already fails on a USER relation
                         ;; today, which is the gap to close first.
                         (or (not (pgs/catalog-relation-name? table-name))
                             (some? table-alias)))
                (throw (ex-info (str "column \"" col-name "\" does not exist")
                                {:error :undefined-column
                                 :sqlstate "42703"
                                 :column col-name})))
            kw (or override canonical (keyword table-name col-name))]
         ;; A durable child-column descriptor can map a logical child column
         ;; to storage in an ancestor namespace. Preserve the CHILD's entity
         ;; binding in that case; using the storage namespace as alias-key
         ;; would scan the parent relation independently and cross-join rows.
        (if (or (not= alias-key table-name)
                (not= alias-key (namespace kw)))
          [:aliased alias-key kw]
          kw)))))

(def inheritance-descendants inheritance/descendants)

(defn- direct-parents
  "A table's immediate parents in the order its INHERITS clause named
   them. The ordinal is recorded on the edge; edges written before it
   existed have none and keep their relative order behind a name sort,
   which is at least stable."
  [db child]
  (->> (d/q '{:find [?p ?o]
              :where [[?e :__inherit__/child ?c]
                      [?e :__inherit__/parent ?p]
                      [(get-else $ ?e :__inherit__/ordinal 0) ?o]]
              :in [$ ?c]}
            db child)
       (sort-by (juxt second first))
       (mapv first)))

(defn inheritance-ancestors
  "Every table this one inherits from, nearest first: its parents in
   declaration order, then theirs, breadth first.

   A table may inherit from SEVERAL -- `INHERITS (b, c, a)` -- so
   following one chain and stopping saw only the first parent's line,
   and a row inserted into the child never carried the others' row
   markers: `SELECT * FROM c` did not find it. A seen set makes
   malformed or cyclic metadata terminate safely."
  [db table-name]
  (when db
    (loop [queue (vec (direct-parents db table-name))
           seen #{table-name}
           ancestors []]
      (if-let [parent (first queue)]
        (if (contains? seen parent)
          (recur (subvec queue 1) seen ancestors)
          (recur (into (subvec queue 1) (direct-parents db parent))
                 (conj seen parent)
                 (conj ancestors parent)))
        ancestors))))

(defn resolve-inherited-attr
  "For INHERITS support: check if an attribute exists in the table's schema.
   If not, walk up the inheritance chain to find it in a parent.
   Returns the resolved keyword (possibly in parent namespace) or the original."
  [attr schema db]
  (if (get schema attr)
    attr  ;; attribute exists in the table's own namespace
    (let [table-name (namespace attr)
          col-name (name attr)]
      (or (some (fn [parent]
                  (let [parent-attr (keyword parent col-name)]
                    (when (get schema parent-attr) parent-attr)))
                (inheritance-ancestors db table-name))
          attr))))

(defn attr-of
  "The Datahike attribute a `resolve-column` result denotes, with
   INHERITS resolution applied — or nil for the `[:db-id …]` form,
   which denotes an entity rather than an attribute.

   `resolve-column` returns two attribute-bearing shapes, `:ns/col` and
   `[:aliased alias :ns/col]`, and inheritance has to be resolved for
   BOTH: a legacy INHERITS child stores its parent's columns under the
   parent namespace on the same entity (`:par/pname`, not `:chi/pname`), so a
   reference that keeps the child namespace binds nothing and reads as
   NULL.

   Every consumer used to do this itself and every one of them handled
   only the keyword shape, so `SELECT c.pname FROM child c` — and any
   other aliased reference to an inherited column — silently returned
   NULL where PostgreSQL returns the value. Routing all of them through
   here is what keeps the two shapes from drifting apart again."
  [ctx resolved]
  (let [kw (cond
             (keyword? resolved) resolved
             (and (vector? resolved) (= :aliased (first resolved))) (nth resolved 2)
             :else nil)]
    (when kw
      (if-let [db (:db ctx)]
        (resolve-inherited-attr kw (:schema ctx) db)
        kw))))

(defn with-resolved-attr
  "`resolved` with its attribute replaced by `attr-of`, preserving the
   shape. Use when the caller needs to pass the whole resolve-column
   result onward rather than just the attribute."
  [ctx resolved]
  (if-let [a (attr-of ctx resolved)]
    (if (vector? resolved)
      [:aliased (nth resolved 1) a]
      a)
    resolved))

;; ---------------------------------------------------------------------------
;; Context constructor + primitives

(def ^:dynamic *relation-namespaces*
  "`{relation-name -> storage-namespace}` for speculative relations —
   currently the CTEs in scope. Bound by the translator; consulted here
   so no FROM-clause site can forget it.

   A CTE is stored as ordinary attributes in a speculative db, and its
   namespace used to be its own name, so a CTE named after a real table
   wrote into that table's namespace and the two merged instead of the
   CTE shadowing the table. Redirecting the NAME while leaving the ALIAS
   as the user wrote it routes the reference through the same machinery
   as `FROM emp e`, which already resolves an alias to a differently-named
   relation correctly."
  {})

(def ^:dynamic *physical-table-names?*
  "Use storage table names for the mirror's internal SQL."
  false)

(def ^:dynamic *table-name-overrides*
  "Physical and SQL table names visible to the current statement."
  nil)

(defn system-relation-schema? [schema]
  (contains? #{"pg_catalog" "information_schema"} schema))

(defn table-storage-name
  "Resolve a SQL relation name to storage in the statement's catalog."
  ([name schema] (table-storage-name name schema true))
  ([name schema required?]
   (let [{:keys [scoped logical->storage nonpublic-names storage-names retired-storage catalog-table?]}
         *table-name-overrides*
         db params/*parse-db*
         temp? (and (or (nil? schema) (= "pg_temp" schema))
                    (contains? params/*temp-table-map* name))
         path (or (:search-path params/*session-relations*) (some-> params/*session-state* deref :search-path) ["$user" "public"])
         temp-storage (get-in params/*session-relations* [:tables name])
         virtual-catalog? (and (nil? schema) catalog-table? (catalog-table? name))
         public-storage (or (get logical->storage name)
                            (when-not (or (contains? storage-names name)
                                          (contains? retired-storage name))
                              name))
         storage
         (cond
           (or *physical-table-names?* temp?) name
           (and params/*session-relations* (catalog-basis/temp-object-name? name)) nil
           (= "pg_temp" schema) temp-storage
           (and temp-storage (nil? schema) (not (some #{"pg_temp"} path))) temp-storage
           (= "public" schema) public-storage
           (system-relation-schema? schema)
           (when (and catalog-table?
                      (catalog-table? (if (= "information_schema" schema)
                                        (str "information_schema_" name)
                                        name)))
             name)
           schema (get scoped [schema name])
           :else
           (or (when (and virtual-catalog? (not (some #{"pg_catalog"} path))) name)
               (some (fn [entry]
                       (let [entry (if (= "$user" entry) types/pg-role-name entry)]
                         (or (when (= "pg_temp" entry) temp-storage)
                             (get scoped [entry name])
                             (when (and virtual-catalog? (= "pg_catalog" entry)) name)
                             (when (and db (= "public" entry)
                                        (or (catalog-objects/object-by-identity
                                             db catalog-objects/pg-class-oid
                                             catalog-objects/public-namespace-oid name)
                                            (and temp-storage public-storage
                                                 (some (fn [k] (and (qualified-keyword? k)
                                                                    (= public-storage (namespace k))))
                                                       (keys (dbi/-schema db))))))
                               name))))
                     (when (or temp-storage virtual-catalog? (contains? nonpublic-names name)) path))
               (when (some #{"public"} path) public-storage)))]
     (if storage
       storage
       (when required?
         (throw (errors/pg-error :undefined-table
                                 {:table (if schema (str schema "." name) name)})))))))

(defn inference-table-name [^Table table]
  (let [name (params/unquote-ident (.getName table))
        schema (some-> (.getSchemaName table) params/unquote-ident)]
    (when name
      (or (when-not schema (get *relation-namespaces* name))
          (table-storage-name name schema false)))))

(defn extract-table-info
  "Extract table name and alias from a FROM clause Table.

   `:name` is the relation's STORAGE name and `:alias` the name the
   query refers to it by; they differ for an aliased table and for any
   relation in `*relation-namespaces*`."
  [^Table table]
  (let [name (params/unquote-ident (.getName table))
        schema (some-> (.getSchemaName table) params/unquote-ident)
        cte (when-not schema (get *relation-namespaces* name))
        storage-name (or cte (table-storage-name name schema))
        alias (.getAlias table)
        alias-name (when alias (params/unquote-ident (.getName ^Alias alias)))]
    {;; A schema-qualified name never names a CTE (PostgreSQL's CTEs
     ;; live in no schema), which is how an UPDATE reaches its target
     ;; table while a CTE of the same name serves the subqueries.
     :name storage-name
     :alias (or alias-name name)}))

(defn- scan-visible-inheritance [db schema table]
  (let [storage (get (::pgs/physical-table-names (meta schema)) table table)
        branches (inheritance/scan-branches db storage)]
    (if (= storage table)
      branches
      (mapv (fn [branch]
              (update branch :attrs
                      (fn [attrs]
                        (into {}
                              (map (fn [[attr source]]
                                     [(if (= storage (namespace attr))
                                        (keyword table (name attr))
                                        attr)
                                      source]))
                              attrs))))
            branches))))

(defn make-ctx
  "Create a fresh translation context. The options map may carry:
   - :db        — live Datahike db snapshot (for schema inherits lookup,
                  virtual catalog resolution, subquery execution)
   - :parse-sql — recursion hook: a fn of [sql schema db] that re-enters
                  the parser to translate inner SQL strings (IN /
                  EXISTS subqueries). Passed by `datahike.pg.sql/parse-sql`
                  at top-level ctx construction so expression translators
                  can recurse without a cyclic namespace load. Callers
                  that don't need subquery support can omit it.
   - :hints     — `{attr-ident → hint-map}` from `datahike.pg.schema/schema-hints`.
                  Drives the `:col-overrides` lookup used by `resolve-column`
                  so `WHERE <renamed-col>` and `JOIN … ON …` resolve hint-
                  mapped columns to their real attribute keywords."
  [schema table-aliases default-table & [{:keys [db parse-sql hints derived-aliases ref-targets
                                                 computed-aliases column-overrides partition-scan-aliases
                                                 only-aliases]}]]
  {:schema        schema
   :table-aliases table-aliases
   :default-table default-table
   :db            db
   :only-aliases  (or only-aliases #{})
   :inheritance-branches
   (when (and db (get schema (:db/ident inheritance/layout-attr)))
     (into {} (map (fn [table] [table (delay (scan-visible-inheritance db schema table))]))
           (distinct (vals table-aliases))))
   ;; Every parse through the context is of nested SQL (a subquery).
   :parse-sql     (some-> parse-sql params/nested-parse-fn)
   :hints         (or hints {})
   ;; Case-folding index: PostgreSQL folds unquoted identifiers, but
   ;; storage may hold `:MixedCase/ColA` (a database created before
   ;; folding) or `:person/firstName` (a Datalog-native one). This is
   ;; what lets a folded reference reach either. Identity for a database
   ;; whose names are already lower case, i.e. the common path.
   :ci-index      (pgs/ci-index schema hints)
   ;; {ref-attr-ident → target-pk-attr-ident} — drives SQL FK
   ;; semantics: projecting a `:db.type/ref` column yields the
   ;; target's PK value (matching a real-PG INT FK column), not the
   ;; raw Datahike entity-id. Computed once at the handler entry
   ;; point (datahike.pg.schema/derive-ref-targets) and threaded
   ;; through every translation. Empty-map default keeps
   ;; refs-as-eids behavior for callers that don't supply this.
   :ref-targets   (or ref-targets {})
   ;; Aliases of FROM/JOIN-position derived tables — `(SELECT … FROM …) AS x`
   ;; whose rows have been materialised into the speculative db with their
   ;; own entity-id space. translate-join uses this to suppress the ref/db_id
   ;; unification it would otherwise apply, because a derived alias's `db_id`
   ;; column is just the projected source-entity-id value, not a real
   ;; entity-id in the speculative db. Without this, JOIN ON outer.ref =
   ;; derived.db_id rebinds the derived alias's entity-var to the source
   ;; entity-id, then `derived.col` resolves through the wrong attribute
   ;; namespace (source's :customer/name instead of the speculative
   ;; :c/name) and matches nothing.
   :derived-aliases (or derived-aliases #{})
   :partition-scan-aliases partition-scan-aliases
   ;; Aliases of COMPUTED relations — a correlated SRF or LATERAL
   ;; subquery whose rows come from a function binding rather than from
   ;; datoms. They have columns but NO entities, so anything that
   ;; enumerates a relation through an entity var must skip them: an
   ;; entity var for such an alias is never bound, and both the
   ;; row-marker anchor and the join `:with` pass would otherwise emit
   ;; one and make the whole query unsatisfiable.
   :computed-aliases (or computed-aliases #{})
   ;; Precomputed {table-name → {hinted-col-name → attr-ident}} so
   ;; resolve-column maps user-facing column names back to the storage-
   ;; level attribute in O(1). Only entries for columns with a
   ;; :datahike.pg/column rename — `resolve-column` falls back to the
   ;; default name-from-ident path for unhinted columns.
   :col-overrides (merge-with merge
                              (reduce-kv (fn [acc ident h]
                                           (if-let [col (when-not (or (= ident :datahike.pg.schema/catalog-db)
                                                                      (:hidden h))
                                                          (:column h))]
                                             (let [ns (namespace ident)]
                                               (assoc-in acc [ns col] ident))
                                             acc))
                                         {}
                                         (or hints {}))
                              (or column-overrides {}))
   :var-counter   (atom 0)
   :col->var      (atom {})       ;; [alias-key attr-keyword] or attr-keyword → ?var-symbol
   :entity-vars   (atom {})       ;; alias-key → ?entity-var
   :where-clauses (atom [])
   :find-elements (atom [])
   :with-vars     (atom #{})
   :in-params     (atom [])       ;; extra :in parameter symbols for CASE fns etc.
   :in-args       (atom [])
   ;; Exact vector-distance expressions that could use an ANN secondary
   ;; index as a candidate source.  stmt/translate-select only exposes one
   ;; when it is the leading ascending ORDER BY key of a bounded query; the
   ;; scalar expression remains in :where as the authoritative recheck.
   :vector-distance-candidates (atom [])
   ;; Exact tsvector @@ tsquery predicates that may be preceded by a complete
   ;; Scriptum posting-list candidate set. The predicate itself remains in
   ;; :where and therefore rechecks positions, weights, phrases, and NOT.
   :text-search-candidates (atom [])
   :runtime-subqueries? (atom false)
   :left-join-evars (atom #{})    ;; entity vars from LEFT JOIN right side (don't get-else on these)
   ;; Vars emitted by col-var! that are bound via get-else and thus may
   ;; carry the `:__null__` sentinel. Predicates involving these need
   ;; null guards (per SQL's three-valued logic: `col op V` when col is
   ;; NULL → UNKNOWN → false in WHERE).
   :nullable-vars (atom #{})
   ;; Data-pattern clauses emitted by the equi-join unification /
   ;; value-bound fast paths (unify-inner-equijoin!, bind-col-value!).
   ;; These patterns ARE the join/filter — the projection-nullability
   ;; pass in translate-select must never rewrite them to get-else, or
   ;; the `:__null__` sentinel becomes joinable and NULL = NULL rows
   ;; reappear.
   :required-join-patterns (atom #{})
   ;; A top-level equality binds a unique attribute to one concrete value.
   ;; For a single-table SELECT this proves result cardinality <= 1 and lets
   ;; stmt/translate-select omit its otherwise-default entity-id ordering.
   :unique-value-bound? (atom false)
   ;; Prepared-statement parameter placeholders. Map {index → ?var},
   ;; populated when translate-expr encounters a JSqlParser JdbcParameter
   ;; (`?` or `$N`). The handler looks at `:param-placeholders` on the
   ;; parse-sql result to know how many slots to fill and in what var
   ;; order at Bind-time.
   :param-placeholders (atom (sorted-map))})

(def ^:private snapshot-keys
  [:var-counter :col->var :entity-vars :where-clauses :find-elements
   :with-vars :in-params :in-args :vector-distance-candidates
   :text-search-candidates
   :runtime-subqueries? :left-join-evars :nullable-vars
   :required-join-patterns :unique-value-bound? :param-placeholders])

(defn snapshot
  "Capture every mutable slot of the translation context.

   Lets a translation strategy be ATTEMPTED and rolled back. Translating
   an expression is side-effecting -- it appends binding clauses, mints
   vars, registers `:in` args -- so \"try the fast shape, fall back to the
   general one\" would otherwise leave the fast attempt's clauses behind
   and translate the same subtree twice."
  [ctx]
  (mapv (fn [k] [k @(get ctx k)]) snapshot-keys))

(defn restore!
  "Undo everything since `snapshot`."
  [ctx snap]
  (doseq [[k v] snap] (reset! (get ctx k) v))
  nil)

(defn fresh-var!
  "Generate a fresh logic variable ?v1, ?v2, etc."
  [ctx]
  (symbol (str "?v" (swap! (:var-counter ctx) inc))))

(defn inheritance-branches [ctx alias]
  (when-let [branches (:inheritance-branches ctx)]
    (when-not (contains? (:only-aliases ctx) alias)
      (let [table (get (:table-aliases ctx) alias alias)]
        (force (get branches table))))))

(defn relation-membership-clause
  "Return one Datalog clause binding `evar` to every physical row of
   `table-name`.

   SQL tables use their authoritative row marker. A marker-less native table
   under schema-flexibility :write is the union of its declared namespaced
   attributes. Under :read, attributes need not have schema entries, so the
   clause discovers namespaced datoms from the execution DB instead of
   capturing entity ids while translating. Datahike forbids combining :read
   with numeric attribute refs, hence `namespace` is safe on that dynamic
   attribute variable.

   Ignored values use fresh variables. Only `evar` escapes an or-join,
   keeping membership values out of SQL row/grouping identity, including
   cardinality-many attributes."
  [ctx table-name evar]
  (let [schema (:schema ctx)
        db (:db ctx)
        table-name (str table-name)
        branches (when (:inheritance-branches ctx)
                   (let [alias (some (fn [[alias entity]] (when (= evar entity) alias))
                                     @(:entity-vars ctx))]
                     (inheritance-branches ctx (or alias table-name))))
        {:keys [marker native]}
        (pgs/relation-membership-attrs schema table-name)
        read-flexible?
        (= :read (try (:schema-flexibility (dbi/-config db))
                      (catch Throwable _ nil)))]
    (cond
      (seq branches) (inheritance/branch-clause branches evar nil nil)

      marker [evar marker true]

      read-flexible?
      (let [attr-var (fresh-var! ctx)
            value-var (fresh-var! ctx)
            ns-var (fresh-var! ctx)]
        ;; `and` is a branch form rather than a standalone top-level Datalog
        ;; clause. A one-branch or-join gives these three clauses their local
        ;; attribute/value vars while exposing only the row eid.
        (list 'or-join [evar]
              (list 'and
                    [evar attr-var value-var]
                    [(list 'namespace attr-var) ns-var]
                    [(list '= ns-var table-name)])))

      (= 1 (count native))
      [evar (first native) (fresh-var! ctx)]

      (seq native)
      (list* 'or-join [evar]
             (mapv (fn [attr] [evar attr (fresh-var! ctx)]) native))

      :else nil)))

(defn entity-var!
  "Get or create the entity variable for a table alias."
  [ctx alias-key]
  (let [evars (:entity-vars ctx)]
    (or (get @evars alias-key)
        (let [v (symbol (str "?" alias-key "_eid"))]
          (swap! evars assoc alias-key v)
          v))))

(defn add-clause!
  "Append a Datalog clause to the context's where-clauses."
  [ctx clause]
  (swap! (:where-clauses ctx) conj clause))

(defn- emit-ref-deref!
  "Emit a Datalog or-join that binds `pk-var` to the target-PK value of
   the ref entity-id `ref-eid-var`, handling the null-ref case.

   Pattern:
     (or-join [?ref-eid ?pk]
       (and [(= ?ref-eid :__null__)] [(ground :__null__) ?pk])
       (and [(not= ?ref-eid :__null__)]
            [(get-else $ ?ref-eid target-pk :__null__) ?pk]))

   The wrapper is necessary because get-else's entity arg must be a
   number / nil / lookup-ref — passing the `:__null__` sentinel keyword
   (which `col-var!` emits when the source row lacks the ref attr)
   would throw at search time."
  [ctx ref-eid-var pk-var target-pk-attr]
  (add-clause! ctx
               (list 'or-join [ref-eid-var pk-var]
                     (list 'and
                           [(list '= ref-eid-var :__null__)]
                           [(list 'ground :__null__) pk-var])
                     (list 'and
                           [(list 'not= ref-eid-var :__null__)]
                           [(list 'get-else '$ ref-eid-var target-pk-attr :__null__) pk-var]))))

(defn- emit-many-ref-array!
  "For `:db.cardinality/many :db.type/ref` columns: emit a function-
   binding that calls `fns/pg-many-ref-array` with the source entity
   (already-bound `evar`), the ref attr, and the target PK attr.
   Returns the var that's bound to the resulting PgArray.

   The fn does the array construction in pure Clojure (one
   `d/datoms` for the ref values, one per target for the PK lookup),
   bypassing Datalog's grouping mechanics. Empty PgArray for source
   entities with no ref values — matches PG's `int8[]` projection
   shape for an empty array column."
  [ctx evar ref-attr target-pk-attr out-var]
  (let [;; Bind the runtime fn once per ctx and reuse — multiple
        ;; many-ref columns in the same query share the symbol.
        param-key ::pg-many-ref-array-param
        fn-param (or (get @(:col->var ctx) param-key)
                     (let [p (symbol (str "?pg-many-ref-array"
                                          (swap! (:var-counter ctx) inc)))
                           f #'fns/pg-many-ref-array]
                       (swap! (:in-params ctx) conj p)
                       (swap! (:in-args ctx)   conj f)
                       (swap! (:col->var ctx) assoc param-key p)
                       p))]
    (add-clause! ctx [(list fn-param '$ evar ref-attr target-pk-attr) out-var])))

(defn ref-eid-var!
  "Get/create the logic variable bound to the *raw entity-id* a
   `:db.type/ref` attribute holds, bypassing the SQL-projection
   dereference that `col-var!` applies for ref columns.

   Used only by the JOIN-condition rewriter in `translate-join`, which
   unifies the right alias's entity-var with the ref's value (the
   target entity-id) — an optimization that turns `JOIN c ON p.fk =
   c.pk` into a single direct entity binding instead of two passes
   (deref + value equality).

   Forms accepted: same as `col-var!`. For non-ref attrs this returns
   the same var that `col-var!` does — there's nothing to dereference.

   Cached separately from `col-var!` (key `[alias-key attr :__eid__]`)
   so projection sites and JOIN sites can both fetch their respective
   binding without invalidating each other."
  [ctx attr]
  (cond
    (and (vector? attr) (= :db-id (first attr)))
    (entity-var! ctx (second attr))

    :else
    (let [alias-key (if (vector? attr) (nth attr 1) (namespace attr))
          resolved-attr (attr-of ctx attr)
          cache-key [alias-key resolved-attr :__eid__]
          cvars (:col->var ctx)]
      (or (get @cvars cache-key)
          (let [v (symbol (str "?" alias-key "_" (name resolved-attr) "_eid"))
                evar (entity-var! ctx alias-key)
                lj? (contains? @(:left-join-evars ctx) evar)]
            (swap! cvars assoc cache-key v)
            (if lj?
              (add-clause! ctx [evar resolved-attr v])
              (add-clause! ctx [(list 'get-else '$ evar resolved-attr :__null__) v]))
            (swap! (:nullable-vars ctx) conj v)
            v)))))

(defn- check-agg-alias-collision!
  "Targeted PG-compat sniff: real PG raises 42703 on any unresolved
   column reference. pgwire-datahike treats missing attrs as NULL by
   design (EAV semantics — see datahike.test.pg-server-test/test-
   semantic-errors), but that silence is harmful when the column name
   matches a SELECT-list aggregation alias: the user almost certainly
   meant HAVING (or a nested sub-query) and would otherwise see a
   silent zero-rows result.

   Triggered only for that exact pattern. Genuinely-missing columns
   continue to bind to the :__null__ sentinel."
  [ctx attr]
  (let [agg-set (:agg-aliases-warning-set ctx)
        col-name (cond
                   (and (vector? attr) (= :aliased (first attr))) (name (nth attr 2))
                   (keyword? attr) (name attr)
                   :else nil)]
    (when (and col-name agg-set
               (contains? agg-set (str/lower-case col-name))
               (not (get (:schema ctx) (if (vector? attr) (nth attr 2) attr))))
      (throw (ex-info "undefined column referenced in WHERE"
                      {:error  :undefined-column
                       :column col-name
                       :hint   (str "\"" col-name "\" is a SELECT-list "
                                    "aggregation alias and cannot be "
                                    "referenced in WHERE; use HAVING or "
                                    "wrap the query in a subquery")})))))

(def ^:dynamic *strict-columns*
  "Set to false to suppress the unknown-column check for one
   translation. Bound by the catalog-probe path, where a client
   legitimately asks for pg_catalog columns we don't materialise."
  true)

(defn- catalog-attr?
  "The virtual pg_catalog / information_schema namespaces.

   This exemption now applies to BARE references only. A QUALIFIED
   catalog column is checked in `resolve-column`, because a catalog
   relation's materialised column set IS its whole column set, and
   answering an unknown one as NULL is not merely incomplete: `NOT NULL`
   is NULL and never true, so a predicate over it silently drops every
   row. That is what made postgres_fdw's IMPORT FOREIGN SCHEMA import
   nothing and report success.

   The old reasoning here -- that driver introspection asks for more
   than we materialise, so erroring would break a driver that is only
   probing -- held up only halfway when tested. Both surfaces it broke
   (SQLAlchemy on pg_type.typarray, asyncpg on pg_class.relacl) were
   reading columns PostgreSQL HAS, which a correct driver may assume;
   serving them was the right answer, and nothing was probing for a
   column that does not exist upstream."
  [attr]
  (when-let [ns (namespace attr)]
    (or (str/starts-with? ns "pg_")
        (str/starts-with? ns "information_schema"))))

(defn- exact-schema?
  "True when every column that exists necessarily HAS a schema entry, so
   `absent from the schema` means `does not exist`.

   That holds only under `:schema-flexibility :write`. Under `:read`,
   Datahike stores a plain scalar attribute with no schema entry at all,
   so the same test would reject columns that hold data — which is
   exactly how an earlier attempt at this check broke a documented
   configuration. Gate on the database's own setting rather than on an
   assumption about it."
  [ctx]
  ;; Guarded: a temporal query runs against a FilteredDB, which does not
  ;; support keyword lookup and throws. Failing to :write here means
  ;; failing PERMISSIVE, which is the right direction for a check whose
  ;; whole risk is false positives.
  (= :write (try (:schema-flexibility (:config (:db ctx)))
                 (catch Throwable _ nil))))

(defn- relation-in-scope?
  "True when `nm` names a relation this query has in scope.

   PostgreSQL resolves a bare identifier that matches a visible table
   alias as a WHOLE-ROW reference, so it must never be reported as an
   unknown column. We don't implement whole-row values, but answering
   NULL for one is much better than rejecting a statement PostgreSQL
   accepts."
  [ctx nm]
  (boolean (or (contains? (:table-aliases ctx) nm)
               (= nm (:default-table ctx)))))

(defn validate-column!
  "Raise 42703 when `attr` names a column that does not exist on a table
   that does.

   PostgreSQL rejects an unknown column at parse-analyze. Translating it
   into the same `get-else … :__null__` binding a real column gets meant
   `SELECT nosuchcol FROM t` returned a row of NULLs and
   `WHERE nosuchcol = 1` returned no rows — a typo reading as data.

   Every condition below is a case where the name might legitimately
   resolve to something other than a column of this table, and each one
   was learned from a false positive rather than reasoned out in
   advance:

     - `exact-schema?` — under :schema-flexibility :read a real column
       need not be in the schema at all;
     - `catalog-attr?` — driver introspection probes columns we don't
       materialise;
     - `:derived-aliases` — a derived table's columns live in a
       speculative schema this ctx may not carry;
     - `relation-in-scope?` — a bare name matching a table alias is a
       whole-row reference in PostgreSQL;
     - and the table itself must be known, since a namespace with no
       attributes at all is an unknown or unmaterialised RELATION, which
       is a different error raised elsewhere.

   Must run AFTER inheritance resolution — an INHERITS child resolves
   into its parent's namespace — which is why callers pass the output of
   `attr-of` rather than the raw attribute."
  [ctx attr]
  (when (and *strict-columns*
             (keyword? attr)
             (namespace attr)
             (exact-schema? ctx)
             (not (catalog-attr? attr))
             (not (contains? (or (:derived-aliases ctx) #{}) (namespace attr)))
             (not (relation-in-scope? ctx (name attr)))
             (not (get (:schema ctx) attr)))
    (if (some (fn [[k _]] (and (keyword? k) (= (namespace k) (namespace attr))))
              (:schema ctx))
      ;; The table exists; this column of it does not.
      ;;
      ;; PostgreSQL renders a QUALIFIED reference unquoted and qualified
      ;; (`column u.nosuchcol does not exist`) and a bare one quoted. We
      ;; always emit the bare form: the only record of what the user
      ;; typed is the Column node's `.getTable`, and by here the
      ;; reference is a resolved attribute. `[:aliased alias …]` looks
      ;; like the qualifier but only means "alias differs from table
      ;; name", so using it mis-qualifies `SELECT nosuchcol FROM t u`.
      ;; The SQLSTATE — what clients branch on — is right either way.
      (throw (ex-info (str "column \"" (name attr) "\" does not exist")
                      {:error :undefined-column
                       :sqlstate "42703"
                       :column (name attr)}))
      ;; No attribute anywhere in that namespace, and it is not a
      ;; relation this query has in scope: the QUALIFIER is the thing
      ;; that does not resolve. `SELECT other.a FROM uc` bound
      ;; `?other_eid` to nothing, so the query failed internally and
      ;; the client got an empty result rather than an error.
      (throw (ex-info (str "missing FROM-clause entry for table \""
                           (namespace attr) "\"")
                      {:error :undefined-table
                       :sqlstate "42P01"
                       :table (namespace attr)})))))

(defn- inherited-value! [ctx alias cache-key projection]
  (let [branches (inheritance-branches ctx alias)
        cvars (:col->var ctx)]
    (or (get @cvars cache-key)
        (let [value (fresh-var! ctx)
              eid (entity-var! ctx alias)]
          (add-clause! ctx (with-meta (inheritance/branch-clause branches eid value (partial projection eid))
                             {::inherited-read [eid value]}))
          (swap! (:nullable-vars ctx) conj value)
          (swap! cvars assoc cache-key value)
          value))))

(defn inherited-tableoid! [ctx alias]
  (inherited-value! ctx alias [alias ::tableoid]
                    (fn [_ branch] (list 'ground (:oid branch)))))

(defn- column-alias [attr]
  (if (vector? attr) (second attr) (namespace attr)))

(defn- inherited-col-var! [ctx attr]
  (let [alias (column-alias attr)
        kw (attr-of ctx attr)]
    (validate-column! ctx kw)
    (inherited-value! ctx alias [alias kw]
                      (fn [eid branch]
                        (list 'get-else '$ eid (get (:attrs branch) kw) :__null__)))))

(defn col-var!
  "Get or create the logic variable for an attribute.

   For ordinary columns, binds the var via `get-else` so rows without the
   column still flow through (bound to the `:__null__` sentinel). This
   models SQL NULL semantics — a missing attribute is NULL, not a reason
   to drop the row — and the var is recorded in `:nullable-vars` so
   comparison predicates can wrap it in null-guards (three-valued logic).

   Exception: when the entity is a LEFT JOIN right-side var (already
   registered in `:left-join-evars`), emit a plain data pattern instead.
   The LEFT JOIN or-join construction (run later in translate-select)
   identifies those patterns and relocates them into the matched branch,
   synthesising `:__null__` via `ground` in the unmatched branch. A
   get-else with the LEFT JOIN sentinel entity-id would otherwise throw.
   These vars are still added to `:nullable-vars` so null-guards apply.

   `:db.type/ref` columns: when `ctx`'s `:ref-targets` map has an entry
   for the resolved attr, the returned var is the *target-PK value*
   (e.g. for `:order/customer` → the referenced customer's
   `:customer/id`), matching how a real PG FK column projects. Callers
   that need the raw entity-id (only the JOIN-condition rewriter) use
   `ref-eid-var!` instead.

   Handles three forms of attr:
     [:db-id alias-key]        → return entity var for the alias
     [:aliased alias-key kw]   → aliased column (self-joins)
     :ns/col                   → regular column"
  [ctx attr]
  (cond
    ;; [:db-id alias-key] → entity var (not nullable)
    (and (vector? attr) (= :db-id (first attr)))
    (entity-var! ctx (second attr))

    (seq (inheritance-branches ctx (column-alias attr)))
    (inherited-col-var! ctx attr)

    ;; [:aliased alias-key :ns/col] → aliased column for self-joins
    ;; Mirrors the regular keyword branch below: must unpack the
    ;; ref-targets entry's `[target-attr :many]` shape into a (target,
    ;; many?) pair, otherwise an aliased projection of an M2M ref
    ;; column passes the raw vector as a datalog attr and crashes
    ;; with "Bad format for attribute in pattern".
    (and (vector? attr) (= :aliased (first attr)))
    (let [alias-key (nth attr 1)
          kw (attr-of ctx attr)
          _ (validate-column! ctx kw)
          cache-key [alias-key kw]
          cvars (:col->var ctx)
          ref-target-entry (get (:ref-targets ctx) kw)
          [ref-target many?] (cond
                               (vector? ref-target-entry) [(first ref-target-entry) true]
                               (some? ref-target-entry)   [ref-target-entry false]
                               :else                       [nil false])]
      (or (get @cvars cache-key)
          (do
            (check-agg-alias-collision! ctx attr)
            (cond
              ;; M2M ref → emit array-projection fn (same as the
              ;; non-aliased branch).
              many?
              (let [arr-v (symbol (str "?" alias-key "_" (name kw) "_arr"))
                    evar (entity-var! ctx alias-key)]
                (emit-many-ref-array! ctx evar kw ref-target arr-v)
                (swap! cvars assoc cache-key arr-v)
                arr-v)

              :else
              (let [v (symbol (str "?" alias-key "_" (name kw)))
                    evar (entity-var! ctx alias-key)
                    lj? (contains? @(:left-join-evars ctx) evar)]
                (if lj?
                  (add-clause! ctx [evar kw v])
                  (add-clause! ctx [(list 'get-else '$ evar kw :__null__) v]))
                (swap! (:nullable-vars ctx) conj v)
                (if ref-target
                  (let [pk-v (symbol (str "?" alias-key "_" (name kw) "_pk"))]
                    (emit-ref-deref! ctx v pk-v ref-target)
                    (swap! (:nullable-vars ctx) conj pk-v)
                    (swap! cvars assoc cache-key pk-v)
                    pk-v)
                  (do (swap! cvars assoc cache-key v) v)))))))

    ;; Regular keyword :ns/col
    :else
    (let [alias-key (namespace attr)
          resolved-attr (attr-of ctx attr)
          _ (validate-column! ctx resolved-attr)
          cache-key [alias-key resolved-attr]
          cvars (:col->var ctx)
          ref-target-entry (get (:ref-targets ctx) resolved-attr)
          ;; ref-targets value can be either:
          ;;   target-attr           — :db.cardinality/one (deref to single PK)
          ;;   [target-attr :many]   — :db.cardinality/many (PgArray of PKs)
          [ref-target many?] (cond
                               (vector? ref-target-entry) [(first ref-target-entry) true]
                               (some? ref-target-entry)   [ref-target-entry false]
                               :else                       [nil false])]
      (or (get @cvars cache-key)
          (do
            (check-agg-alias-collision! ctx resolved-attr)
            (cond
              ;; :db.cardinality/many ref → PgArray of target PKs.
              ;; Bypasses get-else (which only returns one value for
              ;; multi-cardinality attrs) and the standard col-var!
              ;; flow entirely. The aggregation happens per-row in
              ;; the bound fn, so the surrounding query's row count
              ;; is unchanged.
              many?
              (let [arr-v (symbol (str "?" alias-key "_" (name resolved-attr) "_arr"))
                    evar (entity-var! ctx alias-key)]
                (emit-many-ref-array! ctx evar resolved-attr ref-target arr-v)
                (swap! cvars assoc cache-key arr-v)
                arr-v)

              :else
              (let [v (symbol (str "?" alias-key "_" (name resolved-attr)))
                    evar (entity-var! ctx alias-key)
                    lj? (contains? @(:left-join-evars ctx) evar)]
                (if lj?
                  (add-clause! ctx [evar resolved-attr v])
                  (add-clause! ctx [(list 'get-else '$ evar resolved-attr :__null__) v]))
                (swap! (:nullable-vars ctx) conj v)
                (if ref-target
                  (let [pk-v (symbol (str "?" alias-key "_" (name resolved-attr) "_pk"))]
                    (emit-ref-deref! ctx v pk-v ref-target)
                    (swap! (:nullable-vars ctx) conj pk-v)
                    (swap! cvars assoc cache-key pk-v)
                    pk-v)
                  (do (swap! cvars assoc cache-key v) v)))))))))

;; ---------------------------------------------------------------------------
;; Inner-equijoin unification
;;
;; `a.x = b.y` used to translate as two independent `get-else` bindings
;; plus an `(= ?ax ?by)` predicate. The engine cannot index a predicate,
;; so it materialises the full cross product of the two relations before
;; filtering — O(n²) time AND heap (an 8k-row self-join OOMed a 2 GB
;; heap; the unified form below runs it in ~18 ms). Emitting two plain
;; data patterns that share ONE logic var
;;
;;     [?a_eid :a/x ?j] [?b_eid :b/y ?j]
;;
;; lets the engine hash-join on ?j. SQL NULL semantics survive intact:
;; NULL is stored as an *absent attribute*, so a row with a NULL join
;; key produces no datom and can never match — exactly SQL's
;; `NULL = anything → UNKNOWN → filtered` for INNER joins. (OUTER joins
;; never reach this path; they go through the or-join machinery.)

(defn- plain-join-col
  "When `resolved` (a resolve-column result) denotes a plain data-pattern
   column — a keyword or [:aliased …] attr with no ref-target deref, not
   a derived-table alias (their materialised rows can carry the
   `:__null__` sentinel as a stored value, which would wrongly unify),
   and not an OUTER-JOIN right side — return `{:cache-key k :attr kw
   :evar ?e}`. Else nil."
  [ctx resolved]
  (let [[alias-key attr]
        (cond
          (keyword? resolved)                                   [(namespace resolved) (attr-of ctx resolved)]
          (and (vector? resolved) (= :aliased (first resolved))) [(nth resolved 1) (attr-of ctx resolved)]
          :else nil)]
    ;; `col = $N` / `col = <literal>` / inner equijoins compile to an
    ;; index-seekable data pattern and never reach col-var!, so the
    ;; check has to happen here too — this is how `WHERE nosuchcol = 1`
    ;; slipped through last time.
    (when (and alias-key (keyword? attr))
      (validate-column! ctx attr))
    (when (and alias-key (keyword? attr)
               (nil? (get (:ref-targets ctx) attr))
               (not (contains? (:derived-aliases ctx) alias-key)))
      (let [evar (entity-var! ctx alias-key)]
        (when-not (contains? @(:left-join-evars ctx) evar)
          {:cache-key [alias-key attr] :attr attr :evar evar
           :branches (inheritance-branches ctx alias-key)})))))

(defn- add-key-pattern! [ctx {:keys [evar attr branches]} value]
  (let [clause (if (seq branches)
                 (inheritance/key-clause branches evar attr value)
                 [evar attr value])]
    (add-clause! ctx clause)
    (swap! (:required-join-patterns ctx) conj clause)))

(defn unify-inner-equijoin!
  "Try to translate an INNER-JOIN equality between two plain columns as
   shared-variable data patterns (see comment above). Returns true when
   handled; nil when the caller must fall back to the predicate path
   (ref-deref columns, derived tables, expressions, both vars already
   bound)."
  [ctx l-resolved r-resolved]
  (when-let [l (plain-join-col ctx l-resolved)]
    (when-let [r (plain-join-col ctx r-resolved)]
      (let [cvars (:col->var ctx)
            l-cached (get @cvars (:cache-key l))
            r-cached (get @cvars (:cache-key r))]
        ;; Both columns already bound to distinct vars elsewhere — the
        ;; plain patterns couldn't share a var without rebinding one of
        ;; them; leave it to the predicate path.
        (when-not (and l-cached r-cached)
          (let [jv (or l-cached r-cached
                       (symbol (str "?join" (swap! (:var-counter ctx) inc))))]
            ;; If a side was already get-else-bound, the plain pattern
            ;; simply narrows it to rows where the datom exists and
            ;; matches — the sentinel value never appears in storage
            ;; for base tables, so `:__null__` rows drop out (correct
            ;; for INNER joins).
            (add-key-pattern! ctx l jv)
            (add-key-pattern! ctx r jv)
            (when-not l-cached (swap! cvars assoc (:cache-key l) jv))
            (when-not r-cached (swap! cvars assoc (:cache-key r) jv))
            true))))))

(defn bind-col-value!
  "Translate `col = <constant>` as a value-bound data pattern
   `[?eid :attr v]` — an indexable clause — instead of a get-else
   binding plus `(= ?col v)` predicate over every row. Only sound in a
   top-level conjunctive context (the caller guards that) and only
   emitted when the constant's runtime class matches the attribute's
   declared valueType, so pattern-equality can't diverge from
   predicate-equality on cross-type comparisons. Returns true when
   handled."
  [ctx resolved v]
  (when (and (some? v) (not (symbol? v)) (not (seq? v)) (not= :__null__ v))
    (when-let [c (plain-join-col ctx resolved)]
      (let [vtype (get-in (:schema ctx) [(:attr c) :db/valueType])
            match? (case vtype
                     :db.type/long    (instance? Long v)
                     :db.type/string  (instance? String v)
                     :db.type/boolean (instance? Boolean v)
                     :db.type/uuid    (instance? java.util.UUID v)
                     :db.type/keyword (keyword? v)
                     false)]
        (when match?
          (add-key-pattern! ctx c v)
          (when (and (empty? (:branches c)) (get-in (:schema ctx) [(:attr c) :db/unique]))
            (reset! (:unique-value-bound? ctx) true))
          true)))))

(defn bind-col-param!
  "Translate `col = $N` (extended-protocol parameter) as a data pattern
   `[?e :attr ?pN]` whose value var is `:in`-bound at Execute — the
   engine seeks the index with the bound value instead of scanning a
   get-else binding + equality predicate (this was why `pgbench -M
   prepared` point lookups were 10x slower than interpolated literals).
   SQL `col = NULL` must yield zero rows: Execute-time coercion replaces
   NULL (and values that cannot inhabit the column's storage type) with
   the private seek-no-match sentinel, so the pattern remains an index
   seek and cannot become a nil wildcard scan. Same soundness rules as
   bind-col-value! (top-level conjunct, plain column). Returns true when
   handled."
  [ctx resolved pvar]
  (when (symbol? pvar)
    (when-let [c (plain-join-col ctx resolved)]
      (when-let [param-idx (some (fn [[idx v]] (when (= v pvar) idx))
                                 @(:param-placeholders ctx))]
        (let [attr-schema (get-in (:schema ctx) [(:attr c)])
              vtype (:db/valueType attr-schema)
              pg-type (or (get-in (:hints ctx) [(:attr c) :pg-type])
                          (:pg/type attr-schema)
                          (:datahike.pg/type attr-schema))
              pg-base (some-> pg-type
                              types/normalize-sql-type-name
                              (str/replace #"\s*\([^)]*\)" "")
                              str/trim)
              param-oid (get params/*declared-param-oids* param-idx)
              ;; PostgreSQL compares an exact column with a float parameter
              ;; in floating-point space. That relation is many-to-one above
              ;; 2^53, so it cannot be represented by reverse-coercing the
              ;; parameter to one exact AVET key. Keep the predicate path.
              float-param? (contains? #{types/oid-float4 types/oid-float8}
                                      param-oid)
              exact-storage? (contains? #{:db.type/long :db.type/bigdec} vtype)
              ;; Keep this an audited allowlist. Native bigint/ref/tuple and
              ;; temporal carriers need their own exact SQL-parameter to
              ;; storage-key proof; falling back to sql-eq? is slower but
              ;; correct. In particular :db.type/bigint stores BigInteger,
              ;; not the Long advertised at the wire boundary.
              ;; The PostgreSQL logical type matters as much as Datahike's
              ;; carrier. jsonb, bpchar, bit strings, time, tsvector and
              ;; extension types can all be :db.type/string while defining
              ;; equality that is NOT Java String equality. A carrier-only
              ;; allowlist made prepared jsonb `1.00 = 1` silently miss.
              seek-storage?
              (case vtype
                :db.type/long
                (or (nil? pg-base)
                    (= :integer (types/cast-category pg-base)))

                ;; Datahike's sorted value comparator treats NaN as equal to
                ;; unrelated finite values. A value-position AVET seek can
                ;; therefore return arbitrary rows for NaN; retain the exact
                ;; SQL predicate until the core comparator has a PostgreSQL-
                ;; compatible total float order.
                (:db.type/double :db.type/float) false

                :db.type/bigdec
                (or (nil? pg-base)
                    (contains? #{:numeric :money}
                               (types/cast-category pg-base)))

                :db.type/string
                (or (nil? pg-base)
                    (contains? #{"text" "varchar" "character varying" "name"}
                               pg-base))

                :db.type/boolean
                (or (nil? pg-base)
                    (= :boolean (types/cast-category pg-base)))

                :db.type/uuid
                (or (nil? pg-base)
                    (= :uuid (types/cast-category pg-base)))

                (:db.type/keyword :db.type/symbol) true
                false)]
          (when (and seek-storage?
                     (not (and float-param? exact-storage?)))
            (let [;; A datom pattern matches by value equality, which is
            ;; type-sensitive, so the seek key must be the type the
            ;; column actually STORES. bind-col-value! has always known
            ;; this -- it refuses the fast path outright when the
            ;; constant's class disagrees -- but this parameter path had
            ;; no check at all, and it is the one a rewritten literal
            ;; takes. Once a decimal literal became numeric, `WHERE f =
            ;; 1.5` on a float8 column seeked with a BigDecimal and
            ;; matched nothing. Narrowing keeps the seek AND makes it
            ;; correct; see fns/seek-key for the not-representable case.
                  kvar (fresh-var! ctx)]
        ;; Coerce once at the prepared-argument boundary and make the
        ;; storage-compatible key an ordinary scalar :in binding.  Keeping
        ;; seek-key as a query function made the AVET pattern look unbound to
        ;; Datahike's direct executor and turned a point lookup into relation
        ;; processing.  A separate binding per occurrence is necessary when
        ;; one `$N` is compared with columns of different storage types.
              (swap! (:in-params ctx) conj kvar)
              (swap! (:in-args ctx) conj (params/seek-param-ref param-idx vtype))
              (add-key-pattern! ctx c kvar)
              (when (and (empty? (:branches c)) (get-in (:schema ctx) [(:attr c) :db/unique]))
                (reset! (:unique-value-bound? ctx) true))
              true)))))))

;; ---------------------------------------------------------------------------
;; Expression helpers

(defn propagate-nullability!
  "Flag `result-var` as nullable if anything in `sources` is.

   SQL functions and operators are strict, so a computed value is NULL
   whenever an input is. Recording that is what lets `null-guard-clauses`
   derive a guard for a COMPUTED operand -- without it, `NOT (a + b = 30)`
   and `NOT (upper(s) = 'AA')` guarded nothing and kept the rows where the
   operand is NULL, which PostgreSQL excludes.

   Over-approximating is safe. A non-strict form such as `coalesce(a, 0)`
   gets flagged too, but its guard then simply always passes; the only
   other reader of `:nullable-vars` is ORDER BY, where the flag just
   selects the null-aware comparator."
  [ctx result-var sources]
  (when (symbol? result-var)
    (let [nullable @(:nullable-vars ctx)]
      (when (some (fn [x] (or (and (symbol? x) (contains? nullable x))
                              (nil? x)
                              (= :__null__ x)))
                  (tree-seq coll? seq sources))
        (swap! (:nullable-vars ctx) conj result-var))))
  result-var)

(def ^:dynamic *defer-expression-materialization*
  "Keep compound forms nested so a short-circuiting parent (CASE/COALESCE)
   can decide whether to evaluate them. Analysis and input registration still
   happen eagerly; only runtime function-binding clauses are deferred."
  false)

(defn materialize-arg!
  "If arg is a compound form (seq), bind it to a fresh var via a
   function-binding clause and return the var. Otherwise return arg.

   The fresh var inherits the nullability of the form: SQL functions and
   operators are strict, so `a + b`, `upper(s)` and `abs(a)` are NULL
   whenever an input is. Recording that in `:nullable-vars` is what lets
   `null-guard-clauses` derive a guard for a COMPUTED operand -- without
   it, `NOT (a + b = 30)` guarded nothing and kept the rows where the sum
   is NULL, which PostgreSQL excludes.

   Over-approximating is safe. A non-strict form such as `coalesce(a, 0)`
   gets flagged too, but its guard then simply always passes; the only
   other reader of `:nullable-vars` is ORDER BY, where the flag just
   selects the null-aware comparator."
  [ctx arg]
  (if (and (seq? arg) (not *defer-expression-materialization*))
    (let [v (fresh-var! ctx)]
      (propagate-nullability! ctx v arg)
      (add-clause! ctx [arg v])
      v)
    arg))

(defn null-guard-clauses
  "Return a vector of predicate clauses that assert none of the supplied
   vars is the `:__null__` sentinel. Used to make comparison predicates
   null-safe per SQL's three-valued logic: `col op V` when col IS NULL
   yields UNKNOWN, and WHERE treats UNKNOWN as FALSE (row filtered).

   Only vars that were emitted via col-var! (and therefore recorded in
   `:nullable-vars`) need guarding — other vars cannot be `:__null__`."
  [ctx vars]
  (let [nullable @(:nullable-vars ctx)]
    (vec (keep (fn [v]
                 (when (and (symbol? v) (contains? nullable v))
                   [(list 'not= v :__null__)]))
               vars))))

(defn make-columns-optional!
  "Convert plain data patterns for the given variable symbols to get-else.
   Used by COALESCE, NULLIF, CASE — functions that handle NULLs explicitly.
   Skips patterns whose entity var is a LEFT JOIN right-side entity var,
   because those patterns will be moved inside the or-join where NULL
   synthesis is handled by the matched/unmatched branches."
  [ctx vars]
  (let [lj-evars @(:left-join-evars ctx)
        required @(:required-join-patterns ctx)]
    (doseq [v vars :when (symbol? v)]
      (let [clauses @(:where-clauses ctx)
            match (first (filter (fn [c]
                                   (and (vector? c) (= 3 (count c))
                                        (= v (nth c 2))
                                        (keyword? (second c))
                                        (symbol? (first c))))
                                 clauses))]
        (when (and match
                   ;; Don't convert patterns on LEFT JOIN right-side entity vars.
                   ;; The LEFT JOIN or-join handles NULL synthesis for these.
                   (not (contains? lj-evars (first match)))
                   ;; Nor equi-join unification patterns — they ARE the join.
                   (not (contains? required match)))
          (let [[evar attr _] match
                ;; Replace in-place to preserve clause ordering (critical for binding resolution)
                replacement [(list 'get-else '$ evar attr :__null__) v]]
            (reset! (:where-clauses ctx)
                    (mapv (fn [c] (if (= c match) replacement c))
                          @(:where-clauses ctx)))))))))

(defn collect-vars
  "Collect all logic variables (symbols starting with ?) from a form."
  [form]
  (cond
    (symbol? form) (when (str/starts-with? (str form) "?") #{form})
    (sequential? form) (into #{} (mapcat collect-vars) form)
    (map? form) (into #{} (mapcat collect-vars) (vals form))
    :else #{}))
