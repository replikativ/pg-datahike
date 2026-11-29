(ns datahike.pg.sql.params
  "Prepared-statement parameter substitution and PG OID inference.

   Three concerns live together here because they all deal with the
   `?` / `$N` placeholder lifecycle:

   1. ParamRef record + `param-ref?`. Emitted by translators at Parse
      time inside tx-data / query structures, replaced by real values
      at Execute time via `substitute-params`.

   2. `*bound-params*` dynamic var: when bound to a 0-indexed vector
      of resolved values, translator branches (e.g. the JdbcParameter
      expression) resolve placeholders in-line instead of emitting
      ParamRef. This lets the same translator body serve both
      prepared-Parse (returns structured AST with ParamRefs) and
      re-translation-during-Execute (returns fully-bound form).

   3. OID inference (`infer-param-oid-for-column`,
      `insert-param-oids`, `update-param-oids`, `where-param-oids`) —
      walks a JSqlParser AST, maps each placeholder index to the PG
      type OID of the column it's bound against. Consumed by
      describeParams to populate the ParameterDescription message so
      pgjdbc / psycopg2 / etc. size their binary binds correctly.

   `*parse-db*` is bound by parse-sql (higher-level) to the current
   db snapshot so OID inference can consult :pg/type metadata that
   (:schema db) doesn't surface."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [datahike.pg.catalog.objects :as catalog-objects]
            [datahike.pg.catalog.regoid :as regoid]
            [datahike.pg.datetime.in :as datetime-in]
            [datahike.pg.errors :as errors]
            [datahike.pg.schema :as pgs]
            [datahike.pg.sql.cast :as sql-cast]
            [datahike.pg.sql.coerce :as coerce]
            [datahike.pg.sql.fns :as fns]
            [datahike.pg.types :as types]
            [datahike.pg.sql.assignment-target :as assignment-target])
  (:import [net.sf.jsqlparser.schema Column Table]
           [net.sf.jsqlparser.expression
            AnalyticExpression CastExpression Function JdbcParameter Parenthesis NotExpression
            LongValue StringValue DoubleValue DateValue TimestampValue
            SignedExpression BinaryExpression TimezoneExpression]
           [net.sf.jsqlparser.expression.operators.relational
            Between InExpression ExpressionList ParenthesedExpressionList]
           [net.sf.jsqlparser.expression.operators.conditional
            AndExpression OrExpression]
           [net.sf.jsqlparser.statement.insert Insert]
           [net.sf.jsqlparser.statement.select Select]
           [net.sf.jsqlparser.statement.update Update UpdateSet]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Identifier unquoting (local copy — also re-exported from datahike.pg.sql)

(def ^:const max-identifier-bytes
  "PostgreSQL's NAMEDATALEN - 1 (pg_config_manual.h). Identifiers longer
   than this are truncated; PG also emits a NOTICE, which we don't."
  63)

(defn fold-identifier
  "Apply PostgreSQL's case rule to an already-unquoted identifier:
   fold ASCII A-Z to lower case, and truncate to 63 bytes.

   ASCII-only, and deliberately not `.toLowerCase` of any flavour.
   PostgreSQL's `downcase_truncate_identifier` (scansup.c) only maps
   A-Z under standard encodings — verified against a UTF8 server, where
   `CREATE TABLE ÄTest` yields the relation `Ätest`: the `T` folded, the
   `Ä` did not. A Unicode-aware fold would produce `ätest` and miss it.

   Being ASCII-only also sidesteps the locale trap that would otherwise
   need guarding against: `clojure.string/lower-case` uses the default
   locale, under which Turkish folds \"ID\" to \"ıd\" and every
   identifier on the server silently mis-resolves.

   Truncation is by BYTES, without splitting a character — PG uses
   pg_mbcliplen for the same reason."
  [^String s]
  (when s
    (let [n (.length s)
          sb (StringBuilder. n)]
      (dotimes [i n]
        (let [c (.charAt s i)]
          (.append sb (if (and (>= (int c) (int \A)) (<= (int c) (int \Z)))
                        (char (+ (int c) 32))
                        c))))
      (let [folded (.toString sb)]
        (if (<= (alength (.getBytes folded java.nio.charset.StandardCharsets/UTF_8))
                max-identifier-bytes)
          folded
          (loop [end (min (.length folded) max-identifier-bytes)]
            (let [cand (subs folded 0 end)]
              (if (<= (alength (.getBytes cand java.nio.charset.StandardCharsets/UTF_8))
                      max-identifier-bytes)
                cand
                (recur (dec end))))))))))

(defn unquote-ident
  "Normalise a SQL identifier to the form used as a Datahike name.

   PostgreSQL folds UNQUOTED identifiers to lower case at parse time and
   leaves quoted ones alone, so `CREATE TABLE MixedCase` names the table
   `mixedcase` while `\"MixedCase\"` names it `MixedCase`. We used to
   store whatever was typed, which meant `SELECT ... FROM mixedcase`
   raised 42P01 for a table created as `MixedCase`, and — worse —
   `pg_class.relname` reported `MixedCase`, so a client that folds the
   name (as PostgreSQL does) and reflects it found nothing.

   The fold has to happen HERE rather than in the callers: the
   quoted/unquoted distinction lives only in the raw text JSqlParser
   hands us, and is gone the moment the quotes are stripped.

   A quoted identifier also un-escapes doubled quotes: `\"a\"\"b\"` is
   the single name `a\"b`."
  [^String s]
  (if (and s (>= (count s) 2) (str/starts-with? s "\"") (str/ends-with? s "\""))
    (str/replace (subs s 1 (dec (count s))) "\"\"" "\"")
    (fold-identifier s)))

;; ---------------------------------------------------------------------------
;; Placeholder record + dynamic vars

(defrecord ParamRef [idx])

(defn param-ref?
  "True when `x` is a parameter placeholder emitted by translate-* during
   prepared-statement parsing. Appears in tx-data (INSERT/UPDATE VALUES)
   and nested inside parsed structures that the handler walks at Bind/
   Execute time to substitute real values."
  [x]
  (instance? ParamRef x))

(defn seek-param-ref
  "Return a ParamRef whose bound value is coerced once into the exact
   Datahike storage representation required by an indexed equality seek.

   Keep the coercion as data on the placeholder rather than as a closure so
   parsed plans remain readable and comparable.  A single SQL parameter can
   be compared with columns of different storage types; callers therefore
   create one transformed ParamRef per seek instead of mutating the raw
   parameter binding shared by every occurrence of `$N`."
  [idx value-type]
  (assoc (->ParamRef idx) ::coercion [:seek-key value-type]))

(defn transform-param-ref
  "Return `ref` with an Execute-time value transformation appended.

   INSERT translation encounters explicit casts before Bind has supplied a
   parameter value. Keeping the transformation on the ParamRef lets Parse
   remain value-free while preserving the cast's semantics when the concrete
   value arrives. A vector is used because casts can nest; transformations
   run from the innermost cast to the outermost one."
  [ref f]
  (update ref ::transforms (fnil conj []) f))

(defn expression-param-ref
  "Placeholder for an INSERT VALUES expression over parameters
   (`$2 || 'x'`, `$3 + 1`). Parse has no values, so evaluation waits for
   Bind: `f` receives the 0-based vector of bound values $1..$`max-idx`
   and returns the expression's value. Casts wrapping the expression
   still compose through `transform-param-ref`."
  [max-idx f]
  (assoc (->ParamRef max-idx) ::expression f))

(defn resolve-param-ref
  "Resolve one ParamRef through the 1-based `fetch` function, applying any
   boundary coercion carried by the placeholder."
  [ref fetch]
  (let [value (reduce (fn [v f] (f v))
                      (if-let [expression (::expression ref)]
                        (expression (mapv fetch (range 1 (inc (long (:idx ref))))))
                        (fetch (:idx ref)))
                      (::transforms ref))]
    (case (first (::coercion ref))
      :seek-key
      ;; SQL `col = NULL` is UNKNOWN and therefore cannot match.  A nil
      ;; Datahike pattern component means wildcard, so never pass nil into
      ;; the index seek: use the same no-match sentinel as an inexact numeric
      ;; comparison instead.
      (let [value-type (second (::coercion ref))]
        (if (or (nil? value) (= :__null__ value))
          (fns/seek-no-match-key value-type)
          (fns/seek-key value value-type)))

      value)))

(def ^:dynamic *bound-params*
  "Dynamically bound at Execute time to a 0-indexed vector (or nil if
   no params). When set, translate-expr's JdbcParameter branch resolves
   placeholders to concrete values in-line; otherwise (Parse time) it
   emits `?pN` in-param vars and records the index in ctx.

   This split lets the same translator body serve both prepared-Parse
   and re-translation-during-Execute (UPDATE/DELETE keep where-expr as
   a JSqlParser AST and re-translate on each Execute)."
  nil)

(def ^:dynamic *statement-time*
  "The wall-clock instant captured at statement execution."
  nil)

(defn transaction-time []
  (or datetime-in/*transaction-time* *statement-time* (java.util.Date.)))

(def ^:dynamic *analysis-only?*
  "Internal lowering mode for plain EXPLAIN. Catalog/schema reads are allowed;
   represented query rows and expression effects must not be produced."
  false)

(defn require-execution!
  "Reject a row-producing path without an analysis implementation. Call before
   invoking the producer; a discarded result would still execute its effects."
  [producer]
  (when *analysis-only?*
    (throw (ex-info (str "EXPLAIN analysis does not support " producer)
                    {:sqlstate "0A000" :error :feature-not-supported
                     :feature producer}))))

(def ^:dynamic *assignment-programs*
  "Internal generated-expression programs, keyed by their owned AST placeholder
   names. Only immutable program metadata belongs here; values/markers are built
   separately for each executing row. Not a SQL function registry."
  {})

(def ^:dynamic *scalar-subquery-cache*
  "Execution-local memo table for uncorrelated scalar subqueries.

   Parsed plans are shared by the global SQL cache, so mutable memo state must
   never be captured by a translated plan. The server binds a fresh atom for
   each statement execution; direct translator users may leave this nil, in
   which case scalar subqueries are evaluated without memoization."
  nil)

(def ^:dynamic *row-execute*
  "`(fn [plan db] rows)` running a translated one-row SELECT the way the
   server runs any other: with the passes that follow the query, which is
   what resolves a deferred sequence call. Bound for the statement's
   execution; without it a row projection runs the query alone."
  nil)

(def ^:dynamic *session-dependent?*
  "An atom set while translating a statement that reads a value of the
   SESSION -- `current_schema`, `current_database()`. Such a translation
   closes over the session it was translated for, because a Datalog
   function runs outside the connection's dynamic scope, so the result
   must not be shared through the server-wide parse cache."
  nil)

(defn session-dependent!
  "Mark the statement being translated as reading a session value."
  []
  (some-> *session-dependent?* (reset! true)))

(def ^:dynamic *materialisation-params?*
  "Atom set while translating a statement that MATERIALISES a relation --
   a derived table or a CTE -- whose body reads a `$n`. Those rows are
   produced by running the body at parse time, before Bind, so the body
   would see unbound placeholders and the relation would come out EMPTY:
   `SELECT * FROM (SELECT id FROM t WHERE id = ?) x` answered no rows at
   all, for any binding. The server re-parses such a statement at Execute
   with `*bound-params*` in scope, where the translator resolves the
   placeholders inline and the body runs with real values."
  nil)

(defn materialisation-params!
  "Mark the statement being translated as materialising a relation from a
   parameterised body."
  []
  (some-> *materialisation-params?* (reset! true)))

(def ^:dynamic *session-state*
  "The current pgwire connection's session-state atom while SQL is being
   translated. Session-valued expressions capture the atom (rather than a
   snapshot) so a prepared statement observes later SET/RESET changes. Nil
   for callers that use the SQL translator without a server session."
  nil)

(def ^:dynamic *session-prepared*
  "The current connection's PREPAREd statements atom (name -> record),
   for `pg_prepared_statements`.

   Catalog rows are materialized from the database, and a prepared
   statement is not in the database -- it lives for one connection and
   dies with it. So the view needs the session the way
   `*session-state*` does, and for the same reason. Nil outside a
   server session, which the view reads as no statements."
  nil)

(def ^:dynamic *query-string*
  "The query string the client submitted, PostgreSQL's
   `debug_query_string`. For a Simple Query that is the WHOLE message,
   semicolons and sibling statements included -- which is what
   `pg_prepared_statements.statement` reports, and it differs from the
   one statement being executed. Nil outside a server session."
  nil)

(def ^:dynamic *session-cursors*
  "The current connection's DECLAREd cursors atom, for `pg_cursors`.
   Session-scoped for the same reason as [[*session-prepared*]]."
  nil)

(def ^:dynamic *parse-db*
  "Bound by parse-sql to the live db snapshot so downstream helpers
   (e.g. pg-type-of-attr) can consult Datahike for attribute metadata
   that :schema doesn't surface (:pg/type and friends). Not meant to
   flow beyond the parse phase — clear it before dispatching to the
   execute path."
  nil)

(def ^:dynamic *inference-table-resolver*
  "Resolve a Table node to its storage namespace during type inference."
  nil)

(defn inference-table-name [^Table table]
  (when table
    (if *inference-table-resolver*
      (*inference-table-resolver* table)
      (unquote-ident (.getName table)))))

(def ^:dynamic *runtime-db*
  "The live statement snapshot while a translated query executes.

   Runtime subquery functions must read through this binding rather than a
   parse-time db captured in their closure; prepared statements otherwise
   keep returning answers from the snapshot on which they were prepared."
  nil)

(def ^:dynamic *temp-table-map*
  "Session-local `{logical-name physical-name}` mapping bound while parsing.
   Translators that consult persisted schema metadata use the physical name;
   SQL-facing relation and column resolution continues to use the logical one."
  {})

(def ^:dynamic *session-relations*
  "Namespace context for range variables, retained when a bound plan reparses nested SQL."
  nil)

(defn session-temp-tables []
  (or (:tables *session-relations*) *temp-table-map*))

(def ^:dynamic *cancel*
  "The current pgwire statement's cancellation token, or nil outside a
   cancellable execution. Translation-time work and nested queries use the
   same IDeref as the top-level Datahike query so CancelRequest and
   statement_timeout cannot be stranded at a subquery boundary."
  nil)

(defn check-cancel!
  "Raise Datahike's protocol-neutral cancellation marker when the current
   statement has been cancelled. Cheap and nil-safe for non-server callers."
  []
  (when-let [^clojure.lang.IDeref cancel *cancel*]
    (when (.deref cancel)
      (throw (ex-info "query canceled" {:datahike/canceled true})))))

(defn declare-scoped-inputs
  "Add every scalar :in var an `or-join` / `not-join` body uses to that clause's
   declared var list.

   Those two forms unify ONLY the vars they declare with the rest of the query; any
   other var in the body is a fresh one. The translator computes the lists from the
   columns a body shares with its surroundings and does not know about wire
   parameters (?pN) or generated inputs, which reach the body as plain vars. Left
   undeclared such a parameter is not the input inside the body — Datomic matches
   it against everything, and datahike refuses the query. Declaring it is what the
   SQL means: a parameter is one value for the whole statement."
  [query]
  (let [ins (into #{} (filter #(and (symbol? %) (= \? (first (name %))))) (:in query))]
    (if (empty? ins)
      query
      (letfn [(used [form]
                (into [] (comp (filter ins) (distinct)) (tree-seq coll? seq form)))
              (fix [form]
                (cond
                  (and (seq? form) ('#{or-join not-join} (first form)))
                  (let [[op vars & body] form
                        body' (map fix body)
                        declared (set (flatten vars))
                        missing (remove declared (used body'))]
                    (if (or (seq missing) (not= body body'))
                      (apply list op (into (vec vars) missing) body')
                      form))

                  (and (seq? form) ('#{or not and} (first form)))
                  (let [body' (map fix (rest form))]
                    (if (= body' (rest form)) form (apply list (first form) body')))

                  ;; a branch written as a vector of clauses
                  (and (vector? form) (every? coll? form) (some seq? form))
                  (let [form' (mapv fix form)] (if (= form' form) form form'))

                  :else form))]
        (let [where (:where query)
              where' (mapv fix where)]
          (if (= where where') query (assoc query :where where')))))))

(defn cancellable-query
  "Ready a normalized query map for execution: declare its scalar inputs in the
   join clauses that use them (see `declare-scoped-inputs`) and attach the
   current statement token. Read the binding here so cached plans never capture
   a session's token."
  [query]
  (check-cancel!)
  (cond-> (declare-scoped-inputs query) *cancel* (assoc :cancel *cancel*)))

(defn cancellation-ticker
  "Make an execution-local check for row loops; poll on entry and every 512
   operations. The checker reads the current binding rather than capturing it."
  []
  (let [operations (volatile! 0)]
    (fn []
      (when (zero? (bit-and (long @operations) 511))
        (check-cancel!))
      (vswap! operations unchecked-inc))))

(defn- enum-values-by-name [db name]
  (when (and db name)
    (let [values (d/q '{:find [?value]
                        :in [$ ?name]
                        :where [[?enum :datahike.pg.enum/name ?name]
                                [?enum :datahike.pg.enum/values ?value]]}
                      db name)]
      (when (seq values)
        (into #{} (map (comp str first)) values)))))

(defn registered-enum-values
  "Return the declared labels for a SQL enum type spelling, or nil."
  ([type-name] (registered-enum-values *parse-db* type-name))
  ([db type-name]
   (enum-values-by-name db (some-> type-name str (str/split #"\.") last unquote-ident))))

(defn- unsafe-enum-values-by-name [db name]
  (if (and db name (get (:schema db) :datahike.pg.enum/unsafe-values))
    (into #{} (map (comp str first))
          (d/q '{:find [?value]
                 :in [$ ?name]
                 :where [[?enum :datahike.pg.enum/name ?name]
                         [?enum :datahike.pg.enum/unsafe-values ?value]]}
               db name))
    #{}))

(defn unsafe-enum-values
  "Return labels added to an existing enum in the speculative transaction."
  [db type-name]
  (unsafe-enum-values-by-name db (some-> type-name str (str/split #"\.") last unquote-ident)))

(defn- assert-enum-label-safe-by-name! [db name label]
  (let [label (str label)]
    (when (contains? (unsafe-enum-values-by-name db name) label)
      (throw (ex-info (str "unsafe use of new value " (pr-str label) " of enum type " name)
                      {:sqlstate "55P04"
                       :hint "New enum values must be committed before they can be used."})))
    label))

(defn assert-enum-label-safe!
  "Raise PostgreSQL's unsafe-new-enum-value error and otherwise return the label."
  [db type-name label]
  (assert-enum-label-safe-by-name!
   db (some-> type-name str (str/split #"\.") last unquote-ident) label))

(defn domain-base-type-oid [db domain]
  (or (:datahike.pg.domain/base-oid domain)
      (when-let [base (:datahike.pg.domain/base-type domain)]
        ;; Old definitions recorded only a name and were stored in public.
        ;; Use the original default path, independent of the caller's path.
        (try
          (binding [regoid/*search-path* ["public"]
                    regoid/*temp-tables* nil]
            (regoid/type-oid db base))
          (catch clojure.lang.ExceptionInfo _ nil)))))

(defn domain-base-object
  "Resolve the registered user type addressed by a domain's base OID."
  [db oid]
  (when (and oid (>= oid catalog-objects/first-user-oid))
    (catalog-objects/object-by-address db catalog-objects/pg-type-oid oid)))

(defn- domain-base-parent-name [db base-oid]
  (let [type (domain-base-object db base-oid)]
    (when (= :domain (:datahike.pg.object/kind type))
      (:datahike.pg.object/name type))))

(defn- declared-domain [db name]
  (when-let [[eid base check-name expression not-null?]
             (first (d/q '{:find [?e ?base ?check-name ?expr ?not-null]
                           :in [$ ?name]
                           :where [[?e :datahike.pg.domain/name ?name]
                                   [?e :datahike.pg.domain/base-type ?base]
                                   [(get-else $ ?e :datahike.pg.domain/check-name :__null__) ?check-name]
                                   [(get-else $ ?e :datahike.pg.domain/check-expr :__null__) ?expr]
                                   [(get-else $ ?e :datahike.pg.domain/not-null false) ?not-null]]}
                         db name))]
    (let [domain (d/entity db eid)]
      {:eid eid :name name :base-type base
       :base-oid (domain-base-type-oid db domain)
       :base-args (:datahike.pg.domain/base-args domain)
       :base-typmods (:datahike.pg.domain/base-typmods domain)
       :default-raw (:datahike.pg.domain/default-raw domain)
       :default-resolved? (:datahike.pg.domain/default-resolved? domain)
       :not-null? (boolean not-null?)
       :check (when (not= :__null__ expression)
                {:constraint (if (= :__null__ check-name) (str name "_check") check-name)
                 :expression expression})})))

(defn- domain-array-element-sql
  "Strip array decorations from an already resolved domain base declaration."
  [base-type]
  (-> base-type
      (str/replace #"(?i)\s+array(?=\s*(?:\[|$))" "")
      (str/replace #"(?:\s*\[\s*\d*\s*\])+\s*$" "")
      str/trim))

(defn- domain-array-type [base-type base-oid]
  (let [syntax (types/parse-array-type-name base-type)
        element-oid (types/array-oid->element-oid base-oid)]
    (when-let [elem (types/oid->elem-kw element-oid)]
      {:elem elem
       :pg-name (str "_" (name elem))
       :ndim (or (:ndim syntax) 1)
       :element-sql (if (= elem (:elem syntax))
                      (domain-array-element-sql base-type)
                      (types/format-type element-oid -1))})))

(defn domain-spec-by-name
  "Resolve a catalog domain name to its storage type and inherited checks."
  [db name]
  (when (and db name)
    (when-let [leaf (declared-domain db name)]
      (loop [current leaf, ancestors (), seen #{}]
        (when (contains? seen (:eid current))
          (throw (ex-info "circular domain base type" {:sqlstate "42P17" :domain (:name leaf)})))
        (let [chain (conj ancestors current)
              parent-name (domain-base-parent-name db (:base-oid current))]
          (if-let [parent (when parent-name (declared-domain db parent-name))]
            (recur parent chain (conj seen (:eid current)))
            {:name (:name leaf)
             :base-type (:base-type current)
             :base-args (:base-args current)
             :base-typmods (:base-typmods current)
             :array-type (domain-array-type (:base-type current) (:base-oid current))
             :base-oid (:base-oid current)
             :default-raw (:default-raw
                           (some #(when (or (:default-resolved? %) (:default-raw %)) %)
                                 (reverse chain)))
             :depth (count chain)
             :not-null? (boolean (some :not-null? chain))
             :checks (into [] (keep :check) chain)}))))))

(defn registered-domain-spec
  "Resolve the domain named by a SQL type spelling."
  ([type-name] (registered-domain-spec *parse-db* type-name))
  ([db type-name]
   (when type-name
     (domain-spec-by-name db (-> (str type-name) (str/split #"\.") last unquote-ident)))))

(defn domain-storage-type
  "Spell the effective database type accepted by the physical column or cast."
  [{:keys [base-type base-args base-typmods]}]
  (let [typmods (or base-typmods (when (seq base-args) (str/join ", " base-args)))]
    (if typmods (str base-type "(" typmods ")") base-type)))

(defn cast-domain-value
  "Coerce to the underlying type and apply all domain constraints."
  [db {:keys [name base-type base-oid array-type not-null? checks] :as domain} value]
  (let [null? (or (nil? value) (= :__null__ value))
        _ (when (and null? not-null?)
            (throw (ex-info "domain not-null violation"
                            {:error :not-null-violation :sqlstate "23502" :domain name})))
        base (when-not null? (domain-base-object db base-oid))
        enum-name (when (= :enum (:datahike.pg.object/kind base))
                    (:datahike.pg.object/name base))
        enum-values (enum-values-by-name db enum-name)
        coerced (cond
                  null? nil
                  array-type
                  (let [coerce-array-value (requiring-resolve 'datahike.pg.sql.stmt/coerce-array-value)]
                    (coerce-array-value value {:elem-type (:elem array-type)
                                               :target-type (:element-sql array-type)
                                               :explicit? true}))
                  enum-values
                  (let [label (str value)]
                    (if (contains? enum-values label)
                      (assert-enum-label-safe-by-name! db enum-name label)
                      (throw (errors/pg-error :invalid-text-representation
                                              {:enum? true :type enum-name :value label}))))
                  :else (sql-cast/cast-scalar value (domain-storage-type domain) {:explicit? true}))]
    (doseq [{:keys [constraint expression]} checks]
      (let [ast (try
                  (net.sf.jsqlparser.parser.CCJSqlParserUtil/parseCondExpression expression)
                  (catch Exception _
                    (net.sf.jsqlparser.parser.CCJSqlParserUtil/parseExpression expression)))
            check-result (requiring-resolve 'datahike.pg.sql.row-eval/check-result)]
        (when (false? (check-result ast {(keyword "" "value") coerced} "" (:schema db) db
                                    {:column-types {"value" (or (:pg-name array-type) base-type)}}))
          (throw (errors/pg-error :check-violation
                                  {:constraint constraint :domain name :value coerced})))))
    (if null? :__null__ coerced)))

(def ^:dynamic *parse-sql*
  "Bound by parse-sql to itself so top-level translate-* entries in
   datahike.pg.sql.stmt can seed `:parse-sql` into make-ctx without a
   cyclic require on sql.clj. Downstream expression translators call
   it to re-parse inner SQL strings for IN / EXISTS subqueries."
  nil)

(def ^:dynamic *notices*
  "Where a statement collects the NOTICE / WARNING / INFO messages it
   produces, as an atom holding a vector of
   `{:severity :sqlstate :message :fields}`. Bound per statement by the
   handler, which attaches whatever accumulated to the QueryResult; the
   wire layer then emits one NoticeResponse each, before the statement's
   own response.

   nil outside a statement, so `notice!` is a no-op there rather than an
   error -- a notice is never worth failing over."
  nil)

(defn notice!
  "Record a notice for the running statement. Severity is PostgreSQL's:
   NOTICE, WARNING, INFO, DEBUG or LOG."
  ([severity message] (notice! severity message nil nil))
  ([severity message sqlstate fields]
   (when-let [a *notices*]
     (swap! a conj (cond-> {:severity severity :message message}
                     sqlstate (assoc :sqlstate sqlstate)
                     (seq fields) (assoc :fields fields))))
   nil))

(def ^:dynamic *statement-handler*
  "The query handler running the current statement, so a plpgsql body
   can run a nested one against the same transaction, temporary tables
   and session. This is what SPI is for PostgreSQL.

   nil outside a statement; a plpgsql call then refuses rather than
   reaching for a connection of its own."
  nil)

(def ^:dynamic *only-tables*
  "The tables this statement named with `ONLY`, lower-cased.

   `FROM ONLY t` reads t WITHOUT the tables that inherit from it.
   JSqlParser drops the word silently -- the Table it hands back is
   just `t` -- so the statement was answered as though ONLY had not
   been written, which is a wrong answer rather than a missing
   feature. The scan happens before the parser and the translator
   reads it here."
  #{})

(def ^:dynamic *only-table-marker* nil)

(defn only-table-marker [sql]
  (loop [marker "__pgdh_only__"]
    (let [comment (str "/*" marker "*/")]
      (if (str/includes? sql comment)
        (recur (str marker "_"))
        comment))))

(defn only-table-reference? [^Table table]
  (when *only-table-marker*
    (loop [token (some-> table .getASTNode .jjtGetFirstToken .specialToken)]
      (when token
        (or (= *only-table-marker* (.-image ^net.sf.jsqlparser.parser.Token token))
            (recur (.-specialToken ^net.sf.jsqlparser.parser.Token token)))))))

(defn only-tables-in
  "Return the target names of ONLY modifiers for UPDATE and DELETE."
  [toks]
  (let [signature (vec (remove #(= :comment (:type %)) toks))]
    (into #{}
          (keep (fn [i]
                  (let [previous (get signature (dec i))
                        modifier (get signature i)
                        first-name (get signature (inc i))
                        table (if (= "." (:text (get signature (+ i 2))))
                                (get signature (+ i 3)) first-name)]
                    (when (and (= :ident (:type previous))
                               (#{"from" "join" "update"} (str/lower-case (:text previous)))
                               (= :ident (:type modifier))
                               (= "only" (str/lower-case (:text modifier)))
                               (#{:ident :quoted} (:type table)))
                      (str/lower-case (unquote-ident (:text table)))))))
          (range 1 (count signature)))))

(def routine-error-key
  "Marks an exception as having escaped a ROUTINE BODY -- a plpgsql
   function's own error, not a translator shortcoming.

   The compiled fast lane returns nil on any exception, which sends the
   statement down the full path and RUNS IT AGAIN. That is right for
   \"this lane cannot plan that shape\", and even for a PostgreSQL error
   the two lanes word differently. It is wrong for an error the user's
   own code raised: the second run reproduces it, having repeated the
   body's side effects, and it made a recursive call cost 2^depth body
   executions."
  ::from-routine)

(def ^:dynamic *routine-depth*
  "How many plpgsql bodies are on the stack. PostgreSQL stops runaway
   recursion with its stack-depth limit; this is the same guard at a
   level we can see."
  0)

(def ^:dynamic *sql-fn-args*
  "The arguments of the `LANGUAGE sql` function whose body is being
   translated, as `{\"argname\" value, 1 value, …}` — by name and by
   1-based position, so a body may spell a parameter either way.

   Bound only while a function body is inlined, so it shadows the
   caller's own `$1` for exactly that extent. The values are ALREADY
   TRANSLATED, which is why an argument used twice in the body is
   evaluated once: `f(random())` with a body of `$1 - $1` is zero, as
   PostgreSQL's inlined form is not."
  nil)

(def ^:dynamic *sql-fn-active*
  "The `name/arity` keys of the SQL functions currently being inlined.
   A body that reaches its own function again is recursive; PostgreSQL's
   `inline_function` gives up on that (`context->active_fns`) and so do
   we, with 42P19 rather than a stack overflow."
  #{})

(def ^:dynamic *from-bindings*
  "When bound (by build-update-tx handling UPDATE ... FROM),
   a map {alias-name → {col-name → literal}} used by the Column branches
   of translate-expr to substitute row-level values
   for references like `src.col` to the current FROM row."
  nil)

(def ^:dynamic *row-scope-aliases*
  "Aliases of *from-bindings* whose columns are placeholders filled per
   row (row-eval's row scope) rather than constants: subqueries that
   reference them correlate against them as against an outer FROM item."
  nil)

(def ^:dynamic *row-scope-tables*
  "{alias table} of a row scope (row-eval) for the statement about to be
   parsed. parse-sql makes it the CURRENT statement's
   (*statement-row-scope-tables*) and clears it for nested statements: a
   subquery sees the row as an outer relation, not as its own FROM item."
  nil)

(def ^:dynamic *nested-parse?*
  "True while parsing SQL nested in a statement -- a subquery, CTE or
   derived table. Such SQL is never a protocol-level system statement:
   `(SELECT nextval('s'))` is a scalar subquery, not the sole-call
   shortcut a client's `SELECT nextval('s')` takes."
  false)

(defn nested-parse-fn
  "`parse-sql` for SQL nested in a statement (see *nested-parse?*)."
  [parse-sql]
  (fn [& args]
    (binding [*nested-parse?* true]
      (apply parse-sql args))))

(def ^:dynamic *statement-row-scope-tables*
  "{alias table} of the row scope of the statement being translated, read
   by ctx/make-ctx so column metadata resolves against the table; values
   come from *from-bindings*. See *row-scope-tables*."
  nil)

(def ^:dynamic *from-binding-oids*
  "Static PostgreSQL types for values supplied through `*from-bindings*`.

   Correlated subqueries are analyzed before any outer row exists. During
   that pass their outer references are represented by SQL NULL values, so
   the values themselves cannot carry a useful type. This parallel
   `{alias -> {column -> oid}}` map preserves each outer column's declared
   type without inventing a representative runtime value."
  nil)

(def ^:dynamic *from-source-aliases*
  "Aliases in *from-bindings* that belong to an UPDATE's FROM clause.
   The binding map can additionally contain the materialised target row
   for correlated expressions; unqualified SQL lookup must not mistake
   that implementation detail for another FROM item."
  nil)

(def ^:dynamic *outer-scope-aliases*
  "Aliases in *from-bindings* that belong to an ENCLOSING query level --
   the outer row of a correlated subquery or a LATERAL item.

   Different from *from-source-aliases* in exactly the way PostgreSQL's
   `colNameToVar` (parse_relation.c) distinguishes levels: it searches
   the innermost level first and stops at the first level with a match;
   ambiguity is only possible WITHIN one level. An UPDATE's FROM items
   share the target's level, so a column both expose is ambiguous. An
   outer row does not: `(SELECT id FROM ft t2 WHERE t2.id = ft.id)`
   resolves the bare `id` to t2, and consults the outer row only when
   the inner level has no such column."
  nil)

(defn level-owners
  "The items of `level` -- a query level as `expr/ctx-level` builds it,
   `{:items [{:alias :relation :columns :columns-unknown?}]}` -- that
   expose `col-name`. PostgreSQL resolves an unqualified name against the
   relations of a level (colNameToVar), which needs each one's columns:
   an alias name alone cannot say who owns what."
  [level col-name]
  (filterv (fn [{:keys [columns columns-unknown?]}]
             (or columns-unknown? (contains? columns col-name)))
           (:items level)))

(defn binding-column-owners
  "Return the aliases in `bindings` that expose `col-name`, restricted to
   `aliases` (default: *from-source-aliases*, when set).

   Presence is tested with contains? so a SQL NULL remains a found value."
  ([bindings col-name]
   (binding-column-owners bindings col-name *from-source-aliases*))
  ([bindings col-name aliases]
   (into [] (keep (fn [[alias row]]
                    (when (and (or (nil? aliases) (contains? aliases alias))
                               (contains? row col-name))
                      alias)))
         bindings)))

(defn ambiguous-column!
  [col-name]
  (throw (ex-info (str "column reference \"" col-name "\" is ambiguous")
                  {:error :ambiguous-column :column col-name :sqlstate "42702"})))

(def ^:dynamic *lateral-outer-aliases*
  "When bound (by the correlated-LATERAL row producer), the set of OUTER
   alias names whose columns are supplied per row through
   `*from-bindings*`.

   Separate from `*from-bindings*` on purpose. Both carry per-row
   substitutions, but only a LATERAL inner needs the implicit-join
   branch suppressed: `c.tid = t.id` there is a filter against a
   constant, not a join against the relation `t`. Keying that
   suppression off `*from-bindings*` itself changed behaviour for every
   other user of it — including the correlated scalar subqueries
   asyncpg's introspection leans on — and cost 37 of its tests."
  nil)

;; ---------------------------------------------------------------------------
;; ParamRef substitution

(declare nextval-marker? call-marker?)

(defn substitute-params
  "Walk `x` replacing every ParamRef with the corresponding bound value
   from `bound` (1-indexed: `(->ParamRef 1)` → `(bound 1)` ... so `bound`
   is either a vector (we nth by idx-1) or a function idx→value).
   Leaves everything else untouched.

   The wire layer calls this at Execute time to resolve placeholders
   inside INSERT tx-data.

   Nil map values are preserved. At the INSERT boundary a present nil
   means explicit SQL NULL, whereas a missing key means the column was
   omitted and its DEFAULT must run. The constraint/default wrapper
   validates that distinction and removes nil entries immediately before
   returning Datahike tx-data.

   Identity preservation: deferred call-markers (`{:fn :nextval ...}`,
   `{:fn :now}`) pass through unchanged — same Clojure object in,
   same object out. Otherwise reduce-kv would mint new marker maps
   and resolve-nextvals! would call the underlying function multiple
   times when the same logical use appears in multiple parts of
   tx-data (e.g. a `:db.fn/call` arg AND an outer entity-map via
   `assoc`)."
  [x bound]
  (let [fetch (if (fn? bound) bound #(nth bound (dec (long %))))]
    (letfn [(walk [v]
              (cond
                (param-ref? v)   (resolve-param-ref v fetch)
                (call-marker? v) v
                (record? v)      v
                (map? v)         (reduce-kv (fn [m k x]
                                              (assoc m k (walk x)))
                                            {} v)
                (vector? v)      (mapv walk v)
                (seq? v)         (map walk v)
                :else            v))]
      (walk x))))

(defn substitute-select-plan
  "Substitute only execution-bearing values in a cached SELECT plan.

   In particular, preserve enriched DB values, schemas, parser functions and
   parameter-index maps by identity. Walking the complete INSERT source plan
   rebuilt those large immutable structures on every prepared Execute."
  [plan fetch]
  (let [sub #(substitute-params % fetch)]
    (cond-> plan
      (contains? plan :in-args) (update :in-args sub)
      (contains? plan :literal-row) (update :literal-row sub)
      (contains? plan :literal-rows) (update :literal-rows sub)
      (contains? plan :compound-exprs) (update :compound-exprs sub)
      (contains? plan :values-rows)
      (-> (update :values-rows #(mapv (fn [row] (substitute-select-plan row fetch)) %))
          (update :sql-limit sub)
          (update :sql-offset sub))
      (contains? plan :project-set) (update :project-set sub)
      (contains? plan :secondary-candidate) (update :secondary-candidate sub)
      (contains? plan :primary-range) (update :primary-range sub)
      (contains? plan :secondary-order-candidate)
      (update :secondary-order-candidate sub)
      (contains? plan :sub-results)
      (update :sub-results
              (fn [branches]
                (mapv #(substitute-select-plan % fetch) branches)))
      (contains? plan :deferred-recursive-ctes)
      (update :deferred-recursive-ctes sub))))

;; ---------------------------------------------------------------------------
;; nextval() marker + resolution
;;
;; Translators emit `{:fn :nextval :seq-name "s"}` for `nextval('s')`
;; expressions in INSERT VALUES / UPDATE SET. These markers can't be
;; resolved at Parse or Bind time — they need a live conn to advance
;; the sequence entity. So they survive substitute-params and are
;; resolved in a sibling pass right before transact, with the same
;; CAS-retry path SELECT nextval(...) uses (PG semantics: nextval is
;; non-transactional — advances stick even if the surrounding tx
;; rolls back, and concurrent advances yield distinct values).

(def ^:private call-fns
  "Function markers translate-* may emit for SQL constructs that must
   be re-evaluated per execute (i.e. NOT cacheable as a parse-time
   value). Resolved by `resolve-nextvals!` against a per-fn resolver."
  #{:nextval :now :eval :random-uuid :uuid-v7 :raise :projection :assignment})

(defn call-marker?
  "True if v is a deferred function-call marker emitted by translate-*
   (`:nextval`, `:now`, and `:eval` — an arbitrary scalar expression in
  INSERT VALUES). These must survive the result-cache intact and be
   resolved per execute."
  [v]
  (and (map? v)
       ;; Some parser maps are sorted by homogeneous key type (for example,
       ;; parameter index -> variable). Looking up :fn in an integer-keyed
       ;; tree map asks its comparator to compare Integer with Keyword.
       (contains? call-fns
                  (some (fn [[k value]] (when (= :fn k) value)) v))))

(defn nextval-marker?
  "Back-compat alias: true only for the nextval flavour of call-marker."
  [v]
  (and (map? v) (= :nextval (:fn v)) (string? (:seq-name v))))

(defn resolve-nextvals!
  "Walk `x` replacing every `{:fn :nextval :seq-name S}` marker with the
   long produced by an actual `nextval('S')` against the live conn.
   Each call commits independently via CAS-retry — same path
   `handle-nextval` uses for `SELECT nextval(...)`. PG semantics:
   non-transactional advances; concurrent callers get distinct values.

   `nextval-fn` is `(fn [seq-name] long-or-throw)`. Decoupling the
   resolver from the conn lets server.clj wire `handle-nextval` in
   without `params.clj` taking a server.clj dependency.

   Sibling shape to `substitute-params`: leaves functions, records,
   and other opaque values alone, recurses into map values / vectors /
   seqs."
  ([x nextval-fn] (resolve-nextvals! x nextval-fn nil))
  ([x nextval-fn eval-fn]
   (resolve-nextvals! x nextval-fn eval-fn
                      (java.util.IdentityHashMap.)))
  ([x nextval-fn eval-fn ^java.util.IdentityHashMap seen]
  ;; Identity-track: the same marker object can appear in multiple
  ;; parts of tx-data (e.g. inside a `:db.fn/call` arg AND in an
  ;; outer entity-map via `assoc`). Resolving it twice would advance
  ;; the sequence twice per logical use, or call now() twice and get
  ;; out-of-sync timestamps within one row. The IdentityHashMap
  ;; keeps marker identity → resolved-value through one walk, so
  ;; each unique marker resolves exactly once. (Callers must resolve
  ;; before any postwalk-based rebuild that would clone — and thus
  ;; un-share — the marker objects; see server.clj's dispatch order.)
  ;;
  ;; The function table here is intentionally minimal — extend by
  ;; adding to call-fns above and a clause here.
   (letfn [(resolve-marker [v]
             (if (.containsKey seen v)
               (.get seen v)
               (let [resolved
                     (case (:fn v)
                       :nextval (nextval-fn (:seq-name v))
                       :now (case (:clock v)
                              :wall (java.util.Date.)
                              :statement (or *statement-time* (java.util.Date.))
                              (transaction-time))
                       :random-uuid (java.util.UUID/randomUUID)
                       :uuid-v7 (coerce/generate-uuid-v7)
                       :raise   (throw (ex-info (:message v) (:data v)))
                           ;; A composed projection resolves its effectful
                           ;; leaves first, then applies the already-compiled
                           ;; scalar operation exactly once.
                       :assignment
                       (let [assignment-fn (:assignment-fn v)]
                         (when-not (ifn? assignment-fn)
                           (throw (ex-info "invalid deferred assignment" {})))
                         ;; The program stages children itself. In particular,
                         ;; no RHS is walked before subscript NULL validation.
                         (assignment-fn walk))
                       :projection (let [projection-fn (:projection-fn v)]
                                     (when-not (ifn? projection-fn)
                                       (throw (ex-info
                                               "invalid deferred projection"
                                               {:projection v
                                                :projection-fn-type
                                                (some-> projection-fn class str)})))
                                     (walk (apply projection-fn
                                                  (mapv walk (:args v)))))
                           ;; An arbitrary scalar expression in INSERT
                           ;; VALUES. Deferred rather than folded at parse
                           ;; time for the same reason `now()` is: the parse
                           ;; is cached, and a volatile function folded there
                           ;; would freeze on the first execution.
                       :eval    (if eval-fn
                                  (eval-fn (:sql v))
                                  (:sql v)))]
                 (.put seen v resolved)
                 resolved)))
           (walk [v]
             (cond
               (call-marker? v) (resolve-marker v)
               (record? v)      v
               (map? v)         (reduce-kv (fn [m k x] (assoc m k (walk x)))
                                           {} v)
               (vector? v)      (mapv walk v)
               (seq? v)         (map walk v)
               :else            v))]
     (walk x))))

;; ---------------------------------------------------------------------------
;; AST parameter-index walker

(defn has-param-marker?
  "Fast scan: does SQL contain a `?` or `$N` placeholder OUTSIDE a
   quoted string, dollar-quoted body, or comment? When false, the
   parser doesn't need to walk the AST for parameter indices — a
   real win for pg_dump-style INSERTs (literal-only) where the
   reflection-based AST walk dominated parse time.

   pgjdbc rewrites `?` to numbered `$N` before sending Parse, so the
   on-wire SQL never has `?` from a JDBC client — must detect both
   forms."
  [^String sql]
  (let [n (long (.length sql))]
    (loop [i (long 0), in-sq false, in-dq false, in-dollar false, dollar-tag nil]
      (if (>= i n)
        false
        (let [c (.charAt sql i)]
          (cond
            ;; Found `?` in non-quoted, non-comment context.
            (and (not in-sq) (not in-dq) (not in-dollar) (= c \?))
            true

            ;; Found `$N` (digit follows `$`) in non-quoted, non-
            ;; comment context. Plain `$$...$$` (no digit, no tag)
            ;; is the dollar-quote case, handled below.
            (and (not in-sq) (not in-dq) (not in-dollar)
                 (= c \$) (< (inc i) n)
                 (Character/isDigit (.charAt sql (unchecked-inc i))))
            true

            ;; Dollar-quoted string body.
            (and (not in-sq) (not in-dq) in-dollar)
            (let [taglen (long (.length ^String dollar-tag))]
              (if (and (= c \$) (<= (+ i taglen) n)
                       (= dollar-tag (subs sql i (+ i taglen))))
                (recur (+ i taglen) in-sq in-dq false nil)
                (recur (unchecked-inc i) in-sq in-dq in-dollar dollar-tag)))

            ;; Potential dollar-quote start.
            (and (not in-sq) (not in-dq) (= c \$))
            (let [tag-end (long (loop [j (unchecked-inc i)]
                                  (if (>= j n) j
                                      (let [c2 (.charAt sql j)]
                                        (if (or (Character/isLetterOrDigit c2) (= c2 \_))
                                          (recur (unchecked-inc j)) j)))))]
              (if (and (< tag-end n) (= \$ (.charAt sql tag-end)))
                (recur (unchecked-inc tag-end) in-sq in-dq true (subs sql i (unchecked-inc tag-end)))
                (recur (unchecked-inc i) in-sq in-dq in-dollar dollar-tag)))

            ;; '...'
            (and (not in-dq) (= c \'))
            (recur (unchecked-inc i) (not in-sq) in-dq in-dollar dollar-tag)

            ;; "..."
            (and (not in-sq) (= c \"))
            (recur (unchecked-inc i) in-sq (not in-dq) in-dollar dollar-tag)

            ;; -- line comment
            (and (not in-sq) (not in-dq) (not in-dollar)
                 (= c \-) (< (inc i) n) (= \- (.charAt sql (unchecked-inc i))))
            (let [eol (long (.indexOf sql (int \newline) (int i)))]
              (recur (if (neg? eol) n (unchecked-inc eol)) in-sq in-dq in-dollar dollar-tag))

            ;; /* block comment */ — NESTED, as PostgreSQL's are. A `?`
            ;; or `$1` inside a comment is not a parameter, and ending
            ;; the scan at the first `*/` of `/* a /* b */ $1 */` would
            ;; report one.
            (and (not in-sq) (not in-dq) (not in-dollar)
                 (= c \/) (< (inc i) n) (= \* (.charAt sql (unchecked-inc i))))
            (let [end (long (loop [j (+ i 2) depth 1]
                              (cond
                                (>= (inc j) n) n
                                (and (= \/ (.charAt sql j)) (= \* (.charAt sql (unchecked-inc j))))
                                (recur (+ j 2) (inc depth))
                                (and (= \* (.charAt sql j)) (= \/ (.charAt sql (unchecked-inc j))))
                                (if (= depth 1) (+ j 2) (recur (+ j 2) (dec depth)))
                                :else (recur (unchecked-inc j) depth))))]
              (recur end in-sq in-dq in-dollar dollar-tag))

            :else
            (recur (unchecked-inc i) in-sq in-dq in-dollar dollar-tag)))))))

(defn ast-param-indices
  "Recursively walk a JSqlParser AST, returning a sorted set of
   1-based parameter indices (`?` / `$N` placeholders).

   Uses reflection to traverse any node's zero-arg getters. This is
   called once per Parse to determine how many parameters a prepared
   statement expects — the cost is bounded by AST size, which is tiny
   compared to query execution."
  [node]
  (let [seen (java.util.IdentityHashMap.)
        walk (fn walk [n]
               (cond
                 (nil? n) #{}
                 (instance? JdbcParameter n) #{(.getIndex ^JdbcParameter n)}
                 (.containsKey seen n) #{}
                 (or (string? n) (number? n) (boolean? n) (keyword? n)) #{}
                 :else
                 (do (.put seen n true)
                     (cond
                       (instance? java.lang.Iterable n)
                       (reduce (fn [s v] (into s (walk v))) #{} n)
                       (.isArray (class n))
                       (if (.isPrimitive (.getComponentType (class n)))
                         #{}
                         (reduce (fn [s v] (into s (walk v))) #{} n))
                       ;; JSqlParser AST node: scan no-arg getters
                       (.startsWith (.getName (class n)) "net.sf.jsqlparser.")
                       (let [ms (.getMethods (class n))]
                         (reduce
                          (fn [acc ^java.lang.reflect.Method m]
                            (let [mn (.getName m)]
                              (if (and (zero? (count (.getParameterTypes m)))
                                       (or (.startsWith mn "get") (.startsWith mn "is"))
                                       (not (= "getClass" mn))
                                       (not (= "getDataType" mn)))
                                (try (into acc (walk (.invoke m n (object-array 0))))
                                     (catch Throwable _ acc))
                                acc)))
                          #{} ms))
                       :else #{}))))]
    (into (sorted-set) (walk node))))

(defn ast-columns
  "Return every distinct top-level Column reachable from a JSqlParser AST.

   This deliberately uses the same guarded reflective traversal as
   `ast-param-indices`; statement-level name-resolution checks need to see
   columns inside predicates and RETURNING expressions without maintaining a
   second, inevitably incomplete list of AST node classes.  Nested SELECTs
   form their own name-resolution scope and are deliberately opaque here."
  [node]
  (let [seen (java.util.IdentityHashMap.)
        columns (transient [])]
    (letfn [(walk [n]
              (cond
                (nil? n) nil
                (.containsKey seen n) nil
                (or (string? n) (number? n) (boolean? n) (keyword? n)) nil
                :else
                (do
                  (.put seen n true)
                  (cond
                    (instance? Column n) (conj! columns n)
                    (instance? Select n) nil
                    (instance? java.lang.Iterable n) (doseq [v n] (walk v))
                    (.isArray (class n)) (when-not (.isPrimitive (.getComponentType (class n)))
                                           (doseq [v n] (walk v)))
                    (.startsWith (.getName (class n)) "net.sf.jsqlparser.")
                    (doseq [^java.lang.reflect.Method m (.getMethods (class n))
                            :let [mn (.getName m)]
                            :when (and (zero? (count (.getParameterTypes m)))
                                       (or (.startsWith mn "get") (.startsWith mn "is"))
                                       (not= "getClass" mn)
                                       (not= "getDataType" mn))]
                      (try (walk (.invoke m n (object-array 0)))
                           (catch Throwable _)))))))]
      (walk node)
      (persistent! columns))))

(defn- ast-functions
  "{:functions names :windows names}: the lower-case names of the plain
   and window (OVER) function calls reachable in an expression AST.
   Nested SELECTs are separate scopes and deliberately opaque."
  [node]
  (let [seen (java.util.IdentityHashMap.)
        names (java.util.HashSet.)
        windows (java.util.HashSet.)]
    (letfn [(walk [n]
              (cond
                (nil? n) nil
                (.containsKey seen n) nil
                (or (string? n) (number? n) (boolean? n) (keyword? n)) nil
                :else
                (do
                  (.put seen n true)
                  (cond
                    (instance? Function n)
                    (do (.add names (str/lower-case (.getName ^Function n)))
                        (when-let [ps (.getParameters ^Function n)] (walk ps)))

                    (instance? AnalyticExpression n)
                    (do (.add windows (str/lower-case (.getName ^AnalyticExpression n)))
                        (doseq [^java.lang.reflect.Method m (.getMethods (class n))
                                :let [mn (.getName m)]
                                :when (and (zero? (count (.getParameterTypes m)))
                                           (.startsWith mn "get")
                                           (not= "getClass" mn)
                                           (not= "getDataType" mn)
                                           (not= "getName" mn))]
                          (try (walk (.invoke m n (object-array 0)))
                               (catch Throwable _))))

                    (instance? Select n) nil
                    (instance? java.lang.Iterable n) (doseq [v n] (walk v))
                    (.isArray (class n)) (when-not (.isPrimitive (.getComponentType (class n)))
                                           (doseq [v n] (walk v)))
                    (.startsWith (.getName (class n)) "net.sf.jsqlparser.")
                    (doseq [^java.lang.reflect.Method m (.getMethods (class n))
                            :let [mn (.getName m)]
                            :when (and (zero? (count (.getParameterTypes m)))
                                       (or (.startsWith mn "get") (.startsWith mn "is"))
                                       (not= "getClass" mn)
                                       (not= "getDataType" mn))]
                      (try (walk (.invoke m n (object-array 0)))
                           (catch Throwable _)))))))]
      (walk node)
      {:functions (set names) :windows (set windows)})))

(defn ast-function-names
  "Return the lower-case names of functions reachable in an expression AST,
   window calls included.

   Nested SELECTs are separate scopes and deliberately opaque. This is used
   before lowering to decide whether volatile scalar calls belong above an
   aggregate grouping step; relying on traversal order (`sum(x)+random()` vs
   `random()+sum(x)`) would otherwise change semantics."
  [node]
  (let [{:keys [functions windows]} (ast-functions node)]
    (into functions windows)))

(defn ast-window-names
  "The lower-case names of the window (OVER) calls in an expression AST,
   nested SELECTs excluded."
  [node]
  (:windows (ast-functions node)))

;; ---------------------------------------------------------------------------
;; PG OID inference

(def ^:dynamic *declared-param-oids*
  "Map of 1-based `$N` index → PG OID for the parameters of the statement
   being translated, or nil when unknown.

   PostgreSQL treats the Parse message's declared parameter types as an
   INPUT to parse analysis (nodeFuncs.c exprType types a Param from
   paramTypes), not as something layered on afterwards -- so type
   inference over an expression containing `$N` needs them at translate
   time, not at Describe time.

   It matters for the SIMPLE protocol too, because the plan-cache rewrite
   turns every literal into a `$N` before the translator runs. Without
   this, `3 / 2` reported int8 and integer overflow could not be detected
   on all-literal arithmetic.

   A dynamic var rather than an argument: parse-sql is re-entered
   recursively for subqueries, CTEs and LATERAL bodies through the ctx's
   :parse-sql slot, and `$N` numbering is statement-global -- so
   inheritance is the correct semantics, not merely the convenient one."
  nil)

(defn column-input-type
  "Capture the assignment type from a column ident on the plan's catalog basis.
   An absent typmod on a resolved column means the type is unconstrained."
  [entity]
  (when entity
    {:pg/type (:pg/type entity) :pg/typmod (:pg/typmod entity)}))

(defn pg-type-of-attr
  "Look up the :pg/type string attached to a schema ident entity.
   Datahike's (:schema db) only surfaces schema-governing attrs
   (:db/valueType, :db/cardinality, :db/unique) — custom attrs like
   :pg/type live on the ident entity itself. Reads from an explicitly-passed db, or falls back to
   *parse-db* when nil."
  [db attr]
  (when-let [d (or db *parse-db*)]
    (when (keyword? attr) (:pg/type (d/entity d attr)))))

(defn user-type-of-attr
  "`[:enum name]` or `[:domain name]` when this column was declared with
   a user type, else nil. DDL lowers such a column to the enum's text or
   the domain's base type, so `:pg/type` no longer names it; the ident
   entity keeps the declared name."
  [db attr]
  (when-let [d (or db *parse-db*)]
    (let [row (first (d/q '{:find [?e ?en ?dn]
                            :in [$ ?ident]
                            :where [[?e :db/ident ?ident]
                                    [(get-else $ ?e :datahike.pg/enum-of :__null__) ?en]
                                    [(get-else $ ?e :datahike.pg/domain-of :__null__) ?dn]]}
                          d attr))
          [_ en dn] row
          named? #(and % (not= :__null__ %))]
      (cond (named? en) [:enum en]
            (named? dn) [:domain dn]))))

(defn pg-typmod-of-attr
  "The `:pg/typmod` attached to a schema ident entity, by the same route
   `pg-type-of-attr` uses and for the same reason: it lives on the ident
   entity, not in Datahike's schema map.

   Reading it here rather than from a pre-enriched schema is what makes
   `numeric(p,s)` behave the same on UPDATE as on INSERT -- the enriched
   copy only ever reached the INSERT translator."
  [db attr]
  (when-let [d (or db *parse-db*)]
    (when (keyword? attr) (:pg/typmod (d/entity d attr)))))

(defn infer-param-oid-for-column
  "Given a schema and a (table-namespace, column-name), return the PG
   OID that matches the attribute's :db/valueType, or nil if we don't
   know. Used by describeParams to populate ParameterDescription so
   drivers can size buffers correctly for typed INSERT/UPDATE/WHERE
   placeholders.

   :pg/type on the attr — recorded by translate-create-table for types
   that don't have a 1:1 Datahike mapping (date/time/timestamp all
   collapse to :db.type/instant; jsonb vs json both use :db.type/string)
   — takes precedence so we round-trip the original SQL type. Without
   this, pgjdbc Describes a DATE column's param as `timestamp` (1114)
   and rejects subsequent binds as \"Can't change resolved type for
   param: 1 from 1082 to 1114\".

   `db` is optional — pass nil and the :pg/type refinement is skipped.
   Accepts schema either as the map {ident → props} returned by
   `pgs/schema-of`, or as a seq of `{:db/ident ... :db/valueType ...}`
   entries (the `:db/add` transaction form)."
  ([schema table-ns col-name] (infer-param-oid-for-column schema table-ns col-name nil))
  ([schema table-ns col-name db]
   (when (and table-ns col-name schema)
     (let [db (or db *parse-db*)
           attr (if (map? schema)
                  (pgs/column-storage-ident schema (pgs/schema-hints db) table-ns col-name)
                  (keyword table-ns col-name))
           vt   (or (when (map? schema)
                      (:db/valueType (get schema attr)))
                    (when (coll? schema)
                      (some (fn [a] (when (= (:db/ident a) attr) (:db/valueType a)))
                            schema)))
           ;; :pg/type is either attached by translate-create-table in
           ;; the current tx (still a :db/add-form vector) or already
           ;; committed on the ident entity (needs a Datalog lookup).
           pg-type (or (when (map? schema) (get-in schema [attr :pg/type]))
                       (when (coll? schema)
                         (some (fn [a] (when (= (:db/ident a) attr) (:pg/type a)))
                               schema))
                       (when attr (pg-type-of-attr db attr)))]
       (or (get types/pg-name->oid pg-type)
           (get types/dh-type->oid vt))))))

(declare where-param-oids)

(defn- merge-assignment-param! [result index expected]
  (when expected
    (let [declared (get *declared-param-oids* index)
          declared (when (and declared (pos? declared)) declared)
          actual (or declared expected)]
      (when (and declared (not (pgs/assignment-cast-exists? *parse-db* declared expected)))
        (throw (ex-info "parameter type cannot be assigned to this target"
                        {:error :datatype-mismatch :sqlstate "42804"})))
      (when-let [previous (.get ^java.util.Map result index)]
        (when (not= previous actual)
          (throw (ex-info (str "inconsistent types deduced for parameter $" index)
                          {:error :ambiguous-parameter :sqlstate "42P08"}))))
      (.put ^java.util.Map result index actual))))

(defn- assignment-expression-params! [result expression expected schema table]
  (cond
    (instance? Parenthesis expression)
    (assignment-expression-params! result (.getExpression ^Parenthesis expression)
                                   expected schema table)

    (and (instance? ExpressionList expression) (= 1 (count expression)))
    (assignment-expression-params! result (first expression) expected schema table)

    (instance? JdbcParameter expression)
    (merge-assignment-param! result (.getIndex ^JdbcParameter expression) expected)

    (and (instance? net.sf.jsqlparser.expression.ArrayConstructor expression)
         (get types/array-oid->element-oid expected))
    (let [element-oid (get types/array-oid->element-oid expected)]
      (doseq [child (.getExpressions ^net.sf.jsqlparser.expression.ArrayConstructor expression)]
        (assignment-expression-params!
         result child
         (if (instance? net.sf.jsqlparser.expression.ArrayConstructor child) expected element-oid)
         schema table)))

    :else
    (doseq [[index oid] (where-param-oids expression schema table)]
      ;; These are expression-internal contexts, including explicit casts.
      ;; A declared parameter remains the cast's source type; only a direct
      ;; assignment above imposes assignment-cast compatibility.
      (merge-assignment-param! result index
                               (let [declared (get *declared-param-oids* index)]
                                 (if (and declared (pos? declared)) declared oid))))))

(defn- assignment-target-params! [result target expression schema table db]
  (doseq [{:keys [expression]} (assignment-target/bound-expressions target)]
    (assignment-expression-params! result expression types/oid-int4 schema table))
  (let [column-oid (infer-param-oid-for-column schema table (:column target) db)]
    (assignment-expression-params! result expression
                                   (assignment-target/value-oid target column-oid)
                                   schema table)))

(defn insert-param-oids
  "Infer VALUES and subscript parameter types from structural target descriptors."
  ([^Insert insert schema] (insert-param-oids insert schema nil))
  ([^Insert insert schema db]
   (try
     (let [table (inference-table-name (.getTable insert))
           targets (if (seq (.getColumns insert))
                     (mapv #(update (assignment-target/describe %) :column unquote-ident)
                           (.getColumns insert))
                     (mapv (fn [column]
                             {:column (:name column) :target-kind :whole :dimensions []})
                           (remove #(= :db/id (:attr %)) (pgs/column-info schema table db))))
           select (.getSelect insert)
           result (java.util.HashMap.)]
       ;; Target indices belong to each candidate, including INSERT SELECT.
       (doseq [target targets
               {:keys [expression]} (assignment-target/bound-expressions target)]
         (assignment-expression-params! result expression types/oid-int4 schema table))
       (when (instance? net.sf.jsqlparser.statement.select.Values select)
         (let [expressions (vec (.getExpressions ^net.sf.jsqlparser.statement.select.Values select))
               rows (if (and (seq expressions) (every? #(instance? ExpressionList %) expressions))
                      (mapv vec expressions)
                      [expressions])]
           (doseq [row rows
                   [target expression] (map vector targets row)]
             (assignment-target-params! result target expression schema table db))))
       ;; With a plain, unexpanded SELECT list, source and target positions
       ;; agree. Stars require the SELECT translator's expanded metadata.
       (when (instance? net.sf.jsqlparser.statement.select.PlainSelect select)
         (let [items (vec (.getSelectItems ^net.sf.jsqlparser.statement.select.PlainSelect select))
               expressions (mapv #(.getExpression ^net.sf.jsqlparser.statement.select.SelectItem %) items)]
           (when (and (= (count targets) (count expressions))
                      (not-any? #(or (instance? net.sf.jsqlparser.statement.select.AllColumns %)
                                     (instance? net.sf.jsqlparser.statement.select.AllTableColumns %))
                                expressions))
             (doseq [[target expression] (map vector targets expressions)]
               (assignment-target-params! result target expression schema table db)))))
       (when-let [action (.getConflictAction insert)]
         (doseq [^UpdateSet update-set (.getUpdateSets action)
                 [^Column column expression] (map vector (.getColumns update-set)
                                                  (.getValues update-set))]
           (assignment-target-params!
            result (update (assignment-target/describe column) :column unquote-ident)
            expression schema table db)))
       (when (pos? (.size result)) (into {} result)))
     (catch clojure.lang.ExceptionInfo e (throw e))
     (catch Throwable _ nil))))

(defn update-param-oids
  "Infer SET value and index/bound parameter types without losing indirection."
  [^Update update schema]
  (try
    (let [table (inference-table-name (.getTable update))
          result (java.util.HashMap.)]
      (doseq [^UpdateSet update-set (.getUpdateSets update)
              [^Column column expression] (map vector (.getColumns update-set)
                                               (.getValues update-set))]
        (assignment-target-params!
         result (clojure.core/update (assignment-target/describe column) :column unquote-ident)
         expression schema table *parse-db*))
      (when (pos? (.size result)) (into {} result)))
    (catch clojure.lang.ExceptionInfo e (throw e))
    (catch Throwable _ nil)))

(defn collect-table-aliases
  "Map visible table names and aliases to the storage namespaces of the
   FROM item and JOINs."
  [from-item joins]
  (let [add-pair (fn [m ^Table t alias-obj]
                   (when t
                     (let [logical (unquote-ident (.getName t))
                           storage (inference-table-name t)
                           alias-name (when alias-obj
                                        (unquote-ident
                                         (.getName ^net.sf.jsqlparser.expression.Alias
                                          alias-obj)))]
                       (cond-> m
                         logical (assoc logical storage)
                         alias-name (assoc alias-name storage)))))]
    (cond->
     (if (instance? Table from-item)
       (add-pair {} ^Table from-item (.getAlias ^Table from-item))
       {})
      (seq joins)
      (as-> m
            (reduce (fn [acc ^net.sf.jsqlparser.statement.select.Join j]
                      (let [item (.getRightItem j)]
                        (if (instance? Table item)
                          (add-pair acc ^Table item (.getAlias ^Table item))
                          acc)))
                    m joins)))))

(defn unwrap-scalar-parens
  "Remove parentheses around a single expression while preserving row expressions."
  [expression]
  (cond
    (instance? Parenthesis expression)
    (recur (.getExpression ^Parenthesis expression))

    (and (instance? ParenthesedExpressionList expression)
         (= 1 (.size ^ParenthesedExpressionList expression)))
    (recur (.get ^ParenthesedExpressionList expression 0))

    :else expression))

(defn timezone-operands
  "Return the value and zone operands in PostgreSQL's left-to-right order."
  [^TimezoneExpression expression]
  (letfn [(zones [zone]
            (if (instance? TimezoneExpression zone)
              (cons (.getLeftExpression ^TimezoneExpression zone)
                    (mapcat zones (.getTimezoneExpressions ^TimezoneExpression zone)))
              [zone]))]
    [(.getLeftExpression expression) (vec (mapcat zones (.getTimezoneExpressions expression)))]))

(defn where-param-oids
  "Walk an expression tree (a WHERE clause) and for each comparison
   `col = ?` / `? = col` / `col IN (?,?)` / `col BETWEEN ? AND ?`,
   map the `?` param index to the column's PG OID. Best-effort.

   `default-table-ns` is used when a column has no explicit table
   qualifier. `aliases` is an optional `{alias-name → real-table-name}`
   map (derived by the caller from FROM/JOIN clauses) so `JOIN t a ON
   a.col = ?` resolves `a` to `t`'s real schema."
  ([expr schema default-table-ns]
   (where-param-oids expr schema default-table-ns {}))
  ([expr schema default-table-ns aliases]
   (try
     (let [seen (java.util.IdentityHashMap.)
           result (java.util.HashMap.)
           col-ns-name (fn [^Column c]
                         (let [cn (unquote-ident (.getColumnName c))
                               ^Table table (.getTable c)
                               tab-unq (some-> table .getName unquote-ident)
                              ;; Alias → real table if known, else the
                              ;; identifier itself (handles both cases:
                              ;; `person.col` where `person` is the
                              ;; table, and `p.col` where `p` is an alias).
                               tns (if (some-> table .getSchemaName)
                                     (inference-table-name table)
                                     (or (get aliases tab-unq) tab-unq default-table-ns))]
                           [tns cn]))
           record-param! (fn [^JdbcParameter p ^Column c]
                           (let [[tns cn] (col-ns-name c)]
                             (when-let [oid (infer-param-oid-for-column schema tns cn)]
                               (.put result (.getIndex p) oid))))
           record-scalar-param-type! (fn [operand oid]
                                       (let [base (unwrap-scalar-parens operand)]
                                         (when (instance? JdbcParameter base)
                                           (.putIfAbsent result (.getIndex ^JdbcParameter base) oid))))
           ;; OID of a literal comparand, so `? OP <literal>` (e.g.
           ;; `$1 = 1`, with no column to borrow a type from) still
           ;; resolves the param's type. SignedExpression wraps a
           ;; negative numeric literal (`-1` → SignedExpression[LongValue]).
           literal-oid (fn literal-oid [n]
                         (cond
                           (instance? SignedExpression n)
                           (recur (.getExpression ^SignedExpression n))
                           (instance? LongValue n)
                           (let [v (.getValue ^LongValue n)]
                             (if (<= Integer/MIN_VALUE v Integer/MAX_VALUE)
                               types/oid-int4
                               types/oid-int8))
                           ;; PostgreSQL assigns an unadorned decimal literal
                           ;; NUMERIC, not FLOAT8.
                           (instance? DoubleValue n)    types/oid-numeric
                           (instance? StringValue n)    types/oid-text
                           (instance? DateValue n)      types/oid-date
                           (instance? TimestampValue n) types/oid-timestamp
                           :else nil))
           ;; Strip CAST/Parenthesis wrappers so we can see the
           ;; Column / JdbcParameter inside. Returns the inner node.
           unwrap (fn unwrap [n]
                    (cond
                      (instance? CastExpression n)
                      (recur (.getLeftExpression ^CastExpression n))
                      (instance? Parenthesis n)
                      (recur (.getExpression ^Parenthesis n))
                      :else n))
           ;; If `n` (or any Parenthesis-wrapped descendant) is a
           ;; `CAST(? AS T)`, return the cast target's OID so callers
           ;; can record an explicit param→OID mapping. PG semantics:
           ;; the cast target overrides the comparand column's type
           ;; for ParameterDescription. Resolves both canonical names
           ;; (`int4`, `text`) and SQL aliases (`int`, `integer`,
           ;; `bigint`, …) via sql-name→elem-kw.
           cast-target-oid
           (fn cast-target-oid [n]
             (cond
               (instance? Parenthesis n)
               (recur (.getExpression ^Parenthesis n))
               (instance? CastExpression n)
               (let [ce ^CastExpression n
                     dt (.getColDataType ce)
                     type-str (when dt
                                (str/lower-case (str (.getDataType dt))))
                     elem-oid (or (get types/pg-name->oid type-str)
                                  (when-let [kw (get types/sql-name->elem-kw type-str)]
                                    (get types/elem-kw->oid kw))
                                  ;; User-defined composite type: report its
                                  ;; OID so the client (asyncpg) introspects it
                                  ;; and builds a composite codec instead of a
                                  ;; text one for `$1::my_composite`.
                                  (when-let [d *parse-db*]
                                    (some (fn [c]
                                            (when (= type-str (str/lower-case (:name c)))
                                              (:oid c)))
                                          (try (pgs/composite-types d) (catch Throwable _ nil)))))
                     ;; `T[]` — ColDataType carries array dimensions; map the
                     ;; element OID to its array OID (e.g. oid → oid[] 1028).
                     array? (when dt
                              (let [ad (.getArrayData dt)]
                                (and ad (pos? (.size ^java.util.List ad)))))]
                 (when elem-oid
                   (if array?
                     (get types/element-oid->array-oid elem-oid types/oid-text-array)
                     elem-oid)))))
           ;; Bind a param against (a) an explicit cast target on its
           ;; own side, or (b) the comparand column on the other side.
           bind-param! (fn [^JdbcParameter p side-with-cast comparand]
                         (if-let [oid (cast-target-oid side-with-cast)]
                           (.put result (.getIndex p) oid)
                           (cond
                             (instance? Column comparand)
                             (record-param! p ^Column comparand)
                             ;; `(a, b, …) OP $n` — the comparand is a row
                             ;; constructor (multi-element ExpressionList), so
                             ;; the param is an anonymous record (OID 2249).
                             ;; PG / asyncpg use this to detect & reject
                             ;; anonymous-composite param input.
                             (and (instance? ExpressionList comparand)
                                  (> (.size ^ExpressionList comparand) 1))
                             (.put result (.getIndex p) 2249)
                             ;; `? OP <literal>` — borrow the literal's type
                             ;; when there's no column comparand.
                             :else
                             (when-let [oid (or (cast-target-oid comparand)
                                                (literal-oid comparand))]
                               (.put result (.getIndex p) oid)))))
           ;; `col = ANY($n)` / `= ALL($n)` — JSqlParser parses the RHS as a
           ;; Function named any/all/some wrapping the parameter. Return that
           ;; JdbcParameter so the caller can type it as an ARRAY of col's
           ;; type. asyncpg's type-introspection (`oid = ANY($1::oid[])`)
           ;; depends on this.
           ;; The single arg expression inside ANY(...)/ALL(...)/SOME(...),
           ;; or nil. May itself be a CAST (`$1::oid[]`) — kept un-unwrapped
           ;; so the caller can honour the cast target before the column.
           any-all-arg (fn [n]
                         (when (instance? net.sf.jsqlparser.expression.Function n)
                           (let [f ^net.sf.jsqlparser.expression.Function n
                                 nm (str/lower-case (.getName f))]
                             (when (#{"any" "all" "some"} nm)
                               (let [exprs (some-> (.getParameters f) .getExpressions)]
                                 (when (= 1 (count exprs)) (first exprs)))))))
           ;; Bind `$n` in `col OP ANY($n)`: prefer an explicit cast on the
           ;; param (`$1::oid[]` → oid[]); otherwise the array OID of col's
           ;; type. Honouring the cast is what makes asyncpg's
           ;; `oid = ANY($1::oid[])` introspection work even though `oid` is
           ;; a catalog column with no schema-derived type.
           bind-any-arg! (fn [arg ^Column c]
                           (let [p (unwrap arg)]
                             (when (instance? JdbcParameter p)
                               (if-let [oid (cast-target-oid arg)]
                                 (.put result (.getIndex ^JdbcParameter p) oid)
                                 (let [[tns cn] (col-ns-name c)]
                                   (when-let [coid (infer-param-oid-for-column schema tns cn)]
                                     (.put result (.getIndex ^JdbcParameter p)
                                           (get types/element-oid->array-oid coid types/oid-text-array))))))))
           walk (fn walk [n]
                  (cond
                    (nil? n) nil
                    (.containsKey seen n) nil
                    (or (string? n) (number? n) (boolean? n) (keyword? n)) nil
                    :else
                    (do (.put seen n true)
                        (cond
                         ;; col OP ?  or  ? OP col — also accept either
                         ;; side wrapped in CAST(... AS T) or parens.
                          (instance? net.sf.jsqlparser.expression.operators.relational.ComparisonOperator n)
                          (let [l (.getLeftExpression
                                   ^net.sf.jsqlparser.expression.operators.relational.ComparisonOperator n)
                                r (.getRightExpression
                                   ^net.sf.jsqlparser.expression.operators.relational.ComparisonOperator n)
                                lb (unwrap l) rb (unwrap r)]
                            ;; Fire whenever a side is a parameter — the
                            ;; comparand may be a Column (borrow its type)
                            ;; or a literal (`$1 = 1`; borrow the literal's
                            ;; type). bind-param! also honors a CAST on the
                            ;; param's own side first.
                            (cond
                              (instance? JdbcParameter lb) (bind-param! lb l rb)
                              (instance? JdbcParameter rb) (bind-param! rb r lb)
                              ;; col = ANY($n) — $n is an array (cast target,
                              ;; else array of col's type)
                              (and (instance? Column lb) (any-all-arg rb))
                              (bind-any-arg! (any-all-arg rb) lb)
                              (and (instance? Column rb) (any-all-arg lb))
                              (bind-any-arg! (any-all-arg lb) rb))
                            (walk l) (walk r))

                         ;; col IN (?, ?, ...) — RHS items may also be
                         ;; CAST-wrapped (`IN (CAST(? AS INT), ?)`).
                          (instance? InExpression n)
                          (let [l (.getLeftExpression ^InExpression n)
                                rhs (.getRightExpression ^InExpression n)
                                lb (unwrap l)]
                            (when (instance? Column lb)
                              (when (instance? ExpressionList rhs)
                                (doseq [e rhs]
                                  (let [eb (unwrap e)]
                                    (when (instance? JdbcParameter eb)
                                      (bind-param! eb e lb))))))
                            (walk l) (walk rhs))

                         ;; col BETWEEN ? AND ?
                          (instance? Between n)
                          (let [l (.getLeftExpression ^Between n)
                                s (.getBetweenExpressionStart ^Between n)
                                e (.getBetweenExpressionEnd ^Between n)
                                lb (unwrap l) sb (unwrap s) eb (unwrap e)]
                            (when (instance? Column lb)
                              (when (instance? JdbcParameter sb) (bind-param! sb s lb))
                              (when (instance? JdbcParameter eb) (bind-param! eb e lb)))
                            (walk l) (walk s) (walk e))

                          (instance? AndExpression n)
                          (do (walk (.getLeftExpression ^AndExpression n))
                              (walk (.getRightExpression ^AndExpression n)))
                          (instance? OrExpression n)
                          (do (walk (.getLeftExpression ^OrExpression n))
                              (walk (.getRightExpression ^OrExpression n)))
                          (instance? Parenthesis n)
                          (walk (.getExpression ^Parenthesis n))
                          (instance? NotExpression n)
                          (walk (.getExpression ^NotExpression n))
                          (instance? CastExpression n)
                          (do
                            ;; A standalone `CAST($n AS T)` / `$n::T` types
                            ;; the param directly from the cast target —
                            ;; e.g. `SELECT $1::int4`. (The comparison cases
                            ;; already honour a cast via bind-param!.)
                            (let [inner (unwrap (.getLeftExpression ^CastExpression n))]
                              (when (instance? JdbcParameter inner)
                                (when-let [oid (cast-target-oid n)]
                                  (.put result (.getIndex ^JdbcParameter inner) oid))))
                            (walk (.getLeftExpression ^CastExpression n)))
                          (instance? TimezoneExpression n)
                          (let [[value zones] (timezone-operands n)]
                            (record-scalar-param-type! value types/oid-timestamptz)
                            (walk value)
                            (doseq [zone zones]
                              (record-scalar-param-type! zone types/oid-text)
                              (walk zone)))
                         ;; COALESCE/GREATEST/LEAST/NULLIF use PostgreSQL's
                         ;; common-type selection. An unknown parameter can
                         ;; therefore borrow a concrete sibling's type, just
                         ;; as it can from the other side of an operator.
                         ;; Do not apply this to arbitrary functions: overload
                         ;; resolution may legitimately reject an unknown arg
                         ;; as ambiguous (for example abs($1)).
                          (instance? Function n)
                          (let [^Function f n
                                name (some-> (.getName f) str/lower-case)
                                args (vec (or (some-> (.getParameters f) .getExpressions)
                                              []))]
                            (when (= name "timezone")
                              (case (count args)
                                1 (record-scalar-param-type! (first args) types/oid-timestamptz)
                                2 (do (record-scalar-param-type! (first args) types/oid-text)
                                      (record-scalar-param-type! (second args) types/oid-timestamptz))
                                nil))
                            (when (#{"date_trunc" "pg_catalog.date_trunc"} name)
                              (case (count args)
                                2 (record-scalar-param-type! (first args) types/oid-text)
                                3 (doseq [[arg oid] (map vector args [types/oid-text types/oid-timestamptz types/oid-text])]
                                    (record-scalar-param-type! arg oid))
                                nil))
                            (when (#{"coalesce" "greatest" "least" "nullif"} name)
                              (when-let [comparand
                                         (some (fn [arg]
                                                 (let [base (unwrap arg)]
                                                   (when (and (not (instance? JdbcParameter base))
                                                              (or (cast-target-oid arg)
                                                                  (literal-oid base)))
                                                     arg)))
                                               args)]
                                (doseq [arg args]
                                  (let [base (unwrap arg)]
                                    (when (instance? JdbcParameter base)
                                      (bind-param! base arg comparand))))))
                            (doseq [arg args] (walk arg)))
                         ;; Arithmetic / concatenation / etc. — any other
                         ;; BinaryExpression (Addition, Subtraction, …). Recurse
                         ;; both sides so a nested `$n::T` or `col OP $n` deeper
                         ;; in the expression is still typed. (Comparisons,
                         ;; AND/OR are matched above; this is the fallback.)
                          (instance? BinaryExpression n)
                          (let [l (.getLeftExpression ^BinaryExpression n)
                                r (.getRightExpression ^BinaryExpression n)
                                lb (unwrap l)
                                rb (unwrap r)
                                ;; Arithmetic gives an unknown operand the
                                ;; column's type only where that operator
                                ;; exists for two operands of the type
                                ;; (pg_operator): money * money and oid +
                                ;; oid do not, and there is no float `%`.
                                arith (#{net.sf.jsqlparser.expression.operators.arithmetic.Addition
                                         net.sf.jsqlparser.expression.operators.arithmetic.Subtraction
                                         net.sf.jsqlparser.expression.operators.arithmetic.Multiplication
                                         net.sf.jsqlparser.expression.operators.arithmetic.Division
                                         net.sf.jsqlparser.expression.operators.arithmetic.Modulo}
                                       (class n))
                                typed (if (instance? net.sf.jsqlparser.expression.operators.arithmetic.Modulo n)
                                        #{types/oid-int2 types/oid-int4 types/oid-int8 types/oid-numeric}
                                        #{types/oid-int2 types/oid-int4 types/oid-int8 types/oid-numeric
                                          types/oid-float4 types/oid-float8})
                                bindable? (fn [comparand]
                                            (or (not arith)
                                                (not (instance? Column comparand))
                                                (let [[tns cn] (col-ns-name comparand)]
                                                  (contains? typed (infer-param-oid-for-column schema tns cn)))))]
                            (when (and (instance? JdbcParameter lb) (bindable? rb))
                              (bind-param! lb l rb))
                            (when (and (instance? JdbcParameter rb) (bindable? lb))
                              (bind-param! rb r lb))
                            (walk l)
                            (walk r))))))]
       (walk expr)
       (when (pos? (.size result)) (into {} result)))
     (catch Throwable _ nil))))
