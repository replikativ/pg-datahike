(ns datahike.pg.server
  "PostgreSQL wire protocol server for Datahike.

   Starts a pgwire-compatible server that accepts SQL queries from standard
   PostgreSQL clients (psql, DBeaver, JDBC, Python/psycopg2, etc.) and
   translates them to Datahike Datalog queries.

   Usage:
     (require '[datahike.api :as d]
            [datahike.query :as dq])
     (require '[datahike.pg.server :as pg])

     (def conn (d/connect cfg))
     (def server (pg/start-server conn {:port 5432}))
     ;; ... use any PostgreSQL client ...
     (pg/stop-server server)"
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.set]
            [clojure.walk :as walk]
            [datahike.api :as d]
            [datahike.query :as dq]
            [datahike.core :as dc]
            [datahike.db.interface :as dbi]
            [datahike.db.utils :as dbu]
            [datahike.writer :as writer]
            [datahike.tx-preds :as tx-preds]
            [datahike.versioning :as versioning]
            [datahike.pg.arrays :as pg-arr]
            [datahike.pg.cache :as pg-cache]
            [datahike.pg.catalog.admission :as catalog-admission]
            [datahike.pg.catalog.basis :as catalog-basis]
            [datahike.pg.catalog.objects :as catalog-objects]
            [datahike.pg.catalog.foreign-keys :as foreign-keys]
            [datahike.pg.constraints.row :as row-constraints]
            [datahike.pg.constraints.unique :as unique-constraints]
            [datahike.pg.records :as pg-rec]
            [datahike.pg.read-view :as read-view]
            [datahike.pg.datetime.carrier :as carrier]
            [datahike.pg.datetime.in :as datetime-in]
            [datahike.pg.errors :as errors]
            [datahike.pg.catalog.regoid :as regoid]
            [datahike.pg.schema :as pgs]
            [datahike.pg.sequence :as sequence]
            [datahike.pg.resolve :as pg-resolve]
            [datahike.pg.secondary :as pg-secondary]
            [datahike.pg.sql :as sql]
            [datahike.pg.sql.assignment-target :as assignment-target]
            [datahike.pg.sql.row-eval :as row-eval]
            [datahike.pg.sql.expr :as expr]
            [datahike.pg.sql.fns :as fns]
            [datahike.pg.sql.catalog :as catalog]
            [datahike.pg.sql.catalog-read :as catalog-read]
            [datahike.pg.bits :as pg-bits]
            [datahike.pg.sql.classify :as cls]
            [datahike.pg.sql.copy :as copy]
            [datahike.pg.sql.copy.out :as copy-out]
            [datahike.pg.sql.cast :as sql-cast]
            [datahike.pg.sql.ddl :as ddl]
            [datahike.pg.sql.index-predicate :as index-predicate]
            [datahike.pg.sql.template :as template]
            [datahike.pg.sql.ctx :as sql-ctx]
            [datahike.pg.sql.inheritance :as inheritance]
            [datahike.pg.sql.oid-infer :as oid]
            [datahike.pg.sql.guc :as guc]
            [datahike.pg.sql.params :as params]
            [datahike.pg.sql.prepared :as prepared]
            [datahike.pg.sql.set-ops :as set-ops]
            [datahike.pg.sql.stmt :as stmt]
            [datahike.pg.sql.temporal :as sql-temporal]
            [datahike.pg.types :as types]
            [datahike.pg.vector :as pg-vector]
            [datahike.pg.window :as window]
            [datahike.pg.dump :as dump]
            [datahike.pg.jsonb :as jb]
            [datahike.pg.locks :as locks]
            [datahike.pg.input :as input]
            [datahike.pg.plpgsql.parse :as pl-parse]
            [datahike.pg.plpgsql.exec :as pl-exec])
  (:import [datahike.pg PgWireServer PgWireServer$QueryResult PgWireServer$QueryHandler PgWireServer$Notice
            PgWireServer$QueryHandlerFactory PgWireServer$PgProtocolException
            PgWireServer$PasswordAuthenticator PgParamCodec]
           [java.io FileInputStream]
           [java.net InetAddress]
           [java.nio.charset StandardCharsets]
           [java.security KeyStore MessageDigest SecureRandom]
           [java.util Arrays]
           [javax.net.ssl KeyManagerFactory SSLContext]
           [net.sf.jsqlparser.parser CCJSqlParserUtil]
           [net.sf.jsqlparser.schema Column Table]
           [net.sf.jsqlparser.statement.select Select Limit Offset]
           [net.sf.jsqlparser.expression CastExpression LongValue NullValue StringValue]
           [net.sf.jsqlparser.util TablesNamesFinder]))

(set! *warn-on-reflection* true)

(def ^:private default-max-result-rows 100000)

(def ^:dynamic *max-result-rows*
  "Maximum rows a SELECT may return before it fails with SQLSTATE 54000.
   Dynamically bound per handler so every result-formatting path, including
   set operations and the compiled prepared-statement lane, shares one guard."
  default-max-result-rows)

(defn- normalize-max-result-rows [value]
  (cond
    (or (nil? value) (= ::default value)) default-max-result-rows
    (false? value) nil
    (and (integer? value) (pos? value)) (long value)
    :else (throw (IllegalArgumentException.
                  ":max-result-rows must be a positive integer or false"))))

(defn- enforce-result-row-cap
  "Realise at most cap+1 rows and reject an oversized SELECT before the wire
   layer allocates its String[][]. A false handler option binds cap to nil."
  [results]
  (if-let [cap *max-result-rows*]
    (let [bounded (vec (take (inc cap) results))]
      (when (> (count bounded) cap)
        (throw (ex-info
                (str "query result exceeds the configured limit of " cap " rows")
                {:error :program-limit-exceeded
                 :sqlstate "54000"
                 :max-result-rows cap})))
      bounded)
    results))

;; ============================================================================
;; Cancel flag bridge
;; ============================================================================
;;
;; The pgwire layer exposes cancellation via a Java AtomicBoolean stored in
;; PgWireServer/CANCEL_FLAG (ThreadLocal, set at connection startup, flipped
;; by a parallel CancelRequest). The Datahike query engine's `check-cancel!`
;; macro expects an IDeref. This deftype is a cheap one-object bridge —
;; `.deref` compiles to a direct AtomicBoolean.get(), keeping the hot-path
;; call monomorphic per pgwire session.

(deftype AtomicBooleanDeref [^java.util.concurrent.atomic.AtomicBoolean ab]
  clojure.lang.IDeref
  (deref [_] (.get ab)))

(defn- current-cancel
  "Return an IDeref wrapping the current connection's cancel flag, or nil
   when called outside a pgwire connection. Safe to pass as `:cancel` in
   the query map — nil short-circuits the check-cancel! macro."
  []
  (when-let [flag (.get ^ThreadLocal PgWireServer/CANCEL_FLAG)]
    (->AtomicBooleanDeref flag)))

;; ============================================================================
;; Row-lock registry (FOR UPDATE / FOR NO KEY UPDATE / SHARE / KEY SHARE)
;; ============================================================================
;;
;; A server-wide map `{[table id] → session-id}` tracks which session holds a
;; lock on each row. Locks are advisory — we can't actually block other
;; clients from writing Datahike directly — but within the pgwire layer they
;; implement PG's SKIP LOCKED / NOWAIT semantics.
;;
;; Lock modes aren't distinguished yet: FOR UPDATE, FOR NO KEY UPDATE,
;; FOR SHARE and FOR KEY SHARE all acquire the same exclusive-style lock.
;; Upgrading to the full PG compatibility matrix is planned (A3).
;;
;; Locks are released on COMMIT / ROLLBACK via tx-state. Outside a
;; transaction, FOR UPDATE still acquires a "lock" for the lifetime of the
;; statement — PG actually holds it for the implicit transaction, which is
;; statement-length since autocommit.

(defonce ^:private lock-registry (atom {}))

(def reset-advisory-locks!
  "Clear the advisory-lock registry (a test-fixture helper). Re-exported:
   the registry itself lives in `datahike.pg.locks`, which the SQL layer
   requires to answer a TRANSLATED `pg_advisory_lock(…)`."
  locks/reset-advisory-locks!)

(defn reset-lock-registry!
  "Clear the server-wide row-lock registry. Intended for test fixtures —
   in production, locks are released on COMMIT/ROLLBACK/DISCARD ALL and
   when the handler's TCP connection closes. Do not call this from
   handler code."
  []
  (reset! lock-registry {}))

(defn- release-session-locks!
  "Remove all entries in the global lock registry owned by `session-id`.
   Hot path: end-tx! calls this on every transaction (now including every
   autocommit write, which opens an implicit tx). Skip the global-atom
   rebuild + write when this session holds no row locks — a cheap read of
   a usually-empty map instead of a swap! that contends with every other
   connection."
  [session-id]
  (when (some (fn [[_ sid]] (= sid session-id)) @lock-registry)
    (swap! lock-registry
           (fn [reg]
             (into {} (remove (fn [[_ sid]] (= sid session-id)) reg))))))

;; ============================================================================
;; Advisory locks live in datahike.pg.locks: a translated
;; `pg_advisory_lock(…)` in an expression reaches them from the SQL
;; layer, which cannot require this namespace.

(defn- acquire-lock!
  "Record `[table id]` as locked by `session-id`. If already locked by a
   different session, returns `:conflict`; otherwise returns `:acquired`
   (already held by this session also counts as :acquired — lock re-entry
   within the same session is a no-op in PG too)."
  [session-id table id]
  (let [key [table id]
        holders (swap! lock-registry #(if (contains? % key) % (assoc % key session-id)))]
    (if (= session-id (get holders key)) :acquired :conflict)))

(defn- fresh-insert-fn
  "Tag an INSERT transaction function that writes only fresh rows.
   Sequence counter updates follow PostgreSQL nextval semantics and do
   not participate in SQL transaction conflict detection."
  [f]
  (with-meta f {:datahike.pg/fresh-insert true}))

(def ^:dynamic *statement-catalog-basis* nil)

(defn- assert-catalog-current! [expected db]
  (when (and expected
             (not (or (catalog-basis/compatible? expected db)
                      (catalog-admission/valid?
                       (::catalog-admission/certificate (meta expected)) db))))
    (let [certificate (::catalog-admission/certificate (meta expected))]
      (throw (ex-info "catalog changed while statement was being executed"
                      {:error :serialization-failure :sqlstate "40001"
                       :catalog-certificate? (boolean certificate)
                       :catalog-target (:table certificate)
                       :catalog-dependency-shape (:dependency-shape certificate)})))))

(defn- catalog-guard-op [expected]
  [:db.fn/call
   (vary-meta (fresh-insert-fn
               (fn [txdb]
                 (assert-catalog-current! expected txdb)
                 []))
              assoc ::guard-catalog-basis expected)])

(defn- guard-catalog-tx
  "Retain the lowering catalog as a writer-time precondition, not a request
   to lower SQL or evaluate defaults again. The guard has no row write-set."
  ([tx-data] (guard-catalog-tx tx-data *statement-catalog-basis*))
  ([tx-data expected]
   (if (and expected (seq tx-data))
     (into [(catalog-guard-op expected)] tx-data)
     tx-data)))

(def ^:private row-lock-timeout-ms
  "How long an in-transaction UPDATE/DELETE waits for a conflicting row
   lock before giving up with serialization-failure (the application-level
   equivalent of PG's deadlock resolution: one party retries)."
  2000)

(defn- lock-row-blocking!
  "Acquire [table id] for `session-id`, waiting for a conflicting holder
   to release. Polls the registry (200µs park) up to `timeout-ms`, then
   throws serialization-failure so the client retries."
  [session-id tx-state table id timeout-ms]
  (let [deadline (+ (System/nanoTime) (* (long timeout-ms) 1000000))]
    (loop []
      ;; If the transaction ended while we were waiting (connection close,
      ;; cancel, concurrent abort), stop instead of acquiring a lock that
      ;; the session-close cleanup has already run past — that lock would
      ;; leak forever.
      (when-not (:in-tx? @tx-state)
        (throw (ex-info "transaction ended during row lock wait"
                        {:error :serialization-failure
                         :detail (str "tx ended waiting on " table "/" id)})))
      (case (acquire-lock! session-id table id)
        :acquired (swap! tx-state update :owned-locks (fnil conj #{}) [table id])
        :conflict
        (if (> (System/nanoTime) deadline)
          (throw (ex-info "deadlock detected: row lock wait timeout"
                          {:error :serialization-failure
                           :detail (str "lock wait timeout on " table "/" id)}))
          (do (java.util.concurrent.locks.LockSupport/parkNanos 200000)
              (recur)))))
    :acquired))

(defn- lock-rows-blocking!
  "Blocking-acquire row locks for all `ids` (sorted, so concurrent
   statements take locks in one global order). Returns
   :acquired-immediately when no wait was needed; :waited when at least
   one lock had to wait — the caller must then rebase and recompute,
   because the awaited holder committed new values for that row."
  [session-id tx-state table ids timeout-ms]
  (loop [ids (sort ids) waited? false]
    (if-let [[id & more] (seq ids)]
      (if (= :acquired (acquire-lock! session-id table id))
        (do (swap! tx-state update :owned-locks (fnil conj #{}) [table id])
            (recur more waited?))
        (do (lock-row-blocking! session-id tx-state table id timeout-ms)
            (recur more true)))
      (if waited? :waited :acquired-immediately))))

;; ============================================================================
;; Value → String conversion for pgwire result rows
;; ============================================================================

(defn- value->string
  "Convert a Datahike value to a PostgreSQL text-format string.

   `oid` (optional) is the column's wire type. It only matters for
   instants: a `timestamptz` column (OID 1184) must carry a timezone so
   clients reconstruct the absolute instant — without it, drivers read the
   offset-less text as *local* time and shift the value by the session's
   UTC offset. We store instants as UTC, so emit `+00`. A plain
   `timestamp` (1114) stays offset-less, matching PG."
  ([v] (value->string v nil))
  ([v oid]
   (cond
     (nil? v)           nil
     (= :__null__ v)    nil  ;; LEFT JOIN sentinel → SQL NULL
     ;; jsonb's JSON-null is a VALUE whose text form is `null`, distinct
     ;; from SQL NULL above. It must be tested BEFORE the generic
     ;; keyword branch, which would otherwise print the sentinel's name.
     (= jb/json-null v) "null"
     (or (contains? regoid/alias-oids oid)
         (types/session-formatted-array-oids oid))
     (types/->pg-text v oid)
     ;; Keep the scalar cases before the structured wrapper predicates below.
     ;; Result sets are dominated by strings, booleans and integer identifiers;
     ;; asking every such value whether it is a PgArray, PgRecord, bit string or
     ;; vector made wide result formatting several times more expensive than the
     ;; underlying Datahike query. The structured representations cannot satisfy
     ;; any of these scalar predicates, so this is only a dispatch fast path.
     (string? v)  v
     (keyword? v) (if-let [ns (namespace v)]
                    (str ns "/" (name v))
                    (name v))
     (boolean? v) (if v "t" "f")
     (integer? v) (str v)
     (instance? clojure.lang.Ratio v) (str (double v))
    ;; PG float text format emits the shortest round-trip representation,
    ;; including PostgreSQL's normalization of negative zero.
     (or (instance? Float v) (instance? Double v))
     (types/float->pg-text v (instance? Float v))
    ;; PgArray → PG canonical array text format `{…}` (see
    ;; datahike.pg.arrays/to-pg-text). Checked before vector? because
    ;; PgArray is a defrecord and vectors would otherwise intercept.
     (pg-arr/array? v) (types/->pg-text v oid)
    ;; PgBit → its digit run. Before the wrapper existed a bit value WAS
    ;; a String and fell through to the string? branch below, which is
    ;; why it reported as text (#19). Same defrecord-before-string
    ;; ordering as PgArray.
     (pg-bits/pg-bit? v) (pg-bits/to-pg-text v)
    ;; PgRecord → PG canonical record_out text `(f1,f2,…)`. Checked before
    ;; string?/vector? for the same defrecord reason as PgArray.
     (pg-rec/record? v) (do (pg-rec/register-layouts!
                             (fn [t oids] (PgParamCodec/registerRecordLayout t oids)) v)
                            (pg-rec/to-pg-text v))
     (pg-vector/vector-value? v) (pg-vector/to-pg-text v)
     ;; Temporal values: one renderer, shared with `::text` and every
     ;; other value->text path (types/temporal->pg-text). This branch used
     ;; to carry its own copy of the rules, and the copies drifted.
     (or (inst? v) (instance? java.time.temporal.Temporal v))
     (types/temporal->pg-text v oid)
     ;; money and numeric are both BigDecimal; only the column's type
     ;; tells them apart.
     (and (= oid types/oid-money) (number? v)) (types/money-text v)
     ;; toPlainString, not str: a numeric literal written with an
     ;; exponent keeps a NEGATIVE scale (`1.0e3` is unscaled 10 at scale
     ;; -1), and `.toString` renders that as "1.0E+3". PostgreSQL has no
     ;; exponent form in its numeric output -- it answers 1000.
     ;; numeric NaN / +-Infinity -- see types/numeric-special.
     (types/numeric-special? v) (types/numeric-special-text v)
     (types/pg-lsn? v) (str v)
     (instance? java.math.BigDecimal v) (.toPlainString ^java.math.BigDecimal v)
     (uuid? v)    (str v)
     (symbol? v)  (str v)
     (bytes? v)   (str "\\x" (apply str (map #(format "%02x" (bit-and % 0xff)) v)))
     (map? v)     (jb/serialize-jsonb v)
     (vector? v)  (jb/serialize-jsonb v)
     :else        (str v))))

(defn- infer-oid
  "Infer a PostgreSQL type OID from a Clojure value.
   Delegates to centralized type registry."
  [v]
  (types/infer-oid-from-value v))

;; ============================================================================
;; HAVING post-filter
;; ============================================================================

(def ^:private apply-having stmt/apply-having)

(defn- limit-pushable?
  "Whether a statement's own LIMIT/OFFSET may be handed to Datalog.

   Only when nothing AFTER the scan can still change which rows there
   are. DISTINCT, HAVING, a set-returning projection, row locking, a
   window, an ORDER BY on an output computed after the scan, and a
   bag-multiplicity `:with` all can, so for those the limit has to be
   applied to the FINISHED rows instead -- which is also why the safety
   cap has never been pushed down for them."
  [datalog {:keys [having has-distinct? project-set for-update window-specs
                   post-window-order-by]}]
  (not (or having has-distinct? project-set for-update
           (seq window-specs) (seq post-window-order-by) (seq (:with datalog)))))

;; ============================================================================
;; Result formatting
;; ============================================================================

(defn- find-var->attr
  "Map each :find symbol of a translated query back to the schema
   attribute keyword that binds it. Shared by compute-schema-oids and
   compute-column-sources."
  [parsed]
  (let [where-clauses (:where (:query parsed))]
    (into {}
          (keep (fn [clause]
                  (cond
                    (and (vector? clause) (= 3 (count clause))
                         (keyword? (second clause))
                         (symbol? (nth clause 2)))
                    [(nth clause 2) (second clause)]
                    (and (vector? clause) (= 2 (count clause))
                         (seq? (first clause))
                         (= 'get-else (ffirst clause))
                         (symbol? (second clause)))
                    [(second clause) (nth (vec (first clause)) 3)])))
          where-clauses)))

(defn- compute-column-sources
  "Per-column [tableOid attnum typmod] arrays for the RowDescription.
   Returns [int[] short[] int[]] when at least one column has a known
   source table; otherwise nil (caller omits the fields — pgjdbc sees
   zeros and short-circuits getBaseColumnName to \"\", which is the
   existing behavior for non-table expressions).

   typmod (PG's per-column type modifier, e.g. NUMERIC(10, 2)
   precision+scale encoded per types/encode-numeric-typmod) is read
   from the attribute's `:pg/typmod` ident-attached marker via the
   live db. Defaults to -1 (unspecified) when no marker is set —
   matches PG's RowDescription default for unconstrained columns.

   pgjdbc uses (tableOid, attnum) as the cache key for its field-
   metadata query, so these values MUST agree with the rows we emit
   in pg_class and pg_attribute — that's why both sides route through
   schema.clj helpers (table-oid, column-attnum)."
  [parsed db]
  (when (and db (:find-aliases parsed) (:query parsed))
    (let [aliases (:find-aliases parsed)
          find-vars (:find (:query parsed))
          var->attr (find-var->attr parsed)
          schema (dbi/-schema db)
          ;; Bulk-fetch typmods for the schema attrs we'll need; falls
          ;; back to -1 per column when the attr has none. One Datalog
          ;; query per RowDescription emission instead of N point lookups.
          typmod-map (when db
                       (into {} (d/q '{:find [?ident ?tm]
                                       :where [[?e :db/ident ?ident]
                                               [?e :pg/typmod ?tm]]}
                                     db)))
          rd-hints (when db (pgs/schema-hints db))
          n (count aliases)
          toids (int-array n)
          attnums (short-array n)
          typmods (int-array n -1)
          any? (atom false)]
      (dotimes [i n]
        (let [fvar (when (< i (count find-vars)) (nth find-vars i))
              attr (when (symbol? fvar) (get var->attr fvar))
              tname (when attr (namespace attr))
              cname (when attr (name attr))
              toid (when tname (pgs/storage-table-oid db tname))
              ;; Pass hints: they carry the CREATE TABLE column order,
              ;; and RowDescription's attnum must agree with
              ;; pg_attribute's or pgjdbc's updatable ResultSet maps
              ;; columns to the wrong positions.
              anum (when (and tname cname)
                     (pgs/column-attnum schema tname cname rd-hints))
              tm (when attr (get typmod-map attr))]
          (when (and toid anum)
            (reset! any? true)
            (aset-int toids i (types/oid->wire-int toid))
            (aset-short attnums i (short anum)))
          (when tm
            (reset! any? true)
            (aset-int typmods i (int tm)))))
      (when @any? [toids attnums typmods]))))

(defn- effective-item-oids
  "`:select-item-oids` with bare-`$N` output columns resolved from the
   Parse message's declared parameter OIDs.

   oid-infer can't type a bare placeholder statically — `SELECT $1` has
   no expression context — so PG takes the type straight from the Parse
   declaration. `:select-item-param-idx` records which output columns
   are bare placeholders at parse time (cacheable, since it's a property
   of the SQL text); the declared OIDs are per-Parse-message and get
   merged in here. Returns nil unchanged for the simple-query path,
   which has neither key. See issue #27.

   Both Describe and Execute go through this so the RowDescription OID
   and the OID the DataRow is encoded under agree — a mismatch corrupts
   binary-format decoding on the client."
  [parsed]
  (let [item-oids (:select-item-oids parsed)
        param-idx (:select-item-param-idx parsed)
        declared  (:declared-param-oids parsed)]
    (if (and item-oids (seq param-idx) (seq declared))
      (vec (map-indexed
            (fn [i o]
              (or o
                  (when-let [p (nth param-idx i nil)]
                    (let [d (get declared p)]
                      (when (and d (pos? d)) d)))))
            item-oids))
      item-oids)))

(defn- visible-item-oids [parsed]
  (when-let [{:keys [oids param-idx]} (:visible-select-items parsed)]
    (effective-item-oids (assoc parsed :select-item-oids oids
                                :select-item-param-idx param-idx))))

(defn- blend-visible-item-oids
  "Overlay SQL projection types after hidden inputs and correlated columns
   have been shaped, identically for Describe and Execute."
  [parsed fallback]
  (if-let [{:keys [unknown? resolving-types?]} (:visible-select-items parsed)]
    (let [splice (fn [values key-fn]
                   (if-let [cs (:correlated-subqueries parsed)]
                     (stmt/correlated-splice values
                                             (into {} (map (juxt :out-pos key-fn)) (:subqueries cs))
                                             (:n-output cs))
                     values))
          oids (splice (visible-item-oids parsed) :oid)
          unknowns (splice unknown? (constantly false))]
      (if (= (count fallback) (count oids))
        (mapv (fn [oid old unknown]
                (if (and resolving-types? unknown (nil? oid)) nil (or oid old)))
              oids fallback unknowns)
        fallback))
    fallback))

(defn- compute-schema-oids
  "Resolve the PG OID for each :find element of a parsed SELECT.

   We walk the translated :where clauses to map each find-var back to a
   schema attribute keyword, then look up that attribute's :db/valueType
   (or :pg/type override for jsonb) in the live db schema. A -1 sentinel
   means 'no schema attr bound' (aggregates, expressions, literals) — the
   caller refines these via value-based inference once results are known.

   Used by both the extended-query Describe step (results not yet
   available — we must return typed RowDescription ahead of Execute) and
   the simple-query path (cross-check against value inference)."
  [parsed db]
  (let [find-aliases (:find-aliases parsed)
        query        (:query parsed)
        where-clauses (:where query)
        find-vars    (:find query)
        schema       (dbi/-schema db)
        var->attr (into {}
                        (keep (fn [clause]
                                (cond
                                  (and (vector? clause) (= 3 (count clause))
                                       (keyword? (second clause))
                                       (symbol? (nth clause 2)))
                                  [(nth clause 2) (second clause)]
                                  (and (vector? clause) (= 2 (count clause))
                                       (seq? (first clause))
                                       (= 'get-else (ffirst clause))
                                       (symbol? (second clause)))
                                  [(second clause) (nth (vec (first clause)) 3)])))
                        where-clauses)
        pgtype-map (when db
                     (into {}
                           (d/q '{:find [?ident ?pt]
                                  :where [[?e :db/ident ?ident]
                                          [?e :pg/type ?pt]]}
                                db)))
    ;; Promote cardinality-many props to array OIDs — matches what
          ;; col-var! emits for `:db.cardinality/many :db.type/ref`
          ;; columns (PgArray of target PKs). Without this, describe-
          ;; Result reports int8 for what's actually int8[], and pgjdbc
          ;; calls .toLong on the PgArray.
        oid-for-props (fn [props]
                        (let [base (pgs/oid-for-valuetype (:db/valueType props))]
                          (if (= :db.cardinality/many (:db/cardinality props))
                            (get types/element-oid->array-oid
                                 base
                                 types/oid-text-array)
                            base)))]
    (int-array
     (map-indexed
      (fn [i _alias]
        (let [fvar (when (< i (count find-vars)) (nth find-vars i))
              attr (when (symbol? fvar) (get var->attr fvar))
              props (when attr (get schema attr))]
          (if props
            (if-let [pgtype (and pgtype-map (get pgtype-map attr))]
              (case pgtype
                "jsonb" types/oid-jsonb
                "json"  types/oid-json
                  ;; Native PG array column: `:pg/type "_T"` resolves
                  ;; via pg-name->oid to the corresponding array OID
                  ;; (`_int4` → 1007 etc.). Fall back to the storage
                  ;; type's OID when not in the array registry.
                (or (get types/pg-name->oid pgtype)
                    (oid-for-props props)))
              (oid-for-props props))
              ;; An output alias is not a relation-qualified column identity.
              ;; Guessing by `(name attr)` could silently borrow an unrelated
              ;; table's OID when schemas contain repeated names such as `id`.
            -1)))
      find-aliases))))

(defn- select-output-shape
  "The visible output [aliases oids] of one SELECT plan, as Execute streams
   it. `oids` holds nil where the column is statically unknown -- Describe
   sends those as text, set-operation typing treats them as UNKNOWN.

   The plan's :find-aliases are NOT the output when server-side passes
   reshape the row: windows APPEND one column per spec and drop their
   `__win_*` inputs, arithmetic over aggregates replaces the hidden
   `__compound_N` columns with its value, and deferred correlated items
   splice their value at :out-pos and drop the `__corr_` inputs. Describe
   advertising the unshaped count made every extended-protocol client run
   off the end of the row (`SELECT id, row_number() OVER (…)`, `SELECT
   max(v) - min(v)`), and set operations rejected such branches as having
   the wrong number of columns."
  [parsed db item-oids]
  (let [aliases (vec (:find-aliases parsed))
        resolved (compute-schema-oids parsed db)
        ;; A statically-inferred item OID (literals / casts / aggregates --
        ;; see oid-infer) is authoritative over compute-schema-oids'
        ;; alias-NAME fallback, which would otherwise match `SELECT 1 AS a`
        ;; to an unrelated table column named "a".
        oids (mapv (fn [i]
                     (let [schema-oid (aget ^ints resolved i)
                           item-oid (when item-oids (nth item-oids i nil))]
                       (cond
                         (some? item-oid)     item-oid
                         (not= schema-oid -1) schema-oid
                         :else                nil)))
                   (range (count aliases)))
        [aliases oids]
        (if-let [wspecs (:window-specs parsed)]
          (let [all-aliases (into aliases
                                  (map (fn [sp] (or (:alias sp) (name (:op sp)))))
                                  wspecs)
                win-oid (fn [sp]
                          (or (:oid sp)
                              (case (:op sp)
                                (:count :row_number :row-number :rank :dense_rank
                                        :dense-rank) PgWireServer/OID_INT8
                                :ntile PgWireServer/OID_INT4
                                :avg PgWireServer/OID_NUMERIC
                                nil)))
                all-oids (into oids (map win-oid) wspecs)
                vis (window/window-projection-indices aliases wspecs)]
            [(mapv #(nth all-aliases %) vis) (mapv #(nth all-oids %) vis)])
          [aliases oids])
        [aliases oids]
        (if-let [ces (:compound-exprs parsed)]
          (let [all-aliases (into aliases (map :alias) ces)
                all-oids (into oids (repeat (count ces) nil))
                vis (stmt/compound-projection-indices all-aliases ces)]
            [(mapv #(nth all-aliases %) vis) (mapv #(nth all-oids %) vis)])
          [aliases oids])
        [aliases oids]
        (if-let [{:keys [subqueries corr-col->idx n-output]} (:correlated-subqueries parsed)]
          (let [hidden (set (vals corr-col->idx))
                keep-vis (fn [xs] (vec (keep-indexed (fn [i x] (when-not (hidden i) x)) xs)))]
            [(stmt/correlated-splice (keep-vis aliases)
                                     (into {} (map (juxt :out-pos :alias)) subqueries)
                                     n-output)
             (stmt/correlated-splice (keep-vis oids)
                                     (into {} (map (juxt :out-pos :oid)) subqueries)
                                     n-output)])
          [aliases oids])]
    [aliases (blend-visible-item-oids parsed oids)]))

(defn- select-output-oids
  "Static visible output OIDs for one translated SELECT branch."
  [parsed db]
  (let [analysis (cond-> (assoc parsed :select-item-oids
                                (:select-item-resolution-oids parsed))
                   (:visible-select-items parsed)
                   (-> (assoc-in [:visible-select-items :oids]
                                 (get-in parsed [:visible-select-items :resolution-oids]))
                       (assoc-in [:visible-select-items :resolving-types?] true)))]
    (second (select-output-shape analysis (or (:enriched-db parsed) db)
                                 (effective-item-oids analysis)))))

(defn- set-operation-output-oids
  "Resolve PostgreSQL's per-column common type across set-op branches."
  [sub-results db]
  (let [branch-oids (mapv #(select-output-oids % db) sub-results)
        width (count (first branch-oids))]
    (when-not (every? #(= width (count %)) branch-oids)
      (throw (ex-info "each set-operation query must have the same number of columns"
                      {:error :syntax-error :sqlstate "42601"})))
    ;; Set operations are binary and left-associative. Resolving all leaves
    ;; in one pass is observably different when an early UNKNOWN/UNKNOWN
    ;; pair becomes text before a later branch is considered.
    (reduce (fn [resolved branch]
              (mapv (fn [left right]
                      (types/select-common-type [left right] "UNION" true))
                    resolved branch))
            (first branch-oids)
            (rest branch-oids))))

(defn- format-query-result
  "Format Datalog query results into a PgWire QueryResult.
   Handles empty result sets by returning proper column metadata with 0 rows.
   Optional schema-oids: int array of OIDs to use when results are empty.
   Optional typmods supply declared widths for bpchar text rendering."
  ([results find-aliases] (format-query-result results find-aliases nil nil))
  ([results find-aliases schema-oids]
   (format-query-result results find-aliases schema-oids nil))
  ([results find-aliases schema-oids typmods]
   (let [results (enforce-result-row-cap results)
         col-names (into-array String find-aliases)
         result-seq (seq results)
        ;; Determine OIDs: prefer schema-oids, refine unknowns with value inference
         first-row (first result-seq)
         oids (cond
               ;; Schema OIDs provided: use them, but refine -1 sentinel using value inference.
               ;; The sentinel -1 means "no schema attr found" (aggregates, expressions).
               ;; Regular OID_TEXT means "schema says it's a text column" — don't override.
                (and schema-oids first-row)
                (int-array (map-indexed
                            (fn [i _alias]
                              (let [schema-oid (aget ^ints schema-oids i)]
                                (if (= schema-oid -1)
                                 ;; No schema attr found — use value-based inference
                                  (let [v (if (sequential? first-row) (nth first-row i nil) first-row)]
                                    (infer-oid v))
                                  schema-oid)))
                            find-aliases))
                schema-oids
               ;; Replace any -1 sentinels with OID_TEXT for empty results
                (if (some #(= % -1) schema-oids)
                  (int-array (map #(types/oid->wire-int
                                    (if (= % -1) PgWireServer/OID_TEXT %))
                                  schema-oids))
                  schema-oids)
                first-row
                (int-array (map-indexed
                            (fn [i _alias]
                              (let [v (if (sequential? first-row)
                                        (nth first-row i nil)
                                        first-row)]
                                (infer-oid v)))
                            find-aliases))
                :else (int-array (repeat (count find-aliases) PgWireServer/OID_TEXT)))
        ;; Convert rows to String[][]
         rows (if result-seq
                (into-array (Class/forName "[Ljava.lang.String;")
                            (for [row result-seq]
                              (into-array String
                                          (if (sequential? row)
                                            (map-indexed
                                             (fn [i v]
                                               (let [oid (when (< i (alength ^ints oids))
                                                           (aget ^ints oids i))
                                                     s (value->string v oid)
                                                     tm (when (and typmods
                                                                   (< i (alength ^ints typmods)))
                                                          (aget ^ints typmods i))]
                                                 (if (and s (= oid types/oid-bpchar)
                                                          tm (>= tm 4)
                                                          (< (count s) (- tm 4)))
                                                   (str s (apply str (repeat (- (- tm 4) (count s))
                                                                             \space)))
                                                   s)))
                                             row)
                                            [(value->string row (when (pos? (alength ^ints oids))
                                                                  (aget ^ints oids 0)))]))))
                (into-array (Class/forName "[Ljava.lang.String;")
                            (make-array String 0 0)))]
     (.asRowSet
      (PgWireServer$QueryResult.
       col-names oids rows
       (str "SELECT " (alength ^"[[Ljava.lang.String;" rows)))))))

(defn- empty-result [tag]
  (PgWireServer$QueryResult/empty tag))

(defn- insert-affected-count
  "Row count for an INSERT's CommandComplete tag.

   `:count` is the parse-time number of VALUES rows, which is right for
   a plain INSERT but not for ON CONFLICT: PG counts only the rows the
   statement actually inserted or updated, so a DO NOTHING that hit a
   conflict reports `INSERT 0 0` and a three-row VALUES with one
   conflict reports `INSERT 0 2`. The upsert tx-fn tallies the real
   number into `:affected-count` as it runs.

   A BEFORE ROW trigger returning NULL suppresses its row, which is the
   same thing seen from the other end: it was never written, so it is
   not counted. `:suppressed-count` carries how many.

   Falls back to `:count` for every non-upsert INSERT, which has no
   such atom."
  [parsed]
  (let [base (if-let [a (:affected-count parsed)] @a (or (:count parsed) (count (:insert-candidates parsed))))]
    (max 0 (- (long (or base 0)) (long (or (:suppressed-count parsed) 0))))))

(defn- note-suppressed
  "Record how many candidate rows the BEFORE ROW triggers removed, so
   the CommandComplete tag counts what was written."
  [parsed before after]
  (let [n (- (count (filter map? before)) (count (filter map? after)))]
    (cond-> parsed (pos? n) (assoc :suppressed-count n))))

(defn- error-result
  "Build an error QueryResult. Optional sqlstate defaults to \"XX000\".

   PostgreSQL clients branch on SQLSTATE (Odoo retries on 40001 serialization
   failures, ORMs map 23505 to unique violations, etc.). Pass the most
   specific code you can determine — see classify-exception for the usual
   mapping from Datahike ex-data."
  ([^String msg] (PgWireServer$QueryResult. msg))
  ([^String msg ^String sqlstate]
   (PgWireServer$QueryResult. msg sqlstate)))

(def ^:private wire-debug?
  (some? (System/getenv "DATAHIKE_WIRE_DEBUG")))

(defn- parse-execute-args
  "Split the argument list of a SQL-level EXECUTE into top-level
   expressions. Token positions preserve dollar-quoted strings, comments,
   ARRAY constructors, casts and nested calls; commas split only at depth 0."
  [^String args-str]
  (if (or (nil? args-str) (str/blank? args-str))
    []
    (let [tokens (vec (cls/tokenize-all args-str))]
      (loop [remaining tokens, depth 0, start 0, result []]
        (if-let [token (first remaining)]
          (let [text (:text token)]
            (cond
              (contains? #{"(" "[" "{"} text)
              (recur (next remaining) (inc depth) start result)

              (contains? #{")" "]" "}"} text)
              (recur (next remaining) (dec depth) start result)

              (and (= "," text) (zero? depth))
              (recur (next remaining) depth (long (:end token))
                     (conj result (str/trim (subs args-str start (:pos token)))))

              :else (recur (next remaining) depth start result)))
          (conj result (str/trim (subs args-str start))))))))

(defmacro ^:private with-stmt-timeout
  "Schedule a cancel-flag flip after `timeout-ms` (nil or 0 disables);
   execute body; cancel the timer on return.

   The flag is observed by the query engine's check-cancel! macro on
   every scan iteration, so a long-running query is interrupted
   mid-flight and raises a `:datahike/canceled` ex-info — which
   `datahike.pg.errors/classify-exception` then maps to the wire code
   57014 (query_canceled). The wire layer also interrupts the backend
   thread as a safety net for any blocking I/O outside check-cancel!
   coverage (e.g. konserve reads against a disk-backed store)."
  [timeout-ms & body]
  `(let [t# ~timeout-ms
         flag# (.get ^ThreadLocal datahike.pg.PgWireServer/CANCEL_FLAG)
         timer# (when (and t# flag# (pos? t#))
                  (.schedule ^java.util.concurrent.ScheduledExecutorService
                   datahike.pg.PgWireServer/TIMEOUT_SCHED
                             ^Runnable (fn [] (.set ^java.util.concurrent.atomic.AtomicBoolean
                                               flag# true))
                             (long t#)
                             java.util.concurrent.TimeUnit/MILLISECONDS))]
     (try ~@body
          (finally
            (when timer#
              (.cancel ^java.util.concurrent.ScheduledFuture timer# false))))))

(defn- decode-copy-utf8
  "Strictly decode one COPY byte chunk while retaining an incomplete final
   UTF-8 code point for the next wire frame. Returns
   [valid-prefix tail-bytes error]. The valid prefix is deliberately returned
   before a later encoding error so earlier source rows retain PostgreSQL's
   evaluation order (and an already-read end marker can suppress trailing
   garbage)."
  [^bytes tail ^bytes chunk end-of-input?]
  (let [tail-len (alength tail)
        chunk-len (alength chunk)
        input-bytes (byte-array (+ tail-len chunk-len))]
    (System/arraycopy tail 0 input-bytes 0 tail-len)
    (System/arraycopy chunk 0 input-bytes tail-len chunk-len)
    (let [decoder (-> (.newDecoder java.nio.charset.StandardCharsets/UTF_8)
                      (.onMalformedInput java.nio.charset.CodingErrorAction/REPORT)
                      (.onUnmappableCharacter java.nio.charset.CodingErrorAction/REPORT))
          input (java.nio.ByteBuffer/wrap input-bytes)
          output (java.nio.CharBuffer/allocate (max 1 (alength input-bytes)))
          result (.decode decoder input output end-of-input?)
          flush-result (when (and end-of-input? (not (.isError result)))
                         (.flush decoder output))
          coding-error? (or (.isError result)
                            (and flush-result (.isError flush-result)))
          _ (.flip output)
          decoded (.toString output)
          nul-at (.indexOf decoded (int \u0000))
          error (when (or coding-error? (not= -1 nul-at))
                  (ex-info "invalid byte sequence for encoding UTF8"
                           {:error :character-not-in-repertoire
                            :sqlstate "22021"}))
          valid-prefix (if (= -1 nul-at) decoded (subs decoded 0 nul-at))
          remaining (if coding-error? 0 (.remaining input))
          next-tail (byte-array remaining)]
      (when (pos? remaining)
        (.get input next-tail))
      [valid-prefix next-tail error])))

(defn- check-copy-interrupt!
  [{:keys [cancel deadline-nanos]}]
  (cond
    (and deadline-nanos (<= deadline-nanos (System/nanoTime)))
    (throw (ex-info "canceling statement due to statement timeout"
                    {:error :query-canceled :sqlstate "57014"}))

    (some-> cancel deref)
    (throw (errors/pg-error :query-canceled {}))))

(defn- classified-error
  "Build an error QueryResult from a Throwable with auto-detected
   SQLSTATE and ErrorResponse detail fields (constraint name, table,
   column, data type, detail text — depending on what's in ex-data).
   `prefix` is prepended to the exception message.

   Prefer this over `(error-result (str prefix (.getMessage e)))` so
   ORMs get structured diagnostics. See
   `datahike.pg.errors/classify-exception` for the mapping from
   Datahike ex-data to PG error fields.

   Writes the full cause-chain stacktrace to stderr when
   `DATAHIKE_WIRE_DEBUG` is set in the environment — ORMs that get an
   opaque XX000 can then be investigated without re-running the
   client."
  [^String prefix ^Throwable e]
  (when wire-debug?
    (binding [*out* *err*]
      (println (str "[PGWIRE] " prefix "sqlstate="
                    (first (errors/classify-exception e))))
      (.printStackTrace e ^java.io.PrintWriter *err*)))
  (let [[sqlstate msg fields] (if (instance? PgWireServer$PgProtocolException e)
                                [(.-sqlstate ^PgWireServer$PgProtocolException e)
                                 (.getMessage e)
                                 (.-errorFields ^PgWireServer$PgProtocolException e)]
                                (errors/classify-exception e))
        ;; Same rule parse-sql* applies to its own "SQL parse error: "
        ;; prefix: an error that already carries a SQLSTATE or a
        ;; registered category was raised deliberately and its message
        ;; is already PG-shaped, so prefixing it only makes it diverge —
        ;; `UPDATE error: column "c" does not exist` where PostgreSQL
        ;; says `column "c" does not exist`. The prefix stays for
        ;; unclassified failures, where naming the statement kind is the
        ;; only context the client gets.
        data (ex-data e)
        structured? (or (:sqlstate data)
                        (and (:error data)
                             (contains? errors/error-categories (:error data)))
                        ;; Datahike's own exceptions carry ex-data we did
                        ;; not choose, but classify-exception rewrites the
                        ;; ones it recognises into PG's exact wording (a
                        ;; :transact/schema failure becomes `column "c" of
                        ;; relation "t" does not exist`). Landing on a
                        ;; specific SQLSTATE is the signal that happened.
                        (not= "XX000" sqlstate))
        ^PgWireServer$QueryResult result
        (error-result (str (when-not structured? prefix) msg) sqlstate)]
    (if fields (.withErrorFields result fields) result)))

(defn- literal-count
  "The value of a LIMIT/OFFSET count written as a plain integer, nil when
   it is absent, ::opaque when it is anything else ($1, an expression)."
  [e]
  (cond (nil? e) nil
        (instance? LongValue e) (.getValue ^LongValue e)
        :else ::opaque))

(defn- rewrite-cursor-page
  "Given a user SELECT and a page offset + limit, produce a SQL string
   that paginates the user's query *without* wrapping it in a subquery
   -- wrapping loses the inner ORDER BY because our SQL translator
   doesn't propagate row order through nested selects.

   The user's own LIMIT N caps the cursor (it cannot fetch past it) and
   their OFFSET M moves where it starts, so both are FOLDED into the
   page rather than replaced. Returns nil when the cap cannot be read
   -- `LIMIT $1`, an expression, `FETCH FIRST n ROWS`, an unparsable
   statement. Overwriting a cap we cannot read would page straight past
   it, so the caller runs such a query once, whole, instead."
  [^String cquery ^long pos ^long page-limit]
  (try
    (let [stmt (CCJSqlParserUtil/parse cquery)]
      (when (instance? Select stmt)
        (let [^Select sel stmt
              ^Limit l (.getLimit sel)
              ^Offset o (.getOffset sel)
              user-limit (when (and l (not (.isLimitAll l)) (not (.isLimitNull l)))
                           (literal-count (.getRowCount l)))
              user-offset (when o (literal-count (.getOffset o)))]
          (when-not (or (.getFetch sel)
                        (and l (.getOffset l))
                        (= ::opaque user-limit)
                        (= ::opaque user-offset))
            (let [effective-offset (+ (long (or user-offset 0)) pos)
                  effective-limit (if user-limit
                                    (min page-limit (max 0 (- (long user-limit) pos)))
                                    page-limit)
                  l' (Limit.)]
              (.setRowCount l' (LongValue. (long effective-limit)))
              (.setLimit sel l')
              (if (pos? effective-offset)
                (let [o' (Offset.)]
                  (.setOffset o' (LongValue. effective-offset))
                  (.setOffset sel o'))
                (.setOffset sel nil))
              (.toString sel))))))
    (catch Exception _ nil)))

(defn- tx-buffer-eas
  "Return the set of [eid attr] pairs this tx-buffer writes, [eid ::all]
   for entity retractions or SQL key changes, or ::opaque for ops we
   can't attribute. Row-level granularity: two transactions updating
   DIFFERENT rows of the same column no longer 'conflict' (the attr-level
   check aborted 16% of pgbench tpcb at 4 clients on false positives).

   Entity maps without a numeric :db/id normally create fresh entities
   and contribute nothing. When a map key is a unique attribute, datahike
   may UPSERT an existing row: resolve the target against `db` — if the
   unique value exists, attribute the map's writes to that eid; if not,
   the entity is genuinely fresh. Without a `db` (1-arity) id-less maps
   are treated conservatively (::opaque)."
  ([buf] (tx-buffer-eas buf nil))
  ([buf db]
   (let [schema (when db (:schema db))]
     (letfn [(resolve-op-eid [entity]
               (cond
                 (number? entity) (long entity)
                 (and db schema (vector? entity) (= 2 (count entity))
                      (keyword? (first entity))
                      (get-in schema [(first entity) :db/unique]))
                 (some-> ^datahike.datom.Datom
                  (first (d/datoms db {:index :avet :components entity}))
                         (.-e)
                         long)
                 :else nil))]
       (reduce
        (fn [acc item]
          (cond
            (map? item)
            (let [eid (:db/id item)]
              (cond
                (and (number? eid) (pos? (long eid)))
                (into acc (keep #(when (and (keyword? %) (not= :db/id %)) [eid %]))
                      (keys item))

                (nil? schema) (reduced ::opaque)

                :else
            ;; id-less / tempid map: find upsert targets via its unique
            ;; attribute values. Existing target → the map writes THAT
            ;; row; none → fresh entity, no attributable writes.
                (let [upsert-eids
                      (keep (fn [[k v]]
                              (when (and (keyword? k) (some? v)
                                         (get-in schema [k :db/unique]))
                                (some-> ^datahike.datom.Datom
                                 (first (d/datoms db {:index :avet
                                                      :components [k v]}))
                                        (.-e))))
                            item)]
                  (if (seq upsert-eids)
                    (into acc
                          (for [e (distinct upsert-eids)
                                k (keys item)
                                :when (and (keyword? k) (not= :db/id k))]
                            [(long e) k]))
                    acc))))

            (instance? datahike.datom.Datom item)
            (conj acc [(.-e ^datahike.datom.Datom item)
                       (.-a ^datahike.datom.Datom item)])

            ;; The server remapped this retraction from a freshly inserted
            ;; row. The INSERT still checks uniqueness on the replay basis.
            (::transaction-local-retraction (meta item))
            acc

            (vector? item)
            (case (first item)
              (:db/add :db/retract)
              (let [e (nth item 1 nil) a (nth item 2 nil) v (nth item 3 nil)]
                (cond
                ;; Sequence counters follow PostgreSQL nextval semantics:
                ;; non-transactional, never a serialization conflict.
                  (and (keyword? a) (= "__seq__" (namespace a)))
                  acc
                  (and (resolve-op-eid e) (keyword? a))
                  (let [eid (resolve-op-eid e)]
                    (cond-> (conj acc [eid a])
                      (::changed-lock-key (meta item)) (conj [eid ::all])))
                ;; A lookup ref that does not exist in the real base may name
                ;; an object created earlier in this speculative transaction.
                ;; Its eventual EID cannot be replay-attributed safely.
                  (vector? e) (reduced ::opaque)
                ;; Tempid entity var (string / negative id): the op writes a
                ;; FRESH entity — unless the attribute is unique, where
                ;; datahike upserts onto an existing row holding that value.
                ;; Resolve the target like the entity-map branch does; a
                ;; retraction from a transaction-local row was handled above.
                  (and (keyword? a) (not (number? e)) (= :db/add (first item)))
                  (if (and schema (get-in schema [a :db/unique]))
                    (if-let [target (and db (some? v)
                                         (some-> ^datahike.datom.Datom
                                          (first (d/datoms db {:index :avet
                                                               :components [a v]}))
                                                 (.-e)))]
                      (conj acc [(long target) a])
                      (if db acc (reduced ::opaque)))
                    acc)
                  :else (reduced ::opaque)))
              (:db.fn/cas :db/cas)
              (let [e (nth item 1 nil) a (nth item 2 nil)]
                (cond
                ;; nextval semantics — see the :db/add case.
                  (and (keyword? a) (= "__seq__" (namespace a)))
                  acc
                  (and (resolve-op-eid e) (keyword? a))
                  (conj acc [(resolve-op-eid e) a])
                  :else (reduced ::opaque)))
              (:db.fn/retractEntity :db/retractEntity)
              (let [e (nth item 1 nil)]
                (if-let [eid (resolve-op-eid e)]
                  (conj acc [eid ::all])
                  (reduced ::opaque)))
         ;; INSERT rows travel as [:db.fn/call unique-check payload]. The
         ;; fn is tagged ^:datahike.pg/fresh-insert: it throws or emits the
         ;; payload as fresh entities, so it writes NO existing rows —
         ;; attribute it as the empty set. Untagged tx-fns stay opaque.
              (:db.fn/call :db.fn/call-with-tempids)
              (if (:datahike.pg/fresh-insert (meta (nth item 1 nil)))
                acc
                (reduced ::opaque))
              (reduced ::opaque))
            :else (reduced ::opaque)))
        #{}
        buf)))))

(defonce ^{:doc "Ring of recent commits' write sets: [{:max-tx N :eas #{[e a]…}} …],
  newest last, capped. Lets the COMMIT conflict check test row-level
  overlap in O(concurrent writes) instead of scanning the whole
  database, and only for the transactions that actually committed in
  our window. Commits that bypass transact-tx-buffer! (COPY batches,
  direct DDL) leave gaps — the checker detects incomplete coverage and
  aborts conservatively. ::sequence-only records non-transactional
  nextval reservations without treating them as ordinary row writes."}
  recent-commit-writes (atom clojure.lang.PersistentQueue/EMPTY))

(def ^:private recent-commit-ring-size 512)

(defn- db-ring-key
  "Ring entries are keyed per database: independent databases reuse the
   same max-tx values, and an unkeyed ring can mistake another database's
   commit record for coverage of this one's window (masking a real gap)."
  [db]
  (let [config (dbi/-config db)]
    [(get-in config [:store :id]) (:branch config)]))

(defn- record-commit-writes!
  "Record one commit's write set. `prev-max-tx` is the max-tx of the
   transaction's OWN db-before, which is what lets `ring-write-eas`
   verify coverage by CHAINING entries instead of counting them."
  [db-key prev-max-tx max-tx eas]
  (swap! recent-commit-writes
         (fn [q]
           (let [q (conj q {:db-key db-key :prev-max-tx prev-max-tx
                            :max-tx max-tx :eas eas})]
             (if (> (count q) recent-commit-ring-size) (pop q) q)))))

(defn- ring-write-eas
  "Union of ring write-sets for `db-key`'s commits with max-tx in
   (begin, current]. Returns ::gap unless every commit in that window is
   present.

   Coverage is established by CHAINING, not by counting. Each entry
   carries its own `:prev-max-tx`, so the window is covered exactly when
   the entries form an unbroken chain from `begin-max-tx` to
   `current-max-tx`: the oldest entry's predecessor IS begin, each
   entry's predecessor is the one before it, and the newest lands on
   current.

   It used to compare `(count entries)` against
   `(- current-max-tx begin-max-tx)`, which assumed max-tx advances by
   exactly one per transact. That is true today and NOT true under a
   Datomic-style shared `t` counter, where entities and transactions
   draw from one 42-bit counter and `tx = (3<<42)|t`: the difference
   then over-counts, every window reads ::gap, and every COMMIT falls
   back to the whole-database conflict scan (about 1 s at 3M datoms,
   per `transact-recorded!`). Chaining is independent of how much
   max-tx advances, so the ring keeps working across that change.

   A commit that bypasses the ring (COPY batches, direct DDL) breaks the
   chain and still reads ::gap, which is the conservative answer the
   checker wants."
  [db-key begin-max-tx current-max-tx]
  (let [entries (->> @recent-commit-writes
                     (filter #(and (= db-key (:db-key %))
                                   (> (:max-tx %) begin-max-tx)
                                   (<= (:max-tx %) current-max-tx)))
                     (sort-by :max-tx))
        chained? (and (seq entries)
                      (= begin-max-tx (:prev-max-tx (first entries)))
                      (= current-max-tx (:max-tx (last entries)))
                      (every? (fn [[a b]] (= (:max-tx a) (:prev-max-tx b)))
                              (partition 2 1 entries)))]
    (cond
      ;; No advance at all: nothing committed in the window. Same answer
      ;; the count-based version gave for an empty selection.
      (and (empty? entries) (= begin-max-tx current-max-tx))
      ::sequence-only

      (or (not chained?)
          (some #(= ::opaque (:eas %)) entries))
      ::gap

      (every? #(= ::sequence-only (:eas %)) entries)
      ::sequence-only

      :else
      (reduce into #{}
              (keep #(when (set? (:eas %)) (:eas %)) entries)))))

(defn- ring-write-eas-graced
  "ring-write-eas with a short grace loop: a committer records its write
   set only AFTER d/transact returns, so a concurrent reader can observe
   tx N+1's entry before tx N's (a µs-scale race). Re-read a few times
   before concluding the window truly has a gap — this keeps the conflict
   check O(concurrent writes) instead of falling into whole-database
   work for a transient ordering artifact."
  [db-key begin-max-tx current-max-tx]
  (loop [attempt 0]
    (let [r (ring-write-eas db-key begin-max-tx current-max-tx)]
      (if (and (= ::gap r) (< attempt 8))
        (do (java.util.concurrent.locks.LockSupport/parkNanos 1000000)
            (recur (inc attempt)))
        r))))

(def ^:private fold-scalar-ins-var
  ;; dq/*fold-scalar-ins* when the running datahike has it;
  ;; nil on older datahike (the fast path simply doesn't apply).
  (resolve 'dq/*fold-scalar-ins*))

(def ^:private disable-planner-var
  ;; dq/*disable-planner* — relational-engine fallback seam.
  (resolve 'dq/*disable-planner*))

(def ^:private prepared-execution-var
  ;; datahike.query.execute/*prepared-execution* when the running datahike
  ;; has it (>= the #936 release): value-free plan reuse + compiled point
  ;; programs for parameterized statements. nil on older datahike — the
  ;; binding simply doesn't apply.
  (try (requiring-resolve 'datahike.query.execute/*prepared-execution*)
       (catch Throwable _ nil)))

(def ^:private result-cache-min-weight-var
  ;; dq/*result-cache-min-weight* when available: for
  ;; parameterized statements, inserting a tiny result into the result
  ;; cache costs more (~200us of key/swap/LRU bookkeeping) than
  ;; recomputing it with warm plan caches, so skip caching results
  ;; under 4 tuples on these paths. Larger results still cache.
  (resolve 'dq/*result-cache-min-weight*))

(defn- params-in-scoped-clauses?
  "True when a translated :where contains a scalar input var inside an or /
   or-join / not / not-join / and body. This includes wire parameters (?pN)
   and generated wide-numeric inputs. Under value-free parameter binding
   those vars are branch-local to the promoted or-join and never receive the
   outer binding — the branch silently matches nothing
   (replikativ/datahike#938; same seam as #927). Such statements run with
   stock const-folding instead; delete this guard when #938 lands."
  [query]
  (letfn [(param? [x] (and (symbol? x)
                           (re-matches #"\?(?:p|wide-numeric)\d+" (name x))))
          (has-param? [form]
            (cond (param? form) true
                  (coll? form) (some has-param? form)
                  :else false))
          (scoped? [clause]
            (and (seq? clause)
                 (symbol? (first clause))
                 ('#{or or-join not not-join and} (first clause))
                 (has-param? (rest clause))))]
    (boolean (some scoped? (:where query)))))

(defn- run-param-query
  "Run `thunk` (a d/q call with :in args) with datahike's scalar-:in
   const-folding disabled when available: parameterized statements
   repeat one query SHAPE with varying scalar values, and folding them
   into the clauses made the plan cache miss (full replan) per value —
   2x on novel-value point lookups. Function-valued in-args still fold
   (datahike guards that internally)."
  ([thunk] (run-param-query nil thunk))
  ([query thunk]
   (let [binds (cond-> {}
                 (and (nil? (System/getenv "DATAHIKE_PG_STOCK_QUERY"))
                      fold-scalar-ins-var
                      (not (and query (params-in-scoped-clauses? query))))
                 (assoc fold-scalar-ins-var false)
                 (and (nil? (System/getenv "DATAHIKE_PG_STOCK_QUERY"))
                      prepared-execution-var)
                 (assoc prepared-execution-var true)
                 result-cache-min-weight-var (assoc result-cache-min-weight-var 4))]
     (if (seq binds)
       (try
         (with-bindings* binds thunk)
         (catch clojure.lang.ExceptionInfo e
          ;; Some translator shapes (CTE-derived get-else-only queries,
          ;; post-filters over parameter vars) plan under folded constants
          ;; or only on the relational engine, not with value-free
          ;; parameter vars. Until each shape is taught the prepared
          ;; discipline, retry the failing call with stock bindings, then
          ;; with the relational engine — correctness first, the prepared
          ;; fast path second.
           (if (re-find #"insufficient bindings|unknown var"
                        (or (ex-message e) ""))
             (try
               (thunk)
               (catch clojure.lang.ExceptionInfo e2
                 (if (and disable-planner-var
                          (re-find #"insufficient bindings|unknown var"
                                   (or (ex-message e2) "")))
                   (try
                     (with-bindings* {disable-planner-var true} thunk)
                     (catch clojure.lang.ExceptionInfo e3
                       (if (re-find #"insufficient bindings|Cannot resolve"
                                    (or (ex-message e3) ""))
                        ;; NO engine can resolve this query as written —
                        ;; typically a reference to a never-materialised
                        ;; virtual table (a skipped data-modifying CTE):
                        ;; there is no data it could match. Empty, with a
                        ;; trace for visibility.
                         #{}
                         (throw e3))))
                   (throw e2))))
             (throw e))))
       (thunk)))))

(defn- direct-sequence-value-write?
  "True when a buffered operation itself mutates sequence storage."
  [op]
  (or (and (map? op) (some #(contains? op %) sequence/position-attributes))
      (and (vector? op)
           (contains? #{:db/add :db/retract :db/cas :db.fn/cas} (first op))
           (contains? sequence/position-attributes (nth op 2 nil)))))

(def ^:dynamic ^:private *database-read-only?* false)

(defn- assert-database-writable! [operation]
  (when *database-read-only?*
    (throw (errors/pg-error :read-only-sql-transaction {:operation operation}))))

(defn- record-effects-from-report? [op]
  (and (vector? op)
       (= :db.fn/call (first op))
       (::record-effects-from-report (meta (second op)))))

(defn- retracts-entities? [tx-data]
  (some #(and (vector? %)
              (#{:db/retractEntity :db.fn/retractEntity} (first %)))
        tx-data))

(defn- committed-write-eas
  "Record deferred sequence cleanup and indirect effects of entity retractions.
   A deleted entity conflicts on every attr. Other unknown writes stay opaque."
  [{:keys [db-before db-after tx-data]} submitted]
  (let [estimated (tx-buffer-eas submitted db-before)
        deferred? (and (= ::opaque estimated) (some record-effects-from-report? submitted))
        direct (if deferred?
                 (tx-buffer-eas (remove record-effects-from-report? submitted) db-before)
                 estimated)]
    (if (and (set? direct) (or deferred? (retracts-entities? submitted)))
      (let [with-deleted-entities
            (into direct
                  (comp (remove :added)
                        (map :e)
                        (remove #(contains? direct [% ::all]))
                        (distinct)
                        (filter #(empty? (dbi/datoms db-after :eavt [%])))
                        (map #(vector % ::all)))
                  tx-data)]
        (into with-deleted-entities
              (keep (fn [^datahike.datom.Datom datom]
                      (let [eid (.-e datom)
                            attribute (.-a datom)
                            ident (if (number? attribute)
                                    (or (dbi/-ident-for db-after attribute)
                                        (dbi/-ident-for db-before attribute)
                                        attribute)
                                    attribute)]
                        (when (and (not= :db/txInstant ident)
                                   (not (contains? with-deleted-entities [eid ::all])))
                          [eid ident]))))
              tx-data))
      direct)))

(def ^:dynamic *commit-instant*
  "When bound to a java.util.Date, a transaction committed on this thread is
   recorded at that instant instead of the local clock. The mirror binds it to
   the publisher's commit time, so `datahike.as_of` selects by source time."
  nil)

(defn- transact-recorded!
  "d/transact that records the commit's [eid attr] write set in the
   recent-commit ring. EVERY server-side transact must go through this
   (or record manually): a commit missing from the ring makes any
   overlapping conflict window fall back to the attribute-level
   full-database scan — ~1s per COMMIT at 3M datoms."
  ([conn tx-data]
   (transact-recorded! conn tx-data nil))
  ([conn tx-data tx-options]
   (assert-database-writable! "write")
   (let [report (d/transact conn (cond-> {:tx-data (guard-catalog-tx tx-data)}
                                   (seq tx-options)
                                   (assoc :tx-options tx-options)
                                   *commit-instant*
                                   (assoc :tx-meta {:db/txInstant *commit-instant*})))
         db-after (:db-after report)
         eas (if (and (seq tx-data)
                      ;; A map that initializes a sequence can also publish its
                      ;; unique name or change another catalog attribute.
                      (every? #(and (vector? %) (direct-sequence-value-write? %)) tx-data))
               ::sequence-only
               (committed-write-eas report tx-data))]
     (record-commit-writes! (db-ring-key db-after)
                            (:max-tx (:db-before report)) (:max-tx db-after) eas)
     report)))

(defn- transact-speculative-report!
  "Commit exactly the datoms produced by one prior `dc/with` evaluation.

   RETURNING must be validated before commit, but replaying the original SQL
   tx-data would execute transaction functions (notably ON CONFLICT) twice and
   could store a different volatile value from the one returned. Expanded
   datoms preserve the one speculative evaluation. The transactor guard makes
   that replay conditional on the connection still being at the snapshot it
   expanded from; a concurrent advance returns 40001 instead of applying EIDs
   or uniqueness decisions derived from a stale database."
  ([conn db-before spec-report]
   (transact-speculative-report! conn db-before spec-report nil))
  ([conn db-before spec-report submitted]
   (assert-database-writable! "write")
   (let [expected-max-tx (:max-tx db-before)
         ;; A history-enabled `dc/with` includes its speculative transaction's
         ;; txInstant datom. The real transact creates its own metadata; replaying
         ;; the speculative one would retract/replace that timestamp and add
         ;; duplicate history churn on the tx entity.
         expanded (into []
                        (remove #(and (instance? datahike.datom.Datom %)
                                      (= :db/txInstant
                                         (.-a ^datahike.datom.Datom %))))
                        (:tx-data spec-report))
         guarded-expand
         (fn [txdb expected datoms]
           (if (= expected (:max-tx txdb))
             datoms
             (throw (ex-info "could not serialize speculative RETURNING write"
                             {:error :serialization-failure
                              :detail "database advanced while RETURNING was evaluated"}))))
         report (d/transact
                 conn (guard-catalog-tx
                       [[:db.fn/call guarded-expand expected-max-tx expanded]]))
         db-after (:db-after report)
         expanded-eas (tx-buffer-eas expanded db-before)
         ;; A same-value UPDATE advances the SQL row version even when the
         ;; speculative transact emits no datom for the assignment.
         submitted-eas (when (seq submitted) (tx-buffer-eas submitted db-before))
         eas (if (set? submitted-eas) (into expanded-eas submitted-eas) expanded-eas)]
     (record-commit-writes! (db-ring-key db-after)
                            (:max-tx (:db-before report)) (:max-tx db-after) eas)
     report)))

(defn- eas-overlap?
  "Row-level overlap including [e ::all] whole-row conflicts on
   either side."
  [ours theirs]
  (let [their-eids (into #{} (map first) theirs)
        all-theirs (into #{} (keep #(when (= ::all (second %)) (first %))) theirs)]
    (boolean
     (some (fn [[e a :as ea]]
             (or (contains? theirs ea)
                 (contains? all-theirs e)
                 (and (= ::all a) (contains? their-eids e))))
           ours))))

(defn- tag-tx-status
  "Set the txStatus field on a QueryResult based on tx-state atom."
  [^PgWireServer$QueryResult result tx-state]
  (.withTxStatus result
                 (cond (:aborted? @tx-state) \E
                       (:in-tx? @tx-state)   \T
                       :else                 \I)))

;; ============================================================================
;; System query handlers
;; ============================================================================

(def ^:private show-settings
  {"server_version"                PgWireServer/SERVER_VERSION
   ;; Clients branch on the NUMBER (psql, pg_dump, libpq's
   ;; PQserverVersion).
   "server_version_num"            PgWireServer/SERVER_VERSION_NUM
   "server_encoding"               "UTF8"
   "client_encoding"               "UTF8"
   "search_path"                   "\"$user\", public"
   "standard_conforming_strings"   "on"
   "default_transaction_isolation" "read committed"
   "transaction_isolation"         "read committed"
   "datestyle"                     "ISO, MDY"
   "timezone"                      "UTC"
   "integer_datetimes"             "on"
   "IntervalStyle"                 "postgres"
   "max_connections"               "100"
   "max_identifier_length"         "63"   ;; PostgreSQL's default; above 0 it selects shortest-round-trip
   ;; float output, which is what our renderer produces.
   "extra_float_digits" "1"})

(defn- show-setting
  "Return a single-column SHOW QueryResult for setting-name / value."
  [setting-name value]
  (PgWireServer$QueryResult.
   (into-array String [setting-name])
   (int-array [PgWireServer/OID_TEXT])
   (into-array (Class/forName "[Ljava.lang.String;")
               [(into-array String [(or value "")])])
   "SHOW"))

(def ^:private default-isolation
  "PostgreSQL's out-of-the-box default_transaction_isolation."
  "read committed")

(defn- effective-isolation
  "The isolation level SHOW transaction_isolation must report: the
   active transaction's level when one was set via BEGIN/SET TRANSACTION,
   otherwise the session default (SET SESSION CHARACTERISTICS), otherwise
   PG's built-in default."
  [tx-state session-state]
  (or (when (and tx-state (:in-tx? @tx-state)) (:isolation @tx-state))
      (when session-state (:isolation @session-state))
      default-isolation))

(defn- transaction-snapshot? [tx-state session-state]
  (contains? #{"repeatable read" "serializable"} (effective-isolation tx-state session-state)))

(defn- handle-show
  "Returns the value of a session setting. `setting-name` is already
   lowercased (classify supplies it via :var)."
  [^String setting-name schema session-state tx-state]
  (let [setting-name (or setting-name "")]
    (cond
      (= setting-name "tables")
      (let [tables (pgs/table-names schema)
            rows (into-array (Class/forName "[Ljava.lang.String;")
                             (for [t tables]
                               (into-array String ["public" t "datahike"])))]
        (PgWireServer$QueryResult.
         (into-array String ["Schema" "Name" "Owner"])
         (int-array [PgWireServer/OID_TEXT PgWireServer/OID_TEXT PgWireServer/OID_TEXT])
         rows
         (str "SELECT " (count tables))))

      ;; SET SESSION CHARACTERISTICS sets this; it's the per-session
      ;; default a transaction inherits when it doesn't override.
      (= setting-name "default_transaction_isolation")
      (show-setting "default_transaction_isolation"
                    (or (when session-state (:isolation @session-state))
                        default-isolation))

      (= setting-name "default_transaction_read_only")
      (show-setting "default_transaction_read_only"
                    (if (or *database-read-only?* (:read-only? @session-state)) "on" "off"))

      (= setting-name "transaction_read_only")
      (show-setting "transaction_read_only"
                    (if (or *database-read-only?*
                            (if (:in-tx? @tx-state)
                              (:read-only? @tx-state)
                              (:read-only? @session-state)))
                      "on" "off"))

      ;; `SHOW transaction_isolation` and `SHOW TRANSACTION ISOLATION
      ;; LEVEL` (classify yields :var "transaction" for the latter) report
      ;; the *effective* level for the current (possibly implicit) tx.
      (str/starts-with? setting-name "transaction")
      (show-setting "transaction_isolation"
                    (effective-isolation tx-state session-state))

      ;; statement_timeout: report the session-local value (ms) or 0.
      (= setting-name "statement_timeout")
      (show-setting "statement_timeout"
                    (str (or (:statement-timeout @session-state) 0)))

      (= setting-name "pg_datahike.float_sum")
      (show-setting "pg_datahike.float_sum"
                    (if (= :compensated (:float-sum @session-state))
                      "compensated" "naive"))

      (= setting-name "hnsw.ef_search")
      (show-setting "hnsw.ef_search"
                    (str (or (:hnsw-ef-search @session-state) 40)))

      (= setting-name "search_path")
      (show-setting "search_path"
                    (if-let [path (:search-path @session-state)]
                      (str/join ", " path)
                      (get show-settings "search_path")))

      ;; `SHOW timezone` reported the compiled-in UTC whatever the
      ;; session had SET, which is how a client that sets a zone and
      ;; reads it back (psql's \set, pgjdbc's connection setup) was
      ;; told its own request had not taken.
      (contains? #{"timezone" "time zone" "time_zone"} setting-name)
      (show-setting "TimeZone" (guc/read-setting session-state "timezone"))

      ;; `SHOW DateStyle` reports the session's own setting, not the
      ;; startup default -- a client that SETs it and reads it back
      ;; (psql's \set, pg_dump's prelude) was told ISO whatever it asked
      ;; for.
      (contains? #{"datestyle" "date_style"} setting-name)
      (show-setting "DateStyle"
                    (types/date-style-text (or (:date-style @session-state) [:iso :mdy])))

      ;; A setting we do not model but the session has SET: answered
      ;; back, as PostgreSQL does.
      (get-in @session-state [:gucs setting-name])
      (show-setting setting-name (get-in @session-state [:gucs setting-name]))

      (contains? show-settings setting-name)
      (show-setting setting-name (get show-settings setting-name))

      :else
      (show-setting setting-name ""))))

;; Catalog and information_schema queries are handled by virtual table
;; materialization in sql.clj (CTE-injected speculative data), not by
;; string-matching handlers. This supports WHERE, JOIN, and projection
;; on catalog tables properly.

(defn- effective-search-path [session-state]
  (or (:search-path @session-state) ["$user" "public"]))

;; ============================================================================
;; DML execution
;; ============================================================================

(defn- returning-items
  "Expand RETURNING stars in target/source order. Keep each expanded
   column's relation so duplicate column names remain distinct."
  [returning db table-name table-alias schema source-scopes]
  (let [visible (or table-alias table-name)
        scopes (into [{:alias visible :columns (row-eval/table-columns db schema table-name)}]
                     source-scopes)]
    (into []
          (mapcat (fn [{:keys [kind table] :as item}]
                    (if (= :star kind)
                      (let [selected (if table (filter #(= table (:alias %)) scopes) scopes)]
                        (when (empty? selected)
                          (throw (ex-info (str "missing FROM-clause entry for table \"" table "\"")
                                          {:error :undefined-table :sqlstate "42P01" :table table})))
                        (for [{:keys [alias columns]} selected, {:keys [name]} columns]
                          {:kind :column :name name :table alias}))
                      [item])))
          returning)))

(declare ^:dynamic *cached-bound*)

(defn- returning-asts
  "RETURNING items as expressions over the row visible as `visible`: a
   column item (from `*` or a bare column) is the column itself."
  [items visible]
  (let [;; Quoted always: the expressions are compiled from their text,
        ;; and a stored name need not be a plain identifier (`"MyCol"`,
        ;; `"Order"`, `"sp ace"`).
        quoted #(str \" (str/replace % "\"" "\"\"") \")]
    (mapv (fn [{:keys [kind name table expr]}]
            (if (and (= :column kind) (not (instance? Column expr)))
              (Column. (net.sf.jsqlparser.schema.Table. ^String (quoted (or table visible)))
                       ^String (quoted name))
              expr))
          items)))

(defn- returning-columns
  "RETURNING as {:items :asts :oids}: the output columns, the expressions
   evaluated per row, and their OIDs as the compiled projection types them
   -- what Describe reports and Execute renders with."
  [returning db table-name table-alias schema & [source-scopes]]
  (let [items (returning-items returning db table-name table-alias schema source-scopes)
        visible (or table-alias table-name)
        asts (returning-asts items visible)
        plan-oids (row-eval/row-oids asts table-name schema db
                                     {:alias visible :source-scopes source-scopes})]
    {:items items
     :asts asts
     :oids (mapv #(or % PgWireServer/OID_TEXT) plan-oids)}))

(defn- build-returning-result
  "Build a QueryResult for a RETURNING projection from affected entity IDs.
   row-db: database containing the row image exposed by RETURNING (db-after
   for INSERT/UPDATE, db-before for DELETE).
   subquery-db: the command snapshot used by scalar subqueries in RETURNING.
   PostgreSQL exposes the new row directly, but scans performed by a RETURNING
   subquery do not see writes made by the current command.
   eids: entity IDs to return.
   table-name: the table name (namespace prefix for attributes).
   schema: database schema."
  [returning row-db subquery-db eids table-name table-alias schema command
   & [{:keys [source-scopes source-values]}]]
  (let [;; A templated simple query carries its literals only as the
        ;; 1-indexed *cached-bound*; RETURNING `i + 1` read `$1` as NULL.
        bound (or params/*bound-params* (some-> *cached-bound* rest vec))
        {:keys [items asts oids]} (binding [params/*bound-params* bound]
                                    (returning-columns returning row-db table-name
                                                       table-alias schema source-scopes))
        col-names (mapv :name items)
        visible (or table-alias table-name)
        branches (inheritance/scan-branches row-db table-name)
        project (row-eval/row-projector asts table-name schema row-db
                                        {:alias visible :exec-db subquery-db :source-scopes source-scopes})
        results (binding [params/*bound-params* bound]
                  (mapv (fn [eid]
                          (let [row (into {::row-eval/source-values (get source-values eid)}
                                          (map (fn [^datahike.datom.Datom d] [(.-a d) (.-v d)]))
                                          (d/datoms row-db :eavt eid))
                                branch (when (seq branches) (inheritance/row-branch branches row))]
                            (project (if branch (inheritance/project-row branch row) row))))
                        eids))
        row-arrays (into-array (Class/forName "[Ljava.lang.String;")
                               (for [{:keys [values]} results]
                                 ;; Rendered as SELECT renders: by OID.
                                 (into-array String (map value->string values oids))))
        col-name-array (into-array String col-names)
        oids (int-array (map types/oid->wire-int oids))
        tag (case command
              :update (str "UPDATE " (count eids))
              :delete (str "DELETE " (count eids))
              (str "INSERT 0 " (count eids)))]
    (PgWireServer$QueryResult.
     col-name-array oids row-arrays tag)))

;; ----------------------------------------------------------------------------
;; Per-schema memoisation for constraint metadata.
;;
;; `read-{column,check,fk}-constraints`, `sequence/owned-columns`, and
;; `enrich-schema-with-pg-array-meta` are pure functions of the schema —
;; same (schema, table) pair always yields the same result, until DDL
;; transacts a change. The CPU profile of a Pagila pg_dump replay
;; showed these recompute on every INSERT (each ~0.5-0.7 ms/row of
;; wall time on top of d/transact's 1.3 ms baseline). Caching them by
;; schema-map identity drops that overhead to ~zero.
;;
;; Outer: `Collections.synchronizedMap(WeakHashMap)` keyed on the
;; schema map's IDENTITY (System/identityHashCode). Schema maps are
;; interned-by-equality-not-identity from Clojure's perspective; we
;; want identity so equal-but-distinct schemas across test fixtures
;; don't share entries. WeakHashMap reclaims entries when the schema
;; is GC'd (after the last db pinning it goes out of scope).
;;
;; Inner: `ConcurrentHashMap` keyed on the cache-key the caller
;; passed (e.g. `[::col "rental"]`). Concurrent for safety.
;;
;; PG-side metadata (`:pg/not-null`, `:pg/check-*`, `:pg/fk-*`,
;; `:pg/default-*`, `:pg/array-elem`) is stored on the schema-
;; attribute entity but does NOT appear in `(dbi/-schema db)` — only
;; `:db/valueType` / `:db/cardinality` / `:db/unique` do. A DDL
;; that adds NOT NULL to an existing column therefore doesn't change
;; schema-map identity, and the identity-keyed cache would return
;; stale info. We invalidate the cache on every DDL exec branch.
;; DDL is rare; the bust is cheap.
;;
;; `cache-stats` is a hit/miss counter exposed for tests/
;; observability. A verification harness can call
;; `(reset! cache-stats {})`, load some INSERTs, and confirm
;; `(:hit @cache-stats) ≫ (:miss …)` to confirm the cache fires
;; as intended.
;; ----------------------------------------------------------------------------

(def ^:private schema-deriv-cache
  ;; Identity-keyed LRU (see datahike.pg.cache): WeakHashMap compared
  ;; schema maps with .equals, so two DATABASES with structurally equal
  ;; schemas shared FK/CHECK/NOT-NULL/identity metadata — and
  ;; sequence/owned-columns reads per-database :__seq__/:__inherit__
  ;; datoms, so that sharing returned another database's answers.
  (pg-cache/bounded-cache 64))

(def ^:dynamic *schema-cache-enabled?*
  "Bind false to bypass the cache. For perf comparisons only;
   production code should leave this on."
  true)

(defonce ^{:doc "Hit/miss counter for the schema cache. Atom whose
  identity is stable across reloads so external observers can hold
  a reference and watch counts. Mutated by every `schema-cached`
  call; read for inspection / verification harnesses."}
  cache-stats
  (atom {:hit 0 :miss 0}))

(defonce ^:private schema-cache-generation
  ;; Prepared statements retain translated plans outside the ordinary LRUs.
  ;; Advancing this generation lets the wire layer revalidate those plans
  ;; after DDL, including metadata-only changes not visible in -schema.
  (atom 0))

(defn invalidate-schema-cache!
  "Clear the per-schema cache. Called from every DDL exec branch. Also
   clears the enriched-db catalog cache, whose schema-hash key is blind to
   registry-entity additions (CREATE TYPE/ENUM/DOMAIN) and ALTER typmod
  changes — see sql/invalidate-catalog-cache!."
  []
  (.clear ^java.util.Map schema-deriv-cache)
  (sql/invalidate-catalog-cache!)
  (sql/invalidate-parse-cache!)
  (stmt/invalidate-enriched-schema-cache!)
  ;; Publish only after every cache is empty. Parse/revalidation samples this
  ;; token before and after planning and retries if it changes.
  (swap! schema-cache-generation inc))

(defn- schema-cached
  "`(schema-cached db cache-key produce)` — memoise `(produce)`
   (a 0-arg thunk) by schema identity, exact catalog basis, and cache-key."
  [db cache-key produce]
  (if-not *schema-cache-enabled?*
    (produce)
    (let [schema-k [(pg-cache/identity-key (dbi/-schema db))
                    (catalog-basis/capture db)]
          ^java.util.Map outer schema-deriv-cache
          ^java.util.concurrent.ConcurrentHashMap inner
          (or (.get outer schema-k)
              (locking outer
                (or (.get outer schema-k)
                    (let [m (java.util.concurrent.ConcurrentHashMap.)]
                      (.put outer schema-k m)
                      m))))
          existing (.get inner cache-key)]
      (if (some? existing)
        (do (swap! cache-stats update :hit (fnil inc 0))
            (if (= ::nil existing) nil existing))
        (let [v (produce)]
          (swap! cache-stats update :miss (fnil inc 0))
          (.putIfAbsent inner cache-key (if (nil? v) ::nil v))
          v)))))

(defn- reject-explicit-always-identities!
  "Reject explicit INSERT values for GENERATED ALWAYS identity columns.
   COPY intentionally does not use this check: PostgreSQL treats COPY like
   OVERRIDING SYSTEM VALUE."
  [tx-data table-name db]
  (doseq [{:keys [col ns generation]} (sequence/owned-columns db table-name)
          :when (= "ALWAYS" generation)
          :let [attr (keyword ns col)]
          :when (some #(and (map? %)
                            (contains? % attr)
                            (not (and (params/nextval-marker? (get % attr))
                                      (:generated-default? (get % attr)))))
                      (tree-seq coll? seq tx-data))]
    (throw (errors/pg-error
            :generated-always
            {:message (str "cannot insert a non-DEFAULT value into identity column \""
                           col "\"")}))))

(defn- read-fk-constraints
  "All FK constraints where the given table is the CHILD side. Returns
   a vector of {:name :child-cols :parent-table :parent-cols} entries.
   Column lists come back as vectors (the stored form is JSON).
   Memoised per (schema, table)."
  [db table-name]
  (let [v (schema-cached db [::fk-child table-name]
                         #(let [rows (foreign-keys/definitions db :child table-name)]
                            (mapv (fn [{:keys [name child-cols parent-table parent-cols]}]
                                    {:name name
                                     :child-cols (vec (jb/parse-jsonb child-cols))
                                     :parent-table parent-table
                                     :parent-cols (vec (jb/parse-jsonb parent-cols))})
                                  rows)))]
    (if (= ::nil v) [] v)))

(defn- read-fks-referring-to
  "All FK constraints where the given table is the PARENT side — i.e.
   the FKs that must be checked when a row in `table-name` is deleted
   (or its PK is updated). Used by DELETE / UPDATE to enforce
   parent-side RESTRICT and CASCADE actions."
  [db table-name]
  (let [v (schema-cached
           db [::fk-parent table-name]
           #(mapv (fn [{:keys [name child-table child-cols parent-cols on-delete]}]
                    {:name name :child-table child-table
                     :child-cols (vec (jb/parse-jsonb child-cols))
                     :parent-cols (vec (jb/parse-jsonb parent-cols))
                     :on-delete on-delete})
                  (foreign-keys/definitions db :parent table-name)))]
    (if (= ::nil v) [] v)))

(defn- table-row-attrs
  "Every existing row of `table`, as its storage-attribute map. The
   row-existence marker is the anchor -- a row with all columns NULL has
   no other datom."
  [db table]
  (let [marker (pgs/row-marker-attr table)]
    (when (contains? (dbi/-schema db) marker)
      (->> (d/q {:find '[?e] :where [['?e marker true]]} db)
           (mapv (fn [[eid]] (into {} (remove (comp #{:db/id} key))
                                   (d/pull db '[*] eid))))))))

(defn- validate-added-check!
  "PostgreSQL validates a CHECK against the rows already in the table and
   refuses the ALTER if any fails (23514) -- the constraint would
   otherwise be true of new rows and false of old ones."
  [db table cname ast]
  (let [plan (row-constraints/constraint-plan db table)
        eval-check (row-eval/check-fn db)
        schema (:schema db)]
    (doseq [attrs (table-row-attrs db table)
            :let [logical (row-constraints/logical-row table attrs (:columns plan))]
            :when (false? (eval-check ast logical table schema))]
      (throw (ex-info (str "check constraint \"" cname "\" of relation \""
                           table "\" is violated by some row")
                      {:error :check-violation :sqlstate "23514"
                       :table table :constraint cname})))))

(defn- validate-added-fk!
  "The same pass for a foreign key: every existing row with a
   fully-specified key must already have its parent (23503). A key with
   any NULL is satisfied vacuously, as MATCH SIMPLE says."
  [db table cname cols parent-table parent-cols]
  (let [parent-attrs (mapv #(keyword parent-table %) parent-cols)]
    (doseq [attrs (table-row-attrs db table)
            :let [child-vals (mapv #(get attrs (keyword table %)) cols)]
            :when (every? some? child-vals)
            :when (nil? (ffirst (d/q {:find '[?p]
                                      :where (mapv (fn [attr v] ['?p attr v])
                                                   parent-attrs child-vals)}
                                     db)))]
      (throw (ex-info "foreign key violation"
                      {:error :foreign-key-violation
                       :table table :constraint cname
                       :detail (str "Key (" (str/join ", " cols) ")=("
                                    (str/join ", " (map str child-vals))
                                    ") is not present in table \""
                                    parent-table "\".")})))))

(defn- drop-constraint-index-tx [db table index-oid name columns]
  (when (some #(= (set (:parent-cols %)) columns)
              (read-fks-referring-to db table))
    (throw (ex-info (str "cannot drop constraint " name " because a foreign key requires it")
                    {:error :dependent-objects-still-exist :sqlstate "2BP01"})))
  (catalog-objects/drop-object-tx db catalog-objects/pg-class-oid index-oid))

(defn- dropped-constraint-tx
  "`ALTER TABLE t DROP CONSTRAINT c` -- retract the CHECK or FOREIGN KEY
   entity or a constraint-owned index named `c` on `t`, or raise 42704.

   This was a compatibility no-op, which was harmless while ALTER could
   not ADD a constraint either. Once it could, a constraint could be
   added and never removed: rows PostgreSQL accepts stayed refused, and
   an unknown name answered ALTER TABLE instead of
   `constraint \"x\" of relation \"t\" does not exist`."
  [db table {:keys [name if-exists? validate-only?]}]
  (let [eids (into (d/q '{:find [[?e ...]]
                          :in [$ ?tbl ?n]
                          :where [[?e :pg/check-table ?tbl]
                                  (or-join [?e ?n]
                                           [?e :pg/check-conname ?n]
                                           [?e :pg/check-name ?n])]}
                        db table name)
                   (d/q '{:find [[?e ...]]
                          :in [$ ?tbl ?n]
                          :where [[?e :pg/fk-child-table ?tbl]
                                  (or-join [?e ?n]
                                           [?e :pg/fk-conname ?n]
                                           [?e :pg/fk-name ?n])]}
                        db table name))
        index (some #(when (and (:constraint? %) (= table (:table %)) (= name (:name %))) %)
                    (unique-constraints/index-descriptors db))]
    (cond
      (and validate-only? (or index (seq eids))) []
      index
      [[:db.fn/call drop-constraint-index-tx table (:oid index) name
        (into #{} (map :name) (:keys index))]]
      (seq eids) (mapv (fn [e] [:db/retractEntity e]) eids)
      if-exists? []
      :else (throw (ex-info (str "constraint \"" name "\" of relation \""
                                 table "\" does not exist")
                            {:error :undefined-object :sqlstate "42704"})))))

(declare ddl-table-object ddl-target-name public-relation-fallback?)

(defn- referenced-table-storage
  ([db name] (referenced-table-storage db name nil))
  ([db name schema]
   (if sql-ctx/*physical-table-names?*
     name
     (let [name (ddl-target-name db name schema)]
       (if-let [object (ddl-table-object db name schema)]
         (or (:datahike.pg.object/storage-name object) name)
         (if (or (not (public-relation-fallback? name schema))
                 (contains? (pgs/retired-table-names db) name)
                 (catalog-objects/object-by-storage-name db name))
           (throw (errors/pg-error :undefined-table {:table (if schema (str schema "." name) name)}))
           name))))))

(defn- added-constraint-tx
  "The constraint entity an `ALTER TABLE ... ADD` writes -- the same shape
   CREATE TABLE writes, so the two spellings cannot drift apart -- after
   validating the rows already in the table."
  [db table taken added-columns {:keys [op name expr cols parent-table parent-schema parent-cols
                                        on-delete on-update]}]
  (case op
    :add-check
    (let [;; `ChooseConstraintName` uses `<table>_<col>_check` when the
          ;; expression references exactly ONE column, and
          ;; `<table>_check` otherwise. This passed nil for the column,
          ;; so CREATE TABLE and ALTER named the same constraint
          ;; differently -- `an1_a_check1` against `an1_check1` -- and
          ;; the numbering then diverged for every later constraint of
          ;; the table. `check-columns` is what CREATE TABLE uses.
          cols (ddl/check-columns expr)
          cname (or name (ddl/generated-constraint-name
                          taken table (when (= 1 (count cols)) (first cols)) "check"))
          ast (row-constraints/parse-constraint-expression expr)]
      (validate-added-check! db table cname ast)
      [{:pg/constraint-key (ddl/constraint-key table cname)
        :pg/check-conname cname
        :pg/check-table table
        :pg/check-expr expr}])

    :add-foreign-key
    (let [parent-table (referenced-table-storage db parent-table parent-schema)
          cname (or name (ddl/generated-constraint-name
                          taken table (str/join "_" cols) "fkey"))
          od (ddl/foreign-key-action on-delete)
          ou (ddl/foreign-key-action on-update)
          parent-cols (ddl/resolve-foreign-key!
                       db table {:name cname :cols cols :parent-table parent-table
                                 :parent-cols parent-cols :added-columns added-columns
                                 :on-delete od} nil)]
      ;; ALTER restores preserve declared action metadata. Parent-key
      ;; updates still use the existing restrictive enforcement.
      (validate-added-fk! db table cname cols parent-table parent-cols)
      [(cond-> {:pg/constraint-key (ddl/constraint-key table cname)
                :pg/fk-conname cname
                :pg/fk-child-table table
                :pg/fk-child-cols (jb/serialize-jsonb cols)
                :pg/fk-parent-table parent-table
                :pg/fk-parent-cols (jb/serialize-jsonb parent-cols)}
         od (assoc :pg/fk-on-delete od)
         ou (assoc :pg/fk-on-update ou))])

    nil))

(defn- enforce-fk-on-insert!
  "For each FK where this table is the child, verify every row in
   `entity-maps` references an existing parent-row. Raises 23503 on
   miss. Called inside apply-column-constraints' :db.fn/call so it
   sees the speculative txdb (if the same tx just inserted the parent,
   the child sees it)."
  [txdb table-name ns entity-maps]
  (let [fks (seq (read-fk-constraints txdb table-name))]
    (when fks
      (let [q-fn d/q]
        (doseq [em entity-maps
                {:keys [name child-cols parent-table parent-cols]} fks
                :let [child-vals (mapv #(get em (keyword ns %)) child-cols)]
                ;; FK is satisfied vacuously when any child-col is NULL
                ;; (PG's MATCH SIMPLE default). Only a fully-specified
                ;; tuple needs to match the parent.
                :when (every? some? child-vals)]
          (let [parent-attrs (mapv #(keyword parent-table %) parent-cols)
                patterns (mapv (fn [attr v] ['?p attr v])
                               parent-attrs child-vals)
                q {:find '[?p]
                   :where patterns}
                hit (ffirst (q-fn q txdb))]
            (when-not hit
              (throw (ex-info "foreign key violation"
                              {:error :foreign-key-violation
                               :table table-name
                               :constraint name
                               :detail (str "Key ("
                                            (str/join ", " child-cols)
                                            ")=("
                                            (str/join ", " (map str child-vals))
                                            ") is not present in table \""
                                            parent-table "\".")})))))))))

(defn- fk-parent-key [db table-name {:keys [parent-cols]} eid]
  (mapv (fn [column]
          (some-> (first (d/datoms db :eavt eid (keyword table-name column))) :v))
        parent-cols))

(defn- find-fk-child-rows [db {:keys [child-table child-cols]} values]
  (when (every? some? values)
    (mapv first
          (d/q {:find '[?c]
                :where (mapv (fn [column value] ['?c (keyword child-table column) value])
                             child-cols values)}
               db))))

(defn- find-fk-children [db table-name fk eids]
  (into #{} (mapcat #(find-fk-child-rows db fk (fk-parent-key db table-name fk %))) eids))

(defn- fk-set-null-reachable?
  "Check whether a delete may reach SET NULL directly or through CASCADE."
  [db table]
  (loop [pending (list table), visited #{}]
    (when-let [table (first pending)]
      (if (contains? visited table)
        (recur (rest pending) visited)
        (let [fks (group-by :on-delete (read-fks-referring-to db table))]
          (or (seq (:set-null fks))
              (recur (into (rest pending) (map :child-table) (:cascade fks))
                     (conj visited table))))))))

(defn- collect-fk-delete-effects!
  "Plan entity deletions and the SET NULL updates caused by each parent row.
   Keep the old key for each update so matching can run after the parent
   has been deleted from the speculative database."
  [db table-name eids]
  (loop [pending (when (seq eids) (list [table-name eids]))
         visited (set (map #(vector table-name %) eids))
         deleted-eids (set eids)
         set-null-actions []]
    (if-let [[t es] (first pending)]
      (let [by-action (group-by :on-delete (read-fks-referring-to db t))
            restrict-fks (concat (:no-action by-action) (:restrict by-action))]
        (doseq [{:keys [name parent-cols] :as fk} restrict-fks
                :let [parent-key (some (fn [eid]
                                         (let [key (fk-parent-key db t fk eid)]
                                           (when (seq (find-fk-child-rows db fk key)) key)))
                                       es)]
                :when parent-key]
          (throw (ex-info "foreign key still referenced"
                          {:error :foreign-key-violation
                           :table (:child-table fk)
                           :parent-table t
                           :operation :delete
                           :constraint name
                           :detail (str "Key (" (str/join ", " parent-cols)
                                        ")=(" (str/join ", " (map str parent-key))
                                        ") is still referenced from table \""
                                        (:child-table fk) "\".")})))
        (when-let [unsupported (first (:set-default by-action))]
          (throw (ex-info "ON DELETE SET DEFAULT is not supported"
                          {:error :feature-not-supported
                           :feature "ON DELETE SET DEFAULT"
                           :constraint (:name unsupported)})))
        (let [new-by-table (reduce (fn [acc fk]
                                     (let [child (:child-table fk)
                                           new-eids (remove #(contains? visited [child %])
                                                            (find-fk-children db t fk es))]
                                       (if (seq new-eids)
                                         (update acc child (fnil into #{}) new-eids)
                                         acc)))
                                   {} (:cascade by-action))]
          (recur (concat (rest pending) new-by-table)
                 (into visited (mapcat (fn [[child ids]] (map #(vector child %) ids))) new-by-table)
                 (into deleted-eids (mapcat val) new-by-table)
                 (into set-null-actions
                       (for [eid es
                             fk (:set-null by-action)
                             :let [key (fk-parent-key db t fk eid)]
                             :when (every? some? key)]
                         [fk key])))))
      {:deleted-eids deleted-eids :set-null-actions set-null-actions})))

(defn- enforce-fk-restrict-on-update!
  "Mirror of enforce-fk-restrict-on-delete!, but for UPDATE: when an
   UPDATE mutates a column that is the parent side of some FK and the
   old value is still referenced by a child row, raise 23503.

   We match on the OLD value: PG's RESTRICT says 'the parent key value
   cannot be changed while children reference it', regardless of what
   the new value is (CASCADE would propagate the new value, but we
   reject CASCADE at DDL). Called with the pre-transact db."
  [db table-name tx-data]
  (let [fks (seq (read-fks-referring-to db table-name))]
    (when fks
      (let [q-fn d/q
            parent-col-attrs (into #{}
                                   (mapcat (fn [{:keys [parent-cols]}]
                                             (map #(keyword table-name %) parent-cols))
                                           fks))
            ;; Collect [eid attr old-val] for each op that rewrites a
            ;; parent-referenced column on a committed row.
            touched (for [op tx-data
                          :when (and (vector? op)
                                     (contains? #{:db/add :db/retract} (first op))
                                     (contains? parent-col-attrs (nth op 2)))
                          :let [[_ eid attr _new] op
                                old-val (ffirst (q-fn {:find '[?v]
                                                       :in '[$ ?e]
                                                       :where [['?e attr '?v]]}
                                                      db eid))]
                          :when (some? old-val)]
                      [eid attr old-val])]
        (doseq [[eid _attr _old] touched
                {:keys [name child-table child-cols parent-cols]} fks
                :let [parent-attrs (mapv #(keyword table-name %) parent-cols)
                      parent-vals (mapv (fn [a]
                                          (ffirst (q-fn {:find '[?v]
                                                         :in '[$ ?e]
                                                         :where [['?e a '?v]]}
                                                        db eid)))
                                        parent-attrs)]
                :when (every? some? parent-vals)
                :let [child-attrs (mapv #(keyword child-table %) child-cols)
                      patterns (mapv (fn [a v] ['?c a v]) child-attrs parent-vals)
                      child-hits (q-fn {:find '[?c] :where patterns} db)]
                :when (seq child-hits)]
          (throw (ex-info "foreign key still referenced"
                          {:error :foreign-key-violation
                           :table child-table
                           :parent-table table-name
                           :operation :update-parent
                           :constraint name
                           :detail (str "Key ("
                                        (str/join ", " parent-cols)
                                        ")=("
                                        (str/join ", " (map str parent-vals))
                                        ") is still referenced from table \""
                                        child-table "\".")})))))))

(defn- read-column-constraints*
  [db table-name]
  (let [hidden-idents (into #{}
                            (map first)
                            (d/q '{:find [?ident]
                                   :where [[?hint :datahike.pg/for-ident ?ident]
                                           [?hint :datahike.pg/hidden true]]}
                                 db))
        not-null-idents (into #{}
                              (map first)
                              (d/q '{:find [?ident]
                                     :in [$ ?tbl]
                                     :where [[?e :db/ident ?ident]
                                             [?e :pg/not-null true]
                                             [(namespace ?ident) ?ns]
                                             [(= ?ns ?tbl)]]}
                                   db table-name))
        default-rows (d/q '{:find [?ident ?dk]
                            :in [$ ?tbl]
                            :where [[?e :db/ident ?ident]
                                    [?e :pg/default-kind ?dk]
                                    [(namespace ?ident) ?ns]
                                    [(= ?ns ?tbl)]]}
                          db table-name)
        ident->default
        (into {}
              (for [[ident dk] default-rows]
                (let [dv (ffirst (d/q '{:find [?v]
                                        :in [$ ?i]
                                        :where [[?e :db/ident ?i]
                                                [?e :pg/default-value ?v]]}
                                      db ident))
                      da (ffirst (d/q '{:find [?a]
                                        :in [$ ?i]
                                        :where [[?e :db/ident ?i]
                                                [?e :pg/default-arg ?a]]}
                                      db ident))]
                  [ident (ddl/stored-column-default db dk dv da)])))
        not-null-idents (reduce disj not-null-idents hidden-idents)
        ident->default (apply dissoc ident->default hidden-idents)
        all-idents (into not-null-idents (keys ident->default))]
    (into {}
          (for [ident all-idents]
            [(name ident)
             {:attr ident
              :not-null? (contains? not-null-idents ident)
              :default (get ident->default ident)}]))))

(defn- read-column-constraints
  "Return {col-name {:attr ident :not-null? bool :default [kind value arg]}}
   for the columns of `table-name`, read from the schema entity's custom
   attrs. Memoised per (schema, table) — used to fire 2-3 d/q calls
   per INSERT against immutable schema metadata, ~0.6 ms/row of pure
   waste on the Pagila pg_dump replay."
  [db table-name]
  (let [v (schema-cached db [::col table-name]
                         #(read-column-constraints* db table-name))]
    (if (= ::nil v) {} v)))

(defn- cached-row-constraint-metadata [db table-name]
  (schema-cached db [::row-constraint-metadata table-name]
                 #(binding [dq/*query-result-cache?* false
                            pgs/*catalog-tx-cache* nil]
                    (row-constraints/constraint-metadata db table-name))))

(defn- row-constraint-plan
  "The compiled constraint plan (NOT NULL, DEFAULT, CHECK, FK, domain,
   enum) of `table-name`, cached per schema value. INSERT, UPDATE, upsert
   and COPY all validate rows through it."
  [db table-name]
  (schema-cached db [::row-constraint-plan table-name]
                 #(row-constraints/compile-constraint-metadata
                   (cached-row-constraint-metadata db table-name))))

(defn- column-constraint-operations
  "Wrap an INSERT tx-data vector in a :db.fn/call that validates
   every incoming entity against the table's registered constraints:

     1. Materialize DEFAULT for columns the user omitted.
     2. Raise 23502 if a :pg/not-null column is still nil.
     3. Evaluate each CHECK expression against the final entity map;
        raise 23514 on violation.
     4. For each FK where this table is the child, verify the
        referenced parent row exists; raise 23503 otherwise.

   The tx-fn runs inside Datahike's transactor against the
   speculative txdb, so CHECK / FK lookups see rows inserted earlier
   in the same transaction — matching PG's per-row deferrability
   default.

   Non-map items (retract ops, prior :db.fn/call wrappers) pass
   through unchanged. Sequence defaults have already been reserved against
   the live connection before this function checks their resulting values."
  [tx-data table-name constraint-plan]
  (let [explicit-nulls? (some (fn [entry]
                                (and (map? entry) (some nil? (vals entry))))
                              tx-data)]
    (if-not (row-constraints/plan-required? constraint-plan explicit-nulls?)
      tx-data
      [[:db.fn/call
        ;; fresh-insert-fn: conflict attribution treats this as writing no
        ;; existing rows — it emits the payload as fresh entities (or raises).
        ;; Sequence reservations have already committed independently through
        ;; nextval markers, so this transaction never writes their counters.
        (fresh-insert-fn
         (fn [txdb]
           (let [input-tx-data tx-data
                 result (reduce
                         (fn [acc entry]
                           (if-not (map? entry)
                             (conj acc entry)
                             (let [{:keys [attrs]}
                                   (row-constraints/prepare-candidate
                                    entry constraint-plan
                                    (fn [value attr]
                                      (#'stmt/coerce-insert-value
                                       value attr (dbi/-schema txdb) txdb)))]
                               (conj acc attrs))))
                         []
                         input-tx-data)
                ;; Second pass — CHECK + FK enforcement sees the final
                ;; entity maps (post-default, post-identity). Only map
                ;; entries count as rows; :db/add tuples from sequence
                ;; bumps etc. don't.
                 filled-entities (filterv map? result)
                 effective-rows (into {}
                                      (keep (fn [row]
                                              (when-let [id (:db/id row)] [id row])))
                                      filled-entities)]
             (doseq [em filled-entities]
               (row-constraints/validate-mutation!
                txdb table-name em constraint-plan effective-rows
                (row-eval/check-fn txdb)
                nil))
             ;; Datahike represents SQL NULL as an absent datom.  Nil map
             ;; entries existed only long enough to distinguish explicit
             ;; NULL from an omitted/defaulted column above.
             (mapv (fn [entry]
                     (if (map? entry)
                       (into {} (remove (comp nil? val)) entry)
                       entry))
                   result))))]])))

(defn- apply-column-constraints [tx-data table-name db]
  (guard-catalog-tx
   (column-constraint-operations tx-data table-name
                                 (row-constraint-plan db table-name))
   (or *statement-catalog-basis* (catalog-basis/capture db))))

(defn- rewrite-insert-entity-ids
  [operations resolve-id]
  (letfn [(resolve-row [row]
            (reduce-kv (fn [row attr value]
                         (if-let [eid (resolve-id attr value)]
                           (assoc row attr eid)
                           row))
                       row row))]
    (mapv (fn [operation]
            (cond
              (map? operation)
              (resolve-row operation)

              (and (vector? operation)
                   (#{:db/add :db/retract} (first operation)))
              (let [[_ eid attr value] operation
                    entity-id (resolve-id :db/id eid)
                    reference-id (resolve-id attr value)]
                (cond-> operation
                  entity-id (assoc 1 entity-id)
                  reference-id (assoc 3 reference-id)))

              (and (vector? operation)
                   (= :db.fn/call (first operation))
                   (:datahike.pg/insert-unique-check (meta (second operation))))
              (update operation 2 #(mapv resolve-row %))

              :else operation))
          operations)))

(defn- replay-insert-ids
  "Resolve references to rows from earlier SQL statements using the
   writer's tempid assignments. Build the uniqueness and constraint checks
   after resolution so they inspect the same values as the row writes."
  [db eid->tempid constraint-plan operations build-operations fresh?]
  (when (and (seq eid->tempid)
             ;; Fresh rows only carry provisional IDs as native refs.
             ;; Materialized upserts can also write to a provisional row.
             (or (not fresh?)
                 (some #(dbu/ref? db (:attr %)) (:columns constraint-plan))))
    (let [bindings (volatile! {})]
      (rewrite-insert-entity-ids
       operations
       (fn [attr eid]
         (when-let [tempid (get eid->tempid eid)]
           (when (or (= :db/id attr) (dbu/ref? db attr))
             (vswap! bindings assoc [attr eid] tempid)))
         nil))
      (when (seq @bindings)
        (let [tempid-by-operand @bindings
              replay (fn [_ tempids]
                       (build-operations
                        (rewrite-insert-entity-ids
                         operations
                         (fn [attr eid]
                           (when-let [tempid (get tempid-by-operand [attr eid])]
                             (or (get tempids tempid)
                                 (throw (errors/pg-error
                                         :serialization-failure
                                         {:detail "writer did not allocate an entity ID for an earlier SQL row"}))))))))]
          [:db.fn/call-with-tempids
           (if fresh? (fresh-insert-fn replay) replay)])))))

(defn- single-insert-candidate-tx-data
  "Project a translated INSERT onto one already materialized candidate.

   Plain INSERTs may carry a leading uniqueness tx-fn plus the outer entity
   maps. ON CONFLICT carries its candidates only as the tx-fn argument. Keep
   the same resolved candidate object in both positions so deferred-call
   identity cannot split during preparation."
  [{:keys [insert-mode tx-data] :as parsed} candidate]
  (case insert-mode
    :on-conflict
    [(assoc (first tx-data) 2 [candidate])]

    :plain
    (conj
     (into []
           (keep (fn [entry]
                   (cond
                     (map? entry) nil
                     (and (vector? entry)
                          (= :db.fn/call (first entry))
                          (vector? (nth entry 2 nil)))
                     (assoc entry 2 [candidate])
                     :else entry)))
           ;; INSERT SELECT produces only entity maps, with no leading
           ;; transaction functions. Traversal here would demand future rows.
           (when-not (or (:insert-source-order parsed) (:insert-source-targets parsed))
             tx-data))
     candidate)

    (throw (ex-info "INSERT plan has no candidate execution mode"
                    {:error :internal-error :sqlstate "XX000"}))))

(defn- materialize-column-default
  "The value an omitted column takes. `eval-expr`, when given, evaluates
   an expression DEFAULT's parsed AST; that is the only kind needing it."
  ([default resolve-value] (materialize-column-default default resolve-value nil nil))
  ([default resolve-value default-ast eval-expr]
   (let [[kind value arg] default]
     (cond
       (nil? default) nil
       (= :expr kind)
       (if (and default-ast eval-expr)
         (eval-expr default-ast)
         (throw (ex-info "expression default reached a path without an evaluator"
                         {:error :unevaluated-expression-default
                          :expression value})))
       :else
       (let [raw (if (= :nextval kind)
                   {:fn :nextval :seq-name arg :generated-default? true}
                   (row-constraints/eval-default kind value))]
         (resolve-value raw))))))

;; Defined with the DDL executors below; the DO-block branch above
;; needs the same validation CREATE FUNCTION applies.
(declare validate-plpgsql-body!)

(defn- generated-column-values
  "Fill every `GENERATED ALWAYS AS (expr) STORED` column of `attrs` by
   evaluating its expression over the row, replacing whatever is there.

   The row is in scope, unlike a DEFAULT's: `row-values` is the same
   evaluator a CHECK constraint gets, so a generated expression may name
   the table's other columns and sees exactly what a CHECK would."
  [attrs constraint-plan schema db]
  (let [gens (:generated-columns constraint-plan)]
    (if (empty? gens)
      attrs
      (let [table (:table constraint-plan)]
        (reduce (fn [acc {:keys [attr generated-ast]}]
                  (if-not generated-ast
                    acc
                    (let [v (first (:values (row-eval/row-values
                                             [generated-ast] acc table schema db)))]
                      (assoc acc attr
                             (when (some? v)
                               (#'stmt/coerce-insert-value v attr schema db))))))
                attrs
                gens)))))

(defn- evaluate-insert-assignment
  "Run a precompiled complete-container expression at its physical-column
   stage, with this execution's parameters and already-projected source cells."
  [plan db resolve-value source-values]
  (let [fetch (fn [index]
                (if (>= (long index) 100000)
                  (nth source-values (- (long index) 100000) nil)
                  (nth params/*bound-params* (dec (long index)) nil)))
        bound-plan (params/substitute-select-plan plan fetch)]
    (when-not params/*row-execute*
      (throw (ex-info "INSERT assignment requires the SQL expression executor"
                      {:sqlstate "XX000"})))
    (resolve-value (ffirst (params/*row-execute* bound-plan db)))))

(defn- materialize-insert-candidate
  "Evaluate one candidate's target columns in physical column order.

   The translated map is only storage; map iteration is never an execution
   order. Omitted non-sequence defaults are materialized here as well, so the
   final constraint/rebase pass sees values rather than expressions.

   `validate?` false leaves the constraint check to the post-trigger pass.
   PostgreSQL runs `ExecBRInsertTriggers` AHEAD of `ExecConstraints`
   (nodeModifyTable.c), precisely so a BEFORE ROW trigger may fix up a
   row that would otherwise fail -- the `IF NEW.b IS NULL THEN NEW.b :=
   … END IF` shape. Validating here fired 23502 before the trigger ran
   at all, so that trigger never got to fix anything. `apply-column-
   constraints` performs the same checks after the triggers, so nothing
   goes unchecked."
  ([candidate constraint-plan db resolve-value]
   (materialize-insert-candidate candidate constraint-plan db resolve-value true))
  ([candidate constraint-plan db resolve-value validate?]
   (materialize-insert-candidate candidate constraint-plan db resolve-value validate? nil))
  ([candidate constraint-plan db resolve-value validate? assignment-context]
   (let [schema (dbi/-schema db)
         eval-expr #(row-eval/default-value % schema db)
         ;; Reject explicit generated values before reserving sequence defaults.
         _ (doseq [{:keys [attr] column :name} (:generated-columns constraint-plan)
                   :when (contains? candidate attr)]
             (throw (ex-info (str "cannot insert a non-DEFAULT value into column \"" column "\"")
                             {:sqlstate "428C9"
                              :error :generated-always
                              :detail (str "Column \"" column "\" is a generated column.")})))
         attrs
         (reduce
          (fn [attrs {:keys [attr default default-ast generated input-type]}]
            (if generated
              attrs
              (let [present? (contains? attrs attr)
                    resolved (if-let [plan (get-in assignment-context [:plans attr])]
                               (evaluate-insert-assignment
                                plan db resolve-value (:source-values assignment-context))
                               (if present?
                                 (resolve-value (get attrs attr))
                                 (materialize-column-default default resolve-value
                                                             default-ast eval-expr)))
                    coerced (when (some? resolved)
                              (stmt/coerce-insert-value resolved attr schema db input-type))]
                (cond-> attrs
                  (or present? default) (assoc attr coerced)))))
          candidate
          (:columns constraint-plan))
         ;; GENERATED ALWAYS AS (expr) STORED, evaluated LAST and over the
         ;; row the other columns just produced -- the expression may name
         ;; any of them, which is the whole point and the thing a DEFAULT
         ;; may not do. PostgreSQL also forbids one generated column from
         ;; reading another, so one pass is enough.
         attrs (generated-column-values attrs constraint-plan schema db)]
     (when validate?
       (row-constraints/validate-pre-arbiter!
        db (:table constraint-plan) attrs constraint-plan
        (row-eval/check-fn db)
        nil))
     attrs)))

(defn- materialize-insert-source-projection
  "Resolve INSERT ... SELECT output expressions in SELECT-list order.

   PostgreSQL's source Result node produces a complete tuple before
   ModifyTable fills target defaults. Keeping this as a distinct phase also
   means a rejected target row prevents every later source effect."
  [candidate source-order db resolve-value]
  (let [schema (dbi/-schema db)]
    (reduce (fn [attrs attr]
              (if (contains? attrs attr)
                (let [resolved (resolve-value (get attrs attr))
                      coerced (when (some? resolved)
                                (#'stmt/coerce-insert-value
                                 resolved attr schema db))]
                  (assoc attrs attr coerced))
                attrs))
            candidate source-order)))

(defn- plain-unique-specs [db table-name constraint-plan]
  (let [table-attrs (into #{} (map :attr) (:columns constraint-plan))
        native
        (into []
              (keep (fn [[attr schema-entry]]
                      (when (and (keyword? attr) (map? schema-entry)
                                 (:db/unique schema-entry))
                        (let [components (when (= :db.type/tuple
                                                  (:db/valueType schema-entry))
                                           (:db/tupleAttrs schema-entry))]
                          (when (if (seq components)
                                  (every? table-attrs components)
                                  (contains? table-attrs attr))
                            {:kind :native
                             :identity [:native attr]
                             :attr attr
                             :attrs (vec (or components [attr]))
                             :columns (mapv name (or components [attr]))
                             ;; The index PostgreSQL names in the error:
                             ;; `<table>_pkey` for a PRIMARY KEY,
                             ;; `<table>_<cols>_key` for a UNIQUE. Without
                             ;; it the formatter fell back to `_pkey` for
                             ;; BOTH, so a plain UNIQUE violation named a
                             ;; primary-key index that does not exist.
                             :constraint
                             (let [cols (mapv name (or components [attr]))]
                               (if (= :db.unique/identity (:db/unique schema-entry))
                                 (str table-name "_pkey")
                                 (str table-name "_" (str/join "_" cols) "_key")))})))))
              (dbi/-schema db))
        catalog
        (into []
              (comp
               (filter #(= table-name (:table %)))
               (map (fn [descriptor]
                      {:kind :catalog
                       :identity [:catalog (:entity descriptor)]
                       :attrs (:attrs descriptor)
                       :columns (mapv :name (:keys descriptor))
                       :constraint (:name descriptor)})))
              (unique-constraints/index-descriptors db))]
    (into native catalog)))

(defn- validate-plain-candidate-unique!
  "Check one plain INSERT candidate without applying it to a speculative DB.

   The final writer-side guard remains authoritative for concurrency. This
   ordered check exists so a duplicate at source row N stops evaluation before
   row N+1's volatile expressions, while avoiding one full `dc/with` per row."
  [db table-name specs lookup seen candidate]
  (reduce
   (fn [seen {:keys [kind identity attr attrs columns constraint]}]
     (let [values (mapv #(get candidate %) attrs)]
       (if (some nil? values)
         seen
         (let [value (if (= 1 (count values)) (first values) values)
               canonical (mapv unique-constraints/canonical-key-value values)
               key [identity canonical]
               existing?
               (case kind
                 :native (first (d/datoms db :avet attr value))
                 :catalog (lookup attrs values))]
           (when (or existing? (contains? seen key))
             (throw (ex-info "unique violation"
                             {:error :unique-violation
                              :table table-name
                              :constraint constraint
                              :columns columns
                              :value value
                              :datahike/collision [identity canonical]})))
           (conj seen key)))))
   seen
   specs))

;; The trigger and function registries are read here but defined with
;; the rest of the routine DDL, further down.
(declare table-triggers all-triggers functions-by-name+arity)
;; Defined with the statement-trigger machinery below; `run-one-trigger`
;; needs it too, now that a ROW-level trigger may declare transition
;; tables.
(declare trigger-transitions)

(defn- row-entity->columns
  "A candidate entity map as `{column value}`, dropping the internal
   keys a trigger has no business seeing.

   EVERY column of the table, not only the ones the entity carries:
   PostgreSQL's NEW is the whole tuple, so `NEW.b := 'x'` works for a
   column the INSERT did not mention. Built from the entity's own keys,
   `NEW.b` was not a variable at all and the body died with
   `new.b is not a known variable` -- which failed the statement, so
   a BEFORE ROW trigger could veto a row but not rewrite one, the case
   the trigger machinery mostly exists for.

   nil for a column the candidate lacks is right rather than lossy:
   defaults are materialised before this runs (see `fire-row-triggers`),
   so a column still absent here is one the row has no value for, and
   `columns->row-entity` drops a nil on the way back rather than writing
   an explicit NULL over it."
  [db table-name entity]
  (let [present (into {}
                      (keep (fn [[k v]]
                              (when (and (keyword? k) (= table-name (namespace k))
                                         (not= "db-row-exists" (name k)))
                                [(name k) v])))
                      entity)]
    (reduce (fn [m {:keys [name]}] (if (contains? m name) m (assoc m name nil)))
            present
            (row-eval/table-columns db (dbi/-schema db) table-name))))

(defn- columns->row-entity
  "The inverse, merged back over the original so `:db/id`, the row
   marker and anything else the writer needs survive.

   The values are coerced to their columns' types on the way in: a
   trigger body computes in plpgsql, where a statement's result arrives
   as TEXT, so `NEW.n := m` after a `SELECT … INTO m` would otherwise
   store the string \"10\" in a bigint column."
  [db table-name entity columns]
  (reduce (fn [e [c v]]
            (let [k (keyword table-name c)]
              (if (nil? v)
                (dissoc e k)
                ;; NOT `(catch Exception _ v)`. Every SQLSTATE this
                ;; coercion exists to raise -- 22P02 bad syntax, 22003
                ;; out of range, 22001 too long, 22008 an impossible
                ;; date -- was swallowed, and the UNCOERCED value
                ;; stored. For a type Datahike carries as a long the
                ;; schema check caught it afterwards with a different
                ;; message; for one it carries as a string (jsonb, bit,
                ;; an array) nothing did, and the row went in. PostgreSQL
                ;; raises at the assignment.
                (assoc e k (#'stmt/coerce-insert-value v k (dbi/-schema db) db)))))
          entity
          columns))

(defn- matching-triggers
  "The triggers of `table-name` for this event, timing and level, in
   name order -- which is the order PostgreSQL fires them in.

   `UPDATE OF a, b` only fires when one of those columns is in the
   statement's target list; `changed` is that list, or nil when the
   event has no column list to compare against."
  [db table-name event timing level changed]
  (filterv (fn [t]
             (and (= level (:level t))
                  (= timing (:timing t))
                  (some #{event} (:events t))
                  (or (nil? (:update-columns t))
                      (nil? changed)
                      (some (:update-columns t) changed))))
           (table-triggers db table-name)))

(defn- trigger-handler!
  "The handler a trigger body runs its statements through, or a clean
   refusal when there is none."
  [table-name]
  (or params/*statement-handler*
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "a trigger on \"" table-name
                             "\" cannot run in this context")}))))

(defn- trigger-ast [db t]
  (let [fn-ent (first (functions-by-name+arity db (:function t) 0))]
    (when-not fn-ent
      (throw (errors/pg-error
              :undefined-function
              {:message (str "function " (:function t) "() does not exist")})))
    (pl-parse/parse-body (:datahike.pg.function/body fn-ent))))

(defn- tg-vars [db t table-name event]
  {"tg_name" (:name t)
   "tg_when" (str/upper-case (name (:timing t)))
   "tg_level" (str/upper-case (name (:level t)))
   "tg_op" (str/upper-case (name event))
   "tg_table_name" (catalog-objects/public-relation-name db table-name)
   ;; `TG_TABLE_SCHEMA` and `TG_RELID` were not bound at all, so a body
   ;; mentioning either died with `column "tg_table_schema" does not
   ;; exist` -- the name fell through to SQL resolution. Everything is
   ;; in `public` here, and TG_RELID is the table's pg_class oid, which
   ;; is what a body passes to `regclass` or joins on.
   "tg_table_schema" "public"
   "tg_relid" (long (or (pgs/storage-table-oid db table-name) 0))
   "tg_nargs" (count (:arguments t))
   "tg_argv" (vec (:arguments t))})

(defn- when-condition-holds?
  "A trigger's `WHEN (…)`, evaluated with NEW and OLD in scope. A
   trigger whose condition is false is not fired at all -- its body
   never runs, so a side effect in it does not happen."
  [handler t new old]
  (if-not (:when t)
    true
    (let [ast (pl-parse/parse-body
               (str "BEGIN IF " (:when t) " THEN RETURN NEW; END IF; RETURN NULL; END"))]
      ;; `(or new old)` made a DELETE's WHEN clause see OLD as NEW.
      (some? (:row (pl-exec/run-trigger handler ast
                                        {:new new :old old
                                         :tg {} :types {}}))))))

(def ^:private routine-depth-limit
  "How deep a chain of routine bodies may nest. PostgreSQL's equivalent
   is `max_stack_depth`, measured in bytes; this is the same guard at a
   level we can see. Shared by DO blocks and by triggers -- a trigger
   body's statements fire the table's triggers again, so a trigger that
   writes to its own table recurses exactly like a recursive function."
  32)

(defn- run-one-trigger
  "Fire `t` for one row. Returns the row the trigger produced -- which
   for a BEFORE ROW trigger is what gets written, and nil to suppress
   it. For AFTER and statement triggers PostgreSQL ignores the return
   value, and so does the caller."
  ([db handler t table-name event new old]
   (run-one-trigger db handler t table-name event new old nil))
  ([db handler t table-name event new old transition-rows]
  ;; The same depth guard a routine body gets. A trigger body's
  ;; statements fire the table's triggers again, so a trigger that
  ;; writes to its own table recurses -- and with no guard here the
  ;; recursion ran until the JVM stack ended and the CONNECTION DIED
  ;; mid-statement. PostgreSQL raises 54001, `stack depth limit
  ;; exceeded`, and keeps the session.
   (binding [params/*routine-depth* (inc params/*routine-depth*)]
     (when (> params/*routine-depth* routine-depth-limit)
       (throw (errors/pg-error
               :stack-depth-exceeded
               {:message "stack depth limit exceeded"
                :hint (str "Increase the configuration parameter "
                           "\"max_stack_depth\" (currently 2048kB), after "
                           "ensuring the platform's stack depth limit is "
                           "adequate.")})))
     (if-not (when-condition-holds? handler t new old)
       {:row new}
       (pl-exec/run-trigger handler (trigger-ast db t)
                            {:new new :old old
                             :tg (tg-vars db t table-name event)
                             :types {}
                             :transitions (when transition-rows
                                            (trigger-transitions
                                             db table-name t transition-rows))})))))

(defn- fire-insert-row [db table-name event handler triggers entry]
  (if-not (map? entry)
    entry
    (loop [[trigger & more] triggers, entity entry]
      (if-not trigger
        entity
        (let [columns (row-entity->columns db table-name entity)
              {:keys [row]} (run-one-trigger db handler trigger table-name event columns nil)]
          ;; Returning NULL suppresses this candidate and stops its triggers.
          (when row
            (recur more (columns->row-entity db table-name entity row))))))))

(defn- fire-row-triggers
  "Run the BEFORE ROW triggers of `table-name` over prepared INSERT
   candidates, in trigger-name order as PostgreSQL does.

   A trigger may rewrite the row -- assigning to `NEW.col` -- or
   suppress it entirely by returning NULL, which is why this returns
   new tx-data rather than validating in place. It runs BEFORE the
   constraint pass, as `ExecBRInsertTriggers` does ahead of
   `ExecConstraints` (nodeModifyTable.c): a trigger is allowed to fix
   up a row that would otherwise fail NOT NULL.

   The body's statements run through the handler of the statement that
   reached here, so they see this transaction."
  [db table-name tx-data event]
  (let [triggers (matching-triggers db table-name event :before :row nil)]
    (if (empty? triggers)
      tx-data
      (let [handler (trigger-handler! table-name)]
        (into [] (keep #(fire-insert-row db table-name event handler triggers %)) tx-data)))))

(defn- transition-relation-sql
  "A transition relation as SQL a CTE can hold: `VALUES (…), (…)` with
   every value cast to its column's type, or a typed empty relation.

   Values are rendered by the dump's literal writer rather than pasted
   in: it is the one place in the tree that already knows how to quote
   every type we store, and it is covered by the dump round-trip suite.
   The casts matter -- a bare VALUES list types its columns from the
   literals, so `'x'` would arrive as unknown and an all-NULL column as
   text."
  [db table-name rows]
  (let [cols (row-eval/table-columns db (dbi/-schema db) table-name)
        schema (dbi/-schema db)
        ;; The declared SQL type when the column carries one (`:pg/type`
        ;; records it where Datahike's valueType is a reduction -- date
        ;; and timestamp are both :db.type/instant), else the valueType's
        ;; own name.
        type-of (fn [{:keys [name]}]
                  (let [attr (keyword table-name name)
                        ent (d/entity db attr)]
                    (or (:pg/type ent)
                        (types/pg-name-for-dh-type
                         (get-in schema [attr :db/valueType])))))]
    {:cols (mapv :name cols)
     :sql
     (if (empty? rows)
       ;; VALUES cannot be empty, and an empty relation still has types.
       (str "SELECT "
            (str/join ", " (for [c cols]
                             (str "NULL::" (type-of c) " AS "
                                  (dump/quote-ident (:name c)))))
            " WHERE false")
       (str "VALUES "
            (str/join ", "
                      (for [row rows]
                        (str "("
                             (str/join ", "
                                       (for [{:keys [name] :as c} cols]
                                         (str (dump/format-value-for-insert
                                               (get row name)
                                               {:spec (get schema (keyword table-name name))})
                                              "::" (type-of c))))
                             ")")))))}))

(defn- trigger-transitions
  "`{name {:cols … :sql …}}` for a trigger's declared OLD/NEW TABLE, or
   nil when it declares none."
  [db table-name t rows]
  (when-let [tts (:transition-tables t)]
    (into {}
          (map (fn [[which tname]]
                 [(str/lower-case tname)
                  (transition-relation-sql
                   db table-name
                   (vec (keep (if (= :old which) :old :new) rows)))]))
          tts)))

(defn- fire-statement-triggers!
  "Statement-level triggers. They see no row -- NEW and OLD are not
   defined for them -- and their return value is ignored. PostgreSQL
   fires them even when the statement matched no rows, which is most of
   what they are for."
  ([db table-name event timing]
   (fire-statement-triggers! db table-name event timing nil nil))
  ([db table-name event timing rows]
   (fire-statement-triggers! db table-name event timing rows nil))
  ([db table-name event timing rows changed-columns]
   ;; Same omission as the AFTER ROW path: a literal nil meant
   ;; `UPDATE OF col` was never compared for a statement trigger either.
   (when-let [triggers (seq (matching-triggers db table-name event timing
                                               :statement changed-columns))]
     (let [handler (trigger-handler! table-name)
           rows (delay (if (fn? rows) (rows) rows))]
       (doseq [t triggers]
         (when (when-condition-holds? handler t nil nil)
           (pl-exec/run-trigger handler (trigger-ast db t)
                                {:tg (tg-vars db t table-name event) :types {}
                                 :transitions (trigger-transitions
                                               db table-name t
                                               (when (:transition-tables t) @rows))})))))
   nil))

(defn- fire-after-row-triggers!
  "AFTER ROW triggers, over the rows the statement actually wrote.
   PostgreSQL ignores what they return; only their effects and their
   errors matter, and an error still aborts the statement.

   `rows` may be a thunk, so a caller that would have to BUILD the row
   maps does not pay for them on a table with no AFTER trigger -- which
   is every table, nearly always. Reading a row's full column list is a
   catalog query now (`row-entity->columns`), and doing it per INSERT
   showed up as one."
  ([db table-name event rows] (fire-after-row-triggers! db table-name event rows nil))
  ([db table-name event rows changed-columns]
   (when-let [triggers (and (or (fn? rows) (seq rows))
                            ;; `UPDATE OF col` was compared only by the
                            ;; BEFORE path: a literal nil here meant the
                            ;; column list was never consulted, so an
                            ;; `AFTER UPDATE OF b` trigger fired on
                            ;; `UPDATE t SET a = a + 10`.
                            (seq (matching-triggers db table-name event
                                                    :after :row changed-columns)))]
     (let [rows (if (fn? rows) (rows) rows)
           handler (trigger-handler! table-name)]
       (doseq [{:keys [new old]} rows
               t triggers]
         ;; A ROW-level trigger may declare transition tables too --
         ;; PostgreSQL allows `REFERENCING NEW TABLE AS nr … FOR EACH
         ;; ROW`, and the relation holds the whole statement's rows, the
         ;; same as for a statement trigger. Only the statement path
         ;; passed `:transitions`, so the DDL was accepted and the first
         ;; INSERT died with `relation "nr" does not exist`.
         (run-one-trigger db handler t table-name event new old
                          (when (:transition-tables t) rows)))))
   nil))

(defn- keep-row-deletes
  "The eids whose BEFORE ROW DELETE triggers did not veto them. A
   trigger returning NULL cancels the delete for that row, which is
   what `RETURN NULL` means for a BEFORE DELETE trigger; `RETURN OLD`
   lets it proceed."
  [db table-name eids old-rows]
  (let [triggers (matching-triggers db table-name :delete :before :row nil)]
    (if (empty? triggers)
      eids
      (let [handler (trigger-handler! table-name)]
        (keep (fn [eid]
                (let [old (get old-rows eid)]
                  (loop [[t & more] triggers]
                    (cond
                      (nil? t) eid
                      ;; NEW is nil for a DELETE. It was bound to OLD, so
                      ;; a body or WHEN clause that branches on NEW read
                      ;; OLD's values where PostgreSQL gives NULL.
                      (nil? (:row (run-one-trigger db handler t table-name
                                                   :delete nil old))) nil
                      :else (recur more)))))
              eids)))))

(defn- update-rows-from-ops
  "Group an UPDATE's tx-data by row: `{eid {:old {col v} :new {col v}
   :base {attr v} :ops [...]}}`. OLD is what is stored, NEW is OLD with
   the statement's assignments applied -- the same reconstruction
   `check-updates-against-row-constraints!` does."
  [db table-name tx-data eids]
  (let [ops-by-eid (reduce (fn [acc op]
                             (if (and (vector? op) (keyword? (first op)))
                               (let [[verb eid attr val] op]
                                 (update acc eid (fnil conj []) [verb attr val]))
                               acc))
                           ;; A row the statement MATCHED but did not
                           ;; change -- `SET i = i` -- emits no operation
                           ;; at all. PostgreSQL still counts it as
                           ;; updated and still fires its triggers, so
                           ;; the rows are driven by the matched eids and
                           ;; the operations only say what changed.
                           (into {} (map (fn [e] [e []])) (filter integer? eids))
                           tx-data)
        cols (fn [m] (into {} (keep (fn [[k v]]
                                      (when (and (keyword? k) (= table-name (namespace k))
                                                 (not= "db-row-exists" (name k)))
                                        [(name k) v])))
                           m))]
    (into {}
          (keep (fn [[eid ops]]
                  (when (integer? eid)
                    (let [base (into {} (map (fn [^datahike.datom.Datom d] [(.-a d) (.-v d)]))
                                     (d/datoms db :eavt eid))
                          post (reduce (fn [m [verb attr val]]
                                         (case verb
                                           :db/add (assoc m attr val)
                                           :db/retract (dissoc m attr)
                                           m))
                                       base ops)]
                      [eid {:old (cols base) :new (cols post) :base base}]))))
          ops-by-eid)))

(defn- ops-for-row
  "The tx-data that turns `base` into `row`, as PostgreSQL's UPDATE
   would: an assignment per changed column, a retract for one the
   trigger cleared."
  [db table-name eid base row]
  (let [want (into {} (keep (fn [[c v]]
                              (when (some? v)
                                [(keyword table-name c)
                                 ;; See coerce-trigger-row: the verdict
                                 ;; is the point of the call.
                                 (#'stmt/coerce-insert-value
                                  v (keyword table-name c) (dbi/-schema db) db)])))
                   row)
        table-attr? (fn [a] (and (keyword? a) (= table-name (namespace a))
                                 (not= "db-row-exists" (name a))))]
    (into (vec (keep (fn [[a v]]
                       (when (and (table-attr? a) (not= v (get base a)))
                         [:db/add eid a v]))
                     want))
          (keep (fn [[a v]]
                  (when (and (table-attr? a) (not (contains? want a)))
                    [:db/retract eid a v])))
          base)))

(defn- coerce-row-columns
  "A trigger's returned `{column value}` read back in the columns' own
   types.

   plpgsql computes over what a statement produced, which is TEXT, so a
   body that assigns `NEW.f1 := NEW.f1 * 10` hands back a string. The
   INSERT path round-trips the row through `columns->row-entity` between
   triggers and coerces there; the UPDATE path passed the raw map to the
   next trigger, which then did arithmetic on a string --
   `class java.lang.String cannot be cast to class java.lang.Number`,
   with no SQLSTATE, on the SECOND of two BEFORE UPDATE triggers.
   `triggers.sql` does exactly this."
  [db table-name row]
  (let [schema (dbi/-schema db)]
    (reduce-kv (fn [m c v]
                 (let [attr (keyword table-name c)]
                   (assoc m c (if (or (nil? v) (not (contains? schema attr)))
                                v
                                (#'stmt/coerce-insert-value v attr schema db)))))
               {}
               row)))

(defn- apply-before-row-updates
  "Run BEFORE ROW UPDATE triggers. Return [tx-data after-rows updated-eids].
   UPDATE counts and RETURNING use the rows that survived the triggers,
   including rows whose values stayed the same."
  [db table-name tx-data changed-columns eids]
  (let [by-eid (update-rows-from-ops db table-name tx-data eids)
        triggers (matching-triggers db table-name :update :before :row changed-columns)]
    (if (or (empty? triggers) (empty? by-eid))
      [tx-data (mapv (fn [[_ r]] (select-keys r [:old :new])) by-eid) eids]
      (let [handler (trigger-handler! table-name)
            outcomes (into {}
                           (map (fn [[eid {:keys [old new base]}]]
                                  [eid (loop [[t & more] triggers, row new]
                                         (if (nil? t)
                                           {:row row :base base :old old}
                                           (let [{r :row} (run-one-trigger
                                                           db handler t table-name
                                                           :update row old)]
                                             (if (nil? r)
                                               {:row nil :base base :old old}
                                               (recur more (coerce-row-columns
                                                            db table-name r))))))]))
                           by-eid)
            touched (set (keys by-eid))
            ;; Ops for a row a trigger touched are rebuilt; anything not
            ;; addressed to one of those rows passes through.
            kept (filterv (fn [op]
                            (not (and (vector? op) (keyword? (first op))
                                      (contains? touched (second op)))))
                          tx-data)]
        [(into kept
               (mapcat (fn [[eid {:keys [row base]}]]
                         (when row (ops-for-row db table-name eid base row))))
               outcomes)
         (into [] (keep (fn [[_ {:keys [row old]}]]
                          (when row {:old old :new row})))
               outcomes)
         (let [vetoed (into #{} (keep (fn [[eid outcome]] (when (nil? (:row outcome)) eid)))
                            outcomes)]
           (filterv (complement vetoed) eids))]))))

(defn- entity-columns
  "A stored row as `{column value}`, for OLD."
  [db table-name eid]
  (when-let [m (d/pull db '[*] eid)]
    (into {}
          (keep (fn [[k v]]
                  (when (and (keyword? k) (= table-name (namespace k))
                             (not= "db-row-exists" (name k)))
                    [(name k) v])))
          m)))

(defn- prepare-insert-candidates
  "Resolve and validate INSERT candidates in PostgreSQL source order.

   A failed candidate stops the fold before any later volatile/default marker
   is evaluated. Sequence reservations already issued for earlier candidates
   remain consumed, while row effects remain speculative until the complete
   statement succeeds. Candidate sequence markers and column defaults are
   materialized into returned tx-data, so commit/rebase never reserves a
   sequence value again. Deterministic constraints and ON CONFLICT arbitration
   remain writer-side checks and may be re-evaluated on the commit basis."
  [parsed base-db resolve-value & [lock-target]]
  (let [table-name (:table parsed)
        constraint-plan (row-constraint-plan base-db table-name)
        before-triggers (matching-triggers base-db table-name :insert :before :row nil)
        on-conflict? (= :on-conflict (:insert-mode parsed))
        unique-specs (when (= :plain (:insert-mode parsed))
                       (plain-unique-specs base-db table-name constraint-plan))
        lookup (when (some #(= :catalog (:kind %)) unique-specs)
                 (unique-constraints/conflict-lookup base-db table-name))]
    (loop [candidates (:insert-candidates parsed)
           assignment-plans (:insert-assignment-plans parsed)
           prepared []
           conflict-state nil
           seen-unique #{}]
      (if-let [candidate (first candidates)]
        (let [source-values (when (:insert-source-targets parsed)
                              (mapv resolve-value (::stmt/insert-source-values candidate)))
              candidate (if-let [targets (:insert-source-targets parsed)]
                          (reduce (fn [attrs [target value]]
                                    (if (seq (:dimensions target))
                                      attrs
                                      (assoc attrs (:attr target)
                                             (when-not (= :__null__ value) value))))
                                  (dissoc candidate ::stmt/insert-source-values)
                                  (map vector targets source-values))
                          candidate)
              candidate (cond-> candidate
                          (seq (:insert-source-order parsed))
                          (materialize-insert-source-projection
                           (:insert-source-order parsed) base-db resolve-value))
              candidate (materialize-insert-candidate
                         candidate constraint-plan base-db resolve-value
                         (and (not on-conflict?) (empty? before-triggers))
                         {:plans (or (:insert-shared-assignment-plans parsed)
                                     (first assignment-plans))
                          :source-values source-values})
              ;; BEFORE INSERT ROW fires for the PROPOSED row, before
              ;; arbitration decides whether it inserts or updates
              ;; (ExecInsert runs ExecBRInsertTriggers ahead of the
              ;; speculative insertion). The non-conflict path runs them
              ;; over the prepared tx-data below. Arbitration consumes the
              ;; row after its triggers have rewritten or suppressed it.
              candidate (if (and on-conflict? (seq before-triggers) (map? candidate))
                          (fire-insert-row base-db table-name :insert (trigger-handler! table-name)
                                           before-triggers candidate)
                          candidate)
              next-conflict-state
              (when (and on-conflict? (some? candidate))
                ((:insert-candidate-step parsed)
                 base-db conflict-state candidate
                 (nth (first (:tx-data parsed)) 3 nil)
                 (when lock-target (partial lock-target (nil? conflict-state)))
                 constraint-plan (empty? before-triggers)))
              next-seen-unique (if on-conflict?
                                 seen-unique
                                 (validate-plain-candidate-unique!
                                  base-db table-name unique-specs lookup seen-unique candidate))
              replay-tx-data (when-not on-conflict?
                               (single-insert-candidate-tx-data parsed candidate))]
          (recur (next candidates)
                 (next assignment-plans)
                 (if on-conflict?
                   prepared
                   (into prepared replay-tx-data))
                 ;; A BEFORE trigger that returned NULL suppresses the
                 ;; row, so arbitration never saw it and the state is
                 ;; unchanged.
                 (if (and on-conflict? (nil? candidate))
                   conflict-state
                   next-conflict-state)
                 next-seen-unique))
        (if on-conflict?
          (let [db (or (get-in conflict-state [::stmt/conflict-context :db]) base-db)]
            (doseq [row (:mutated-rows conflict-state)]
              (row-constraints/validate-mutation!
               db table-name row constraint-plan
               (:effective-rows conflict-state)
               (row-eval/check-fn db)
               nil))
            {:tx-data (:tx-data conflict-state)
             :row-refs (:row-refs conflict-state)
             :affected-count (:affected conflict-state)})
          {:tx-data prepared})))))

(defn- restore-prepared-insert-outcome! [parsed prepared]
  (when-let [row-refs (:row-refs parsed)]
    (reset! row-refs (:row-refs prepared)))
  (when-let [affected-count (:affected-count parsed)]
    (reset! affected-count (:affected-count prepared))))

(defn- opaque-materialized-upsert-guard [_]
  [])

(defn- guard-materialized-upsert [tx-data parsed]
  (if (= :on-conflict (:insert-mode parsed))
    (into [[:db.fn/call opaque-materialized-upsert-guard]] tx-data)
    tx-data))

(defn- materialized-insert-base
  "Choose the durable basis on which already-evaluated INSERT operations may
   be applied. Plain INSERT candidates can be checked against the latest DB.
   ON CONFLICT candidates contain an arbitration decision made against
   `candidate-db`; moving that decision forward is sound only when every
   intervening commit was a non-transactional sequence reservation."
  [candidate-db durable-db parsed]
  (let [begin (:max-tx candidate-db)
        current (:max-tx durable-db)
        advanced? (and begin current (> (long current) (long begin)))]
    (if (and advanced? (= :on-conflict (:insert-mode parsed)))
      (if (= ::sequence-only
             (ring-write-eas-graced (db-ring-key durable-db) begin current))
        durable-db
        (throw (ex-info "could not serialize access due to concurrent update"
                        {:error :serialization-failure
                         :detail (str "INSERT arbitration base=" begin
                                      ", current=" current)})))
      durable-db)))

(defn- execute-insert [conn parsed reserve-value call-seen
                       & {:keys [tx-wrap] :or {tx-wrap identity}}]
  (try
    (let [table-name (:table parsed)
          _ (fire-statement-triggers! (d/db conn) table-name :insert :before)
          candidate-db (d/db conn)
          ;; Retain a proof across large batches. The ring can evict the
          ;; beginning before the final arbitration check. Advance the
          ;; watermark only over a fully witnessed sequence-only chain.
          verified (volatile! candidate-db)
          reserve (if (= :on-conflict (:insert-mode parsed))
                    (let [interval (max 1 (quot recent-commit-ring-size 2))
                          remaining (volatile! interval)]
                      (fn [reference]
                        (let [value (reserve-value reference)]
                          (when (zero? (vswap! remaining dec))
                            (vreset! remaining interval)
                            (let [now (d/db conn)]
                              (when (= ::sequence-only
                                       (ring-write-eas-graced (db-ring-key now)
                                                              (:max-tx @verified) (:max-tx now)))
                                (vreset! verified now))))
                          value)))
                    reserve-value)
          resolve-candidate #(params/resolve-nextvals! % reserve nil call-seen)
          prepared (prepare-insert-candidates parsed candidate-db resolve-candidate)
          ;; Existing sequences reserve outside the SQL transaction. Their
          ;; nextval writes can therefore advance the connection while the
          ;; candidate fold is running. Re-evaluate the already-materialized
          ;; row operations on the resulting durable basis; this never runs a
          ;; volatile/default expression again.
          db (materialized-insert-base @verified (d/db conn) parsed)
          ;; ON CONFLICT has already fired BEFORE INSERT row triggers on
          ;; every proposed row, ahead of arbitration.
          fired (if (= :on-conflict (:insert-mode parsed))
                  (:tx-data prepared)
                  (fire-row-triggers db table-name (:tx-data prepared) :insert))
          parsed (note-suppressed parsed (:tx-data prepared) fired)
          tx-data (-> fired
                      (apply-column-constraints table-name db)
                      (guard-materialized-upsert parsed)
                      tx-wrap)
          returning (:returning parsed)
          speculative? (or returning (= :on-conflict (:insert-mode parsed)))
          ;; RETURNING can itself fail (for example, a scalar subquery can
          ;; produce two rows). Evaluate it against a speculative post-write
          ;; db before committing so the statement remains atomic.
          tx-report (if speculative? (dc/with db tx-data) (transact-recorded! conn tx-data))
          _ (when speculative?
              (unique-constraints/validate-report! tx-report))
          _ (restore-prepared-insert-outcome! parsed prepared)]
      (if-let [returning (:returning parsed)]
        ;; RETURNING: resolve row refs in VALUES order — either from
        ;; :row-refs atom (ON CONFLICT) or :db/id tempids on entity maps.
        (let [tempids (:tempids tx-report)
              row-db (:db-after tx-report)
              schema (dbi/-schema row-db)
              ns-prefix (str table-name "/")
              has-row? (fn [eid]
                         (some (fn [^datahike.datom.Datom d]
                                 (let [a (.-a d)]
                                   (and (keyword? a)
                                        (.startsWith (str (namespace a) "/") ns-prefix))))
                               (d/datoms row-db :eavt eid)))
              ordered-refs (if-let [refs (:row-refs parsed)]
                             @refs
                             (keep #(when (and (map? %) (string? (:db/id %)))
                                      (:db/id %))
                                   (:tx-data parsed)))
              ordered-eids (vec (keep (fn [ref]
                                        (cond
                                          (integer? ref) ref
                                          (string? ref) (get tempids ref)
                                          :else nil))
                                      ordered-refs))
              data-eids (if (seq ordered-eids)
                          (filterv has-row? ordered-eids)
                          (filterv has-row? (vals tempids)))
              result (build-returning-result returning row-db db data-eids table-name
                                             (:alias parsed) schema :insert)]
          (transact-speculative-report! conn db tx-report)
          ;; AFTER triggers fire for a RETURNING insert too. They lived
          ;; only in the else branch, so `INSERT ... RETURNING` ran none
          ;; of them -- while `UPDATE ... RETURNING` and `DELETE ...
          ;; RETURNING` did, so this was INSERT alone.
          (let [after-rows (fn [] (mapv (fn [e] {:new (row-entity->columns
                                                       (d/db conn) table-name e)})
                                        data-eids))]
            (fire-after-row-triggers! (d/db conn) table-name :insert after-rows)
            (fire-statement-triggers! (d/db conn) table-name :insert :after
                                      after-rows))
          result)
        (do
          (when speculative?
            (transact-speculative-report! conn db tx-report))
          ;; Writer checks can put the row maps inside a transaction function.
          (let [after-rows (fn [] (mapv (fn [e] {:new (row-entity->columns
                                                       db table-name e)})
                                        (filter map? fired)))]
            (fire-after-row-triggers! (d/db conn) table-name :insert after-rows)
            (fire-statement-triggers! (d/db conn) table-name :insert :after
                                      after-rows)
            (empty-result (str "INSERT 0 " (insert-affected-count parsed)))))))
    (catch Exception e
      (classified-error "INSERT error: " e))))

(defn- exclude-inherited-rows!
  "`ONLY t` in an UPDATE or a DELETE reads and writes t WITHOUT the
   tables that inherit from it.

   A child's row carries every ancestor's row marker as well as its
   own, which is how the parent sees it, so excluding the children's
   markers is exactly ONLY. Without this the word parsed and then did
   nothing: `DELETE FROM ONLY parent` deleted the child's rows too."
  [ctx db evar table only-tables]
  (when (contains? (or only-tables params/*only-tables*)
                   (str/lower-case (str table)))
    (doseq [child (sql-ctx/inheritance-descendants db table)]
      (swap! (:where-clauses ctx) conj
             (list 'not [evar (pgs/row-marker-attr child) true])))))

(defn- ensure-evar-anchor!
  "Restrict DML row matching to physical members of the target relation.
   Column predicates alone neither enumerate sparse native rows nor prove
   marker membership for SQL-created tables."
  [ctx evar table]
  (when-let [membership (sql-ctx/relation-membership-clause ctx table evar)]
    (when-not (some #{membership} @(:where-clauses ctx))
      (swap! (:where-clauses ctx) #(into [membership] %)))))

(def ^:private update-row-match-cache
  "Row-matching query cache for UPDATE/DELETE: [(identity parsed)
   (identity schema)] → {:q datalog :in-params [...] :in-args-raw [...]}.
   ParamRefs stay unresolved in :in-args-raw; values substitute per call."
  (pg-cache/bounded-cache 512))

(defmacro ^:private with-cte-namespaces
  "Re-establish the CTE name→namespace mapping while `body` runs.

   UPDATE and DELETE keep their WHERE clause as a JSqlParser AST and
   re-translate it at EXECUTE time, outside the dynamic scope parse-sql
   established. Without the rebind, a CTE reference in that WHERE — or
   in a subquery under it — resolves to a base table of the same name.
   That is how `WITH t AS (SELECT 99 AS id) DELETE FROM t WHERE id IN
   (SELECT id FROM t)` deleted every row of the real table."
  [parsed & body]
  `(binding [sql-ctx/*relation-namespaces* (or (:cte-namespaces ~parsed) {})]
     ~@body))

(defn- match-plain-delete-rows
  "Match target rows for a DELETE against `db`. The result contains the
   real entity IDs, including rows from the speculative transaction.

   When `parsed` carries an `:enriched-db` (CTEs were materialised at
   parse-sql time), the WHERE-clause query runs against it and the
   ctx sees its extended schema so virtual `:<cte>/<col>` attrs
   resolve. Returned eids are still real entity-ids in the live db
   because the speculative overlay never reassigns ids for existing
   entities."
  [db schema parsed]
  (let [{:keys [table alias where-expr enriched-db]} parsed
        query-db (or enriched-db db)
        ;; Row-matching query cached per (parsed, schema) — see
        ;; update-row-match-cache / build-update-tx-for-bindings.
        shape-key (when (and (nil? enriched-db)
                             (not (:execution-materialization? parsed)))
                    [(pg-cache/identity-key parsed)
                     (pg-cache/identity-key schema)
                     ;; `ONLY` is stripped from the SQL before the parser
                     ;; sees it, so two statements that differ only by it
                     ;; produce the same `parsed` -- and would share this
                     ;; cached row-matching plan. It belongs in the key.
                     (:only-tables parsed)])
        cached (when shape-key
                 (.get ^java.util.Map update-row-match-cache shape-key))
        {:keys [q in-args-raw]}
        (or cached
            (let [query-schema (or (:schema enriched-db) schema)
                  ;; Build alias map: {alias → table, table → table}
                  default-key (or alias table)
                  table-aliases (cond-> {default-key table}
                                  (nil? (:logical-target parsed)) (assoc table table))
                  ctx (#'sql-ctx/make-ctx query-schema table-aliases default-key
                                          {:db query-db
                                           :parse-sql sql/parse-sql
                                           :hints (pgs/schema-hints query-db)
                                           :only-aliases
                                           (when (contains? (or (:only-tables parsed) params/*only-tables*)
                                                            (str/lower-case (str table)))
                                             #{default-key})})
                  _ (when where-expr
                      ;; Top-level DELETE WHERE = conjunctive context: enables the
                      ;; data-pattern fast paths. Params stay as ?pN vars (values
                      ;; via :in) so the row-matching plan is one-per-shape — see
                      ;; build-update-tx-for-bindings.
                      (binding [expr/*conjunctive-where* true]
                        (let [preds (#'expr/translate-predicate ctx where-expr)]
                          (swap! (:where-clauses ctx) into preds))))
                  evar (#'sql-ctx/entity-var! ctx default-key)
                  _ (ensure-evar-anchor! ctx evar table)
                  _ (exclude-inherited-rows! ctx (or enriched-db db) evar table
                                             (:only-tables parsed))
                  ;; ?pN param plumbing (mirrors build-update-tx-for-bindings):
                  ;; the WHERE keeps params as vars, so supply the bound values as
                  ;; :in args and run with the plan-stable fold disabled.
                  in-params @(:in-params ctx)
                  v {:q (cond-> {:find [evar] :where (vec @(:where-clauses ctx))}
                          (seq in-params) (assoc :in (into ['$] in-params)))
                     :in-args-raw @(:in-args ctx)}]
              (when shape-key
                (.put ^java.util.Map update-row-match-cache shape-key v))
              v))
        in-args (if-let [bound *cached-bound*]
                  (params/substitute-params in-args-raw
                                            (fn [idx] (nth bound idx)))
                  in-args-raw)
        q (params/cancellable-query q)
        eids (mapv first
                   (if (seq in-args)
                     (run-param-query q #(apply d/q q query-db in-args))
                     (run-param-query q #(d/q q query-db))))]
    {:eids eids}))

(declare joined-write-rows)

(defn- match-delete-rows [ctx db schema parsed]
  (if (:from-sql parsed)
    (joined-write-rows ctx db schema parsed)
    (match-plain-delete-rows db schema parsed)))

(defn- physical-row-owner [db table branches eid]
  (if branches
    (or (:table (inheritance/row-branch branches (d/entity db eid)))
        (throw (ex-info "Missing physical row owner" {:table table :eid eid})))
    table))

(defn- physical-row-groups [db table eids]
  (if-let [branches (inheritance/scan-branches db table)]
    (sort-by key (group-by #(physical-row-owner db table branches %) eids))
    [[table eids]]))

(defn- lock-physical-rows! [db table session-id tx-state eids]
  (doseq [[owner rows] (physical-row-groups db table eids)]
    (lock-rows-blocking! session-id tx-state [(db-ring-key db) owner] rows row-lock-timeout-ms)))

(defn- private-snapshot-row? [{:keys [transaction-snapshot eid->tempid]} eid]
  (and transaction-snapshot (contains? eid->tempid eid)
       (empty? (dbi/datoms transaction-snapshot :eavt [eid]))))

(defn- row-lock-key-attrs [db table]
  (schema-cached db [::row-lock-key-attrs table]
                 #(into #{} (mapcat :attrs)
                        (plain-unique-specs db table (row-constraint-plan db table)))))

(defn- changed-key? [basis db writes key-attrs eid]
  ;; FOR KEY SHARE permits a concurrent non-key update. Comparing the
  ;; assertion's transaction as well as its value catches a key changed
  ;; away and back over successive commits. Probe only the demanded row.
  (or (contains? writes [eid ::all])
      (some (fn [attr]
              (when (contains? writes [eid attr])
                (let [versions (fn [view]
                                 (mapv (juxt :v :tx) (dbi/datoms view :eavt [eid attr])))]
                  (not= (versions basis) (versions db)))))
            key-attrs)))

(defn- stale-row! []
  (throw (ex-info "could not serialize access due to concurrent update"
                  {:error :serialization-failure})))

(defn- row-version-check
  "After locking candidate EIDs, return the latest DB if a conflicting row
   version exists. LockRows and ModifyTable use the same conflict window.
   Reuse its membership predicate as LockRows demands successive tuples."
  [conn basis begin key-attrs]
  (let [cache (volatile! nil)]
    (fn [eids]
      (let [current (d/db conn)
            end (:max-tx current)]
        (when (> (long end) (long begin))
          (let [[prior predicate] @cache
                changed? (if (= prior end)
                           predicate
                           (let [writes (ring-write-eas-graced (db-ring-key current) begin end)
                                 check (cond
                                         (= ::gap writes) (stale-row!)
                                         (not (set? writes)) #{}
                                         key-attrs (partial changed-key? basis current writes @key-attrs)
                                         :else (into #{} (map first) writes))]
                             (vreset! cache [end check])
                             check))]
            (when (some changed? eids) current)))))))

(defn- lock-selected-rows [db {:keys [conn tx-state session-state]} {:keys [mode wait table]} recheck rows]
  (let [session-id (:session-id @tx-state)
        branches (inheritance/scan-branches db table)
        key-attrs (when (= :key-share mode)
                    (delay (into #{} (mapcat #(row-lock-key-attrs db %))
                                 (if branches (map :table branches) [table]))))
        fixed? (transaction-snapshot? tx-state session-state)
        begin (if fixed?
                (:begin-max-tx @tx-state)
                (or (::read-view/basis-tx (meta db))
                    (when (identical? db (:speculative-db @tx-state)) (:begin-max-tx @tx-state))
                    (:max-tx db)))
        base-eid (or (::read-view/base-eid (meta db))
                     (when (identical? db (:speculative-db @tx-state))
                       (::read-view/base-eid (meta (:tx-buffer @tx-state)))))
        changed-db (when (and (nil? (:origin-db db))
                              (or (not fixed?) (:transaction-snapshot @tx-state)))
                     (row-version-check conn (or (:transaction-snapshot @tx-state) db)
                                        begin key-attrs))
        db-key (db-ring-key db)]
    ;; Consume one tuple per request from Limit. Clojure's chunked map/keep
    ;; can acquire locks on rows past the last one requested by the caller.
    (letfn [(step [rows]
              (lazy-seq
               (loop [rows (seq rows)]
                 (when rows
                   (let [row (vec (first rows))
                         eid (peek row)
                         owner [db-key (physical-row-owner db table branches eid)]]
                     (cond
                       (or (and base-eid (> (long eid) (long base-eid)))
                           (private-snapshot-row? @tx-state eid))
                       (cons (pop row) (step (rest rows)))

                       (= :acquired (acquire-lock! session-id owner eid))
                       (do (swap! tx-state update :owned-locks (fnil conj #{}) [owner eid])
                           (if-let [row (if-let [current (when changed-db (changed-db [eid]))]
                                          (if fixed? (stale-row!) (recheck current eid))
                                          row)]
                             (cons (pop (vec row)) (step (rest rows)))
                             (recur (next rows))))
                       (= wait :skip) (recur (next rows))
                       :else (throw (ex-info "lock not available"
                                             {:error :lock-not-available :table table}))))))))]
      (step rows))))

(defn- fire-physical-after-triggers! [db op groups columns]
  (doseq [[owner rows] groups]
    (fire-after-row-triggers! db owner op rows columns)))

(defn- prepare-delete-effects
  "Run BEFORE triggers and resolve foreign-key effects in each physical table."
  [db table eids current-db]
  (fire-statement-triggers! db table :delete :before)
  (let [kept (mapv (fn [[owner ids]]
                     (let [old-rows (into {} (map (fn [eid] [eid (entity-columns db owner eid)])) ids)
                           ids (vec (keep-row-deletes db owner ids old-rows))]
                       {:table owner :eids ids
                        :after-rows (mapv (fn [eid] {:old (get old-rows eid)}) ids)}))
                   (physical-row-groups db table eids))
        effects (mapv (fn [{:keys [table eids]}]
                        (collect-fk-delete-effects! (current-db) table eids))
                      kept)
        keep-set (into #{} (mapcat :eids) kept)]
    {:eids (filterv keep-set eids)
     :deleted-eids (into #{} (mapcat :deleted-eids) effects)
     :set-null-actions (into [] (comp (mapcat :set-null-actions) (distinct)) effects)
     :after-groups (mapv (juxt :table :after-rows) kept)
     :after-rows (into [] (mapcat :after-rows) kept)}))

(defn- execute-delete [ctx conn parsed schema & {:keys [tx-wrap] :or {tx-wrap identity}}]
  (try
    (let [{:keys [table]} parsed
          db (d/db conn)
          matched (with-cte-namespaces parsed (match-delete-rows ctx db schema parsed))
          {:keys [eids deleted-eids after-groups after-rows]} (prepare-delete-effects db table (:eids matched) (constantly db))
          returning-result (when-let [returning (:returning parsed)]
                             (build-returning-result returning db db eids table
                                                     (:alias parsed) schema :delete matched))
          tx-data (tx-wrap (mapv (fn [eid] [:db/retractEntity eid]) deleted-eids))]
      (when (seq tx-data)
        (transact-recorded! conn tx-data))
      (fire-physical-after-triggers! db :delete after-groups nil)
      (fire-statement-triggers! db table :delete :after after-rows)
      (or returning-result (empty-result (str "DELETE " (count eids)))))
    (catch Exception e
      (classified-error "DELETE error: " e))))

(defn- assignment-op
  "The datom operation storing `v` (SQL NULL as nil) in `attr` of row
   `eid`, after the column's assignment cast: SET col = NULL retracts
   the attribute when the row has a resolved entity ID and a stored value.
   `db` lets coerce-insert-value read :pg/type, which the
   schema map does not carry -- without it jsonb went in uncanonicalized."
  [eid entity-map attr v schema db]
  (let [val (when (some? v) (#'stmt/coerce-insert-value v attr schema db))
        old-val (get entity-map attr)]
    (if (nil? val)
      (when (integer? eid)
        ;; Even SET col = NULL on an already-null column updates the SQL row
        ;; version. Datahike's attribute retraction emits no datom in that
        ;; case, while the submitted operation records the row in our ring.
        (cond-> [:db/retract eid attr] (some? old-val) (conj old-val)))
      [:db/add eid attr val])))

(declare select-rows resolve-param-refs temp-table-prefix)

(defn- expression-user-type
  "`[:enum name]` / `[:domain name]` for an expression whose type is a
   user type: a column declared with one, or a cast to one. Such a
   column is stored as the enum's text or the domain's base type, so its
   OID alone cannot tell them apart."
  [db attr-of ^net.sf.jsqlparser.expression.Expression expr]
  (cond
    (instance? Column expr)
    (some-> (attr-of (params/unquote-ident (.getColumnName ^Column expr)))
            (as-> a (params/user-type-of-attr db a)))

    (instance? net.sf.jsqlparser.expression.CastExpression expr)
    (let [n (some-> ^net.sf.jsqlparser.expression.CastExpression expr
                    .getColDataType .getDataType str
                    (str/split #"\\.") last params/unquote-ident)]
      (cond
        (some #(= n (:name %)) (pgs/enum-types db)) [:enum n]
        (params/registered-domain-spec db n) [:domain n]))))

(defn- assignment-mismatch
  "The source type's name when this assignment has no cast PostgreSQL
   would make (transformAssignedExpr -> can_coerce_type), else nil.

   An enum takes values of its own declared type. Domain assignments use
   the base type's casts. Enum values use the text carrier for assignments
   into ordinary columns, where casting to string types is allowed."
  [db attr-of expr source target user-type]
  (let [source-object (when (and source (catalog-objects/valid-user-oid? source))
                        (catalog-objects/object-by-address db catalog-objects/pg-type-oid source))
        src-type (if (= :enum (:datahike.pg.object/kind source-object))
                   [:enum (:datahike.pg.object/name source-object)]
                   (expression-user-type db attr-of expr))]
    (cond
      (= :enum (first user-type))
      (when-not (= (second src-type) (second user-type))
        ;; A text-typed source is a real mismatch only when we can see
        ;; that it IS text: a text column or an explicit cast.
        (when (or (not= types/oid-text source)
                  (instance? net.sf.jsqlparser.expression.CastExpression expr)
                  (and (instance? Column expr) (nil? src-type)))
          (or (second src-type) (types/format-type source -1))))

      :else
      (when-not (types/assignment-cast-exists? (if (= :enum (first src-type)) types/oid-text source)
                                               target)
        (or (second src-type) (types/format-type source -1))))))

(defn- joined-write-source-scopes [plan db aliases]
  (let [db (or (:enriched-db plan) db)
        relations (into {} (:relation-sources plan))
        scopes (mapv (fn [alias]
                       (when-not (contains? relations alias)
                         (throw (errors/pg-error :undefined-table {:table alias})))
                       (let [columns (pgs/column-info (dbi/-schema db) (get relations alias) db)]
                         {:alias alias
                          :columns (into [] (comp (remove #(= "db_id" (:name %)))
                                                  (map #(select-keys % [:name :oid]))) columns)}))
                     aliases)]
    (mapv #(assoc %1 :offset %2)
          scopes (reductions + 0 (map (comp count :columns) scopes)))))

(defn- joined-write-plan
  "Plan the target and source tuple used by UPDATE or DELETE through SELECT.
   Project the target identity, any SET values, and source columns needed
   by RETURNING. DEFAULT either supplies a typed expression or carries a
   constant :default-fill.

   SET runs over the command snapshot for each joined match. A target row
   matched several times is modified once, using the selected source tuple."
  [parsed schema db]
  (let [k [::set-plan (pg-cache/identity-key parsed) (pg-cache/identity-key schema)
           params/*analysis-only?*]]
    (or (when-not (:execution-materialization? parsed)
          (.get ^java.util.Map update-row-match-cache k))
        (let [{:keys [table alias logical-target target-schema assignments where-expr from-sql returning from-aliases]} parsed
              target-name (or logical-target table)
              sources (when (seq returning) from-aliases)
              visible (or alias
                          (when (str/starts-with? table temp-table-prefix)
                            (second (re-matches #"[^_]*_(.*)"
                                                (subs table (count temp-table-prefix))))))
              ^String qualifier (or visible table)
              projections (stmt/assignment-projections
                           assignments
                           (fn [{:keys [column]}]
                             (Column. (Table. qualifier) ^String column))
                           schema db {:table table})
              assignments (:assignments projections)
              identities (sequence/identity-columns db table)
              quoted #(str \" (str/replace % "\"" "\"\"") \")
              assignments
              (mapv (fn [{:keys [column attr value-expr] :as a}]
                      (let [attr (or attr (keyword table column))
                            default? (assignment-target/default-expression? value-expr)
                            reference (stmt/identity-update-reference db (get identities attr) column default?)]
                        (if default?
                          (let [[kind value arg] (if reference
                                                   [:nextval nil reference]
                                                   (row-constraints/column-default db (d/entity db attr)))]
                            (cond
                              (= :nextval kind)
                              (assoc a :sql (str "nextval('" (str/replace (or arg value) "'" "''") "')"))
                            ;; An expression default is already SQL, and
                            ;; this path is building SQL: hand it over as
                            ;; the assignment's own expression, the same
                            ;; way `nextval` is. It is then translated and
                            ;; evaluated per row like any other SET
                            ;; expression.
                              (= :expr kind)
                              (assoc a :sql value)
                              :else
                              (assoc a :sql "NULL" :default-fill [kind value])))
                          (assoc a :sql (str value-expr)))))
                    assignments)
              ;; A temp table is stored under a per-session name; the
              ;; statement's own text still says the name it was given.
              ;; A CTE of the target's own name shadows it in the FROM
              ;; list; PostgreSQL resolves an UPDATE's target to the
              ;; table regardless, so name it in a way a CTE cannot be
              ;; named -- schema-qualified.
              from-schema (or target-schema
                              (when (:with-sql parsed)
                                (if (catalog-basis/temp-object-name? table)
                                  "pg_temp"
                                  (or (some->> (catalog-objects/object-by-storage-name db table)
                                               (catalog-objects/object-namespace-oid db)
                                               (catalog-objects/namespace-by-oid db)
                                               :datahike.pg.object/name)
                                      "public"))))
              from-name (str (when from-schema (str (quoted from-schema) "."))
                             (quoted target-name))
              text (str (:with-sql parsed)
                        "SELECT " (quoted (or visible table)) ".db_id"
                        (apply str (map #(str ", (" (:sql %) ")") assignments))
                        (apply str (map #(str ", " (quoted %) ".*") sources))
                        " FROM " from-name (when visible (str " AS " (quoted visible)))
                        (when from-sql (str ", " from-sql))
                        (when where-expr (str " WHERE " where-expr)))
              plan (binding [params/*bound-params* nil
                             params/*declared-param-oids* (:declared-param-oids parsed)
                             params/*assignment-programs* (:programs projections)]
                     (sql/parse-sql text schema db))
              _ (when (= :error (:type plan))
                  (throw (ex-info (str (:message plan))
                                  {:sqlstate (:sqlstate plan) :error-fields (:error-fields plan)})))
              columns (row-eval/table-columns db schema table)
              column-oids (into {} (map (juxt :attr :oid)) columns)
              ;; A column of the TARGET by name -- enough to tell one
              ;; user type from another on the right of SET.
              attr-of (let [by-name (into {} (map (juxt (comp str/lower-case :name) :attr)) columns)]
                        #(get by-name (str/lower-case %)))
              sql-name (fn [attr column]
                         (or (some #(when (= attr (:attr %)) (:name %)) columns) column))

              ;; The assignment cast is chosen from the expression's static
              ;; type (transformAssignedExpr), so a missing one is an error
              ;; however many rows the WHERE keeps. An untyped literal is
              ;; read by the column's input function instead.
              _ (binding [params/*declared-param-oids* (:declared-param-oids parsed)]
                  (doseq [[{:keys [column value-expr default-fill]} source]
                          (map vector assignments (rest (:select-item-oids plan)))
                          :let [attr (keyword (:ns parsed) column)
                                target (get column-oids attr)
                                expr (stmt/unwrap-parens value-expr)
                                user-type (params/user-type-of-attr db attr)
                                mismatch (when-not (or default-fill
                                                       (oid/untyped-literal? expr))
                                           (assignment-mismatch db attr-of expr source
                                                                target user-type))]
                          :when mismatch]
                    (throw (ex-info (str "column \"" (sql-name attr column) "\" is of type "
                                         (or (second user-type) (types/format-type target -1))
                                         " but expression is of type " mismatch)
                                    {:sqlstate "42804"
                                     :hint "You will need to rewrite or cast the expression."}))))
              v {:plan plan :assignments assignments
                 :source-scopes (when (seq sources) (joined-write-source-scopes plan db sources))}]
          ;; A plan enriched against db ROWS (a derived, VALUES or
          ;; function source is materialised into a snapshot) is valid
          ;; only for that db, exactly as the parse cache's own
          ;; cacheable-parse? says. Keeping it would re-run a later
          ;; execution -- in another session, or after a write -- against
          ;; the snapshot this one was translated on.
          (when-not (or (:enriched-db plan)
                        (:execution-materialization? plan))
            (.put ^java.util.Map update-row-match-cache k v))
          v))))

(defn- joined-write-rows
  "Select the target and joined source together. Preserve the selected
   source tuple for RETURNING and keep one match for each target row."
  [ctx db schema parsed]
  (let [;; The SELECT is translated at EXECUTE time, after the
        ;; binding made at parse time has gone, so `ONLY` is restored
        ;; from the parsed map for it.
        {:keys [plan assignments source-scopes]}
        (binding [params/*only-tables* (or (:only-tables parsed)
                                           params/*only-tables*)]
          (joined-write-plan parsed schema db))
        bound *cached-bound*
        plan (if bound (resolve-param-refs plan bound) plan)
        ;; A correlated subquery is translated per row and reads `$n`
        ;; itself; a templated simple query carries its literals only as
        ;; the 1-indexed *cached-bound*.
        {:keys [results]} (binding [params/*bound-params* (or params/*bound-params*
                                                              (some-> bound rest vec))]
                            (select-rows (assoc ctx :db db) plan))
        rows (mapv #(if (sequential? %) (vec %) [%]) results)
        ;; `UPDATE ONLY t` updates t without the tables that inherit
        ;; from it. The row-selection plan is generated SQL that no
        ;; longer contains the word, so the rows are filtered here
        ;; instead: a child's row carries its own row marker as well as
        ;; every ancestor's, and that marker is what identifies it.
        rows (if-let [only (and (contains? (or (:only-tables parsed) #{})
                                           (str/lower-case (or (:logical-target parsed) (:table parsed))))
                                (seq (sql-ctx/inheritance-descendants db (:table parsed))))]
               (let [child-markers (mapv pgs/row-marker-attr only)]
                 (filterv (fn [row]
                            (let [eid (first row)]
                              (or (not (integer? eid))
                                  (not-any? #(some? (get (d/pull db [%] eid) %))
                                            child-markers))))
                          rows))
               rows)
        ;; Each target is modified once. PostgreSQL leaves the selected
        ;; source unspecified when several rows match it.
        rows (if (:from-sql parsed)
               (second (reduce (fn [[seen out] row]
                                 (if (contains? seen (first row))
                                   [seen out]
                                   [(conj seen (first row)) (conj out row)]))
                               [#{} []] rows))
               rows)]
    (cond-> {:rows rows :assignments assignments :eids (mapv first rows)}
      (seq source-scopes)
      (assoc :source-scopes source-scopes
             :source-values (into {} (map (fn [row]
                                            [(first row) (subvec row (inc (count assignments)))])
                                          rows))))))

(defn- build-update-tx-from-plan [ctx db schema parsed]
  (let [{:keys [ns]} parsed
        {:keys [rows assignments] :as matched} (joined-write-rows ctx db schema parsed)
        branches (inheritance/scan-branches db (:table parsed))
        ;; GENERATED ALWAYS AS (expr) STORED. Two obligations, and the
        ;; UPDATE path is the only place with both the row as it was and
        ;; the values replacing it.
        gen-plan (row-constraint-plan db (:table parsed))
        gen-cols (:generated-columns gen-plan)
        gen-names (into #{} (map :name) gen-cols)
        ;; Assigning to one is refused -- 428C9, the same code INSERT
        ;; uses -- EXCEPT `SET c = DEFAULT`, which PostgreSQL accepts and
        ;; which arrives here as a :default-fill.
        _ (when (seq gen-names)
            (doseq [{:keys [column default-fill]} assignments]
              (when (and (contains? gen-names column) (not default-fill))
                (throw (ex-info (str "column \"" column "\" can only be updated to DEFAULT")
                                {:sqlstate "428C9"
                                 :error :generated-always
                                 :detail (str "Column \"" column
                                              "\" is a generated column.")})))))
        tx-data (into []
                      (mapcat
                       (fn [[eid & values]]
                         (let [branch (when (seq branches)
                                        (inheritance/row-branch branches (d/entity db eid)))
                               owner (or (:table branch) (:table parsed))
                               gen-cols (if (= owner (:table parsed))
                                          gen-cols
                                          (:generated-columns (row-constraint-plan db owner)))
                               entity-map (into {} (map (fn [^datahike.datom.Datom d]
                                                          [(.-a d) (.-v d)]))
                                                (d/datoms db :eavt eid))
                               assigned
                               (keep (fn [[{:keys [column default-fill]} v]]
                                       (let [attr (keyword ns column)]
                                         (assignment-op eid entity-map (get (:attrs branch) attr attr)
                                                        (if default-fill
                                                          (apply row-constraints/eval-default default-fill)
                                                          (when-not (= :__null__ v) v))
                                                        schema db)))
                                     (map vector assignments values))]
                           (if (empty? gen-cols)
                             assigned
                             ;; Recompute over the row AS IT WILL BE: the
                             ;; expression names other columns, so an
                             ;; UPDATE of one of them changes it even
                             ;; though the statement never mentioned it.
                             ;; Omitting this left the old value in place,
                             ;; which is a stale answer rather than a
                             ;; missing feature.
                             (let [after (reduce (fn [m op]
                                                   (cond
                                                     (not (vector? op)) m
                                                     (= :db/add (first op))
                                                     (assoc m (nth op 2) (nth op 3))
                                                     ;; `SET col = NULL` RETRACTS, and
                                                     ;; ignoring that left the OLD value
                                                     ;; in scope: the expression then
                                                     ;; recomputed from it, so
                                                     ;; `SET a = NULL` kept b at its
                                                     ;; previous number instead of
                                                     ;; going NULL with it.
                                                     (= :db/retract (first op))
                                                     (dissoc m (nth op 2))
                                                     :else m))
                                                 entity-map assigned)
                                   row-after (into {} (keep (fn [[a v]]
                                                              (when (keyword? a) [a v])))
                                                   after)]
                               (into (vec assigned)
                                     (keep (fn [{:keys [attr generated-ast]}]
                                             (when generated-ast
                                               (let [v (first (:values
                                                               (row-eval/row-values
                                                                [generated-ast] row-after
                                                                owner schema db)))]
                                                 (assignment-op eid entity-map attr
                                                                (when (some? v)
                                                                  (#'stmt/coerce-insert-value
                                                                   v attr schema db))
                                                                schema db))))
                                           gen-cols)))))))
                      rows)]
    (assoc (dissoc matched :rows :assignments) :tx-data tx-data)))

(defn- build-update-tx
  "Build entity IDs and tx-data for an UPDATE against `db`.
   Returns {:eids [...] :tx-data [...]} using real entity IDs — callers
   that need speculative tempid remapping should pass an `eid->tempid` map
   and remap the tx-data afterward.

   Every UPDATE -- plain, with FROM, with a WITH clause -- is one query
   over the target, so this is `build-update-tx-from-plan` under the name
   the callers use."
  [ctx db schema parsed]
  (build-update-tx-from-plan ctx db schema parsed))

(defn- check-update-identity-collisions!
  "Pre-flight check: before running tx-data from build-update-tx, scan
   every `[:db/add eid a v]` whose attribute is `:db.unique/identity`.
   If any of those values already exist on a DIFFERENT entity, raise
   23505 — matching PG's `UPDATE t SET id=N WHERE ...` semantics when
   another row already has id=N.

   Without this, Datahike's writer silently mutates the identity value
   (identity is an upsert key, not a hard constraint), so the SQL
   client loses the 23505 signal their ORM branches on.

   Also catches intra-statement self-collisions (UPDATE t SET id = 5
   against two rows where both get id=5) via a per-tx `seen` set
   keyed by [attr val]."
  [db schema tx-data]
  (let [seen (volatile! {})]
    (doseq [op tx-data
            :when (and (vector? op) (= :db/add (first op)))
            :let  [[_ eid a v] op
                   schema-entry (get schema a)]
            :when (and (some? v)
                       (map? schema-entry)
                       (= :db.unique/identity (:db/unique schema-entry))
                       (not= :db.type/tuple   (:db/valueType schema-entry)))]
      (when-let [existing (ffirst (d/q '{:find [?e]
                                         :in [$ ?a ?v]
                                         :where [[?e ?a ?v]]}
                                       db a v))]
        (when-not (= existing eid)
          (throw (ex-info "unique violation"
                          {:error      :unique-violation
                           :table      (namespace a)
                           :column     (name a)
                           :constraint (str (namespace a) "_pkey")
                           :value      v
                           :datahike/collision [a v]}))))
      (when (contains? (get @seen a) v)
        (throw (ex-info "unique violation"
                        {:error      :unique-violation
                         :table      (namespace a)
                         :column     (name a)
                         :constraint (str (namespace a) "_pkey")
                         :value      v
                         :datahike/collision [a v]})))
      (vswap! seen update a (fnil conj #{}) v))))

(defn- check-not-null-on-update!
  "For every [:db/add eid attr nil] or [:db/retract eid attr …] op in
   an UPDATE's tx-data, raise 23502 if attr carries :pg/not-null.
   A retract of a non-null attr is equivalent to setting it to NULL,
   which PG rejects."
  [db tx-data]
  (let [not-null-attrs (let [v (schema-cached
                                db [::not-null-attrs]
                                #(into #{}
                                       (map first)
                                       (d/q '{:find [?ident]
                                              :where [[?e :db/ident ?ident]
                                                      [?e :pg/not-null true]]}
                                            db)))]
                         (if (= ::nil v) #{} v))]
    (doseq [op tx-data]
      (when (vector? op)
        (let [[verb _eid attr val] op]
          (when (and (contains? not-null-attrs attr)
                     (or (= verb :db/retract)
                         (and (= verb :db/add) (nil? val))))
            (throw (ex-info "not-null violation"
                            {:error  :not-null-violation
                             :table  (namespace attr)
                             :column (name attr)}))))))))

(defn- check-updates-against-row-constraints!
  "For every eid touched by an UPDATE's tx-data, reconstruct the
   post-state entity map (current row + pending :db/add / :db/retract
   ops) and validate table CHECKs, domains/enums and child-side FKs.
   Validate the full row once the UPDATE's assignments have been applied.

   Called from execute-update against the pre-transact db; the
   speculative change isn't committed yet, so lookups (FK parent
   existence) see only committed data. That's fine — PG does the
   same for non-deferred constraints."
  [db table-name ns tx-data]
  (let [plan (row-constraint-plan db table-name)
        row-checks? (or (seq (:checks plan)) (seq (:domain-enum plan)))
        fks?    (seq (read-fk-constraints db table-name))]
    (when (or row-checks? fks?)
      (let [;; Group ops by eid. Map form (for INSERT-in-UPDATE? rare)
            ;; pass through untouched.
            ops-by-eid (reduce (fn [acc op]
                                 (if (and (vector? op) (keyword? (first op)))
                                   (let [[verb eid attr val] op]
                                     (update acc eid (fnil conj []) [verb attr val]))
                                   acc))
                               {}
                               tx-data)]
        (doseq [[eid ops] ops-by-eid
                :when (integer? eid)
                :let [base (into {} (map (fn [^datahike.datom.Datom d]
                                           [(.-a d) (.-v d)]))
                                 (d/datoms db :eavt eid))
                      post (reduce (fn [m [verb attr val]]
                                     (case verb
                                       :db/add (assoc m attr val)
                                       :db/retract (dissoc m attr)
                                       m))
                                   base ops)]]
          ;; The same CHECK, domain and enum validation INSERT runs.
          (when row-checks?
            (row-constraints/validate-pre-arbiter!
             db table-name post plan (row-eval/check-fn db) nil))
          (when fks?
            (enforce-fk-on-insert! db table-name ns [post])))))))

(defn- mark-row-key-changes [db table ops]
  ;; The committed row can end with its original key after several UPDATEs.
  ;; Capture actual changes after BEFORE triggers, while this statement's old
  ;; row still exists. Operation metadata stays in the SQL buffer and ring.
  (let [attrs (row-lock-key-attrs db table)
        key-op? (fn [op] (and (vector? op) (contains? attrs (nth op 2 nil))))]
    (if (some key-op? ops)
      (mapv (fn [[kind eid attr value :as op]]
              (if (and (key-op? op)
                       (integer? eid)
                       (not= (:v (first (dbi/datoms db :eavt [eid attr])))
                             (when (= :db/add kind) value)))
                (vary-meta op assoc ::changed-lock-key true)
                op))
            ops)
      ops)))

(defn- prepare-update-effects [db schema {:keys [table ns]} tx-data eids]
  (check-update-identity-collisions! db schema tx-data)
  (check-not-null-on-update! db tx-data)
  (let [changed-columns (into #{}
                              (keep (fn [op]
                                      (when (and (vector? op)
                                                 (= :db/add (first op))
                                                 (keyword? (nth op 2 nil)))
                                        (name (nth op 2)))))
                              tx-data)
        groups (physical-row-groups db table eids)
        scoped (if (= [[table eids]] groups)
                 [[table eids tx-data]]
                 (let [ops (group-by second tx-data)]
                   (mapv (fn [[owner rows]] [owner rows (into [] (mapcat ops) rows)]) groups)))]
    (doseq [[owner _ ops] scoped]
      (check-updates-against-row-constraints! db owner (if (= owner table) (or ns owner) owner) ops)
      (enforce-fk-restrict-on-update! db owner ops))
    (fire-statement-triggers! db table :update :before nil changed-columns)
    (let [effects (mapv (fn [[owner ids ops]]
                          (let [[tx-data after-rows eids]
                                (apply-before-row-updates db owner ops changed-columns ids)]
                            {:owner owner :tx-data (mark-row-key-changes db owner tx-data)
                             :after-rows after-rows :eids eids}))
                        scoped)
          kept (into #{} (mapcat :eids) effects)]
      {:tx-data (into [] (mapcat :tx-data) effects)
       :after-rows (into [] (mapcat :after-rows) effects)
       :after-groups (mapv (juxt :owner :after-rows) effects)
       :updated-eids (filterv kept eids)
       :changed-columns changed-columns})))

(defn- execute-update [ctx conn parsed schema & {:keys [tx-wrap] :or {tx-wrap identity}}]
  (try
    (let [{:keys [table]} parsed
          db (d/db conn)
          {:keys [eids tx-data] :as built} (with-cte-namespaces parsed (build-update-tx ctx db schema parsed))
          ;; DEFAULT and SET expressions can reserve a sequence value before
          ;; RETURNING commits the row. The row snapshot is valid across
          ;; sequence-only commits by this or another session.
          current (when (:returning parsed) (d/db conn))
          db (if (and current
                      (> (long (:max-tx current)) (long (:max-tx db)))
                      (= ::sequence-only
                         (ring-write-eas-graced (db-ring-key current) (:max-tx db) (:max-tx current))))
               current
               db)
          {:keys [after-rows after-groups updated-eids changed-columns] submitted :tx-data}
          (prepare-update-effects db schema parsed tx-data eids)
          tx-data (tx-wrap submitted)
          returning (:returning parsed)
          tx-report (when (seq tx-data)
                      (if returning
                        (dc/with db tx-data)
                        (transact-recorded! conn tx-data)))
          _ (when (and returning tx-report)
              (unique-constraints/validate-report! tx-report))]
      (if returning
        ;; RETURNING: read values from db-after
        (let [db-after (if tx-report (:db-after tx-report) db)
              result (build-returning-result returning db-after db updated-eids table (:alias parsed)
                                             (:schema db-after) :update built)]
          (when (seq tx-data) (transact-speculative-report! conn db tx-report submitted))
          (fire-physical-after-triggers! db :update after-groups changed-columns)
          (fire-statement-triggers! db table :update :after after-rows changed-columns)
          result)
        (do (fire-physical-after-triggers! db :update after-groups changed-columns)
            (fire-statement-triggers! db table :update :after after-rows changed-columns)
            ;; A row a BEFORE trigger cancelled was not updated, so it
            ;; is not counted. Every other MATCHED row is, including one
            ;; whose new value equals its old.
            (empty-result (str "UPDATE " (count updated-eids))))))
    (catch Exception e
      (classified-error "UPDATE error: " e))))

;; ============================================================================
;; DDL execution
;; ============================================================================

(defn- ddl-tx-data
  "Collect all tx-data for a DDL CREATE, including inheritance metadata."
  [parsed]
  (let [base-tx (:tx-data parsed)
        ;; One edge per parent: a table may inherit from several, and the
        ;; registry has always been edge-shaped, so the only thing that
        ;; had to change is writing more than one of them.
        inherit-tx (when-let [parents (seq (:inherits parsed))]
                     (let [child (:table-name parsed)]
                       (into [{:db/ident :__inherit__/child
                               :db/valueType :db.type/string
                               :db/cardinality :db.cardinality/one}
                              {:db/ident :__inherit__/parent
                               :db/valueType :db.type/string
                               :db/cardinality :db.cardinality/one}
                              {:db/ident :__inherit__/ordinal
                               :db/valueType :db.type/long
                               :db/cardinality :db.cardinality/one}]
                             (map-indexed (fn [i parent]
                                            {:__inherit__/child child
                                             :__inherit__/parent parent
                                             :__inherit__/ordinal (long i)}))
                             parents)))]
    (into (vec base-tx) inherit-tx)))

(defn- catalog-column-specs
  "Build deterministic column-subaddress rows for registry initialization or
   v1 migration. Inherited columns receive addresses in the child relation
   while retaining their parent's physical storage ident."
  ([db table-objects] (catalog-column-specs db table-objects nil))
  ([db table-objects planned-type-oids]
   (let [tables (pgs/derive-virtual-tables (dbi/-schema db)
                                           (pgs/schema-hints db))
         declared-types
         (merge
          (into {} (d/q '{:find [?ident ?type]
                          :where [[?e :db/ident ?ident]
                                  [?e :pg/type ?type]]} db))
          (into {} (d/q '{:find [?ident ?type]
                          :where [[?e :db/ident ?ident]
                                  [?e :datahike.pg/enum-of ?type]]} db))
          (into {} (d/q '{:find [?ident ?type]
                          :where [[?e :db/ident ?ident]
                                  [?e :datahike.pg/domain-of ?type]]} db)))
         typmods (into {} (d/q '{:find [?ident ?typmod]
                                 :where [[?e :db/ident ?ident]
                                         [?e :pg/typmod ?typmod]]} db))
         oid-by-name (into {} (map (juxt :name :oid)) table-objects)
         parent-by-child
         (when (get (dbi/-schema db) :__inherit__/child)
           (into {}
                 (d/q '{:find [?child ?parent]
                        :where [[?e :__inherit__/child ?child]
                                [?e :__inherit__/parent ?parent]]}
                      db)))
         cache (atom {})]
     (letfn [(effective-columns [table visiting]
               (or (get @cache table)
                   (let [local (mapv #(assoc % :local? true :inherit-count 0)
                                     (get-in tables [table :columns]))
                         parent (get parent-by-child table)
                         inherited
                         (if (and parent (not (contains? visiting table)))
                           (mapv #(assoc % :local? false :inherit-count 1
                                         :inherited-from-table parent)
                                 (effective-columns parent (conj visiting table)))
                           [])
                        ;; A compatible local declaration merges with an
                        ;; inherited column at the inherited position.
                         local-by-name (into {} (map (juxt :name identity)) local)
                         inherited-names (into #{} (map :name) inherited)
                         merged (into
                                 (mapv (fn [column]
                                         (if-let [own (get local-by-name (:name column))]
                                           (assoc own :local? true :inherit-count 1
                                                  :inherited-from-table parent)
                                           column))
                                       inherited)
                                 (remove #(contains? inherited-names (:name %)))
                                 local)]
                     (swap! cache assoc table merged)
                     merged)))]
       (mapv
        (fn [{:keys [name oid]}]
          {:relation-oid oid
           :columns
           (mapv
            (fn [idx column]
              (cond-> {:attnum (inc idx)
                       :name (:name column)
                       :storage-ident (:attr column)
                       :type-oid (if-let [declared (get declared-types (:attr column))]
                                   (pgs/resolve-type-oid db declared planned-type-oids)
                                   (:oid column))
                       :typmod (get typmods (:attr column))
                       :local? (:local? column)
                       :inherit-count (:inherit-count column)}
                (:inherited-from-table column)
                (assoc :inherited-from-address
                       (when-let [parent-oid
                                  (get oid-by-name (:inherited-from-table column))]
                         (catalog-objects/column-address-key
                          parent-oid
                          (inc (.indexOf
                                ^java.util.List
                                (mapv :name
                                      (effective-columns
                                       (:inherited-from-table column) #{}))
                                (:name column))))))))
            (range) (effective-columns name #{}))})
        table-objects)))))

(defn- reconcile-catalog-columns-tx
  "Create missing durable column rows and repair metadata that an older
   catalog version derived without the complete user-type namespace."
  [db {:keys [relation-oid columns]}]
  (mapcat
   (fn [{:keys [attnum type-oid typmod] :as column}]
     (if-let [existing (catalog-objects/column-by-attnum db relation-oid attnum)]
       (let [column-ref [:datahike.pg.column/address-key
                         (:datahike.pg.column/address-key existing)]]
         (cond-> []
           (and (some? type-oid)
                (not= (long type-oid)
                      (:datahike.pg.column/type-oid existing)))
           (conj [:db/add column-ref :datahike.pg.column/type-oid
                  (long type-oid)])

           (and (some? typmod)
                (not= (long typmod)
                      (:datahike.pg.column/typmod existing)))
           (conj [:db/add column-ref :datahike.pg.column/typmod
                  (long typmod)])))
       (catalog-objects/create-columns-tx relation-oid [column])))
   columns))

(defn- catalog-v2-address-migration
  "Plan the v2→v3 registration of every currently supported addressable
   relation/type. Legacy hash OIDs are preserved when class-address-safe;
   missing coupled objects draw from the persistent allocator."
  [db]
  (let [;; objects-by-kind cannot express all kinds at once; query their roots.
        existing (mapv (fn [[eid]]
                         (select-keys (d/entity db eid)
                                      [:db/id
                                       :datahike.pg.object/address-key
                                       :datahike.pg.object/identity-key
                                       :datahike.pg.object/class-oid
                                       :datahike.pg.object/oid
                                       :datahike.pg.object/name
                                       :datahike.pg.object/kind]))
                       (d/q '{:find [?e]
                              :where [[?e :datahike.pg.object/address-key _]]}
                            db))
        addresses (atom (into #{} (map (juxt :datahike.pg.object/class-oid
                                             :datahike.pg.object/oid)) existing))
        identities (atom (into #{} (map (juxt :datahike.pg.object/class-oid
                                              :datahike.pg.object/name)) existing))
        used-numeric (atom (into #{} (map :datahike.pg.object/oid) existing))
        initial-next (:datahike.pg.catalog/next-oid
                      (catalog-objects/catalog-entity db))
        cursor (atom (if (catalog-objects/valid-user-oid? initial-next)
                       initial-next catalog-objects/first-user-oid))
        next-free! (fn []
                     (loop [candidate @cursor]
                       (when (> candidate catalog-objects/max-oid)
                         (throw (ex-info "PostgreSQL OID space is exhausted"
                                         {:error :program-limit-exceeded
                                          :sqlstate "54000"})))
                       (if (contains? @used-numeric candidate)
                         (do (swap! cursor inc) (recur @cursor))
                         (do (swap! cursor inc)
                             (swap! used-numeric conj candidate)
                             candidate))))
        planned (atom [])
        repair-data (atom [])
        repaired-existing
        (mapv
         (fn [object]
           (let [oid (:datahike.pg.object/oid object)
                 kind (:datahike.pg.object/kind object)]
             (if (or (= :namespace kind)
                     (catalog-objects/valid-user-oid? oid))
               object
               (let [new-oid (next-free!)
                     eid (:db/id object)
                     class-oid (:datahike.pg.object/class-oid object)]
                 (swap! addresses disj [class-oid oid])
                 (swap! addresses conj [class-oid new-oid])
                 (swap! repair-data into
                        [[:db/retract eid :datahike.pg.object/address-key
                          (:datahike.pg.object/address-key object)]
                         [:db/add eid :datahike.pg.object/address-key
                          (catalog-objects/address-key class-oid new-oid)]
                         [:db/add eid :datahike.pg.object/oid new-oid]
                         [:db/add eid :datahike.pg.object/legacy-oid? true]])
                 (when (#{:enum :composite-type} kind)
                   (let [legacy-attr (if (= :enum kind)
                                       :datahike.pg.enum/name
                                       :datahike.pg.composite/name)
                         oid-attr (if (= :enum kind)
                                    :datahike.pg.enum/oid
                                    :datahike.pg.composite/oid)
                         legacy-eid (ffirst
                                     (d/q {:find '[?entity]
                                           :in '[$ ?name]
                                           :where [['?entity legacy-attr '?name]]}
                                          db (:datahike.pg.object/name object)))]
                     (when legacy-eid
                       (swap! repair-data conj
                              [:db/add legacy-eid oid-attr new-oid]))))
                 (assoc object
                        :datahike.pg.object/oid new-oid
                        :datahike.pg.object/address-key
                        (catalog-objects/address-key class-oid new-oid))))))
         existing)
        relation-oid-remap
        (into {}
              (keep (fn [[before after]]
                      (let [old-oid (:datahike.pg.object/oid before)
                            new-oid (:datahike.pg.object/oid after)]
                        (when (and (= catalog-objects/pg-class-oid
                                      (:datahike.pg.object/class-oid before))
                                   (not= old-oid new-oid))
                          [old-oid new-oid]))))
              (map vector existing repaired-existing))
        column-repair-data
        (mapcat
         (fn [[column-eid address]]
           (let [column-entity (d/entity db column-eid)
                 name-key (:datahike.pg.column/name-key column-entity)
                 inherited-from
                 (:datahike.pg.column/inherited-from-address column-entity)
                 [_ relation-oid attnum] (edn/read-string address)
                 new-relation-oid (get relation-oid-remap relation-oid)
                 inherited-address (when inherited-from
                                     (edn/read-string inherited-from))
                 [_ inherited-relation-oid inherited-attnum] inherited-address
                 new-inherited-relation-oid
                 (get relation-oid-remap inherited-relation-oid)]
             (concat
              (when new-relation-oid
                (cond->
                 [[:db/retract column-eid :datahike.pg.column/address-key address]
                  [:db/add column-eid :datahike.pg.column/address-key
                   (catalog-objects/column-address-key new-relation-oid attnum)]]
                  name-key
                  (conj
                   [:db/retract column-eid :datahike.pg.column/name-key name-key]
                   [:db/add column-eid :datahike.pg.column/name-key
                    (catalog-objects/column-name-key
                     new-relation-oid
                     (:datahike.pg.column/name (d/entity db column-eid)))])))
              (when new-inherited-relation-oid
                [[:db/retract column-eid
                  :datahike.pg.column/inherited-from-address inherited-from]
                 [:db/add column-eid
                  :datahike.pg.column/inherited-from-address
                  (catalog-objects/column-address-key
                   new-inherited-relation-oid inherited-attnum)]]))))
         (d/q '{:find [?column ?address]
                :where [[?column :datahike.pg.column/address-key ?address]]}
              db))
        marker-repair-data
        (mapcat
         (fn [[before after]]
           (let [old-oid (:datahike.pg.object/oid before)
                 new-oid (:datahike.pg.object/oid after)
                 table-name (:datahike.pg.object/name before)]
             (when (and (= :table (:datahike.pg.object/kind before))
                        (not= old-oid new-oid))
               (when-let [marker-eid
                          (ffirst
                           (d/q '{:find [?marker]
                                  :in [$ ?ident ?oid]
                                  :where [[?marker :db/ident ?ident]
                                          [?marker :pg/table-oid ?oid]]}
                                db (pgs/row-marker-attr table-name) old-oid))]
                 [[:db/add marker-eid :pg/table-oid new-oid]]))))
         (map vector existing repaired-existing))
        repair-data (into (vec @repair-data)
                          (concat column-repair-data marker-repair-data))]
    (if (seq repair-data)
      ;; txdb may contain transient indexes. Apply address repairs as the
      ;; next in-transaction stage, then plan against that resolved state;
      ;; nested db-with would require a persistent snapshot and is unsafe.
      {:repair-tx repair-data :expected-next initial-next :next-oid @cursor}
      (let [repaired-db db
            add! (fn [class-oid kind name preferred-oid]
                   (when-not (contains? @identities [class-oid name])
                     (let [preferred (when preferred-oid (long preferred-oid))
                           oid (if (and preferred
                                        (catalog-objects/valid-user-oid? preferred)
                                        (not (contains? @addresses [class-oid preferred])))
                                 preferred (next-free!))]
                       (swap! identities conj [class-oid name])
                       (swap! addresses conj [class-oid oid])
                       (swap! used-numeric conj oid)
                       (swap! planned conj
                              {:class-oid class-oid :oid oid :kind kind :name name
                               :namespace-oid catalog-objects/public-namespace-oid
                               :legacy-oid? (boolean preferred-oid)}))))
            table-names (map :datahike.pg.object/name
                             (catalog-objects/objects-by-kind db :table))
            composites (pgs/composite-types db)
            domains (when (get (dbi/-schema db) :datahike.pg.domain/name)
                      (sort (map first
                                 (d/q '{:find [?name]
                                        :where [[?e :datahike.pg.domain/name ?name]]}
                                      db))))
            sequences (when (get (dbi/-schema db) :__seq__/name)
                        (sort (map first
                                   (d/q '{:find [?name]
                                          :where [[?e :__seq__/name ?name]]}
                                        db))))
            views (when (get (dbi/-schema db) :datahike.pg/view-name)
                    (sort (map first
                               (d/q '{:find [?name]
                                      :where [[?e :datahike.pg/view-name ?name]]}
                                    db))))
            indexes (sort (map (comp name first)
                               (d/q '{:find [?ident]
                                      :where [[?e :datahike.pg.index/table _]
                                              [?e :db/ident ?ident]]}
                                    db)))]
        (doseq [name (sort table-names)]
          (add! catalog-objects/pg-type-oid :row-type name nil))
        (doseq [{:keys [name]} (sort-by :name composites)]
          (add! catalog-objects/pg-class-oid :composite-relation name nil))
        (doseq [name domains]
          (add! catalog-objects/pg-type-oid :domain name nil))
        (doseq [name sequences]
          (add! catalog-objects/pg-class-oid :sequence name
                (Math/abs (.hashCode ^String name))))
        (doseq [name views]
          (add! catalog-objects/pg-class-oid :view name
                (Math/abs (.hashCode ^String name)))
          (add! catalog-objects/pg-type-oid :row-type name nil))
        (doseq [name indexes]
          (add! catalog-objects/pg-class-oid :index name
                (Math/abs (.hashCode ^String name))))
        (let [all-objects (into repaired-existing @planned)
              planned-type-oids
              (into {}
                    (map (fn [object]
                           [(or (:datahike.pg.object/name object) (:name object))
                            (or (:datahike.pg.object/oid object) (:oid object))]))
                    (filter #(= catalog-objects/pg-type-oid
                                (or (:datahike.pg.object/class-oid %) (:class-oid %)))
                            all-objects))
              table-objects
              (mapv (fn [object]
                      {:name (:datahike.pg.object/name object)
                       :oid (:datahike.pg.object/oid object)})
                    (filter #(= :table (:datahike.pg.object/kind %)) repaired-existing))
              table-columns
              (mapcat #(reconcile-catalog-columns-tx repaired-db %)
                      (catalog-column-specs repaired-db table-objects planned-type-oids))
              object-data
              (into []
                    (mapcat
                     (fn [{:keys [kind name] :as object}]
                       (let [legacy-eid (when (= :index kind)
                                          (:db/id (d/entity db
                                                            (keyword "datahike.pg.index" name))))]
                         (cond->> (catalog-objects/create-object-tx db object)
                           legacy-eid (map #(assoc % :db/id legacy-eid))))))
                    @planned)
              planned-by-kind-name (into {} (map (juxt (juxt :kind :name) identity)) @planned)
              composite-columns
              (mapcat
               (fn [{:keys [name fields]}]
                 (when-let [relation (get planned-by-kind-name [:composite-relation name])]
                   (catalog-objects/create-columns-tx
                    (:oid relation)
                    (map-indexed
                     (fn [idx field]
                       {:attnum (inc idx) :name (:field-name field)
                        :type-oid (pgs/resolve-type-oid
                                   db (:pg-type field) planned-type-oids)
                        :storage-ident
                        (keyword (str "__composite__" name) (:field-name field))})
                     fields))))
               composites)
              view-columns
              (mapcat
               (fn [name]
                 (when-let [relation (get planned-by-kind-name [:view name])]
                   (let [columns-str (ffirst
                                      (d/q '{:find [?columns]
                                             :in [$ ?name]
                                             :where [[?e :datahike.pg/view-name ?name]
                                                     [?e :datahike.pg/view-columns ?columns]]}
                                           db name))
                         columns (when columns-str (edn/read-string columns-str))]
                     (catalog-objects/create-columns-tx
                      (:oid relation)
                      (map-indexed
                       (fn [idx column]
                         {:attnum (inc idx) :name (:name column)
                          :type-oid (:oid column) :typmod (:typmod column)
                          :storage-ident (keyword (str "__view__" name) (:name column))})
                       columns)))))
               views)]
          {:tx-data (into repair-data
                          (concat object-data table-columns
                                  composite-columns view-columns))
           :expected-next initial-next
           :next-oid @cursor})))))

(declare prepare-object-catalog-tx migrate-legacy-indexes-tx
         legacy-constraint-eids migrate-legacy-constraints-tx)

(defn- prepare-pg-schema-tx
  "Install pgwire-internal schema attributes that describe PG-side facts
   attached to Datahike schema entities.

   Column-level (attached to each user column's ident entity):
     :pg/type          — original SQL type name when Datahike's valueType
                         is a reduction (date/time/timestamp → instant;
                         jsonb/json → string).
     :pg/table-oid     — only on row-marker attrs; stable per-table OID
                         populating pg_class / pg_attribute / pg_index.
     :pg/not-null      — enforced at INSERT/UPDATE. PG error 23502.
     :pg/default-kind  — :literal | :bit | :bit-coerced | :fn | :nextval.
                         Consumed by
                         INSERT-time default materialization.
     :pg/default-value — string form of the literal or function name.
     :pg/default-arg   — argument for :nextval (sequence name).

   Constraint entities (separate entities keyed by table + name in
   :pg/constraint-key; :pg/check-name / :pg/fk-name are the legacy
   name-only keys, still read):
     :pg/check-conname   + :pg/check-table +
     :pg/check-expr      — serialized CHECK expression. Evaluated
                           per-row at INSERT/UPDATE. PG error 23514.
     :pg/fk-conname      + :pg/fk-child-table +
     :pg/fk-child-cols   + :pg/fk-parent-table + :pg/fk-parent-cols +
     :pg/fk-on-delete / :pg/fk-on-update — child-side reference check
                           on INSERT/UPDATE; parent-side RESTRICT on
                           DELETE/UPDATE. PG error 23503.

   Column lists on FK entities are encoded as JSON-style strings
   (\"[\\\"a\\\",\\\"b\\\"]\") to keep ordering without introducing
   ordered-collection schema machinery. Persists with the user schema
   (file/kv backends keep constraints across restarts; :memory dies
   with the db — matches PG's catalog semantics)."
  [db]
  (let [schema (dbi/-schema db)
        long1 {:db/valueType :db.type/long :db/cardinality :db.cardinality/one}
        str1  {:db/valueType :db.type/string :db/cardinality :db.cardinality/one}
        bool1 {:db/valueType :db.type/boolean :db/cardinality :db.cardinality/one}
        kw1   {:db/valueType :db.type/keyword :db/cardinality :db.cardinality/one}
        spec [[:pg/type str1]
              [:pg/table-oid long1]
              ;; Needed before migrating enum registries created by releases
              ;; that predate persistent type OIDs.
              [:datahike.pg.enum/oid long1]
              [:pg/not-null bool1]
              ;; PG-style atttypmod — encodes NUMERIC(p, s) precision +
              ;; scale, plus length for VARCHAR(n) etc. Stored as a long;
              ;; -1 means unconstrained (PG default).
              [:pg/typmod long1]
              ;; Native PG array column metadata (Option C storage):
              ;; element-keyword (:int4 / :text / …) drives from-pg-text
              ;; reconstruction; ndim records dimensionality so the
              ;; codec can validate shape and the OID inferer reports
              ;; the correct array OID (`pg/type "_T"` resolves it).
              [:pg/array-elem kw1]
              [:pg/array-ndim long1]
              ;; Composite column metadata, the record twin of
              ;; :pg/array-elem: `name:oid` per field (records/layout->text),
              ;; so a record stored as canonical text in a materialised
              ;; relation can be read back with its field names and types.
              [:pg/record-fields str1]
              [:pg/default-kind kw1]
              [:pg/default-value str1]
              [:pg/default-arg str1]
              ;; GENERATED ALWAYS AS (expr) STORED. Deliberately NOT
              ;; reusing :pg/default-*: a default fills a column that was
              ;; omitted, and this replaces whatever was written, so the
              ;; write paths have to tell them apart. `s` matches
              ;; pg_attribute.attgenerated, which is the value a client
              ;; reads.
              [:pg/generated str1]
              [:pg/generated-expr str1]
              [:pg/publisher-generated? bool1]
              ;; Constraint identity: table + name (ddl/constraint-key).
              ;; PostgreSQL names are unique per table, so CHECK and FK
              ;; entities are keyed by both; :pg/check-conname and
              ;; :pg/fk-conname carry the name itself.
              [:pg/constraint-key (assoc str1 :db/unique :db.unique/identity)]
              [:pg/check-conname str1]
              [:pg/fk-conname str1]
              ;; Legacy: databases written before constraint-key keyed
              ;; CHECK/FK entities by name alone. Still read, never written.
              [:pg/check-name (assoc str1 :db/unique :db.unique/identity)]
              [:pg/check-table str1]
              [:pg/check-expr str1]
              ;; FOREIGN KEY constraints — one entity per FK.
              [:pg/fk-name (assoc str1 :db/unique :db.unique/identity)]
              ;; Index new endpoint attributes. Old stores retain their existing
              ;; declaration and use bound Datalog queries without a backfill.
              [:pg/fk-child-table (assoc str1 :db/index true)]
              [:pg/fk-child-cols str1]
              [:pg/fk-parent-table (assoc str1 :db/index true)]
              [:pg/fk-parent-cols str1]
              [:pg/fk-on-delete kw1]
              [:pg/fk-on-update kw1]
              ;; PostgreSQL compatibility index declarations. Materialized
              ;; secondaries carry these facts too; an ordinary B-tree (or an
              ;; optional method whose adapter is disabled) keeps only this
              ;; lightweight catalog identity so CREATE/DROP/recreate and
              ;; DROP TABLE have a coherent lifecycle.
              [:datahike.pg.index/table str1]
              [:datahike.pg.index/method str1]
              [:datahike.pg.index/relation
               {:db/valueType :db.type/ref
                :db/cardinality :db.cardinality/one
                :db/index true}]
              [:datahike.pg.index/keys str1]
              [:datahike.pg.index/unique? bool1]
              [:datahike.pg.index/primary? bool1]
              [:datahike.pg.index/constraint? bool1]
              [:datahike.pg.index/predicate str1]
              [:datahike.pg.index/legacy-incomplete? bool1]]
        missing (into []
                      (keep (fn [[ident tmpl]]
                              (when-not (get schema ident)
                                (assoc tmpl :db/ident ident))))
                      spec)
        missing (into missing
                      (remove #(get schema (:db/ident %)))
                      (concat pgs/hint-schema catalog-objects/schema))
        catalog-old? (not= catalog-objects/catalog-version
                           (:datahike.pg.catalog/version
                            (catalog-objects/catalog-entity db)))
        migrate-indexes? (or catalog-old?
                             (not (get schema :datahike.pg.index/legacy-incomplete?)))
        legacy-constraints? (seq (legacy-constraint-eids db))]
    ;; Sequential transaction functions see the writer's actual in-flight db
    ;; and resolved EIDs. The store predicate sees only the finished migration.
    (cond-> missing
      catalog-old? (conj [:db.fn/call prepare-object-catalog-tx])
      migrate-indexes? (conj [:db.fn/call migrate-legacy-indexes-tx])
      legacy-constraints? (conj [:db.fn/call migrate-legacy-constraints-tx]))))

(defn- legacy-constraint-eids
  "CHECK / FOREIGN KEY entities keyed by name alone (:pg/check-name,
   :pg/fk-name), as written before :pg/constraint-key."
  [db]
  (let [schema (dbi/-schema db)]
    (concat
     (when (get schema :pg/check-name)
       (map first (d/q '{:find [?e] :where [[?e :pg/check-name _]]} db)))
     (when (get schema :pg/fk-name)
       (map first (d/q '{:find [?e] :where [[?e :pg/fk-name _]]} db))))))

(defn- migrate-legacy-constraints-tx
  "Re-key legacy constraint entities by table and name. An entity whose
   table no longer exists is retracted: DROP TABLE used to leave its
   constraints behind, and they applied to a later table of the same
   name."
  [db]
  (let [tables (into #{} (keep (fn [[k _]] (when (keyword? k) (namespace k))))
                     (dbi/-schema db))]
    (into []
          (mapcat
           (fn [eid]
             (let [e (d/entity db eid)
                   [legacy-attr table name conname-attr]
                   (if-let [n (:pg/check-name e)]
                     [:pg/check-name (:pg/check-table e) n :pg/check-conname]
                     [:pg/fk-name (:pg/fk-child-table e) (:pg/fk-name e) :pg/fk-conname])]
               (if (contains? tables table)
                 [[:db/retract eid legacy-attr name]
                  {:db/id eid
                   :pg/constraint-key (ddl/constraint-key table name)
                   conname-attr name}]
                 [[:db/retractEntity eid]]))))
          (legacy-constraint-eids db))))

(defn- prepare-object-catalog-tx [db]
  (let [catalog (catalog-objects/catalog-entity db)
        version (:datahike.pg.catalog/version catalog)]
    (if catalog
      (cond
        (= catalog-objects/catalog-version version) []
        (= 1 version)
        (let [table-objects
              (mapv (fn [object]
                      {:name (:datahike.pg.object/name object)
                       :oid (:datahike.pg.object/oid object)})
                    (catalog-objects/objects-by-kind db :table))]
          (conj (catalog-objects/v1-to-v2-tx
                 (catalog-column-specs db table-objects))
                [:db.fn/call prepare-object-catalog-tx]))
        (= 2 version)
        (let [{:keys [tx-data repair-tx expected-next next-oid]}
              (catalog-v2-address-migration db)]
          (if (seq repair-tx)
            (into [[:db/cas (:db/id catalog) :datahike.pg.catalog/next-oid
                    expected-next next-oid]]
                  (concat repair-tx [[:db.fn/call prepare-object-catalog-tx]]))
            (conj (catalog-objects/v2-to-v3-tx
                   tx-data expected-next next-oid)
                  [:db.fn/call prepare-object-catalog-tx])))
        (and version (> (long version) catalog-objects/catalog-version))
        (throw (ex-info "object catalog was written by a newer pg-datahike"
                        {:error :catalog-version-too-new
                         :supported catalog-objects/catalog-version
                         :found version}))
        :else
        (throw (ex-info "unsupported partial or older object catalog"
                        {:error :catalog-migration-required
                         :supported catalog-objects/catalog-version
                         :found version})))
      (let [stored-enum-oids
            (into #{}
                  (map first)
                  (d/q '{:find [?name]
                         :where [[?enum :datahike.pg.enum/name ?name]
                                 [?enum :datahike.pg.enum/oid ?oid]]}
                       db))
            table-specs
            (mapv (fn [table]
                    (let [stored (pgs/table-oid db table)
                          oid (long (or stored
                                        (Math/abs (.hashCode ^String table))))]
                      {:class-oid catalog-objects/pg-class-oid
                       :oid oid :kind :table :name table
                       :namespace-tempid "catalog-namespace-public"
                       :legacy-oid? (nil? stored)
                         ;; Datahike does not permit adding custom metadata to
                         ;; an already-installed schema entity.  Old tables
                         ;; therefore keep their historical hash OID in this
                         ;; registry; all readers prefer it over :pg/table-oid.
                       :legacy-tx-data nil}))
                  (sort (pgs/table-names (dbi/-schema db))))
            enum-specs
            (mapv (fn [{:keys [name oid]}]
                    (let [stored? (contains? stored-enum-oids name)
                          eid (ffirst
                               (d/q '{:find [?enum]
                                      :in [$ ?name]
                                      :where [[?enum :datahike.pg.enum/name ?name]]}
                                    db name))]
                      {:class-oid catalog-objects/pg-type-oid
                       :oid (long oid) :kind :enum :name name
                       :namespace-tempid "catalog-namespace-public"
                       :legacy-oid? (not stored?)
                       :legacy-tx-data
                       (when-not stored?
                         [[:db/add eid :datahike.pg.enum/oid (long oid)]])}))
                  (pgs/enum-types db))
            composite-specs
            (mapv (fn [{:keys [name oid]}]
                    {:class-oid catalog-objects/pg-type-oid
                     :oid (long oid) :kind :composite-type :name name
                     :namespace-tempid "catalog-namespace-public"})
                  (sort-by :name (pgs/composite-types db)))
            domain-names
            (when (get (dbi/-schema db) :datahike.pg.domain/name)
              (sort (map first
                         (d/q '{:find [?name]
                                :where [[?e :datahike.pg.domain/name ?name]]}
                              db))))
            sequence-names
            (when (get (dbi/-schema db) :__seq__/name)
              (sort (map first
                         (d/q '{:find [?name]
                                :where [[?e :__seq__/name ?name]]}
                              db))))
            view-names
            (when (get (dbi/-schema db) :datahike.pg/view-name)
              (sort (map first
                         (d/q '{:find [?name]
                                :where [[?e :datahike.pg/view-name ?name]]}
                              db))))
            index-names
            (sort (map (comp name first)
                       (d/q '{:find [?ident]
                              :where [[?e :datahike.pg.index/table _]
                                      [?e :db/ident ?ident]]}
                            db)))
            relation-specs
            (concat
             (map (fn [name]
                    {:class-oid catalog-objects/pg-class-oid
                     :oid (long (Math/abs (.hashCode ^String name)))
                     :kind :sequence :name name
                     :namespace-tempid "catalog-namespace-public"
                     :legacy-oid? true})
                  sequence-names)
             (map (fn [name]
                    {:class-oid catalog-objects/pg-class-oid
                     :oid (long (Math/abs (.hashCode ^String name)))
                     :kind :view :name name
                     :namespace-tempid "catalog-namespace-public"
                     :legacy-oid? true})
                  view-names)
             (map (fn [name]
                    {:class-oid catalog-objects/pg-class-oid
                     :oid (long (Math/abs (.hashCode ^String name)))
                     :kind :index :name name
                     :namespace-tempid "catalog-namespace-public"
                     :legacy-oid? true})
                  index-names)
             (map (fn [{:keys [name]}]
                    {:class-oid catalog-objects/pg-class-oid
                     :needs-oid? true :kind :composite-relation :name name
                     :namespace-tempid "catalog-namespace-public"})
                  composite-specs))
            generated-type-specs
            (concat
             (map (fn [{:keys [name]}]
                    {:class-oid catalog-objects/pg-type-oid
                     :needs-oid? true :kind :row-type :name name
                     :namespace-tempid "catalog-namespace-public"})
                  table-specs)
             (map (fn [name]
                    {:class-oid catalog-objects/pg-type-oid
                     :needs-oid? true :kind :row-type :name name
                     :namespace-tempid "catalog-namespace-public"})
                  view-names)
             (map (fn [name]
                    {:class-oid catalog-objects/pg-type-oid
                     :needs-oid? true :kind :domain :name name
                     :namespace-tempid "catalog-namespace-public"})
                  domain-names))
            raw-specs (vec (concat table-specs enum-specs composite-specs
                                   relation-specs generated-type-specs))
              ;; Hash fallbacks from old databases can collide within one
              ;; catalog class.  Preserve the first deterministic identity;
              ;; later collisions receive a real sequential OID and have
              ;; their legacy registry updated in the same migration tx.
            explicit-oids (keep (fn [{:keys [oid legacy-oid?]}]
                                  (when (and (some? oid)
                                             (not legacy-oid?)
                                             (catalog-objects/valid-user-oid? oid))
                                    oid))
                                raw-specs)
            initial-cursor (max catalog-objects/first-user-oid
                                (inc (reduce max
                                             (dec catalog-objects/first-user-oid)
                                             explicit-oids)))
            used-numeric (atom (set (filter catalog-objects/valid-user-oid?
                                            (keep :oid raw-specs))))
            cursor (atom initial-cursor)
            next-free! (fn []
                         (loop [candidate @cursor]
                           (if (contains? @used-numeric candidate)
                             (do (swap! cursor inc) (recur @cursor))
                             (do (swap! used-numeric conj candidate)
                                 (reset! cursor (inc candidate))
                                 candidate))))
            seen-addresses (atom #{})
            specs
            (mapv
             (fn [idx spec]
               (let [address [(:class-oid spec) (:oid spec)]
                     collision? (and (not (:needs-oid? spec))
                                     (contains? @seen-addresses address))
                     invalid? (and (not (:needs-oid? spec))
                                   (not (catalog-objects/valid-user-oid?
                                         (:oid spec))))
                     reassigned? (or (:needs-oid? spec) collision? invalid?)
                     oid (if reassigned?
                           (next-free!) (:oid spec))
                     legacy-tx
                     (if-not (or collision? invalid?)
                       (:legacy-tx-data spec)
                       (case (:kind spec)
                         :table nil
                         :enum (let [eid (ffirst
                                          (d/q '{:find [?enum]
                                                 :in [$ ?name]
                                                 :where [[?enum :datahike.pg.enum/name ?name]]}
                                               db (:name spec)))]
                                 [[:db/add eid :datahike.pg.enum/oid oid]])
                         :composite-type
                         (let [eid (ffirst
                                    (d/q '{:find [?type]
                                           :in [$ ?name]
                                           :where [[?type :datahike.pg.composite/name ?name]]}
                                         db (:name spec)))]
                           [[:db/add eid :datahike.pg.composite/oid oid]])
                         nil))]
                 (swap! seen-addresses conj [(:class-oid spec) oid])
                 (assoc spec :tempid (or (when (= :index (:kind spec))
                                           (:db/id (d/entity db
                                                             (keyword "datahike.pg.index"
                                                                      (:name spec)))))
                                         (str "catalog-object-" idx))
                        :oid oid :legacy-oid? (or collision? invalid?
                                                  (:legacy-oid? spec))
                        :legacy-tx-data legacy-tx)))
             (range)
             (sort-by (juxt :class-oid :name :kind) raw-specs))
            next-oid (loop [candidate @cursor]
                       (if (contains? @used-numeric candidate)
                         (recur (inc candidate))
                         candidate))
            table-objects (mapv #(select-keys % [:name :oid])
                                (filter #(= :table (:kind %)) specs))
            planned-type-oids
            (into {}
                  (map (juxt :name :oid))
                  (filter #(= catalog-objects/pg-type-oid (:class-oid %))
                          specs))
            composite-column-specs
            (mapv
             (fn [{:keys [name fields]}]
               (let [relation (some #(when (and (= :composite-relation (:kind %))
                                                (= name (:name %))) %)
                                    specs)]
                 {:relation-oid (:oid relation)
                  :columns
                  (mapv (fn [idx field]
                          {:attnum (inc idx) :name (:field-name field)
                           :type-oid (pgs/resolve-type-oid
                                      db (:pg-type field) planned-type-oids)
                           :storage-ident
                           (keyword (str "__composite__" name)
                                    (:field-name field))})
                        (range) fields)}))
             (pgs/composite-types db))
            view-column-specs
            (mapv
             (fn [name]
               (let [relation (some #(when (and (= :view (:kind %))
                                                (= name (:name %))) %)
                                    specs)
                     columns-str (ffirst
                                  (d/q '{:find [?columns]
                                         :in [$ ?name]
                                         :where [[?e :datahike.pg/view-name ?name]
                                                 [?e :datahike.pg/view-columns ?columns]]}
                                       db name))
                     columns (when columns-str (edn/read-string columns-str))]
                 {:relation-oid (:oid relation)
                  :columns
                  (mapv (fn [idx column]
                          {:attnum (inc idx) :name (:name column)
                           :type-oid (:oid column) :typmod (:typmod column)
                           :storage-ident
                           (keyword (str "__view__" name) (:name column))})
                        (range) columns)}))
             view-names)
            column-specs (into (catalog-column-specs
                                db table-objects planned-type-oids)
                               (concat composite-column-specs
                                       view-column-specs))]
        (catalog-objects/initialization-tx
         specs column-specs next-oid)))))

(defn- recovered-legacy-index-keys [db payload relation]
  (let [entry (get (dbi/-schema db) (:db/ident payload))
        attrs (or (:db.secondary/attrs payload) (:db.secondary/attrs entry))
        config (or (:db.secondary/config payload) (:db.secondary/config entry))
        columns (into {}
                      (map (juxt :datahike.pg.column/storage-ident identity))
                      (catalog-objects/columns-by-relation
                       db (:datahike.pg.object/oid relation) true))]
    ;; Ordinary released compatibility declarations did not store their keys.
    ;; Native secondary declarations did; preserve their order only when every
    ;; stored attribute still identifies a live column of the declared table.
    (when (and (sequential? attrs) (seq attrs)
               (every? keyword? attrs) (every? columns attrs)
               (or (nil? (:pg/table config))
                   (= (:pg/table config) (:datahike.pg.index/table payload)))
               (or (nil? (:pg/method config))
                   (= (:pg/method config) (:datahike.pg.index/method payload))))
      (mapv (fn [attr]
              (let [column (columns attr)]
                {:name (:datahike.pg.column/name column)
                 :attnum (:datahike.pg.column/attnum column)
                 :storage-ident attr}))
            attrs))))

(defn- migrate-legacy-indexes-tx [db]
  (into []
        (mapcat
         (fn [[eid table method ident]]
           (let [payload (d/pull db '[*] eid)]
             ;; Only the exact released payload-only shape is migratable.
             ;; Partial modern/unique descriptors must remain corruption, not
             ;; silently turn into an unenforced legacy declaration.
             (when (and (nil? (:datahike.pg.index/keys payload))
                        (nil? (:datahike.pg.index/unique? payload))
                        (nil? (:datahike.pg.index/relation payload))
                        (nil? (:datahike.pg.index/legacy-incomplete? payload)))
               (let [name (name ident)
                     object (catalog-objects/object-by-identity
                             db catalog-objects/pg-class-oid
                             catalog-objects/public-namespace-oid name)
                     relation (catalog-objects/object-by-identity
                               db catalog-objects/pg-class-oid
                               catalog-objects/public-namespace-oid table)]
                 (when-not (and (= "datahike.pg.index" (namespace ident))
                                (= :index (:datahike.pg.object/kind object))
                                (= :table (:datahike.pg.object/kind relation)))
                   (throw (ex-info "legacy index has no coherent table/catalog identity"
                                   {:error :invalid-catalog-state :sqlstate "XX000"
                                    :index name :table table})))
                 (let [keys (recovered-legacy-index-keys db payload relation)
                       separate? (not= eid (:db/id object))
                       namespace (:datahike.pg.object/namespace object)]
                   (concat
                    ;; Old intermediate catalog migrations may have made a
                    ;; second object row. Retain the original declaration EID
                    ;; and ident, moving its unique address only after retract.
                    (when separate?
                      [[:db/retractEntity (:db/id object)]
                       (assoc (dissoc object :db/id)
                              :db/id eid
                              :datahike.pg.object/namespace
                              (if (map? namespace) (:db/id namespace) namespace))])
                    [{:db/id eid
                      :datahike.pg.index/table table
                      :datahike.pg.index/method method
                      :datahike.pg.index/relation (:db/id relation)
                      :datahike.pg.index/keys (pr-str (or keys []))
                      :datahike.pg.index/unique? false
                      :datahike.pg.index/legacy-incomplete? (nil? keys)}])))))))
        (d/q '{:find [?index ?table ?method ?ident]
               :where [[?index :datahike.pg.index/table ?table]
                       [?index :datahike.pg.index/method ?method]
                       [?index :db/ident ?ident]]}
             db)))

(defn- table-exists?
  "Resolve a live SQL table, with a row-marker fallback for older stores."
  [db table-name]
  (let [schema (dbi/-schema db)]
    (or (= :table (:datahike.pg.object/kind
                   (catalog-objects/object-by-identity
                    db catalog-objects/pg-class-oid
                    catalog-objects/public-namespace-oid table-name)))
        ;; Case-insensitively too: the name arrives folded, but a
        ;; database created before folding stores `:MixedCase/*`. Without
        ;; this, `CREATE TABLE MixedCase` against such a database sees no
        ;; `:mixedcase/db-row-exists`, skips the 42P07, and mints a
        ;; lowercase TWIN of a table that already exists.
        (let [c (if (get schema (pgs/row-marker-attr table-name))
                  table-name
                  (pgs/canonical-table (pgs/ci-index schema) table-name))]
          (and (not (pgs/ambiguous? c))
               (boolean (get schema (pgs/row-marker-attr c)))
               (not (contains? (pgs/retired-table-names db) c))
               (nil? (catalog-objects/object-by-storage-name db c)))))))

(defn- sequence-exists?
  "True when a sequence entity with this name is already present in
   `db`. Guarded on the `:__seq__/name` schema attr so the very first
   CREATE SEQUENCE (no sequence schema yet) doesn't query an unknown
   attribute."
  [db seq-name]
  (boolean (and (get (dbi/-schema db) :__seq__/name)
                (ffirst (d/q '{:find [?e]
                               :where [[?e :__seq__/name ?n]]
                               :in [$ ?n]}
                             db seq-name)))))

(defn- execute-ddl-in-tx
  "Execute DDL inside a transaction by applying schema changes to the
   speculative-db and adding to tx-buffer. This preserves uncommitted
   DML data that would be lost if we committed directly.
   Filters out schema attributes that already exist — ALTER TABLE ADD
   COLUMN and CREATE TABLE IF NOT EXISTS both rely on this."
  ([tx-state tx-data command-tag]
   (execute-ddl-in-tx tx-state tx-data command-tag nil))
  ([tx-state tx-data command-tag tx-options]
   (try
     (let [spec-db (:speculative-db @tx-state)
           schema (:schema spec-db)
          ;; Filter out full attribute DECLARATIONS that already exist
          ;; (CREATE TABLE on an existing table should be idempotent).
          ;; Schema UPDATES — {:db/ident X :db/unique …} / :db/index from
          ;; ALTER TABLE ADD PRIMARY KEY/UNIQUE — carry no :db/valueType
          ;; and must pass through; the old ident-only filter silently
          ;; swallowed them (statement reported success, nothing applied).
           new-tx-data (vec (remove (fn [datum]
                                      (and (map? datum)
                                           (:db/ident datum)
                                           (:db/valueType datum)
                                           (get schema (:db/ident datum))))
                                    tx-data))]
       (when (seq new-tx-data)
         (let [spec-report (dc/with spec-db new-tx-data nil tx-options)]
           (unique-constraints/validate-report! spec-report)
           (swap! tx-state (fn [st]
                             (-> st
                                 (assoc :speculative-db (:db-after spec-report))
                                 (update :tx-buffer into new-tx-data)
                                 (update :tx-options merge tx-options)))))))
     (empty-result command-tag)
     (catch Exception e
       (swap! tx-state assoc :aborted? true)
       (classified-error (str command-tag " error: ") e)))))

(defn- catalog-cas-failure? [^Throwable error]
  (loop [cause error]
    (cond
      (nil? cause) false
      (= :transact/cas (:error (ex-data cause))) true
      (some-> (.getMessage cause) (.contains ":db.fn/cas failed")) true
      :else (recur (.getCause cause)))))

(def ^:private catalog-allocation-max-retries 8)

(declare rebase-tx-state! rebase-onto!)

(def ^:private catalog-allocation-lock-table
  ::catalog-oid-allocation)

(def ^:private catalog-allocation-lock-timeout-ms 2000)

(defn- acquire-catalog-allocation-lock!
  "Serialize speculative OID allocation until explicit/implicit transaction
   end, like PostgreSQL's catalog locks.  A waiter rebases after the holder
   commits so it allocates from the new counter rather than surfacing a
   spurious autocommit 40001."
  [conn tx-state session-id]
  ;; Explicit transactions retain PostgreSQL's ordinary 40001/retry contract.
  ;; The lock is for wire-level implicit (autocommit) groups, where surfacing a
  ;; serialization error would violate the bounded-retry behavior callers get
  ;; from the direct autocommit path.
  (when (and (:in-tx? @tx-state) (:implicit? @tx-state))
    (let [database-key (db-ring-key (d/db conn))
          deadline (+ (System/nanoTime)
                      (* catalog-allocation-lock-timeout-ms 1000000))]
      (loop []
        (when-not (:in-tx? @tx-state)
          (throw (ex-info "transaction ended during catalog lock wait"
                          {:error :serialization-failure})))
        (when (some-> (current-cancel) deref)
          (throw (errors/pg-error :query-canceled {})))
        (case (acquire-lock! session-id catalog-allocation-lock-table
                             database-key)
          :acquired
          (if (:in-tx? @tx-state)
            (swap! tx-state update :owned-locks (fnil conj #{})
                   [catalog-allocation-lock-table database-key])
            (do (release-session-locks! session-id)
                (throw (ex-info "transaction ended during catalog lock wait"
                                {:error :serialization-failure}))))
          :conflict
          (if (< (System/nanoTime) deadline)
            (do (java.util.concurrent.locks.LockSupport/parkNanos 200000)
                (recur))
            (throw (ex-info "catalog allocation lock timeout"
                            {:error :serialization-failure
                             :detail "timed out waiting for concurrent DDL"})))))
      (rebase-tx-state! conn tx-state))))

(defn- create-table-tag
  "The CommandComplete tag for a successful CREATE TABLE. `CREATE TABLE
   … AS SELECT` reports the row count it stored, exactly as the SELECT
   that produced them would have (`SELECT 3`); a plain CREATE TABLE is
   `CREATE TABLE`."
  [parsed]
  (or (:create-tag parsed)
      (if (:ctas? parsed)
        (str "SELECT " (long (or (:ctas-rows parsed) 0)))
        "CREATE TABLE")))

(defn- new-table-storage-name [db table oid namespace-oid]
  (let [schema (dbi/-schema db)]
    (if (or (and (not sql-ctx/*physical-table-names?*)
                 (not= namespace-oid catalog-objects/public-namespace-oid))
            (contains? schema (pgs/row-marker-attr table))
            (sequence-exists? db table)
            (catalog-objects/object-by-storage-name db table))
      (let [occupied (into #{} (keep #(when (keyword? %) (namespace %))) (keys schema))]
        (first (remove #(or (contains? occupied %)
                            (sequence-exists? db %)
                            (catalog-objects/object-by-storage-name db %))
                       (cons (str "__dh_pg_table_" oid)
                             (map #(str "__dh_pg_table_" oid "_" %) (range 1 Long/MAX_VALUE))))))
      table)))

(defn- table-storage-tx-data [db tx-data table storage namespace-oid qualified-parents]
  (let [attr-for (fn [attr]
                   (if (and (keyword? attr) (= table (namespace attr)))
                     (keyword storage (name attr))
                     attr))
        storage-for (fn [name]
                      (if (= table name)
                        storage
                        (referenced-table-storage db name (when (contains? qualified-parents name) "public"))))
        fk-storage (fn [name schema]
                     (let [self? (and (= name table)
                                      (or sql-ctx/*physical-table-names?*
                                          (= namespace-oid
                                             (if schema
                                               (:datahike.pg.object/oid
                                                (catalog-objects/namespace-by-name db schema))
                                               (some (fn [namespace]
                                                       (let [oid (:datahike.pg.object/oid namespace)]
                                                         (when (or (= oid namespace-oid)
                                                                   (catalog-objects/object-by-identity
                                                                    db catalog-objects/pg-class-oid oid name))
                                                           oid)))
                                                     (catalog-objects/explicit-search-namespaces
                                                      db regoid/*search-path* types/pg-role-name))))))]
                       (if self? storage (referenced-table-storage db name schema))))]
    (mapv (fn [datum]
            (let [mapped (if (= table storage)
                           datum
                           (cond-> (update-keys datum attr-for)
                             (:db/ident datum) (update :db/ident attr-for)
                             (:datahike.pg/for-ident datum) (update :datahike.pg/for-ident attr-for)
                             (:db/tupleAttrs datum) (update :db/tupleAttrs #(mapv attr-for %))
                             (:pg/check-table datum) (assoc :pg/check-table storage)
                             (:pg/fk-child-table datum) (assoc :pg/fk-child-table storage)
                             (:__seq__/owned-by-table datum) (assoc :__seq__/owned-by-table storage)
                             (:__inherit__/child datum) (assoc :__inherit__/child storage)
                             (:pg/constraint-key datum)
                             (assoc :pg/constraint-key
                                    (ddl/constraint-key storage (or (:pg/check-conname datum)
                                                                    (:pg/fk-conname datum))))))]
              (cond-> mapped
                (:__inherit__/parent datum) (update :__inherit__/parent storage-for)
                (:pg/fk-parent-table datum)
                (assoc :pg/fk-parent-table (fk-storage (:pg/fk-parent-table datum)
                                                       (:pg/fk-parent-schema datum)))
                (:pg/fk-parent-schema datum) (dissoc :pg/fk-parent-schema))))
          tx-data)))

(defn- legacy-public-counter? [db name]
  (and (sequence-exists? db name)
       (nil? (sequence/object-by-storage-name db name))))

(defn- generated-sequence-name [db namespace-oid table column reserved]
  (ddl/available-object-name
   (fn [name]
     (or (contains? reserved name)
         (catalog-objects/object-by-identity db catalog-objects/pg-class-oid namespace-oid name)
         (and (= catalog-objects/public-namespace-oid namespace-oid)
              (legacy-public-counter? db name))))
   table column "seq"))

(defn- fresh-sequence-storage-name [db logical-name oid public?]
  (let [available? (fn [name]
                     (and (not (sequence-exists? db name))
                          (not (contains? (dbi/-schema db) (pgs/row-marker-attr name)))
                          (not (catalog-objects/object-by-storage-name db name))))]
    (if (and public? (available? logical-name))
      logical-name
      (let [base (str "__dh_pg_seq_" oid)]
        (first (filter available? (cons base (map #(str base "_" %) (range 1 Long/MAX_VALUE)))))))))

(defn- bind-sequence-default [db datum]
  (let [resolve-reference
        (fn [reference]
          (when-let [storage (sequence/reference-storage-name db reference)]
            (when-let [object (sequence/object-by-storage-name db storage)]
              (str (:datahike.pg.object/oid object)))))]
    (case (:pg/default-kind datum)
      :nextval (let [reference (or (:pg/default-arg datum) (:pg/default-value datum))]
                 (if-let [counter (resolve-reference reference)]
                   (assoc datum :pg/default-arg counter)
                   datum))
      :expr (update datum :pg/default-value
                    ddl/rewrite-default-sequence-references resolve-reference)
      datum)))

(defn- identity-sequence-name [db namespace-oid table column options reserved]
  (let [names (keep (fn [[key value]] (when (= :sequence-name key) value)) options)]
    (when (> (count names) 1)
      (throw (errors/pg-error :syntax-error {:detail "conflicting or redundant options"})))
    (if-let [parts (first names)]
      (let [reference (regoid/parse-qualified-name (str/join "." parts))
            schema (when (> (count reference) 1) (nth reference (- (count reference) 2)))]
        (when (> (count reference) 2)
          (throw (errors/pg-error :feature-not-supported {:feature "cross-database references"})))
        (when schema
          (let [namespace (catalog-objects/namespace-by-name db schema)]
            (when-not namespace
              (throw (ex-info (str "schema \"" schema "\" does not exist") {:sqlstate "3F000"})))
            (when (not= namespace-oid (:datahike.pg.object/oid namespace))
              (throw (ex-info "sequence must be in same schema as table it is linked to"
                              {:sqlstate "55000"})))))
        (peek reference))
      (generated-sequence-name db namespace-oid table column reserved))))

(defn- identity-sequence-parameters [column-type options]
  (let [persistence (filter #(#{:logged :unlogged} (first %)) options)
        opts (remove #(#{:sequence-name :logged :unlogged} (first %)) options)]
    (when (> (count persistence) 1)
      (throw (errors/pg-error :syntax-error {:detail "conflicting or redundant options"})))
    (let [position (ddl/sequence-params (cons [:as column-type] opts) {})]
      (when (:owned-by position)
        (throw (errors/pg-error :syntax-error {:detail "conflicting or redundant options"})))
      (cond-> position
        (= :unlogged (ffirst persistence)) (assoc :persistence "u")))))

(defn- identity-sequence-entity [storage parameters]
  (cond-> (ddl/sequence-entity storage parameters)
    (:persistence parameters) (assoc :__seq__/persistence (:persistence parameters))
    (:restart parameters) (assoc :__seq__/value (:restart parameters))))

(defn- inherit-column-schema [db storage parsed column]
  (let [name (:datahike.pg.column/name column)
        source-attr (:datahike.pg.column/storage-ident column)
        source (d/entity db source-attr)
        primary-cols (:pk-cols parsed)]
    (cond-> (assoc (select-keys source
                                [:db/valueType :db/cardinality :db/isComponent
                                 :pg/type :pg/typmod :pg/not-null :pg/array-elem :pg/array-ndim
                                 :pg/default-kind :pg/default-value :pg/default-arg
                                 :pg/generated :pg/generated-expr
                                 :datahike.pg/enum-of :datahike.pg/domain-of])
                   :db/ident (keyword storage name))
      (some #{name} primary-cols) (assoc :pg/not-null true)
      (= [name] primary-cols) (assoc :db/unique :db.unique/identity)
      (some #{name} (:unique-cols parsed)) (assoc :db/unique :db.unique/value)
      (:temp? parsed) (assoc :db/noHistory true))))

(defn- table-create-tx-data [db parsed]
  (doseq [column (:column-order parsed)]
    (ddl/validate-table-column-name! column))
  (let [table-name (:table-name parsed)
        namespace-oid (get parsed :namespace-oid catalog-objects/public-namespace-oid)
        public? (= namespace-oid catalog-objects/public-namespace-oid)
        raw-ddl-data (ddl-tx-data parsed)
        physical-inheritance? (and (seq (:inherits parsed))
                                   (every? #(contains? (dbi/-schema db) (pgs/row-marker-attr %))
                                           (:inherits parsed)))
        _ (when (and (not public?) (seq (:inherits parsed)))
            (throw (errors/pg-error :feature-not-supported
                                    {:feature "inheritance in non-public schemas"})))
        generated-columns (:identity-cols parsed)
        {:keys [oids tx-data]}
        (catalog-objects/reserve-user-oids-tx db (+ 2 (count generated-columns)))
        [oid row-type-oid & sequence-oids] oids
        sequence-addresses
        (first (reduce (fn [[addresses occupied] [column sequence-oid]]
                         (let [options (get (:identity-options parsed) column)
                               explicit? (some #(= :sequence-name (first %)) options)
                               name (if (and (:temp-logical-name parsed) (not explicit?))
                                      (let [logical (:temp-logical-name parsed)
                                            prefix (subs table-name 0 (- (count table-name) (count logical)))]
                                        ;; PostgreSQL clips the SQL identifier. The session prefix
                                        ;; only distinguishes storage and consumes no identifier bytes.
                                        (str prefix
                                             (ddl/available-object-name
                                              #(let [storage (str prefix %)]
                                                 (or (contains? occupied storage)
                                                     (catalog-objects/object-by-identity
                                                      db catalog-objects/pg-class-oid namespace-oid storage)))
                                              logical column "seq")))
                                      (identity-sequence-name db namespace-oid table-name column options occupied))
                               _ (when (and explicit?
                                            (or (contains? occupied name)
                                                (catalog-objects/object-by-identity
                                                 db catalog-objects/pg-class-oid namespace-oid name)
                                                (and public? (legacy-public-counter? db name))))
                                   (throw (ex-info (str "relation " (dump/quote-ident name) " already exists")
                                                   {:sqlstate "42P07"})))
                               counter {:column column :name name :oid sequence-oid :options options
                                        :storage (fresh-sequence-storage-name db name sequence-oid public?)}]
                           [(assoc addresses (str table-name "_" column "_seq") counter)
                            (conj occupied name)]))
                       [{} #{table-name}] (map vector generated-columns sequence-oids)))
        sequence-object-data
        (into []
              (mapcat (fn [{:keys [name oid storage]}]
                        (catalog-objects/create-object-tx
                         db {:class-oid catalog-objects/pg-class-oid
                             :oid oid :kind :sequence :name name
                             :storage-name (when (not= name storage) storage)
                             :namespace-oid namespace-oid})))
              (vals sequence-addresses))
        storage (new-table-storage-name db table-name oid namespace-oid)
        storage-ddl-data (table-storage-tx-data db raw-ddl-data table-name storage
                                                namespace-oid (:qualified-inheritance-parents parsed))
        marker (pgs/row-marker-attr storage)
        column-counters (into {} (map (juxt #(keyword storage (:column %)) identity)) (vals sequence-addresses))
        explicit-sequence-defaults?
        (some (fn [datum]
                (and (not (contains? column-counters (:db/ident datum)))
                     (seq (ddl/default-sequence-references (:pg/default-kind datum)
                                                           (:pg/default-value datum)
                                                           (:pg/default-arg datum)))))
              storage-ddl-data)
        default-db (if (and (seq sequence-object-data) explicit-sequence-defaults?)
                     (:db-after (dc/with db sequence-object-data))
                     db)
        ddl-data (mapv (fn [datum]
                         (let [name (:__seq__/name datum)
                               generated (get column-counters (:db/ident datum))]
                           (cond
                             (= marker (:db/ident datum)) (assoc datum :pg/table-oid oid)
                             name (let [{:keys [storage options]} (get sequence-addresses name)]
                                    (if (seq options)
                                      (merge datum (identity-sequence-entity
                                                    storage (identity-sequence-parameters (:__seq__/type datum) options)))
                                      (assoc datum :__seq__/name storage)))
                             generated (assoc datum :pg/default-arg (str (:oid generated)))
                             :else (bind-sequence-default default-db datum))))
                       storage-ddl-data)
        ddl-by-ident (into {}
                           (keep (fn [datum]
                                   (when (and (map? datum) (:db/ident datum))
                                     [(:db/ident datum) datum])))
                           ddl-data)
        object-data (catalog-objects/create-object-tx
                     db {:class-oid catalog-objects/pg-class-oid
                         :oid oid :kind :table :name table-name
                         :storage-name (when (or (not= table-name storage)
                                                 (not= namespace-oid catalog-objects/public-namespace-oid))
                                         storage)
                         :namespace-oid namespace-oid})
        row-type-data (catalog-objects/create-object-tx
                       db {:class-oid catalog-objects/pg-type-oid
                           :oid row-type-oid :kind :row-type :name table-name
                           :namespace-oid namespace-oid})
        local-names (vec (:column-order parsed))
        local-name-set (set local-names)
        ;; PostgreSQL walks the INHERITS list in order and MERGES columns
        ;; that repeat: `INHERITS (b, c, a)` where b and c each inherit
        ;; `aa` from a gives ONE `aa`, at the position of its first
        ;; appearance, and says so with a notice. Reading the list as a
        ;; single relation gave the child no inherited columns at all.
        parents (keep (fn [parent-name]
                        (let [o (catalog-objects/object-by-identity
                                 db catalog-objects/pg-class-oid
                                 catalog-objects/public-namespace-oid
                                 parent-name)]
                          (when (= :table (:datahike.pg.object/kind o)) o)))
                      (:inherits parsed))
        {parent-columns :cols additional-not-null :additional-not-null}
        (->> parents
             (mapcat (fn [parent]
                       (catalog-objects/columns-by-relation
                        db (:datahike.pg.object/oid parent) true)))
             (reduce (fn [acc column]
                       (let [nm (:datahike.pg.column/name column)]
                         (if (contains? (:seen acc) nm)
                           (do (params/notice!
                                "NOTICE"
                                (str "merging multiple inherited definitions"
                                     " of column \"" nm "\""))
                               (cond-> acc
                                 (and physical-inheritance?
                                      (:pg/not-null
                                       (d/entity db (:datahike.pg.column/storage-ident column))))
                                 (update :additional-not-null conj nm)))
                           (-> acc
                               (update :seen conj nm)
                               (update :cols conj column)))))
                     {:seen #{} :cols [] :additional-not-null #{}}))
        inherited-specs
        (mapv (fn [column]
                (let [name (:datahike.pg.column/name column)
                      local? (contains? local-name-set name)
                      local-oid (when local?
                                  (or (get-in parsed [:column-type-oids name])
                                      (some->> (get-in parsed [:column-types name])
                                               (pgs/resolve-type-oid db))))]
                  (when local?
                    (when (and local-oid (:datahike.pg.column/type-oid column)
                               (not= local-oid (:datahike.pg.column/type-oid column)))
                      (throw (ex-info (str "column \"" name "\" has a type conflict")
                                      {:sqlstate "42804" :table table-name :column name})))
                    (params/notice! "NOTICE" (str "merging column \"" name "\" with inherited definition")))
                  {:name name
                   :storage-ident
                   (if (or physical-inheritance? (contains? local-name-set name))
                     (keyword storage name)
                     (:datahike.pg.column/storage-ident column))
                   :local? local?
                   :inherit-count 1
                   :type-oid (or local-oid (:datahike.pg.column/type-oid column))
                   :typmod
                   (if local?
                     (:pg/typmod (get ddl-by-ident (keyword storage name)))
                     (:datahike.pg.column/typmod column))
                   :inherited-from-address
                   (:datahike.pg.column/address-key column)}))
              parent-columns)
        inherited-names (into #{} (map :name) inherited-specs)
        effective-columns
        (into inherited-specs
              (map (fn [name]
                     (let [ident (keyword storage name)]
                       {:name name :storage-ident ident
                        :type-oid (or (get-in parsed [:column-type-oids name])
                                      (some->> (get-in parsed [:column-types name])
                                               (pgs/resolve-type-oid db)))
                        :typmod (:pg/typmod (get ddl-by-ident ident))})))
              (remove inherited-names local-names))
        inherited-by-ident
        (when physical-inheritance?
          (into {} (map (fn [column]
                          (let [data (cond-> (inherit-column-schema db storage parsed column)
                                       (contains? additional-not-null (:datahike.pg.column/name column))
                                       (assoc :pg/not-null true))]
                            [(:db/ident data) data])))
                parent-columns))
        inherited-ddl (into []
                            (remove #(contains? ddl-by-ident (:db/ident %)))
                            (vals inherited-by-ident))
        ddl-data
        (if (seq inherited-by-ident)
          (mapv (fn [datum]
                  (if-let [inherited (get inherited-by-ident (:db/ident datum))]
                    (cond-> datum
                      (not (:pg/default-kind datum))
                      (merge (select-keys inherited [:pg/default-kind :pg/default-value :pg/default-arg]))
                      (:pg/not-null inherited) (assoc :pg/not-null true))
                    datum))
                ddl-data)
          ddl-data)
        ddl-by-ident (into (or inherited-by-ident {})
                           (keep #(when (:db/ident %) [(:db/ident %) %]))
                           ddl-data)
        _ (when physical-inheritance?
            (let [names (into #{} (map :name) effective-columns)]
              (doseq [name (:pk-cols parsed)]
                (when-not (contains? names name)
                  (throw (errors/pg-error :undefined-column {:table table-name :column name}))))))
        column-data
        (catalog-objects/create-columns-tx
         oid (map-indexed #(assoc %2 :attnum (inc %1)) effective-columns))
        layout-data
        (when physical-inheritance?
          (let [relation-address (catalog-objects/address-key catalog-objects/pg-class-oid oid)
                layout-datom [:db/add [:datahike.pg.object/address-key relation-address]
                              :datahike.pg.object/relation-layout 2]]
            (if (contains? (dbi/-schema db) :datahike.pg.object/relation-layout)
              [layout-datom]
              [inheritance/layout-attr layout-datom])))
        sequence-ownership
        (when (seq column-counters)
          (into (cond-> []
                  (not (contains? (dbi/-schema db) :__seq__/owned-by-column))
                  (conj sequence/ownership-attribute))
                (keep-indexed
                 (fn [idx {:keys [storage-ident]}]
                   (when-let [counter (:storage (get column-counters storage-ident))]
                     [:db/add [:__seq__/name counter] :__seq__/owned-by-column
                      (catalog-objects/column-address-key oid (inc idx))])))
                effective-columns))
        foreign-key? #(and (map? %) (contains? % :pg/fk-parent-table))
        has-foreign-keys? (some foreign-key? ddl-data)
        ddl-data
        (if has-foreign-keys?
          (let [local {:columns (into {} (map (juxt :name :storage-ident)) effective-columns)
                       :primary-key (:pk-cols parsed)
                       :schema ddl-by-ident}]
            (mapv (fn [datum]
                    (if (foreign-key? datum)
                      (let [resolved (ddl/resolve-foreign-key!
                                      db storage
                                      {:name (:pg/fk-conname datum)
                                       :cols (jb/parse-jsonb (:pg/fk-child-cols datum))
                                       :parent-table (:pg/fk-parent-table datum)
                                       :parent-cols (jb/parse-jsonb (:pg/fk-parent-cols datum))
                                       :on-delete (:pg/fk-on-delete datum)}
                                      local)]
                        (assoc datum :pg/fk-parent-cols (jb/serialize-jsonb resolved)))
                      datum))
                  ddl-data))
          ddl-data)
        tx-data (into (vec tx-data)
                      (concat (when (some :__seq__/persistence ddl-data)
                                [sequence/persistence-attribute])
                              inherited-ddl ddl-data object-data row-type-data sequence-object-data
                              column-data sequence-ownership layout-data))]
    (cond-> tx-data
      (or physical-inheritance? has-foreign-keys? explicit-sequence-defaults?)
      (guard-catalog-tx (catalog-basis/capture db)))))

(defn- execute-ddl-create [conn parsed tx-state session-id]
  (let [table-name (:table-name parsed)
        if-not-exists? (:if-not-exists? parsed)]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (loop [attempt 0]
      (let [current-db (if (:in-tx? @tx-state)
                         (:speculative-db @tx-state)
                         (d/db conn))
            namespace-oid (get parsed :namespace-oid catalog-objects/public-namespace-oid)
            existing-relation
            (catalog-objects/object-by-identity
             current-db catalog-objects/pg-class-oid
             namespace-oid table-name)
            existing-type
            (catalog-objects/object-by-identity
             current-db catalog-objects/pg-type-oid
             namespace-oid table-name)
            name-conflict? (or existing-relation existing-type
                               (and (= namespace-oid catalog-objects/public-namespace-oid)
                                    (or (table-exists? current-db table-name)
                                        (legacy-public-counter? current-db table-name))))]
        (cond
      ;; CREATE TABLE on an existing table. PG raises 42P07
      ;; duplicate_table; IF NOT EXISTS downgrades it to a notice +
      ;; success. Before this check, collisions were silently
      ;; idempotent, which masked Hibernate/Flyway schema-drift bugs
      ;; (postgres.c: commands/tablecmds.c heap_create_with_catalog).
          (and table-name name-conflict? (not if-not-exists?))
          [(classified-error ""
                             (ex-info (str "relation \"" table-name "\" already exists")
                                      {:sqlstate "42P07"
                                       :table table-name
                                       :constraint table-name}))
           false]

      ;; CREATE TABLE IF NOT EXISTS on an already-existing table: PG emits
      ;; a notice and makes no change. Returning success WITHOUT
      ;; re-transacting matters beyond efficiency — re-asserting an
      ;; existing schema attr that carries a :pg/type marker trips
      ;; Datahike's schema-update guard ("Update not supported … :pg/type
      ;; [nil int4]"), because the guard compares against the schema view,
      ;; which doesn't surface custom :pg/* attrs.
          (and table-name name-conflict? if-not-exists?)
          (do (params/notice! "NOTICE" (str "relation \"" table-name "\" already exists, skipping"))
              [(empty-result (or (:create-tag parsed)
                                 (if (:ctas? parsed) "CREATE TABLE AS" "CREATE TABLE"))) false])

          (:in-tx? @tx-state)
          [(execute-ddl-in-tx tx-state
                              (table-create-tx-data current-db parsed)
                              (create-table-tag parsed))
           true]

          :else
          (let [outcome
                (try
                  (transact-recorded!
                   conn (table-create-tx-data current-db parsed))
                  :committed
                  (catch Exception e e))]
            (cond
              (= :committed outcome) [(empty-result (create-table-tag parsed)) true]
              (and (catalog-cas-failure? outcome)
                   (< attempt catalog-allocation-max-retries))
              (recur (inc attempt))
              :else [(classified-error "CREATE TABLE error: " outcome) false])))))))

(defn- execute-ddl-create-view [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        view-name (:view-name parsed)]
    (if (:noop? parsed)
      (empty-result "CREATE VIEW")
      (do
        (acquire-catalog-allocation-lock! conn tx-state session-id)
        (loop [attempt 0]
          (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
                relation (catalog-objects/object-by-identity
                          db catalog-objects/pg-class-oid
                          catalog-objects/public-namespace-oid view-name)
                row-type (catalog-objects/object-by-identity
                          db catalog-objects/pg-type-oid
                          catalog-objects/public-namespace-oid view-name)
                _ (when (and relation
                             (not= :view (:datahike.pg.object/kind relation)))
                    (throw
                     (if (:replace? parsed)
                       (ex-info (str "\"" view-name "\" is not a view")
                                {:error :wrong-object-type :sqlstate "42809"})
                       (ex-info (str "relation \"" view-name
                                     "\" already exists")
                                {:error :duplicate-table :sqlstate "42P07"}))))
                replacing? (= :view (:datahike.pg.object/kind relation))
                allocation (when-not replacing?
                             (catalog-objects/reserve-user-oids-tx db 2))
                [relation-oid row-type-oid]
                (if replacing?
                  [(:datahike.pg.object/oid relation)
                   (:datahike.pg.object/oid row-type)]
                  (:oids allocation))
                existing-columns
                (when replacing?
                  (catalog-objects/columns-by-relation db relation-oid true))
                new-columns (vec (:columns parsed))
                _ (when (and replacing?
                             (< (count new-columns) (count existing-columns)))
                    (throw (errors/pg-error
                            :invalid-table-definition
                            {:message "cannot drop columns from view"})))
                _ (when replacing?
                    (doseq [[old-column new-column]
                            (map vector existing-columns new-columns)]
                      (let [old-name (:datahike.pg.column/name old-column)
                            new-name (:name new-column)
                            old-type (long (or (:datahike.pg.column/type-oid old-column)
                                               types/oid-text))
                            new-type (long (or (:oid new-column) types/oid-text))
                            old-typmod (long (or (:datahike.pg.column/typmod old-column) -1))
                            new-typmod (long (or (:typmod new-column) -1))]
                        (when (not= old-name new-name)
                          (throw (errors/pg-error
                                  :invalid-table-definition
                                  {:message
                                   (str "cannot change name of view column \""
                                        old-name "\" to \"" new-name "\"")})))
                        (when (or (not= old-type new-type)
                                  (not= old-typmod new-typmod))
                          (throw (errors/pg-error
                                  :invalid-table-definition
                                  {:message
                                   (str "cannot change data type of view column \""
                                        old-name "\"")}))))))
                added-columns (when replacing?
                                (subvec new-columns (count existing-columns)))
                added-start (when (seq added-columns)
                              (catalog-objects/next-attnum db relation-oid))
                create-data
                (if replacing?
                  (into (vec (:tx-data parsed))
                        (concat
                         (catalog-objects/bump-revision-tx
                          db catalog-objects/pg-class-oid relation-oid)
                         (catalog-objects/bump-revision-tx
                          db catalog-objects/pg-type-oid row-type-oid)
                         (when added-start
                           (catalog-objects/create-columns-tx
                            relation-oid
                            (map-indexed
                             (fn [idx column]
                               {:attnum (+ added-start idx) :name (:name column)
                                :type-oid (:oid column) :typmod (:typmod column)
                                :storage-ident
                                (keyword (str "__view__" view-name) (:name column))})
                             added-columns)))))
                  (into (vec (:tx-data allocation))
                        (concat
                         (:tx-data parsed)
                         (catalog-objects/create-object-tx
                          db {:class-oid catalog-objects/pg-class-oid
                              :oid relation-oid :kind :view :name view-name
                              :namespace-oid catalog-objects/public-namespace-oid})
                         (catalog-objects/create-object-tx
                          db {:class-oid catalog-objects/pg-type-oid
                              :oid row-type-oid :kind :row-type :name view-name
                              :namespace-oid catalog-objects/public-namespace-oid})
                         (catalog-objects/create-columns-tx
                          relation-oid
                          (map-indexed
                           (fn [idx column]
                             {:attnum (inc idx) :name (:name column)
                              :type-oid (:oid column) :typmod (:typmod column)
                              :storage-ident
                              (keyword (str "__view__" view-name) (:name column))})
                           (:columns parsed))))))]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state create-data "CREATE VIEW")
              (let [outcome (try (transact-recorded! conn create-data)
                                 :committed
                                 (catch Exception e e))]
                (cond
                  (= :committed outcome) (empty-result "CREATE VIEW")
                  (and (catalog-cas-failure? outcome)
                       (< attempt catalog-allocation-max-retries))
                  (recur (inc attempt))
                  :else (classified-error "CREATE VIEW error: " outcome))))))))))

(defn- retract-sequence-tx [db seq-name]
  (let [object (sequence/object-by-storage-name db seq-name)]
    (into (if-let [eid (sequence/id-by-name db seq-name)] [[:db/retractEntity eid]] [])
          (when (= :sequence (:datahike.pg.object/kind object))
            (catalog-objects/drop-object-tx db catalog-objects/pg-class-oid
                                            (:datahike.pg.object/oid object))))))

(defn- drop-owned-sequences-tx [db names excluded-default? cascade?]
  (let [dependencies (remove excluded-default?
                             (catalog/defaults-depending-on-sequences db names))]
    (when-let [{:keys [domain sequence]} (first (catalog/domain-defaults-depending-on-sequences db names))]
      (if cascade?
        (throw (errors/pg-error :feature-not-supported
                                {:feature "dropping sequences with dependent domains"}))
        (throw (ex-info (str "cannot drop sequence " (fns/quote-identifier sequence)
                             " because other objects depend on it")
                        {:sqlstate "2BP01"
                         :detail (str "type " domain " depends on sequence " sequence)
                         :hint "Use DROP ... CASCADE to drop the dependent objects too."}))))
    (when (and (seq dependencies) (not cascade?))
      (let [{:keys [table column sequence]} (first dependencies)]
        (throw (ex-info (str "cannot drop sequence " (fns/quote-identifier sequence)
                             " because other objects depend on it")
                        {:sqlstate "2BP01"
                         :detail (str "default value for column " (:name column)
                                      " of table " table " depends on sequence " sequence)
                         :hint "Use DROP ... CASCADE to drop the dependent objects too."}))))
    (into []
          (concat
           (for [{:keys [entity]} dependencies
                 attr [:pg/default-kind :pg/default-value :pg/default-arg]
                 :let [value (get entity attr)]
                 :when (some? value)]
             [:db/retract (:db/id entity) attr value])
           (mapcat #(retract-sequence-tx db %) names)))))

(defn- relation-owned-sequences [db table relation-oid]
  (let [legacy (when (contains? (dbi/-schema db) :__seq__/owned-by-table)
                 (map first
                      (d/q '{:find [?name]
                             :in [$ ?table]
                             :where [[?sequence :__seq__/owned-by-table ?table]
                                     [?sequence :__seq__/name ?name]]}
                           db table)))
        columns (when relation-oid
                  (catalog-objects/columns-by-relation db relation-oid true))
        names (into (set legacy) (mapcat #(sequence/owned-by-column db table %)) columns)]
    names))

(defn- drop-relation-owned-sequences-tx [db table relation-oid dropped-tables cascade?]
  (drop-owned-sequences-tx db (relation-owned-sequences db table relation-oid)
                           #(contains? dropped-tables (:table %)) cascade?))

(defn- deferred-drop-op [f & args]
  (into [:db.fn/call (with-meta f {::record-effects-from-report true})] args))

(defn- drop-column-owned-sequences-tx [db table column dropping-attributes cascade?]
  (drop-owned-sequences-tx
   db (sequence/owned-by-column db table column)
   #(contains? dropping-attributes (get-in % [:column :attr]))
   cascade?))

(defn- execute-ddl-drop-view [conn parsed tx-state]
  (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        view-name (:view-name parsed)
        eid (ffirst (d/q '{:find [?e]
                           :in [$ ?view-name]
                           :where [[?e :datahike.pg/view-name ?view-name]]}
                         db view-name))
        relation (catalog-objects/object-by-identity
                  db catalog-objects/pg-class-oid
                  catalog-objects/public-namespace-oid view-name)
        row-type (catalog-objects/object-by-identity
                  db catalog-objects/pg-type-oid
                  catalog-objects/public-namespace-oid view-name)
        ;; A materialized view backs onto an ordinary table, so nothing
        ;; above would notice it -- but DROP VIEW is not how it goes.
        _ (when (seq (d/q '{:find [?e] :in [$ ?n]
                            :where [[?e :datahike.pg.matview/name ?n]]}
                          db view-name))
            (throw (ex-info (str "\"" view-name "\" is not a view")
                            {:error :wrong-object-type :sqlstate "42809"
                             :hint (str "Use DROP MATERIALIZED VIEW to "
                                        "remove a materialized view.")})))
        _ (when (and relation
                     (not= :view (:datahike.pg.object/kind relation)))
            (throw (ex-info (str "\"" view-name "\" is not a view")
                            {:error :wrong-object-type :sqlstate "42809"})))
        tx-data (into (cond-> [] eid (conj [:db/retractEntity eid]))
                      (concat
                       (when (= :view (:datahike.pg.object/kind relation))
                         (concat
                          [(deferred-drop-op drop-relation-owned-sequences-tx view-name
                                             (:datahike.pg.object/oid relation) #{view-name} (:cascade? parsed))]
                          (catalog-objects/drop-relation-columns-tx
                           db (:datahike.pg.object/oid relation))
                          (catalog-objects/drop-object-tx
                           db catalog-objects/pg-class-oid
                           (:datahike.pg.object/oid relation))))
                       (when (= :row-type (:datahike.pg.object/kind row-type))
                         (catalog-objects/drop-object-tx
                          db catalog-objects/pg-type-oid
                          (:datahike.pg.object/oid row-type)))))]
    (cond
      (and (nil? eid) (:if-exists? parsed))
      (do (params/notice! "NOTICE" (str "view \"" (:view-name parsed) "\" does not exist, skipping"))
          (empty-result "DROP VIEW"))
      (nil? eid) (classified-error
                  ""
                  (ex-info (str "view \"" view-name "\" does not exist")
                           {:error :undefined-table :table view-name :sqlstate "42P01"}))
      (:in-tx? @tx-state)
      (execute-ddl-in-tx tx-state tx-data "DROP VIEW")
      :else
      (try
        (transact-recorded! conn tx-data)
        (empty-result "DROP VIEW")
        (catch Exception e
          (classified-error "DROP VIEW error: " e))))))

;; ============================================================================
;; Query handler — the main dispatch
;; ============================================================================

(defn- parse-temporal-set
  "Parse `SET datahike.{as_of,system_at,since,history,branch,commit_id,
   valid_at,valid_from,valid_to} = '…'` and their RESET forms. Returns
   [key value] where key is :as-of | :since | :history | :branch |
   :commit-id | :valid-at | :valid-from | :valid-to and value is the
   string (or nil for reset/clear), or nil if the SQL isn't a
   recognized session-var op.

   `datahike.system_at` is a SQL:2011-compliant alias for
   `datahike.as_of` — both pin tx-time via `d/as-of`.

   Implemented on top of datahike.pg.sql.classify — the classifier gives
   us {:kind :set :var \"…\" :value \"…\"} or {:kind :reset :var \"…\"}
   without any regex of our own."
  [^String sql]
  (let [{:keys [kind var value]} (cls/classify sql)
        key (case var
              "datahike.as_of"      :as-of
              "datahike.system_at"  :as-of
              "datahike.since"      :since
              "datahike.history"    :history
              "datahike.branch"     :branch
              "datahike.commit_id"  :commit-id
              "datahike.valid_at"   :valid-at
              "datahike.valid_from" :valid-from
              "datahike.valid_to"   :valid-to
              nil)]
    (cond
      (nil? key) nil
      (= kind :reset) [key nil]
      (= kind :set)
      (let [v (or value "")]
        (cond
          ;; SET x = '' clears
          (= v "") [key nil]
          (= key :history)
          (cond (contains? #{"true" "on"} (str/lower-case v)) [key "true"]
                (contains? #{"false" "off"} (str/lower-case v)) [key nil]
                :else nil)
          :else [key v])))))

(defn- parse-statement-timeout-value
  "Decode the value portion of `SET statement_timeout`. Accepts integer
   ms (`5000`), suffixed time units (`'5s'`, `'250ms'`, `'2min'` —
   typically quoted), or the bareword `default` (returns 0 = disabled).
   Returns ms as a long, or nil if unparseable."
  [^String raw]
  (let [v (str/lower-case raw)]
    (cond
      (= v "default") 0
      (re-matches #"\d+" v) (Long/parseLong v)
      (re-matches #"(\d+)ms" v)  (Long/parseLong (second (re-matches #"(\d+)ms" v)))
      (re-matches #"(\d+)s" v)   (* 1000   (Long/parseLong (second (re-matches #"(\d+)s" v))))
      (re-matches #"(\d+)min" v) (* 60000  (Long/parseLong (second (re-matches #"(\d+)min" v))))
      :else nil)))

(defn- parse-statement-timeout
  "Recognise `SET statement_timeout = …` / `SET LOCAL statement_timeout
   TO …` / `RESET statement_timeout`. Returns the timeout in
   milliseconds (0 disables), or nil if the SQL is not a
   statement_timeout op.

   Implemented on top of cls/classify so the matcher cannot fire on a
   string literal that happens to contain the phrase
   `set statement_timeout`."
  [^String sql]
  (let [{:keys [kind var value]} (cls/classify sql)]
    (when (= "statement_timeout" var)
      (cond
        (= kind :reset) 0
        (= kind :set)   (when value (parse-statement-timeout-value value))))))

(def ^:private startup-non-settings
  "StartupMessage keys that are not session settings, or that are read
   on their own path (DateStyle, statement_timeout, client_encoding)."
  #{"user" "database" "options" "replication" "datestyle" "client_encoding"
    "statement_timeout"})

(defn- startup-settings
  "The session settings a StartupMessage carries: its own parameters
   (`TimeZone`, `application_name`, …) and each `-c name=value` in
   `options`, which is how PGOPTIONS arrives. Later wins, as in
   PostgreSQL, where `options` is applied after the parameters."
  [^java.util.Map startup-params]
  (let [params (for [[k v] startup-params
                     :let [k (str/lower-case (str k))]
                     :when (not (contains? startup-non-settings k))]
                 [k (str v)])
        opts (for [[_ k v] (re-seq #"(?i)-c\s*([a-z_][a-z0-9_.]*)=(\S+)"
                                   (str (.get startup-params "options")))
                   :let [k (str/lower-case k)]
                   :when (not (contains? startup-non-settings k))]
               [k v])]
    (vec (concat params opts))))

(defn- parse-startup-statement-timeout
  "Extract `-c statement_timeout=VALUE` from a StartupMessage options
   parameter. libpq/psql use this form for PGOPTIONS. Other startup options
   remain untouched and ignored by this compatibility layer."
  [^String options]
  (when options
    (when-let [[_ raw]
               (re-find #"(?i)(?:^|\s)-c\s*statement_timeout\s*=\s*([^\s]+)"
                        options)]
      (parse-statement-timeout-value raw))))

(defn- apply-temporal
  "Apply temporal + branch wrappers to a database based on session state.

   Precedence: commit-id wins over branch (pinning to a specific commit
   is a stronger assertion than \"head of some branch\"). Both are
   applied before the time-slice wrappers (as-of / since / history) so
   a client can, e.g., `SET datahike.branch = 'feature'` and then
   `SET datahike.as_of = '…'` to view that branch at a past point.

   `valid-at` is a separate (valid-time) axis routed through vt-aware
   secondary indices. It's composable with the tx-time axes — e.g.,
   `SET datahike.as_of = ... ; SET datahike.valid_at = ...` views the
   db at the tx-time of the first and filters secondary-index reads
   by the second.

   `branch` / `commit-id` are looked up via datahike.versioning's
   branch-as-db / commit-as-db. The input `db` param is the caller's
   starting point (usually `(d/db conn)`); when branch or commit-id is
   bound, we ignore that and read from the store instead.

   `per-stmt-override` (optional) is a map with the same shape as the
   relevant session-state keys, set by the SQL preprocessor when a
   statement carries an inline `FOR VALID_TIME …` or `FOR SYSTEM_TIME …`
   clause. Override values shadow session-state for the duration of
   this call only; session-state is unmodified. Supported override
   keys:
     `:valid-at <Date>`       — single-point pin (equivalent to
                                a session `SET datahike.valid_at`).
     `:valid-at :all`         — clear any session-scoped pin
                                (equivalent to `RESET datahike.valid_at`
                                for this statement).
     `:valid-between [a b]`   — interval pin (`d/valid-between`).
     `:as-of <Date>`          — tx-time pin (equivalent to a session
                                `SET datahike.as_of` / `system_at`).
     `:as-of :all`            — clear any session-scoped as-of
                                (equivalent to `RESET datahike.as_of`
                                for this statement)."
  ([db session-state]
   (apply-temporal db session-state nil))
  ([db session-state per-stmt-override]
   (let [base-state @session-state
         ;; Per-statement override shadows session-state. Special case:
         ;; `:{valid-at,as-of} :all` explicitly clears the marker for
         ;; this stmt.
         effective (cond-> base-state
                     per-stmt-override
                     (merge per-stmt-override)
                     (= :all (:valid-at per-stmt-override))
                     (dissoc :valid-at)
                     (= :all (:as-of per-stmt-override))
                     (dissoc :as-of))
         {:keys [as-of since history branch commit-id valid-at valid-between]}
         effective
         base (cond
                commit-id (versioning/commit-as-db (:store db) commit-id)
                branch    (versioning/branch-as-db (:store db) branch)
                :else     db)]
     (cond-> base
       history       (d/history)
       as-of         (d/as-of as-of)
       since         (d/since since)
       valid-at      (d/valid-at valid-at)
       valid-between (d/valid-between (first valid-between) (second valid-between))))))

(def ^:private datetime-ctx
  (delay @(requiring-resolve 'datahike.pg.sql.cast/datetime-ctx)))

(defn- parse-instant
  "A timestamp string to a `java.util.Date` for temporal queries, or a
   bare integer as a transaction id.

   The timestamp goes to the ported `timestamptz_in`, the same decoder
   a cast uses. This was `Instant/parse` with a `LocalDate/parse`
   fallback -- ISO-only, so `SET datahike.as_of = '2024-01-15 10:00:00'`
   was refused while the identical text in a cast was not."
  [^String s]
  (if (re-matches #"\d+" s)
    (Long/parseLong s)
    (try
      (carrier/->date-value (datetime-in/timestamptz-in
                             s (@datetime-ctx)))
      (catch Exception _
        (throw (ex-info "cannot parse temporal value"
                        {:error :invalid-text-representation
                         :type "timestamp"
                         :value s}))))))

;; ============================================================================
;; Prepared-statement support — thread cached parse result + bound params
;; into the execute dispatch via dynamic bindings.
;; ============================================================================

(def ^:private ^:dynamic *previous-prepared*
  "The analyzed statement explicitly supplied to a revalidation call."
  nil)

(def ^:private ^:dynamic *prepared-ddl-observer* nil)

(def ^:private ^:dynamic *cached-parsed*
  "When bound by executePrepared, the parsed sql/parse-sql result to
   reuse instead of re-parsing. Nil in the Simple Query path."
  nil)

(def ^:private ^:dynamic *cached-bound*
  "When bound by executePrepared alongside *cached-parsed*, a 1-indexed
   vector of decoded parameter values (element 0 unused). Applied to
   the parsed result via resolve-param-refs before dispatch."
  nil)

(def ^:private ^:dynamic *snapshot-db*
  "When bound (by FETCH from a cursor), replaces `(d/db conn)` at the
   top of `execute` so the SELECT runs against the cursor's frozen
   snapshot instead of whatever has committed since DECLARE. Nil on
   the normal Simple / Extended Query paths."
  nil)

(defn- command-needs-snapshot? [sql phase]
  ;; These are the supported statement families in analyze_requires_snapshot
  ;; and PlannedStmtRequiresSnapshot. Parse/Bind of a utility statement and
  ;; execution of that statement can have different snapshot requirements.
  (when-let [head (first (drop-while #(= ";" (:text %)) (cls/tokenize sql)))]
    (let [word (str/lower-case (:text head))]
      (if (= :execute phase)
        (not (contains? #{"begin" "start" "commit" "end" "rollback" "abort"
                          "savepoint" "release" "lock" "set" "reset" "show"
                          "fetch" "move" "listen" "notify" "unlisten" "checkpoint"}
                        word))
        (or (contains? #{"select" "table" "values" "with" "(" "insert" "update" "delete"
                         "merge" "declare" "explain" "call"} word)
            (and (= word "create")
                 (contains? #{:create-table-as :create-matview} (:kind (cls/classify sql)))))))))

(defn- acquire-first-snapshot! [conn tx-state session-state sql phase]
  (when (and (:snapshot-pending? @tx-state)
             (or (= :bind-parameters phase) (and sql (command-needs-snapshot? sql phase))))
    (if (and (transaction-snapshot? tx-state session-state) (empty? (:tx-buffer @tx-state)))
      (let [real-db (d/db conn)
            snapshot (apply-temporal real-db session-state)
            pin #(assoc % :speculative-db snapshot :begin-max-tx (:max-tx real-db)
                        :tx-buffer read-view/untracked-buffer)]
        ;; A savepoint preceding the first query shares the transaction
        ;; snapshot. ROLLBACK TO must not restore BEGIN's placeholder.
        (swap! tx-state #(-> (pin %)
                             (dissoc :snapshot-pending?)
                             (assoc :transaction-snapshot snapshot)
                             (update :savepoints (fn [points] (mapv pin points))))))
      (swap! tx-state dissoc :snapshot-pending?))))

(def ^:private ^:dynamic *portal-read-db*
  "A SELECT portal retains its Bind-time read view until it finishes."
  nil)

(defn- statement-read-db
  "Select a live or active transaction snapshot for alias input/output.
   A completed transaction may retain bookkeeping but no longer owns reads."
  ([conn tx-state session-state]
   (statement-read-db conn tx-state session-state nil))
  ([conn tx-state session-state override]
   (or *snapshot-db* *portal-read-db*
       (let [ts @tx-state]
         (if-let [speculative (when (:in-tx? ts) (:speculative-db ts))]
           (if override (apply-temporal speculative session-state override) speculative)
           (apply-temporal (d/db conn) session-state override))))))

(def ^:private ^:dynamic *nested-statement?*
  "True while a routine body runs one of its own statements. A `$n` in
   such a statement is a parameter OF THE ROUTINE, already in scope --
   not the unbound placeholder that the Simple Query path rejects with
   42P02."
  false)

(defn- same-committed-basis? [base prior ordinary-read?]
  ;; d/db can return a fresh DB object for the same commit. Both bases
  ;; come from this transaction's connection, before temporal selection.
  (or (identical? base prior)
      (and ordinary-read?
           (instance? datahike.db.DB prior)
           (instance? datahike.db.DB base)
           (= (:max-tx base) (:max-tx prior))
           (when-some [id (d/commit-id base)]
             (= id (d/commit-id prior))))))

(defn- fast-select-shape? [parsed]
  (and (= :select (:type parsed))
       (:query parsed) (seq (:find-aliases parsed))
       (nil? (:enriched-db parsed))
       (not (:execution-materialization? parsed))
       (not (:bound-working parsed))
       (not (:reparse-with-bound-params? parsed))
       (not (:runtime-subqueries? parsed))
       (nil? (:correlated-subqueries parsed))
       (nil? (:compound-exprs parsed))
       (nil? (:window-specs parsed))
       (nil? (:project-set parsed))
       (nil? (:for-update parsed))
       (not (:has-aggregates? parsed))
       (not (:has-distinct? parsed))
       (nil? (:limit parsed)) (nil? (:offset parsed))
       (nil? (:sql-limit parsed)) (nil? (:sql-offset parsed))
       (nil? (:sql-order-by parsed))
       (nil? (:sub-results parsed))
       (nil? (::temporal-override parsed))))

(defn- materialize-point-fallback [base buffer speculative]
  (try (read-view/materialize base buffer speculative)
       (catch Exception e
         (let [[code message fields] (errors/classify-exception e)]
           (throw (PgWireServer$PgProtocolException. code message fields))))))

(def ^:private ^:dynamic *point-view*
  "Frozen facts for this portal's compiled point read. General execution
   uses the complete command view retained with the portal."
  nil)

(defn- bind-point-view [base tx-state {:keys [tx-buffer speculative-db point-cache]} parsed]
  (when (and (fast-select-shape? parsed)
             (= :write (:schema-flexibility (dbi/-config base)))
             (identical? (:schema base) (:schema speculative-db)))
    (when-let [plan (read-view/point-plan parsed (:schema base))]
      (let [column (:column plan)
            [prior attr changes] point-cache
            changes (if (and (identical? tx-buffer prior) (= column attr))
                      changes
                      (let [index (read-view/column-changes tx-buffer speculative-db column)]
                        (swap! tx-state assoc :point-cache [tx-buffer column index])
                        index))]
        (when changes
          (read-view/->PointView base parsed plan changes
                                 (delay (materialize-point-fallback base tx-buffer speculative-db))))))))

(defn- refresh-read-view! [base tx-state {:keys [tx-buffer speculative-db read-view-cache] :as state} ordinary-read? parsed]
  (if (and (seq tx-buffer) (read-view/covered? tx-buffer))
    (let [[prior-db prior-buffer prior-view] read-view-cache]
      (if (and (identical? tx-buffer prior-buffer) (same-committed-basis? base prior-db ordinary-read?))
        prior-view
        (or (when (and parsed ordinary-read?) (bind-point-view base tx-state state parsed))
            (let [view (read-view/materialize base tx-buffer speculative-db)]
              (swap! tx-state assoc :read-view-cache [base tx-buffer view])
              view))))
    (do (rebase-onto! base tx-state) nil)))

(defn- reads-command-view? [sql]
  (let [head (some->> (cls/tokenize sql) (drop-while #(= ";" (:text %)))
                      first :text str/lower-case)]
    (and (contains? #{"select" "table" "values" "with" "(" "declare" "explain"} head)
         ;; Standalone sequence functions use their own session state and
         ;; durable reservation path. Rebasing the row buffer first can
         ;; raise a deferred COMMIT conflict before nextval reserves its value.
         (or (not= "select" head)
             (not (contains? #{:nextval :currval :lastval :setval}
                             (:kind (cls/classify sql))))))))

(defn- read-command-db
  "Select the command view. A parsed SELECT passes nil for SQL at Bind.
   Classify the first token only if a new commit might affect this read."
  ([conn tx-state session-state override sql]
   (read-command-db conn tx-state session-state override sql nil))
  ([conn tx-state session-state override sql parsed]
   (let [{:keys [in-tx? aborted? begin-max-tx speculative-db] :as state} @tx-state
         eligible? (and in-tx? (not aborted?) begin-max-tx
                        (not *snapshot-db*) (not *portal-read-db*) (not *nested-statement?*)
                        (not (transaction-snapshot? tx-state session-state))
                        (not (:origin-db speculative-db))
                        (not (:branch @session-state)) (not (:commit-id @session-state)))
         base (when eligible? (d/db conn))
         view (when (and base (> (long (:max-tx base)) (long begin-max-tx))
                         (or (nil? sql) (reads-command-view? sql)))
               ;; A rematerialized overlay has its own txInstant. Temporal
               ;; reads must retain their original basis selection semantics.
                (try (let [ordinary? (and (nil? override)
                                          (not-any? @session-state
                                                    [:as-of :since :history :valid-at :valid-between]))]
                       (refresh-read-view! base tx-state state ordinary? parsed))
                     (catch Exception e
                       (let [[code message fields] (errors/classify-exception e)]
                         (throw (PgWireServer$PgProtocolException. code message fields))))))]
     (if view
       (if override (apply-temporal view session-state override) view)
       (statement-read-db conn tx-state session-state override)))))

(defn- nested-executor
  "The `run a statement` primitive a routine body needs: this handler,
   this transaction, this session -- but with the CALLER's
   prepared-statement bindings cleared.

   `*cached-parsed*` is the one that matters. `executePrepared` binds it
   so `execute` reuses the plan instead of re-parsing, and it is
   dynamic, so it was still in scope when a plpgsql body ran its own
   statements: every nested statement re-ran the OUTER plan, which
   called the function again, which ran the statement again. A
   StackOverflowError, with the body's first statement repeating in the
   trace."
  [^PgWireServer$QueryHandler h]
  ;; One memo per OUTER statement, since that is how long this executor
  ;; lives. Re-parsing a body statement costs little (the translation
  ;; cache holds it) but handing `executePrepared` a FRESH parse each
  ;; time costs three times as much as handing it the same one:
  ;; 1.5ms against 0.55ms measured. A loop, or a function called once
  ;; per row, runs the same few statements over and over.
  (let [plans (atom {})]
    (fn [^String sql values oids]
      (binding [*previous-prepared* nil
                *cached-parsed* nil
                *cached-bound* nil
                *snapshot-db* nil
                *portal-read-db* nil
                *nested-statement?* true
                params/*bound-params* nil]
        (if (empty? values)
          (.execute h sql)
          ;; With values, the PREPARED path: the routine has rewritten
          ;; its variable references to `$n`, so the plan is the same
          ;; whatever they hold. Binding the values during translation
          ;; instead made every execution re-translate -- a body reading
          ;; one variable cost 11ms a call against 0.3ms for one reading
          ;; none.
          (let [k [sql (vec oids)]
                parsed (or (get @plans k)
                           (.parse h sql (int-array (map #(int (or % 0)) oids))))
                ;; ParamRefs are 1-indexed, so slot 0 is unused -- the
                ;; same shape the wire layer passes.
                bound (into-array Object (cons nil values))
                result (.executePrepared h parsed bound)]
            ;; A plan carries the db it was translated against, so it is
            ;; only reusable while that snapshot still describes the
            ;; database. A SELECT cannot change it; anything else can,
            ;; so the memo is dropped rather than reasoned about.
            (if (and (map? parsed) (= :select (:type parsed)))
              (swap! plans assoc k parsed)
              (reset! plans {}))
            result))))))

(def ^:private ^:dynamic *implicit-tx-group*
  "Wire group owning the implicit transaction. Simple Query groups end
   at the end of the message, extended groups end at Sync, and direct
   execution has no group."
  nil)

(defn- substitute-insert-source-params [source-plan fetch]
  (cond-> (update source-plan :source params/substitute-select-plan fetch)
    (get-in source-plan [:conflict-plan :set-params])
    (update-in [:conflict-plan :set-params]
               #(params/substitute-params % fetch))))

(defn- resolve-param-refs
  "Given a parsed result from sql/parse-sql and a 1-indexed `bound`
   vector (element 0 unused), return a parsed result with all
   ParamRef placeholders replaced by bound values.

   Applied at Execute time for prepared statements:
   - `:in-args` vector may contain ParamRef sentinels (one per `$N`
     the SELECT translator encountered).
   - `:tx-data` for INSERT may contain ParamRef at any depth.
   - `:sub-results` (UNION / INTERSECT / EXCEPT branches) are parsed
     independently, so ParamRefs live inside each branch's :in-args.
     Recurse so the set-op executor sees real values, not sentinels."
  [parsed bound]
  (let [fetch (fn [idx] (nth bound idx))]
    (cond-> parsed
      (contains? parsed :values-rows)
      (params/substitute-select-plan fetch)
      (contains? parsed :in-args)
      (update :in-args params/substitute-params fetch)
      (contains? parsed :tx-data)
      (update :tx-data params/substitute-params fetch)
      (contains? parsed :insert-candidates)
      (update :insert-candidates params/substitute-params fetch)
      (contains? parsed :insert-source)
      (update :insert-source substitute-insert-source-params fetch)
      (contains? parsed :secondary-candidate)
      (update :secondary-candidate params/substitute-params fetch)
      (contains? parsed :primary-range) (update :primary-range params/substitute-params fetch)
      (contains? parsed :secondary-order-candidate)
      (update :secondary-order-candidate params/substitute-params fetch)
      ;; A compound aggregate over a constant — `sum(x) / 2` — carries the
      ;; constant in the spec rather than in a column, and a rewritten
      ;; literal arrives here as a ParamRef like any other.
      (contains? parsed :sub-results)
      (update :sub-results
              (fn [subs]
                (mapv (fn [sub]
                        (cond-> sub
                          (contains? sub :in-args)
                          (update :in-args params/substitute-params fetch)))
                      subs)))
      ;; Parameterised recursive CTEs: each spec's :in-args carries the
      ;; ParamRef sentinels for the `$n` in its anchor/recursive body.
      ;; Substitute now so exec-select can re-run the rule with real values
      ;; (stmt/materialize-recursive-rows!).
      (contains? parsed :deferred-recursive-ctes)
      (update :deferred-recursive-ctes
              (fn [specs]
                (mapv (fn [spec]
                        (if (contains? #{:iterative :demand} (:kind spec))
                          ;; Iterative spec: params live in the anchor/recursive
                          ;; branches' :in-args.
                          (-> spec
                              (update-in [:anchor :in-args] #(when % (params/substitute-params % fetch)))
                              (update-in [:recursive :in-args] #(when % (params/substitute-params % fetch))))
                          (cond-> spec
                            (contains? spec :in-args)
                            (update :in-args params/substitute-params fetch))))
                      specs))))))

(defn- execution-local-plan?
  "True when a prepared parse contains data that belongs to one execution.

   `:execution-materialization?` is the producer contract.  The remaining
   predicates are the pre-existing refresh cases kept here while their
   producers migrate to that contract."
  [parsed]
  (or (:execution-materialization? parsed)
      (:reparse-with-bound-params? parsed)
      (and (:runtime-subqueries? parsed) (:enriched-db parsed))
      (:materialisation-params? parsed)
      (and (= :insert (:type parsed))
           (:insert-source parsed)
           (or (:enriched-db parsed)
               (get-in parsed [:insert-source :source :enriched-db])))))

(defn- coerce-bound-insert-candidates
  "Check all supplied input values before the first sequence or row trigger
   runs. Candidate preparation builds the writer operations from these rows."
  [parsed schema db]
  (if (and (= :insert (:type parsed)) (seq (:insert-candidates parsed)))
    (let [input-types (:input-types (row-constraint-plan db (:table parsed)))
          coerce-row (fn [row]
                       (reduce-kv
                        (fn [attrs attr value]
                          (if (or (= :db/id attr) (not (keyword? attr)) (nil? value))
                            attrs
                            (assoc attrs attr (stmt/coerce-insert-value value attr schema db
                                                                        (get input-types attr)))))
                        row row))]
      (update parsed :insert-candidates #(mapv coerce-row %)))
    parsed))

(declare session-nextval! restore-local-sequence-reservations!)

(defn- resolve-nextval-markers
  "Sibling pass to `resolve-param-refs`: walk `parsed`'s tx-data /
   in-args / sub-results and replace every `{:fn :nextval :seq-name S}`
   marker (emitted by translate-* for `nextval('s')` in VALUES / SET
   expressions) with the long produced by an actual nextval against
   the live conn.

   Runs after ParamRef substitution and before per-type dispatch so the
   markers never reach the transactor. Existing sequences reserve through the
   live CAS-retry path.  A sequence created by the current transaction is not
   globally addressable yet, so its reservations stay with that sequence
   generation and are committed atomically with its creation."
  [parsed conn tx-state session-state]
  (let [resolver (partial session-nextval! conn tx-state session-state)
        resolve #(params/resolve-nextvals! % resolver)]
    (cond-> parsed
      (contains? parsed :in-args)     (update :in-args resolve)
      (contains? parsed :tx-data)     (update :tx-data resolve)
      (contains? parsed :sub-results)
      (update :sub-results
              (fn [subs]
                (mapv (fn [sub]
                        (cond-> sub
                          (contains? sub :in-args) (update :in-args resolve)
                          (contains? sub :tx-data) (update :tx-data resolve)))
                      subs))))))

(def ^:private compat-presets
  "Named bundles for :compat. Each maps to a :silently-accept set
   that's merged on top of the caller's explicit set.

   :strict (default) — reject every unsupported DDL with SQLSTATE 0A000.
   :permissive       — authorization/RLS DDL that real ORMs emit but
                       has no meaning in our data model: GRANT, REVOKE,
                       POLICY, RLS, CREATE/DROP EXTENSION. Makes
                       Hibernate, Odoo, Alembic, Flyway, etc. boot
                       cleanly.
   :pg-dump          — superset of :permissive that also accepts the
                       extra DDL `pg_dump` emits for non-data schema
                       objects we don't model: triggers, functions,
                       procedures, aggregates, materialized views,
                       rules, operators, casts, languages, partition
                       attach/detach, partitioned parents (loaded as
                       plain empty tables), ALTER TYPE / ALTER DOMAIN
                       boilerplate. The data load + roundtrip still
                       work; advisory side-effects (audit triggers,
                       computed defaults driven by triggers) are lost.

   (COMMENT ON, LOCK TABLE, CREATE VIEW, CREATE INDEX and arbitrary
   SET vars are already silently accepted unconditionally — see
   catalog/system-query?.)"
  {:strict     #{}
   :permissive #{:grant :revoke :policy :rls :create-extension}
   :pg-dump    #{:grant :revoke :policy :rls :create-extension
                 :trigger :function :procedure :aggregate
                 :materialized-view :rule :operator :cast :language
                 :attach-partition :partitioned-table :alter-type :alter-domain
                 ;; non-ENUM CREATE TYPE forms (composite, range, base)
                 :type}})

(defn- resolve-silently-accept [{:keys [compat silently-accept]}]
  (let [preset (get compat-presets (or compat :strict))]
    (into (or preset #{}) (or silently-accept #{}))))

;; ============================================================================
;; System-type handlers
;; ----------------------------------------------------------------------------
;; Each handler takes a `ctx` map containing the closure-captured server
;; state (conn, session-id, the atoms) plus per-call context (sql, handler
;; self-reference) and a `parsed` map from sql/parse-sql (pre-classified,
;; with kind-specific fields merged in — :name, :args, :template, etc.).
;;
;; The dispatch in `.execute` builds the ctx once and delegates.
;; Moving the per-kind bodies out of the 1200-line reify lets each handler
;; be named, documented, and individually debuggable.
;; ============================================================================

(defn- single-row-result
  "Helper: one column, one row, one value of the given OID."
  [col-name ^long oid ^String value]
  (PgWireServer$QueryResult.
   (into-array String [col-name])
   (int-array [(types/oid->wire-int oid)])
   (into-array (Class/forName "[Ljava.lang.String;")
               [(into-array String [value])])
   "SELECT 1"))

;; ============================================================================
;; System-query result metadata
;; ============================================================================
;;
;; Each row-producing system-query (the classified :current-database, :now,
;; :version, …) ships a tiny metadata fragment here. `parse` calls
;; `system-result-metadata` once and stores the result on the parsed map as
;; `:metadata {:names [...] :oids [...]}`; `describeResult` reads it to emit
;; RowDescription during Extended Query's Describe phase. Without this,
;; Describe returns nil → NoData → pgjdbc aborts with "Received resultset
;; tuples, but no field structure for them" when Execute later sends DataRow.
;;
;; Execution stays lazy: the handle-* fns at their existing sites are the
;; source of truth for the values. This fn only names the *shape* — keeping
;; it pure lets us compute safely at parse time for side-effecting queries
;; (nextval, advisory locks, pg_sleep) too.
;;
;; Types with no rows (SET, BEGIN, COMMIT, DECLARE CURSOR, …) are absent from
;; the dispatch — returning nil there is correct because describeResult →
;; NoData is the protocol-legal response for a row-less command.
;;
;; OID 2278 is PG's `void` OID — functions like pg_advisory_lock return void.

(defn- show-metadata
  "SHOW has a per-setting shape: `SHOW tables` returns 3 columns, every
   other setting returns one. Mirrors `handle-show`'s cond."
  [parsed]
  (let [setting (or (:var parsed) "")]
    (if (= setting "tables")
      {:names ["Schema" "Name" "Owner"]
       :oids  [PgWireServer/OID_TEXT PgWireServer/OID_TEXT PgWireServer/OID_TEXT]}
      {:names [setting]
       :oids  [PgWireServer/OID_TEXT]})))

(defn- system-result-metadata
  "Return `{:names [...] :oids [...]}` for row-producing system queries,
   or nil for no-row system queries / types we don't describe. Covers the
   Extended Query Describe contract; must match the column shape each
   handle-* emits at Execute."
  [parsed]
  (case (:system-type parsed)
    :pg-backend-pid         {:names ["pg_backend_pid"]             :oids [PgWireServer/OID_INT4]}
    :txid-current           {:names ["txid_current"]               :oids [PgWireServer/OID_INT8]}
    :nextval                {:names ["nextval"]                    :oids [PgWireServer/OID_INT8]}
    :currval                {:names ["currval"]                    :oids [PgWireServer/OID_INT8]}
    :lastval                {:names ["lastval"]                    :oids [PgWireServer/OID_INT8]}
    :setval                 {:names ["setval"]                     :oids [PgWireServer/OID_INT8]}
    :set-config             {:names ["set_config"]                 :oids [PgWireServer/OID_TEXT]}
    ;; datahike.* branching / versioning functions. Multi-row results
    ;; (branches, parent_commits) still advertise a single-column row;
    ;; PG's protocol doesn't need per-row metadata, only per-column.
    :dh-branches            {:names ["branches"]                    :oids [PgWireServer/OID_TEXT]}
    :dh-current-branch      {:names ["current_branch"]              :oids [PgWireServer/OID_TEXT]}
    :dh-commit-id           {:names ["commit_id"]                   :oids [PgWireServer/OID_TEXT]}
    :dh-parent-commits      {:names ["parent_commits"]              :oids [PgWireServer/OID_TEXT]}
    :dh-create-branch       {:names ["create_branch"]               :oids [PgWireServer/OID_TEXT]}
    :dh-delete-branch       {:names ["delete_branch"]               :oids [PgWireServer/OID_TEXT]}
    :show                   (show-metadata parsed)
    nil))

(defn- describe-from-metadata
  "Turn `{:names :oids}` into a zero-row QueryResult for Describe."
  [{:keys [names oids]}]
  (PgWireServer$QueryResult.
   (into-array String names)
   (int-array (map types/oid->wire-int oids))
   (into-array (Class/forName "[Ljava.lang.String;") (make-array String 0 0))
   "SELECT 0"))

;; --- Prepared-statement handlers --------------------------------------------

(defn- result-description-signature
  [^PgWireServer$QueryResult result]
  (when result
    (let [names (vec (or (.columnNames result) (make-array String 0)))
          oids (vec (or (.columnOids result) (int-array 0)))
          typmods (if-let [tm (.columnTypmods result)]
                    (vec tm)
                    (vec (repeat (count names) -1)))]
      [names oids typmods])))

(defn- plan-sql-prepared
  "Parse one SQL-level PREPARE template under a stable schema/session token."
  [^PgWireServer$QueryHandler handler template declared-param-oids previous]
  (loop []
    (let [before (.planCacheToken handler)
          ;; The template's `$1` is a placeholder in a TEMPLATE, bound
          ;; later by EXECUTE -- not a wire parameter of the PREPARE
          ;; itself. In the extended protocol the PREPARE arrives with
          ;; its own (empty) bind list, and that binding was still in
          ;; scope here, so `$1` resolved against it and
          ;; `PREPARE q(int) AS SELECT $1` died with an
          ;; IndexOutOfBoundsException. The caller's bindings have no
          ;; business in a nested parse -- the same rule
          ;; `nested-executor` exists for.
          param-oids (int-array (map int declared-param-oids))
          parsed (binding [params/*bound-params* nil]
                   (if previous
                     (.reparse handler template param-oids previous)
                     (.parse handler template param-oids)))
          description (.describeResult handler parsed)
          described-oids (vec (some-> (.describeParams handler parsed)))
          arity (max (count declared-param-oids)
                     (count described-oids)
                     (long (or (:param-count parsed) 0)))
          effective-oids (mapv (fn [i]
                                 (or (nth declared-param-oids i nil)
                                     (nth described-oids i nil)
                                     types/oid-text))
                               (range arity))
          after (.planCacheToken handler)]
      (if (= before after)
        {:parsed parsed
         :analyzed-sql (or (get-in parsed [:prepared-analysis :source]) template)
         :result-signature (result-description-signature description)
         ;; For pg_prepared_statements. Both come from what the wire
         ;; layer would tell the client at Describe, so the view cannot
         ;; disagree with what the client was told.
         ;;
         ;; `some->`, because a statement with no result columns -- an
         ;; INSERT, which is what a PREPAREd statement usually is --
         ;; describes as nil, and reading a field off it threw inside
         ;; PREPARE. The statement was then never stored and EXECUTE
         ;; answered nil, far from the cause.
         :param-oids effective-oids
         :result-oids (vec (some-> description (.-columnOids)))
         :plan-token after}
        (recur)))))

(defn- handle-prepare
  "PREPARE name [(types)] AS sql — classify extracts :name and :template."
  [{:keys [sql-prepared handler sql db]} parsed]
  (let [pname (:name parsed)
        tmpl  (:template parsed)
        arg-types (:arg-types parsed)]
    ;; A name already prepared is 42P05. This overwrote it silently, so
    ;; a client that re-prepares under a name it already holds -- which
    ;; PostgreSQL refuses, and which the suite tests for -- got the
    ;; SECOND statement's plan under the first one's name.
    (when (and pname (contains? @sql-prepared pname))
      (throw (ex-info (str "prepared statement \"" pname "\" already exists")
                      {:error :duplicate-prepared-statement
                       :sqlstate "42P05"})))
    (if (and pname tmpl)
      (let [declared-oids (mapv #(regoid/type-oid db %) (or arg-types []))
            plan (plan-sql-prepared handler tmpl declared-oids nil)
            effective-oids (:param-oids plan)
            arity (count effective-oids)]
        (swap! sql-prepared assoc pname
               (assoc plan
                      :sql tmpl
                      :declared-arg-types arg-types
                      :declared-arg-oids declared-oids
                      :effective-param-oids effective-oids
                      :arity arity
                        ;; pg_prepared_statements.statement is the
                        ;; whole query string the client SUBMITTED --
                        ;; PostgreSQL's debug_query_string, semicolon
                        ;; and sibling statements included -- not the
                        ;; template that EXECUTE runs, and not this one
                        ;; statement either.
                        ;; pg_prepared_statements.statement is the
                        ;; whole query string the client SUBMITTED --
                        ;; PostgreSQL's debug_query_string, semicolon
                        ;; and sibling statements included -- not the
                        ;; template that EXECUTE runs, and not this one
                        ;; statement either.
                      :source-sql (or params/*query-string* sql)
                      :prepare-time (java.util.Date.)))
        (empty-result "PREPARE"))
      (error-result "PREPARE: syntax error" "42601"))))

(defn- check-prepared-arg-cast!
  [db source-oid target-oid untyped? index]
  (when (and (not untyped?)
             (not (pgs/assignment-cast-exists? db source-oid target-oid)))
    (throw (ex-info (str "parameter $" index " of type "
                         (types/format-type source-oid -1)
                         " cannot be coerced to the expected type "
                         (types/format-type target-oid -1))
                    {:sqlstate "42804" :error :datatype-mismatch}))))

(declare coerce-prepared-arg)

(defn- execute-arg-untyped?
  [sql]
  (oid/untyped-literal? (params/unwrap-scalar-parens (CCJSqlParserUtil/parseExpression sql))))

(defn- prepared-arg-shape
  [parsed arg]
  (let [source-oid (or (first (visible-item-oids parsed))
                       (first (effective-item-oids parsed))
                       (get-in parsed [:metadata :oids 0])
                       types/oid-text)]
    {:source-oid source-oid
     ;; Constant-only SELECT plans currently omit resolution OIDs for both a
     ;; bare UNKNOWN literal and an explicit `::text` cast. Consult the owned
     ;; one-expression AST to preserve that phase distinction.
     :unknown? (execute-arg-untyped? arg)}))

(defn- evaluate-prepared-args
  "Analyze every SQL-level EXECUTE argument before running any, then evaluate
   and assignment-coerce them left-to-right. A conversion failure stops before
   later volatile expressions, and a repeated template parameter still reuses
   the single value produced for its one argument."
  [db ^PgWireServer$QueryHandler handler args target-oids]
  (when (seq args)
    (when (some (fn [arg]
                  (some #(and (= :ident (:type %))
                              (= "select" (str/lower-case (:text %))))
                        (cls/tokenize-all arg)))
                args)
      ;; Reject before translating the wrapper SELECT: lowering a subquery may
      ;; materialize it, but PostgreSQL never evaluates EXECUTE subqueries.
      (throw (ex-info "cannot use subquery in EXECUTE parameter"
                      {:sqlstate "0A000" :error :feature-not-supported})))
    (let [plans (mapv (fn [arg]
                        (binding [*previous-prepared* nil
                                  *cached-parsed* nil
                                  *cached-bound* nil
                                  *nested-statement?* true
                                  params/*bound-params* nil]
                          (.parse handler (str "SELECT " arg) (int-array 0))))
                      args)
          _ (doseq [plan plans]
              (when (= :error (:type plan))
                (throw (ex-info (or (:message plan) "EXECUTE parameter could not be parsed")
                                {:sqlstate (or (:sqlstate plan) "42601")
                                 :error :execute-parameter})))
              (when (seq (:project-set plan))
                (throw (ex-info "set-returning functions are not allowed in EXECUTE parameters"
                                {:sqlstate "0A000" :error :feature-not-supported})))
              (when (or (:runtime-subqueries? plan)
                        (:correlated-subqueries plan)
                        (:execution-materialization? plan))
                (throw (ex-info "cannot use subquery in EXECUTE parameter"
                                {:sqlstate "0A000" :error :feature-not-supported}))))
          shapes (mapv prepared-arg-shape plans args)
          _ (doseq [i (range (count args))]
              (let [{:keys [source-oid unknown?]} (nth shapes i)]
                (check-prepared-arg-cast! db source-oid
                                          (nth target-oids i types/oid-text)
                                          unknown? (inc i))))]
      (loop [i 0, values []]
        (if (= i (count plans))
          {:values values}
          (let [plan (nth plans i)
                result (binding [*previous-prepared* nil
                                 *cached-parsed* nil
                                 *cached-bound* nil
                                 *nested-statement?* true
                                 params/*bound-params* nil]
                         (.executePrepared handler plan (object-array [nil])))]
            (if (.error ^PgWireServer$QueryResult result)
              {:result result}
              (let [rows (.rows ^PgWireServer$QueryResult result)]
                (when-not (= 1 (alength rows))
                  (throw (ex-info "EXECUTE parameter expression returned a set"
                                  {:sqlstate "0A000" :error :feature-not-supported})))
                (let [{:keys [source-oid unknown?]} (nth shapes i)
                      value (aget ^objects (aget rows 0) 0)
                      coerced (coerce-prepared-arg
                               db value source-oid
                               (nth target-oids i types/oid-text)
                               unknown? (inc i))]
                  (recur (inc i) (conj values coerced)))))))))))

(defn- parse-timestamp-param [text oid]
  (sql-cast/cast-scalar text (types/oid->pg-name oid) {:prefer-local-datetime? true}))

(defn- coerce-prepared-arg
  "Read one evaluated EXECUTE argument through its prepared parameter type's
   text input function after checking PostgreSQL assignment compatibility."
  [db value source-oid target-oid untyped? index]
  (when (some? value)
    (check-prepared-arg-cast! db source-oid target-oid untyped? index))
  (letfn [(input-value [text oid]
            (cond
              (#{types/oid-timestamp types/oid-timestamptz} oid) (parse-timestamp-param text oid)
              (types/array-oid->element-oid oid)
              (pg-arr/from-pg-text text (types/oid->elem-kw (types/array-oid->element-oid oid)))
              (input/parser oid) (input/parse oid text)
              :else text))
          (cast-leaves [tree source-element-oid target-element-oid]
            (mapv (fn [item]
                    (if (sequential? item)
                      (cast-leaves item source-element-oid target-element-oid)
                      (sql-cast/cast-scalar
                       item (types/oid->pg-name target-element-oid)
                       {:explicit? false :src-oid source-element-oid})))
                  tree))]
    (cond
      (nil? value) nil
      untyped? (input-value value target-oid)
      (types/array-oid->element-oid target-oid)
      (let [source-element-oid (types/array-oid->element-oid source-oid)
            target-element-oid (types/array-oid->element-oid target-oid)
            source-array (input-value value source-oid)]
        (pg-arr/array (types/oid->elem-kw target-element-oid)
                      (cast-leaves (:elements source-array)
                                   source-element-oid target-element-oid)
                      (:dims source-array) (:lbounds source-array)))
      :else
      (let [source-value (input-value value source-oid)]
        (sql-cast/cast-scalar source-value (types/oid->pg-name target-oid)
                              {:explicit? false :src-oid source-oid :prefer-local-datetime? true})))))

(defn- invoke-sql-prepared
  "Find and revalidate a session plan, then evaluate each SQL EXECUTE argument
   once before passing the plan and coerced values to the caller."
  [{:keys [db sql-prepared handler]} parsed execute]
  (let [pname (:name parsed)
        args-text (:args-text parsed)
        rec (when pname (get @sql-prepared pname))]
    (if-not rec
      (error-result (str "prepared statement \"" pname "\" does not exist") "26000")
      (let [rec (if (= (:plan-token rec) (.planCacheToken ^PgWireServer$QueryHandler handler))
                  rec
                  (let [replanned (plan-sql-prepared handler (:sql rec)
                                                     (:declared-arg-oids rec)
                                                     (:parsed rec))]
                    (when (not= (:result-signature rec) (:result-signature replanned))
                      (throw (ex-info "cached plan must not change result type"
                                      {:sqlstate "0A000"})))
                    (let [updated (merge rec replanned)]
                      (swap! sql-prepared assoc pname updated)
                      updated)))
            args (parse-execute-args args-text)
            arity (:arity rec)]
        (if (not= arity (count args))
          (error-result (str "wrong number of parameters for prepared statement \""
                             pname "\"")
                        "42601")
          (let [{^PgWireServer$QueryResult evaluated :result
                 values :values}
                (evaluate-prepared-args db handler args (:effective-param-oids rec))]
            (if (and evaluated (.error evaluated))
              evaluated
              (execute rec (or values [])))))))))

(defn- handle-execute-prepared
  [{:keys [handler] :as ctx} parsed]
  (invoke-sql-prepared ctx parsed
                       (fn [rec values]
                         (.executePrepared ^PgWireServer$QueryHandler handler
                                           (:parsed rec) (into-array Object (cons nil values))))))

(defn- handle-deallocate
  "DEALLOCATE [PREPARE] name | DEALLOCATE ALL"
  [{:keys [sql-prepared]} parsed]
  (cond
    (:all? parsed)
    (do (reset! sql-prepared {})
        (empty-result "DEALLOCATE ALL"))
    (:name parsed)
    ;; An unknown name is 26000. `dissoc` is silent on a missing key, so
    ;; this answered DEALLOCATE for a statement that was never prepared
    ;; -- and a client checking that its cleanup worked learned nothing.
    (if (contains? @sql-prepared (:name parsed))
      (do (swap! sql-prepared dissoc (:name parsed))
          (empty-result "DEALLOCATE"))
      (error-result (str "prepared statement \"" (:name parsed)
                         "\" does not exist")
                    "26000"))
    :else
    (error-result "DEALLOCATE: syntax error" "42601")))

;; --- Cursor handlers --------------------------------------------------------

(defn- handle-declare-cursor
  "DECLARE name [NO SCROLL|SCROLL] CURSOR [WITH HOLD] FOR select.
   Defer materialization: stash the SELECT and probe column metadata via
   LIMIT 0. Each FETCH rewrites the stored query's LIMIT/OFFSET so cursors
   over million-row tables never realize all rows at once.

   Parse the probe and all FETCH pages against the DECLARE command's
   snapshot, which includes this transaction's earlier writes."
  [{:keys [db tx-state cursors handler]} parsed]
  (let [cname (:name parsed)
        cquery (:inner-sql parsed)]
    (cond
      (not (:in-tx? @tx-state))
      (error-result "DECLARE CURSOR can only be used in transaction blocks" "25P01")

      (:with-hold? parsed)
      (error-result "DECLARE CURSOR WITH HOLD is not supported" "0A000")

      ;; A name already declared is 42P03. This overwrote it silently,
      ;; so a second DECLARE replaced the first cursor's query under its
      ;; name and the reads that followed came from the wrong one.
      (and cname (contains? @cursors cname))
      (error-result (str "cursor \"" cname "\" already exists") "42P03")

      (and cname cquery)
      ;; The probe reads only the column shape. A query whose row cap
      ;; cannot be folded has to run as written to get it.
      (let [probe-sql (or (rewrite-cursor-page cquery 0 0) cquery)
            bound (vec (or *cached-bound* [nil]))
            declared (:declared-param-oids parsed)
            nparams (long (reduce max 0 (keys declared)))
            param-oids (int-array
                        (map #(int (get declared % 0))
                             (range 1 (inc nparams))))
            ;; A prepared DECLARE reaches this handler with the outer plan.
            ;; Parse the inner SELECT as a separate prepared statement: using
            ;; the outer plan recurses, while dropping the prepared context
            ;; loses $N values. FETCH repeats this for its LIMIT/OFFSET page
            ;; and applies the same bound values without textual interpolation.
            probe (binding [*snapshot-db* db]
                    (let [probe-parsed (.parse ^PgWireServer$QueryHandler handler
                                               probe-sql param-oids)]
                      (.executePrepared ^PgWireServer$QueryHandler handler
                                        probe-parsed (object-array bound))))]
        (if (.error ^PgWireServer$QueryResult probe)
          probe
          (do (swap! cursors assoc cname
                     {:sql     cquery
                      ;; For pg_cursors, which reports the SUBMITTED
                      ;; query string and when the cursor was declared,
                      ;; not the SELECT that FETCH rewrites.
                      :source-sql (or params/*query-string* cquery)
                      :created-at (java.util.Date.)
                      ;; What pg_cursors reports is what this cursor
                      ;; can actually do, not what was asked for: only
                      ;; a SCROLL cursor keeps the rows behind it, and
                      ;; a FETCH here answers only in text, whatever
                      ;; BINARY was written.
                      :scrollable? (boolean (:scroll? parsed))
                      :binary?     false
                      :holdable?   (boolean (:with-hold? parsed))
                      :bound   bound
                      :param-oids (vec param-oids)
                      :columns (vec (.columnNames ^PgWireServer$QueryResult probe))
                      :oids    (vec (.columnOids ^PgWireServer$QueryResult probe))
                      :snap    db
                      ;; How many rows the UNDERLYING query has yielded
                      ;; so far, i.e. the OFFSET the next underlying
                      ;; page starts at -- NOT how many the client has
                      ;; been given. `buf` holds the read-ahead surplus.
                      ;; `buf` holds rows base+1 .. pos of the
                      ;; underlying result. A NO SCROLL cursor drops
                      ;; rows once the client is past them, advancing
                      ;; `base`; a SCROLL cursor keeps every row it has
                      ;; read, which is what lets it go back.
                      :pos     (atom 0)
                      :base    (atom 0)
                      :buf     (atom [])
                      :done?   (atom false)
                      ;; Where the CLIENT stands, as PostgreSQL counts
                      ;; it: 0 before the first row, k on row k, and
                      ;; one past the last row once it has run off the
                      ;; end. `current` is the row it is ON, if any --
                      ;; what `FETCH 0` and `FETCH RELATIVE 0` return.
                      :cpos    (atom 0)
                      :current (atom nil)})
              (empty-result "DECLARE CURSOR"))))

      :else
      (error-result "DECLARE: syntax error" "42601"))))

(defn- cursor-fill!
  "Read underlying pages into the cursor's buffer until it reaches row
   `upto` of the underlying result (negative = everything) or the query
   is exhausted.

   Each underlying page is a fresh `OFFSET pos LIMIT chunk` execution
   against the cursor's frozen snapshot, and the chunk GROWS
   GEOMETRICALLY. That growth is the whole point. With a fixed chunk
   equal to the client's page size, reading N rows in pages of n costs
   N/n executions whose offsets sum to O(N^2/n) -- measured at 41.0s
   for 20k rows at postgres_fdw's page size of 100, and 139.8s with an
   ORDER BY, against 287ms for the same rows in one shot. Doubling
   makes the offsets a geometric series, so the total work is O(N).

   Growing rather than materialising everything at the first FETCH is
   what keeps a client that peeks at ten rows from paying for the whole
   relation: the first chunk is only as large as it asked for. A query
   whose own row cap cannot be folded into a page (see
   `rewrite-cursor-page`) is the exception: it runs once, whole."
  [{:keys [handler]} rec ^long upto]
  (let [pos-atom (:pos rec)
        buf-atom (:buf rec)
        done-atom (:done? rec)]
    (loop []
      (when (and (not @done-atom)
                 (or (neg? upto) (< (long @pos-atom) upto)))
        (let [start @pos-atom
              ;; At least what is still missing, and at least twice what
              ;; the underlying query has already produced.
              missing (if (neg? upto) 0 (- upto start))
              chunk (max missing 1 (* 2 start))
              paged (rewrite-cursor-page (:sql rec) start chunk)
              result (binding [*snapshot-db* (:snap rec)]
                       (let [page-parsed (.parse ^PgWireServer$QueryHandler handler
                                                 (or paged (:sql rec))
                                                 (int-array (map types/oid->wire-int
                                                                 (:param-oids rec))))]
                         (.executePrepared ^PgWireServer$QueryHandler handler
                                           page-parsed
                                           (object-array (:bound rec)))))]
          (if (.error ^PgWireServer$QueryResult result)
            result
            (let [rows (.rows ^PgWireServer$QueryResult result)
                  nret (alength rows)]
              (reset! pos-atom (+ start nret))
              (swap! buf-atom into (seq rows))
              ;; A short page means the underlying query is spent. The
              ;; user's own LIMIT is already folded into the rewrite, so
              ;; this also stops at their cap.
              (when (or (nil? paged) (< nret chunk)) (reset! done-atom true))
              (recur))))))))

(defn- cursor-row
  "Row k (1-based) of the underlying result, if the buffer holds it."
  [rec ^long k]
  (let [i (- k (long @(:base rec)) 1)
        buf @(:buf rec)]
    (when (and (>= i 0) (< i (count buf)))
      (nth buf i))))

(defn- cursor-land!
  "Put the client on row `k`: 0 is before the first row, past the end is
   one past the last. Then let a NO SCROLL cursor forget what is behind
   it -- every row but the one it is on."
  [rec ^long k]
  (let [k (cond (<= k 0) 0
                (and @(:done? rec) (> k (long @(:pos rec)))) (inc (long @(:pos rec)))
                :else k)
        row (when (pos? k) (cursor-row rec k))]
    (reset! (:cpos rec) k)
    (reset! (:current rec) row)
    (when-not (:scrollable? rec)
      (let [keep-from (max 0 (dec k))
            drop-n (- keep-from (long @(:base rec)))]
        (when (pos? drop-n)
          (swap! (:buf rec) #(vec (drop drop-n %)))
          (swap! (:base rec) + drop-n))))
    k))

(defn- cursor-backward-error []
  (classified-error "" (ex-info "cursor can only scan forward"
                                {:sqlstate "55000"
                                 :hint "Declare it with SCROLL option to enable backward scan."})))

(defn- cursor-move!
  "Carry out FETCH/MOVE's direction. Returns {:rows [...] :moved n} --
   `moved` being what MOVE's tag reports -- or a QueryResult on error.

   A NO SCROLL cursor does not keep the rows behind it, so anything that
   would move it back raises PostgreSQL's own 55000 for that case.
   PostgreSQL itself lets a cursor declared without either keyword go
   back when its plan happens to allow it, and its documentation tells
   applications not to rely on that; here such a cursor is NO SCROLL."
  [ctx rec parsed]
  (let [direction (:direction parsed)
        all? (:all? parsed)
        cnt (:count parsed)
        here (long @(:cpos rec))
        scroll? (:scrollable? rec)
        filled (fn [^long upto]
                 (let [f (cursor-fill! ctx rec upto)]
                   (when (and f (.error ^PgWireServer$QueryResult f)) f)))
        ;; The ABSOLUTE family: land on one row, answer it if it exists.
        goto (fn [^long target]
               (if (and (< target here) (not scroll?))
                 (cursor-backward-error)
                 (or (filled (max target 0))
                     (let [k (cursor-land! rec target)
                           r @(:current rec)]
                       (if (and r (= k target))
                         {:rows [r] :moved 1}
                         {:rows [] :moved 0})))))
        ;; The FORWARD/BACKWARD family: every row passed is answered.
        ;; `n` negative = ALL.
        step (fn [backward? ^long n]
               (cond
                 (and backward? (not scroll?) (not (zero? n)))
                 (cursor-backward-error)
                 (zero? n)
                 (if-let [r @(:current rec)]
                   {:rows [r] :moved 1}
                   {:rows [] :moved 0})
                 backward?
                 (let [lo (if (neg? n) 1 (max 1 (- here n)))
                       ks (range (dec here) (dec lo) -1)
                       rows (vec (keep #(cursor-row rec %) ks))]
                   (cursor-land! rec (if (neg? n) 0 (- here n)))
                   {:rows rows :moved (count rows)})
                 :else
                 (or (filled (if (neg? n) -1 (+ here n)))
                     (let [hi (if (neg? n) (long @(:pos rec)) (min (+ here n) (long @(:pos rec))))
                           rows (vec (keep #(cursor-row rec %) (range (inc here) (inc hi))))]
                       (cursor-land! rec (if (and (pos? n) (= hi (+ here n)))
                                           hi
                                           (inc (long @(:pos rec)))))
                       {:rows rows :moved (count rows)}))))
        signed (fn [^long n] (if (neg? n) (step true (- n)) (step false n)))]
    (case direction
      "first" (goto 1)
      "last" (or (filled -1) (goto (long @(:pos rec))))
      "absolute" (let [k (long (or cnt 0))]
                   (if (neg? k)
                     (or (filled -1) (goto (+ (long @(:pos rec)) 1 k)))
                     (goto k)))
      "relative" (goto (+ here (long (or cnt 0))))
      "prior" (step true 1)
      "backward" (cond all? (step true -1)
                       cnt (signed (- (long cnt)))
                       :else (step true 1))
      ;; NEXT, FORWARD, ALL, or a bare count
      (cond all? (step false -1)
            (= "next" direction) (step false 1)
            cnt (signed (long cnt))
            :else (step false 1)))))

(defn- handle-fetch-cursor
  "FETCH [direction] [count] [FROM|IN] name."
  [ctx parsed]
  (let [{:keys [cursors]} ctx
        cname (:name parsed)
        rec (when cname (get @cursors cname))]
    (if-not rec
      (error-result (str "cursor \"" cname "\" does not exist") "34000")
      (let [r (cursor-move! ctx rec parsed)]
        (if (instance? PgWireServer$QueryResult r)
          r
          (let [page (:rows r)]
            (PgWireServer$QueryResult.
             (into-array String (:columns rec))
             (int-array (map types/oid->wire-int (:oids rec)))
             (into-array (Class/forName "[Ljava.lang.String;") page)
             (str "FETCH " (count page)))))))))

(defn- handle-close-cursor
  "CLOSE (name | ALL)"
  [{:keys [cursors]} parsed]
  (cond
    (:all? parsed)
    (do (reset! cursors {})
        (empty-result "CLOSE ALL"))
    (:name parsed)
    (do (swap! cursors dissoc (:name parsed))
        (empty-result "CLOSE CURSOR"))
    :else
    (error-result "CLOSE: syntax error" "42601")))

(defn- handle-move-cursor
  "MOVE repositions without returning rows, and its tag counts the rows
   it actually passed. MOVE ALL from the start of a NO SCROLL cursor
   runs a count-query against the cursor snapshot rather than reading
   every row."
  [{:keys [cursors handler] :as ctx} parsed]
  (let [cname (:name parsed)
        rec (when cname (get @cursors cname))]
    (cond
      (not rec)
      (error-result (str "cursor \"" cname "\" does not exist") "34000")

      (and (:all? parsed) (contains? #{nil "forward"} (:direction parsed))
           (not (:scrollable? rec))
           (zero? (long @(:pos rec))))
      (let [count-sql (str "SELECT count(*) FROM (" (:sql rec) ") _subq")
            ;; Through `*statement-handler*`, not the handler directly.
            ;; The caller's `*cached-parsed*` is still in scope, so a
            ;; bare `.execute` re-runs the OUTER plan -- this MOVE --
            ;; which runs this branch again, until the stack ends and
            ;; the connection dies. The fourth caller to make this
            ;; mistake; `nested-executor` exists for it.
            result (binding [*snapshot-db* (:snap rec)]
                     (if-let [run params/*statement-handler*]
                       (run count-sql [] [])
                       (.execute ^PgWireServer$QueryHandler handler count-sql)))]
        (if (.error ^PgWireServer$QueryResult result)
          result
          (let [rows (.rows ^PgWireServer$QueryResult result)
                total (if (pos? (alength rows))
                        (try (Long/parseLong (first (aget rows 0)))
                             (catch Throwable _ 0))
                        0)]
            (reset! (:buf rec) [])
            (reset! (:base rec) total)
            (reset! (:pos rec) total)
            (reset! (:done? rec) true)
            (reset! (:cpos rec) (inc (long total)))
            (reset! (:current rec) nil)
            (empty-result (str "MOVE " total)))))

      :else
      (let [r (cursor-move! ctx rec parsed)]
        (if (instance? PgWireServer$QueryResult r)
          r
          (empty-result (str "MOVE " (:moved r))))))))

(defn- handle-begin
  [{:keys [conn tx-state session-state temp-tables]} parsed]
  (if (:in-tx? @tx-state)
    (do
      ;; BEGIN later in a Simple Query promotes its implicit block. Keep
      ;; the staged work and hand ownership of the commit to the client.
      (when (:implicit? @tx-state)
        (swap! tx-state assoc :implicit? false)
        (guc/begin! session-state))
      (tag-tx-status (empty-result "BEGIN") tx-state))
    (let [real-db (d/db conn)]
      (swap! tx-state assoc
             :in-tx? true :aborted? false :tx-buffer [] :snapshot-pending? true
             :transaction-time datetime-in/*transaction-time*
             :tx-options {}
             :ddl-version 0
             ;; `BEGIN ISOLATION LEVEL X` pins the tx's level (classify
             ;; supplies :isolation); nil means inherit the session
             ;; default — effective-isolation handles the fallback.
             :isolation (:isolation parsed)
             :read-only? (if (contains? parsed :read-only?)
                           (:read-only? parsed)
                           (boolean (:read-only? @session-state)))
             :speculative-db (apply-temporal real-db session-state)
             ;; Snapshot :max-tx at BEGIN so COMMIT can detect concurrent
             ;; writes by other sessions (emits 40001 serialization_failure
             ;; — the code Odoo/ORMs retry on).
             :begin-max-tx (:max-tx real-db)
             :eid->tempid {} :savepoints []
             :local-sequence-reservations {}
             :local-sequence-generations {}
             :local-sequence-identities #{}
             :temp-tables-before @temp-tables)
      (guc/begin! session-state)
      (tag-tx-status (empty-result "BEGIN") tx-state))))

(defn- open-implicit-tx!
  "Open an IMPLICIT transaction (no client BEGIN) for a write that lands
   outside an explicit block, so the rest of its message group runs in
   the same speculative transaction and commits/rolls-back atomically at
   the group boundary (commitImplicit). Same shape as handle-begin but
   tagged :implicit? — the difference is who commits it (the wire layer
   at Sync, not a client COMMIT). See doc/design-alignment.md."
  [{:keys [conn tx-state session-state temp-tables]}]
  (let [real-db (d/db conn)]
    (swap! tx-state assoc
           :in-tx? true :implicit? true :aborted? false :isolation nil
           :tx-buffer (if (or (= :simple *implicit-tx-group*)
                              (transaction-snapshot? tx-state session-state))
                        read-view/untracked-buffer [])
           :transaction-time datetime-in/*transaction-time*
           :tx-options {}
           :ddl-version 0
           :read-only? (boolean (:read-only? @session-state))
           :speculative-db (apply-temporal real-db session-state)
           :begin-max-tx (:max-tx real-db)
           :eid->tempid {} :savepoints []
           :local-sequence-reservations {}
           :local-sequence-generations {}
           :local-sequence-identities #{}
           :temp-tables-before @temp-tables)))

(defn- handle-savepoint
  "Savepoint names are unique within a tx but may be reused after RELEASE.
   Outside a tx PG raises 25P01."
  [{:keys [tx-state temp-tables session-state]} parsed]
  (let [name (:name parsed)]
    (if-not (:in-tx? @tx-state)
      (error-result "SAVEPOINT can only be used in transaction blocks" "25P01")
      (do (guc/savepoint! session-state name)
          (swap! tx-state update :savepoints (fnil conj [])
                 {:name name
                  :speculative-db (:speculative-db @tx-state)
                  :tx-buffer (:tx-buffer @tx-state)
                  :tx-options (:tx-options @tx-state)
                  :eid->tempid (:eid->tempid @tx-state)
                  :local-sequence-generations (:local-sequence-generations @tx-state)
                  :local-sequence-identities (:local-sequence-identities @tx-state)
                  :owned-locks (:owned-locks @tx-state)
                  :advisory-holds (locks/transaction-holds (:session-id @tx-state))
                  :ddl-version (:ddl-version @tx-state)
                  :temp-tables @temp-tables
                  ;; The conflict watermark travels WITH the snapshot: a
                  ;; rebase after this savepoint advances begin-max-tx, and
                  ;; ROLLBACK TO must restore the old value — otherwise the
                  ;; resurrected older speculative-db pairs with a newer
                  ;; watermark and concurrent commits in between escape the
                  ;; commit conflict check (lost update).
                  :begin-max-tx (:begin-max-tx @tx-state)})
          (empty-result "SAVEPOINT")))))

(defn- handle-release-savepoint
  "RELEASE SAVEPOINT name — discards the named savepoint and any more
   recent. Row locks acquired since the savepoint become part of the
   outer scope (NOT released). PG raises 3B001 if name isn't active."
  [{:keys [tx-state session-state]} parsed]
  (let [name (:name parsed)
        stack (:savepoints @tx-state)
        idx (when (and name (seq stack))
              (->> stack
                   (keep-indexed (fn [i sp] (when (= (:name sp) name) i)))
                   last))]
    (cond
      (not (:in-tx? @tx-state))
      (error-result "RELEASE SAVEPOINT can only be used in transaction blocks"
                    "25P01")
      (nil? idx)
      (do (swap! tx-state assoc :aborted? true)
          (error-result (str "savepoint \"" name "\" does not exist") "3B001"))
      :else
      (do (swap! tx-state update :savepoints subvec 0 idx)
          (guc/release-savepoint! session-state name)
          ;; PostgreSQL's tag is bare `RELEASE`.
          (empty-result "RELEASE")))))

(defonce ^:private commit-check-lock
  ;; Serializes conflict-check + d/transact in transact-tx-buffer! (and
  ;; the check inside rebase-tx-state!) so no commit can land between a
  ;; transaction's window read and its own transact.
  (Object.))

(defn- with-retraction-overlap-guard
  "Check indirect changes at the end of replay using the same basis as
   the conflict window. Only inspect keys written by concurrent commits."
  [buffer basis their-eas]
  (if (retracts-entities? buffer)
    (conj buffer
          [:db.fn/call
           (fresh-insert-fn
            (fn [txdb]
              (when (or (not= (:max-tx basis) (:max-tx txdb))
                        (some (fn [[eid attr]]
                                (let [key (if (= ::all attr) [eid] [eid attr])
                                      before (seq (dbi/datoms basis :eavt key))
                                      after (seq (dbi/datoms txdb :eavt key))]
                                  (or (not= before after)
                                      (not= (map :tx before) (map :tx after))
                                      (and (nil? after)
                                           (seq (dbi/datoms basis :eavt [eid]))
                                           (empty? (dbi/datoms txdb :eavt [eid]))))))
                              (when (set? their-eas) their-eas)))
                (throw (ex-info "could not serialize access due to concurrent update"
                                {:error :serialization-failure
                                 :detail "entity retraction overlaps a concurrent write"})))
              []))])
    buffer))

(defn- writes-committed-sequence? [db buffer]
  ;; Only committed sequences can receive non-transactional reservations.
  ;; CREATE TABLE ... SERIAL creates a named sequence in the private overlay.
  ;; Its initial value and local nextval updates use its unique name and
  ;; cannot touch any sequence in a proven sequence-only commit window.
  (let [exists? (memoize #(and (get (dbi/-schema db) :__seq__/name)
                               (seq (d/datoms db :avet :__seq__/name %))))]
    (some (fn [op]
            (when (direct-sequence-value-write? op)
              (if (map? op)
                ;; A declaration without an explicit EID can still upsert
                ;; an existing entity through any of its unique attributes.
                (or (:db/id op) (not= #{} (tx-buffer-eas [op] db)))
                (let [ref (second op)]
                  (or (not (and (vector? ref) (= :__seq__/name (first ref))))
                      (exists? (second ref)))))))
          buffer)))

(defn- rebase-onto!
  "Re-anchor the speculative overlay for a READ COMMITTED command or
   after a row-lock wait. Preserve the transaction's own writes while
   making new commits visible and advancing the conflict watermark. Replay
   rebuilds temporary entity assignments and checks intervening writes.
   Temporal-wrapped speculative databases keep their original snapshot."
  [base tx-state]
  (let [ts @tx-state
        spec (:speculative-db ts)]
    (when (nil? (:origin-db spec))
      (let [begin (:begin-max-tx ts)
            cur (:max-tx base)]
        (when (and begin cur (> (long cur) (long begin)))
          (let [buf (:tx-buffer ts)]
            (if (empty? buf)
              (swap! tx-state assoc :speculative-db base :begin-max-tx cur)
              (let [our-eas (tx-buffer-eas buf base)
                    their (ring-write-eas-graced (db-ring-key base) begin cur)
                    conflict? (cond
                                (= ::gap their) true
                                (= ::sequence-only their)
                                (writes-committed-sequence? base buf)
                                (= ::opaque our-eas) true
                                :else (eas-overlap? our-eas their))]
                (when conflict?
                  (throw (ex-info "could not serialize access due to concurrent update"
                                  {:error :serialization-failure
                                   :detail (str "rebase base=" begin ", current=" cur)})))
                (let [guarded (with-retraction-overlap-guard buf base their)
                      rep (dc/with base guarded nil (:tx-options ts))]
                  (unique-constraints/validate-report! rep)
                  (swap! tx-state assoc
                         :speculative-db (:db-after rep)
                         :tx-buffer (read-view/rebased buf rep)
                         :begin-max-tx cur
                           ;; The replay assigns FRESH speculative eids to
                           ;; this transaction's inserted rows, so the
                           ;; eid→tempid map the later statements resolve
                           ;; through has to be rebuilt from the report --
                           ;; its old keys name eids that no longer exist.
                           ;; Rebasing used to refuse outright whenever the
                           ;; transaction held an insert, which made
                           ;; INSERT-then-UPDATE in one transaction abort
                           ;; with 40001 as soon as ANY other session
                           ;; committed, in any table.
                         :eid->tempid
                         (into {} (keep (fn [[tid eid]]
                                          (when (string? tid) [eid tid])))
                               (:tempids rep))))))))))))

(defn- rebase-tx-state! [conn tx-state]
  (rebase-onto! (d/db conn) tx-state))

(defn- unsafe-enum-marker-op?
  [op]
  (and (vector? op)
       (= :db/add (first op))
       (= :datahike.pg.enum/unsafe-values (nth op 2 nil))))

(defn- durable-replay-buffer [buffer]
  ;; Only preceding marker adds owned by this buffer may be absent on replay.
  ;; Actual writer metadata remains exact, including any foreign markers.
  (:ops
   (reduce (fn [{:keys [markers] :as state} op]
             (cond
               (unsafe-enum-marker-op? op)
               (update state :markers conj [(nth op 1) (nth op 3)])

               (and (vector? op) (= :db.fn/call (first op))
                    (::guard-catalog-basis (meta (second op))))
               (update state :ops conj
                       (catalog-guard-op
                        (catalog-basis/without-replayed-enum-markers
                         (::guard-catalog-basis (meta (second op))) markers)))

               :else (update state :ops conj op)))
           {:markers #{} :ops []} buffer)))

(defn- transact-tx-buffer!
  "Commit the accumulated transaction buffer to `conn`, with the same
   concurrent-write (40001 serialization_failure) detection as an
   explicit COMMIT. Throws on conflict or transact failure; the caller
   resets tx-state. Shared by explicit COMMIT and the implicit-group
   commit so both behave identically."
  ([conn tx-state]
   (transact-tx-buffer! conn tx-state identity))
  ([conn tx-state tx-wrap]
  ;; The conflict check and the commit form one atomic step under a
  ;; global monitor: without it two committers can both read the same
  ;; current-max-tx, both pass, then serialize through d/transact and
  ;; lose an update. This also serializes submission through the durable
  ;; reply. Allowing queued SQL commits requires moving the validation to
  ;; the ordered writer, where it can inspect the actual predecessor basis.
   (locking commit-check-lock
     (let [;; Unsafe enum-label facts exist only in the speculative DB.  Once
          ;; the surrounding transaction commits, every added label becomes
          ;; safe, so never persist those marker operations.
           buf (durable-replay-buffer (:tx-buffer @tx-state))
           begin-max-tx (:begin-max-tx @tx-state)
           real-db (d/db conn)
           current-max-tx (when begin-max-tx (:max-tx real-db))
           advanced? (and begin-max-tx current-max-tx
                          (> current-max-tx begin-max-tx))
           guarded
           (if (and (seq buf) advanced?)
             (let [our-eas (tx-buffer-eas buf real-db)
                   their-eas (ring-write-eas-graced (db-ring-key real-db)
                                                    begin-max-tx current-max-tx)
                   conflict?
                   (cond
                     (= ::gap their-eas) true

                    ;; nextval reservations commit outside the surrounding
                    ;; SQL transaction and only conflict with direct writes
                    ;; to the sequence's own storage.
                     (= ::sequence-only their-eas)
                     (writes-committed-sequence? real-db buf)

                     (= ::opaque our-eas) true

                     :else (eas-overlap? our-eas their-eas))]
               (when conflict?
                 (throw (ex-info "could not serialize access due to concurrent update"
                                 {:error :serialization-failure
                                  :detail (str "base=" begin-max-tx ", current=" current-max-tx)})))
               (with-retraction-overlap-guard buf real-db their-eas))
             (with-retraction-overlap-guard buf real-db nil))]
       (when (seq guarded)
         (transact-recorded! conn (tx-wrap guarded) (:tx-options @tx-state)))
      ;; A successful DDL commit publishes schema/catalog changes after the
      ;; statement-level cache bust. Advance once more now so a concurrent
      ;; session that revalidated against the pre-commit DB cannot retain a
      ;; stale prepared plan under the statement's earlier generation.
       (when (pos? (long (or (:ddl-version @tx-state) 0)))
         (invalidate-schema-cache!))))))

(defn- end-tx!
  "Release this session's locks and reset tx-state to not-in-tx. Used at
   the end of every transaction (explicit or implicit, commit or abort)."
  [session-id tx-state cursors]
  ;; SQL cursors are non-holdable until WITH HOLD is implemented, hence
  ;; every transaction-ending path must discard their snapshot and page
  ;; state. This includes commit failures and implicit rollback at Sync.
  (reset! cursors {})
  (release-session-locks! session-id)
  (locks/release-advisory-locks! session-id :xact)
  (swap! tx-state
         (fn [state]
           (-> state
               (assoc :in-tx? false :implicit? false :aborted? false
                      :read-only? false
                      :tx-options {}
                      :ddl-version 0
                      :owned-locks #{})
               (dissoc :speculative-db :read-view-cache :point-cache :snapshot-pending? :transaction-snapshot
                       :transaction-time
                       :temp-tables-before
                       :local-sequence-reservations
                       :local-sequence-generations
                       :local-sequence-identities)))))

(defn- restore-temp-tables!
  "Restore the session temp namespace to its transaction-start snapshot."
  [tx-state temp-tables]
  (when (and (:in-tx? @tx-state)
             (contains? @tx-state :temp-tables-before))
    (reset! temp-tables (:temp-tables-before @tx-state))))

(def ^:private write-parse-types
  "Parsed :type values that mutate the database. A write executed in an
   extended-query group outside an explicit BEGIN opens an implicit
   transaction (see open-implicit-tx! / *implicit-tx-group*) so the whole
   group is atomic. COPY is classified separately by direction."
  #{:insert :update :delete :truncate
    :ddl-create :ddl-create-view :ddl-create-sequence :ddl-alter-sequence
    :ddl-add-column-identity
    :ddl-create-enum :ddl-alter-enum :ddl-rename-enum :ddl-drop-enum
    :ddl-create-composite :ddl-create-domain :ddl-drop-domain
    :ddl-create-function :ddl-drop-function
    :ddl-create-trigger :ddl-drop-trigger
    :ddl-create-role :ddl-drop-role :ddl-schema :ddl-move-table-schema
    ;; Ordinary B-tree CREATE INDEX remains a transaction-compatible
    ;; compatibility declaration. Materialized secondary methods reject a
    ;; buffered/explicit transaction at their narrower execution boundary.
    :ddl-create-index :ddl-alter :ddl-drop :ddl-drop-view :ddl-drop-sequence})

(defn- copy-from? [parsed]
  (and (= :copy-from-stdin (:kind parsed)) (= :from (:direction parsed))))

(defn- reject-read-only-write!
  [tx-state session-state parsed]
  (let [write-type (if (copy-from? parsed)
                     :copy-from-stdin
                     (:type parsed))]
    (when (and *database-read-only?*
               (or (str/starts-with? (name (or write-type :unknown)) "ddl-")
                   (contains? #{:insert :update :delete :truncate :copy-from-stdin} write-type)
                   (and (= :copy-from-stdin (:kind parsed)) (:file (:target parsed)))
                   (contains? #{:create-database :drop-database :dh-create-branch
                                :dh-delete-branch :nextval :setval :schema-noop :privilege-noop
                                :comment :create-extension} (:system-type parsed))
                   (and (contains? #{:begin :set-session-access :set-transaction-access}
                                   (or (:system-type parsed) write-type))
                        (false? (:read-only? parsed)))))
      (assert-database-writable! (str/upper-case (name (or (:system-type parsed) write-type)))))
    (when (and (or (contains? write-parse-types write-type)
                   (= :copy-from-stdin write-type))
               (if (:in-tx? @tx-state)
                 (:read-only? @tx-state)
                 (:read-only? @session-state)))
      (throw (errors/pg-error
              :read-only-sql-transaction
              {:operation (str/upper-case (name write-type))})))))

(defn- execute-ddl-invalidating
  "Run one DDL statement with cache invalidation on both sides. The first
   bust protects the implementation from stale derivations; the second
   publishes a new prepared-plan generation after success. Speculative DDL
   is marked so COMMIT advances the generation after the new root is visible."
  [tx-state execute]
  (invalidate-schema-cache!)
  (let [result (execute)]
    (when (nil? (.error ^PgWireServer$QueryResult result))
      (when (:in-tx? @tx-state)
        (swap! tx-state update :ddl-version (fnil inc 0)))
      (when *prepared-ddl-observer* (*prepared-ddl-observer*))
      (invalidate-schema-cache!))
    result))

(defn- invalidate-rolled-back-ddl!
  "Publish that speculative schema/catalog state disappeared. Plans may have
   been prepared against it while the transaction or savepoint was active."
  [tx-state]
  (when (pos? (long (or (:ddl-version @tx-state) 0)))
    (invalidate-schema-cache!)))

(defn- reject-nested-transaction-control!
  "`COMMIT`/`ROLLBACK` inside a routine body, when the SESSION is in an
   explicit transaction block, is 2D000 in PostgreSQL
   (SPI_commit/_SPI_commit, `invalid transaction termination`).

   Not inside one it is legal, and that half already worked: a DO block
   in autocommit may commit and start a new transaction, and a ROLLBACK
   in it discards its own writes. What did not work is the explicit
   case -- `BEGIN; … DO $$ … COMMIT; … $$; … ROLLBACK;` committed the
   CALLER's transaction, so the client's ROLLBACK then undid nothing
   and every row survived."
  [tx-state verb]
  (when (and *nested-statement?*
             (:in-tx? @tx-state)
             (not (:implicit? @tx-state)))
    (throw (errors/pg-error
            :invalid-transaction-termination
            {:message "invalid transaction termination"
             :sqlstate "2D000"
             :verb verb}))))

(defn- handle-commit
  [{:keys [conn session-id tx-state cursors temp-tables session-state]} _parsed]
  (reject-nested-transaction-control! tx-state "COMMIT")
  (if (:in-tx? @tx-state)
    (if (:aborted? @tx-state)
      ;; PostgreSQL accepts COMMIT in a failed transaction, discards all
      ;; buffered work, and reports ROLLBACK.  Rejecting COMMIT with 25P02
      ;; leaves clients permanently stuck until they happen to issue an
      ;; explicit ROLLBACK.
      (do (invalidate-rolled-back-ddl! tx-state)
          (restore-temp-tables! tx-state temp-tables)
          (guc/rollback! session-state)
          (end-tx! session-id tx-state cursors)
          (tag-tx-status (empty-result "ROLLBACK") tx-state))
      (try
        (transact-tx-buffer! conn tx-state)
        (guc/commit! session-state)
        (end-tx! session-id tx-state cursors)
        (tag-tx-status (empty-result "COMMIT") tx-state)
        (catch Exception e
          (invalidate-rolled-back-ddl! tx-state)
          (restore-temp-tables! tx-state temp-tables)
          (guc/rollback! session-state)
          (end-tx! session-id tx-state cursors)
          (tag-tx-status (classified-error "COMMIT failed: " e) tx-state))))
    (tag-tx-status (empty-result "COMMIT") tx-state)))

(defn- handle-rollback
  [{:keys [session-id tx-state cursors temp-tables session-state]} _parsed]
  (reject-nested-transaction-control! tx-state "ROLLBACK")
  (guc/rollback! session-state)
  (invalidate-rolled-back-ddl! tx-state)
  (restore-temp-tables! tx-state temp-tables)
  (end-tx! session-id tx-state cursors)
  (tag-tx-status (empty-result "ROLLBACK") tx-state))

(defn- release-locks-to! [tx-state savepoint]
  (let [{:keys [session-id owned-locks]} @tx-state
        retained (or (:owned-locks savepoint) #{})
        released (clojure.set/difference owned-locks retained)]
    (when (seq released)
      (swap! lock-registry
             (fn [registry]
               (reduce (fn [r k] (if (= session-id (get r k)) (dissoc r k) r))
                       registry released)))
      (swap! tx-state assoc :owned-locks retained))
    (locks/release-advisory-locks! session-id :xact (or (:advisory-holds savepoint) #{}))))

(defn- handle-rollback-to-savepoint
  "ROLLBACK TO SAVEPOINT name — rolls back changes since the named
   savepoint (which remains active). Locks acquired after the target
   are released. Raises 25P01 outside a tx, 3B001 if the savepoint
   name isn't active."
  [{:keys [tx-state temp-tables session-state]} parsed]
  (let [sp-stack (:savepoints @tx-state)
        name (:name parsed)
        target-idx (when (seq sp-stack)
                     (->> sp-stack
                          (keep-indexed (fn [i sp] (when (= (:name sp) name) i)))
                          last))]
    (cond
      (not (:in-tx? @tx-state))
      (error-result "ROLLBACK TO SAVEPOINT can only be used in transaction blocks"
                    "25P01")
      (nil? target-idx)
      (do (swap! tx-state assoc :aborted? true)
          (error-result (str "savepoint \"" name "\" does not exist") "3B001"))
      :else
      (let [target (nth sp-stack target-idx)
            {:keys [speculative-db tx-buffer tx-options eid->tempid
                    local-sequence-generations local-sequence-identities
                    owned-locks begin-max-tx ddl-version]} target
            target-temp-tables (:temp-tables target)
            current-ddl-version (long (or (:ddl-version @tx-state) 0))
            target-ddl-version (long (or ddl-version 0))]
        (release-locks-to! tx-state target)
        (when (> current-ddl-version target-ddl-version)
          (invalidate-schema-cache!))
        (guc/rollback-to-savepoint! session-state name)
        (reset! temp-tables target-temp-tables)
        (swap! tx-state assoc
               :aborted? false
               :speculative-db speculative-db
               :tx-buffer tx-buffer
               :tx-options (or tx-options {})
               :eid->tempid eid->tempid
               :local-sequence-generations (or local-sequence-generations {})
               :local-sequence-identities (or local-sequence-identities #{})
               :owned-locks (or owned-locks #{})
               ;; Restore the conflict watermark alongside the snapshot —
               ;; see handle-savepoint. Snapshots from before this field
               ;; existed fall back to the current watermark.
               :begin-max-tx (or begin-max-tx (:begin-max-tx @tx-state))
               :ddl-version target-ddl-version
               ;; Keep savepoints up to AND INCLUDING the target (the
               ;; target stays active, more recent ones go).
               :savepoints (subvec sp-stack 0 (inc target-idx)))
        ;; Sequence advances are not subtransactional in PostgreSQL.  Reapply
        ;; reservations for sequence generations that survive the restored
        ;; snapshot, and forget generations created after the savepoint.
        (restore-local-sequence-reservations! tx-state)
        (empty-result "ROLLBACK")))))

(defn- handle-discard-all
  "DISCARD ALL: reset session state, release locks, drop savepoints,
   abort any in-progress tx, clear per-handler caches. Matches PG's
   behavior in src/backend/commands/discard.c — clients use this
   between connection-pool checkouts."
  [{:keys [session-id tx-state session-state sql-prepared cursors temp-tables]} _parsed]
  (invalidate-rolled-back-ddl! tx-state)
  (restore-temp-tables! tx-state temp-tables)
  (release-session-locks! session-id)
  (locks/release-advisory-locks! session-id)
  (reset! tx-state {:in-tx? false :aborted? false
                    :session-id session-id
                    :owned-locks #{}})
  (reset! session-state {})
  (reset! sql-prepared {})
  (reset! cursors {})
  (empty-result "DISCARD ALL"))

(def ^:private session-guc-keys
  "Session-state keys that behave as resettable GUCs. RESET ALL clears
   these but preserves connection-identity keys (e.g. :db-name)."
  [:as-of :since :history :branch :commit-id :search-path :hnsw-ef-search :date-style :time-zone
   :valid-at :valid-from :valid-to :statement-timeout :isolation :read-only?
   :float-sum :time-zone-text :gucs])

(defn- handle-reset
  "RESET ALL / RESET <var>. The datahike.* temporal vars and
   statement_timeout RESETs are intercepted earlier in the simple-query
   path (parse-temporal-set / parse-statement-timeout), so by the time a
   RESET reaches here it is either `RESET ALL` (clear every session GUC,
   keeping connection identity) or a single var. Real PG silently
   accepts RESET of any settable GUC, so one we do not model is a no-op.
   asyncpg's pool reset sends `RESET ALL` on every release."
  [{:keys [session-state]} parsed]
  (let [setting (some-> (:var parsed) str/lower-case)]
    (when (contains? #{"transaction_isolation" "transaction_read_only" "transaction_deferrable"} setting)
      (throw (errors/pg-error :feature-not-supported
                              {:message (str "parameter \"" setting "\" cannot be reset")})))
    ;; RESET is a SET to the default, and as transactional.
    (guc/scoped!
     session-state false
     #(if (= "all" setting)
        ;; Back to what the session started with, as for RESET <var>.
        (swap! session-state (fn [st] (merge (apply dissoc st session-guc-keys)
                                             (:guc-startup st))))
        ;; `guc/setting-keys` maps each GUC name to the key it writes, so
        ;; this cannot name a setting that `SET` writes somewhere else --
        ;; it held its own copy of the same names before, which is the
        ;; shape the `set_config` bug grew out of.
        (guc/reset-setting! session-state setting))))
  (empty-result "RESET"))

;; --- Advisory-lock handlers -------------------------------------------------

(defn- handle-pg-backend-pid
  [{:keys [session-id]} _parsed]
  (single-row-result "pg_backend_pid"
                     PgWireServer/OID_INT4
                     (str (Math/abs
                           (bit-and 0x7fffffff
                                    (.hashCode ^String session-id))))))

(defn- handle-txid-current
  [{:keys [conn]} _parsed]
  (let [tx-id (try (:max-tx (d/db conn)) (catch Throwable _ 0))]
    (single-row-result "txid_current"
                       PgWireServer/OID_INT8
                       (str (or tx-id 0)))))

;; --- Datahike versioning / branching ---------------------------------------

(defn- text-result
  "Multi-row single-column result with values rendered as plain text
   (OID_TEXT). tag is the CommandComplete label — e.g. \"SELECT 3\".
   Used by the datahike.* branching handlers whose natural output is
   a list of strings (branch names, parent commit UUIDs, …)."
  [^String col-name ^String tag values]
  (let [rows (into-array
              (Class/forName "[Ljava.lang.String;")
              (mapv (fn [v] (into-array String [(str v)])) values))]
    (PgWireServer$QueryResult.
     (into-array String [col-name])
     (int-array [PgWireServer/OID_TEXT])
     rows
     tag)))

(defn- handle-dh-branches
  "SELECT datahike.branches() → one row per registered branch name."
  [conn _ctx _parsed]
  (let [names (some->> (versioning/branches conn)
                       (map name)
                       sort
                       vec)]
    (text-result "branches" (str "SELECT " (count names)) names)))

(defn- handle-dh-current-branch
  "SELECT datahike.current_branch() → the session's pinned branch, or
   the conn's default branch when none is pinned."
  [conn session-state]
  (let [b (or (:branch @session-state)
              (get-in @conn [:config :branch])
              :db)]
    (single-row-result "current_branch" PgWireServer/OID_TEXT (name b))))

(defn- handle-dh-commit-id
  "SELECT datahike.commit_id() → UUID of the current session's db head
   (after any branch / commit-id / temporal SETs are applied)."
  [conn session-state]
  (let [db (apply-temporal (d/db conn) session-state)]
    (single-row-result "commit_id" PgWireServer/OID_TEXT
                       (str (versioning/commit-id db)))))

(defn- handle-dh-parent-commits
  "SELECT datahike.parent_commits() → UUIDs of the current db's
   immediate parent commits (zero rows at genesis; one row in the
   common case; two+ rows on a merge commit)."
  [conn session-state]
  (let [db (apply-temporal (d/db conn) session-state)
        parents (or (versioning/parent-commit-ids db) [])]
    (text-result "parent_commits"
                 (str "SELECT " (count parents))
                 (map str parents))))

(declare forget-unique-admissions!)

(defn- handle-dh-create-branch
  "SELECT datahike.create_branch('new', 'from') → creates `:new` from
   the branch-keyword `:from` (or a commit UUID string). O(1) konserve
   write; does not go through the transaction writer."
  [{:keys [conn]} parsed]
  (let [[new-name from] (:args parsed)]
    (when-not (and new-name from)
      (throw (ex-info "datahike.create_branch arity"
                      {:error :syntax-error
                       :detail "datahike.create_branch requires (new-name, from-branch-or-commit)"
                       :args (:args parsed)})))
    (let [commit-ref? (re-matches #"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}"
                                  from)
          from-ref (if commit-ref?
                     (java.util.UUID/fromString from)
                     (keyword from))
          source-db (if commit-ref?
                      (versioning/commit-as-db conn from-ref)
                      (versioning/branch-as-db conn from-ref))
          new-branch (keyword new-name)]
      (when-not source-db
        (throw (ex-info "branch source does not exist"
                        {:error :undefined-object :sqlstate "42704"
                         :source from})))
      (unique-constraints/validate-db! source-db)
      (versioning/branch! conn from-ref new-branch)
      ;; A branch keyword can advance between the source check and branch!.
      ;; Admit the actual target writer on connection, never this earlier read.
      (single-row-result "create_branch" PgWireServer/OID_TEXT new-name))))

(defn- handle-dh-delete-branch
  "SELECT datahike.delete_branch('name') → marks the branch unreachable;
   GC reclaims the underlying commits on the next sweep."
  [{:keys [conn unique-admissions]} parsed]
  (let [[bname] (:args parsed)]
    (when-not bname
      (throw (ex-info "datahike.delete_branch arity"
                      {:error :syntax-error
                       :detail "datahike.delete_branch requires (branch-name)"
                       :args (:args parsed)})))
    (let [branch (keyword bname)
          store-id (get-in (dbi/-config (d/db conn)) [:store :id])]
      (versioning/delete-branch! conn branch)
      (forget-unique-admissions! unique-admissions store-id branch))
    (single-row-result "delete_branch" PgWireServer/OID_TEXT bname)))

;; --- Catalog probes ---------------------------------------------------------

;; --- Sequence handlers ------------------------------------------------------

(def ^:private nextval-max-retries
  "Bound on the optimistic-retry loop in handle-nextval. Real
   contention on a single sequence shouldn't push past a handful of
   retries even at thousands of qps; 100 is generous."
  100)

(defn- sequence-reference-name [db spelling]
  (or (sequence/reference-storage-name db (if (integer? spelling) (str spelling) spelling))
      (throw (ex-info "sequence does not exist"
                      {:error :undefined-sequence :sequence spelling}))))

(defn- sequence-descriptor [db seq-name]
  (when (and (string? seq-name) (get (dbi/-schema db) :__seq__/name))
    (when-let [entity (sequence/entity-by-name db seq-name)]
      (let [increment (get entity :__seq__/increment 1)]
        {:eid (:db/id entity)
         :name (:__seq__/name entity)
         :increment increment
         :stored-value (:__seq__/value entity)
         :stored-called? (:__seq__/is-called entity)
         :position (sequence/position entity)
         :maximum (get entity :__seq__/maxvalue (if (pos? increment) Long/MAX_VALUE -1))
         :minimum (get entity :__seq__/minvalue (if (pos? increment) 1 Long/MIN_VALUE))
         :cycle? (get entity :__seq__/cycle false)}))))

(defn- advance-sequence-value
  [{:keys [position increment maximum minimum cycle?]} seq-name]
  (let [[value called?] position]
    (if-not called?
      value
      (let [next (+' value increment)
            ascending? (pos? increment)
            exceeds? (if ascending? (> next maximum) (< next minimum))]
        (cond
          (not exceeds?) next
          cycle? (if ascending? minimum maximum)
          :else
          (throw (errors/pg-error
                  :sequence-generator-limit-exceeded
                  {:detail (str "nextval: reached " (if ascending? "maximum" "minimum")
                                " value of sequence \"" seq-name "\" ("
                                (if ascending? maximum minimum) ")")})))))))

(defn nextval!
  "Reserve a value by physical sequence name outside the SQL transaction.
   CAS both fields because SETVAL can change is_called at the same value.
   Return the reserved value directly since batched writer reports can
   share the batch's final database."
  [conn ^String seq-name]
  (let [;; CAS failure detection: Datahike's transactor raises an
        ;; ex-info with `{:error :transact/cas}`, but the writer's
        ;; throwable-promise + CompletableFuture wrapping strips
        ;; the structured ex-data by the time we see the throw on
        ;; the caller thread. The original message is preserved
        ;; (verbatim "_db.fn/cas failed_" substring), so we match
        ;; on that.
        cas-failure? (fn [^Throwable e]
                       (when-let [m (.getMessage e)]
                         (.contains m ":db.fn/cas failed")))]
    ;; Exponential backoff between retries: 1ms, 2ms, 4ms, …
    ;; capped at 100ms. Datahike's commit-loop waits up to 50ms
    ;; (commit-wait-time) between batches before flushing.
    (loop [attempt 0]
      (let [db (d/db conn)
            {:keys [eid stored-value stored-called?] :as descriptor}
            (sequence-descriptor db seq-name)
            _ (when-not descriptor
                (throw (ex-info "sequence does not exist"
                                {:error :undefined-sequence :sequence seq-name})))
            next (advance-sequence-value descriptor seq-name)
            tx-data (conj (sequence/install-called-attribute db)
                          [:db/cas eid :__seq__/value stored-value next]
                          [:db/cas eid :__seq__/is-called stored-called? true])
            cas-ok?
            (try (transact-recorded! conn tx-data)
                 true
                 (catch Throwable e
                   (if (cas-failure? e) false (throw e))))]
        (cond
          cas-ok? next
          (>= attempt nextval-max-retries)
          (throw (ex-info "nextval contention retry budget exhausted"
                          {:error :serialization-failure
                           :detail (str "nextval('" seq-name "') gave up after "
                                        nextval-max-retries " contention retries")
                           :sequence seq-name}))
          :else
          (do (Thread/sleep ^long (min 100 (bit-shift-left 1 (min 7 attempt))))
              (recur (inc attempt))))))))

(defn- restore-local-sequence-reservations!
  "Overlay non-subtransactional reservations on a savepoint-restored
   speculative DB.  The key includes the speculative entity id so dropping
   and recreating the same sequence name cannot transfer reservations between
   generations."
  [tx-state]
  (locking tx-state
    (let [{:keys [speculative-db tx-buffer local-sequence-reservations
                  local-sequence-generations savepoints] :as state} @tx-state
          snapshots (cons state savepoints)
          reachable? (fn [[name eid storage-generation]]
                       (boolean
                        (some (fn [{db :speculative-db
                                    generations :local-sequence-generations}]
                                (let [descriptor (sequence-descriptor db name)]
                                  (and (= eid (:eid descriptor))
                                       (= storage-generation
                                          (get generations [name eid] 0)))))
                              snapshots)))
          [db buffer retained]
          (reduce-kv
           (fn [[db buffer retained] [name eid storage-generation :as generation] position]
             (let [descriptor (sequence-descriptor db name)
                   current-generation (get local-sequence-generations [name eid] 0)
                   current? (and (= eid (:eid descriptor))
                                 (= storage-generation current-generation))
                   retained (if (reachable? generation)
                              (assoc retained generation position)
                              retained)]
               (if (and current? (not= position (:position descriptor)))
                 (let [ops (sequence/position-tx db [:__seq__/name name] position)
                       report (dc/with db ops)]
                   [(:db-after report) (into buffer ops) retained])
                 [db buffer retained])))
           [speculative-db tx-buffer {}]
           (or local-sequence-reservations {}))]
      (swap! tx-state assoc
             :speculative-db db
             :tx-buffer buffer
             :local-sequence-reservations retained))))

(defn- bump-local-sequence-generation!
  "Mark a transactional sequence-storage rewrite.  Reservations handed out
   after the rewrite belong to that new generation and must disappear if a
   savepoint rollback restores the old sequence storage."
  [tx-state seq-name]
  (when-let [{:keys [name eid]} (sequence-descriptor (:speculative-db @tx-state)
                                                     seq-name)]
    (swap! tx-state
           (fn [state]
             (-> state
                 (update :local-sequence-identities (fnil conj #{}) [name eid])
                 (update-in [:local-sequence-generations [name eid]] (fnil inc 0)))))))

(defn- register-local-sequence!
  "Mark sequence storage created by the current transaction.  This remains
   necessary when DROP + CREATE reuses Datahike's unique-identity entity id:
   the same SQL name/eid can still denote replacement storage that must not
   reserve from the old committed sequence."
  [tx-state seq-name]
  (when-let [{:keys [name eid]} (sequence-descriptor (:speculative-db @tx-state)
                                                     seq-name)]
    (swap! tx-state
           (fn [state]
             (-> state
                 (update :local-sequence-identities (fnil conj #{}) [name eid])
                 (update-in [:local-sequence-generations [name eid]] (fnil inc 0)))))))

(defn- checkpoint-sequence-only-window!
  "Advance an open transaction's conflict watermark across a fully proven
   sequence-only durable window.

   Bulk INSERT/COPY can reserve more values than the bounded recent-commit
   ring retains. Without this checkpoint, the transaction later sees a ring
   gap and aborts conservatively even though only non-transactional nextval
   writes advanced the branch. Buffered writes to committed sequence positions
   opt out because they may conflict with durable reservations."
  [conn tx-state]
  (let [{:keys [in-tx? begin-max-tx tx-buffer] :as state} @tx-state
        db-now (when in-tx? (d/db conn))
        current-max-tx (:max-tx db-now)
        [verified-at verified-count] (::sequence-checkpoint (meta tx-buffer))
        ;; Statements append replay operations. An extension of the same
        ;; vector inherits its verified prefix; savepoint rollback restores
        ;; the saved vector (and its own proof). A different basis requires
        ;; a fresh check because previously private names can become durable.
        n (count tx-buffer)
        from (if (and begin-max-tx (= verified-at begin-max-tx) (<= verified-count n))
               verified-count 0)]
    (when (and begin-max-tx current-max-tx
               (> (long current-max-tx) (long begin-max-tx))
               (or (= from n)
                   (not (writes-committed-sequence? db-now (subvec tx-buffer from))))
               (= ::sequence-only
                  (ring-write-eas-graced (db-ring-key db-now)
                                         begin-max-tx current-max-tx)))
      (compare-and-set! tx-state state
                        (-> state
                            (assoc :begin-max-tx current-max-tx
                                   :tx-buffer (vary-meta tx-buffer assoc ::sequence-checkpoint [current-max-tx n]))
                            ;; Rollback cannot undo a durable reservation.
                            (update :savepoints (fn [savepoints]
                                                  (mapv #(assoc % :begin-max-tx current-max-tx)
                                                        savepoints))))))))

(defn- nextval-for-tx!
  "Reserve from a committed sequence independently, or from a sequence newly
   created in this transaction's speculative database. The latter update is
   buffered with the creating transaction because no globally visible sequence
   exists yet. Full rollback removes that new generation; rollback to a
  savepoint preserves reservations when the generation itself survives."
  [conn tx-state seq-name]
  (let [state @tx-state
        speculative-descriptor (when (:in-tx? state)
                                 (sequence-descriptor (:speculative-db state) seq-name))
        identity (when speculative-descriptor
                   [(:name speculative-descriptor) (:eid speculative-descriptor)])
        local? (contains? (:local-sequence-identities state #{}) identity)
        committed-db (d/db conn)]
    (if (and (sequence-descriptor committed-db seq-name) (not local?))
      ;; A committed sequence advances outside the SQL transaction. After
      ;; private DDL its writer cannot see the row statement's catalog.
      ;; Guard the reservation against the committed catalog it resolved in.
      ;; The surrounding DML retains its own guard for speculation and replay.
      (let [value (if (and *statement-catalog-basis* (pos? (:ddl-version state 0)))
                    (binding [*statement-catalog-basis* (catalog-basis/capture committed-db)]
                      (nextval! conn seq-name))
                    (nextval! conn seq-name))]
        (checkpoint-sequence-only-window! conn tx-state)
        value)
      (locking tx-state
        (let [state @tx-state
              db (:speculative-db state)
              descriptor (when (:in-tx? state) (sequence-descriptor db seq-name))]
          (when-not descriptor
            (throw (ex-info "sequence does not exist"
                            {:error :undefined-sequence :sequence seq-name})))
          (let [identity [(:name descriptor) (:eid descriptor)]
                storage-generation (get-in state [:local-sequence-generations identity] 0)
                generation (conj identity storage-generation)
              ;; The speculative DB is normally authoritative.  Reservations
              ;; are overlaid into it when a savepoint is restored; consulting
              ;; the side journal directly here would ignore a later SETVAL or
              ;; transactional ALTER SEQUENCE RESTART.
                next (advance-sequence-value descriptor seq-name)
                position [next true]
                ops (sequence/position-tx db [:__seq__/name (:name descriptor)] position)
                report (dc/with db ops)]
            (swap! tx-state (fn [current]
                              (-> current
                                  (assoc :speculative-db (:db-after report))
                                  (update :tx-buffer into ops)
                                  (assoc-in [:local-sequence-reservations generation] position))))
            next))))))

(defn- session-nextval! [conn tx-state session-state reference]
  (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        sequence-name (sequence-reference-name db reference)
        value (nextval-for-tx! conn tx-state sequence-name)]
    (when session-state
      (swap! session-state
             (fn [state]
               (-> state
                   (assoc :last-sequence sequence-name)
                   (update :seq-called (fnil conj #{}) sequence-name)))))
    value))

(defn- handle-nextval
  "SELECT nextval('seq_name') with session-local currval and lastval state."
  [{:keys [conn tx-state session-state]} parsed]
  (try
    (single-row-result "nextval" PgWireServer/OID_INT8
                       (str (session-nextval! conn tx-state session-state (:seq-name parsed))))
    (catch Exception e
      ;; No prefix: every error reachable here is already PG-shaped
      ;; ("relation \"s\" does not exist", "nextval: reached maximum
      ;; value of sequence …"), and PG prefixes neither.
      (classified-error "" e))))

(defn- handle-currval
  "SELECT currval('seq_name') — the value this SESSION last obtained
   from the sequence.

   PG scopes currval to the connection and raises 55000 when the
   session hasn't called nextval (or a 3-arg setval with is_called
   true) on that sequence yet. We used to return the sequence's stored
   value — or 0 for a never-advanced one — which is a different
   function: it hands back whatever another connection did last. That
   is precisely the value currval exists to NOT give you, since the
   caller reads it as \"the id my insert just got\"."
  [{:keys [conn tx-state session-state]} parsed]
  (try
    (let [lookup-db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
          seq-name (sequence-reference-name lookup-db (:seq-name parsed))]
      (when-not (contains? (:seq-called @session-state #{}) seq-name)
        ;; ex-info with an explicit :sqlstate rather than errors/pg-error:
        ;; the latter's :detail also lands in the ErrorResponse's D field,
        ;; and PG sends no DETAIL for this one.
        (throw (ex-info (str "currval of sequence \"" seq-name
                             "\" is not yet defined in this session")
                        {:sqlstate "55000"})))
      (let [curr-val (ffirst (d/q '{:find [?v]
                                    :where [[?e :__seq__/name ?n]
                                            [?e :__seq__/value ?v]]
                                    :in [$ ?n]}
                                  lookup-db seq-name))]
        (single-row-result "currval" PgWireServer/OID_INT8 (str curr-val))))
    (catch Exception e
      (classified-error "" e))))

(defn- handle-lastval
  "SELECT lastval() — the value nextval most recently returned in this
   session.

   PG raises 55000 when nextval hasn't run yet on this connection, and
   that error is the point of the function: it is how a client learns
   its \"give me the id I just inserted\" call had nothing to report,
   rather than silently receiving someone else's number. (currval is
   laxer here for historical reasons — see handle-currval.)"
  [{:keys [conn tx-state session-state]} _parsed]
  (try
    (let [seq-name (:last-sequence @session-state)]
      (when-not seq-name
        (throw (ex-info "lastval is not yet defined in this session"
                        {:sqlstate "55000"})))
      (let [lookup-db (if (:in-tx? @tx-state)
                        (:speculative-db @tx-state)
                        (d/db conn))
            v (ffirst (d/q '{:find [?v]
                             :where [[?e :__seq__/name ?n]
                                     [?e :__seq__/value ?v]]
                             :in [$ ?n]}
                           lookup-db seq-name))]
        (single-row-result "lastval" PgWireServer/OID_INT8 (str v))))
    (catch Exception e
      (classified-error "" e))))

(defn- handle-setval
  "Store both fields of the SQL sequence position and return the given value."
  [{:keys [conn tx-state session-state]} parsed]
  (try
    (let [new-val (:new-value parsed)
          is-called? (get parsed :is-called true)
          lookup-db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
          seq-name (sequence-reference-name lookup-db (:seq-name parsed))
          seq-eid (ffirst (d/q '{:find [?e]
                                 :where [[?e :__seq__/name ?n]]
                                 :in [$ ?n]}
                               lookup-db seq-name))
          seq-ent (when seq-eid (d/pull lookup-db '[*] seq-eid))
          committed-descriptor (sequence-descriptor (d/db conn) seq-name)
          sequence-identity [seq-name seq-eid]
          committed-generation? (and (= seq-eid (:eid committed-descriptor))
                                     (not (contains? (:local-sequence-identities @tx-state #{})
                                                     sequence-identity)))
          minv (get seq-ent :__seq__/minvalue Long/MIN_VALUE)
          maxv (get seq-ent :__seq__/maxvalue Long/MAX_VALUE)]
      (when (and seq-eid (or (< new-val minv) (> new-val maxv)))
        (throw (ex-info (str "setval: value " new-val
                             " is out of bounds for sequence \"" seq-name
                             "\" (" minv ".." maxv ")")
                        {:sqlstate "22003"})))
      (if seq-eid
        (let [position [new-val is-called?]
              setval-tx (sequence/position-tx lookup-db seq-eid position)]
          ;; setval(…, true) defines currval for this session, exactly
          ;; as a nextval would; setval(…, false) does not.
          (when (and session-state is-called?)
            (swap! session-state update :seq-called (fnil conj #{}) seq-name))
          (if (:in-tx? @tx-state)
            (let [spec-report (dc/with (:speculative-db @tx-state) setval-tx)
                  generation-id sequence-identity
                  storage-generation (get-in @tx-state
                                             [:local-sequence-generations generation-id]
                                             0)]
              (swap! tx-state (fn [st]
                                (cond-> (-> st
                                            (assoc :speculative-db (:db-after spec-report))
                                            (update :tx-buffer into setval-tx))
                                  ;; Only transaction-local storage uses this
                                  ;; journal.  Existing committed sequences
                                  ;; retain their pre-existing SETVAL path in
                                  ;; this PR; choosing a live lane by name alone
                                  ;; is unsound after ALTER or drop/recreate.
                                  (not committed-generation?)
                                  (assoc-in [:local-sequence-reservations
                                             (conj generation-id storage-generation)]
                                            position)))))
            (transact-recorded! conn setval-tx))
          (single-row-result "setval" PgWireServer/OID_INT8 (str new-val)))
        (error-result (str "Sequence not found: " seq-name))))
    (catch Exception e
      (classified-error "" e))))

;; ============================================================================
;; Per-type executors — each handles one (:type parsed) value.
;;
;; Every executor takes [ctx parsed] and returns a PgWireServer$QueryResult.
;; ctx is constructed once per query in make-query-handler's execute body
;; (see the comment block above that ctx literal for the key contract).
;; ============================================================================

;; Forward declarations — exec-system dispatches to exec-copy-from-stdin
;; for `:copy-from-stdin`, but exec-copy-from-stdin (which depends on
;; helpers like columns-from-schema, copy-flush-batch!) is defined further
;; below to keep related code contiguous.
(declare exec-copy-from-stdin exec-copy-from-file exec-copy-to
         admit-unique-index-enforcement!)

(defn- exec-system
  "Dispatch on (:system-type parsed). System-types are recognised by
   cls/classify (token-driven) and don't go through JSqlParser — most
   delegate to the handle-X defns above; a handful are inline empty-
   result tags for compatibility statements such as COMMENT ON and LOCK TABLE."
  [ctx parsed]
  (let [{:keys [conn session-state schema tx-state
                on-create-database on-delete-database registry-atom
                unique-admissions]} ctx]
    (case (:system-type parsed)
      :set
      (do
        ;; Every GUC that changes how we execute is parsed and stored
        ;; by `guc/set-setting!`, which `set_config` calls too -- the
        ;; two spellings of the same act used to write different
        ;; subsets of the settings. An unrecognised name is accepted
        ;; and ignored, as PostgreSQL does for a custom one.
        ;; `:values` carries the whole list and is set only for
        ;; search_path, where `:value` holds just the FIRST element --
        ;; so the list has to win, or `SET search_path TO a, b` loses b.
        (let [setting (some-> (:var parsed) str/lower-case)
              values  (if (seq (:values parsed))
                        (vec (:values parsed))
                        [(:value parsed)])
              local?  (boolean (:local? parsed))]
          (when (and local? (not (guc/in-transaction-block? session-state)))
            (params/notice! "WARNING" "SET LOCAL can only be used in transaction blocks"))
          (guc/scoped! session-state local?
                       #(guc/set-setting! session-state setting values)))
        (empty-result "SET"))
      :prepare          (handle-prepare ctx parsed)
      :execute-prepared (handle-execute-prepared ctx parsed)
      :deallocate       (handle-deallocate ctx parsed)
      :declare-cursor   (handle-declare-cursor ctx parsed)
      :fetch-cursor     (handle-fetch-cursor ctx parsed)
      :close-cursor     (handle-close-cursor ctx parsed)
      :move-cursor      (handle-move-cursor ctx parsed)
      :begin                 (handle-begin ctx parsed)
      :savepoint             (handle-savepoint ctx parsed)
      :release-savepoint     (handle-release-savepoint ctx parsed)
      :commit                (handle-commit ctx parsed)
      :rollback              (handle-rollback ctx parsed)
      :rollback-to-savepoint (handle-rollback-to-savepoint ctx parsed)
      :discard-all           (handle-discard-all ctx parsed)
      :discard-scoped
      (do
        (when (= "plans" (str/lower-case (:scope parsed)))
          (swap! session-state update :prepared-analysis-generation (fnil inc 0)))
        (empty-result (str "DISCARD " (str/upper-case (:scope parsed)))))

      :reset         (handle-reset ctx parsed)
      ;; LISTEN / UNLISTEN / NOTIFY — no notification delivery, so these
      ;; are observable no-ops. classify carries the original verb as
      ;; :tag. asyncpg's pool reset sends `UNLISTEN *` on every release.
      :listen-noop   (empty-result (:tag parsed))
      :unlisten-noop (empty-result (:tag parsed))
      :notify-noop   (empty-result (:tag parsed))
      :comment-on (empty-result "COMMENT")
      :lock-table (empty-result "LOCK TABLE")
      :maintenance-noop
      ;; VACUUM / REINDEX / CLUSTER — classify carries the verb
      ;; as :tag already ("VACUUM" / "REINDEX" / "CLUSTER").
      (empty-result (:tag parsed))
      :schema-noop
      ;; Schema ownership follows the server's single-role model.
      (empty-result (:tag parsed))

      :privilege-noop
      ;; GRANT / REVOKE. One login identity, no privilege enforcement:
      ;; `has_*_privilege` already answers `true` for everything, so
      ;; accepting these is the same model stated once rather than
      ;; twice in contradiction.
      (empty-result (:tag parsed))

      :owner-noop
      ;; ALTER <object> ... OWNER TO <role>. pg_dump-emitted; we
      ;; don't have a role system. classify carries the matching
      ;; tag ("ALTER TABLE" / "ALTER SEQUENCE" / …).
      (empty-result (:tag parsed))

      :psql-meta
      ;; \restrict / \unrestrict / \connect / \c / \set markers
      ;; that pg_dump emits and that leaked through psql. classify
      ;; carries the original \-prefixed metacommand as :tag.
      (empty-result (:tag parsed))

      :set-config
      ;; SELECT pg_catalog.set_config('search_path', '', false) —
      ;; pg_dump session-prelude, and asyncpg's `jit` toggle around type
      ;; introspection. This is the function spelling of SET, so it
      ;; stores through the same `guc/set-setting!`; a setting we do not
      ;; model is accepted and ignored. PostgreSQL returns the NEW VALUE
      ;; as text and asyncpg reads it back, so returning empty-string
      ;; was not harmless: echo the value argument.
      (let [[setting value] (:args parsed)]
        ;; PostgreSQL answers with the setting as it now stands
        ;; (`set_config_by_name` ends in `GetConfigOptionByName`), not
        ;; with the string passed in: a NULL value resets and answers
        ;; the DEFAULT, and `'europe/berlin'` answers `Europe/Berlin`.
        ;; Echoing was close enough only while nothing was stored. A
        ;; name we neither model nor default still echoes. Read inside
        ;; the scope: outside a transaction a local change is undone
        ;; as it leaves, as `guc/scoped!` explains.
        (single-row-result "set_config" PgWireServer/OID_TEXT
                           (guc/scoped! session-state (boolean (:local? parsed))
                                        (fn []
                                          (guc/set-setting! session-state setting [value])
                                          (or (guc/read-setting session-state setting)
                                              value)))))

      :do-block
      ;; `DO [LANGUAGE l] $$ … $$` -- an anonymous code block. It is a
      ;; plpgsql body with no parameters and no result, so it runs
      ;; through the routine executor that CREATE FUNCTION already
      ;; uses; the only new part is that nothing is stored and nothing
      ;; comes back. PostgreSQL's tag is bare `DO`.
      (try
        (let [{:keys [language body]} parsed]
          (cond
            (nil? body)
            (throw (ex-info "syntax error at or near \"DO\""
                            {:error :syntax-error :sqlstate "42601"}))

            (not= "plpgsql" language)
            (throw (ex-info (str "language \"" language "\" does not exist")
                            {:error :undefined-object :sqlstate "42704"}))

            :else
            (let [handler params/*statement-handler*]
              (when-not handler
                (throw (ex-info "DO is not available here"
                                {:error :feature-not-supported})))
              (binding [params/*routine-depth* (inc params/*routine-depth*)]
                (when (> params/*routine-depth* routine-depth-limit)
                  (throw (ex-info "stack depth limit exceeded"
                                  {:sqlstate "54001" :error :stack-depth})))
                ;; The same gate CREATE FUNCTION uses. This called
                ;; `parse-body` directly, so a construct the executor
                ;; cannot run was silently DROPPED here while CREATE
                ;; FUNCTION refused it with 0A000 -- most visibly an
                ;; EXCEPTION handler, where the difference is not
                ;; cosmetic: the error the handler was written to catch
                ;; escaped to the client instead.
                (pl-exec/run-body handler (validate-plpgsql-body! body) [] false {}))
              (PgWireServer$QueryResult/empty "DO"))))
        (catch clojure.lang.ExceptionInfo e
          (classified-error "" e))
        (catch Throwable e
          (classified-error "DO failed: " e)))

      :copy-from-stdin
      ;; SQL `COPY t [(cols)] FROM {STDIN | 'file'} [WITH (...)];`.
      ;;
      ;; STDIN returns a QueryResult flagged copyInMode — the wire layer
      ;; emits CopyInResponse and transitions to the COPY-IN
      ;; sub-protocol; subsequent CopyData/CopyDone/CopyFail messages
      ;; route to the QueryHandler reify's
      ;; copyChunk/copyComplete/copyAbort methods, which mutate the
      ;; :copy-state atom.
      ;;
      ;; A server-side file needs none of that: it runs the whole COPY
      ;; here and returns the finished `COPY n`.
      (try
        (let [{:keys [direction target]} parsed]
          (cond
            (:program target)
            (throw (ex-info (str "COPY " (str/upper-case (name direction))
                                 " PROGRAM is not supported by datahike pgwire")
                            {:error :feature-not-supported
                             :feature (str "COPY ... " (str/upper-case (name direction))
                                           " PROGRAM")}))

            (= :to direction) (exec-copy-to ctx parsed)
            (:file target)    (exec-copy-from-file ctx parsed)
            :else             (exec-copy-from-stdin ctx parsed)))
        (catch clojure.lang.ExceptionInfo e
          (classified-error "COPY failed: " e))
        (catch Throwable e
          (classified-error "COPY failed: " e)))

      :create-database
      ;; SQL `CREATE DATABASE foo [WITH (...)];`. Routed via the
      ;; operator-supplied :on-create-database hook. On success the
      ;; new conn is added to the server's mutable registry under
      ;; db-name; subsequent connections with database=foo route
      ;; to it. Without a hook configured we return SQLSTATE 0A000
      ;; — provisioning from SQL is a deployment policy decision,
      ;; not a default. See datahike.pg.sql.database/db-from-template.
      (let [{:keys [db-name options if-not-exists?]} parsed]
        (cond
          (and if-not-exists? registry-atom
               (contains? @registry-atom db-name))
          (empty-result "CREATE DATABASE")

          (nil? on-create-database)
          (-> (PgWireServer$QueryResult.
               (str "CREATE DATABASE not supported — configure "
                    ":on-create-database on the server"))
              (.withSqlstate "0A000"))

          (and registry-atom (contains? @registry-atom db-name))
          (-> (PgWireServer$QueryResult.
               (str "database \"" db-name "\" already exists"))
              (.withSqlstate "42P04"))

          :else
          (try
            (let [new-conn (on-create-database db-name options)]
              (admit-unique-index-enforcement! new-conn unique-admissions)
              (when registry-atom
                (swap! registry-atom assoc db-name new-conn))
              (empty-result "CREATE DATABASE"))
            (catch clojure.lang.ExceptionInfo e
              (let [data (ex-data e)
                    state (or (:sqlstate data)
                              (case (:error data)
                                :syntax-error "42601"
                                :feature-not-supported "0A000"
                                "XX000"))]
                (-> (PgWireServer$QueryResult.
                     (str "CREATE DATABASE failed: " (.getMessage e)))
                    (.withSqlstate state))))
            (catch Throwable e
              (-> (PgWireServer$QueryResult.
                   (str "CREATE DATABASE failed: " (.getMessage e)))
                  (.withSqlstate "XX000"))))))

      :drop-database
      ;; SQL `DROP DATABASE [IF EXISTS] foo;`. Routed via
      ;; :on-delete-database. Removes the entry from the registry
      ;; on success and calls the hook so the operator can release
      ;; + delete the backing store.
      (let [{:keys [db-name if-exists?]} parsed
            existing (when registry-atom (get @registry-atom db-name))]
        (cond
          (and (nil? existing) if-exists?)
          (empty-result "DROP DATABASE")

          (nil? existing)
          (-> (PgWireServer$QueryResult.
               (str "database \"" db-name "\" does not exist"))
              (.withSqlstate "3D000"))

          (nil? on-delete-database)
          (-> (PgWireServer$QueryResult.
               (str "DROP DATABASE not supported — configure "
                    ":on-delete-database on the server"))
              (.withSqlstate "0A000"))

          :else
          (try
            (let [store-id (get-in (dbi/-config (d/db existing)) [:store :id])]
              (on-delete-database db-name existing nil)
              (forget-unique-admissions! unique-admissions store-id nil))
            (when registry-atom
              (swap! registry-atom dissoc db-name))
            (empty-result "DROP DATABASE")
            (catch Throwable e
              (-> (PgWireServer$QueryResult.
                   (str "DROP DATABASE failed: " (.getMessage e)))
                  (.withSqlstate "XX000"))))))

      ;; Advisory locks (see defonce ^:private advisory-locks above).

      ;; Session introspection
      :pg-backend-pid          (handle-pg-backend-pid ctx parsed)
      :txid-current            (handle-txid-current ctx parsed)
      ;; Catalog probes (shape-matched in system-query?*)
      :create-index       (empty-result "CREATE INDEX")

      ;; Transaction isolation level. SET SESSION CHARACTERISTICS sets the
      ;; session default; SET [LOCAL] TRANSACTION sets the current tx's
      ;; level (PG: only valid inside a tx block — we accept it as a
      ;; session default when outside, which is harmless). classify
      ;; supplies the canonical lowercased level in :value.
      :set-session-isolation
      (do (swap! session-state assoc :isolation (:value parsed))
          (empty-result "SET"))
      :set-transaction-isolation
      (do (if (:in-tx? @tx-state)
            (swap! tx-state assoc :isolation (:value parsed))
            (swap! session-state assoc :isolation (:value parsed)))
          (empty-result "SET"))
      :set-session-access
      (do (swap! session-state
                 #(cond-> (assoc % :read-only? (:read-only? parsed))
                    (:isolation parsed) (assoc :isolation (:isolation parsed))))
          (empty-result "SET"))
      :set-transaction-access
      (if-not (:in-tx? @tx-state)
        (error-result "SET TRANSACTION can only be used in transaction blocks" "25P01")
        (do (swap! tx-state
                   #(cond-> (assoc % :read-only? (:read-only? parsed))
                      (:isolation parsed) (assoc :isolation (:isolation parsed))))
            (empty-result "SET")))

      ;; Simple info queries
      :show              (handle-show (:var parsed) schema session-state tx-state)

      ;; Sequence functions (classify supplies :seq-name / :new-value)
      :nextval           (handle-nextval ctx parsed)
      :currval           (handle-currval ctx parsed)
      :lastval           (handle-lastval ctx parsed)
      :setval            (handle-setval ctx parsed)

      ;; datahike.* branching / versioning
      :dh-branches       (handle-dh-branches conn ctx parsed)
      :dh-current-branch (handle-dh-current-branch conn session-state)
      :dh-commit-id      (handle-dh-commit-id conn session-state)
      :dh-parent-commits (handle-dh-parent-commits conn session-state)
      :dh-create-branch  (handle-dh-create-branch ctx parsed)
      :dh-delete-branch  (handle-dh-delete-branch ctx parsed)
      (empty-result "OK"))))

(def ^:private null-safe-order-cmp
  "Lives in fns now: a derived table has to sort by the SAME comparator
   the top level uses, and stmt.clj cannot require this namespace."
  fns/null-safe-order-cmp)

(defn- take-with-ties
  "Take the first `n` sorted rows and every following row equal to the
   boundary under the ORDER BY comparator. OFFSET has already been applied;
   comparator equality is equality across all ORDER BY expressions."
  [n cmp rows]
  (if (nil? n)
    rows
    (let [prefix (vec (take n rows))]
      (if (empty? prefix)
        prefix
        (let [boundary (peek prefix)]
          (concat prefix
                  (take-while #(zero? (cmp boundary %))
                              (drop n rows))))))))

(defn- top-k-sort
  "Return the first `k` rows of `rows` in ascending `cmp` order —
   exactly what (take k (sort cmp rows)) yields, including the stable
   tie order — without sorting the whole collection. Rows are paired
   with their original index and ties break on that index, which is
   what makes the selection identical to Clojure's stable full sort.
   A size-k java.util.PriorityQueue with the INVERTED comparator keeps
   the worst current survivor at its head so each new candidate either
   evicts it or is discarded in O(log k): O(N log k) time, O(k) space
   instead of O(N log N) / O(N)."
  [k cmp rows]
  (let [k (long k)]
    (if-not (pos? k)
      []
      (let [stable-cmp (fn [[ia ra] [ib rb]]
                         (let [c (cmp ra rb)]
                           (if (zero? c) (compare ia ib) c)))
            pq (java.util.PriorityQueue.
                (int k) ^java.util.Comparator (fn [a b] (stable-cmp b a)))]
        (reduce (fn [^long i row]
                  (let [entry [i row]]
                    (if (< (.size pq) k)
                      (.offer pq entry)
                      (when (neg? (stable-cmp entry (.peek pq)))
                        (.poll pq)
                        (.offer pq entry))))
                  (inc i))
                0 rows)
        ;; Draining the max-heap yields descending order; cons onto a
        ;; list to reverse into the ascending result.
        (loop [acc ()]
          (if-let [e (.poll pq)]
            (recur (cons (second e) acc))
            (vec acc)))))))

(def ^:private fast-select-cache
  "CompiledStatement prototype (tier-1 SELECT): [(identity parsed)] →
   {:schema <schema object> :exec (fn [db bound point-view] QueryResult)} | ::none.
   Compiled on first Execute; revalidated against the live schema object
   (DDL mints a new schema map → recompile)."
  (pg-cache/bounded-cache 512))

(defn- compile-fast-select
  "Compile a parsed plain SELECT into a direct executor: datalog query +
   ParamRef argument template + precomputed result shape. Returns nil when
   the statement needs the general exec-select machinery."
  [parsed db]
  (when (fast-select-shape? parsed)
    (let [query (:query parsed)
          in-args (vec (:in-args parsed))
          aliases (:find-aliases parsed)
          hidden (long (or (:hidden-count parsed) 0))
          keep-n (- (count (:find query)) hidden)
          parsed-with-shape (assoc parsed :find-aliases aliases :query query)
          schema-oids (compute-schema-oids parsed-with-shape db)
          item-oids (effective-item-oids parsed)
          schema-oids (if (and item-oids (seq aliases))
                        (let [n (count aliases)
                              out (int-array n)]
                          (dotimes [i n]
                            (let [so (aget ^ints schema-oids i)
                                  io (when (< i (count item-oids))
                                       (nth item-oids i))]
                              (aset out i (int (if io io so)))))
                          out)
                        schema-oids)
          sources (compute-column-sources parsed-with-shape db)]
      (when (pos? keep-n)
        {:schema (dbi/-schema db)
         :exec
         (fn [db bound point-view]
           (binding [regoid/*db* db
                     regoid/*relation-db* db
                     params/*runtime-db* db]
             (let [args (mapv (fn [a] (if (params/param-ref? a)
                                        (params/resolve-param-ref a #(nth bound %))
                                        a))
                              in-args)
                   q-input (params/cancellable-query
                            (cond-> query
                              (and *max-result-rows* (empty? (:with query)))
                              (assoc :limit (inc *max-result-rows*))))
                   res (if point-view
                         (read-view/point-rows point-view (peek args))
                         (run-param-query q-input #(apply d/q q-input db args)))
                   rows (if (pos? hidden)
                          (mapv #(subvec (vec %) 0 keep-n) res)
                          res)
                   result (format-query-result rows aliases schema-oids
                                               (when sources (nth sources 2)))]
               (if sources
                 (-> ^PgWireServer$QueryResult result
                     (.withColumnSources (first sources) (second sources))
                     (.withColumnTypmods (nth sources 2)))
                 result))))}))))

;; ---------------------------------------------------------------------------
;; Temporal parameters sent as text

(def ^:private temporal-param-oids
  #{types/oid-date types/oid-time types/oid-timetz types/oid-timestamp types/oid-timestamptz})

(defn- decode-session-text-params
  "A text-format Bind value whose declared type is temporal or a routine
   OID alias, read by that type's input function -- here,
   at Execute, because the wire layer decodes Bind outside the session.
   Routine names use its catalog snapshot and search path;
   `'2024-01-15 10:30'` as a timestamptz means 10:30 in the session's
   TimeZone, and only this scope knows it.

   These were left as strings, so the value reached the statement as an
   UNKNOWN literal: `SELECT $1` echoed the client's text rather than the
   value (psycopg's `10:30:00+05:30` came back as written, not as 05:00
   in UTC), and text that is no timestamp at all was accepted until
   something happened to cast it. PostgreSQL reads a typed parameter
   when it is bound.

   Text and binary timestamps use the same microsecond-precision
   carriers. `bound` is the 1-indexed vector."
  [bound declared]
  (if (empty? declared)
    bound
    (reduce-kv (fn [acc idx oid]
                 (let [v (get acc idx)]
                   (if (and (string? v) (or (contains? temporal-param-oids oid)
                                            (contains? regoid/alias-oids oid)
                                            (contains? regoid/alias-oids (types/array-oid->element-oid oid))))
                     (assoc acc idx
                            (try (cond
                                   (contains? regoid/alias-oids (types/array-oid->element-oid oid))
                                   (pg-arr/from-pg-text v (types/oid->elem-kw (types/array-oid->element-oid oid)))

                                   (contains? #{types/oid-timestamp types/oid-timestamptz} oid)
                                   (parse-timestamp-param v oid)

                                   :else (input/parse oid v))
                                 (catch clojure.lang.ExceptionInfo e
                                   (let [[code message fields] (errors/classify-exception e)]
                                     (throw (PgWireServer$PgProtocolException.
                                             code message fields))))))
                     acc)))
               bound
               (into {} (filter (fn [[k _]] (< 0 (long k) (count bound)))) declared))))

(defn- fast-select-prepared
  "Tier-1 Execute path: run a compiled SELECT directly against the live db,
   bypassing the general dispatch. Returns a QueryResult, or nil to fall
   through to the full execute path (which is always semantically safe —
   this lane only ever handles plain autocommit reads with no temporal or
   session modifiers). Any exception falls back to the general path."
  [conn parsed bound session-state tx-state on-query point-view]
  (when (map? parsed)
    (let [k [(pg-cache/identity-key parsed)]
          entry (.get ^java.util.Map fast-select-cache k)]
      (when-not (identical? ::none entry)
        (try
          (let [ts @tx-state
                ss @session-state]
            (when (and (not (:aborted? ts))
                       (nil? *snapshot-db*)
                       (not (or (:as-of ss) (:since ss) (:history ss)
                                (:branch ss) (:commit-id ss) (:valid-at ss)
                                (:valid-between ss) (:statement-timeout ss))))
              ;; Inside an explicit/implicit tx, reads see the speculative
              ;; overlay — same db selection as the general execute path.
              (let [db (statement-read-db conn tx-state session-state)
                    schema (dbi/-schema db)
                    current-plan? (and (::catalog-basis (meta parsed))
                                       (catalog-basis/matches? (::catalog-basis (meta parsed)) db))
                    entry (when current-plan?
                            (if (and entry (identical? (:schema entry) schema))
                              entry
                              (let [e (compile-fast-select parsed db)]
                                (.put ^java.util.Map fast-select-cache k (or e ::none))
                                e)))]
                (when entry
                  (when on-query (on-query (:sql parsed)))
                  ((:exec entry) db bound point-view)))))
          ;; Returning nil sends the statement down the full path, which
          ;; RUNS IT AGAIN. That is right for "this lane cannot plan
          ;; that shape" -- and the two lanes do word some PostgreSQL
          ;; errors differently, so the fallback is load-bearing there
          ;; too. It is wrong only for an error the user's own routine
          ;; raised: the rerun reproduces it, having repeated the body's
          ;; side effects, and it cost 2^depth body executions in a
          ;; recursive call (measured exactly).
          (catch clojure.lang.ExceptionInfo e
            (if (or (params/routine-error-key (ex-data e))
                    (= "57014" (first (errors/classify-exception e))))
              (throw e)
              nil))
          (catch Exception e
            (if (= "57014" (first (errors/classify-exception e)))
              (throw e)
              nil)))))))

(def ^:private select-shape-cache
  "Result-shape cache for exec-select: [(identity parsed) (identity schema)
   find-aliases] → [schema-oids sources]. The final RowDescription metadata
   (blended OIDs, column sources, typmods) is a pure function of the parsed
   statement and the schema; recomputing it per execution cost ~10% of a
   point SELECT. Bounded LRU; DDL mints a new schema object so stale
   generations age out."
  (pg-cache/bounded-cache 512))

(defn- retain-select-shape-plan
  "Carry the stable translated SELECT object through parameter substitution.

   Both extended-query Bind and simple-protocol numeric templating produce a
   fresh resolved map for every execution. Result metadata depends on the
   translated shape and schema, not those concrete values, so retaining this
   identity lets select-shape-cache serve the six catalog queries otherwise
   repeated for every execution."
  [resolved plan]
  (if (= :select (:type resolved))
    (assoc resolved ::select-shape-plan (or (::select-shape-plan plan) plan))
    resolved))

(defn- candidate-page-entrypoint
  "Resolve the candidate protocol only when the running Datahike provides it.
   pg-datahike remains usable on the released core and on JDK 17 without
   loading Proximum; absence means an exact primary-index scan."
  []
  (try
    (requiring-resolve 'datahike.index.secondary/candidate-page)
    (catch Exception _ nil)))

(defn- secondary-estimate-entrypoint []
  (try
    (requiring-resolve 'datahike.index.secondary/-estimate)
    (catch Exception _ nil)))

(defn- pattern-estimate-entrypoint []
  (try
    (requiring-resolve 'datahike.query.estimate/estimate-pattern)
    (catch Exception _ nil)))

(def ^:private text-secondary-selectivity 0.05)
(def ^:private text-secondary-absolute-floor 64)

(defn- table-row-estimate
  "Estimate one SQL table's row-marker cardinality without scanning it."
  [db attribute]
  (when-let [table (namespace attribute)]
    (let [marker (keyword table "db-row-exists")
          schema (dbi/-schema db)]
      (when-let [estimate-pattern (pattern-estimate-entrypoint)]
        (estimate-pattern db
                          {:e (symbol "?e")
                           :a marker
                           :v (symbol "?v")}
                          (get schema marker))))))

(defn- text-secondary-worthwhile?
  "Use Scriptum only when its exact hit estimate is selective enough.

   The absolute floor keeps tiny relations and small result sets on the tested
   secondary path. Above it, five percent is the measured crossover at which
   enumerating and rechecking Lucene candidates stopped beating the primary
   scan. Missing estimate support preserves the compatibility path."
  [db index attribute query-spec]
  (try
    (if-let [estimate (secondary-estimate-entrypoint)]
      (let [hits (long (estimate index query-spec))
            rows (long (or (table-row-estimate db attribute) 0))
            threshold (max text-secondary-absolute-floor
                           (long (Math/floor
                                  (* text-secondary-selectivity rows))))]
        (or (zero? rows) (<= hits threshold)))
      true)
    (catch Exception _ true)))

(defn- matching-text-secondary [db attribute]
  (some (fn [[ident entry]]
          (when (and (= :scriptum (:db.secondary/type entry))
                     (contains? (set (:db.secondary/attrs entry)) attribute)
                     (contains? #{nil :ready} (:db.secondary/status entry))
                     (get (:secondary-indices db) ident))
            [ident (get (:secondary-indices db) ident)]))
        (dbi/-schema db)))

(defn- not-null-attribute?
  "Whether PostgreSQL metadata guarantees that every table row has `attr`.

   A columnar secondary contains attribute values, not Datahike row-marker
   entities. Using it to order a nullable SQL column would therefore omit the
   NULL rows entirely rather than merely place them first or last."
  [db attr]
  (boolean
   (when-let [table-name (namespace attr)]
     (get-in (read-column-constraints db table-name)
             [(name attr) :not-null?]))))

(defn- restrict-to-text-candidates
  "Precede conjunctive PostgreSQL @@ predicates with complete Scriptum
   candidate sets. Datahike's external-engine planner keeps candidates as an
   EntityBitSet; the existing ts-match? clause remains the authoritative
   PostgreSQL recheck for phrases, positions, weights, prefixes, and NOT."
  [db query in-args candidates]
  (reduce
   (fn [[datalog in-args] {:keys [entity-var attribute] :as candidate}]
     (try
       (if-let [[idx-ident index] (matching-text-secondary db attribute)]
         (if-let [query-spec (pg-secondary/scriptum-query-spec (:query candidate))]
           (if (text-secondary-worthwhile? db index attribute query-spec)
             (let [spec-var (gensym "?scriptum-query-spec")]
               [(-> datalog
                    (update :in (fn [inputs]
                                  (conj (vec (or inputs ['$])) spec-var)))
                    (update :where conj
                            [(list 'datahike.pg.secondary/candidates
                                   idx-ident spec-var)
                             [entity-var '...]]))
                (conj (vec in-args) query-spec)])
             [datalog in-args])
           [datalog in-args])
         [datalog in-args])
       ;; A secondary is an optional access path. Missing adapters, an old
       ;; Datahike planner, or a generation that cannot serve this snapshot all
       ;; leave the exact primary scan unchanged.
       (catch Throwable _ [datalog in-args])))
   [query in-args]
   candidates))

(defn- restrict-to-integer-range
  [db query args {:keys [attribute lower upper entity-var]}]
  ;; Unique integer keys bound the number of index hits by the span. Avoid
  ;; materializing a second relation for wide ranges. The closed interval
  ;; includes both endpoints; the original predicates enforce exclusivity.
  (let [^java.util.List inputs (or (:in query) [])
        bound (fn [x]
                (if (symbol? x)
                  (let [i (.indexOf inputs x)]
                    (when (pos? i) (nth args (dec i) nil)))
                  x))
        lower (bound lower)
        upper (bound upper)]
    (if (and attribute (int? lower) (int? upper) (<= 0 (-' upper lower) 128)
             (not-any? #{entity-var} (flatten inputs))
             (some #{[entity-var (keyword (namespace attribute) "db-row-exists") true]}
                   (:where query))
             (:db/unique (get (dbi/-schema db) attribute)))
      (let [rows (d/index-range db {:attrid attribute :start lower :end upper})]
        [(update query :in #(conj (vec (or % '[$])) [entity-var '...]))
         (conj (vec args) (mapv :e rows))])
      [query args])))

(defn- matching-stratum-secondary [db attribute]
  (when (not-null-attribute? db attribute)
    (some (fn [[ident entry]]
            (when (and (= :stratum (:db.secondary/type entry))
                       (contains? (set (:db.secondary/attrs entry)) attribute)
                       (contains? #{nil :ready} (:db.secondary/status entry)))
              (when-let [index (get (:secondary-indices db) ident)]
                [ident index])))
          (dbi/-schema db))))

(defn- restrict-to-scalar-order-candidates
  "Use an immutable Stratum generation for exact B-tree-shaped top-N order.

   The primary Datalog query still evaluates all WHERE predicates and performs
   final PostgreSQL ordering. If those predicates under-fill the candidate
   page, exec-select retries the untouched exact query."
  [db query in-args
   {:keys [entity-var attribute direction nulls where candidate-limit] :as spec}]
  (if-let [candidate-page (and spec (candidate-page-entrypoint))]
    (try
      ;; Stratum currently indexes values rather than absent/NULL rows. Even a
      ;; NOT NULL column can use either PostgreSQL default NULL placement; an
      ;; explicit non-default clause is harmless because no NULL is possible.
      (if-let [[idx-ident index] (matching-stratum-secondary db attribute)]
        (let [query-spec {:attribute attribute
                          :direction direction
                          :nulls nulls
                          :where where}
              candidates
              (loop [continuation nil
                     remaining (long candidate-limit)
                     seen-continuations #{}
                     acc []]
                (let [request (cond-> {:limit (min 256 remaining)}
                                continuation (assoc :continuation continuation))
                      page (candidate-page db idx-ident index query-spec nil request)
                      page-candidates (vec (take remaining (:candidates page)))
                      acc (into acc page-candidates)
                      remaining (- remaining (count page-candidates))
                      next-continuation (:continuation page)]
                  (cond
                    (or (zero? remaining) (:exhausted? page)) acc
                    (empty? page-candidates)
                    (throw (ex-info "Non-exhausted scalar candidate page was empty"
                                    {:index-ident idx-ident
                                     :continuation next-continuation}))
                    (contains? seen-continuations next-continuation)
                    (throw (ex-info "Scalar candidate continuation repeated"
                                    {:index-ident idx-ident
                                     :continuation next-continuation}))
                    :else
                    (recur next-continuation remaining
                           (conj seen-continuations next-continuation) acc))))
              eids (->> candidates
                        (keep (fn [candidate]
                                (when (= attribute (:attribute candidate))
                                  (:entity-id candidate))))
                        distinct
                        vec)
              query (update query :in
                            (fn [inputs]
                              (conj (vec (or inputs ['$]))
                                    [entity-var '...])))]
          [query (conj (vec in-args) eids)
           {:kind :stratum-order
            :candidate-count (count eids)
            :candidate-limit candidate-limit}])
        [query in-args nil])
      (catch Exception _ [query in-args nil]))
    [query in-args nil]))

(defn- zero-vector?
  [^floats v]
  (loop [i 0]
    (cond
      (= i (alength v)) true
      (zero? (aget v i)) (recur (inc i))
      :else false)))

(defn- matching-vector-secondary
  [db {:keys [attribute metric query-vector]}]
  (let [^floats query-vector query-vector
        schema (dbi/-schema db)
        attr-schema (get schema attribute)]
    (when (and (= :db.type/float-array (:db/valueType attr-schema))
               (= :db.cardinality/one (:db/cardinality attr-schema)))
      (some (fn [[ident entry]]
              (let [config (:db.secondary/config entry)]
                (when (and (= :proximum (:db.secondary/type entry))
                           (contains? (set (:db.secondary/attrs entry)) attribute)
                           (= metric (:distance config))
                           (= (long (:dim config -1)) (alength query-vector))
                           (contains? #{nil :ready} (:db.secondary/status entry)))
                  (when-let [index (get (:secondary-indices db) ident)]
                    [ident index]))))
            schema))))

(defn- restrict-to-vector-candidates
  "Use a ready Proximum index as a filter-aware candidate source.

   The returned query still evaluates the exact pgvector distance expression,
   sorts it, and applies LIMIT. Any missing protocol/backend, stale lifecycle
   state, malformed query vector, or adapter failure declines the optimization
   and returns the original query unchanged. This makes secondary-index
   availability an optional access path. Selecting an approximate-recall ANN
   index can intentionally change membership, as it can in pgvector; exact
   recheck guarantees distances and predicates only within its candidates.

   WHERE-bearing plans use the generic external-engine clause so Datahike can
   run selective predicates first and pass their EntityBitSet to Proximum's
   native filtered HNSW search.  An unfiltered top-k has no upstream relation
   to compose, so materialize its bounded candidate page once and pass the
   entity IDs to the authoritative Datalog distance/recheck query.  This avoids
   routing a ten-row access path through the general external-engine planner
   while keeping projection, exact distance, ordering, and LIMIT in one SQL
   implementation."
  [db query in-args
   {:keys [entity-var attribute metric query-vector limit candidate-limit ef
           prefer-entity-filter?] :as spec}]
  (if spec
    (try
      (let [query-vector (pg-vector/coerce query-vector)]
        ;; Cosine has no ordering for a zero query vector. pgvector's HNSW
        ;; index does not index zero vectors for cosine distance; exact scan is
        ;; therefore the only semantics-preserving path for this shape.
        (if (and (= :cosine metric) (zero-vector? query-vector))
          [query in-args nil]
          (if-let [[idx-ident index]
                   (matching-vector-secondary db (assoc spec :query-vector query-vector))]
            (let [candidate-limit (max 1 (long (or candidate-limit limit)))
                  query-spec {:vector query-vector
                              :k candidate-limit
                              :candidate-limit candidate-limit
                              :ef (or ef 40)}
                  external-plan
                  (fn []
                    (let [spec-var (gensym "?proximum-query-spec")
                          candidate-fn (if prefer-entity-filter?
                                         'datahike.pg.secondary/filtered-candidates
                                         'datahike.pg.secondary/candidates)]
                      [(-> query
                           (update :in (fn [inputs]
                                         (conj (vec (or inputs ['$])) spec-var)))
                           (update :where conj
                                   [(list candidate-fn idx-ident spec-var)
                                    [entity-var '...]]))
                       (conj (vec in-args) query-spec)
                       {:kind :proximum-filter-aware
                        :candidate-limit candidate-limit
                        :ef (:ef query-spec)}]))]
              (if prefer-entity-filter?
                (external-plan)
                ;; Candidate paging is optional so a released/third-party
                ;; adapter that only implements ISecondaryIndex keeps using
                ;; the external-engine path.  Current Proximum generations
                ;; take this bounded lane.
                (if-let [candidate-page (candidate-page-entrypoint)]
                  (try
                    (let [page (candidate-page
                                db idx-ident index query-spec nil
                                {:limit candidate-limit})
                          eids (->> (:candidates page)
                                    (keep (fn [candidate]
                                            (when (= attribute
                                                     (:attribute candidate))
                                              (:entity-id candidate))))
                                    distinct
                                    vec)
                          query (update query :in
                                        (fn [inputs]
                                          (conj (vec (or inputs ['$]))
                                                [entity-var '...])))]
                      [query (conj (vec in-args) eids)
                       {:kind :proximum-materialized
                        :candidate-count (count eids)
                        :candidate-limit candidate-limit
                        :precision (:precision page)
                        :recall (:recall page)
                        :ordering (:ordering page)
                        :ef (:ef query-spec)}])
                    (catch Exception _
                      (external-plan)))
                  (external-plan))))
            [query in-args nil])))
      ;; Candidate scans are optional accelerators. The exact scan is both the
      ;; compatibility path and the fail-safe for an adapter generation that
      ;; cannot serve this snapshot.
      (catch Exception _ [query in-args nil]))
    [query in-args nil]))

(defn- select-rows*
  "The row-producing half of `exec-select`: run the plan and apply every
   server-side pass (hidden-column stripping, windows, HAVING, compound
   aggregates, deferred correlated subqueries, DISTINCT, nextval markers).
   Returns {:results :find-aliases :query :query-db}, or {:literal? true
   :results :find-aliases} for a table-free SELECT.

   Set-operation branches run through here too. They had a reduced copy
   of this pipeline that skipped the deferred passes, so a correlated
   scalar in a UNION branch answered its hidden correlation column instead
   of the subquery value (psql `\\d` reads pg_publication that way)."
  [ctx parsed]
  (let [{:keys [db tx-state session-state]} ctx
        {:keys [query find-aliases limit offset
                having has-aggregates? has-distinct?
                in-args hidden-count compound-exprs window-specs
                sql-order-by sql-limit sql-offset fetch-with-ties?
                post-window-order-by
                project-set project-order-by project-limit project-offset
                enriched-db literal-row literal-rows for-update]} parsed
        demand (first (:deferred-recursive-ctes parsed))]
    (cond
      (= :demand (:kind demand))
      (let [consumer (cond-> parsed *max-result-rows*
                             (update :limit min (inc *max-result-rows*)))]
        {:literal? true :results (enforce-result-row-cap (stmt/recursive-demand-rows demand consumer enriched-db))
         :find-aliases find-aliases})

      (or literal-row literal-rows)
      {:literal? true
       :results (or literal-rows [literal-row])
       :find-aliases find-aliases}

      :else
      (let [call-seen (java.util.IdentityHashMap.)
            resolve-result-value
            #(params/resolve-nextvals!
              % (fn [sequence-name]
                  (session-nextval! (:conn ctx) tx-state session-state sequence-name))
              nil call-seen)
            ;; Use the translation overlay for the immediate Simple Query
            ;; dispatch if its input is the exact execution snapshot. Prepared
            ;; plans and runtime catalog extensions refresh at execution.
            catalog-input (when-let [plan (:catalog-plan parsed)]
                            (catalog-read/scoped-query-db db (:catalog-tables parsed) plan))
            query-db (if-let [cats (:catalog-tables parsed)]
                       (cond
                         catalog-input catalog-input
                         (and (not (:catalog-read? parsed))
                              (:reuse-statement-catalogs? ctx)
                              (identical? db (::sql/catalog-source (meta parsed)))
                              (catalog/statement-stable-catalogs? cats))
                         enriched-db
                         :else (sql/enrich-db-with-catalogs db (dbi/-schema db) cats))
                       (or enriched-db db))
            ;; Parameterised recursive CTEs: enriched-db carries the CTE
            ;; schema from parse, but the rows depend on `$n` (bound only
            ;; now). Re-run each rule with the resolved in-args and fold the
            ;; data into query-db before the outer SELECT runs.
            query-db (if-let [specs (seq (:deferred-recursive-ctes parsed))]
                       (reduce (fn [d spec]
                                 (if (= :iterative (:kind spec))
                                   (stmt/materialize-recursive-iterative-rows! spec d)
                                   (stmt/materialize-recursive-rows! spec d)))
                               query-db specs)
                       query-db)
            hidden-count (or hidden-count 0)
            [exact-query exact-in-args]
            (restrict-to-text-candidates
             query-db query in-args (:secondary-text-candidates parsed))
            [exact-query exact-in-args]
            (if-let [spec (:primary-range parsed)]
              (restrict-to-integer-range query-db exact-query exact-in-args spec)
              [exact-query exact-in-args])
            [scalar-query scalar-in-args scalar-access]
            (restrict-to-scalar-order-candidates
             query-db exact-query exact-in-args
             (when-not for-update (:secondary-order-candidate parsed)))
            [query in-args vector-access]
            (restrict-to-vector-candidates
             query-db scalar-query scalar-in-args
             (when-let [candidate (when-not for-update (:secondary-candidate parsed))]
               (assoc candidate :ef (or (:hnsw-ef-search @session-state) 40))))
            run-query
            (fn [query-db datalog args]
              (let [;; Keep lock identity out of plan output metadata and source arity.
                    datalog (if-let [eid (:entity-var for-update)]
                              (cond-> (update datalog :find conj eid)
                                (seq (:with datalog)) (update :with #(filterv (partial not= eid) %)))
                              datalog)
                    safe-cap? (not (or having has-distinct? project-set for-update
                                       ;; Datahike's :with is how the SQL
                                       ;; lowering retains bag multiplicity.
                                       ;; Attaching :limit changes that shape
                                       ;; to set semantics even when the limit
                                       ;; is not reached, so bag queries rely
                                       ;; on the final pre-wire guard instead.
                                       (seq (:with datalog))))
                    cap-limit (when (and safe-cap? *max-result-rows*)
                                (inc *max-result-rows*))
                    ;; The user's LIMIT/OFFSET may only be pushed into
                    ;; Datalog when nothing AFTER the scan can still change
                    ;; which rows there are. `safe-cap?` already names those
                    ;; cases for the safety cap -- DISTINCT, HAVING,
                    ;; set-returning projections, row locking, bag `:with`
                    ;; -- and the user's own limit was pushed down
                    ;; regardless. `SELECT DISTINCT t.id … LIMIT 2` asked
                    ;; Datalog for two JOINED rows, got the same molecule
                    ;; twice, and deduplicated them to one: fewer rows than
                    ;; the limit, silently.
                    pushable? (limit-pushable? datalog parsed)
                    query-limit (cond
                                  (and limit pushable? cap-limit)
                                  (min (long limit) cap-limit)
                                  (and limit pushable?) limit
                                  :else cap-limit)
                    q-input (params/declare-scoped-inputs
                             (cond-> datalog
                               (some? query-limit) (assoc :limit query-limit)
                               (and offset pushable?) (assoc :offset offset)
                               :always (assoc :cancel (current-cancel))))]
                ;; Runtime subquery closures execute inside d/q. Bind the
                ;; statement's effective query DB, not merely the connection's
                ;; raw snapshot: CTEs and derived relations live in `query-db`.
                (binding [params/*runtime-db* (if catalog-input db query-db)
                          regoid/*db* (if catalog-input db query-db)
                          regoid/*relation-db* (or regoid/*relation-db* regoid/*db* db)]
                  (if (seq args)
                    (run-param-query q-input #(apply d/q q-input query-db args))
                    (run-param-query q-input #(d/q q-input query-db))))))
            candidate-results (if-let [spec (:bound-working parsed)]
                                (stmt/bound-working-rows db spec)
                                (run-query query-db query in-args))
            ;; WHERE-bearing ANN plans now feed their upstream entity relation
            ;; into Proximum before search; the exact SQL predicate still
            ;; rechecks every returned row. Approximate search (or a bounded
            ;; scalar top-N followed by an unpushed predicate) can nevertheless
            ;; under-fill LIMIT. Until the candidate API supports adaptive
            ;; feedback, fail over to the exact primary scan for that shape.
            ;; It costs one bounded attempt but never returns a silently short
            ;; page; full ANN pages retain pgvector's approximate membership.
            results (if (and (or vector-access scalar-access)
                             (pos-int? limit)
                             (< (count candidate-results) limit))
                      (run-query query-db exact-query exact-in-args)
                      candidate-results)
            locking? (and for-update (:table for-update))
            ;; EvalPlanQual revisits only the originally selected tuple.
            ;; A complete rerun would introduce rows inserted after Bind.
            recheck (when locking?
                      (fn [current eid]
                        (when-not (and (:single-relation? for-update) (nil? enriched-db)
                                       (not (:runtime-subqueries? parsed))
                                       (not (:correlated-subqueries parsed)))
                          (throw (ex-info "could not serialize access due to concurrent update"
                                          {:error :serialization-failure})))
                        (let [datalog (update exact-query :in
                                              #(conj (vec (or % ['$])) (:entity-var for-update)))]
                          (first (run-query current datalog (conj (vec exact-in-args) eid))))))
            lock-rows (if locking?
                        #(lock-selected-rows query-db ctx for-update recheck %)
                        identity)
            ;; SQL requires: aggregate on empty result → one row with defaults
            ;; COUNT(*) → 0, SUM/AVG/MIN/MAX → NULL.
            ;; This applies ONLY when there is no GROUP BY — i.e.
            ;; every :find element is an aggregate form. With a
            ;; group-by column in :find (a plain `?var` element),
            ;; an empty result means zero matching groups, so PG
            ;; returns zero rows. The earlier always-on default
            ;; synthesis turned `WHERE …→ 0 rows GROUP BY status`
            ;; into a single bogus `[null, 0]` row.
            ;; `empty-aggregate-row` applies the rule and builds the
            ;; row; it answers nil when a grouping column is present,
            ;; which is the case that must stay at zero rows. The
            ;; `all-aggregates?` pre-test duplicated a WEAKER version of
            ;; that rule -- it had no way to tell a constant from a
            ;; grouping column, because a constant reaches `:find` as a
            ;; var bound by `[(identity "x") ?v1]` -- so `SELECT 'x',
            ;; count(*) FROM t WHERE false` answered zero rows.
            results (or (when (and has-aggregates? (empty? (seq results)))
                          (expr/empty-aggregate-row query in-args))
                        results)
            ;; Volatile ORDER BY expressions belong below Sort and are
            ;; evaluated for every input row, including rows later removed by
            ;; OFFSET/LIMIT. Resolve only the key columns here; other SELECT
            ;; expressions remain lazy until their row survives shaping.
            results (if (seq sql-order-by)
                      (let [idxs (mapv first (partition 3 sql-order-by))]
                        (map (fn [row]
                               (let [rv (if (sequential? row) (vec row) [row])]
                                 (reduce (fn [r idx]
                                           (if (< idx (count r))
                                             (update r idx resolve-result-value)
                                             r))
                                         rv idxs)))
                             results))
                      results)
            ;; Server-side null-safe sort (when ORDER BY has nullable columns).
            ;; With LIMIT n (+ OFFSET o) only the first n+o sorted rows are
            ;; ever emitted, so a bounded top-k selection replaces the full
            ;; sort. Restricted to where the sort+trim is the final
            ;; row-shaping step: HAVING and window functions run AFTER this
            ;; point in the pipeline, so those keep the full-sort path
            ;; (top-k replicates the stable tie order, but the full sort is
            ;; the reference behavior — prefer it in doubt). Also skipped
            ;; when n+o covers half the result or more, where the heap
            ;; bookkeeping has nothing left to win.
            ;; DISTINCT belongs BEFORE ORDER BY and LIMIT. SQL evaluates
            ;; window functions, then SELECT/DISTINCT, then ORDER BY, then
            ;; LIMIT -- and plain DISTINCT ran last of all here, after the
            ;; limit had already been taken off the duplicated rows:
            ;; `SELECT DISTINCT t.id FROM atom JOIN mol t … LIMIT 2`
            ;; returned ONE row, because the two rows the limit kept were
            ;; the same molecule twice.
            ;;
            ;; Only when there are no window functions. With them the
            ;; later dedup is in the right place already, since a window
            ;; is evaluated over the rows BEFORE DISTINCT removes any --
            ;; deduplicating here would change what each window sees.
            results (if (and has-distinct?
                             (nil? (:distinct-on-n parsed))
                             (empty? window-specs))
                      (fns/distinct-by-value (map resolve-result-value results))
                      results)
            ;; …and when it could not be pushed down, the limit has to be
            ;; taken HERE, off the finished rows. It used to be pushed
            ;; unconditionally, so this had nothing to do; not pushing it
            ;; without applying it here would drop the limit altogether.
            ;; …and when it could not be pushed down, the limit has to
            ;; be taken off the finished rows -- but NOT here when a
            ;; window is still to be computed. PostgreSQL evaluates a
            ;; window over the whole result and only then trims, so
            ;; trimming here made `sum(i) OVER () … LIMIT 2` the sum of
            ;; the two kept rows (10200 where PostgreSQL says 47100).
            ;; The comment below already said so, but only the
            ;; `sql-order-by` branch acted on it, so the plain
            ;; `LIMIT`-with-a-window path kept trimming early.
            ;; Nor when the ORDER BY is on an output that only exists
            ;; after the compound step (`max(v) - min(v) AS spread …
            ;; ORDER BY spread LIMIT 2`): trimming here kept the first two
            ;; GROUPS, and sorting them afterwards could not bring back
            ;; the one that belonged.
            results (if (or (and locking? sql-order-by) (limit-pushable? query parsed)
                            (seq window-specs)
                            (seq post-window-order-by))
                      results
                      (cond->> (lock-rows results)
                        offset (drop offset)
                        limit  (take limit)))
            results (if sql-order-by
                      (let [null-safe-cmp (null-safe-order-cmp sql-order-by)
                            k (when sql-limit
                                (+ (long sql-limit) (long (or sql-offset 0))))
                            use-top-k? (and k (not locking?)
                                            (not fetch-with-ties?)
                                            (nil? having)
                                            (empty? window-specs)
                                            (< (* 2 k) (count results)))]
                        (if use-top-k?
                          (cond->> (top-k-sort k null-safe-cmp results)
                            sql-offset (drop sql-offset))
                          (let [sorted (lock-rows (sort null-safe-cmp results))]
                            ;; With window functions the OFFSET/LIMIT must wait:
                            ;; PostgreSQL evaluates a window over the whole
                            ;; result and only then trims, so trimming here made
                            ;; `sum(i) OVER ()` the sum of the LIMITed rows.
                            ;; The trim happens after the window pass instead.
                            (if (seq window-specs)
                              sorted
                              (let [offset-results (cond->> sorted
                                                     sql-offset (drop sql-offset))]
                                (if fetch-with-ties?
                                  (take-with-ties sql-limit null-safe-cmp offset-results)
                                  (cond->> offset-results
                                    sql-limit (take sql-limit))))))))
                      results)
            ;; PostgreSQL's ProjectSet sits above the base scan/sort and below
            ;; the final LIMIT. SRF arguments ride as hidden query columns;
            ;; expand each base row now, zip multiple SRFs to the longest with
            ;; NULL padding, and only then apply an SRF-output ORDER BY and the
            ;; statement's OFFSET/LIMIT.
            results (if (seq project-set)
                      (stmt/apply-project-set results project-set)
                      results)
            results (if (seq project-order-by)
                      (let [idxs (mapv first (partition 3 project-order-by))]
                        (map (fn [row]
                               (let [rv (if (sequential? row) (vec row) [row])]
                                 (reduce (fn [r idx]
                                           (if (< idx (count r))
                                             (update r idx resolve-result-value)
                                             r))
                                         rv idxs)))
                             results))
                      results)
            results (if (seq project-order-by)
                      (sort (null-safe-order-cmp project-order-by) results)
                      results)
            results (if (seq project-set)
                      (let [offset-results (cond->> results
                                             project-offset (drop project-offset))]
                        (if (and fetch-with-ties?
                                 (or (seq project-order-by)
                                     (seq sql-order-by)))
                          (take-with-ties project-limit
                                          (null-safe-order-cmp
                                           (or project-order-by sql-order-by))
                                          offset-results)
                          (cond->> offset-results
                            project-limit (take project-limit))))
                      results)
            ;; DISTINCT ON (exprs): keep the FIRST row of each run sharing
            ;; those expressions. They are the leading ORDER BY keys, so the
            ;; rows are already grouped by them here -- dedupe on the first N
            ;; sort columns. Plain DISTINCT dedupes the WHOLE row and so
            ;; returned every projection that happened to differ.
            ;;
            ;; Before the hidden-column trim below: an ON expression that is
            ;; not in the SELECT list rides as a hidden column, and keying on
            ;; it after the trim read past the end of every row.
            results (if-let [n (:distinct-on-n parsed)]
                      (let [idxs (mapv first (take n (partition 3 sql-order-by)))]
                        (if (empty? idxs)
                          results
                          (second
                           (reduce (fn [[seen acc] row]
                                     (let [rv (if (sequential? row) (vec row) [row])
                                           k (mapv #(nth rv % nil) idxs)]
                                       (if (contains? seen k)
                                         [seen acc]
                                         [(conj seen k) (conj acc row)])))
                                   [#{} []] results))))
                      results)
            ;; Apply HAVING filter BEFORE trimming hidden columns:
            ;; HAVING can reference an aggregate that wasn't in the SELECT
            ;; projection — translate-select appends such aggregates as
            ;; hidden find-elements, and the HAVING :col-idx points at
            ;; them. Trimming first would strip the column the filter
            ;; needs and silently drop every row.
            results (apply-having results having query in-args)
            ;; Strip hidden ORDER BY / HAVING-aggregate columns from
            ;; results and aliases.
            [results find-aliases]
            (if (pos? hidden-count)
              (let [visible (- (count (:find query)) hidden-count)]
                [(map (fn [row]
                        (if (sequential? row)
                          (vec (take visible row))
                          row))
                      results)
                 find-aliases])
              [results find-aliases])
            ;; Apply window functions: ROW_NUMBER, RANK, SUM OVER, etc.
            ;; Window specs reference column indices in the result tuples.
            ;; The window engine appends computed values to each row.
            [results find-aliases]
            (if (seq window-specs)
              (let [;; Ensure results are vectors of vectors
                    vec-results (mapv (fn [r] (if (sequential? r) (vec r) [r])) results)
                    windowed (window/execute-window-functions vec-results window-specs)
                    ;; Add window aliases
                    win-aliases (mapv (fn [spec]
                                        (or (:alias spec) (name (:op spec))))
                                      window-specs)
                    new-aliases (into (vec find-aliases) win-aliases)
                    visible-indices (window/window-projection-indices find-aliases window-specs)
                    final-results (mapv (fn [row]
                                          (mapv #(nth row % nil) visible-indices))
                                        windowed)
                    final-aliases (mapv #(nth new-aliases %) visible-indices)]
                [final-results final-aliases])
              [results find-aliases])
            ;; Expressions OVER aggregates: `max(a) - min(a)`,
            ;; `round(avg(x), 2)`, `coalesce(sum(x), 0)`. The translator
            ;; hoisted each aggregate into a hidden `__compound_` column and
            ;; left a FORM over the variables bound to them; evaluate it per
            ;; group and splice the value in.
            ;;
            ;; `expr/interpret-form` -- the same evaluator FILTER and the
            ;; correlated-CASE path use, over the same `datahike.pg.sql/*`
            ;; functions the Datalog path calls. This was a bespoke tree
            ;; walker that knew four arithmetic operators and nothing else,
            ;; so it was both a second implementation of SQL arithmetic
            ;; (`sum(id) / 2` had to special-case `sql-div` to avoid
            ;; answering a Ratio) and a ceiling on what could appear around
            ;; an aggregate at all.
            [results find-aliases]
            (if (seq compound-exprs)
              (stmt/apply-compound-projections results find-aliases query in-args compound-exprs
                                               (:defer-source-projection? ctx))
              [results find-aliases])
            ;; `ORDER BY` an output that only exists now -- a window
            ;; function, or an expression over aggregates. The whole sort
            ;; waits for it, because a two-key sort cannot be split across
            ;; two stages and still mean what SQL says, and the keys are
            ;; positions in the finished row.
            ;;
            ;; BELOW the compound step, not above it: `SUM(x)/12 AS m …
            ;; ORDER BY m` is spliced in by that step, and sorting before
            ;; it could only sort by the hidden aggregate column. A window
            ;; key is already computed by here either way.
            results (if (seq post-window-order-by)
                      (sort (null-safe-order-cmp post-window-order-by) results)
                      results)
            ;; The OFFSET/LIMIT deferred past those stages -- whichever
            ;; pair carries it. A sorted query puts it in `sql-limit`, an
            ;; unsorted one in `limit`, and honouring only the first left
            ;; the second trimming too early.
            results (if (or (seq window-specs) (seq post-window-order-by))
                      (let [o (or sql-offset offset)
                            l (or sql-limit limit)]
                        (cond->> results
                          o (drop o)
                          l (take l)))
                      results)
            ;; Correlated scalar subqueries (slice A — doc/correlated-lateral-
            ;; plan.md): run each inner SELECT per outer row with the
            ;; correlation columns bound into *from-bindings*, splice the
            ;; resulting value at its out-pos, and drop the hidden __corr_
            ;; columns. No-op when the query has no correlated subqueries.
            ;;
            ;; `stmt/resolve-correlated-rows`, which the derived-table
            ;; materialiser already uses. This site used to carry a copy of
            ;; it, on top of a copy of the four functions underneath it --
            ;; and the copies had already drifted: the OID splice the shared
            ;; one does here was a separate pass fifty lines below.
            ;; `find-aliases` rather than `(:find-aliases parsed)` because
            ;; the window and compound passes above may have extended it.
            [results find-aliases]
            (let [[rs as] (stmt/resolve-correlated-rows
                           sql/parse-sql
                           (assoc parsed :find-aliases find-aliases)
                           results query-db (dbi/-schema query-db) (:defer-source-projection? ctx))]
              [rs as])
            ;; Plain DISTINCT deduplicates the concrete projected row. DISTINCT
            ;; ON was already handled by its ordered key prefix above.
            results (if (and has-distinct? (nil? (:distinct-on-n parsed)))
                      (fns/distinct-by-value (map resolve-result-value results))
                      results)
            ;; Stateful SELECT projection calls are represented as inert
            ;; markers while Datalog shapes the result. Resolve only rows that
            ;; survived WHERE/ORDER/OFFSET/LIMIT. INSERT ... SELECT bypasses
            ;; this result formatter and deliberately leaves the same markers
            ;; for ordered, one-candidate-at-a-time preparation.
            results (if (:defer-source-projection? ctx) results (mapv resolve-result-value results))]
        {:results results :find-aliases find-aliases
         :query query :query-db query-db}))))

(defn- select-rows
  [ctx {:keys [values-rows sql-order-by sql-limit sql-offset fetch-with-ties? find-aliases] :as parsed}]
  (if-not values-rows
    (select-rows* ctx parsed)
    (let [offset (or sql-offset 0)
          _ (when (neg? offset)
              (throw (errors/pg-error :invalid-row-count-in-result-offset-clause
                                      {:message "OFFSET must not be negative"})))
          _ (when (and sql-limit (neg? sql-limit))
              (throw (errors/pg-error :invalid-row-count-in-limit-clause
                                      {:message "LIMIT must not be negative"})))
          cmp (when sql-order-by (null-safe-order-cmp sql-order-by))
          plans (cond
                  (= 0 sql-limit) []
                  (and sql-limit (nil? cmp)) (take (+' offset sql-limit) values-rows)
                  :else values-rows)
          rows (mapcat (fn [row]
                         (params/check-cancel!)
                         (:results (select-rows* ctx row))) plans)
          offset-rows (drop offset (if cmp (sort cmp rows) rows))
          results (cond
                    fetch-with-ties? (take-with-ties sql-limit cmp offset-rows)
                    sql-limit (take sql-limit offset-rows)
                    :else offset-rows)]
      {:literal? true :results results :find-aliases find-aliases})))

(defn- select-result-oids
  "The result column OIDs of a plain SELECT, as wire ints: schema-derived,
   blended with the parse-time OIDs, then the window outputs' and the
   correlated subqueries' own. `exec-select` advertises these, and CREATE
   TABLE AS builds its columns from the same ones.

   Resolved against the db the query ran on: when a derived table or an
   SRF in FROM materialised a virtual table (:enriched-db), its columns'
   :pg/type markers (generate_series -> int4) only live there."
  ^ints [parsed parsed-with-shape query-db]
  (let [{:keys [window-specs find-aliases]} parsed-with-shape
        schema-oids (compute-schema-oids parsed-with-shape query-db)
            ;; Blend parse-time OIDs (oid-infer)
        ;; over the -1 sentinel so empty
        ;; result sets and aggregate /
        ;; CAST / literal columns keep the
        ;; correct type when value inference
        ;; would otherwise fall back to TEXT.
        item-oids (effective-item-oids parsed)
        schema-oids (if (and item-oids (seq find-aliases))
                      (let [n (count find-aliases)
                            out (int-array n)]
                        (dotimes [i n]
                          (let [so (aget ^ints schema-oids i)
                                io (when (< i (count item-oids))
                                     (nth item-oids i))]
                            (aset out i
                                  (int (if io io so)))))
                        out)
                      schema-oids)
        ;; Window outputs are appended after the visible base
        ;; projection. Use their catalog-derived OIDs rather than
        ;; runtime classes: ntile is represented by a Long here but is
        ;; int4 in PostgreSQL, while lag/lead retain their input OID.
        schema-oids (if (seq window-specs)
                      (let [out (aclone ^ints schema-oids)
                            fallback-start (- (alength out) (count window-specs))]
                        (doseq [[i spec] (map-indexed vector window-specs)]
                          (when-let [o (:oid spec)]
                            (aset out (or (:out-pos spec) (+ fallback-start i)) (int o))))
                        out)
                      schema-oids)
        ;; Correlated subqueries: the spliced columns aren't schema/
        ;; item columns, so force each one's advertised OID (its
        ;; inner-projection :oid) at its out-pos — keeping the
        ;; execute-path encoding consistent with the RowDescription
        ;; describeResult sent (e.g. array_agg → text[] binary).
        schema-oids (if-let [cs (:correlated-subqueries parsed)]
                      (let [out (aclone ^ints schema-oids)]
                        (doseq [{:keys [out-pos oid]} (:subqueries cs)]
                          (when (< out-pos (alength out))
                            (aset-int out out-pos (types/oid->wire-int
                                                   (or oid PgWireServer/OID_TEXT)))))
                        out)
                      schema-oids)]
    (int-array (map types/oid->wire-int (blend-visible-item-oids parsed schema-oids)))))

(defn- values-typmods [{:keys [values-rows output-columns]}]
  (when (and values-rows (some :typmod output-columns))
    (int-array (map #(or (:typmod %) -1) output-columns))))

(defn- exec-select
  "Execute a SELECT. Handles literal-row table-free SELECTs, FOR
   UPDATE row-locking variants (skip / nowait / block), aggregate-on-
   empty default rows, server-side null-safe ORDER BY, hidden ORDER-BY
   column stripping, window functions, HAVING, compound aggregate
   expressions, DISTINCT-on-aggregates, and schema-derived OID
   computation for the result-set metadata."
  [ctx parsed]
  (let [{:keys [db]} ctx
        {:keys [literal? results find-aliases query query-db]} (select-rows ctx parsed)]
    (if literal?
      ;; Table-free SELECT: return literal row(s) directly.
      ;; :literal-rows is used by table-function expansions
      ;; (unnest(array_fill(...))) that produce N rows from
      ;; compile-time-known arguments. Pass :select-item-oids
      ;; (via a synthetic schema-oids array keyed by
      ;; -1 sentinel) so SELECT TRUE reports BOOL even when
      ;; value inference would look at a String.
      (let [item-oids (effective-item-oids parsed)
            schema-oids (when item-oids
                          (int-array
                           (map #(types/oid->wire-int (or % -1)) item-oids)))]
        (if-let [typmods (values-typmods parsed)]
          (.withColumnTypmods ^PgWireServer$QueryResult
           (format-query-result results find-aliases schema-oids typmods) typmods)
          (format-query-result results find-aliases schema-oids)))
      ;; Derive schema-based OIDs for proper type metadata.
      ;; Shared with describeResult; see compute-schema-oids.
      (let [parsed-with-shape (assoc parsed :find-aliases find-aliases :query query)
            ;; Result shape (final OIDs + column sources) is a pure function
            ;; of (statement, schema, aliases): cache it across executions.
            ;; Keyed on the parsed OBJECT (stable via the parse LRU /
            ;; prepared statements) and the schema OBJECT (stable across
            ;; non-DDL transactions). Only for the base db — an enriched-db
            ;; (CTE / SRF virtual tables) carries per-execution type info.
            shape-key (when (identical? query-db db)
                        [(pg-cache/identity-key
                          (or (::select-shape-plan parsed) parsed))
                         (pg-cache/identity-key (dbi/-schema db))
                         (catalog-basis/capture db)
                         find-aliases])
            cached-shape (when shape-key
                           (.get ^java.util.Map select-shape-cache shape-key))]
        (if cached-shape
          (let [[schema-oids sources] cached-shape
                result (format-query-result results find-aliases schema-oids
                                            (when sources (nth sources 2)))]
            (if sources
              (-> ^PgWireServer$QueryResult result
                  (.withColumnSources (first sources) (second sources))
                  (.withColumnTypmods (nth sources 2)))
              result))
          (let [schema-oids (select-result-oids parsed parsed-with-shape query-db)
                sources (compute-column-sources parsed-with-shape db)
                _ (when shape-key
                    (.put ^java.util.Map select-shape-cache shape-key
                          [schema-oids sources]))
                result (format-query-result results find-aliases schema-oids
                                            (when sources (nth sources 2)))]
            (if sources
              (-> ^PgWireServer$QueryResult result
                  (.withColumnSources (first sources) (second sources))
                  (.withColumnTypmods (nth sources 2)))
              result)))))))

(defn- exec-locking-statement [execute ctx parsed]
  ;; The wire opens a group through Sync (or the end of a simple message).
  ;; Embedded execute has no group owner to release statement locks.
  (if (and (or (:for-update parsed) (get-in parsed [:insert-source :source :for-update]))
           (not (:in-tx? @(:tx-state ctx))))
    (try
      (execute ctx parsed)
      (finally
        (release-session-locks! (:session-id @(:tx-state ctx)))
        (swap! (:tx-state ctx) assoc :owned-locks #{})))
    (execute ctx parsed)))

(defn- remap-tempids
  "Rewrite every string tempid in `form` (any string sitting in a
   `:db/id` position, plus every other occurrence of that same string —
   datahike resolves such strings as tempid references) by appending
   `suffix`. Returns `form` unchanged when it carries no tempids.

   Why this exists: a prepared INSERT bakes a single `(gensym \"new-…\")`
   tempid into its parsed `:tx-data`, and parse-sql results are LRU-
   cached / prepared statements are reused — so the SAME tempid string
   recurs on every execution of one statement. Committing several such
   executions in ONE `d/transact` (an implicit-tx group / executemany)
   would make datahike resolve the repeated tempid to a single entity and
   collapse the rows (last-writer-wins). Giving each execution a distinct
   tempid keeps every row its own entity."
  [form suffix]
  (let [tempids (volatile! #{})]
    (walk/postwalk
     (fn [x] (when (and (map? x) (string? (:db/id x)))
               (vswap! tempids conj (:db/id x)))
       x)
     form)
    (if (empty? @tempids)
      form
      (let [remap (into {} (map (fn [t] [t (str t suffix)])) @tempids)]
        (walk/postwalk (fn [x] (if (string? x) (get remap x x) x)) form)))))

(defn- freshen-tx-tempids
  "Give an INSERT's `:tx-data` fresh, execution-unique tempids (see
   remap-tempids). Applied once per Execute so a reused prepared
   statement / LRU-cached parse can't share a tempid across the rows that
   land in the same implicit-tx commit."
  [parsed]
  (if (and (= :insert (:type parsed)) (:tx-data parsed))
    (let [suffix (str "-" (gensym))]
      (cond-> (assoc parsed :tx-data (remap-tempids (:tx-data parsed) suffix))
        (contains? parsed :insert-candidates)
        (update :insert-candidates remap-tempids suffix)))
    parsed))

(defn- remap-row-operations
  "Keep buffered row writes addressed to the same temporary rows when
   replay allocates different entity IDs. Remap reference values as well as
   the entity operand."
  [db operations eid->tempid]
  (if (empty? eid->tempid)
    operations
    (mapv (fn [[op eid attr value :as operation]]
            (let [tempid (get eid->tempid eid)
                  value-tempid (get eid->tempid value)]
              (cond-> operation
                tempid (assoc 1 tempid)
                (and tempid (#{:db/retract :db/retractEntity} op))
                (vary-meta assoc ::transaction-local-retraction true)
                (and value-tempid (dbu/ref? db attr))
                (assoc 3 value-tempid))))
          operations)))

(declare query-output)

(defn- with-executed-source
  "An INSERT … SELECT's source plan with its SELECT already run, through
   the same row producers a client's SELECT goes through, against `db`.

   `materialize-insert-select` used to run the source's Datalog itself
   and then re-apply a reduced copy of the passes that follow it, so the
   rows inserted were not the rows the SELECT answers: HAVING kept every
   group, window functions were missing (`INSERT has more target columns
   than expressions`), DISTINCT ON kept every row, and an aggregate over
   no input inserted nothing.

   Only a source that needs one of those passes goes this way. Any
   other keeps the row-at-a-time path, where each row's volatile
   projections (nextval, a failing cast) run in order, interleave with
   the target's defaults and stop at the first error -- as PostgreSQL's
   projection above a scan or a Sort does. An Agg or WindowAgg node
   computes its output from the whole input, so for those PostgreSQL
   also finishes the source first."
  [ctx db insert-source]
  (let [source (:source insert-source)]
    (if (or (= :set-operation (:type source))
            (some #(let [v (get source %)] (if (coll? v) (seq v) v))
                  [:for-update :having :has-aggregates? :window-specs :distinct-on-n
                   :post-window-order-by :fetch-with-ties?
                   ;; An unsorted LIMIT/OFFSET is the pair `exec-select`
                   ;; pushes into Datalog; the row-at-a-time path never
                   ;; saw it and inserted every row.
                   :limit :offset]))
      (let [source-ctx (cond-> (assoc ctx :db db)
                         (:for-update source) (assoc :defer-source-projection? true))
            {:keys [rows]} (query-output source-ctx source)]
        (assoc insert-source :source (if (:for-update source)
                                       {:literal-rows rows :locking-source? true}
                                       {:literal-rows (vec rows)})))
      insert-source)))

(defn- conflict-target-locker [conn tx-state session-state table base-db]
  (let [session-id (:session-id @tx-state)
        branches (delay (inheritance/scan-branches base-db table))
        refresh? (#{"read committed" "read uncommitted"} (effective-isolation tx-state session-state))
        catalog (delay (catalog-basis/capture base-db))]
    (when (and session-id (nil? (:origin-db base-db)))
      (fn [first-candidate? db eid]
        (let [owner [(db-ring-key db) (physical-row-owner db table @branches eid)]
              key [owner eid]
              held? (contains? (:owned-locks @tx-state) key)]
          (lock-row-blocking! session-id tx-state owner eid row-lock-timeout-ms)
          (let [current (d/db conn)
                begin (:begin-max-tx @tx-state)
                end (:max-tx current)]
            (when (and (> (long end) (long begin))
                       (not= ::sequence-only (ring-write-eas-graced (db-ring-key current) begin end)))
              ;; A partial command or buffered write can contain speculative
              ;; entity IDs. A fresh snapshot would invalidate those identities.
              (when-not (and refresh? first-candidate? (empty? (:tx-buffer @tx-state)))
                (throw (ex-info "could not serialize access due to concurrent update"
                                {:error :serialization-failure})))
              (assert-catalog-current! @catalog current)
              ;; The key might now name a different entity. Discard just
              ;; this probe’s lock and acquire the re-probed target afresh.
              (when-not held?
                (swap! lock-registry #(if (= session-id (get % key)) (dissoc % key) %))
                (swap! tx-state update :owned-locks disj key))
              (swap! tx-state assoc :speculative-db current :begin-max-tx end)
              current)))))))

(defn- check-insert-source-identities! [parsed db]
  (when (and (:insert-source parsed) (not (:override-system? parsed)))
    (let [attrs (get-in parsed [:insert-source :source-attrs])]
      (reject-explicit-always-identities! [(zipmap attrs (repeat nil))] (:table parsed) db))))

(defn- exec-insert
  [ctx parsed]
  (let [{:keys [conn tx-state session-state]} ctx]
    (cond
      (:in-tx? @tx-state)
      (try
        (let [initial-state @tx-state
              _ (fire-statement-triggers! (:speculative-db initial-state) (:table parsed) :insert :before)
              spec-db (:speculative-db @tx-state)
              source? (contains? parsed :insert-source)
              call-seen (java.util.IdentityHashMap.)
              nextval-resolver (partial session-nextval! conn tx-state session-state)
              resolver #(params/resolve-nextvals! % nextval-resolver nil call-seen)
              source-db (or (:enriched-db parsed)
                            (get-in parsed [:insert-source :source :enriched-db])
                            spec-db)
              _ (check-insert-source-identities! parsed spec-db)
              parsed (if source?
                       (stmt/materialize-insert-select
                        (with-executed-source ctx source-db (:insert-source parsed))
                        source-db resolver)
                       parsed)
              table-name (:table parsed)
              prepared0 (prepare-insert-candidates
                         parsed spec-db resolver
                         (when (= :on-conflict (:insert-mode parsed))
                           (conflict-target-locker conn tx-state session-state table-name spec-db)))
              ;; ON CONFLICT has already fired these in the candidate fold.
              fired (if (= :on-conflict (:insert-mode parsed))
                      (:tx-data prepared0)
                      (fire-row-triggers spec-db table-name (:tx-data prepared0) :insert))
              parsed (note-suppressed parsed (:tx-data prepared0) fired)
              prepared (assoc prepared0 :tx-data fired)
              ;; A sequence created inside this transaction reserves into the
              ;; live speculative overlay. Preparation must not subsequently
              ;; replace that overlay with the snapshot captured before the
              ;; reservation (prepared batches would otherwise restart the
              ;; local sequence for every Execute).
              post-reservation-spec-db (:speculative-db @tx-state)
              durable-db (d/db conn)
              reservation-only-advance?
              (and (empty? (:tx-buffer initial-state))
                   (> (long (:max-tx durable-db))
                      (long (:begin-max-tx initial-state)))
                   (= ::sequence-only
                      (ring-write-eas-graced
                       (db-ring-key durable-db)
                       (:begin-max-tx initial-state)
                       (:max-tx durable-db))))
              final-base (if reservation-only-advance?
                           durable-db
                           post-reservation-spec-db)
              constraint-plan (row-constraint-plan final-base table-name)
              constrain #(column-constraint-operations % table-name constraint-plan)
              expected-catalog (or *statement-catalog-basis*
                                   (catalog-basis/capture final-base))
              tx-data (guard-catalog-tx (constrain (:tx-data prepared))
                                        expected-catalog)
              spec-report (dc/with final-base (guard-materialized-upsert tx-data parsed))
              _ (unique-constraints/validate-report! spec-report)
              _ (restore-prepared-insert-outcome! parsed prepared)
              replay (replay-insert-ids final-base (:eid->tempid @tx-state)
                                        constraint-plan (:tx-data prepared) constrain
                                        (= :plain (:insert-mode parsed)))
              commit-tx-data (guard-materialized-upsert
                              (if replay
                                (guard-catalog-tx [replay] expected-catalog)
                                tx-data)
                              parsed)
              new-tempids (into {} (keep (fn [[tid eid]] (when (string? tid) [eid tid])))
                                (:tempids spec-report))
              db-after (:db-after spec-report)
              returning-result
              (when-let [returning (:returning parsed)]
            ;; RETURNING: read values from speculative db-after.
            ;; Order matters — Odoo matches RETURNING rows positionally
            ;; to VALUES. Extract tempids from the parsed tx-data
            ;; (preserves VALUES order) and resolve each to an eid.
            ;; Falls back to hash-order if tempids can't be recovered
            ;; (e.g. ON CONFLICT path where tx-data is :db.fn/call).
                (let [ns-prefix (str table-name "/")
                      tempids-map (:tempids spec-report)
                      has-row? (fn [eid]
                                 (some (fn [^datahike.datom.Datom d]
                                         (let [a (.-a d)]
                                           (and (keyword? a)
                                                (.startsWith (str (namespace a) "/") ns-prefix))))
                                       (d/datoms db-after :eavt eid)))
                  ;; ON CONFLICT path records row-positional eids/tempids
                  ;; via :row-refs atom set in translate-insert.
                  ;; Non-ON-CONFLICT path uses :db/id tempids on entity maps.
                      ordered-refs (if-let [refs (:row-refs parsed)]
                                     @refs
                                     (keep #(when (and (map? %) (string? (:db/id %)))
                                              (:db/id %))
                                           (:tx-data parsed)))
                      ordered-eids (vec (keep (fn [ref]
                                                (cond
                                              ;; already an eid (DO UPDATE case)
                                                  (integer? ref) ref
                                              ;; tempid string — resolve via tempids map
                                                  (string? ref) (get tempids-map ref)
                                                  :else nil))
                                              ordered-refs))
                      data-eids (if (seq ordered-eids)
                                  (filterv has-row? ordered-eids)
                                  (filterv has-row? (vals tempids-map)))]
                  (build-returning-result returning db-after spec-db data-eids table-name
                                          (:alias parsed) (:schema db-after) :insert)))]
          ;; Publish the speculative write only after RETURNING succeeds.
          (swap! tx-state (fn [ts]
                            (-> ts
                                (update :tx-buffer read-view/append-report commit-tx-data spec-report)
                                (assoc :speculative-db db-after)
                                (cond-> reservation-only-advance?
                                  (assoc :begin-max-tx (:max-tx durable-db)))
                                (update :eid->tempid merge new-tempids))))
          ;; AFTER triggers fire whether or not there is a RETURNING
          ;; clause. They sat INSIDE the `(or returning-result …)`
          ;; fallback, so `INSERT … RETURNING` ran none of them --
          ;; while `UPDATE … RETURNING` and `DELETE … RETURNING` did.
          (let [after-rows (fn [] (let [after-db (:speculative-db @tx-state)]
                                    (mapv (fn [e] {:new (row-entity->columns
                                                         after-db table-name e)})
                                          (filter map? (:tx-data prepared)))))]
            (fire-after-row-triggers! (:speculative-db @tx-state)
                                      table-name :insert after-rows)
            (fire-statement-triggers! (:speculative-db @tx-state)
                                      table-name :insert :after after-rows))
          (or returning-result
              (empty-result (str "INSERT 0 " (insert-affected-count parsed)))))
        (catch Exception e
          (swap! tx-state assoc :aborted? true)
          (classified-error "INSERT error: " e)))

      ;; Autocommit on a non-wire path (direct .execute / run-sql, where
      ;; no implicit transaction was opened): commit the single statement
      ;; directly. Wire writes never reach here — the dispatch opens an
      ;; implicit transaction first, so they take the :in-tx? branch. The
      ;; former deferred-CC "batchable" path was retired once implicit-tx
      ;; took over grouping (see doc/design-alignment.md).
      :else
      (let [source? (contains? parsed :insert-source)
            db (d/db conn)
            call-seen (java.util.IdentityHashMap.)
            nextval-resolver (partial session-nextval! conn tx-state session-state)
            resolver #(params/resolve-nextvals! % nextval-resolver nil call-seen)
            source-db (or (:enriched-db parsed)
                          (get-in parsed [:insert-source :source :enriched-db])
                          db)
            _ (check-insert-source-identities! parsed db)
            parsed (if source?
                     (stmt/materialize-insert-select
                      (with-executed-source ctx source-db (:insert-source parsed))
                      source-db resolver)
                     parsed)]
        (execute-insert
         conn parsed nextval-resolver call-seen
         :tx-wrap (:tx-wrap ctx))))))

(defn- locked-write-targets
  "Match UPDATE/DELETE targets and lock their physical rows. READ COMMITTED
   may recompute on a newer basis. A transaction snapshot keeps its original
   matches and rejects rows written since that snapshot (nodeModifyTable.c)."
  [{:keys [conn tx-state session-state]} parsed match]
  (let [session-id (:session-id @tx-state)
        fixed? (transaction-snapshot? tx-state session-state)]
    (when (and (not fixed?) (empty? (:tx-buffer @tx-state)))
      (rebase-tx-state! conn tx-state))
    (loop []
      (let [{:keys [speculative-db] :as state} @tx-state
            result (with-cte-namespaces parsed (match speculative-db))
            ;; Evaluating a SET expression may reserve sequence values. Their
            ;; proven sequence-only window is already checkpointed by nextval.
            ;; Retrying from the pre-evaluation watermark would run it again.
            begin-max-tx (:begin-max-tx @tx-state)
            ;; A speculative insert can allocate the same integer EID as an
            ;; unrelated concurrent insert. Only durable snapshot rows share
            ;; a lock identity and a version to validate.
            eids (filterv #(and (integer? %) (not (private-snapshot-row? state %))) (:eids result))]
        (if (and session-id (seq eids) (nil? (:origin-db speculative-db)))
          (do
            (lock-physical-rows! speculative-db (:table parsed) session-id tx-state eids)
            ;; The holder can commit immediately before our first probe. Check
            ;; after acquiring the locks, even when acquisition never waited.
            (if fixed?
              (do
                (when ((row-version-check conn (:transaction-snapshot state) begin-max-tx nil) eids)
                  (stale-row!))
                result)
              (do
                (rebase-tx-state! conn tx-state)
                (if (= begin-max-tx (:begin-max-tx @tx-state))
                  result
                  (recur)))))
          result)))))

(defn- exec-update
  [ctx parsed]
  (let [{:keys [conn schema tx-state]} ctx]
    (if (:in-tx? @tx-state)
      (try
        (let [{:keys [eids tx-data] :as built}
              (locked-write-targets ctx parsed #(build-update-tx ctx % schema parsed))
              spec-db (:speculative-db @tx-state)
              eid->tempid (:eid->tempid @tx-state)
              {:keys [tx-data after-rows after-groups updated-eids changed-columns]}
              (prepare-update-effects spec-db schema parsed tx-data eids)
              ;; Apply to speculative-db with ORIGINAL entity IDs
              spec-report (dc/with spec-db tx-data)
              _ (unique-constraints/validate-report! spec-report)
              commit-tx-data (remap-row-operations spec-db tx-data eid->tempid)
              db-after (:db-after spec-report)
              returning-result
              (when-let [returning (:returning parsed)]
                (build-returning-result returning db-after spec-db updated-eids (:table parsed)
                                        (:alias parsed) (:schema db-after) :update built))]
          ;; A failing RETURNING projection aborts the statement without
          ;; changing the transaction's speculative image or commit buffer.
          (swap! tx-state (fn [ts]
                            (-> ts
                                (update :tx-buffer read-view/append-report (guard-catalog-tx commit-tx-data) spec-report)
                                (assoc :speculative-db db-after))))
          (fire-physical-after-triggers! (:speculative-db @tx-state)
                                         :update after-groups changed-columns)
          (fire-statement-triggers! (:speculative-db @tx-state) (:table parsed)
                                    :update :after after-rows changed-columns)
          (or returning-result
              (empty-result (str "UPDATE " (count updated-eids)))))
        (catch Exception e
          (swap! tx-state assoc :aborted? true)
          (classified-error "UPDATE error: " e)))
      (execute-update ctx conn parsed schema :tx-wrap (:tx-wrap ctx)))))

(defn- fk-delete-snapshot-guard [basis]
  ;; The read set includes missing child rows. A concurrent INSERT can
  ;; introduce a reference even if none of this DELETE's write keys
  ;; overlap it. Compare at the writer, including on buffer replay.
  [:db.fn/call
   (fresh-insert-fn
    (fn [db]
      (when (and (not= basis (:max-tx db))
                 (not= ::sequence-only
                       (ring-write-eas-graced (db-ring-key db) basis (:max-tx db))))
        (throw (ex-info "could not serialize foreign-key delete action"
                        {:error :serialization-failure
                         :detail "database advanced while ON DELETE SET NULL was evaluated"})))
      []))])

(defn- refresh-fk-generated-values [db table tx-data eids]
  (let [plan (row-constraint-plan db table)
        generated (:generated-columns plan)]
    (if (seq generated)
      (into tx-data
            (mapcat (fn [[eid {:keys [new base]}]]
                      (let [attrs (into {} (map (fn [[column value]]
                                                  [(keyword table column) value])) new)
                            values (generated-column-values attrs plan (:schema db) db)]
                        (keep (fn [{:keys [attr]}]
                                (let [value (get values attr)]
                                  (when (not= (get base attr) value)
                                    (assignment-op eid base attr value (:schema db) db))))
                              generated))))
            (update-rows-from-ops db table tx-data eids))
      tx-data)))

(defn- exec-fk-set-null! [tx-state {:keys [child-table child-cols] :as fk} parent-key]
  ;; As in PostgreSQL's RI trigger, run one child UPDATE per parent key
  ;; and constraint. Trigger statements see the same speculative database.
  (let [db (:speculative-db @tx-state)
        eids (vec (find-fk-child-rows db fk parent-key))
        columns (set child-cols)
        changes (into []
                      (mapcat (fn [eid]
                                (map (fn [column value]
                                       [:db/retract eid (keyword child-table column) value])
                                     child-cols parent-key)))
                      eids)
        _ (fire-statement-triggers! db child-table :update :before nil columns)
        [changes _ updated-eids] (apply-before-row-updates db child-table changes columns eids)
        db (:speculative-db @tx-state)
        changes (refresh-fk-generated-values db child-table changes updated-eids)
        _ (check-update-identity-collisions! db (:schema db) changes)
        _ (check-not-null-on-update! db changes)
        _ (check-updates-against-row-constraints! db child-table child-table changes)
        _ (enforce-fk-restrict-on-update! db child-table changes)
        after-rows (mapv #(select-keys % [:old :new])
                         (vals (update-rows-from-ops db child-table changes updated-eids)))]
    (when (seq changes)
      (let [report (dc/with db changes)
            _ (unique-constraints/validate-report! report)
            commit-data (remap-row-operations db changes (:eid->tempid @tx-state))]
        (swap! tx-state
               (fn [state]
                 (-> state
                     (update :tx-buffer read-view/append-report commit-data report)
                     (assoc :speculative-db (:db-after report)))))))
    (let [after (:speculative-db @tx-state)]
      (fire-after-row-triggers! after child-table :update after-rows columns)
      (fire-statement-triggers! after child-table :update :after after-rows columns))))

(defn- exec-buffered-delete
  [{:keys [schema tx-state] :as ctx} parsed]
  (try
    (let [matched (locked-write-targets ctx parsed #(match-delete-rows ctx % schema parsed))
          spec-db (:speculative-db @tx-state)
          eid->tempid (:eid->tempid @tx-state)
          {:keys [eids deleted-eids set-null-actions after-groups after-rows]}
          (prepare-delete-effects spec-db (:table parsed) (:eids matched)
                                  #(:speculative-db @tx-state))
          write-db (:speculative-db @tx-state)
          returning-result (when-let [returning (:returning parsed)]
                             (build-returning-result returning spec-db spec-db eids
                                                     (:table parsed) (:alias parsed)
                                                     (:schema spec-db) :delete matched))
          spec-tx-data (mapv (fn [eid] [:db/retractEntity eid]) deleted-eids)
          spec-report (dc/with write-db spec-tx-data)
          commit-tx-data (guard-catalog-tx (remap-row-operations write-db spec-tx-data eid->tempid))
          guarded (if (seq set-null-actions)
                    (into [(fk-delete-snapshot-guard (:begin-max-tx @tx-state))] commit-tx-data)
                    commit-tx-data)]
      (swap! tx-state (fn [ts]
                        (-> ts
                            (update :tx-buffer read-view/append-report guarded spec-report)
                            (assoc :speculative-db (:db-after spec-report)))))
      (doseq [[fk parent-key] set-null-actions]
        (exec-fk-set-null! tx-state fk parent-key))
      (fire-physical-after-triggers! (:speculative-db @tx-state) :delete after-groups nil)
      (fire-statement-triggers! (:speculative-db @tx-state) (:table parsed)
                                :delete :after after-rows)
      (or returning-result (empty-result (str "DELETE " (count eids)))))
    (catch Exception e
      (swap! tx-state assoc :aborted? true)
      (classified-error "DELETE error: " e))))

(defn- exec-delete
  [{:keys [conn schema tx-state handler session-id cursors] :as ctx} parsed]
  (cond
    (:in-tx? @tx-state)
    (exec-buffered-delete ctx parsed)

    ;; The standalone handler API can call execute without a wire group.
    ;; Give triggered child updates the same rollback boundary there.
    (let [db (d/db conn)
          table (:table parsed)]
      (or (fk-set-null-reachable? db table)
          (some #(fk-set-null-reachable? db (:table %))
                (inheritance/scan-branches db table))))
    (do
      (open-implicit-tx! ctx)
      (try
        (let [result (exec-buffered-delete ctx parsed)]
          (if (.error ^PgWireServer$QueryResult result)
            (.rollbackImplicit ^PgWireServer$QueryHandler handler)
            (do
              (transact-tx-buffer! conn tx-state (:tx-wrap ctx))
              (end-tx! session-id tx-state cursors)))
          result)
        (catch Exception e
          (.rollbackImplicit ^PgWireServer$QueryHandler handler)
          (classified-error "DELETE error: " e))))

    :else
    (execute-delete ctx conn parsed schema :tx-wrap (:tx-wrap ctx))))

(defn- table-row-eids
  "All row entity-ids of `table` in `db` — union across EVERY attr in
   the table's namespace, not just the first (a row whose first column
   is NULL must still be found; see drop-table-tx!'s history note).
   Returns a set; empty when the table doesn't exist — TRUNCATE and
   DROP treat a missing table as empty, matching DELETE."
  [db table]
  (let [db-schema (dbi/-schema db)
        table-attrs (into []
                          (keep (fn [[attr-kw _]]
                                  (when (and (keyword? attr-kw)
                                             (= (namespace attr-kw) table))
                                    attr-kw)))
                          db-schema)]
    (into #{}
          (mapcat (fn [attr]
                    (map first
                         (d/q {:find '[?e]
                               :where [['?e attr]]}
                              db))))
          table-attrs)))

(defn- session-temp-storage? [name schema]
  (and (or (nil? schema) (= "pg_temp" schema))
       (str/starts-with? name temp-table-prefix)
       (some #{name} (vals (some-> regoid/*temp-tables* deref)))))

(defn- public-relation-fallback? [name schema]
  (or sql-ctx/*physical-table-names?*
      (= "public" schema)
      (session-temp-storage? name schema)
      (and (nil? schema) (some #{"public"} regoid/*search-path*))))

(defn- qualified-relation-object [db name schema]
  (when-let [namespace (catalog-objects/namespace-by-name db schema)]
    (catalog-objects/object-by-identity db catalog-objects/pg-class-oid
                                        (:datahike.pg.object/oid namespace) name)))

(defn- ddl-table-object [db name schema]
  (let [public catalog-objects/public-namespace-oid
        find-object #(catalog-objects/object-by-identity db catalog-objects/pg-class-oid % name)]
    (cond
      sql-ctx/*physical-table-names?*
      (or (catalog-objects/object-by-storage-name db name)
          (if schema (qualified-relation-object db name schema) (find-object public)))

      (session-temp-storage? name schema) (find-object public)

      schema (qualified-relation-object db name schema)

      :else
      (some #(find-object (:datahike.pg.object/oid %))
            (catalog-objects/explicit-search-namespaces db regoid/*search-path* types/pg-role-name)))))

(defn- ddl-target-name [db table schema]
  (let [tables regoid/*temp-tables*
        temp (get (if (instance? clojure.lang.IDeref tables) @tables tables) table)
        path regoid/*search-path*
        temp-first? (and temp (nil? schema)
                         (or (not (some #{"pg_temp"} path))
                             (not (binding [regoid/*search-path* (take-while #(not= "pg_temp" %) path)]
                                    (or (ddl-table-object db table nil)
                                        (and (public-relation-fallback? table nil)
                                             (table-exists? db table)))))))]
    (if (and temp (or (= "pg_temp" schema) temp-first?)) temp table)))

(defn- relation-definition-revision-tx
  "Record relation-storage rewrites independently of row/sequence values."
  [db names]
  (into []
        (mapcat (fn [name]
                  (when-let [object
                             (binding [sql-ctx/*physical-table-names?* true]
                               (ddl-table-object db name nil))]
                    (catalog-objects/bump-revision-tx
                     db catalog-objects/pg-class-oid
                     (:datahike.pg.object/oid object)))))
        (distinct names)))

(defn- restart-identity-tx-data
  "TRUNCATE … RESTART IDENTITY resets each owned sequence to its START."
  [db tables]
  (when (get (dbi/-schema db) :__seq__/name)
    (let [names (distinct (mapcat #(map :seq-name (sequence/owned-columns db %)) tables))]
      (into (sequence/install-called-attribute db)
            (mapcat (fn [seq-name]
                      (let [ref [:__seq__/name seq-name]
                            entity (sequence/entity-by-name db seq-name)]
                        (when entity
                          (into [[:db/add ref :__seq__/value (:__seq__/start entity 1)]
                                 [:db/add ref :__seq__/is-called false]]
                                (relation-definition-revision-tx db [seq-name]))))))
            names))))

(defn- exec-truncate
  "TRUNCATE [TABLE] t1, t2, … — retract every row of every listed
   table in ONE transaction (PG truncates the listed set atomically).
   No per-row FK enforcement: PG's TRUNCATE check is table-level and
   exempts referencing tables that are themselves in the list, which
   the row-level DELETE machinery would misfire on. Missing tables are
   treated as empty, like DELETE."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        db (or (:speculative-db @tx-state) (d/db conn))
        tables (mapv (fn [logical schema]
                       (let [name (ddl-target-name db logical schema)]
                         (if-let [object (ddl-table-object db name schema)]
                           (or (:datahike.pg.object/storage-name object) name)
                           (if (and (public-relation-fallback? name schema)
                                    (not (catalog-objects/object-by-storage-name db name)))
                             name
                             (throw (errors/pg-error :undefined-table
                                                     {:table (if schema (str schema "." logical) logical)}))))))
                     (:tables parsed) (or (:table-schemas parsed) (repeat nil)))]
    (if (:in-tx? @tx-state)
      (try
        (let [spec-db (:speculative-db @tx-state)
              eid->tempid (:eid->tempid @tx-state)
              eids (into [] (mapcat #(table-row-eids spec-db %)) tables)
              restart-tx (when (:restart-identity? parsed)
                           (restart-identity-tx-data spec-db tables))
              definition-tx (relation-definition-revision-tx spec-db tables)
              row-tx (mapv (fn [eid] [:db/retractEntity eid]) eids)
              metadata-tx (concat restart-tx definition-tx)
              spec-report (dc/with spec-db (into row-tx metadata-tx))
              commit-tx-data (into (remap-row-operations spec-db row-tx eid->tempid) metadata-tx)
              ;; BEFORE/AFTER TRUNCATE triggers. They were parsed,
              ;; stored, and reported in pg_trigger with the right
              ;; tgtype -- and never fired, because `matching-triggers`
              ;; was only ever called with :insert/:update/:delete. A
              ;; TRUNCATE trigger is STATEMENT level by definition.
              _ (doseq [t tables]
                  (fire-statement-triggers! spec-db t :truncate :before))]
          (swap! tx-state (fn [ts]
                            (-> ts
                                (update :tx-buffer into (guard-catalog-tx commit-tx-data))
                                (assoc :speculative-db (:db-after spec-report)))))
          (when (:restart-identity? parsed)
            (doseq [table tables
                    {:keys [seq-name]} (sequence/owned-columns (:speculative-db @tx-state) table)]
              (bump-local-sequence-generation! tx-state seq-name)))
          (doseq [t tables]
            (fire-statement-triggers! (:speculative-db @tx-state) t :truncate :after))
          (empty-result "TRUNCATE TABLE"))
        (catch Exception e
          (swap! tx-state assoc :aborted? true)
          (classified-error "TRUNCATE error: " e)))
      (try
        (let [db (d/db conn)
              eids (into [] (mapcat #(table-row-eids db %)) tables)
              restart-tx (when (:restart-identity? parsed)
                           (restart-identity-tx-data db tables))
              tx-data (into (mapv (fn [eid] [:db/retractEntity eid]) eids)
                            (concat restart-tx (relation-definition-revision-tx db tables)))
              tx-data ((:tx-wrap ctx identity) tx-data)]
          (doseq [t tables]
            (fire-statement-triggers! db t :truncate :before))
          (when (seq tx-data)
            (transact-recorded! conn tx-data))
          (doseq [t tables]
            (fire-statement-triggers! (d/db conn) t :truncate :after))
          (empty-result "TRUNCATE TABLE"))
        (catch Exception e
          (classified-error "TRUNCATE error: " e))))))

(defn- relation-creation-namespace [db schema temp? session-state]
  (let [public catalog-objects/public-namespace-oid
        namespace (if schema
                    (catalog-objects/namespace-by-name db schema)
                    (catalog-objects/creation-namespace
                     db (effective-search-path session-state) types/pg-role-name))]
    (cond
      (or temp? (and sql-ctx/*physical-table-names?* (nil? schema))) public
      (and schema (nil? namespace))
      (throw (ex-info (str "schema \"" schema "\" does not exist") {:sqlstate "3F000"}))
      :else (or (:datahike.pg.object/oid namespace) public))))

(defn- exec-ddl-create
  [ctx parsed]
  ;; Declarative partitioning is not modelled. Refuse it rather than create
  ;; an unpartitioned table that accepts rows PostgreSQL rejects; the
  ;; :pg-dump preset opts in to loading the parent as a plain empty table
  ;; (pg_dump puts the rows in the partitions).
  (when-let [strategy (:partition-by parsed)]
    (when-not (contains? (:silently-accept ctx) :partitioned-table)
      (throw (errors/pg-error :feature-not-supported
                              {:feature (str "PARTITION BY " strategy)}))))
  (let [{:keys [conn tx-state temp-tables session-id]} ctx
        ;; CREATE TABLE AS: run its query now, against this statement's
        ;; snapshot, and store what the query answers.
        parsed (if-let [inner (:ctas-select parsed)]
                 (let [{:keys [rows aliases oids]} (query-output ctx inner)]
                   (sql/ctas-finish (dissoc parsed :ctas-select) rows aliases oids
                                    (:db ctx)))
                 parsed)
        parsed (assoc parsed :namespace-oid (relation-creation-namespace
                                             (:db ctx) (:table-schema parsed) (:temp? parsed) (:session-state ctx)))
        logical (:temp-logical-name parsed)
        [^PgWireServer$QueryResult result created?]
        (execute-ddl-create conn parsed tx-state session-id)]
    ;; Record CREATE TEMP/TEMPORARY TABLE so the connection-close hook can
    ;; drop it (PG temp tables live for the session, not forever). Only
    ;; track on a non-error result so a failed/duplicate create doesn't
    ;; schedule a spurious drop.
    (when (and temp-tables (:new-temp-mapping? parsed) (nil? (.-error result)))
      (swap! temp-tables assoc logical (:table-name parsed)))
    (when (and (:in-tx? @tx-state) created? (seq (:identity-cols parsed)) (nil? (.-error result)))
      (let [db (:speculative-db @tx-state)
            table (catalog-objects/object-by-identity
                   db catalog-objects/pg-class-oid (:namespace-oid parsed) (:table-name parsed))
            storage (or (:datahike.pg.object/storage-name table) (:table-name parsed))]
        (doseq [counter (relation-owned-sequences db storage (:datahike.pg.object/oid table))]
          (register-local-sequence! tx-state counter))))
    result))

(defn- sequence-current-params
  "Read a sequence's stored parameters back into the shape
   ddl/sequence-params expects as `:existing`, so ALTER validates the
   merge of old and new the way PG's init_params does."
  [db seq-name]
  (when-let [entity (sequence/entity-by-name db seq-name)]
    (let [incr (get entity :__seq__/increment 1)
          position (sequence/position entity)]
      {:type (get entity :__seq__/type "bigint")
       :increment incr
       :minvalue (get entity :__seq__/minvalue (if (pos? incr) 1 Long/MIN_VALUE))
       :maxvalue (get entity :__seq__/maxvalue (if (pos? incr) Long/MAX_VALUE -1))
       :start (get entity :__seq__/start 1)
       :cache (get entity :__seq__/cache 1)
       :cycle? (get entity :__seq__/cycle false)
       :position (first position)
       :legacy-position (when (nil? (:__seq__/is-called entity)) position)
       :stored-value (:__seq__/value entity)})))

(declare matview-entity)

(defn- sequence-ownership-tx [db seq-name sequence-namespace parts]
  (when (seq parts)
    (let [names (mapv params/unquote-ident parts)
          target (when (< 1 (count names))
                   (let [relation-oid (binding [regoid/*db* db regoid/*relation-db* db
                                                regoid/*relation-provider* catalog/relation-identity]
                                        (regoid/relation-name-oid (str/join "." (butlast parts))))
                         {:keys [name kind namespace-oid]} (catalog/relation-identity db {:oid relation-oid})
                         column-name (peek names)]
                     (when (or (not (#{:table :view :foreign-table :partitioned-table "r" "v" "f" "p"} kind))
                               (and (contains? (dbi/-schema db) :datahike.pg.matview/name)
                                    (matview-entity db name)))
                       (throw (ex-info (str "sequence cannot be owned by relation " (dump/quote-ident name))
                                       {:sqlstate "42809"})))
                     (when (not= sequence-namespace namespace-oid)
                       (throw (ex-info "sequence must be in same schema as table it is linked to"
                                       {:sqlstate "55000"})))
                     (if-let [column (catalog-objects/column-by-name db relation-oid column-name)]
                       (:datahike.pg.column/address-key column)
                       (throw (errors/pg-error :undefined-column {:table name :column column-name})))))
          existing (sequence/entity-by-name db seq-name)
          seq-ref [:__seq__/name seq-name]]
      (when (and (nil? target) (not= ["none"] names))
        (throw (ex-info "invalid OWNED BY option"
                        {:sqlstate "42601" :hint "Specify OWNED BY table.column or OWNED BY NONE."})))
      (when (:__seq__/identity-generation existing)
        (throw (errors/pg-error :feature-not-supported
                                {:message "cannot change ownership of identity sequence"})))
      (let [attrs (if target [:__seq__/owned-by-table] [:__seq__/owned-by-table :__seq__/owned-by-column])
            retract (into []
                          (keep (fn [attr]
                                  (when-let [old (get existing attr)]
                                    [:db/retract seq-ref attr old])))
                          attrs)]
        (cond-> retract
          (and target (not (contains? (dbi/-schema db) :__seq__/owned-by-column)))
          (conj sequence/ownership-attribute)
          target
          (conj [:db/add seq-ref :__seq__/owned-by-column target]))))))

(defn- sequence-rename-tx [db object storage namespace-oid new-name]
  (when (or (catalog-objects/object-by-identity db catalog-objects/pg-class-oid namespace-oid new-name)
            (and (= catalog-objects/public-namespace-oid namespace-oid)
                 (legacy-public-counter? db new-name)))
    (throw (ex-info (str "relation " (dump/quote-ident new-name) " already exists")
                    {:sqlstate "42P07"})))
  (if-let [oid (:datahike.pg.object/oid object)]
    (conj (catalog-objects/rename-object-tx db catalog-objects/pg-class-oid oid new-name nil)
          [:db/add [:datahike.pg.object/address-key (:datahike.pg.object/address-key object)]
           :datahike.pg.object/storage-name storage])
    (let [{:keys [oid tx-data]} (catalog-objects/reserve-user-oid-tx db)]
      (into tx-data
            (catalog-objects/create-object-tx
             db {:class-oid catalog-objects/pg-class-oid :oid oid :kind :sequence
                 :name new-name :namespace-oid namespace-oid :storage-name storage})))))

(defn- validate-sequence-position-tx [db storage minvalue maxvalue]
  (when-let [entity (sequence/entity-by-name db storage)]
    (ddl/validate-sequence-position! (first (sequence/position entity)) minvalue maxvalue))
  [])

(defn- exec-ddl-alter-sequence
  "ALTER SEQUENCE [IF EXISTS] name options…

   Every option except RESTART rewrites the sequence's parameters;
   RESTART additionally moves the counter. RESTART never changes START —
   only `START WITH` does — and a bare RESTART restarts at the START in
   effect after this same statement."
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        {logical-name :seq-name :keys [seq-schema if-exists? seq-opts rename-to rename-via-table?]} parsed
        tag (if rename-via-table? "ALTER TABLE" "ALTER SEQUENCE")
        _ (when rename-to (acquire-catalog-allocation-lock! conn tx-state session-id))
        current-db (if (:in-tx? @tx-state)
                     (:speculative-db @tx-state)
                     (d/db conn))
        object (ddl-table-object current-db logical-name seq-schema)
        seq-name (or (sequence/object-storage-name object) logical-name)
        namespace-oid (or (catalog-objects/object-namespace-oid current-db object)
                          catalog-objects/public-namespace-oid)
        existing (when (or (= :sequence (:datahike.pg.object/kind object))
                           (and (nil? object) (public-relation-fallback? logical-name seq-schema)
                                (nil? (catalog-objects/object-by-storage-name current-db logical-name))))
                   (sequence-current-params current-db seq-name))]
    (cond
      (and object (not= :sequence (:datahike.pg.object/kind object)))
      (if rename-via-table?
        (classified-error "" (errors/pg-error :feature-not-supported
                                              {:message "ALTER TABLE RENAME is not supported"}))
        (classified-error ""
                          (ex-info (str "\"" logical-name "\" is not a sequence")
                                   {:sqlstate "42809"})))

      (and (nil? existing) if-exists?)
      (do (params/notice! "NOTICE" (str "relation " (dump/quote-ident logical-name)
                                        " does not exist, skipping") "00000" nil)
          (empty-result tag))

      (nil? existing)
      (classified-error ""
                        (ex-info (str "relation \"" seq-name "\" does not exist")
                                 {:sqlstate "42P01" :table seq-name}))

      rename-to
      (try
        (let [tx-data (guard-catalog-tx
                       (sequence-rename-tx current-db object seq-name namespace-oid rename-to)
                       (catalog-basis/capture current-db))]
          (if (:in-tx? @tx-state)
            (execute-ddl-in-tx tx-state tx-data tag)
            (do (transact-recorded! conn tx-data)
                (empty-result tag))))
        (catch Exception e
          (classified-error "" e)))

      :else
      (try
        (let [params (ddl/sequence-params seq-opts {:existing existing})
              sequence-ref [:__seq__/name seq-name]
              rewrite? (some #(not= :owned-by (first %)) seq-opts)
              bounds-changed? (some #(#{:as :minvalue :maxvalue} (first %)) seq-opts)
              check-position? (and bounds-changed? (nil? (:restart params)))
              position-tx (if-let [restart (:restart params)]
                            (sequence/position-tx current-db sequence-ref [restart false])
                            (when-let [[value called?] (:legacy-position existing)]
                              (conj (sequence/install-called-attribute current-db)
                                    [:db/cas sequence-ref :__seq__/value (:stored-value existing) value]
                                    [:db/cas sequence-ref :__seq__/is-called nil called?])))
              tx-data (cond-> [[:db/add sequence-ref :__seq__/increment (:increment params)]
                               [:db/add sequence-ref :__seq__/minvalue (:minvalue params)]
                               [:db/add sequence-ref :__seq__/maxvalue (:maxvalue params)]
                               [:db/add sequence-ref :__seq__/cache (:cache params)]
                               [:db/add sequence-ref :__seq__/cycle (:cycle? params)]
                               [:db/add sequence-ref :__seq__/start (:start params)]
                               [:db/add sequence-ref :__seq__/type (:type params)]]
                        (seq position-tx)
                        (into position-tx)
                        rewrite?
                        (into (relation-definition-revision-tx current-db [seq-name])))
              tx-data (if check-position?
                        (into [[:db.fn/call validate-sequence-position-tx seq-name
                                (:minvalue params) (:maxvalue params)]] tx-data)
                        tx-data)
              tx-data (if-let [owner (:owned-by params)]
                        (guard-catalog-tx
                         (into tx-data (sequence-ownership-tx current-db seq-name namespace-oid owner))
                         (catalog-basis/capture current-db))
                        tx-data)]
          (if (:in-tx? @tx-state)
            (let [result (execute-ddl-in-tx tx-state tx-data "ALTER SEQUENCE")]
              (when (and rewrite? (nil? (.error ^PgWireServer$QueryResult result)))
                (bump-local-sequence-generation! tx-state seq-name))
              result)
            (do (transact-recorded! conn tx-data)
                (empty-result "ALTER SEQUENCE"))))
        (catch Exception e
          (classified-error "" e))))))

(defn- exec-ddl-create-sequence
  [ctx parsed]
  (let [{:keys [conn tx-state session-id session-state]} ctx
        {:keys [seq-name seq-schema if-not-exists? tx-data seq-params]} parsed]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (loop [attempt 0]
      (let [current-db (if (:in-tx? @tx-state)
                         (:speculative-db @tx-state)
                         (d/db conn))
            namespace-oid (relation-creation-namespace current-db seq-schema false session-state)
            public? (= namespace-oid catalog-objects/public-namespace-oid)
            existing-relation (or (catalog-objects/object-by-identity
                                   current-db catalog-objects/pg-class-oid namespace-oid seq-name)
                                  (and public? (sequence-exists? current-db seq-name)
                                       (nil? (catalog-objects/object-by-storage-name current-db seq-name))))]
        (cond
          (and (not public?) (< namespace-oid catalog-objects/first-user-oid))
          (classified-error "" (ex-info "cannot create a sequence in a system schema" {:sqlstate "42501"}))

      ;; CREATE SEQUENCE on an existing sequence. PG raises 42P07
      ;; duplicate_table (sequences are relations — commands/sequence.c
      ;; goes through heap_create_with_catalog like tables do); IF NOT
      ;; EXISTS downgrades it to a notice + success. Before this check,
      ;; collisions silently re-transacted the init entity, RESETTING
      ;; the counter of a live sequence.
          (and existing-relation (not if-not-exists?))
          (classified-error ""
                            (ex-info (str "relation \"" seq-name "\" already exists")
                                     {:sqlstate "42P07"
                                      :table seq-name
                                      :constraint seq-name}))

      ;; IF NOT EXISTS on an existing sequence: PG emits a notice and
      ;; makes no change. Skipping the transact keeps the live counter
      ;; untouched (re-transacting the init entity would reset it).
          existing-relation
          (empty-result "CREATE SEQUENCE")

          :else
          (let [{:keys [oid] allocation-tx :tx-data}
                (catalog-objects/reserve-user-oid-tx current-db)
                storage (fresh-sequence-storage-name current-db seq-name oid public?)
                create-data
                (into (vec allocation-tx)
                      (concat
                       (map (fn [row]
                              (if (:__seq__/name row) (assoc row :__seq__/name storage) row))
                            tx-data)
                       (catalog-objects/create-object-tx
                        current-db
                        {:class-oid catalog-objects/pg-class-oid
                         :oid oid :kind :sequence :name seq-name
                         :storage-name (when (not= storage seq-name) storage)
                         :namespace-oid namespace-oid})))
                create-data (if-let [owner (:owned-by seq-params)]
                              (guard-catalog-tx
                               (into create-data (sequence-ownership-tx current-db storage namespace-oid owner))
                               (catalog-basis/capture current-db))
                              create-data)]
            (if (:in-tx? @tx-state)
              (let [result (execute-ddl-in-tx tx-state create-data "CREATE SEQUENCE")]
                (when (nil? (.error ^PgWireServer$QueryResult result))
                  (register-local-sequence! tx-state storage))
                result)
              (let [outcome (try (transact-recorded! conn create-data)
                                 :committed
                                 (catch Exception e e))]
                (cond
                  (= :committed outcome) (empty-result "CREATE SEQUENCE")
                  (and (catalog-cas-failure? outcome)
                       (< attempt catalog-allocation-max-retries))
                  (recur (inc attempt))
                  :else (classified-error "CREATE SEQUENCE error: " outcome))))))))))

(defn- enum-tx-data
  "Build the registry tx-data for a CREATE TYPE … AS ENUM. Stored as a
   single entity under the `:datahike.pg.enum/*` namespace.

   - `:datahike.pg.enum/name` — unique by identity
   - `:datahike.pg.enum/values` — vector of strings (declaration order)
   - `:datahike.pg.enum/value-set` — same values as a `:db.type/string`
     :cardinality/many for fast membership tests"
  [type-name oid values]
  [;; idempotent schema attrs (ok to re-transact across CREATEs).
   {:db/ident :datahike.pg.enum/name
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one
    :db/unique :db.unique/identity}
   {:db/ident :datahike.pg.enum/values
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/many}
   {:db/ident :datahike.pg.enum/values-ordered
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.enum/oid
    :db/valueType :db.type/long
    :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.enum/unsafe-values
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/many}
   ;; the entity itself. We store values both as a many-cardinality
   ;; set (for fast contains?) AND as a single ordered string
   ;; (newline-separated) so dump can recover declaration order.
   {:datahike.pg.enum/name type-name
    :datahike.pg.enum/oid oid
    :datahike.pg.enum/values (set values)
    :datahike.pg.enum/values-ordered (clojure.string/join "\n" values)}])

(defn- function-key
  "What identifies a stored function: its name, its arity and its
   DECLARED argument types, which is what PostgreSQL overloads on.

   Keying on name and arity alone was not merely a missing overload --
   `dfunc(int,int)` and `dfunc(text,text)` collided, and a call then
   inlined whichever body was stored, so `dfunc('Hi','City')` ran
   `$1 + $2` over two strings and surfaced a JVM ClassCastException."
  [fn-name arg-types]
  (str fn-name "/" (count arg-types) "(" (str/join "," arg-types) ")"))

(defn- function-tx-data
  "Registry tx-data for a CREATE FUNCTION … LANGUAGE sql. One entity per
   name+arity under `:datahike.pg.function/*`, holding the body text and
   the signature the call site needs to inline it."
  [parsed oid]
  (let [{:keys [fn-name params returns strict? body]} parsed]
    [;; idempotent schema attrs (safe to re-transact on every CREATE)
     {:db/ident :datahike.pg.function/key
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one
      :db/unique :db.unique/identity}
     {:db/ident :datahike.pg.function/name
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/oid
      :db/valueType :db.type/long
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/arity
      :db/valueType :db.type/long
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/arg-names
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/arg-types
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/return-type
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/setof?
      :db/valueType :db.type/boolean
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/strict?
      :db/valueType :db.type/boolean
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/language
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.function/body
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one}
     ;; The function itself. Names and types are stored as EDN strings:
     ;; a vector attribute would need one entity per parameter to keep
     ;; the order, and nothing queries them individually.
     {:datahike.pg.function/key (function-key fn-name (mapv :type params))
      :datahike.pg.function/name fn-name
      :datahike.pg.function/arity (long (count params))
      :datahike.pg.function/oid oid
      :datahike.pg.function/arg-names (pr-str (mapv :name params))
      :datahike.pg.function/arg-types (pr-str (mapv :type params))
      :datahike.pg.function/return-type (pr-str returns)
      :datahike.pg.function/setof? (boolean (:setof? returns))
      :datahike.pg.function/strict? (boolean strict?)
      :datahike.pg.function/language (or (:language parsed) "sql")
      :datahike.pg.function/body body}]))

(defn- existing-function
  "The stored function entity with exactly this signature, or nil."
  [db fn-name arg-types]
  (some-> (d/q '{:find [?e .] :in [$ ?k]
                 :where [[?e :datahike.pg.function/key ?k]]}
               db (function-key fn-name arg-types))
          (->> (d/entity db))))

(defn functions-by-name+arity
  "Every stored overload of this name with this many arguments. An
   `arity` of nil means every overload of the name."
  [db fn-name arity]
  (->> (if arity
         (d/q '{:find [?e] :in [$ ?n ?a]
                :where [[?e :datahike.pg.function/name ?n]
                        [?e :datahike.pg.function/arity ?a]]}
              db fn-name arity)
         (d/q '{:find [?e] :in [$ ?n]
                :where [[?e :datahike.pg.function/name ?n]]}
              db fn-name))
       (mapv #(d/entity db (first %)))))

(defn- validate-plpgsql-body!
  "Parse a plpgsql body at CREATE time and refuse one the evaluator
   cannot run, naming the construct.

   PostgreSQL validates a body at definition time too (that is what
   `check_function_bodies` controls), and refusing here rather than at
   the call means an unimplemented construct is a clean 0A000 against
   the CREATE rather than a surprise, or a wrong answer, later."
  [body]
  (let [ast (try
              (pl-parse/parse-body body)
              (catch clojure.lang.ExceptionInfo e (throw e))
              (catch Exception e
                (throw (ex-info (str "could not parse the plpgsql body: " (.getMessage e))
                                {:error :syntax-error :sqlstate "42601"}))))
        missing (pl-parse/unsupported-constructs ast)]
    (when (seq missing)
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "plpgsql "
                             (str/join ", " (map name missing))
                             " is not supported")
               :detail "The body parses; this server cannot run that construct yet."})))
    ast))

(defn- schema-ddl-tx [db {:keys [names new-name operation if-clause? cascade?]}]
  (let [name (first names)
        namespaces (mapv #(catalog-objects/namespace-by-name db %) names)
        existing (first namespaces)
        class-oid catalog-objects/pg-namespace-oid
        oid :datahike.pg.object/oid
        undefined-schema (fn [name]
                           (ex-info (str "schema \"" name "\" does not exist")
                                    {:sqlstate "3F000"}))
        duplicate-schema (fn [name]
                           (ex-info (str "schema \"" name "\" already exists")
                                    {:sqlstate "42P06"}))
        check-new-name! (fn [name]
                          (when (str/starts-with? name "pg_")
                            (throw (ex-info (str "unacceptable schema name \"" name "\"")
                                            {:sqlstate "42939"
                                             :detail "The prefix \"pg_\" is reserved for system schemas."}))))
        check-mutable! (fn [name namespace]
                         (when (< (oid namespace) catalog-objects/first-user-oid)
                           (throw (errors/pg-error :feature-not-supported
                                                   {:feature (str "changing the built-in schema " name)}))))]
    (case operation
      :create
      (if existing
        (if if-clause?
          (do (params/notice! "NOTICE" (str "schema \"" name "\" already exists, skipping") "42P06" nil) [])
          (throw (duplicate-schema name)))
        (do
          (check-new-name! name)
          (let [{new-oid :oid tx-data :tx-data} (catalog-objects/reserve-user-oid-tx db)]
            (into tx-data (catalog-objects/create-object-tx
                           db {:class-oid class-oid :oid new-oid :kind :namespace :name name})))))

      :alter
      (do
        (when-not existing (throw (undefined-schema name)))
        (check-mutable! name existing)
        (check-new-name! new-name)
        (when (catalog-objects/namespace-by-name db new-name)
          (throw (duplicate-schema new-name)))
        (catalog-objects/rename-object-tx db class-oid (oid existing) new-name nil))

      :drop
      (into []
            (mapcat (fn [[name namespace]]
                      (if namespace
                        (do
                          (check-mutable! name namespace)
                          (when (seq (catalog-objects/objects-in-namespace db (oid namespace)))
                            (throw (if cascade?
                                     (errors/pg-error :feature-not-supported
                                                      {:feature "DROP SCHEMA CASCADE with dependent objects"})
                                     (ex-info (str "cannot drop schema " name " because other objects depend on it")
                                              {:sqlstate "2BP01"}))))
                          (catalog-objects/drop-object-tx db class-oid (oid namespace)))
                        (if if-clause?
                          (do (params/notice! "NOTICE" (str "schema \"" name "\" does not exist, skipping")) [])
                          (throw (undefined-schema name))))))
            (distinct (map vector names namespaces))))))

(defn- pin-defaults-for-moving-sequences [db sequence-objects]
  (let [counter-oid (into {} (map (fn [[storage object]]
                                    [storage (str (:datahike.pg.object/oid object))]))
                          sequence-objects)
        dependencies (catalog/defaults-depending-on-sequences db (keys counter-oid))]
    (mapv (fn [[eid references]]
            (let [entity (:entity (first references))
                  by-reference (into {} (map (juxt :reference (comp counter-oid :sequence))) references)]
              (if (= :nextval (:pg/default-kind entity))
                [:db/add eid :pg/default-arg (counter-oid (:sequence (first references)))]
                [:db/add eid :pg/default-value
                 (ddl/rewrite-default-sequence-references (:pg/default-value entity) by-reference)])))
          (group-by (comp :db/id :entity) dependencies))))

(defn- move-table-schema-tx [db {:keys [tables table-schemas new-schema if-exists?]}]
  (let [name (first tables)
        table (ddl-table-object db name (first table-schemas))
        target (catalog-objects/namespace-by-name db new-schema)
        old-namespace (catalog-objects/object-namespace-oid db table)
        new-namespace (:datahike.pg.object/oid target)
        relation-oid (:datahike.pg.object/oid table)
        storage (or (:datahike.pg.object/storage-name table) name)]
    (cond
      (and (nil? table) if-exists?)
      (do (params/notice! "NOTICE" (str "relation \"" name "\" does not exist, skipping") "42P01" nil) [])

      (nil? table)
      (throw (errors/pg-error :undefined-table {:table name}))

      (not= :table (:datahike.pg.object/kind table))
      (throw (ex-info (str "relation \"" name "\" is not a table") {:sqlstate "42809"}))

      (nil? target)
      (throw (ex-info (str "schema \"" new-schema "\" does not exist") {:sqlstate "3F000"}))

      (= old-namespace new-namespace) []

      (and (not= new-namespace catalog-objects/public-namespace-oid)
           (< new-namespace catalog-objects/first-user-oid))
      (throw (errors/pg-error :feature-not-supported
                              {:feature "moving tables into system schemas"}))

      :else
      (let [object-name (:datahike.pg.object/name table)
            sequence-objects (mapv (fn [counter]
                                     (let [object (sequence/object-by-storage-name db counter)]
                                       (when-not object
                                         (throw (errors/pg-error :feature-not-supported
                                                                 {:feature "moving an unregistered sequence"})))
                                       [counter object]))
                                   (relation-owned-sequences db storage relation-oid))
            moving (into (catalog-objects/table-namespace-objects db table) (map second) sequence-objects)
            row-type (some #(when (= :row-type (:datahike.pg.object/kind %)) %) moving)
            _ (doseq [object moving
                      :let [class-oid (:datahike.pg.object/class-oid object)
                            object-name (:datahike.pg.object/name object)]
                      :when (catalog/relation-identity db {:namespace-oid new-namespace
                                                           :name object-name})
                      :when (= class-oid catalog-objects/pg-class-oid)]
                (throw (ex-info (str "relation \"" object-name "\" already exists in schema \"" new-schema "\"")
                                {:sqlstate "42P07"})))
            _ (when (and row-type (catalog-objects/object-by-identity
                                   db catalog-objects/pg-type-oid new-namespace object-name))
                (throw (ex-info (str "type \"" object-name "\" already exists in schema \"" new-schema "\"")
                                {:sqlstate "42710"})))
            sequence-storage (for [[counter object] sequence-objects
                                   :when (nil? (:datahike.pg.object/storage-name object))]
                               [:db/add (:db/id object) :datahike.pg.object/storage-name counter])
            move-data (into [] (mapcat #(catalog-objects/move-relation-object-tx % new-namespace)) moving)
            data (cond-> (into move-data sequence-storage)
                   (nil? (:datahike.pg.object/storage-name table))
                   (conj [:db/add (:db/id table) :datahike.pg.object/storage-name storage]))]
        (if (seq sequence-objects)
          (guard-catalog-tx (into data (pin-defaults-for-moving-sequences db sequence-objects))
                            (catalog-basis/capture db))
          data)))))

(defn- exec-ddl-schema [{:keys [conn tx-state session-id]} {:keys [tag] :as parsed}]
  (try
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (let [db (or (:speculative-db @tx-state) (d/db conn))
          tag (or tag "ALTER TABLE")
          tx-data (if (= :ddl-move-table-schema (:type parsed))
                    (move-table-schema-tx db parsed)
                    (schema-ddl-tx db parsed))]
      (cond
        (empty? tx-data) (empty-result tag)
        (:in-tx? @tx-state) (execute-ddl-in-tx tx-state tx-data tag)
        :else (do (transact-recorded! conn tx-data) (empty-result tag))))
    (catch Exception e
      (classified-error "" e))))

(defn- exec-ddl-create-role
  "CREATE ROLE / USER / GROUP.

   The role becomes a real object -- `pg_roles` lists it, `\\du` shows
   it, an owner can name it -- but its options do not: this server has
   one login identity and enforces no privileges, so SUPERUSER,
   NOLOGIN and the rest are read and discarded rather than recorded as
   something nothing honours."
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        names (:roles parsed)]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
          existing (set (map first (d/q '{:find [?n]
                                          :where [[?e :datahike.pg.role/name ?n]]}
                                        db)))]
      (if-let [dup (first (filter existing names))]
        (classified-error "" (ex-info (str "role \"" dup "\" already exists")
                                      {:error :duplicate-object :sqlstate "42710"}))
        (let [{:keys [oids tx-data]} (catalog-objects/reserve-user-oids-tx db (count names))
              create-data
              (into (vec tx-data)
                    (concat
                     [{:db/ident :datahike.pg.role/name
                       :db/valueType :db.type/string
                       :db/cardinality :db.cardinality/one
                       :db/unique :db.unique/identity}
                      {:db/ident :datahike.pg.role/oid
                       :db/valueType :db.type/long
                       :db/cardinality :db.cardinality/one}]
                     (map (fn [nm oid] {:datahike.pg.role/name nm
                                        :datahike.pg.role/oid oid})
                          names oids)))]
          (if (:in-tx? @tx-state)
            (execute-ddl-in-tx tx-state create-data (:tag parsed))
            (let [outcome (try (transact-recorded! conn create-data) :committed
                               (catch Exception e e))]
              (if (= :committed outcome)
                (empty-result (:tag parsed))
                (classified-error "CREATE ROLE error: " outcome)))))))))

(defn- exec-ddl-drop-role [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        names (:roles parsed)
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        found (into {} (d/q '{:find [?n ?e]
                              :where [[?e :datahike.pg.role/name ?n]]}
                            db))
        missing (remove found names)]
    (cond
      (and (seq missing) (not (:if-exists? parsed)))
      (classified-error "" (ex-info (str "role \"" (first missing) "\" does not exist")
                                    {:error :undefined-object :sqlstate "42704"}))

      :else
      (do
        (doseq [m missing]
          (params/notice! "NOTICE" (str "role \"" m "\" does not exist, skipping")))
        (let [tx-data (mapv (fn [n] [:db/retractEntity (found n)]) (filter found names))]
          (if (:in-tx? @tx-state)
            (execute-ddl-in-tx tx-state tx-data (:tag parsed))
            (let [outcome (try (when (seq tx-data) (transact-recorded! conn tx-data))
                               :committed
                               (catch Exception e e))]
              (if (= :committed outcome)
                (empty-result (:tag parsed))
                (classified-error "DROP ROLE error: " outcome)))))))))

(defn- trigger-key [table trigger-name]
  (str table "." trigger-name))

(defn- trigger-tx-data
  "Registry tx-data for a CREATE TRIGGER. A trigger's name is unique per
   TABLE in PostgreSQL, not per database, so that is the key."
  [parsed oid]
  (let [{:keys [trigger-name table timing events update-columns level
                when-condition function arguments transition-tables]} parsed]
    [{:db/ident :datahike.pg.trigger/key
      :db/valueType :db.type/string
      :db/cardinality :db.cardinality/one
      :db/unique :db.unique/identity}
     {:db/ident :datahike.pg.trigger/name
      :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.trigger/table
      :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.trigger/oid
      :db/valueType :db.type/long :db/cardinality :db.cardinality/one}
     {:db/ident :datahike.pg.trigger/spec
      :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
     {:datahike.pg.trigger/key (trigger-key table trigger-name)
      :datahike.pg.trigger/name trigger-name
      :datahike.pg.trigger/table table
      :datahike.pg.trigger/oid oid
      ;; The whole definition as EDN: nothing queries its parts
      ;; individually, and one attribute keeps the shape open while the
      ;; firing path grows.
      :datahike.pg.trigger/spec (pr-str {:timing timing :events (vec events)
                                         :update-columns update-columns
                                         :level level :when when-condition
                                         :function function
                                         :transition-tables transition-tables
                                         :arguments (vec arguments)})}]))

(defn table-triggers
  "Every trigger defined on `table`, as spec maps with their names."
  [db table]
  (->> (d/q '{:find [?e] :in [$ ?t]
              :where [[?e :datahike.pg.trigger/table ?t]]}
            db table)
       (mapv (fn [[e]]
               (let [ent (d/entity db e)]
                 (assoc (read-string (:datahike.pg.trigger/spec ent))
                        :name (:datahike.pg.trigger/name ent)))))
       (sort-by :name)
       vec))

(defn all-triggers
  "Every trigger in the database, with its table. `table-triggers` is
   per-table; a DROP FUNCTION has to ask the other way round -- which
   triggers name this function."
  [db]
  (->> (d/q '{:find [?e]
              :where [[?e :datahike.pg.trigger/name _]]}
            db)
       (mapv (fn [[e]]
               (let [ent (d/entity db e)]
                 (assoc (read-string (:datahike.pg.trigger/spec ent))
                        :name (:datahike.pg.trigger/name ent)
                        :table (:datahike.pg.trigger/table ent)))))
       (sort-by :name)
       vec))

(defn- exec-ddl-create-trigger
  "CREATE TRIGGER. The function must already exist and return `trigger`,
   as PostgreSQL requires."
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        {:keys [trigger-name table function]} parsed]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
          storage (catalog-objects/public-relation-storage-name db table)]
      (cond
        (not (table-exists? db table))
        (classified-error "" (ex-info (str "relation \"" table "\" does not exist")
                                      {:error :undefined-table :sqlstate "42P01"}))

        (empty? (d/q '{:find [?e] :in [$ ?n]
                       :where [[?e :datahike.pg.function/name ?n]]}
                     db function))
        (classified-error "" (ex-info (str "function " function "() does not exist")
                                      {:error :undefined-function :sqlstate "42883"}))

        (some #(= trigger-name (:name %)) (table-triggers db storage))
        (classified-error "" (ex-info (str "trigger \"" trigger-name
                                           "\" for relation \"" table
                                           "\" already exists")
                                      {:error :duplicate-object :sqlstate "42710"}))

        ;; INSTEAD OF is for views only (CreateTrigger, trigger.c). On a
        ;; plain table PostgreSQL raises 42809; this accepted the DDL
        ;; and `matching-triggers` then matched only :before/:after, so
        ;; the trigger sat in the catalog and never fired -- a silent
        ;; dead trigger, which is worse than the refusal.
        (= :instead-of (:timing parsed))
        (classified-error "" (ex-info (str "\"" table
                                           "\" is a table")
                                      {:error :wrong-object-type
                                       :sqlstate "42809"
                                       :detail "Tables cannot have INSTEAD OF triggers."}))

        ;; PostgreSQL's own rules for a transition relation
        ;; (CreateTrigger, trigger.c): it is the AFTER image of the
        ;; statement, so BEFORE and INSTEAD OF have nothing to show,
        ;; and an event has only the side it changes.
        (and (:transition-tables parsed) (not= :after (:timing parsed)))
        (classified-error "" (ex-info "transition table name can only be specified for an AFTER trigger"
                                      {:error :invalid-object-definition :sqlstate "42P17"}))

        (and (:transition-tables parsed) (some #{:truncate} (:events parsed)))
        (classified-error "" (ex-info "transition tables cannot be specified for triggers with more than one event"
                                      {:error :feature-not-supported :sqlstate "0A000"}))

        ;; One event only: PostgreSQL shows inserted tuples to INSERT
        ;; triggers and updated ones to UPDATE triggers, and has not
        ;; decided what `INSERT OR UPDATE` should see.
        (and (:transition-tables parsed) (> (count (:events parsed)) 1))
        (classified-error "" (ex-info "transition tables cannot be specified for triggers with more than one event"
                                      {:error :feature-not-supported :sqlstate "0A000"}))

        (and (:transition-tables parsed) (seq (:update-columns parsed)))
        (classified-error "" (ex-info "transition tables cannot be specified for triggers with column lists"
                                      {:error :feature-not-supported :sqlstate "0A000"}))

        (and (get-in parsed [:transition-tables :new])
             (some #{:delete} (:events parsed)))
        (classified-error "" (ex-info "NEW TABLE can only be specified for an INSERT or UPDATE trigger"
                                      {:error :invalid-object-definition :sqlstate "42P17"}))

        (and (get-in parsed [:transition-tables :old])
             (some #{:insert} (:events parsed)))
        (classified-error "" (ex-info "OLD TABLE can only be specified for a DELETE or UPDATE trigger"
                                      {:error :invalid-object-definition :sqlstate "42P17"}))

        :else
        (let [{:keys [oid tx-data]} (catalog-objects/reserve-user-oid-tx db)
              create-data (into (vec tx-data) (trigger-tx-data (assoc parsed :table storage) oid))]
          (if (:in-tx? @tx-state)
            (execute-ddl-in-tx tx-state create-data "CREATE TRIGGER")
            (let [outcome (try (transact-recorded! conn create-data) :committed
                               (catch Exception e e))]
              (if (= :committed outcome)
                (empty-result "CREATE TRIGGER")
                (classified-error "CREATE TRIGGER error: " outcome)))))))))

(defn- exec-ddl-drop-trigger [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        {:keys [trigger-name table if-exists?]} parsed
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        storage (catalog-objects/public-relation-storage-name db table)
        eid (d/q '{:find [?e .] :in [$ ?k]
                   :where [[?e :datahike.pg.trigger/key ?k]]}
                 db (trigger-key storage trigger-name))]
    (cond
      (and (nil? eid) (not (table-exists? db table)))
      (if if-exists?
        (do (params/notice! "NOTICE" (str "relation \"" table
                                          "\" does not exist, skipping"))
            (empty-result "DROP TRIGGER"))
        (classified-error "" (ex-info (str "relation \"" table "\" does not exist")
                                      {:error :undefined-table :sqlstate "42P01"})))

      (nil? eid)
      (if if-exists?
        (do (params/notice! "NOTICE" (str "trigger \"" trigger-name "\" for relation \""
                                          table "\" does not exist, skipping"))
            (empty-result "DROP TRIGGER"))
        (classified-error "" (ex-info (str "trigger \"" trigger-name
                                           "\" for table \"" table
                                           "\" does not exist")
                                      {:error :undefined-object :sqlstate "42704"})))

      :else
      (let [tx-data [[:db/retractEntity eid]]]
        (if (:in-tx? @tx-state)
          (execute-ddl-in-tx tx-state tx-data "DROP TRIGGER")
          (let [outcome (try (transact-recorded! conn tx-data) :committed
                             (catch Exception e e))]
            (if (= :committed outcome)
              (empty-result "DROP TRIGGER")
              (classified-error "DROP TRIGGER error: " outcome))))))))

(defn- run-nested!
  "Run `sql` on this connection's own handler -- same transaction, same
   session -- and raise its error as ours.

   This is how a statement that is DEFINED in terms of other statements
   is executed: a materialized view is a table filled by a query, and
   reusing CREATE TABLE AS and INSERT … SELECT is what keeps its
   contents identical to the same query written out by hand."
  ^PgWireServer$QueryResult [^String sql]
  (let [h params/*statement-handler*]
    (when-not h
      (throw (errors/pg-error
              :feature-not-supported
              {:message "materialized views cannot run in this context"})))
    (let [^PgWireServer$QueryResult r (h sql nil nil)]
      (when (.error r)
        (throw (ex-info (.error r)
                        {:sqlstate (or (.sqlstate r) "XX000")
                         :error :nested-statement})))
      r)))

(defn- like-column-definitions
  "The column definitions of `src`, spelled as a CREATE TABLE body.

   They are read through the CATALOG -- pg_attribute, format_type,
   pg_attrdef -- rather than from the schema directly, because that is
   the surface whose type spellings are already tested, and a second
   derivation would be free to disagree with what `\\d` reports.

   PostgreSQL copies names, types and NOT NULL; DEFAULT only with
   INCLUDING DEFAULTS."
  [src defaults?]
  (let [^PgWireServer$QueryResult r
        (run-nested!
         (str "SELECT a.attname, format_type(a.atttypid, a.atttypmod),"
              " a.attnotnull, a.attgenerated, d.adbin"
              " FROM pg_attribute a"
              " JOIN pg_class c ON c.oid = a.attrelid"
              " LEFT JOIN pg_attrdef d"
              "   ON d.adrelid = a.attrelid AND d.adnum = a.attnum"
              " WHERE c.relname = '" (str/replace src "'" "''") "'"
              "   AND a.attnum > 0 AND NOT a.attisdropped"
              " ORDER BY a.attnum"))
        rows (.rows r)]
    (when (zero? (alength rows))
      (throw (ex-info (str "relation \"" src "\" does not exist")
                      {:error :undefined-table :sqlstate "42P01"})))
    (str/join ", "
              (for [^"[Ljava.lang.String;" row rows
                    :let [[nm typ notnull generated dflt] (vec row)]]
                (str (dump/quote-ident nm) " " typ
                     (when (= "t" notnull) " NOT NULL")
                     ;; pg_attrdef also stores generation expressions. LIKE
                     ;; INCLUDING DEFAULTS copies only ordinary defaults.
                     (when (and defaults? (str/blank? generated) dflt)
                       (str " DEFAULT (" dflt ")")))))))

(defn- exec-ddl-create-table-like
  "CREATE TABLE … (LIKE source …): substitute each LIKE element with the
   source table's column definitions and run the statement that results.

   The substitution is textual and the result goes through the ordinary
   CREATE TABLE path, so a copied column is created by the same code as
   a written-out one -- there is no second definition of what a column
   is that could drift."
  [parsed]
  (let [sql (:sql parsed)]
    (try
      (let [expanded (reduce (fn [s {:keys [start end source-table defaults?]}]
                               (str (subs s 0 start)
                                    (like-column-definitions source-table defaults?)
                                    (subs s end)))
                             sql
                             (sort-by :start > (:like-elems parsed)))]
        (run-nested! expanded))
      (catch Exception e
        (classified-error "" e)))))

(defn- matview-tx-data
  "Registry tx-data for a materialized view. The view's ROWS live in an
   ordinary table of the same name -- that is what a materialized view
   is -- so all that is stored here is the query that produced them,
   which REFRESH runs again, and whether it has been run at all."
  [name query populated?]
  [{:db/ident :datahike.pg.matview/name
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one
    :db/unique :db.unique/identity}
   {:db/ident :datahike.pg.matview/query
    :db/valueType :db.type/string
    :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.matview/populated?
    :db/valueType :db.type/boolean
    :db/cardinality :db.cardinality/one}
   {:datahike.pg.matview/name name
    :datahike.pg.matview/query query
    :datahike.pg.matview/populated? (boolean populated?)}])

(def ^:private ^:dynamic *dropping-matview*
  "True while DROP MATERIALIZED VIEW runs its own DROP TABLE. Without
   it that nested statement would trip the guard that stops a plain
   DROP TABLE from removing a materialized view."
  false)

(defn- matview-entity
  "The registry entity for `name`, or nil if it is not a materialized
   view (including when no relation of that name exists at all)."
  [db name]
  (some->> (d/q '{:find [?e .] :in [$ ?n]
                  :where [[?e :datahike.pg.matview/name ?n]]}
                db name)
           (d/entity db)))

(defn- commit-ddl
  "Finish a DDL statement: inside a transaction block it accumulates,
   outside one it commits now. Both report `tag`."
  [ctx tx-data tag]
  (let [{:keys [conn tx-state]} ctx]
    (if (:in-tx? @tx-state)
      (execute-ddl-in-tx tx-state tx-data tag)
      (let [outcome (try (transact-recorded! conn tx-data) :committed
                         (catch Exception e e))]
        (if (= :committed outcome)
          (empty-result tag)
          (classified-error (str tag " error: ") outcome))))))

(defn- not-a-matview-error [name]
  (classified-error "" (ex-info (str "\"" name "\" is not a materialized view")
                                {:error :wrong-object-type :sqlstate "42809"})))

(declare parse-session-sql)

(defn- ctas-output-names [columns names]
  (when (> (count columns) (count names))
    (throw (ex-info "too many column names were specified" {:sqlstate "42601"})))
  (let [names (into (mapv params/unquote-ident columns) (drop (count columns)) names)
        duplicate-name (some (fn [[n occurrences]] (when (> occurrences 1) n))
                             (frequencies names))]
    (when duplicate-name
      (throw (ex-info (str "column \"" duplicate-name "\" specified more than once")
                      {:sqlstate "42701" :column duplicate-name})))
    names))

(defn- describe-ctas [^PgWireServer$QueryHandler handler source columns feature]
  (let [description (.describeResult handler source)]
    (when-not description
      (throw (errors/pg-error :feature-not-supported {:feature feature})))
    (let [names (ctas-output-names columns (vec (.columnNames description)))
          output-columns (:output-columns source)]
      {:names names
       :oids (.columnOids description)
       :typmods (when (= (count names) (count output-columns))
                  (mapv :typmod output-columns))})))

(defn- create-as-without-data
  "Describe the source without evaluating it and create the relation in one DDL transaction."
  [{:keys [handler db schema temp-tables session-id] :as ctx} parsed matview-query]
  (let [{:keys [relation-sql columns temp-target? if-not-exists?]} parsed
        tag (if matview-query "CREATE MATERIALIZED VIEW" "CREATE TABLE AS")
        ddl-sql (str "CREATE " (when temp-target? "TEMP ") "TABLE "
                     (when if-not-exists? "IF NOT EXISTS ") relation-sql " AS " (:query parsed))
        plan (binding [params/*analysis-only?* true]
               (parse-session-sql ddl-sql schema db temp-tables session-id))]
    (when (= :error (:type plan))
      (throw (ex-info (:message plan) (select-keys plan [:sqlstate]))))
    (let [{:keys [names oids typmods]}
          (describe-ctas handler (:ctas-select plan) columns
                         (str tag " WITH NO DATA for this query"))
          base (cond-> (dissoc plan :ctas-select)
                 typmods (assoc :ctas-column-typmods typmods))
          result-plan (-> (sql/ctas-finish base [] (mapv dump/quote-ident names) oids db)
                          (assoc :create-tag tag)
                          (cond-> matview-query
                            (update :tx-data into (matview-tx-data (:table-name plan) matview-query false))))]
      (exec-ddl-create ctx result-plan))))

(defn- prepared-ctas-output
  [{:keys [schema db temp-tables session-id conn tx-state session-state] :as ctx} source values]
  (let [bound (into [nil] values)]
    (binding [*cached-bound* bound
              params/*bound-params* values
              params/*declared-param-oids* (:declared-param-oids source)]
      (let [source (if (execution-local-plan? source)
                     (parse-session-sql (:sql source) schema db temp-tables session-id)
                     source)
            source (-> source
                       (resolve-param-refs bound)
                       (resolve-nextval-markers conn tx-state session-state))]
        (query-output ctx source)))))

(defn- create-as-execute
  [{:keys [handler schema db temp-tables session-id] :as ctx}
   {:keys [relation-sql columns temp-target? if-not-exists? with-data? execute-invocation]}]
  (let [ddl-sql (str "CREATE " (when temp-target? "TEMP ") "TABLE "
                     (when if-not-exists? "IF NOT EXISTS ") relation-sql " AS SELECT 1")
        plan (parse-session-sql ddl-sql schema db temp-tables session-id)
        base (dissoc plan :ctas-select)]
    (when (= :error (:type base))
      (throw (ex-info (:message base) (select-keys base [:sqlstate]))))
    (if (table-exists? db (:table-name base))
      ;; Resolve duplicate handling before looking up or invoking EXECUTE.
      (exec-ddl-create ctx base)
      (invoke-sql-prepared
       ctx execute-invocation
       (fn [rec values]
         (let [source (:parsed rec)]
           (when-not (#{:select :set-operation} (:type source))
             (if (#{:insert :update :delete} (:type source))
               (throw (ex-info "prepared statement is not a SELECT" {:sqlstate "42809"}))
               (throw (errors/pg-error :feature-not-supported
                                       {:feature "CREATE TABLE AS with this prepared query"}))))
           (let [{:keys [names oids typmods]}
                 (describe-ctas handler source columns "CREATE TABLE AS with this prepared query")
                 base (cond-> base typmods (assoc :ctas-column-typmods typmods))
                 output (when with-data? (prepared-ctas-output ctx source values))]
             (exec-ddl-create ctx (sql/ctas-finish base (:rows output)
                                                   (mapv dump/quote-ident names)
                                                   (or (:oids output) oids) db)))))))))

(defn- exec-ddl-create-table-as
  "CREATE TABLE … [(cols)] AS <query> [WITH [NO] DATA].

   The two things JSqlParser cannot parse -- the column list and the
   WithData tail -- are handled the way the materialized view handles
   them: the column list becomes a derived table's alias list, which
   already renames output columns. WITH NO DATA only describes the query."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        {:keys [table-name relation-sql columns with-data? if-not-exists? temp-target?]} parsed
        query (if (seq columns)
                (str "SELECT * FROM (" (:query parsed) ") AS \"__ctas_src\" ("
                     (str/join ", " columns) ")")
                (:query parsed))
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))]
    (try
      (cond
        (:execute-invocation parsed) (create-as-execute ctx parsed)
        with-data?
        (if (and (not temp-target?) (table-exists? db table-name) if-not-exists?)
          (do (params/notice! "NOTICE" (str "relation \"" table-name
                                            "\" already exists, skipping"))
              (empty-result "CREATE TABLE AS"))
          (run-nested! (str "CREATE " (when temp-target? "TEMP ") "TABLE "
                            (when if-not-exists? "IF NOT EXISTS ") relation-sql " AS " query)))
        :else (create-as-without-data ctx parsed nil))
      (catch Exception e
        (classified-error "" e)))))

(defn- exec-ddl-create-matview
  "CREATE MATERIALIZED VIEW name [(cols)] AS query [WITH [NO] DATA].

   Populated views use CTAS. WITH NO DATA derives the columns without
   evaluating the stored query."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        {:keys [matview-name columns with-data? if-not-exists?]} parsed
        ;; An explicit column list renames the query's output columns.
        ;; A derived table's alias list does exactly that and is
        ;; already translated, so the rename lives in the query that
        ;; gets stored -- and REFRESH then reproduces the same names
        ;; without a second rule to keep in step.
        query (if (seq columns)
                (str "SELECT * FROM (" (:query parsed) ") AS \"__matview_src\" ("
                     (str/join ", " columns) ")")
                (:query parsed))
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))]
    (cond
      (table-exists? db matview-name)
      (if if-not-exists?
        (do (params/notice! "NOTICE" (str "relation \"" matview-name
                                          "\" already exists, skipping"))
            (empty-result "CREATE MATERIALIZED VIEW"))
        (classified-error "" (ex-info (str "relation \"" matview-name
                                           "\" already exists")
                                      {:error :duplicate-table :sqlstate "42P07"})))

      :else
      (try
        (if with-data?
          (let [^PgWireServer$QueryResult built
                (run-nested! (str "CREATE TABLE " matview-name " AS " query))]
            (commit-ddl ctx (matview-tx-data matview-name query true)
                        (or (.commandTag built) "CREATE MATERIALIZED VIEW")))
          (create-as-without-data ctx parsed query))
        (catch Exception e
          (classified-error "" e))))))

(defn- exec-ddl-refresh-matview
  "REFRESH MATERIALIZED VIEW: run the stored query again and replace the
   contents. The old rows go and the new ones arrive inside the same
   transaction as the REFRESH, which is what CONCURRENTLY buys in
   PostgreSQL by other means."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        {:keys [matview-name with-data?]} parsed
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        ent (matview-entity db matview-name)]
    (cond
      (and (nil? ent) (not (table-exists? db matview-name)))
      (classified-error "" (ex-info (str "relation \"" matview-name
                                         "\" does not exist")
                                    {:error :undefined-table :sqlstate "42P01"}))
      (nil? ent) (not-a-matview-error matview-name)

      :else
      (try
        (run-nested! (str "DELETE FROM " matview-name))
        (when with-data?
          (run-nested! (str "INSERT INTO " matview-name " "
                            (:datahike.pg.matview/query ent))))
        (commit-ddl ctx
                    [{:datahike.pg.matview/name matview-name
                      :datahike.pg.matview/populated? (boolean with-data?)}]
                    "REFRESH MATERIALIZED VIEW")
        (catch Exception e
          (classified-error "" e))))))

(defn- exec-ddl-drop-matview
  "DROP MATERIALIZED VIEW a, b, …  Dropping the backing table and the
   registry entry is one statement's worth of work, so a list that
   fails partway leaves nothing behind only inside a transaction
   block -- the same as PostgreSQL, which runs the whole list in one."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        {:keys [matviews if-exists?]} parsed]
    (try
      (let [retractions
            (reduce
             (fn [acc name]
               (let [db (if (:in-tx? @tx-state)
                          (:speculative-db @tx-state)
                          (d/db conn))
                     ent (matview-entity db name)]
                 (cond
                   ent (do (binding [*dropping-matview* true]
                             (run-nested! (str "DROP TABLE " name)))
                           (conj acc [:db/retractEntity (:db/id ent)]))
                   (table-exists? db name)
                   (throw (ex-info (str "\"" name "\" is not a materialized view")
                                   {:error :wrong-object-type :sqlstate "42809"}))
                   if-exists?
                   (do (params/notice! "NOTICE"
                                       (str "materialized view \"" name
                                            "\" does not exist, skipping"))
                       acc)
                   :else
                   (throw (ex-info (str "relation \"" name "\" does not exist")
                                   {:error :undefined-table :sqlstate "42P01"})))))
             [] matviews)]
        (if (seq retractions)
          (commit-ddl ctx retractions "DROP MATERIALIZED VIEW")
          (empty-result "DROP MATERIALIZED VIEW")))
      (catch Exception e
        (classified-error "" e)))))

(defn- exec-ddl-create-function
  "CREATE [OR REPLACE] FUNCTION … LANGUAGE sql.

   Only the signature and the body text are stored. The body is parsed
   and inlined at each CALL site, which is what PostgreSQL's
   `inline_function` (optimizer/util/clauses.c) does -- so a body that
   this server cannot translate is an error where it is used, naming the
   statement the caller wrote, exactly as PostgreSQL reports a body error
   from the call rather than from the definition."
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        {:keys [fn-name params or-replace?]} parsed]
    (when (= "plpgsql" (:language parsed))
      (validate-plpgsql-body! (:body parsed)))
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (loop [attempt 0]
      (let [current-db (if (:in-tx? @tx-state)
                         (:speculative-db @tx-state)
                         (d/db conn))
            existing (existing-function current-db fn-name (mapv :type params))]
        (if (and existing (not or-replace?))
          (classified-error ""
                            (ex-info (str "function \"" fn-name "\" already exists "
                                          "with same argument types")
                                     {:error :duplicate-function
                                      :sqlstate "42723"}))
          (let [{:keys [oid tx-data]}
                (if existing
                  {:oid (:datahike.pg.function/oid existing) :tx-data []}
                  (catalog-objects/reserve-user-oid-tx current-db))
                create-data (into (vec tx-data) (function-tx-data parsed oid))]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state create-data "CREATE FUNCTION")
              (let [outcome (try
                              (transact-recorded! conn create-data)
                              :committed
                              (catch Exception e e))]
                (cond
                  (= :committed outcome) (empty-result "CREATE FUNCTION")
                  (and (catalog-cas-failure? outcome)
                       (< attempt catalog-allocation-max-retries))
                  (recur (inc attempt))
                  :else (classified-error "CREATE FUNCTION error: " outcome))))))))))

(defn- function-signature
  "`f(integer, text)` — the way PostgreSQL names a function in an ERROR.
   Each declared type is resolved to its OID and rendered by its display
   name, so `int` prints as `integer`; a name that resolves to nothing is
   printed as written."
  [db fn-name arg-types]
  (str fn-name "("
       (str/join ", "
                 (map (fn [t]
                        (or (some-> (oid/sql-type-name->oid t db)
                                    types/oid->pg-name)
                            t))
                      arg-types))
       ")"))

(defn- function-signature-qualified
  "`f(pg_catalog.int4)` — the way PostgreSQL names a function in the
   IF EXISTS *notice*, which goes through `format_procedure` and so
   prints schema-qualified pg_type names rather than display names. Its
   error for the same function says `f(integer)`; the two really do
   differ."
  [db fn-name arg-types]
  (str fn-name "("
       (str/join ", "
                 (map (fn [t]
                        (if-let [oid (oid/sql-type-name->oid t db)]
                          (if-let [tn (types/oid->pg-type-marker oid)]
                            (str "pg_catalog." tn)
                            (or (types/oid->pg-name oid) t))
                          t))
                      arg-types))
       ")"))

(defn- exec-ddl-drop-function
  "DROP FUNCTION [IF EXISTS] name(args).

   PostgreSQL resolves the argument list; we resolve on arity, and an
   argument list that is absent matches the only function of that name."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        {:keys [fn-name arity arg-types if-exists?]} parsed
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        ;; An exact signature match first (DROP FUNCTION f(int, text)),
        ;; then every overload of that arity -- our declared-type text
        ;; need not be spelled the way the DROP spells it (`int` versus
        ;; `integer`), so an arity match is the fallback.
        matches (or (when arg-types
                      (some-> (existing-function db fn-name arg-types) vector))
                    (functions-by-name+arity db fn-name arity))]
    (cond
      (empty? matches)
      (if if-exists?
        (do (params/notice!
             "NOTICE"
             (str "function "
                  (if arity (function-signature-qualified db fn-name arg-types) fn-name)
                  " does not exist, skipping"))
            (empty-result "DROP FUNCTION"))
        (classified-error ""
                          (ex-info (str "function "
                                        (if arity
                                          (function-signature db fn-name arg-types)
                                          fn-name)
                                        " does not exist")
                                   {:error :undefined-function :sqlstate "42883"})))

      (and (nil? arity) (> (count matches) 1))
      (classified-error ""
                        (ex-info (str "function name \"" fn-name
                                      "\" is not unique")
                                 {:error :ambiguous-function :sqlstate "42725"
                                  :hint "Specify the argument list to select the function unambiguously."}))

      ;; A trigger that names this function depends on it. PostgreSQL
      ;; refuses with 2BP01 and names the dependents; this dropped the
      ;; function and left the trigger pointing at nothing, so the next
      ;; INSERT on that table died with 42883 instead -- the failure
      ;; surfaced on an unrelated statement, far from the cause.
      ;; CASCADE is not implemented here, so the hint is the one
      ;; PostgreSQL gives and following it is a separate matter.
      (seq (filter #(= fn-name (:function %)) (all-triggers db)))
      (let [deps (filter #(= fn-name (:function %)) (all-triggers db))]
        (classified-error
         ""
         (ex-info (str "cannot drop function "
                       (if arity (function-signature db fn-name arg-types) fn-name)
                       " because other objects depend on it")
                  {:error :dependent-objects-still-exist
                   :detail (str/join "\n"
                                     (map (fn [t]
                                            (str "trigger " (:name t) " on table "
                                                 (:table t) " depends on function "
                                                 (if arity
                                                   (function-signature db fn-name arg-types)
                                                   fn-name)))
                                          deps))
                   :hint "Use DROP ... CASCADE to drop the dependent objects too."})))

      :else
      (let [tx-data (mapv (fn [e] [:db/retractEntity (:db/id e)]) matches)]
        (if (:in-tx? @tx-state)
          (execute-ddl-in-tx tx-state tx-data "DROP FUNCTION")
          (let [outcome (try (transact-recorded! conn tx-data) :committed
                             (catch Exception e e))]
            (if (= :committed outcome)
              (empty-result "DROP FUNCTION")
              (classified-error "DROP FUNCTION error: " outcome))))))))

(defn- exec-ddl-create-enum
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        values (:values parsed)
        duplicate (some (fn [[label n]] (when (> n 1) label))
                        (frequencies values))
        _ (when duplicate
            (throw (ex-info (str "enum label " (pr-str duplicate)
                                 " used more than once")
                            {:error :duplicate-object :sqlstate "42710"})))
        _ (doseq [label values]
            (when (> (alength (.getBytes ^String label
                                         java.nio.charset.StandardCharsets/UTF_8))
                     63)
              (throw (ex-info (str "invalid enum label " (pr-str label))
                              {:error :name-too-long :sqlstate "42622"
                               :detail "Labels must be 63 bytes or less."}))))
        type-name (:type-name parsed)]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (loop [attempt 0]
      (let [current-db (if (:in-tx? @tx-state)
                         (:speculative-db @tx-state)
                         (d/db conn))]
        (if (regoid/type-identity current-db {:namespace-oid 2200 :name type-name})
          (classified-error ""
                            (ex-info (str "type " (pr-str type-name)
                                          " already exists")
                                     {:error :duplicate-object
                                      :sqlstate "42710"}))
          (let [{:keys [oid tx-data]}
                (catalog-objects/reserve-user-oid-tx current-db)
                create-data
                (into (vec tx-data)
                      (concat
                       (enum-tx-data type-name oid values)
                       (catalog-objects/create-object-tx
                        current-db
                        {:class-oid catalog-objects/pg-type-oid
                         :oid oid :kind :enum :name type-name
                         :namespace-oid catalog-objects/public-namespace-oid})))]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state create-data "CREATE TYPE")
              (let [outcome (try
                              (transact-recorded! conn create-data)
                              :committed
                              (catch Exception e e))]
                (cond
                  (= :committed outcome) (empty-result "CREATE TYPE")
                  (and (catalog-cas-failure? outcome)
                       (< attempt catalog-allocation-max-retries))
                  (recur (inc attempt))
                  :else (classified-error "CREATE TYPE error: " outcome))))))))))

(defn- validate-enum-label! [label]
  (when (> (alength (.getBytes ^String label
                               java.nio.charset.StandardCharsets/UTF_8))
           63)
    (throw (ex-info (str "invalid enum label " (pr-str label))
                    {:error :name-too-long :sqlstate "42622"
                     :detail "Labels must be 63 bytes or less."}))))

(defn- insert-enum-sort-order [orders idx]
  (loop [orders orders]
    (let [lower (when (pos? idx) (nth orders (dec idx)))
          upper (get orders idx)
          position (double (float (cond
                                    (nil? lower) (if upper (dec upper) 1.0)
                                    (nil? upper) (inc lower)
                                    :else (* 0.5 (float (+ lower upper))))))]
      (if (or (= position lower) (= position upper))
        (recur (mapv double (range 1 (inc (count orders)))))
        (into (conj (subvec orders 0 idx) position)
              (subvec orders idx))))))

(defn- enum-sort-order-tx [db eid size idx]
  (let [attr :datahike.pg.enum/sort-orders
        positions (or (some-> (get (d/entity db eid) attr) edn/read-string)
                      (mapv double (range 1 (inc size))))]
    (cond-> []
      (not (contains? (dbi/-schema db) attr))
      (conj {:db/ident attr :db/valueType :db.type/string :db/cardinality :db.cardinality/one})
      true (conj [:db/add eid attr (pr-str (insert-enum-sort-order positions idx))]))))

(defn- exec-ddl-alter-enum
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        type-name (:type-name parsed)
        spec (some #(when (= type-name (:name %)) %) (pgs/enum-types db))]
    (try
      (when-not spec
        (throw (ex-info (str "type " (pr-str type-name) " does not exist")
                        {:error :undefined-object :sqlstate "42704"})))
      (let [eid (ffirst (d/q '{:find [?e]
                               :in [$ ?name]
                               :where [[?e :datahike.pg.enum/name ?name]]}
                             db type-name))
            values (:values spec)
            {:keys [op label if-not-exists? placement neighbor old-label new-label]} parsed
            [new-values tx-data]
            (case op
              :add-value
              (do
                (validate-enum-label! label)
                (if (some #{label} values)
                  (if if-not-exists?
                    (do
                      (params/notice! "NOTICE" (str "enum label " (pr-str label) " already exists, skipping")
                                      "42710" nil)
                      [values []])
                    (throw (ex-info (str "enum label " (pr-str label) " already exists")
                                    {:error :duplicate-object :sqlstate "42710"})))
                  (let [neighbor-idx (when neighbor (.indexOf ^java.util.List values neighbor))
                        _ (when (and neighbor (neg? neighbor-idx))
                            (throw (ex-info (str (pr-str neighbor)
                                                 " is not an existing enum label")
                                            {:error :invalid-parameter-value
                                             :sqlstate "22023"})))
                        idx (case placement
                              :before neighbor-idx
                              :after (inc neighbor-idx)
                              (count values))
                        updated (vec (concat (subvec values 0 idx) [label]
                                             (subvec values idx)))]
                    [updated (into [[:db/add eid :datahike.pg.enum/values label]]
                                   (enum-sort-order-tx db eid (count values) idx))])))

              :rename-value
              (do
                (validate-enum-label! new-label)
                (when-not (some #{old-label} values)
                  (throw (ex-info (str (pr-str old-label)
                                       " is not an existing enum label")
                                  {:error :invalid-parameter-value :sqlstate "22023"})))
                (when (and (not= old-label new-label) (some #{new-label} values))
                  (throw (ex-info (str "enum label " (pr-str new-label) " already exists")
                                  {:error :duplicate-object :sqlstate "42710"})))
                [(mapv #(if (= old-label %) new-label %) values)
                 (if (= old-label new-label)
                   []
                   [[:db/retract eid :datahike.pg.enum/values old-label]
                    [:db/add eid :datahike.pg.enum/values new-label]])]))
            tx-data (cond-> (vec tx-data)
                      (not= values new-values)
                      (conj [:db/add eid :datahike.pg.enum/values-ordered
                             (clojure.string/join "\n" new-values)]))
            tx-data (if (not= values new-values)
                      (into tx-data
                            (catalog-objects/bump-revision-tx
                             db catalog-objects/pg-type-oid (:oid spec)))
                      tx-data)
            ;; PostgreSQL permits a newly-added label to be used in this
            ;; transaction only when the enum type itself was also created
            ;; here.  Mark additions to a pre-existing enum in the
            ;; speculative DB; transact-tx-buffer! strips the marker before
            ;; commit, while savepoint snapshots naturally retain/rollback it.
            unsafe-add? (and (= :add-value op)
                             (not= values new-values)
                             (:in-tx? @tx-state)
                             (some? (:datahike.pg.enum/name
                                     (d/entity (d/db conn) eid))))
            tx-data (if unsafe-add?
                      (vec
                       (concat
                        [{:db/ident :datahike.pg.enum/unsafe-values
                          :db/valueType :db.type/string
                          :db/cardinality :db.cardinality/many}]
                        tx-data
                        [[:db/add eid :datahike.pg.enum/unsafe-values label]]))
                      tx-data)]
        (cond
          (empty? tx-data) (empty-result "ALTER TYPE")
          (:in-tx? @tx-state) (execute-ddl-in-tx tx-state tx-data "ALTER TYPE")
          :else (do (transact-recorded! conn tx-data) (empty-result "ALTER TYPE"))))
      (catch Exception e
        (classified-error "ALTER TYPE error: " e)))))

(defn- enum-registry-eid [db type-name]
  (ffirst (d/q '{:find [?e]
                 :in [$ ?name]
                 :where [[?e :datahike.pg.enum/name ?name]]}
               db type-name)))

(defn- composite-registry-eid [db type-name]
  (ffirst (d/q '{:find [?e]
                 :in [$ ?name]
                 :where [[?e :datahike.pg.composite/name ?name]]}
               db type-name)))

(defn- exec-ddl-rename-enum
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx
        db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
        {:keys [type-name new-name]} parsed]
    (try
      (let [eid (enum-registry-eid db type-name)]
        (when-not eid
          (throw (ex-info (str "type " (pr-str type-name) " does not exist")
                          {:error :undefined-object :sqlstate "42704"})))
        (when (regoid/type-identity db {:namespace-oid 2200 :name new-name})
          (throw (ex-info (str "type " (pr-str new-name) " already exists")
                          {:error :duplicate-object :sqlstate "42710"})))
        (let [tx-data (pgs/registered-type-name-tx db :enum type-name new-name)]
          (if (:in-tx? @tx-state)
            (execute-ddl-in-tx tx-state tx-data "ALTER TYPE")
            (do (transact-recorded! conn tx-data) (empty-result "ALTER TYPE")))))
      (catch Exception e
        (classified-error "ALTER TYPE error: " e)))))

(defn- live-type-dependents [db type-attribute type-name]
  (when-let [columns
             (seq (d/q {:find '[[?ident ...]]
                        :in '[$ ?type-name]
                        :where [['?column type-attribute '?type-name]
                                '[?column :db/ident ?ident]]}
                       db type-name))]
    (let [tables (pgs/derive-virtual-tables (dbi/-schema db) (pgs/schema-hints db))
          live-columns (into #{} (comp (mapcat :columns) (map :attr)) (vals tables))]
      (filter live-columns columns))))

(defn- catalog-type-in-use? [db oid]
  (when oid
    (d/q '[:find ?column .
           :in $ ?oid
           :where [?column :datahike.pg.column/type-oid ?oid]
           [?column :datahike.pg.column/dropped? false]]
         db oid)))

(defn- registered-routine-uses-types? [db oids]
  (let [oids (into #{} (keep identity) oids)]
    (when (and (seq oids) (get (dbi/-schema db) :datahike.pg.function/arg-types))
      ;; Legacy routine signatures store type spellings in the public
      ;; context. A pre-existing unknown type must not block an unrelated
      ;; drop, so check the resolvable signature members individually.
      (binding [regoid/*search-path* ["public"]
                regoid/*temp-tables* nil]
        (some (fn [[args result]]
                (let [{:keys [type columns]} (edn/read-string result)
                      types (into (edn/read-string args) (keep :type) (cons {:type type} columns))]
                  (some (fn [type-name]
                          (try
                            (contains? oids (regoid/type-oid db type-name))
                            (catch clojure.lang.ExceptionInfo _ false)))
                        types)))
              (d/q '[:find ?args ?result
                     :where [?routine :datahike.pg.function/arg-types ?args]
                     [?routine :datahike.pg.function/return-type ?result]]
                   db))))))

(defn- domain-drop-entry [db name eid]
  (let [object (catalog-objects/object-by-identity
                db catalog-objects/pg-type-oid catalog-objects/public-namespace-oid name)]
    {:name name :eid eid :oid (:datahike.pg.object/oid object)}))

(defn- dependent-domain-graph [db]
  (when (get (dbi/-schema db) :datahike.pg.domain/name)
    (reduce (fn [result [eid name]]
              (if-let [base-oid (params/domain-base-type-oid db (d/entity db eid))]
                (update result base-oid (fnil conj []) (domain-drop-entry db name eid))
                result))
            {}
            (d/q '[:find ?eid ?name :where [?eid :datahike.pg.domain/name ?name]] db))))

(defn- dependent-domains [graph base-oid]
  (loop [[entry & pending] (get graph base-oid), found {}]
    (if-let [{:keys [oid eid]} entry]
      (if (contains? found eid)
        (recur pending found)
        (recur (concat pending (get graph oid)) (assoc found eid entry)))
      (vals found))))

(defn- domain-column-dependents? [db {:keys [name oid]}]
  (or (seq (live-type-dependents db :datahike.pg/domain-of name))
      (catalog-type-in-use? db oid)))

(defn- drop-domain-entry-tx [db {:keys [eid oid]}]
  (cons [:db/retractEntity eid]
        (when oid (catalog-objects/drop-object-tx db catalog-objects/pg-type-oid oid))))

(defn- resolve-drop-type [db spelling if-exists?]
  (try
    (let [oid (regoid/type-oid db spelling)
          object (catalog-objects/object-by-address db catalog-objects/pg-type-oid oid)]
      (when (= catalog-objects/public-namespace-oid
               (some->> object (catalog-objects/object-namespace-oid db)))
        object))
    (catch clojure.lang.ExceptionInfo e
      (when-not (or (= "42704" (:sqlstate (ex-data e)))
                    (and if-exists? (= "3F000" (:sqlstate (ex-data e)))))
        (throw e)))))

(defn- exec-ddl-drop-enum
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        {:keys [type-name type-spelling if-exists? cascade?]} parsed]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (try
      (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
            type-object (resolve-drop-type db type-spelling if-exists?)
            kind (:datahike.pg.object/kind type-object)
            enum-eid (when (= :enum kind) (enum-registry-eid db type-name))
            composite-eid (when (= :composite-type kind) (composite-registry-eid db type-name))
            eid (or enum-eid composite-eid)
            oid (:datahike.pg.object/oid type-object)
            graph (when oid (dependent-domain-graph db))
            domains (when cascade? (dependent-domains graph oid))
            dependent-columns? (or (when enum-eid
                                     (seq (live-type-dependents db :datahike.pg/enum-of type-name)))
                                   (catalog-type-in-use? db oid)
                                   (some #(domain-column-dependents? db %) domains))
            dependent-routines? (registered-routine-uses-types? db (cons oid (map :oid domains)))]
        (cond
          (and (nil? eid) if-exists?) (empty-result "DROP TYPE")
          (nil? eid)
          (throw (ex-info (str "type " (pr-str type-name) " does not exist")
                          {:error :undefined-object :sqlstate "42704"}))
          (and dependent-columns? cascade?)
          (throw (errors/pg-error :feature-not-supported
                                  {:feature "DROP TYPE CASCADE with dependent columns"}))
          (and dependent-routines? cascade?)
          (throw (errors/pg-error :feature-not-supported
                                  {:feature "DROP TYPE CASCADE with dependent routines"}))
          (and (not cascade?) (or dependent-columns? dependent-routines? (seq (get graph oid))))
          (throw (ex-info (str "cannot drop type " type-name
                               " because other objects depend on it")
                          {:error :dependent-objects-still-exist :sqlstate "2BP01"}))
          :else
          (let [relation (when composite-eid
                           (catalog-objects/object-by-identity
                            db catalog-objects/pg-class-oid
                            catalog-objects/public-namespace-oid type-name))
                tx-data
                (into [[:db/retractEntity eid]]
                      (concat
                       (mapcat #(drop-domain-entry-tx db %) domains)
                       (when (= :composite-relation
                                (:datahike.pg.object/kind relation))
                         (concat
                          (catalog-objects/drop-relation-columns-tx
                           db (:datahike.pg.object/oid relation))
                          (catalog-objects/drop-object-tx
                           db catalog-objects/pg-class-oid
                           (:datahike.pg.object/oid relation))))
                       (when type-object
                         (catalog-objects/drop-object-tx
                          db catalog-objects/pg-type-oid oid))))]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state tx-data "DROP TYPE")
              (do (transact-recorded! conn tx-data)
                  (empty-result "DROP TYPE"))))))
      (catch Exception e
        (classified-error "DROP TYPE error: " e)))))

(defn- composite-tx-data
  "Build the registry tx-data for a `CREATE TYPE … AS (..)` composite,
   stored as one entity under `:datahike.pg.composite/*`:

   - `:datahike.pg.composite/name`   — unique by identity
   - `:datahike.pg.composite/oid`    — dynamically-assigned type OID
   - `:datahike.pg.composite/fields` — declaration-order field defs,
     serialised one-per-line as `name\\ttype` (e.g. `a\\tint`)."
  [type-name oid fields]
  [{:db/ident :datahike.pg.composite/name
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one
    :db/unique :db.unique/identity}
   {:db/ident :datahike.pg.composite/oid
    :db/valueType :db.type/long :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.composite/fields
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:datahike.pg.composite/name type-name
    :datahike.pg.composite/oid oid
    :datahike.pg.composite/fields
    (clojure.string/join "\n"
                         (map (fn [{:keys [field-name pg-type]}]
                                (str field-name "\t" pg-type))
                              fields))}])

(defn sync-composites-to-codec!
  "Push every known composite type's ordered field OIDs into PgParamCodec's
   registry so the binary record codec can encode `record_out` text as a PG
   binary record. Cheap (one query); called on CREATE TYPE and lazily when a
   query's result/params reference a composite OID."
  [db]
  (doseq [{:keys [oid fields]} (pgs/composite-types db)]
    (PgParamCodec/registerComposite
     (types/oid->wire-int oid)
     (int-array (map (comp types/oid->wire-int :oid) fields)))))

(defn- exec-ddl-create-composite
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        type-name (:type-name parsed)]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (loop [attempt 0]
      (let [current-db (if (:in-tx? @tx-state)
                         (:speculative-db @tx-state)
                         (d/db conn))]
        (if (regoid/type-identity current-db {:namespace-oid 2200 :name type-name})
          (classified-error ""
                            (ex-info (str "type " (pr-str type-name)
                                          " already exists")
                                     {:error :duplicate-object
                                      :sqlstate "42710"}))
          (let [{:keys [oids tx-data]}
                (catalog-objects/reserve-user-oids-tx current-db 2)
                [type-oid relation-oid] oids
                create-data
                (into (vec tx-data)
                      (concat
                       (composite-tx-data type-name type-oid (:fields parsed))
                       (catalog-objects/create-object-tx
                        current-db
                        {:class-oid catalog-objects/pg-type-oid
                         :oid type-oid :kind :composite-type :name type-name
                         :namespace-oid catalog-objects/public-namespace-oid})
                       (catalog-objects/create-object-tx
                        current-db
                        {:class-oid catalog-objects/pg-class-oid
                         :oid relation-oid :kind :composite-relation :name type-name
                         :namespace-oid catalog-objects/public-namespace-oid})
                       (catalog-objects/create-columns-tx
                        relation-oid
                        (map-indexed
                         (fn [idx field]
                           {:attnum (inc idx)
                            :name (:field-name field)
                            :type-oid (pgs/resolve-type-oid
                                       current-db (:pg-type field))
                            :storage-ident
                            (keyword (str "__composite__" type-name)
                                     (:field-name field))})
                         (:fields parsed)))))]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state create-data "CREATE TYPE")
              (let [outcome (try
                              (transact-recorded! conn create-data)
                              :committed
                              (catch Exception e e))]
                (cond
                  (= :committed outcome)
                  (do (sync-composites-to-codec! (d/db conn))
                      (empty-result "CREATE TYPE"))
                  (and (catalog-cas-failure? outcome)
                       (< attempt catalog-allocation-max-retries))
                  (recur (inc attempt))
                  :else (classified-error "CREATE TYPE error: " outcome))))))))))

(defn- domain-tx-data
  "Build the registry tx-data for a CREATE DOMAIN. Stored as a single
   entity under `:datahike.pg.domain/*`. Optional attrs (check-name,
   check-expr, default-raw) are dissoc'd when nil so we don't write
   `nil`s as datoms."
  [{:keys [domain-name base-type base-oid base-args
           check-name check-expr not-null default-raw]}]
  (when check-expr (ddl/reject-check-subquery! check-expr))
  [{:db/ident :datahike.pg.domain/name
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one
    :db/unique :db.unique/identity}
   {:db/ident :datahike.pg.domain/base-type
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/base-oid
    :db/valueType :db.type/long :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/base-args
    :db/valueType :db.type/string :db/cardinality :db.cardinality/many}
   {:db/ident :datahike.pg.domain/base-typmods
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/check-name
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/check-expr
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/not-null
    :db/valueType :db.type/boolean :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/default-raw
    :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :datahike.pg.domain/default-resolved?
    :db/valueType :db.type/boolean :db/cardinality :db.cardinality/one}
   (cond-> {:datahike.pg.domain/name domain-name
            :datahike.pg.domain/base-type base-type
            :datahike.pg.domain/base-oid (long base-oid)
            :datahike.pg.domain/default-resolved? true
            :datahike.pg.domain/not-null (boolean not-null)}
     (seq base-args)         (assoc :datahike.pg.domain/base-args (set base-args)
                                    :datahike.pg.domain/base-typmods (str/join ", " base-args))
     check-name              (assoc :datahike.pg.domain/check-name check-name)
     check-expr              (assoc :datahike.pg.domain/check-expr check-expr)
     default-raw             (assoc :datahike.pg.domain/default-raw default-raw))])

(defn- resolve-domain-base [db {:keys [base-sql base-type collation] :as domain}]
  (let [oid (regoid/type-oid db base-sql)
        domain (assoc domain :base-oid oid)
        {:keys [typname typtype typcollation typcategory namespace-oid user?]}
        (regoid/type-identity db {:oid oid})]
    (when (= "p" typtype)
      (throw (ex-info (str "\"" base-sql "\" is not a valid base type for a domain")
                      {:sqlstate "42804" :error :datatype-mismatch})))
    (when (and collation (= 0 typcollation))
      (throw (ex-info (str "collations are not supported by type " (types/format-type oid -1))
                      {:sqlstate "42804" :error :datatype-mismatch})))
    ;; Canonicalize a built-in scalar when the short legacy parser would
    ;; otherwise store a qualifier or omit part of a multiword type.
    (cond
      user? (assoc domain :base-type base-sql)
      (= "A" typcategory) (assoc domain :base-type base-sql :base-args nil)
      (and (= 11 namespace-oid) (not= "A" typcategory)
           (or (str/includes? base-type ".")
               (not= oid (pgs/resolve-type-oid db base-type))))
      (let [[_ raw-args] (re-find #"\(([^()]*)\)" base-sql)
            args (when (and raw-args (not= "float" base-type))
                   (mapv str/trim (str/split raw-args #",")))]
        (assoc domain :base-type typname :base-args args))
      :else domain)))

(defn- resolve-domain-default [db {:keys [base-oid default-raw] :as domain}]
  (let [base (params/domain-base-object db base-oid)
        parent (when (= :domain (:datahike.pg.object/kind base))
                 (params/domain-spec-by-name db (:datahike.pg.object/name base)))]
    (if default-raw
      (let [expression (some-> (ddl/parse-default-expression default-raw)
                               params/unwrap-scalar-parens)]
        (when-not expression
          (throw (ex-info "invalid domain DEFAULT expression" {:sqlstate "42601"})))
        (ddl/validate-default-expression! expression)
        (let [source (first (row-eval/row-oids [expression] nil (dbi/-schema db) db))
              storage-type (or parent domain)
              target (:base-oid storage-type)]
          (when (and (not (oid/untyped-literal? expression))
                     (not (pgs/assignment-cast-exists? db source target)))
            (throw (ex-info "domain DEFAULT expression has incompatible type"
                            {:sqlstate "42804" :error :datatype-mismatch})))
          ;; An unknown string literal is read as the base type at CREATE
          ;; time. General expressions and domain checks run on each write.
          (when (and (instance? StringValue expression) (types/catalog-type target))
            (sql-cast/cast-scalar (.getNotExcapedValue ^StringValue expression)
                                  (params/domain-storage-type storage-type)
                                  {:explicit? false})))
        (assoc domain :default-raw
               (if (instance? NullValue expression)
                 "NULL"
                 (:pg/default-value
                  (bind-sequence-default db {:pg/default-kind :expr :pg/default-value default-raw})))))
      (cond-> domain parent (assoc :default-raw (:default-raw parent))))))

(defn- exec-ddl-create-domain
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        domain (:domain parsed)
        domain-name (:domain-name domain)]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (loop [attempt 0]
      (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
            existing (catalog-objects/object-by-identity
                      db catalog-objects/pg-type-oid
                      catalog-objects/public-namespace-oid domain-name)]
        (if existing
          (classified-error ""
                            (ex-info (str "type " (pr-str domain-name) " already exists")
                                     {:error :duplicate-object :sqlstate "42710"}))
          (let [domain (resolve-domain-default db (resolve-domain-base db domain))
                {:keys [oid tx-data]} (catalog-objects/reserve-user-oid-tx db)
                create-data
                (into (vec tx-data)
                      (concat
                       (domain-tx-data domain)
                       (catalog-objects/create-object-tx
                        db {:class-oid catalog-objects/pg-type-oid
                            :oid oid :kind :domain :name domain-name
                            :namespace-oid catalog-objects/public-namespace-oid})))]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state create-data "CREATE DOMAIN")
              (let [outcome (try (transact-recorded! conn create-data)
                                 :committed
                                 (catch Exception e e))]
                (cond
                  (= :committed outcome) (empty-result "CREATE DOMAIN")
                  (and (catalog-cas-failure? outcome)
                       (< attempt catalog-allocation-max-retries))
                  (recur (inc attempt))
                  :else (classified-error "CREATE DOMAIN error: " outcome))))))))))

(defn- exec-ddl-drop-domain
  [ctx parsed]
  (let [{:keys [conn tx-state session-id]} ctx
        {:keys [if-exists? cascade? type-spelling] domain-name :type-name} parsed]
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (try
      (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
            object (resolve-drop-type db type-spelling if-exists?)
            eid (when (= :domain (:datahike.pg.object/kind object))
                  (ffirst (d/q '{:find [?e]
                                 :in [$ ?name]
                                 :where [[?e :datahike.pg.domain/name ?name]]}
                               db domain-name)))]
        (cond
          (and (nil? eid) if-exists?) (empty-result "DROP DOMAIN")
          (nil? eid)
          (throw (ex-info (str "type " (pr-str domain-name) " does not exist")
                          {:error :undefined-object :sqlstate "42704"}))
          :else
          (let [{:keys [oid] :as root} (domain-drop-entry db domain-name eid)
                graph (dependent-domain-graph db)
                domains (cons root (when cascade? (dependent-domains graph oid)))
                dependent-columns? (some #(domain-column-dependents? db %) domains)
                dependent-routines? (registered-routine-uses-types? db (map :oid domains))]
            (cond
              (and cascade? dependent-columns?)
              (throw (errors/pg-error :feature-not-supported
                                      {:feature "DROP DOMAIN CASCADE with dependent columns"}))
              (and cascade? dependent-routines?)
              (throw (errors/pg-error :feature-not-supported
                                      {:feature "DROP DOMAIN CASCADE with dependent routines"}))
              (and (not cascade?) (or dependent-columns? dependent-routines? (seq (get graph oid))))
              (throw (ex-info (str "cannot drop type " domain-name
                                   " because other objects depend on it")
                              {:error :dependent-objects-still-exist :sqlstate "2BP01"}))
              :else
              (let [tx-data (into [] (mapcat #(drop-domain-entry-tx db %)) domains)]
                (if (:in-tx? @tx-state)
                  (execute-ddl-in-tx tx-state tx-data "DROP DOMAIN")
                  (do (transact-recorded! conn tx-data)
                      (empty-result "DROP DOMAIN"))))))))
      (catch Exception e
        (classified-error "DROP DOMAIN error: " e)))))

(defn- exec-savepoint
  [ctx parsed]
  (handle-savepoint ctx parsed))

(defn- exec-release-savepoint
  [ctx parsed]
  (handle-release-savepoint ctx parsed))

(defn- exec-rollback-to-savepoint
  [ctx parsed]
  (handle-rollback-to-savepoint ctx parsed))

(def ^:private pgvector-opclasses
  {"vector_l2_ops" :euclidean
   "vector_ip_ops" :inner-product
   "vector_cosine_ops" :cosine})

(defn- validate-hnsw-options! [parsed]
  (let [options (:options parsed)
        unknown (seq (remove #{:m :ef_construction} (keys options)))
        m-value (or (:m options) 16)
        ef-value (or (:ef_construction options) 64)]
    (when unknown
      (throw
       (errors/pg-error
        :invalid-parameter-value
        {:message (str "unrecognized hnsw index option " (pr-str (first unknown)))})))
    (when-not (and (integer? m-value) (integer? ef-value))
      (throw
       (errors/pg-error
        :invalid-parameter-value
        {:message "hnsw options m and ef_construction must be integers"})))
    (let [m (long m-value)
          ef-construction (long ef-value)]
      (when-not (<= 2 m 100)
        (throw
         (errors/pg-error
          :invalid-parameter-value
          {:message "hnsw option m must be between 2 and 100"})))
      (when-not (<= 4 ef-construction 1000)
        (throw
         (errors/pg-error
          :invalid-parameter-value
          {:message "hnsw option ef_construction must be between 4 and 1000"})))
      (when (< ef-construction (* 2 m))
        (throw
         (errors/pg-error
          :invalid-parameter-value
          {:message "hnsw option ef_construction must be at least 2 * m"}))))))

(defn- secondary-index-ident [index-name]
  (keyword "datahike.pg.index" index-name))

(defn- attribute-typmod [db attr]
  (d/q '{:find [?typmod .]
         :in [$ ?attr]
         :where [[?entity :db/ident ?attr]
                 [?entity :pg/typmod ?typmod]]}
       db attr))

(defn- load-secondary-adapter! [index-type]
  (try
    (require (case index-type
               :proximum 'datahike.index.secondary.proximum
               :scriptum 'datahike.index.secondary.scriptum
               :stratum 'datahike.index.secondary.stratum))
    (catch Throwable failure
      (throw
       (errors/pg-error
        :feature-not-supported
        {:message (str "secondary index method " (name index-type)
                       " is not available in this runtime: "
                       (ex-message failure))})))))

(defn- configured-secondary-options
  "Resolve the operator-owned portion of a secondary configuration.

   `:secondary-index-config` may be a map keyed by secondary type, a function
   of the parsed PostgreSQL index specification, or contain a function at a
   type key. This lets a deployment allocate a distinct durable Proximum store
   per SQL index without putting paths or credentials into SQL text."
  [configured index-type spec]
  (let [entry (if (fn? configured)
                (configured (assoc spec :secondary-type index-type))
                (get configured index-type))]
    (cond
      (fn? entry) (let [resolved (entry spec)]
                    (if (or (nil? resolved) (map? resolved))
                      resolved
                      (throw
                       (errors/pg-error
                        :invalid-parameter-value
                        {:message (str "invalid :secondary-index-config for "
                                       (name index-type))}))))
      (map? entry) entry
      (nil? entry) nil
      :else
      (throw
       (errors/pg-error
        :invalid-parameter-value
        {:message (str "invalid :secondary-index-config for " (name index-type))})))))

(defn- secondary-build-failure
  [db index-ident building-since-tx]
  (let [failure (get-in db [:secondary-index-build-failures index-ident])]
    (when (and failure
               (or (nil? building-since-tx)
                   (= building-since-tx (:building-since-tx failure))))
      failure)))

(defn- secondary-build-failed!
  [index-ident failure]
  (throw
   (errors/pg-error
    :object-not-in-prerequisite-state
    {:message (str "index \"" (name index-ident) "\" build failed"
                   (when-let [message (:message failure)]
                     (str ": " message)))})))

(defn- throwable-type
  [failure]
  (some (comp :type ex-data)
        (take-while some? (iterate ex-cause failure))))

(defn- cancel-secondary-build!
  [conn index-ident building-since-tx]
  @(writer/cancel-secondary-index-build!
    conn index-ident building-since-tx))

(defn- await-secondary-ready!
  [conn index-ident timeout-ms]
  (let [deadline (when timeout-ms
                   (+ (System/currentTimeMillis) timeout-ms))]
    (loop [building-since-tx nil]
      (let [db (d/db conn)
            entry (get-in db [:schema index-ident])
            status (:db.secondary/status entry)
            generation (or building-since-tx
                           (:db.secondary/building-since-tx entry))
            failure (secondary-build-failure db index-ident generation)]
        (cond
          (= :ready status) true
          failure (secondary-build-failed! index-ident failure)
          (= :disabled status)
          (throw
           (errors/pg-error
            :object-not-in-prerequisite-state
            {:message (str "index \"" (name index-ident) "\" is disabled")}))
          (nil? status)
          (throw
           (errors/pg-error
            :undefined-object
            {:kind "index" :name (name index-ident)}))
          (and deadline (>= (System/currentTimeMillis) deadline))
          (do
            (try
              (cancel-secondary-build! conn index-ident generation)
              (catch Throwable cancellation
                (when-not (= :secondary-index-build-generation-mismatch
                             (throwable-type cancellation))
                  (throw cancellation))))
            ;; Installation, automatic failure cleanup, or a replacement
            ;; generation can win the writer race with cancellation. Re-read
            ;; the root and never cancel a generation other than the one this
            ;; SQL request observed.
            (let [after (d/db conn)
                  after-entry (get-in after [:schema index-ident])
                  after-status (:db.secondary/status after-entry)
                  after-generation (:db.secondary/building-since-tx after-entry)
                  after-failure (secondary-build-failure
                                 after index-ident generation)]
              (cond
                (= :ready after-status) true
                after-failure (secondary-build-failed! index-ident after-failure)
                :else
                (throw
                 (errors/pg-error
                  :query-canceled
                  {:message
                   (str "timed out waiting for index \"" (name index-ident) "\""
                        (if (and (= :building after-status)
                                 (not= generation after-generation))
                          "; a replacement build was not canceled"
                          "; its asynchronous build was canceled"))})))))
          :else (do (Thread/sleep 20) (recur generation)))))))

(defn- record-compatibility-index!
  "Persist the SQL identity of an index whose access method is not enabled.

   Datahike's native AVET/AEVT paths already provide scalar lookup/range
   access, and optional adapters must not become active merely because a jar
   appears on the classpath. Keeping lightweight metadata makes duplicate
   CREATE, DROP INDEX, and DROP TABLE deterministic without pretending that a
   physical secondary generation exists."
  ([conn tx-state parsed catalog-tx]
   (record-compatibility-index! conn tx-state parsed catalog-tx nil))
  ([conn tx-state _parsed catalog-tx tx-options]
   (if (:in-tx? @tx-state)
     (execute-ddl-in-tx tx-state catalog-tx "CREATE INDEX" tx-options)
     (do
       (transact-recorded! conn catalog-tx tx-options)
       (empty-result "CREATE INDEX")))))

(defn- materialize-secondary-index!
  [ctx parsed index-type attr config catalog-tx index-oid]
  (let [{:keys [conn tx-state secondary-index-build-timeout-ms]} ctx
        tx @tx-state
        method (or (:method parsed) "btree")
        index-ident (:index-ident parsed)]
    ;; The declaration and its initial generation are published through the
    ;; connection writer, not speculative db-with state. A standalone CREATE
    ;; INDEX may have opened an empty implicit wire transaction; that is safe.
    ;; A client transaction, or an implicit multi-statement group with buffered
    ;; writes, is not: the index would otherwise be built against the wrong
    ;; primary snapshot and could escape a later rollback.
    (when (and (:in-tx? tx)
               (or (not (:implicit? tx)) (seq (:tx-buffer tx))))
      (throw
       (errors/pg-error
        :feature-not-supported
        {:message (str "materialized secondary CREATE INDEX requires autocommit; "
                       "commit the current transaction first")})))
    (load-secondary-adapter! index-type)
    (transact-recorded!
     conn
     ;; Declare the ident and its secondary definition in the same entity map.
     ;; A later map would attempt to alter an already declared schema entry,
     ;; even though both maps occur within one atomic transaction.
     (let [index-ref [:datahike.pg.object/address-key
                      (catalog-objects/address-key
                       catalog-objects/pg-class-oid index-oid)]
           declaration? #(and (map? %)
                              (= index-ref (:db/id %))
                              (= index-ident (:db/ident %)))]
       (when-not (= 1 (count (filter declaration? catalog-tx)))
         (throw (IllegalStateException.
                 "Expected one catalog declaration for the secondary index")))
       (mapv (fn [entity]
               (if (declaration? entity)
                 (assoc entity
                        :db.secondary/type index-type
                        :db.secondary/attrs [attr]
                        :db.secondary/config
                        (merge config
                               {:pg/index-name (:name parsed)
                                :pg/table (:table parsed)
                                :pg/method method}))
                 entity))
             catalog-tx))
     (when (= "btree" method)
       {:allow-index-backfill? true}))
    ;; PostgreSQL's non-CONCURRENT CREATE INDEX does not return while the
    ;; index is still being built. Datahike's writer remains available during
    ;; the asynchronous backfill; only this SQL request waits for publication.
    ;; There is intentionally no default deadline: a healthy long build should
    ;; not fail because of an arbitrary cutoff. When an operator configures a
    ;; timeout, cancellation is fenced by this declaration's build boundary so
    ;; it cannot tear down a replacement generation. Datahike also retracts a
    ;; declaration whose asynchronous scan fails; the runtime diagnostic above
    ;; turns that failure into PostgreSQL's prerequisite-state error.
    (await-secondary-ready! conn index-ident
                            (some-> secondary-index-build-timeout-ms long))
    (empty-result "CREATE INDEX")))

(defn- index-declaration
  [db relation-oid namespace-oid {:keys [table name method unique? constraint? predicate]} key-columns]
  (let [{:keys [oid tx-data]} (catalog-objects/reserve-user-oid-tx db)
        legacy-ident (secondary-index-ident name)
        ident (if (and (= namespace-oid catalog-objects/public-namespace-oid)
                       (nil? (d/entity db legacy-ident)))
                legacy-ident
                (catalog-objects/scoped-index-ident oid))
        schema (dbi/-schema db)
        declaration (cond-> {:db/id [:datahike.pg.object/address-key
                                     (catalog-objects/address-key catalog-objects/pg-class-oid oid)]
                             :db/ident ident
                             :datahike.pg.index/table table
                             :datahike.pg.index/relation
                             [:datahike.pg.object/address-key
                              (catalog-objects/address-key catalog-objects/pg-class-oid relation-oid)]
                             :datahike.pg.index/method method
                             :datahike.pg.index/keys (pr-str key-columns)
                             :datahike.pg.index/unique? (boolean unique?)}
                      constraint? (assoc :datahike.pg.index/constraint? true)
                      predicate (assoc :datahike.pg.index/predicate (pr-str predicate)))]
    {:oid oid
     :ident ident
     :tx-data (into tx-data
                    (concat
                     (catalog-objects/create-object-tx
                      db {:class-oid catalog-objects/pg-class-oid
                          :oid oid :kind :index :name name :namespace-oid namespace-oid})
                     [declaration]
                     ;; A constraint may follow INSERT/COPY in the same SQL
                     ;; transaction. An index upgrade at replay time cannot
                     ;; backfill earlier, uncommitted writes into AVET. The
                     ;; descriptor uses existing indexes or scans the rows.
                     ;; Partial and expression declarations use catalog metadata.
                     (when (and (= "btree" method) (not constraint?) (not predicate)
                                (not-any? :expression key-columns))
                       (mapcat
                        (fn [{:keys [storage-ident]}]
                          (let [entry (get schema storage-ident)]
                            (cond-> [{:db/ident storage-ident :db/index true}]
                              (not (or (:db/index entry) (:db/unique entry)))
                              (conj {:datahike.pg/for-ident storage-ident
                                     :datahike.pg/internal-index true}))))
                        key-columns))))}))

(defn- exec-ddl-create-index
  [ctx parsed]
  (try
    (let [{:keys [conn tx-state session-id secondary-index-config]} ctx
          _ (acquire-catalog-allocation-lock! conn tx-state session-id)
          db (or (:speculative-db @tx-state) (d/db conn))
          schema (dbi/-schema db)
          method (or (:method parsed) "btree")
          declaration-only? (or (:predicate parsed) (seq (:expression-keys parsed)))
          _ (when (and declaration-only?
                       (or (:unique? parsed) (not= "btree" method) (:concurrently? parsed)
                           (seq (:tail-parameters parsed))
                           (some (comp seq :params) (:column-specs parsed))))
              (throw (errors/pg-error
                      :feature-not-supported
                      {:message "partial and expression indexes support ordinary non-unique B-tree declarations"})))
          _ (when (:unique? parsed)
              (when-not (= "btree" method)
                (throw (errors/pg-error
                        :feature-not-supported
                        ;; PostgreSQL's own wording, from its message
                        ;; catalog: `access method "%s" does not support
                        ;; unique indexes`. Ours omitted the framing.
                        {:message (str "access method \"" method
                                       "\" does not support unique indexes")})))
              (when-let [unsupported
                         (first
                          (for [{:keys [params]} (:column-specs parsed)
                                param params
                                :when (not (contains? #{"asc" "desc"} param))]
                            param))]
                (throw (errors/pg-error
                        :feature-not-supported
                        {:message (str "unique index operator class or column option "
                                       unsupported " is not supported")})))
              (let [tail (:tail-parameters parsed)]
                (when (and (seq tail)
                           (not= "WITH" (some-> (first tail) str/upper-case)))
                  (throw (errors/pg-error
                          :feature-not-supported
                          {:message "partial and extended unique indexes are not supported"})))))
          table-object (ddl-table-object db (:table parsed) (:table-schema parsed))
          namespace-oid (catalog-objects/object-namespace-oid db table-object)
          _ (when-not (= :table (:datahike.pg.object/kind table-object))
              (throw (errors/pg-error :undefined-table
                                      {:table (:table parsed)})))
          existing-object (catalog-objects/object-by-identity
                           db catalog-objects/pg-class-oid
                           namespace-oid (:name parsed))
          _ (when existing-object
              (if (:if-not-exists? parsed)
                (throw (ex-info "index already exists"
                                {:index-noop? true}))
                (throw (ex-info (str "relation \"" (:name parsed)
                                     "\" already exists")
                                {:sqlstate "42P07" :index (:name parsed)}))))
          relation-oid (:datahike.pg.object/oid table-object)
          parsed (cond-> parsed
                   (:predicate parsed)
                   (update :predicate #(index-predicate/bind-predicate db relation-oid %))
                   (:datahike.pg.object/storage-name table-object)
                   (assoc :table (:datahike.pg.object/storage-name table-object)))
          key-columns
          (mapv
           (fn [position column]
             (let [expression (some->> (get (:expression-keys parsed) position)
                                       (index-predicate/bind-key db relation-oid))
                   column (or (:column expression) column)]
               (if (:sql expression)
                 {:attnum 0 :expression expression}
                 (let [registered (catalog-objects/column-by-name db relation-oid column)
                       attr (:datahike.pg.column/storage-ident registered)]
                   (when-not (and registered (get schema attr))
                     (throw (errors/pg-error :undefined-column
                                             {:column column :table (:table parsed)})))
                   {:name column
                    :attnum (or (:datahike.pg.column/attnum registered)
                                (pgs/column-attnum schema (:table parsed) column
                                                   (pgs/schema-hints db)))
                    :storage-ident attr}))))
           (range) (:columns parsed))
          column (first (:columns parsed))
          attr (:storage-ident (first key-columns))
          attr-schema (get schema attr)
          pg-hints (pgs/schema-hints db)
          pg-type (get-in pg-hints [attr :pg-type])
          {:keys [oid ident tx-data]}
          (index-declaration db relation-oid namespace-oid (assoc parsed :method method) key-columns)
          parsed (assoc parsed :index-ident ident)
          catalog-tx tx-data]
      (cond
        declaration-only?
        (record-compatibility-index!
         conn tx-state parsed catalog-tx
         (when (and (not (:predicate parsed)) (not-any? :expression key-columns))
           {:allow-index-backfill? true}))

        (not= 1 (count key-columns))
        (if (contains? #{"hnsw" "ivfflat" "gin" "gist"} method)
          (throw
           (errors/pg-error
            :feature-not-supported
            {:message (str method " secondary indexes currently require exactly one column")}))
          (record-compatibility-index!
           conn tx-state parsed catalog-tx {:allow-index-backfill? true}))

        (nil? attr-schema)
        (throw (errors/pg-error :undefined-column
                                {:column column :table (:table parsed)}))

        (= "ivfflat" method)
        (throw
         (errors/pg-error
          :feature-not-supported
          {:message "ivfflat indexes are not yet supported; use hnsw"}))

        (= "hnsw" method)
        (let [opclass (first (get-in parsed [:column-specs 0 :params]))
              metric (get pgvector-opclasses opclass)
              dim (attribute-typmod db attr)]
          (when (:unique? parsed)
            (throw
             (errors/pg-error
              :feature-not-supported
              {:message "hnsw does not support unique indexes"})))
          (validate-hnsw-options! parsed)
          (when-not (= :db.type/float-array (:db/valueType attr-schema))
            (throw (errors/pg-error
                    :feature-not-supported
                    {:message "hnsw currently supports only vector columns"})))
          (when-not metric
            (throw
             (errors/pg-error
              :undefined-object
              {:kind "operator class" :name (or opclass "<missing>")})))
          (when-not (and (integer? dim) (pos? dim))
            (throw
             (errors/pg-error
              :feature-not-supported
              {:message "hnsw requires a vector column with a declared dimension"})))
          (when (> dim 2000)
            (throw
             (errors/pg-error
              :feature-not-supported
              {:message "hnsw indexes support vectors with at most 2000 dimensions"})))
          (let [base (configured-secondary-options secondary-index-config :proximum parsed)]
            (when-not (get-in base [:store-config :id])
              (throw
               (errors/pg-error
                :feature-not-supported
                {:message (str "hnsw requires operator configuration at "
                               ":secondary-index-config :proximum with a durable "
                               ":store-config :id")})))
            (materialize-secondary-index!
             ctx parsed :proximum attr
             (cond-> (merge base {:dim dim :distance metric})
               (get-in parsed [:options :m])
               (assoc :m (get-in parsed [:options :m]))
               (get-in parsed [:options :ef_construction])
               (assoc :ef-construction
                      (get-in parsed [:options :ef_construction])))
             catalog-tx oid)))

        (and (contains? #{"gin" "gist"} method) (= "tsvector" pg-type))
        (if (:unique? parsed)
          (throw
           (errors/pg-error
            :feature-not-supported
            {:message (str method " does not support unique indexes")}))
          (let [config (configured-secondary-options
                        secondary-index-config :scriptum parsed)]
            (if config
              (materialize-secondary-index! ctx parsed :scriptum attr config catalog-tx oid)
              (record-compatibility-index! conn tx-state parsed catalog-tx))))

        ;; Datahike's native AVET/AEVT indices already serve ordinary scalar
        ;; equality and range predicates. Keep accepting their PostgreSQL
        ;; declarations as compatibility metadata until SQL index catalog and
        ;; explicit access-path selection are represented end to end.
        (= "btree" method)
        (if (= :db.type/float-array (:db/valueType attr-schema))
          (throw
           (errors/pg-error
            :feature-not-supported
            {:message "btree indexes on vector columns are not supported"}))
          (if-let [config (configured-secondary-options
                           secondary-index-config :stratum parsed)]
            (materialize-secondary-index!
             ctx parsed :stratum attr config catalog-tx oid)
            (record-compatibility-index!
             conn tx-state parsed catalog-tx {:allow-index-backfill? true})))

        ;; A PostgreSQL hash index serves EQUALITY and nothing else,
        ;; which is exactly what Datahike's native AVET/AEVT already
        ;; serve -- so, like btree above, the declaration is accepted as
        ;; compatibility metadata. Rejecting it meant `CREATE INDEX ...
        ;; USING HASH` failed outright, and uuid.sql then counted two
        ;; `guid%` indexes in pg_class where PostgreSQL counts three.
        ;; `unique?` is already refused for every non-btree method by the
        ;; gate above, with PostgreSQL's wording.
        ;;
        ;; NOT enforced here, and a known divergence: PostgreSQL also
        ;; refuses a MULTICOLUMN hash index (`access method "hash" does
        ;; not support multicolumn indexes`). We accept one. No file in
        ;; scope exercises it, and a guard on `(count (:columns parsed))`
        ;; did not fire when tested, so the shape that reaches here is
        ;; not what it appears -- left measured-but-unfixed rather than
        ;; shipped unverified.
        (= "hash" method)
        (record-compatibility-index! conn tx-state parsed catalog-tx)

        :else
        (throw
         (errors/pg-error
          :feature-not-supported
          {:message (str "index method " method " is not supported for this column")}))))
    (catch Exception failure
      (if (:index-noop? (ex-data failure))
        (empty-result "CREATE INDEX")
        (if (some #(= :secondary-index-backfill-unsupported-writer
                      (:type (ex-data %)))
                  (take-while some? (iterate ex-cause failure)))
          (classified-error
           ""
           (errors/pg-error
            :object-not-in-prerequisite-state
            {:message (str "online secondary-index backfill requires Datahike "
                           ":writer-ownership :exclusive; empty-table index "
                           "creation remains available with a shared writer")}))
          (classified-error "CREATE INDEX error: " failure))))))

(defn- exec-ddl-drop-index
  "Remove a materialized secondary declaration from the Datahike root.

   Once the root transaction commits, the generation is no longer visible to
   new database values. Its content-addressed objects remain available to
   retained historical roots and become ordinary Konserve GC candidates only
   after those roots disappear."
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx]
    (try
      (let [db (or (:speculative-db @tx-state) (d/db conn))
            schema (dbi/-schema db)
            index-schema (:index-schema parsed)
            index-name (:name parsed)
            object (if index-schema
                     (qualified-relation-object db index-name index-schema)
                     (ddl-table-object db index-name nil))
            index-ident (or (when object (:db/ident (d/entity db (:db/id object))))
                            (when (and (or (nil? index-schema) (= "public" index-schema))
                                       (public-relation-fallback? index-name index-schema))
                              (let [legacy (secondary-index-ident index-name)]
                                (when-not (:datahike.pg.object/kind (d/entity db legacy))
                                  legacy))))
            entity-id (when index-ident (:db/id (d/entity db index-ident)))]
        (when (and object
                   (not= :index (:datahike.pg.object/kind object)))
          (throw (ex-info (str "\"" (:name parsed) "\" is not an index")
                          {:error :wrong-object-type :sqlstate "42809"})))
        (cond
          entity-id
          (let [_ (when (:datahike.pg.index/constraint? (d/entity db entity-id))
                    (throw (ex-info (str "cannot drop index " index-name
                                         " because a constraint requires it")
                                    {:error :dependent-objects-still-exist :sqlstate "2BP01"})))
                materialized? (some? (:db.secondary/type (get schema index-ident)))
                _ (when (and materialized?
                             (:in-tx? @tx-state)
                             (not (:implicit? @tx-state)))
                    (throw
                     (errors/pg-error
                      :feature-not-supported
                      {:message (str "materialized secondary DROP INDEX inside a "
                                     "transaction is not yet supported")})))
                unified? (= entity-id (:db/id object))
                tx-data (if (= :index (:datahike.pg.object/kind object))
                          (into (vec (catalog-objects/drop-object-tx
                                      db catalog-objects/pg-class-oid
                                      (:datahike.pg.object/oid object)))
                                (when-not unified?
                                  [[:db/retractEntity entity-id]]))
                          [[:db/retractEntity entity-id]])]
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state tx-data "DROP INDEX")
              (do (transact-recorded! conn tx-data)
                  (empty-result "DROP INDEX"))))

          (:if-exists? parsed)
          (do (params/notice! "NOTICE" (str "index \"" (:name parsed) "\" does not exist, skipping"))
              (empty-result "DROP INDEX"))

          :else
          ;; PostgreSQL words this "index \"x\" does not exist"; the
          ;; generic :undefined-object wording is "unrecognized index".
          (throw (ex-info (str "index \"" (:name parsed) "\" does not exist")
                          {:error :undefined-object :sqlstate "42704"}))))
      (catch Exception failure
        (classified-error "DROP INDEX error: " failure)))))

(defn- inherited-column-dependents [db column-address-key]
  (mapv (comp #(into {} %) #(d/entity db %) first)
        (d/q '{:find [?column]
               :in [$ ?address]
               :where [[?column :datahike.pg.column/inherited-from-address
                        ?address]]}
             db column-address-key)))

(defn- column-data-retractions [db attr]
  (mapv (fn [[entity value]] [:db/retract entity attr value])
        (d/q '{:find [?entity ?value]
               :in [$ ?attr]
               :where [[?entity ?attr ?value]]}
             db attr)))

(defn- column-hint-eid [db attr]
  (ffirst (d/q '{:find [?hint]
                 :in [$ ?attr]
                 :where [[?hint :datahike.pg/for-ident ?attr]]}
               db attr)))

(defn- column-index-dependents
  "Return explicit indexes whose key or predicate refers to a column."
  [db table column]
  (into []
        (keep (fn [[entity index-name keys-edn]]
                (let [keys (try
                             (edn/read-string keys-edn)
                             (catch Exception _ []))
                      index (d/entity db entity)
                      predicate (some-> (:datahike.pg.index/predicate index) edn/read-string)
                      attnum (:datahike.pg.column/attnum column)
                      predicate-dependent? (contains? (:columns predicate) attnum)
                      expression-dependent? (some #(contains? (get-in % [:expression :columns]) attnum)
                                                  keys)]
                  (when (or predicate-dependent? expression-dependent?
                            (some #(or (= (:datahike.pg.column/name column) (:name %))
                                       (= (:datahike.pg.column/storage-ident column)
                                          (:storage-ident %)))
                                  keys))
                    {:entity entity :name index-name :keys keys
                     :predicate predicate :predicate-dependent? predicate-dependent?
                     :expression-dependent? expression-dependent?
                     :method (:datahike.pg.index/method index)
                     :unique? (:datahike.pg.index/unique? index)
                     :constraint? (:datahike.pg.index/constraint? index)
                     :materialized? (some? (:db.secondary/type index))}))))
        (d/q '{:find [?index ?name ?keys]
               :in [$ ?table]
               :where [[?index :datahike.pg.index/table ?table]
                       [?index :datahike.pg.index/keys ?keys]
                       [?index :datahike.pg.object/name ?name]]}
             db table)))

(defn- drop-column-tx-data [db table relation-oid dropping-attributes {:keys [name if-exists? cascade?]}]
  (let [column (catalog-objects/column-by-name db relation-oid name)
        index-dependents (when column
                           (column-index-dependents db table column))]
    (cond
      (and (nil? column) if-exists?) []
      (nil? column)
      (throw (errors/pg-error :undefined-column {:column name :table table}))
      (not (:datahike.pg.column/local? column))
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "cannot drop inherited column \"" name "\"")}))
      (seq (inherited-column-dependents
            db (:datahike.pg.column/address-key column)))
      (throw (ex-info
              (str "cannot drop column " name " of table " table
                   " because child tables inherit it")
              {:error :dependent-objects-still-exist :sqlstate "2BP01"}))
      :else
      (let [attr (:datahike.pg.column/storage-ident column)
            hint-eid (column-hint-eid db attr)]
        (into (column-data-retractions db attr)
              (concat
               [(deferred-drop-op drop-column-owned-sequences-tx table column dropping-attributes cascade?)]
               (mapcat
                (fn [{:keys [entity name keys constraint? predicate]}]
                  (let [oid (:datahike.pg.object/oid (d/entity db entity))]
                    (cond
                      constraint?
                      [[:db.fn/call drop-constraint-index-tx table oid name
                        (into #{} (map :name) keys)]]
                      (or predicate (some :expression keys))
                      [[:db.fn/call catalog-objects/drop-object-tx catalog-objects/pg-class-oid oid]]
                      :else (catalog-objects/drop-object-tx db catalog-objects/pg-class-oid oid))))
                index-dependents)
               [(if hint-eid
                  [:db/add hint-eid :datahike.pg/hidden true]
                  {:datahike.pg/for-ident attr :datahike.pg/hidden true})]
               (catalog-objects/tombstone-column-tx
                db relation-oid (:datahike.pg.column/attnum column))))))))

(defn- rename-column-tx-data [db table relation-oid {:keys [old-name new-name]}]
  (let [column (catalog-objects/column-by-name db relation-oid old-name)]
    (when-not column
      (throw (errors/pg-error :undefined-column
                              {:column old-name :table table})))
    (let [relation (catalog-objects/object-by-address db catalog-objects/pg-class-oid relation-oid)]
      (when-not (= :view (:datahike.pg.object/kind relation))
        (ddl/validate-table-column-name! new-name)))
    (when (catalog-objects/column-by-name db relation-oid new-name)
      (throw (ex-info (str "column \"" new-name "\" of relation \""
                           table "\" already exists")
                      {:error :duplicate-column :sqlstate "42701"})))
    (when-not (:datahike.pg.column/local? column)
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "cannot rename inherited column \"" old-name "\"")})))
    (when (seq (inherited-column-dependents
                db (:datahike.pg.column/address-key column)))
      (throw (ex-info
              (str "cannot rename column " old-name " of table " table
                   " because child tables inherit it")
              {:error :dependent-objects-still-exist :sqlstate "2BP01"})))
    (let [old-ident (:datahike.pg.column/storage-ident column)
          new-ident old-ident
          hint-eid (column-hint-eid db old-ident)]
      (into []
            (concat
             [(if hint-eid
                [:db/add hint-eid :datahike.pg/column new-name]
                {:datahike.pg/for-ident old-ident
                 :datahike.pg/column new-name})]
             (catalog-objects/rename-column-tx
              db relation-oid (:datahike.pg.column/attnum column)
              new-name new-ident)
             (mapcat (fn [{:keys [entity keys predicate predicate-dependent?]}]
                       (cond-> [[:db/add entity :datahike.pg.index/keys
                                 (pr-str (mapv (fn [key]
                                                 (cond
                                                   (= old-name (:name key)) (assoc key :name new-name)
                                                   (contains? (get-in key [:expression :columns])
                                                              (:datahike.pg.column/attnum column))
                                                   (update key :expression index-predicate/rename-column old-name new-name)
                                                   :else key))
                                               keys))]]
                         predicate-dependent?
                         (conj [:db/add entity :datahike.pg.index/predicate
                                (pr-str (index-predicate/rename-column predicate old-name new-name))])))
                     (column-index-dependents db table column)))))))

(defn- alterable-column [db table relation-oid name action]
  (let [relation (catalog-objects/object-by-address db catalog-objects/pg-class-oid relation-oid)
        column (catalog-objects/column-by-name db relation-oid name)]
    (when (and relation (not= :table (:datahike.pg.object/kind relation)))
      (throw (ex-info (str "ALTER action ALTER COLUMN ... " action
                           " cannot be performed on relation \"" table "\"")
                      {:sqlstate "42809"})))
    (when-not (:datahike.pg.column/storage-ident column)
      (throw (errors/pg-error :undefined-column {:table table :column name})))
    (when (and (not= action "SET NOT NULL")
               (or (seq (inherited-column-dependents db (:datahike.pg.column/address-key column)))
                   (not (:datahike.pg.column/local? column))
                   (pos? (or (:datahike.pg.column/inherit-count column) 0))))
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str action " on inherited columns is not supported")})))
    column))

(defn- identity-storage-column? [db table attr]
  (some (fn [{:keys [col ns generation]}]
          (and (seq generation) (= attr (keyword ns col))))
        (sequence/owned-columns db table)))

(defn- exec-add-column-identity
  [{:keys [conn tx-state session-id] :as ctx}
   {:keys [tables table-schemas column generation seq-opts if-exists?]}]
  (try
    (acquire-catalog-allocation-lock! conn tx-state session-id)
    (let [logical-table (first tables)
          schema (first table-schemas)
          db (or (:speculative-db @tx-state) (d/db conn))
          relation (ddl-table-object db logical-table schema)]
      (if-not relation
        (if if-exists?
          (empty-result "ALTER TABLE")
          (throw (errors/pg-error :undefined-table {:table logical-table})))
        (let [relation-oid (:datahike.pg.object/oid relation)
              table (or (:datahike.pg.object/storage-name relation) logical-table)
              col (alterable-column db table relation-oid column "ADD GENERATED")
              attr (:datahike.pg.column/storage-ident col)
              entity (d/entity db attr)
              column-type ({21 "smallint" 23 "integer" 20 "bigint"}
                           (:datahike.pg.column/type-oid col))
              invalid-column! (fn [reason]
                                (throw (ex-info (str "column \"" column "\" of relation \""
                                                     logical-table "\" " reason)
                                                {:sqlstate "55000"})))]
          (when-not column-type
            (throw (ex-info "identity column type must be smallint, integer, or bigint"
                            {:sqlstate "22023"})))
          (when-not (:pg/not-null entity)
            (invalid-column! "must be declared NOT NULL before identity can be added"))
          (when (identity-storage-column? db table attr)
            (invalid-column! "is already an identity column"))
          (when (or (:pg/default-kind entity) (:pg/generated entity))
            (invalid-column! "already has a default value"))
          (let [namespace-oid (catalog-objects/object-namespace-oid db relation)
                public? (= namespace-oid catalog-objects/public-namespace-oid)
                name (identity-sequence-name db namespace-oid logical-table column seq-opts #{})
                position (identity-sequence-parameters column-type seq-opts)
                _ (when (or (catalog-objects/object-by-identity db catalog-objects/pg-class-oid namespace-oid name)
                            (and public? (legacy-public-counter? db name)))
                    (throw (ex-info (str "relation \"" name "\" already exists") {:sqlstate "42P07"})))
                {oid :oid allocation :tx-data} (catalog-objects/reserve-user-oid-tx db)
                storage (fresh-sequence-storage-name db name oid public?)
                counter (assoc (identity-sequence-entity storage position)
                               :__seq__/identity-generation generation
                               :__seq__/owned-by-table table
                               :__seq__/owned-by-column (:datahike.pg.column/address-key col))
                object (catalog-objects/create-object-tx
                        db {:class-oid catalog-objects/pg-class-oid
                            :oid oid :kind :sequence :name name
                            :storage-name (when (not= name storage) storage)
                            :namespace-oid namespace-oid})
                data (into (vec allocation)
                           (concat ddl/sequence-schema
                                   [sequence/identity-generation-attribute sequence/ownership-attribute
                                    sequence/persistence-attribute counter]
                                   object
                                   (catalog-objects/bump-revision-tx db catalog-objects/pg-class-oid relation-oid)))
                result (commit-ddl ctx (guard-catalog-tx data (catalog-basis/capture db)) "ALTER TABLE")]
            (when (and (:in-tx? @tx-state) (nil? (.error ^PgWireServer$QueryResult result)))
              (register-local-sequence! tx-state storage))
            result))))
    (catch Exception e
      (classified-error "" e))))

(defn- set-column-not-null-tx [db table column only?]
  (let [name (:datahike.pg.column/name column)
        children (sort (inheritance/descendants db table))]
    (when (and only? (seq children)
               (not (:pg/not-null (d/entity db (:datahike.pg.column/storage-ident column)))))
      (throw (errors/pg-error :feature-not-supported
                              {:message "SET NOT NULL with NO INHERIT is not supported"})))
    (into []
          (mapcat
           (fn [target]
             (let [root? (= target table)
                   oid (when-not root?
                         (:datahike.pg.object/oid (inheritance/table-object db target)))
                   col (if root? column (catalog-objects/column-by-name db oid name))
                   attr (:datahike.pg.column/storage-ident col)]
               ;; Older children share the parent's attribute. Changing its metadata
               ;; would also tighten the constraint on ancestors and siblings.
               (when (or (nil? attr)
                         (and (or (not root?) (pos? (:datahike.pg.column/inherit-count col 0)))
                              (not (and (= target (namespace attr))
                                        (inheritance/physical? db target)))))
                 (throw (errors/pg-error :feature-not-supported
                                         {:message "SET NOT NULL on shared inherited columns is not supported"})))
               (let [entity (d/entity db attr)]
                 (when-not (:pg/not-null entity)
                   (when (some #(nil? (get (d/entity db %) attr)) (table-row-eids db target))
                     (throw (ex-info (str "column \"" name "\" of relation \"" target
                                          "\" contains null values")
                                     {:sqlstate "23502" :table target :column name})))
                   (into [[:db/add (:db/id entity) :pg/not-null true]]
                         (when-not root?
                           (catalog-objects/bump-revision-tx db catalog-objects/pg-class-oid oid))))))))
          (if only? [table] (cons table children)))))

(defn- alter-column-nullability-tx
  [db table relation-oid {:keys [op name only?]}]
  (let [action (if (= :set-not-null op) "SET NOT NULL" "DROP NOT NULL")
        column (alterable-column db table relation-oid name action)
        attr (:datahike.pg.column/storage-ident column)
        schema (dbi/-schema db)
        entity (d/entity db attr)
        eid (:db/id entity)]
    (case op
      :set-not-null
      (set-column-not-null-tx db table column only?)

      :drop-not-null
      (do
        (when (identity-storage-column? db table attr)
          (throw (ex-info (str "column \"" name "\" of relation \"" table
                               "\" is an identity column")
                          {:sqlstate "42601"})))
        (when (or (= :db.unique/identity (get-in schema [attr :db/unique]))
                  (some (fn [[ident {:db/keys [unique tupleAttrs]}]]
                          (and (keyword? ident) (= table (namespace ident))
                               (= :db.unique/identity unique)
                               (some #{attr} tupleAttrs)))
                        schema))
          (throw (ex-info (str "column \"" name "\" is in a primary key")
                          {:sqlstate "42P16"})))
        (when (:pg/not-null entity)
          [[:db/retract eid :pg/not-null true]])))))

(defn- alter-default-metadata [default type-name column domain?]
  (let [{:keys [kind value raw]} default]
    (when (= :unsupported kind)
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "DEFAULT expression " (pr-str raw)
                             " on column \"" column "\" is not supported")})))
    ;; An explicit NULL default masks a domain default. Base columns
    ;; can keep the implicit NULL instead, as PostgreSQL does.
    (when (or (some? value) (and default domain?))
      (cond-> {:pg/default-kind (if (and (= kind :literal) (string? value)
                                         (#{"bit" "varbit"} type-name))
                                  :bit-coerced
                                  kind)}
        (some? value) (assoc :pg/default-value (str value))
        (= kind :nextval) (assoc :pg/default-arg value)))))

(defn- alter-column-default-tx [db table relation-oid {:keys [name default search-path]}]
  (let [action (if default "SET DEFAULT" "DROP DEFAULT")
        column (alterable-column db table relation-oid name action)
        attr (:datahike.pg.column/storage-ident column)
        entity (d/entity db attr)
        eid (:db/id entity)
        metadata (binding [regoid/*search-path* search-path]
                   (bind-sequence-default
                    db (alter-default-metadata default (types/oid->pg-name (:datahike.pg.column/type-oid column))
                                               name (:datahike.pg/domain-of entity))))]
    (when (or (:pg/generated entity) (identity-storage-column? db table attr))
      (throw (ex-info (str "column \"" name "\" of relation \"" table "\" "
                           (if (:pg/generated entity) "is a generated column" "is an identity column"))
                      {:sqlstate "42601"})))
    (when (#{:literal :bit :bit-coerced} (:pg/default-kind metadata))
      (stmt/coerce-insert-value (:pg/default-value metadata) attr (dbi/-schema db) db))
    (into (vec (for [attr [:pg/default-kind :pg/default-value :pg/default-arg]
                     :let [old (get entity attr)]
                     :when (and (some? old) (not (contains? metadata attr)))]
                 [:db/retract eid attr old]))
          (map (fn [[attr value]] [:db/add eid attr value]))
          metadata)))

(defn- prepare-added-column-backfill
  [db schema-db table relation-oid {:keys [name not-null?]} resolve-value]
  (let [column (alterable-column schema-db table relation-oid name "ADD COLUMN with a default or NOT NULL")
        attr (:datahike.pg.column/storage-ident column)
        entity (d/entity schema-db attr)
        default (row-constraints/column-default schema-db entity)
        [kind default-sql] default
        ast (when (= :expr kind) (ddl/parse-default-expression default-sql))
        schema (dbi/-schema schema-db)
        input-schema (dbi/-schema db)
        _ (when ast (row-eval/row-oids [ast] nil input-schema db))
        spec (when (or (:datahike.pg/domain-of entity) (:datahike.pg/enum-of entity))
               (get-in (row-constraints/constraint-plan schema-db table) [:domain-enum name]))
        check-fn (when spec (row-eval/check-fn schema-db))
        validate #(row-constraints/validate-pre-arbiter!
                   schema-db table {attr %} {:domain-enum {name spec}} check-fn nil)
        evaluate (fn []
                   (let [v (-> (materialize-column-default
                                default resolve-value ast
                                (fn [expr]
                                  (resolve-value (row-eval/default-value expr input-schema db))))
                               (stmt/coerce-insert-value attr schema schema-db))]
                     ;; A literal enum input must be valid even for an
                     ;; empty table. Domain checks apply to backfilled rows.
                     (when (and (some? v) (= :enum (:kind spec)))
                       (validate v))
                     v))
        value (if (#{:expr :nextval} kind) evaluate (constantly (evaluate)))]
    (fn [ops eid]
      (let [v (value)]
        (when (= :domain (:kind spec))
          (validate v))
        (when (and not-null? (nil? v))
          (throw (ex-info (str "column \"" name "\" of relation \"" table
                               "\" contains null values")
                          {:sqlstate "23502" :table table :column name})))
        (if (some? v) (conj! ops [:db/add eid attr v]) ops)))))

(defn- added-column-backfill-op
  "Materialize defaults once, before the writer runs. Sequence reservations
   use the session path, and retry or COMMIT reuses the prepared values."
  [{:keys [conn tx-state session-state]} db table relation-oid schema-tx columns]
  (let [schema-db (:db-after (dc/with db schema-tx))
        resolve-value #(params/resolve-nextvals! % (partial session-nextval! conn tx-state session-state))
        backfills (mapv #(prepare-added-column-backfill db schema-db table relation-oid % resolve-value)
                        columns)
        rows (table-row-eids db table)
        tick! (params/cancellation-ticker)
        row-data (persistent!
                  (reduce (fn [ops eid]
                            (tick!)
                            (reduce (fn [ops backfill] (backfill ops eid))
                                    ops backfills))
                          (transient []) (sort rows)))
        ops (into row-data
                  (keep (fn [{:keys [not-null? storage-ident]}]
                          (when not-null?
                            [:db/add [:db/ident storage-ident] :pg/not-null true])))
                  columns)]
    [:db.fn/call
     (fn [current-db]
       (when-not (= rows (table-row-eids current-db table))
         (throw (ex-info "could not serialize column default backfill"
                         {:error :serialization-failure
                          :detail "table rows changed while ADD COLUMN evaluated defaults"})))
       ops)]))

(defn- available-column-storage-ident [occupied table name attnum]
  (let [logical (keyword table name)]
    (if (contains? occupied logical)
      (first (remove occupied
                     (map (fn [suffix]
                            (keyword table (str "pg$att" attnum
                                                (when (pos? suffix) (str "_" suffix)))))
                          (range))))
      logical)))

(defn- alter-type-column-spec [db type]
  (let [normalized (types/normalize-sql-type-name type)
        base (types/base-type-name-of normalized)
        array-spec (types/parse-array-type-name normalized)
        vtype (if array-spec :db.type/string (get types/sql-name->dh-type base))
        oid (pgs/resolve-type-oid db type)
        typmod (or (when (or (= :numeric (:elem array-spec)) (= :numeric (types/cast-category base)))
                     (when-let [[precision scale] (types/parse-numeric-args normalized)]
                       (when precision (types/encode-numeric-typmod precision scale))))
                   (some-> (types/parse-char-length normalized) (+ types/var-hdr-sz))
                   (types/parse-timestamp-precision normalized)
                   (types/parse-time-precision normalized)
                   (types/parse-bit-length normalized))]
    (when-not (and vtype (types/catalog-type oid)
                   (not (types/unsupported-input-type? base))
                   (not (re-find #"^(?:smallserial|bigserial|serial)" base))
                   (not (pgs/user-type-object db type)))
      (throw (errors/pg-error :feature-not-supported
                              {:message (str "ALTER COLUMN TYPE to " type " is not supported")})))
    {:base base :oid oid :typmod typmod :vtype vtype :array-spec array-spec}))

(defn- assert-rewritable-column! [db table column indexes]
  (let [attr (:datahike.pg.column/storage-ident column)
        name (:datahike.pg.column/name column)
        schema (dbi/-schema db)
        attr-schema (get schema attr)
        metadata (row-constraints/constraint-metadata db table)
        inbound-fk? (and (get schema :pg/fk-parent-table)
                         (some (fn [[columns]]
                                 (some #{name} (jb/parse-jsonb columns)))
                               (d/q '{:find [?columns]
                                      :in [$ ?table]
                                      :where [[?fk :pg/fk-parent-table ?table]
                                              [?fk :pg/fk-parent-cols ?columns]]}
                                    db table)))]
    (when (or (:db/unique attr-schema)
              (not= :db.cardinality/one (:db/cardinality attr-schema))
              (= :db.type/ref (:db/valueType attr-schema))
              (identity-storage-column? db table attr)
              (some (fn [{:keys [method unique? materialized? predicate-dependent? expression-dependent?]}]
                      (or unique? materialized? predicate-dependent? expression-dependent? (not (contains? #{"btree" "hash"} method))))
                    indexes)
              (some (fn [entry] (some #{attr} (:db/tupleAttrs (val entry)))) schema)
              (some (fn [entry] (:generated-expr entry)) (:columns metadata))
              (get (:domain-enum metadata) name)
              (seq (:checks metadata))
              (some (fn [fk] (some #{attr} (:child-attrs fk))) (:fks metadata))
              inbound-fk?)
      (throw (errors/pg-error :feature-not-supported
                              {:message (str "ALTER COLUMN TYPE with dependencies on column "
                                             (dump/quote-ident name) " is not supported")})))))

(defn- require-alter-assignment! [db source target name type]
  (when-not (pgs/assignment-cast-exists? db source target)
    (throw (ex-info (str "column " (dump/quote-ident name)
                         " cannot be cast automatically to type " type)
                    {:error :datatype-mismatch :sqlstate "42804"}))))

(defn- alter-type-using-ast [using name]
  (let [sql (or using (dump/quote-ident name))]
    (when (or (str/blank? sql)
              (some (fn [[{:keys [type text]} following]]
                      (or (= :param type)
                          (and (= :ident type)
                               (let [word (str/lower-case text)]
                                 (or (= "select" word)
                                     (and (= "(" (:text following))
                                          (contains? types/volatile-proc-names word)))))))
                    (partition-all 2 1 (cls/tokenize sql))))
      (throw (errors/pg-error :feature-not-supported
                              {:message "ALTER COLUMN TYPE USING requires a scalar row expression"})))
    (row-constraints/parse-constraint-expression sql)))

(defn- readdress-column-tx [db column definition indexes oid typmod]
  (let [name (:datahike.pg.column/name column)
        old-attr (:datahike.pg.column/storage-ident column)
        old-typmod (:datahike.pg.column/typmod column)
        new-attr (:db/ident definition)
        addr [:datahike.pg.column/address-key (:datahike.pg.column/address-key column)]
        hint (column-hint-eid db old-attr)
        new-hint (cond-> {:datahike.pg/for-ident new-attr :datahike.pg/column name}
                   (and hint (:datahike.pg/internal-index (d/entity db hint)))
                   (assoc :datahike.pg/internal-index true))
        index-tx (mapv (fn [{:keys [entity keys]}]
                         [:db/add entity :datahike.pg.index/keys
                          (pr-str (mapv (fn [key]
                                          (if (= name (:name key))
                                            (assoc key :storage-ident new-attr)
                                            key))
                                        keys))])
                       indexes)]
    (cond-> (into [definition
                   new-hint
                   (if hint
                     [:db/add hint :datahike.pg/hidden true]
                     {:datahike.pg/for-ident old-attr :datahike.pg/hidden true})
                   [:db/add addr :datahike.pg.column/storage-ident new-attr]
                   [:db/add addr :datahike.pg.column/type-oid (long oid)]]
                  index-tx)
      typmod (conj [:db/add addr :datahike.pg.column/typmod (long typmod)])
      (and (nil? typmod) (some? old-typmod))
      (conj [:db/retract addr :datahike.pg.column/typmod old-typmod]))))

(defn mirror-column-rewrite-tx
  "Prepare an attribute for values already converted by the publisher.
   The staging table supplies the storage definition of the new SQL type."
  [db table name type-oid typmod staged-column]
  (let [relation-oid (pgs/storage-table-oid db table)
        column (alterable-column db table relation-oid name "TYPE")
        indexes (column-index-dependents db table column)
        old-attr (:datahike.pg.column/storage-ident column)
        schema (dbi/-schema db)
        old (get schema old-attr)
        new-attr (available-column-storage-ident (conj (set (keys schema)) (keyword table name))
                                                 table name (:datahike.pg.column/attnum column))
        definition (merge (select-keys old [:db/index :db/noHistory])
                          (select-keys staged-column [:db/valueType :db/cardinality
                                                      :pg/type :pg/typmod :pg/array-elem :pg/array-ndim
                                                      :datahike.pg/enum-of :datahike.pg/domain-of])
                          {:db/ident new-attr})]
    (when (or (:db/unique old) (some :unique? indexes))
      (throw (errors/pg-error :feature-not-supported
                              {:message (str "Cannot rewrite a mirror column with a live unique constraint: " name)})))
    (into (readdress-column-tx db column definition indexes type-oid typmod)
          (keep (fn [eid]
                  (let [value (get (d/entity db eid) old-attr)]
                    (when (some? value) [:db/retract eid old-attr value]))))
          (table-row-eids db table))))

(defn- identity-varchar-using? [db using name source-typmod]
  (let [expression (stmt/unwrap-parens (alter-type-using-ast using name))
        input (if (instance? CastExpression expression)
                (let [^CastExpression cast expression
                      cast-type (str (.getColDataType cast))
                      normalized (types/normalize-sql-type-name cast-type)
                      cast-typmod (some-> (types/parse-char-length normalized) (+ types/var-hdr-sz))]
                  (when (and (contains? #{"varchar" "character varying"} (types/base-type-name-of normalized))
                             (nil? (pgs/user-type-object db cast-type))
                             (or (nil? cast-typmod) (>= cast-typmod source-typmod)))
                    (stmt/unwrap-parens (.getLeftExpression cast))))
                expression)]
    (and (instance? Column input)
         (nil? (some-> (.getTable ^Column input) .getName))
         (= name (params/unquote-ident (.getColumnName ^Column input))))))

(defn- mentions-identifier? [tokens name]
  (some (fn [{:keys [type text]}]
          (and (#{:ident :quoted} type) (= name (params/unquote-ident text))))
        tokens))

(defn- view-may-depend-on-column?
  "View definitions are stored as SQL. Match referenced relations and keep
   a conservative column check when a definition uses a wildcard or a
   column name cannot be disambiguated between sources."
  [db table relation-oid column]
  (let [relation (catalog-objects/object-by-address db catalog-objects/pg-class-oid relation-oid)
        logical-name (or (:datahike.pg.object/name relation) table)
        namespace-name (or (some->> (catalog-objects/object-namespace-oid db relation)
                                    (catalog-objects/namespace-by-oid db)
                                    :datahike.pg.object/name)
                           "public")]
    (some
     (fn [attr]
       (when (get (dbi/-schema db) attr)
         (some (fn [[definition]]
                 (let [tokens (cls/tokenize-all definition)]
                   (and (mentions-identifier? tokens logical-name)
                        (or (mentions-identifier? tokens column)
                            (some #(= "*" (:text %)) tokens))
                        (try
                          (some (fn [source]
                                  (let [parts (regoid/parse-qualified-name source)]
                                    (and (= logical-name (peek parts))
                                         (or (= 1 (count parts))
                                             (= namespace-name (peek (pop parts)))))))
                                (TablesNamesFinder/findTables definition))
                          (catch Exception _ true)))))
               (d/q '{:find [?definition]
                      :in [$ ?attr]
                      :where [[?view ?attr ?definition]]}
                    db attr))))
     [:datahike.pg/view-definition :datahike.pg.matview/query])))

(defn- varchar-widening-tx [db table relation-oid column using typmod]
  (let [name (:datahike.pg.column/name column)
        attr (:datahike.pg.column/storage-ident column)
        column-typmod (:datahike.pg.column/typmod column)
        storage-column (d/entity db attr)
        storage-typmod (:pg/typmod storage-column)
        previous (or storage-typmod column-typmod)]
    (when (and (some? previous)
               (> previous types/var-hdr-sz)
               (or (nil? typmod) (> typmod previous))
               (identity-varchar-using? db using name previous))
      (when (or (view-may-depend-on-column? db table relation-oid name)
                (:pg/generated-expr storage-column)
                (some (fn [{:keys [generated-expr]}]
                        (and generated-expr
                             (mentions-identifier? (cls/tokenize-all generated-expr) name)))
                      (:columns (row-constraints/constraint-metadata db table)))
                (some (fn [trigger]
                        (or (some #{name} (:update-columns trigger))
                            (when-let [condition (:when trigger)]
                              (mentions-identifier? (cls/tokenize-all condition) name))))
                      (table-triggers db table)))
        (throw (errors/pg-error
                :feature-not-supported
                {:message (str "ALTER COLUMN TYPE with dependencies on column "
                               (dump/quote-ident name) " is not supported")})))
      (let [storage [:db/ident attr]
            address [:datahike.pg.column/address-key (:datahike.pg.column/address-key column)]]
        (if (some? typmod)
          [[:db/add storage :pg/typmod (long typmod)]
           [:db/add address :datahike.pg.column/typmod (long typmod)]]
          (cond-> []
            (some? storage-typmod) (conj [:db/retract storage :pg/typmod storage-typmod])
            (some? column-typmod) (conj [:db/retract address :datahike.pg.column/typmod column-typmod])))))))

(defn- type-rewrite-tx
  "Rewrite one column's row values and catalog address atomically. A fresh
   physical attribute keeps old values and type metadata addressable as of the
   transaction before the rewrite."
  [db table column {:keys [name type using]} {:keys [base oid typmod vtype array-spec]}]
  (let [indexes (column-index-dependents db table column)
        _ (assert-rewritable-column! db table column indexes)
        old-attr (:datahike.pg.column/storage-ident column)
        source-oid (:datahike.pg.column/type-oid column)
        old-entity (d/entity db old-attr)
        schema (dbi/-schema db)
        attnum (:datahike.pg.column/attnum column)
        new-attr (available-column-storage-ident (conj (set (keys schema)) (keyword table name))
                                                 table name attnum)
        definition (merge (select-keys (get schema old-attr) [:db/index :db/noHistory])
                          (select-keys old-entity [:pg/not-null :pg/default-kind
                                                   :pg/default-value :pg/default-arg])
                          {:db/ident new-attr :db/valueType vtype
                           :db/cardinality :db.cardinality/one
                           :pg/type (or (types/oid->pg-type-marker oid) base)}
                          (when typmod {:pg/typmod (long typmod)})
                          (when array-spec
                            {:pg/type (:pg-name array-spec)
                             :pg/array-elem (:elem array-spec)
                             :pg/array-ndim (long (:ndim array-spec))}))
        using-ast (alter-type-using-ast using name)
        using-oid (if using
                    (first (row-eval/row-oids [using-ast] table schema db))
                    source-oid)
        using-oid (when-not (oid/untyped-literal? using-ast)
                    using-oid)
        _ (require-alter-assignment! db using-oid oid name type)
        ;; The base cast handles conversions such as numeric to integer or
        ;; timestamps crossing TimeZone. The column assignment handles typmods,
        ;; including rejecting strings that would need truncation.
        conversion (if (= oid using-oid)
                     using-ast
                     (CCJSqlParserUtil/parseExpression
                      (str "CAST(" using-ast " AS " base ")")))
        default-kind (:pg/default-kind old-entity)
        _ (when (and default-kind (not= source-oid oid))
            (require-alter-assignment! db source-oid oid name type)
            (when-not (#{:literal :bit :bit-coerced} default-kind)
              (throw (errors/pg-error :feature-not-supported
                                      {:message "ALTER COLUMN TYPE with an expression DEFAULT is not supported"}))))
        definition (if (and default-kind (not= source-oid oid))
                     (let [source-type (types/oid->pg-name source-oid)
                           raw (:pg/default-value old-entity)
                           cast (CCJSqlParserUtil/parseExpression
                                 (str "CAST(CAST('" (str/replace raw "'" "''") "' AS "
                                      source-type ") AS " base ")"))
                           value (row-eval/default-value cast schema db)]
                       (assoc definition
                              :pg/default-kind :literal
                              :pg/default-value (types/->pg-text value oid)))
                     definition)
        convert (fn [value]
                  (stmt/coerce-insert-value value new-attr {new-attr definition} db))
        _ (when (#{:literal :bit :bit-coerced} (:pg/default-kind definition))
            (convert (:pg/default-value definition)))]
    (into (readdress-column-tx db column definition indexes oid typmod)
          (mapcat (fn [eid]
                    (let [row (d/entity db eid)
                          previous (get row old-attr)
                          updated (convert (first (:values
                                                   (row-eval/row-values
                                                    [conversion] row table schema db))))]
                      (when (and (nil? updated) (:pg/not-null old-entity))
                        (throw (ex-info (str "column " (dump/quote-ident name) " contains null values")
                                        {:sqlstate "23502" :table table :column name})))
                      (cond-> []
                        (some? previous) (conj [:db/retract eid old-attr previous])
                        (some? updated) (conj [:db/add eid new-attr updated])))))
          (table-row-eids db table))))

(defn- alter-column-type-tx [db table relation-oid {:keys [name type using] :as change}]
  (let [column (alterable-column db table relation-oid name "TYPE")
        {:keys [oid typmod] :as target} (alter-type-column-spec db type)]
    (or (when (= types/oid-varchar oid (:datahike.pg.column/type-oid column))
          (varchar-widening-tx db table relation-oid column using typmod))
        (type-rewrite-tx db table column change target))))

(defn- alter-column-type-op [table relation-oid changes]
  (let [time-zone types/*time-zone*
        date-style types/*date-style*
        transaction-time datetime-in/*transaction-time*
        statement-time params/*statement-time*]
    [:db.fn/call
     (fn [db]
       (binding [types/*time-zone* time-zone
                 types/*date-style* date-style
                 datetime-in/*transaction-time* transaction-time
                 params/*statement-time* statement-time]
         (into [] (mapcat #(alter-column-type-tx db table relation-oid %)) changes)))]))

(defn- inherited-add-column-tx-data
  "Propagate newly added parent columns through the inheritance tree.

   Each descendant receives its own durable attnum/address. Physical children
   also install a column attribute, while legacy children share the parent
   attribute. A same-named local column is merged when its PostgreSQL type
   and typmod agree."
  [db table added-columns declarations occupied-storage]
  (let [schema-by-ident (into {} (keep #(when (:db/valueType %) [(:db/ident %) %])) declarations)
        columns-by-relation
        (atom {})
        touched-relations (atom #{})
        tx-data (atom [])
        child-names
        (fn [parent]
          (if (get (dbi/-schema db) :__inherit__/child)
            (mapv first
                  (d/q '{:find [?child]
                         :in [$ ?parent]
                         :where [[?inheritance :__inherit__/parent ?parent]
                                 [?inheritance :__inherit__/child ?child]]}
                       db parent))
            []))
        relation-columns
        (fn [relation-oid]
          (or (get @columns-by-relation relation-oid)
              (let [columns (catalog-objects/columns-by-relation db relation-oid)]
                (swap! columns-by-relation assoc relation-oid columns)
                columns)))]
    (letfn [(propagate! [parent-name parent-column declaration]
              (doseq [child-name (child-names parent-name)]
                (let [child (catalog-objects/object-by-identity
                             db catalog-objects/pg-class-oid
                             catalog-objects/public-namespace-oid child-name)
                      child-oid (:datahike.pg.object/oid child)
                      columns (relation-columns child-oid)
                      live-column (some #(when (and (not (:datahike.pg.column/dropped? %))
                                                    (= (:name parent-column)
                                                       (:datahike.pg.column/name %)))
                                           %)
                                        columns)
                      child-column
                      (if live-column
                        (do
                          (when (or (not= (:type-oid parent-column)
                                          (:datahike.pg.column/type-oid live-column))
                                    (not= (:typmod parent-column)
                                          (:datahike.pg.column/typmod live-column)))
                            (throw (ex-info
                                    (str "inherited column \"" (:name parent-column)
                                         "\" has a type conflict in table \""
                                         child-name "\"")
                                    {:error :datatype-mismatch :sqlstate "42804"
                                     :table child-name :column (:name parent-column)})))
                          (let [column-ref
                                [:datahike.pg.column/address-key
                                 (:datahike.pg.column/address-key live-column)]
                                next-count
                                (inc (long (or (:datahike.pg.column/inherit-count
                                                live-column) 0)))]
                            (swap! tx-data into
                                   [[:db/add column-ref
                                     :datahike.pg.column/inherit-count next-count]
                                    [:db/add column-ref
                                     :datahike.pg.column/inherited-from-address
                                     (:address parent-column)]])
                            (swap! columns-by-relation update child-oid
                                   (fn [cols]
                                     (mapv #(if (= live-column %)
                                              (assoc % :datahike.pg.column/inherit-count next-count)
                                              %)
                                           cols)))
                            ;; Its descendants already inherited this column.
                            nil))
                        (let [attnum (inc (reduce max 0
                                                  (map :datahike.pg.column/attnum
                                                       columns)))
                              physical? (inheritance/physical? db child-name)
                              name (:name parent-column)
                              ident (if physical?
                                      (available-column-storage-ident
                                       (into @occupied-storage (map :datahike.pg.column/storage-ident columns))
                                       child-name name attnum)
                                      (:storage-ident parent-column))
                              spec {:attnum attnum
                                    :name (:name parent-column)
                                    :type-oid (:type-oid parent-column)
                                    :typmod (:typmod parent-column)
                                    :storage-ident ident
                                    :local? false
                                    :inherit-count 1
                                    :inherited-from-address
                                    (:address parent-column)}]
                          (when physical?
                            (swap! occupied-storage conj ident)
                            (swap! tx-data conj (assoc declaration :db/ident ident))
                            (when (not= ident (keyword child-name name))
                              (swap! tx-data conj {:datahike.pg/for-ident ident
                                                   :datahike.pg/column name})))
                          (swap! tx-data into
                                 (catalog-objects/create-columns-tx child-oid [spec]))
                          (swap! columns-by-relation update child-oid conj
                                 (assoc spec
                                        :datahike.pg.column/attnum attnum
                                        :datahike.pg.column/name (:name spec)
                                        :datahike.pg.column/inherit-count 1
                                        :datahike.pg.column/type-oid (:type-oid spec)
                                        :datahike.pg.column/typmod (:typmod spec)
                                        :datahike.pg.column/storage-ident
                                        (:storage-ident spec)
                                        :datahike.pg.column/address-key
                                        (catalog-objects/column-address-key
                                         child-oid attnum)))
                          (assoc spec :address
                                 (catalog-objects/column-address-key child-oid attnum))))]
                  (swap! touched-relations conj child-oid)
                  (when child-column (propagate! child-name child-column declaration)))))]
      (doseq [column added-columns]
        (propagate! table
                    (assoc column :address
                           (catalog-objects/column-address-key
                            (:relation-oid column) (:attnum column)))
                    (get schema-by-ident (:storage-ident column))))
      (into @tx-data
            (mapcat #(catalog-objects/bump-revision-tx
                      db catalog-objects/pg-class-oid %)
                    @touched-relations)))))

(defn- composite-unique-operation? [{:keys [op columns]}]
  (and (= op :add-unique) (< 1 (count columns))))

(defn- add-composite-unique-tx [db table relation-oid {:keys [name options columns]}]
  (when (some #(not= "NOT DEFERRABLE" (str/upper-case (str %))) options)
    (throw (errors/pg-error :feature-not-supported
                            {:message "ALTER TABLE ADD UNIQUE with constraint options is not supported"})))
  (when-not (= (count columns) (count (distinct columns)))
    (throw (ex-info "column appears twice in unique constraint" {:sqlstate "42701"})))
  (let [relation (catalog-objects/object-by-address db catalog-objects/pg-class-oid relation-oid)
        logical-name (:datahike.pg.object/name relation)
        namespace-oid (catalog-objects/object-namespace-oid db relation)
        schema (dbi/-schema db)
        key-columns
        (mapv (fn [column]
                (let [registered (catalog-objects/column-by-name db relation-oid column)
                      attr (:datahike.pg.column/storage-ident registered)]
                  (when-not (get schema attr)
                    (throw (errors/pg-error :undefined-column {:table logical-name :column column})))
                  (when (= :db.type/float-array (get-in schema [attr :db/valueType]))
                    (throw (errors/pg-error :feature-not-supported
                                            {:message "UNIQUE constraints on vector columns are not supported"})))
                  {:name column :attnum (:datahike.pg.column/attnum registered) :storage-ident attr}))
              columns)
        occupied-relations (into #{} (comp (filter #(= namespace-oid (:pg_class/relnamespace %)))
                                           (map :pg_class/relname))
                                 (catalog/catalog-data-for "pg_class" schema db))
        constraints (row-constraints/constraint-metadata db table)
        occupied-constraints (into #{} (map :constraint) (concat (:checks constraints) (:fks constraints)))
        name (or name (ddl/generated-constraint-name
                       (into occupied-relations occupied-constraints)
                       logical-name (str/join "_" columns) "key"))]
    (when (contains? occupied-relations name)
      (throw (ex-info (str "relation \"" name "\" already exists") {:sqlstate "42P07"})))
    (when (contains? occupied-constraints name)
      (throw (ex-info (str "constraint \"" name "\" already exists") {:sqlstate "42710"})))
    (:tx-data (index-declaration db relation-oid namespace-oid
                                 {:table table :name name :method "btree" :unique? true
                                  :constraint? true}
                                 key-columns))))

(defn- exec-ddl-alter
  [ctx parsed]
  (let [{:keys [conn tx-state]} ctx]
    (try
      (let [{logical-name :table :keys [operations table-schema]} parsed
            composite-uniques (filterv composite-unique-operation? operations)
            _ (when (seq composite-uniques)
                (acquire-catalog-allocation-lock! conn tx-state (:session-id ctx)))
            db (or (:speculative-db @tx-state) (d/db conn))
            schema (dbi/-schema db)
            logical-name (ddl-target-name db logical-name table-schema)
            object (ddl-table-object db logical-name table-schema)
            relation-oid (or (:datahike.pg.object/oid object)
                             (when (public-relation-fallback? logical-name table-schema)
                               (if sql-ctx/*physical-table-names?*
                                 (pgs/storage-table-oid db logical-name)
                                 (pgs/table-oid db logical-name))))
            _ (when-not relation-oid
                (throw (errors/pg-error :undefined-table {:table logical-name})))
            table (or (:datahike.pg.object/storage-name object) logical-name)
            added-columns
            (into []
                  (comp (filter #(= :add-column (:op %)))
                        (mapcat :columns))
                  operations)
            _ (when-let [duplicate
                         (some (fn [[name count]] (when (> count 1) name))
                               (frequencies (map :name added-columns)))]
                (throw (ex-info (str "column \"" duplicate
                                     "\" specified more than once")
                                {:error :duplicate-column :sqlstate "42701"})))
            first-attnum (when (and relation-oid (seq added-columns))
                           (catalog-objects/next-attnum db relation-oid))
            known-columns (when relation-oid
                            (catalog-objects/columns-by-relation db relation-oid))
            occupied-storage
            (atom (into (set (keys schema))
                        (keep :datahike.pg.column/storage-ident)
                        known-columns))
            fresh-storage-ident!
            (fn [name attnum]
              (let [ident (available-column-storage-ident @occupied-storage table name attnum)]
                (swap! occupied-storage conj ident)
                ident))
            added-column-specs
            (mapv
             (fn [idx {:keys [name type] :as column}]
               (ddl/validate-table-column-name! name)
               (when (catalog-objects/column-by-name db relation-oid name)
                 (throw (ex-info (str "column \"" name "\" of relation \""
                                      table "\" already exists")
                                 {:error :duplicate-column :sqlstate "42701"})))
               (let [attnum (+ first-attnum idx)
                     storage-ident (fresh-storage-ident! name attnum)
                     user-type (pgs/user-type-object db type)
                     domain (when (= :domain (:datahike.pg.object/kind user-type))
                              (params/domain-spec-by-name db (:datahike.pg.object/name user-type)))
                     storage-type (or (some-> domain params/domain-storage-type) type)
                     normalized (types/normalize-sql-type-name storage-type)
                     domain-array (:array-type domain)
                     array-spec (or domain-array (types/parse-array-type-name normalized))
                     scalar-type (or (some-> domain-array :element-sql types/normalize-sql-type-name)
                                     normalized)
                     base-type (str/replace scalar-type #"\s*\([^)]*\)" "")
                     vector-typmod (when (= "vector" base-type)
                                     (pg-vector/parse-typmod normalized))
                     numeric-typmod
                     (when (or (= :numeric (:elem array-spec)) (= :numeric (types/cast-category base-type)))
                       (let [[precision scale] (types/parse-numeric-args scalar-type)]
                         (when (or precision scale)
                           (types/encode-numeric-typmod precision scale))))
                     char-typmod (when-let [length (types/parse-char-length scalar-type)]
                                   (+ length 4))
                     temporal-typmod (or (types/parse-timestamp-precision scalar-type)
                                         (types/parse-time-precision scalar-type))
                     bit-typmod (some-> (types/parse-bit-length scalar-type) long)]
                 (assoc column
                        :attnum attnum
                        :storage-ident storage-ident
                        :normalized-type normalized
                        :base-type base-type
                        :array-spec array-spec
                        :type-object user-type
                        :type-oid (pgs/resolve-type-oid db type)
                        :typmod (or vector-typmod numeric-typmod
                                    char-typmod temporal-typmod bit-typmod))))
             (range) added-columns)
            add-spec-by-name (into {} (map (juxt :name identity)) added-column-specs)
            _ (doseq [{:keys [op columns]} operations]
                (case op
                  :add-column
                  (doseq [{:keys [type primary-key? unique?]} columns
                          :let [raw-type type
                                type (types/normalize-sql-type-name raw-type)
                                base (str/replace type #"\[\]$" "")]]
                    (when (and (types/vector-type-spelling? raw-type)
                               (not= :vector (types/cast-category base)))
                      (throw (errors/pg-error
                              :undefined-object
                              {:kind "type" :name raw-type})))
                    (when (= :vector (types/cast-category base))
                      (cond
                        (str/ends-with? type "[]")
                        (throw (errors/pg-error
                                :feature-not-supported
                                {:message "vector arrays are not supported"}))

                        (or primary-key? unique?)
                        (throw (errors/pg-error
                                :feature-not-supported
                                {:message (str "UNIQUE and PRIMARY KEY constraints on "
                                               "vector columns are not supported")})))))

                  (:add-primary-key :add-unique)
                  (when (some (fn [col]
                                (= :db.type/float-array
                                   (get-in schema [(keyword table col) :db/valueType])))
                              columns)
                    (throw (errors/pg-error
                            :feature-not-supported
                            {:message (str "UNIQUE and PRIMARY KEY constraints on "
                                           "vector columns are not supported")})))
                  nil))
            schema-and-constraint-data (vec (mapcat
                                             (fn [{:keys [op columns] :as operation}]
                                               (case op
                                                 :add-column
                                                 (for [{:keys [name]} columns
                                                       :let [{:keys [type storage-ident base-type typmod default
                                                                     type-object normalized-type array-spec]}
                                                             (get add-spec-by-name name)
                                                             metadata (bind-sequence-default
                                                                       db (alter-default-metadata default base-type name
                                                                                                  (= :domain (:datahike.pg.object/kind type-object))))
                                                             raw-type type
                                                             unsupported-base (str/replace raw-type #"\s*\([^)]*\)" "")
                                                             _ (when (types/unsupported-input-type? unsupported-base)
                                                                 (throw (ex-info
                                                                         (str "type \"" unsupported-base
                                                                              "\" is not supported until its PostgreSQL input parser is implemented")
                                                                         {:error :feature-not-supported
                                                                          :sqlstate "0A000"
                                                                          :type unsupported-base})))
                                                             dh-type (if array-spec
                                                                       :db.type/string
                                                                       (or (get types/sql-name->dh-type normalized-type)
                                                                           (get types/sql-name->dh-type base-type)
                                                                           :db.type/string))
                                                             pg-type (or (:pg-name array-spec)
                                                                         (ddl/pg-type-hint base-type false))
                                                             type-kind (:datahike.pg.object/kind type-object)
                                                             type-name (:datahike.pg.object/name type-object)]]
                                                   (cond-> (merge {:db/ident storage-ident
                                                                   :db/valueType dh-type
                                                                   :db/cardinality :db.cardinality/one}
                                                                  metadata)
                                  ;; The SAME hint CREATE TABLE records.
                                  ;; This used to cover json/jsonb only,
                                  ;; so a column added by ALTER as `date`
                                  ;; or `smallint` reported its storage
                                  ;; type (timestamp / int8) forever.
                                                     pg-type
                                                     (assoc :pg/type pg-type)
                                                     array-spec
                                                     (assoc :pg/array-elem (:elem array-spec)
                                                            :pg/array-ndim (long (:ndim array-spec)))
                                                     (= :enum type-kind)
                                                     (assoc :datahike.pg/enum-of type-name)
                                                     (= :domain type-kind)
                                                     (assoc :datahike.pg/domain-of type-name)
                                                     (= :composite-type type-kind)
                                                     (assoc :pg/type type-name)
                                                     typmod (assoc :pg/typmod typmod)))
                              ;; PK/UNIQUE on an existing column: upgrade the
                              ;; attribute — datahike's index-backfill migration
                              ;; populates AVET for pre-existing datoms and
                              ;; verifies uniqueness (duplicates reject the tx).
                              ;; A composite key can't map to per-attr
                              ;; uniqueness (that would over-constrain), so its
                              ;; members get :db/index only.
                                                 (:add-primary-key :add-unique)
                                                 (let [single? (= 1 (count columns))
                                                       unique-kw (if (= op :add-primary-key)
                                                                   :db.unique/identity
                                                                   :db.unique/value)]
                                                   (for [col columns
                                                         :let [attr (or (:datahike.pg.column/storage-ident
                                                                         (catalog-objects/column-by-name
                                                                          db relation-oid col))
                                                                        (keyword table col))]
                                                         :when (and (not (composite-unique-operation? operation))
                                                                    (contains? schema attr))]
                                                     (if single?
                                                       {:db/ident attr :db/unique unique-kw}
                                                       {:db/ident attr :db/index true})))
                                                 nil))
                                             operations))
            ;; CHECK and FOREIGN KEY added by ALTER. The whole operation
            ;; used to end at `{:op :add-constraint}`, which nothing
            ;; consumed -- the statement answered ALTER TABLE and added
            ;; nothing, so a CHECK that should have refused a row let it
            ;; through and an FK never looked for its parent.
            added-constraint-data
            (let [existing (row-constraints/constraint-metadata db table)
                  ;; Both kinds. Seeding from checks alone let a second
                  ;; unnamed FK generate the name the first already had,
                  ;; and the two entities shared a :pg/constraint-key --
                  ;; the second silently replaced the first.
                  added-columns (into {} (map (juxt :name :storage-ident)) added-column-specs)
                  taken (atom (into #{} (map :constraint)
                                    (concat (:checks existing) (:fks existing))))]
              (vec (mapcat (fn [{:keys [op] :as operation}]
                             (cond
                               (contains? #{:add-check :add-foreign-key} op)
                               (let [tx (added-constraint-tx db table @taken added-columns operation)]
                                 (swap! taken into (keep (some-fn :pg/check-conname
                                                                  :pg/fk-conname))
                                        tx)
                                 tx)

                               (= :drop-constraint op)
                               (dropped-constraint-tx db table operation)

                               ;; VALIDATE CONSTRAINT: every constraint
                               ;; here is already valid, so this is a
                               ;; no-op -- but only once the NAME
                               ;; resolves. It used to answer ALTER TABLE
                               ;; for a constraint that does not exist.
                               (= :validate-constraint op)
                               (do (dropped-constraint-tx
                                    db table (assoc operation :validate-only? true))
                                   nil)))
                           operations)))
            attnum-data
            (when first-attnum
              (catalog-objects/create-columns-tx
               relation-oid
               (map #(select-keys % [:attnum :name :storage-ident
                                     :type-oid :typmod])
                    added-column-specs)))
            inherited-column-data
            (inherited-add-column-tx-data
             db table
             (map #(assoc % :relation-oid relation-oid)
                  added-column-specs)
             schema-and-constraint-data
             occupied-storage)
            hint-data
            (keep (fn [{:keys [name storage-ident]}]
                    (when (not= storage-ident (keyword table name))
                      {:datahike.pg/for-ident storage-ident
                       :datahike.pg/column name}))
                  added-column-specs)
            dropping-attributes
            (into #{}
                  (keep (fn [{:keys [op name]}]
                          (when (= :drop-column op)
                            (:datahike.pg.column/storage-ident
                             (catalog-objects/column-by-name db relation-oid name)))))
                  operations)
            lifecycle-data
            (mapcat (fn [{:keys [op] :as operation}]
                      (case op
                        :drop-column
                        (drop-column-tx-data db table relation-oid dropping-attributes operation)
                        :rename-column
                        (rename-column-tx-data db table relation-oid operation)
                        nil))
                    operations)
            nullability-ops (group-by :op (filter #(#{:set-not-null :drop-not-null} (:op %))
                                                  operations))
            nullability-tx (fn [op]
                             (mapv (fn [change]
                                     [:db.fn/call alter-column-nullability-tx table relation-oid change])
                                   (get nullability-ops op)))
            type-ops (filterv #(= :alter-type (:op %)) operations)
            _ (when-not (= (count type-ops) (count (distinct (map :name type-ops))))
                (throw (ex-info "cannot alter type of a column twice" {:sqlstate "0A000"})))
            rewritten-columns (set (map :name type-ops))
            default-ops (filter #(= :alter-default (:op %)) operations)
            default-groups (group-by (fn [{:keys [name default]}]
                                       (and (nil? default) (contains? rewritten-columns name)))
                                     default-ops)
            default-tx (fn [before-rewrite?]
                         (map (fn [change]
                                [:db.fn/call alter-column-default-tx table relation-oid
                                 (assoc change :search-path regoid/*search-path*)])
                              (get default-groups before-rewrite?)))
            backfill-columns (filterv (fn [{:keys [not-null? default type-object]}]
                                        (or not-null? (some? (:value default))
                                            (= :domain (:datahike.pg.object/kind type-object))))
                                      added-column-specs)
            ;; PostgreSQL drops nullability before adding columns, then
            ;; validates SET NOT NULL against the resulting table.
            schema-tx (into (nullability-tx :drop-not-null)
                            (concat schema-and-constraint-data added-constraint-data
                                    attnum-data inherited-column-data hint-data))
            backfill-tx (when (seq backfill-columns)
                          [(added-column-backfill-op ctx db table relation-oid schema-tx backfill-columns)])
            unique-tx (mapv (fn [operation]
                              [:db.fn/call add-composite-unique-tx table relation-oid operation])
                            composite-uniques)
            tx-data (into schema-tx
                          (concat backfill-tx lifecycle-data (default-tx true)
                                  (when (seq type-ops) [(alter-column-type-op table relation-oid type-ops)])
                                  (default-tx false)
                                  (nullability-tx :set-not-null)
                                  unique-tx))
            tx-data (if (and relation-oid (seq tx-data))
                      (into tx-data
                            (catalog-objects/bump-revision-tx
                             db catalog-objects/pg-class-oid relation-oid))
                      tx-data)
            tx-data (cond-> tx-data
                      (or (seq backfill-columns)
                          (some (fn [{:keys [default]}]
                                  (seq (ddl/default-sequence-references (:kind default) (:value default) nil)))
                                default-ops)
                          (some #(= :add-foreign-key (:op %)) operations))
                      (guard-catalog-tx (catalog-basis/capture db)))]
        (if (seq tx-data)
          (try
            (if (:in-tx? @tx-state)
              (execute-ddl-in-tx tx-state tx-data "ALTER TABLE")
              (do (transact-recorded! conn tx-data)
                  (empty-result "ALTER TABLE")))
            (catch Exception e
              ;; PK/UNIQUE upgrades need datahike's index-backfill
              ;; migration. Against an older datahike that rejects
              ;; schema updates on existing attributes, degrade to the
              ;; historical accept-as-no-op behavior (uniqueness is
              ;; still enforced by the SQL layer's identity checks)
              ;; instead of failing statements that used to succeed.
              (if (and (empty? nullability-ops)
                       (empty? default-ops)
                       (empty? type-ops)
                       (not-any? #(= :add-column (:op %)) operations)
                       (re-find #"Update not supported"
                                (str (.getMessage e))))
                (empty-result "ALTER TABLE")
                (throw e))))
          (empty-result "ALTER TABLE")))
      (catch Exception e
        (when (:in-tx? @tx-state)
          (swap! tx-state assoc :aborted? true))
        (classified-error "ALTER TABLE error: " e)))))

(defn- retract-table-rows [db table]
  (mapv #(vector :db/retractEntity %) (table-row-eids db table)))

(defn- drop-table-tx-data
  "Retract the table and its dependents. Keep schema attributes that can
   still interpret retained datoms in earlier snapshots."
  [db logical-name table dropped-tables cascade?]
  (let [db-schema (dbi/-schema db)
        relation-oid (pgs/storage-table-oid db table)
        relation (when relation-oid
                   (catalog-objects/object-by-address db catalog-objects/pg-class-oid relation-oid))
        namespace-oid (or (catalog-objects/object-namespace-oid db relation)
                          catalog-objects/public-namespace-oid)
        retain-storage? (and (:keep-history? (dbi/-config db))
                             (contains? db-schema (pgs/row-marker-attr table))
                             (not (get-in db-schema [(pgs/row-marker-attr table) :db/noHistory])))
        ;; All schema attributes in this table's namespace.
        table-attrs (into []
                          (keep (fn [[attr-kw _]]
                                  (when (and (keyword? attr-kw)
                                             (= (namespace attr-kw) table))
                                    attr-kw)))
                          db-schema)
        inheritance-eids
        (when (get db-schema :__inherit__/child)
          (mapv first
                (d/q '{:find [?inheritance]
                       :in [$ ?child]
                       :where [[?inheritance :__inherit__/child ?child]]}
                     db table)))
        ;; Resolve rows at the writer when the attribute definitions will
        ;; remain. This includes rows added after planning and speculative
        ;; inserts whose durable entity IDs differ from the preview.
        data-tx-data (cond
                       retain-storage? [(deferred-drop-op retract-table-rows table)]
                       (seq table-attrs) (retract-table-rows db table)
                       :else [])
        schema-tx-data (if retain-storage?
                         (pgs/retire-table-storage-tx db table)
                         (into []
                               (keep (fn [attr-kw]
                                       (when-let [attr-eid (ffirst (d/q {:find ['?e]
                                                                         :where [['?e :db/ident attr-kw]]}
                                                                        db))]
                                         [:db/retractEntity attr-eid])))
                               table-attrs))
        ;; SERIAL/IDENTITY creates an owned sequence in PostgreSQL; dropping
        ;; the table drops that sequence too.  Leaving it behind made a later
        ;; CREATE TABLE with the same SERIAL column resume the old counter.
        sequence-tx-data
        (when (or relation-oid (seq table-attrs))
          [(deferred-drop-op drop-relation-owned-sequences-tx table relation-oid dropped-tables cascade?)])
        ;; The table's own CHECK and FOREIGN KEY constraints go with it.
        ;; Left behind, they were enforced against a later table of the
        ;; same name: `rv_z_a_check` rejected rows of a table that no
        ;; longer declared it.
        constraint-tx-data
        (into []
              (comp cat (map (fn [[eid]] [:db/retractEntity eid])))
              [(when (get db-schema :pg/check-table)
                 (d/q '{:find [?e] :in [$ ?t] :where [[?e :pg/check-table ?t]]} db table))
               (when (get db-schema :pg/fk-child-table)
                 (d/q '{:find [?e] :in [$ ?t] :where [[?e :pg/fk-child-table ?t]]} db table))
               ;; A trigger is a dependent of its table, as PostgreSQL
               ;; makes it. Left behind, the registry still held it: a
               ;; later CREATE TABLE of the same name could not define a
               ;; trigger of the same name ("already exists"), and the
               ;; orphan matched the new table on every write. Regression
               ;; files drop and recreate tables constantly.
               (when (get db-schema :datahike.pg.trigger/table)
                 (d/q '{:find [?e] :in [$ ?t]
                        :where [[?e :datahike.pg.trigger/table ?t]]} db table))])
        ;; Physical PostgreSQL indexes are schema dependents of their table.
        ;; Retract declarations in the SAME root transaction so no committed
        ;; database value can retain an index whose covered attributes have
        ;; already disappeared.
        ;; New declarations have a queryable catalog fact. Keep the schema
        ;; scan as a compatibility bridge for materialized generations written
        ;; by the first secondary-index beta, before that fact existed.
        declared-index-eids
        (if (get db-schema :datahike.pg.index/table)
          (into #{}
                (map first)
                (d/q '{:find [?entity]
                       :in [$ ?table]
                       :where [[?entity :datahike.pg.index/table ?table]]}
                     db table))
          #{})
        legacy-secondary-eids
        (into #{}
              (keep (fn [[ident entry]]
                      (when (= table (get-in entry [:db.secondary/config :pg/table]))
                        (d/q '{:find [?entity .]
                               :in [$ ?ident]
                               :where [[?entity :db/ident ?ident]]}
                             db ident))))
              db-schema)
        index-eids (into declared-index-eids legacy-secondary-eids)
        index-object-tx-data
        (mapcat (fn [eid]
                  (let [entity (d/entity db eid)
                        object (if (= :index (:datahike.pg.object/kind entity))
                                 entity
                                 (when-let [ident (:db/ident entity)]
                                   (catalog-objects/object-by-identity
                                    db catalog-objects/pg-class-oid namespace-oid (name ident))))
                        drop-object (when (= :index (:datahike.pg.object/kind object))
                                      (catalog-objects/drop-object-tx
                                       db catalog-objects/pg-class-oid (:datahike.pg.object/oid object)))]
                    (cond-> (vec drop-object)
                      (not= eid (:db/id object)) (conj [:db/retractEntity eid]))))
                index-eids)
        object-tx-data
        (when-let [oid relation-oid]
          (let [row-type
                (catalog-objects/object-by-identity
                 db catalog-objects/pg-type-oid
                 namespace-oid logical-name)]
            (concat
             (catalog-objects/drop-relation-columns-tx db oid)
             (when (= :row-type (:datahike.pg.object/kind row-type))
               (catalog-objects/drop-object-tx
                db catalog-objects/pg-type-oid
                (:datahike.pg.object/oid row-type)))
             (catalog-objects/drop-object-tx
              db catalog-objects/pg-class-oid oid))))
        all-tx-data (into data-tx-data
                          (concat (map #(vector :db/retractEntity %)
                                       inheritance-eids)
                                  schema-tx-data
                                  sequence-tx-data
                                  constraint-tx-data
                                  index-object-tx-data
                                  object-tx-data))]
    all-tx-data))

(defn- drop-table-tx!
  "Retract a table against `conn`. Used by connection-close temp-table
   cleanup; SQL DROP goes through exec-ddl-drop so explicit transactions can
   apply the same data to their speculative database."
  [conn table]
  (let [tx-data (drop-table-tx-data (d/db conn) table table #{table} true)]
    (when (seq tx-data)
      (transact-recorded! conn tx-data))))

(defn- resolve-drop-table [db table schema if-exists?]
  (let [table (ddl-target-name db table schema)
        object (ddl-table-object db table schema)
        public? (public-relation-fallback? table schema)]
    (cond
      (and public? (not *dropping-matview*) (matview-entity db table))
      (throw (ex-info (str "\"" table "\" is not a table")
                      {:error :wrong-object-type :sqlstate "42809"
                       :hint "Use DROP MATERIALIZED VIEW to remove a materialized view."}))

      (and object (not= :table (:datahike.pg.object/kind object)))
      (throw (ex-info (str "\"" table "\" is not a table")
                      {:error :wrong-object-type :sqlstate "42809"}))

      (or object (and public? (table-exists? db table)))
      [(or (:datahike.pg.object/name object) table)
       (or (:datahike.pg.object/storage-name object) table)]

      if-exists?
      (do (params/notice! "NOTICE" (str "table \"" table "\" does not exist, skipping"))
          nil)

      :else
      (throw (ex-info (str "table \"" table "\" does not exist")
                      {:error :undefined-table :sqlstate "42P01" :table table})))))

(defn- exec-ddl-drop
  "DROP TABLE — single name (:table, JSqlParser path) or a list
   (:tables, classify's :drop-table-multi path). All names are retracted in
   one transaction.

   A name that does not exist is an error (42P01) unless IF EXISTS was
   given, and it is raised before anything is retracted: PostgreSQL
   resolves every name before dropping any, so `DROP TABLE good, missing`
   leaves `good` in place."
  [ctx parsed]
  (let [{:keys [conn tx-state temp-tables]} ctx]
    (try
      (let [db (if (:in-tx? @tx-state)
                 (:speculative-db @tx-state)
                 (d/db conn))
            names (or (:tables parsed) [(:table parsed)])
            schemas (or (:table-schemas parsed) [(:table-schema parsed)])
            targets (into []
                          (comp (distinct)
                                (keep (fn [[table schema]]
                                        (resolve-drop-table db table schema (:if-exists? parsed)))))
                          (map vector (if (:relation-parts parsed) names (map params/unquote-ident names))
                               (concat schemas (repeat nil))))
            tables (mapv second targets)
            table-set (set tables)
            _ (doseq [table tables
                      child (map first
                                 (d/q '{:find [?child]
                                        :in [$ ?parent]
                                        :where [[?inheritance :__inherit__/parent ?parent]
                                                [?inheritance :__inherit__/child ?child]]}
                                      db table))
                      :when (not (contains? table-set child))]
                (throw (ex-info
                        (str "cannot drop table " table
                             " because table " child " depends on it")
                        {:error :dependent-objects-still-exist
                         :sqlstate "2BP01"
                         :table table :dependent-table child})))
            ;; Foreign keys of OTHER tables that reference a dropped one.
            ;; PostgreSQL refuses (2BP01) unless CASCADE, which drops those
            ;; constraints. Left in place they referenced nothing, and
            ;; re-attached to a later table of the same name.
            referencing
            (when (get (dbi/-schema db) :pg/fk-parent-table)
              (d/q '{:find [?e ?name ?child ?parent]
                     :in [$ [?parent ...]]
                     :where [[?e :pg/fk-parent-table ?parent]
                             [?e :pg/fk-child-table ?child]
                             (or-join [?e ?name]
                                      [?e :pg/fk-conname ?name]
                                      [?e :pg/fk-name ?name])]}
                   db tables))
            referencing (sort-by (juxt #(nth % 3) #(nth % 2) second)
                                 (remove #(contains? table-set (nth % 2)) referencing))
            _ (when (and (seq referencing) (not (:cascade? parsed)))
                (let [[_ _ _ parent] (first referencing)
                      name-of #(catalog-objects/public-relation-name db %)]
                  (throw (ex-info
                          (str "cannot drop table " (name-of parent)
                               " because other objects depend on it")
                          {:error :dependent-objects-still-exist
                           :sqlstate "2BP01"
                           :detail (str/join "\n"
                                             (for [[_ name child p] referencing]
                                               (str "constraint " name " on table " (name-of child)
                                                    " depends on table " (name-of p))))
                           :hint "Use DROP ... CASCADE to drop the dependent objects too."}))))
            tx-data (into (mapv (fn [[e]] [:db/retractEntity e]) referencing)
                          (mapcat (fn [[logical-name table]]
                                    (drop-table-tx-data db logical-name table table-set (:cascade? parsed))))
                          targets)
            result (if (:in-tx? @tx-state)
                     (execute-ddl-in-tx tx-state tx-data "DROP TABLE")
                     (do
                       (when (seq tx-data)
                         (transact-recorded! conn tx-data))
                       (empty-result "DROP TABLE")))]
        ;; A successful drop immediately changes this transaction's visible
        ;; namespace. ROLLBACK and ROLLBACK TO restore the saved mapping.
        (when (and temp-tables
                   (nil? (.-error ^PgWireServer$QueryResult result)))
          (swap! temp-tables
                 (fn [mapping]
                   (into {} (remove (comp (set tables) val)) mapping))))
        result)
      (catch Exception e
        (classified-error "DROP TABLE error: " e)))))

(defn- drop-sequence-tx [db seq-name cascade?]
  (when (:__seq__/identity-generation (sequence/entity-by-name db seq-name))
    (throw (ex-info (str "cannot drop sequence " (fns/quote-identifier seq-name)
                         " because an identity column requires it")
                    {:sqlstate "2BP01"})))
  (drop-owned-sequences-tx db [seq-name] (constantly false) cascade?))

(defn- exec-ddl-drop-sequence
  [ctx {:keys [seq-name seq-schema if-exists? cascade?]}]
  (let [{:keys [conn tx-state]} ctx]
    (try
      (let [db (if (:in-tx? @tx-state) (:speculative-db @tx-state) (d/db conn))
            object (ddl-table-object db seq-name seq-schema)
            storage (or (sequence/object-storage-name object) seq-name)
            eid (when (or (some? object)
                          (and (public-relation-fallback? seq-name seq-schema)
                               (nil? (catalog-objects/object-by-storage-name db seq-name))))
                  (sequence/id-by-name db storage))]
        (cond
          (and (nil? eid) (nil? object) if-exists?)
          (do (params/notice! "NOTICE" (str "sequence \"" seq-name
                                            "\" does not exist, skipping"))
              (empty-result "DROP SEQUENCE"))

          (and object (not= :sequence (:datahike.pg.object/kind object)))
          (throw (ex-info (str "\"" seq-name "\" is not a sequence")
                          {:error :wrong-object-type :sqlstate "42809"}))

          (and (nil? eid) (nil? object))
          (throw (ex-info (str "sequence \"" seq-name "\" does not exist")
                          {:error :undefined-table :sqlstate "42P01"}))

          :else
          (commit-ddl ctx
                      (guard-catalog-tx [(deferred-drop-op drop-sequence-tx storage cascade?)]
                                        (catalog-basis/capture db))
                      "DROP SEQUENCE")))
      (catch Exception e
        (classified-error "DROP SEQUENCE error: " e)))))

(defn- set-operation-output
  "The rows of a UNION / INTERSECT / EXCEPT, typed, with their aliases
   and result OIDs (wire ints) -- what `exec-set-operation` renders and
   CREATE TABLE AS stores."
  [ctx parsed]
  (let [{:keys [db]} ctx
        {:keys [op sub-results enriched-db]} parsed
        ;; When the top-level UNION / INTERSECT
        ;; references catalog tables (or CTEs via
        ;; a parent scope), parse-sql attaches
        ;; :enriched-db here so each sub-query
        ;; runs against the enriched speculative
        ;; db, not the handler's raw connection db.
        query-db (or enriched-db db)
        result-oids (set-operation-output-oids sub-results query-db)
        ;; Execute each sub-query and strip any hidden ORDER-BY
        ;; columns before combining — sub-queries may add entity-id
        ;; (or similar) to :find for server-side sort, which must
        ;; not leak into UNION/INTERSECT/EXCEPT row comparison or
        ;; the returned result shape.
        ;; Each branch runs the full SELECT row pipeline against the
        ;; statement's query DB; only the combination below is set-op
        ;; specific.
        exec-sub (fn [sub]
                   (let [{:keys [results find-aliases]}
                         (select-rows (assoc ctx :db query-db) sub)]
                     {:results (map #(set-ops/coerce-row % result-oids) results)
                      :find-aliases find-aliases}))
        executed (mapv exec-sub sub-results)
        find-aliases (vec (:find-aliases (first executed)))
        wire-oids (int-array (map types/oid->wire-int result-oids))
        ;; Combine results based on operation type
        ;; UNION / INTERSECT / EXCEPT compare rows under SQL equality,
        ;; which for an interval is the opclass's `interval_eq` and not
        ;; the carrier's `.equals` -- that one is representational, so
        ;; plan caches cannot conflate `1 mon` with `30 days`. PostgreSQL
        ;; hands the opclass's eq and hash functions to its SetOp node
        ;; (`execTuplesMatchPrepare`); we canonicalise the row key
        ;; instead, which is exact.
        ;;
        ;; The surviving ROW is the original, not the key: `'30 days'
        ;; UNION '1 mon'` must still print `30 days`, because PostgreSQL
        ;; keeps the first-seen spelling of a tie.
        key-of fns/row-value-key
        combined (case op
                   :union-all (mapcat :results executed)
                   :union     (fns/distinct-by-value (mapcat :results executed))
                   :intersect (let [key-sets (map #(into #{} (map key-of) (:results %))
                                                  (rest executed))]
                                (filterv (fn [r] (every? #(contains? % (key-of r))
                                                         key-sets))
                                         (fns/distinct-by-value
                                          (:results (first executed)))))
                   :except    (let [key-sets (map #(into #{} (map key-of) (:results %))
                                                  (rest executed))]
                                (filterv (fn [r] (not-any? #(contains? % (key-of r))
                                                           key-sets))
                                         (fns/distinct-by-value
                                          (:results (first executed)))))
                   (mapcat :results executed))
        ;; The trailing ORDER BY applies to the COMBINED result. Without
        ;; this, `EXCEPT` returned set/difference's arbitrary order and an
        ;; explicit `ORDER BY … DESC` was ignored entirely.
        ordered (if-let [ob (:sql-order-by parsed)]
                  (sort (null-safe-order-cmp ob) combined)
                  combined)
        offset-rows (cond->> ordered
                      (:sql-offset parsed) (drop (:sql-offset parsed)))
        limited (cond->> offset-rows
                  (:sql-limit parsed) (take (:sql-limit parsed)))]
    {:rows limited :aliases find-aliases :oids wire-oids}))

(defn- exec-set-operation
  [ctx parsed]
  (let [{:keys [rows aliases oids]} (set-operation-output ctx parsed)]
    (format-query-result rows aliases oids)))

(defn- query-output
  "Run a translated query and return its rows TYPED -- not rendered --
   with their column aliases and result OIDs (wire ints, -1 where only
   the values can tell). The same row producers a client's SELECT goes
   through, so a statement that stores a query's rows stores what the
   query answers.

   CREATE TABLE AS used to run the Datalog itself and skip every pass
   that happens after it: HAVING, window functions, DISTINCT ON,
   expressions over aggregates, the one row an aggregate gives over no
   input; set operations and CTEs it refused or mis-resolved."
  [ctx inner]
  (case (:type inner)
    :select
    (let [{:keys [literal? results find-aliases query query-db]} (select-rows ctx inner)
          oids (if literal?
                 (when-let [item-oids (effective-item-oids inner)]
                   (int-array (map #(types/oid->wire-int (or % -1)) item-oids)))
                 (select-result-oids inner (assoc inner :find-aliases find-aliases
                                                  :query query)
                                     query-db))]
      {:rows results :aliases find-aliases :oids oids})
    :set-operation (set-operation-output ctx inner)
    :error (throw (ex-info (:message inner)
                           (cond-> {} (:sqlstate inner) (assoc :sqlstate (:sqlstate inner)))))
    (throw (errors/pg-error :feature-not-supported
                            {:feature "CREATE TABLE AS with this kind of query"}))))

(defn- exec-full-join
  [ctx parsed]
  ;; FULL JOIN = LEFT JOIN results + right-only rows
  ;; Execute two LEFT JOINs (original + swapped), combine
  (let [{:keys [db]} ctx
        {:keys [left-query right-query find-aliases]} parsed
        ;; Strip hidden ORDER-BY columns from each sub-query's rows
        ;; so row-set comparison sees only projected columns.
        exec-select (fn [{:keys [query in-args hidden-count]}]
                      (let [q (assoc query :cancel (current-cancel))
                            raw (if (seq in-args)
                                  (apply d/q q db in-args)
                                  (d/q q db))
                            hc (or hidden-count 0)
                            visible (- (count (:find query)) hc)]
                        (if (pos? hc)
                          (map (fn [row]
                                 (if (sequential? row)
                                   (vec (take visible row))
                                   row))
                               raw)
                          raw)))
        left-results (vec (exec-select left-query))
        ;; The swapped half answers the rows with no match and nothing
        ;; else (stmt/*unmatched-rows-only*), so the two halves are
        ;; disjoint by construction. Pairing them by REMOVING from the
        ;; second every row equal to one in the first lost a right-only
        ;; row that happened to equal a left row's projection -- and lost
        ;; duplicates outright.
        right-only (vec (exec-select right-query))
        combined (concat left-results right-only)]
    (format-query-result combined (or find-aliases (:find-aliases left-query)))))

(defn- exec-error
  "Parse-time failure handler. Returns a PostgreSQL ErrorResponse,
   optionally with an explicit :sqlstate (for known-unsupported DDL
   like GRANT/REVOKE/RLS — see CT6). Without one, run the message
   through the regex classifier so pgJDBC sees e.g. 42601 for syntax
   errors instead of XX000.

   Silent-accept escape hatch: if the parse result carries a
   :reject-kind and the handler was configured to swallow that kind
   (via :silently-accept / :compat :permissive), return a synthetic
   success tag instead of an error. Lets Hibernate/Odoo/Alembic-class
   clients boot cleanly against a Datahike-backed PG without each
   emitting its own \"IGNORE ERRORS\" try/catch."
  [ctx parsed]
  (let [{:keys [silently-accept tx-state]} ctx
        msg (:message parsed)
        kind (:reject-kind parsed)
        ;; `vector` is a built-in compatibility surface here even though it
        ;; is an extension in PostgreSQL. Migration tools conventionally run
        ;; CREATE EXTENSION IF NOT EXISTS vector before using the type; make
        ;; that exact declaration idempotent in strict mode. Other extensions
        ;; retain the configured strict/permissive policy.
        vector-extension-if-not-exists?
        (and (= :create-extension kind)
             (boolean (re-matches
                       #"(?is)\s*create\s+extension\s+if\s+not\s+exists\s+(?:\"vector\"|vector)\s*;?\s*"
                       (:sql ctx))))]
    (if (or vector-extension-if-not-exists?
            (and kind (contains? silently-accept kind)))
      (empty-result (or (:reject-tag parsed) "OK"))
      (let [code (or (:sqlstate parsed)
                     (errors/classify-message msg)
                     "XX000")]
        ;; Parse-time errors abort the surrounding tx the same way
        ;; execute-time errors do — otherwise the next stmt sees a
        ;; "live" tx instead of the canonical 25P02
        ;; in_failed_sql_transaction state.
        (when (:in-tx? @tx-state)
          (swap! tx-state assoc :aborted? true))
        (let [^PgWireServer$QueryResult result (error-result msg code)]
          (if-let [fields (:error-fields parsed)]
            (.withErrorFields result fields)
            result))))))

(defn- columns-from-schema
  "When `COPY t FROM stdin` is invoked WITHOUT an explicit column
   list, derive the column names in TABLE DECLARATION order — PG
   assigns incoming fields positionally by attnum. The alphabetical
   fallback this replaces silently shifted every column of pgbench's
   list-free COPY (bbalance sorts before bid, so all branches loaded
   with bid=0 and tellers hit spurious NOT NULL violations).
   Declaration order comes from pgs/column-info (schema entity-id
   order when a db is supplied); the sorted set remains as the final
   fallback when the table can't be derived."
  ([schema ns] (columns-from-schema schema ns nil))
  ([schema ns db]
   (or (when-let [cols (seq (pgs/column-info schema ns db))]
         (->> cols
              (map :name)
              (remove #(or (= "db_id" %) (= "db-row-exists" %)))
              vec
              not-empty))
       (->> schema
            keys
            (filter keyword?)
            (filter #(= ns (namespace %)))
            (remove #(= "db-row-exists" (name %)))
            (mapv name)
            sort
            vec))))

(defn- start-copy-in!
  "Validate a COPY destination and install the COPY-IN session on
   `:copy-state`. Returns the resolved column names.

   Where the data then comes from is the caller's business: the wire
   layer streams it as CopyData frames, and `COPY ... FROM 'file'`
   reads it off disk. Both then drive `copy-feed-chunk!`/`copy-finish!`."
  [ctx parsed]
  (let [{:keys [schema copy-state conn tx-state]} ctx
        {:keys [table columns options]} parsed
        ns table
        db-now (when conn
                 (if (:in-tx? @tx-state)
                   (:speculative-db @tx-state)
                   (d/db conn)))
        current-schema (or (some-> db-now :schema) schema)
        table-exists? (some (fn [ident]
                              (and (keyword? ident)
                                   (= ns (namespace ident))))
                            (keys current-schema))
        available-columns (columns-from-schema current-schema ns db-now)
        ;; An INHERITED column's values live under the ANCESTOR's
        ;; attribute, so `(keyword ns column)` names nothing: `COPY emp`
        ;; (which inherits name/age/location from person) failed on its
        ;; first field. The column list already knows the attribute --
        ;; carry it rather than rebuilding the name.
        column-attrs (into {}
                           (map (juxt :name :attr))
                           (pgs/column-info current-schema ns db-now))
        ;; A row belongs to every ancestor as well as to the table it was
        ;; copied into -- that is how the parent sees it. INSERT has
        ;; always set those markers; COPY set only its own.
        ancestor-markers (when-not (inheritance/physical? db-now ns)
                           (mapv pgs/row-marker-attr (sql-ctx/inheritance-ancestors db-now ns)))
        col-names (or columns available-columns)
        unknown-columns (seq (remove (set available-columns) col-names))]
    (when-not table-exists?
      (throw (errors/pg-error :undefined-table {:table table})))
    (when unknown-columns
      ;; Validate before entering COPY-IN mode. Deferring this until the
      ;; first data chunk let Datahike's raw "Bad entity attribute" escape
      ;; as XX000 instead of PostgreSQL's undefined-column error.
      (throw (errors/pg-error :undefined-column
                              {:column (first unknown-columns)})))
    ;; A generated column cannot be COPYed into -- its value is the
    ;; expression's, and COPY has no DEFAULT spelling to stand aside
    ;; with. PostgreSQL's own code for this is 42P10, not the 428C9 that
    ;; INSERT and UPDATE raise, and it is checked here for the same
    ;; reason as the unknown column: before the connection enters COPY
    ;; mode, or psql consumes the following SQL as row data.
    (when-let [gen (let [plan (row-constraint-plan db-now table)
                         gens (into #{} (comp (filter :generated) (map :name))
                                    (:columns plan))]
                     (first (filter gens col-names)))]
      (throw (ex-info (str "column \"" gen "\" is a generated column")
                      {:sqlstate "42P10"
                       :error :invalid-column-reference
                       :detail "Generated columns cannot be used in COPY."})))
    (when (empty? col-names)
      (throw (ex-info (str "no columns found for COPY into \"" table "\"")
                      {:error :undefined-table :table table})))
    (let [format (:format options)
          decoder-ns (case format
                       :text 'datahike.pg.sql.copy.text-format
                       :csv  'datahike.pg.sql.copy.csv-format)
          _ (require decoder-ns)
          make-fn      (resolve (symbol (str decoder-ns) "make-decoder"))
          step-fn      (resolve (symbol (str decoder-ns) "decode-step"))
          finalize-fn  (resolve (symbol (str decoder-ns) "decode-finalize"))
          decoder      (make-fn (assoc options :columns col-names))]
      (let [constraint-plan
            (row-constraint-plan db-now table)
            sequence-defaults (stmt/insert-sequence-defaults db-now table)
            ;; Identity generation can be represented by the durable sequence
            ;; catalog without a :pg/default-kind datom. Normalize it into the
            ;; same physical-column plan once, before processing any rows.
            constraint-plan
            (update constraint-plan :columns
                    (fn [specs]
                      (mapv (fn [{:keys [attr default] :as spec}]
                              (if (or default
                                      (nil? (get sequence-defaults attr)))
                                spec
                                (assoc spec :default
                                       [:nextval nil (get sequence-defaults attr)])))
                            specs)))]
        (reset! copy-state
                {:decoder         decoder
                 :decode-step-fn  step-fn
                 :decode-finalize-fn finalize-fn
                 :columns         col-names
                 :column-attrs    column-attrs
                 :ns              ns
                 :table           table
                 :row-marker      (let [marker (pgs/row-marker-attr table)]
                                    (when (contains? (dbi/-schema db-now) marker)
                                      marker))
                 :ancestor-markers ancestor-markers
                 :tempid-prefix   (str "copy-" (java.util.UUID/randomUUID) "-row-")
                 ;; The handler a BEFORE ROW trigger's body runs its own
                 ;; statements through. It has to be captured HERE: the
                 ;; COPY data arrives in later protocol messages, so by
                 ;; the time a row is processed `*statement-handler*` is
                 ;; no longer bound and `trigger-handler!` refuses with
                 ;; "a trigger on \"t\" cannot run in this context".
                 :statement-handler params/*statement-handler*
                 :row-execute     params/*row-execute*
                 :catalog-basis   (catalog-basis/capture db-now)
               ;; A transaction may have its own speculative DDL, so retain a
               ;; second basis for the durable branch.  Checking both before
               ;; evaluating a batch prevents an already-stale COPY from
               ;; consuming sequence defaults while still allowing COPY of a
               ;; table created earlier in this BEGIN.
                 :durable-catalog-basis (catalog-basis/capture (d/db conn))
                 :constraint-plan constraint-plan
                 :unique-specs    (plain-unique-specs db-now table constraint-plan)
                 :unique-lookup   (unique-constraints/conflict-lookup db-now table)
                 :speculative-db  db-now
                 :tx-data         []
                 :tempids         {}
                 :local-sequence-op-offset (count (:tx-buffer @tx-state))
                 :rows-processed  0
                 :pending-rows    []
                 :pending-unique  #{}
                 :batch-size      1000
                 ;; COPY remains one SQL statement even though pgwire invokes
                 ;; us once per CopyData frame. Preserve stable-expression,
                 ;; cancellation, and timeout context across those callbacks.
                 :statement-time  params/*statement-time*
                 :transaction-time datetime-in/*transaction-time*
                 :regoid-search-path (effective-search-path (:session-state ctx))
                 :regoid-database-name (:db-name @(:session-state ctx))
                 :regoid-temp-tables (:temp-tables ctx)
                 :scalar-subquery-cache params/*scalar-subquery-cache*
                 :cancel          params/*cancel*
                 :deadline-nanos  (let [timeout-ms (:statement-timeout
                                                    @(:session-state ctx))]
                                    (when (and timeout-ms (pos? timeout-ms))
                                      (+ (System/nanoTime)
                                         (* 1000000 (long timeout-ms)))))
                 :utf8-tail       (byte-array 0)
                 :error           nil}))
      col-names)))

(defn- exec-copy-from-stdin
  "Initialise a COPY-IN session and return a QueryResult signalling
   `copyInMode`. The wire layer reads that and emits CopyInResponse,
   then routes subsequent CopyData/CopyDone/CopyFail messages to
   the QueryHandler reify's copyChunk/copyComplete/copyAbort
   methods (which read the session out of `:copy-state`)."
  [ctx parsed]
  (let [col-names (start-copy-in! ctx parsed)
        r (PgWireServer$QueryResult/empty "COPY 0")]
    (.withCopyInMode r (count col-names))
    r))

(defn- copy-flush-batch!
  "Validate one bounded COPY executor batch against a private snapshot.

   This is deliberately NOT a durable commit boundary.  PostgreSQL also
   flushes bounded COPY executor buffers, but the complete statement remains
   one transaction.  Materialized rows accumulate for one publication at
   CopyDone (or in the surrounding explicit transaction's buffer)."
  [ctx]
  (let [{:keys [copy-state tx-state]} ctx
        s @copy-state
        rows (:pending-rows s)]
    (when (and (seq rows) (nil? (:error s)))
      (try
        (let [db-now (:speculative-db s)
              _ (assert-catalog-current! (:catalog-basis s) db-now)
              available (columns-from-schema (:schema db-now) (:ns s) db-now)
              _ (when (empty? available)
                  ;; A multi-statement simple query can currently reach COPY
                  ;; data after a later DROP. Report the vanished relation
                  ;; explicitly rather than leaking Datahike schema internals.
                  (throw (errors/pg-error :undefined-table
                                          {:table (:table s)})))
              ;; Strip NULLs only for Datahike storage. Publication still
              ;; needs them to distinguish supplied NULLs from defaults.
              storage-rows (mapv #(into {} (remove (comp nil? val)) %) rows)
              ;; nextval-for-tx! buffers reservations for a sequence created
              ;; inside the surrounding transaction.  Mirror just those new
              ;; operations into COPY's private snapshot; otherwise publishing
              ;; the COPY snapshot would overwrite the locally advanced
              ;; sequence state at CopyDone.
              local-sequence-ops
              (when (:in-tx? @tx-state)
                (->> (drop (:local-sequence-op-offset s)
                           (:tx-buffer @tx-state))
                     (filter direct-sequence-value-write?)
                     vec))
              spec-report (dc/with db-now (into local-sequence-ops storage-rows))
              _ (unique-constraints/validate-report! spec-report)]
          (swap! copy-state #(-> %
                                 (assoc :pending-rows [])
                                 (assoc :pending-unique #{})
                                 (assoc :speculative-db (:db-after spec-report)
                                        :unique-lookup (unique-constraints/conflict-lookup
                                                        (:db-after spec-report) (:table s)))
                                 (assoc :local-sequence-op-offset
                                        (count (:tx-buffer @tx-state)))
                                 (update :tx-data into rows)
                                 (update :tempids merge (:tempids spec-report))
                                 (update :rows-processed + (count rows)))))
        (catch Throwable e
          ;; Latch the original throwable so CopyDone can preserve SQLSTATE.
          ;; Later chunks are ignored, which also preserves volatile/default
          ;; cutoff after the first rejected source row.
          (swap! copy-state assoc :error e :pending-rows []))))))

(defn- copy-process-rows!
  "Prepare decoded rows completely in source order, then append the already
   materialized candidates to the bounded speculative executor batch."
  [ctx rows]
  (let [{:keys [conn copy-state schema tx-state session-state]} ctx
        nextval-resolver (partial session-nextval! conn tx-state session-state)
        copy-db (:speculative-db @copy-state)
        schema (stmt/enrich-schema-with-pg-array-meta
                (or (:schema copy-db) schema) copy-db)
        {:keys [columns column-attrs ns row-marker ancestor-markers
                batch-size tempid-prefix]} @copy-state
        attr-of (fn [column] (or (get column-attrs column) (keyword ns column)))]
    (doseq [row rows]
      (when-not (:error @copy-state)
        (try
          (let [s @copy-state
                db-now (:speculative-db s)
                _ (check-copy-interrupt! s)
                ;; Check the live catalog before coercion/default evaluation.
                ;; A stale statement must not consume a sequence reservation.
                _ (assert-catalog-current! (:durable-catalog-basis s) (d/db conn))
                _ (assert-catalog-current! (:catalog-basis s) db-now)
                next-idx (-> s :rows-processed (+ (count (:pending-rows s))))
                constraint-plan (:constraint-plan s)
                column-defaults
                (into {}
                      (map (juxt :attr :default))
                      (:columns constraint-plan))
                column-default-asts
                (into {}
                      (keep (fn [{:keys [attr default-ast]}]
                              (when default-ast [attr default-ast])))
                      (:columns constraint-plan))
                ;; PostgreSQL's format parser identifies every raw DEFAULT
                ;; marker before it invokes any column input function. Thus a
                ;; marker targeting a column without a default wins over an
                ;; earlier coercion error or sequence reservation in the row.
                _ (doseq [[column raw] (map vector columns row)
                          :when (copy/default-sentinel? raw)
                          :let [attr (attr-of column)]
                          :when (nil? (get column-defaults attr))]
                    (throw (ex-info
                            "unexpected default marker in COPY data"
                            {:error :bad-copy-format
                             :sqlstate "22P04"
                             :table (:table s)
                             :column column
                             :detail (str "Column \"" column
                                          "\" has no default value.")})))
                ;; The raw-field parser above only considers expected fields
                ;; for DEFAULT markers. Once that pass succeeds PostgreSQL
                ;; reports short/wide rows, so a marker in an expected prefix
                ;; wins while a marker solely in excess input remains data.
                _ (when-not (= (count row) (count columns))
                    (throw (ex-info
                            (if (> (count row) (count columns))
                              "extra data after last expected column"
                              (str "missing data for column \""
                                   (nth columns (count row)) "\""))
                            {:error :bad-copy-format
                             :sqlstate "22P04"
                             :row (inc next-idx)
                             :expected-columns (count columns)
                             :actual-columns (count row)})))
                resolve-value #(params/resolve-nextvals! % nextval-resolver)
                ;; PostgreSQL processes supplied fields in COPY column-list
                ;; order. A DEFAULT marker therefore executes at this point,
                ;; before coercion (or failure) of the next supplied field.
                entity
                (reduce
                 (fn [candidate [column raw]]
                   (params/check-cancel!)
                   (let [attr (attr-of column)]
                     (cond
                       (copy/null-sentinel? raw)
                       (assoc candidate attr nil)

                       (copy/default-sentinel? raw)
                       (if-let [default (get column-defaults attr)]
                         (let [resolved (materialize-column-default
                                         default resolve-value
                                         (get column-default-asts attr)
                                         #(row-eval/default-value % schema db-now))
                               coerced (when (some? resolved)
                                         (#'stmt/coerce-insert-value
                                          resolved attr schema db-now))]
                           (assoc candidate attr coerced))
                         (throw (ex-info
                                 "unexpected default marker in COPY data"
                                 {:error :bad-copy-format
                                  :sqlstate "22P04"
                                  :table (:table s)
                                  :column column
                                  :detail (str "Column \"" column
                                               "\" has no default value.")})))

                       :else
                       (assoc candidate attr
                              (copy/coerce-field
                               raw attr schema)))))
                 (reduce (fn [e m] (if (get schema m) (assoc e m true) e))
                         (cond-> {:db/id (str tempid-prefix next-idx)}
                           row-marker (assoc row-marker true))
                         ancestor-markers)
                 (map vector columns row))
                candidate (materialize-insert-candidate
                           entity constraint-plan db-now resolve-value)
                ;; COPY FROM should run the table's BEFORE ROW INSERT
                ;; triggers (CopyFrom calls ExecBRInsertTriggers per
                ;; row) and it runs none. Firing them here is not
                ;; enough: with `:statement-handler` captured at COPY
                ;; start the body DOES run and its rewrite of NEW does
                ;; take, but any statement the body itself issues is
                ;; lost -- an audit `INSERT INTO log` inside the trigger
                ;; vanished -- because COPY batches onto its own basis
                ;; and the nested write is not part of it. Silently
                ;; losing a trigger's writes is worse than not firing,
                ;; so this stays off until the COPY batch model carries
                ;; them. See doc/review-backlog.md.
                seen (validate-plain-candidate-unique!
                      db-now (:table s) (:unique-specs s) (:unique-lookup s)
                      (:pending-unique s #{}) candidate)]
            (swap! copy-state
                   #(-> %
                        (update :pending-rows conj candidate)
                        (assoc :pending-unique seen)))
            (when (>= (count (:pending-rows @copy-state)) batch-size)
              (copy-flush-batch! ctx)))
          (catch Throwable e
            (swap! copy-state assoc :error e :pending-rows [])))))))

(declare copy-next-slice-end)

(defn- copy-process-chars!
  "Feed decoded characters to the format parser without allowing a later
   physical row to get ahead of an earlier row's defaults or constraints."
  [{:keys [copy-state] :as ctx} ^String chunk]
  (loop [start 0]
    (when (and (< start (.length chunk))
               (nil? (:error @copy-state)))
      (let [current @copy-state
            decoder (:decoder current)
            end (long (copy-next-slice-end decoder chunk start))
            step-fn (:decode-step-fn current)
            [d' rows _eod?] (step-fn decoder (subs chunk start end))]
        (swap! copy-state assoc :decoder d')
        (when (seq rows)
          (copy-process-rows! ctx rows))
        (recur end)))))

(defn- with-copy-execution-context
  [copy-session f]
  (binding [regoid/*db* (:speculative-db copy-session)
            regoid/*relation-db* (:speculative-db copy-session)
            regoid/*search-path* (or (:regoid-search-path copy-session) ["$user" "public"])
            regoid/*relation-provider* catalog/relation-identity
            regoid/*relation-cache* (atom nil)
            regoid/*database-name* (or (:regoid-database-name copy-session) "datahike")
            regoid/*temp-tables* (:regoid-temp-tables copy-session)
            params/*statement-time* (:statement-time copy-session)
            params/*row-execute* (:row-execute copy-session)
            datetime-in/*transaction-time* (:transaction-time copy-session)
            params/*scalar-subquery-cache* (:scalar-subquery-cache copy-session)
            params/*cancel* (:cancel copy-session)]
    (f)))

(defn- copy-write-operations
  [table unique-plan column-plan rows]
  (when (seq rows)
    ;; COPY has INSERT semantics even when Datahike would upsert on a
    ;; unique identity. Check the keys against the writer's DB first.
    (into [[:db.fn/call
            (fresh-insert-fn
             (fn [txdb]
               (let [specs (plain-unique-specs txdb table unique-plan)
                     lookup (unique-constraints/conflict-lookup txdb table)]
                 (reduce (fn [seen row]
                           (validate-plain-candidate-unique!
                            txdb table specs lookup seen row))
                         #{} rows))
               []))]]
          (column-constraint-operations rows table column-plan))))

(defn- publish-copy!
  "Publish a completely validated COPY exactly once.

   In autocommit this is one durable Datahike transaction.  Inside BEGIN the
   rows join the ordinary speculative database and commit buffer, so later
   statements see them and ROLLBACK discards them."
  [{:keys [conn copy-state tx-state]}]
  (let [{:keys [tx-data table catalog-basis speculative-db tempids
                constraint-plan]} @copy-state
        ;; PostgreSQL implements immediate FKs as queued AFTER ROW triggers
        ;; and drains them after COPY has consumed the input.  Checking here,
        ;; against the completed private snapshot, therefore permits a child
        ;; in an early executor batch to reference a parent in a later one.
        _ (doseq [row tx-data]
            (row-constraints/validate-mutation!
             speculative-db table row constraint-plan {}
             (row-eval/check-fn speculative-db)
             nil))
        column-plan (row-constraint-plan speculative-db table)
        build-operations #(copy-write-operations table constraint-plan column-plan %)
        replay (replay-insert-ids speculative-db (:eid->tempid @tx-state)
                                  column-plan tx-data build-operations true)
        commit-tx-data (guard-catalog-tx
                        (if replay [replay] (build-operations tx-data))
                        catalog-basis)]
    ;; Constraint/default work above can itself be substantial for a large
    ;; statement. Recheck immediately before the one visible publication.
    (check-copy-interrupt! @copy-state)
    (if (:in-tx? @tx-state)
      (swap! tx-state
             (fn [ts]
               (-> ts
                   (update :tx-buffer into commit-tx-data)
                   (assoc :speculative-db speculative-db)
                   (update :eid->tempid merge
                           (into {} (keep (fn [[tid eid]]
                                            (when (string? tid) [eid tid])))
                                 tempids)))))
      (when (seq tx-data)
        (transact-recorded! conn commit-tx-data)))))

(defn- copy-feed-chunk!
  "Decode one COPY-IN byte chunk and run its rows through the pipeline.

   Shared by the wire layer's CopyData callback and server-side
   `COPY ... FROM 'file'`: those differ only in where the bytes come
   from, and the difference stopped there once this stopped being
   inlined in the QueryHandler reify.

   Errors are latched on `:copy-state` rather than thrown, because the
   COPY-IN sub-protocol must stay in COPY mode until CopyDone."
  [{:keys [copy-state] :as ctx} ^bytes chunk-bytes]
  (when-let [s @copy-state]
    (when-not (:error s)
      (try
        (with-copy-execution-context
          s
          (fn []
            (check-copy-interrupt! s)
            (let [[chunk tail encoding-error]
                  (decode-copy-utf8 (:utf8-tail s) chunk-bytes false)]
              (swap! copy-state assoc :utf8-tail tail)
              (copy-process-chars! ctx chunk)
              (when (and encoding-error
                         (nil? (:error @copy-state))
                         (not (get-in @copy-state [:decoder :eod?])))
                (swap! copy-state assoc :error encoding-error)))))
        (catch Throwable e
          (swap! copy-state assoc :error e :pending-rows []))))))

(defn- copy-finish!
  "Flush the decoder's tail, publish the accumulated rows, and return the
   `COPY n` QueryResult (or a classified error). Ends the session either
   way — `:copy-state` is nil afterwards."
  [{:keys [copy-state tx-state] :as ctx}]
  (let [s @copy-state]
    (if (nil? s)
      (PgWireServer$QueryResult/empty "COPY 0")
      (with-copy-execution-context
        s
        (fn []
          (when-not (:error @copy-state)
            (try
              (check-copy-interrupt! s)
              (let [[tail-text tail encoding-error]
                    (decode-copy-utf8 (:utf8-tail s) (byte-array 0) true)]
                (swap! copy-state assoc :utf8-tail tail)
                (copy-process-chars! ctx tail-text)
                (when (and encoding-error
                           (nil? (:error @copy-state))
                           (not (get-in @copy-state [:decoder :eod?])))
                  (swap! copy-state assoc :error encoding-error)))
              (catch Throwable e
                (swap! copy-state assoc :error e))))
          (let [current @copy-state
                finalize-fn (:decode-finalize-fn current)
                final-result (when-not (:error current)
                               (try
                                 (finalize-fn (:decoder current))
                                 (catch Throwable e
                                   (swap! copy-state assoc :error e)
                                   nil)))
                [final-rows _eod?] final-result]
            (when (and (nil? (:error @copy-state)) (seq final-rows))
              (copy-process-rows! ctx final-rows))
            (try
              (copy-flush-batch! ctx)
              (when-let [e (:error @copy-state)]
                (throw e))
              (publish-copy! ctx)
              (let [processed (:rows-processed @copy-state)]
                (reset! copy-state nil)
                (PgWireServer$QueryResult/empty (str "COPY " processed)))
              (catch Throwable e
                (let [processed (:rows-processed @copy-state)]
                  (when (:in-tx? @tx-state)
                    (swap! tx-state assoc :aborted? true))
                  (reset! copy-state nil)
                  (classified-error
                   (str "COPY failed after processing " processed " rows: ")
                   e))))))))))

(defn- copy-file-error
  "Shape an unopenable COPY file the way `copyfrom.c` does.

   PostgreSQL reports it through `errcode_for_file_access`, so the
   SQLSTATE names the reason rather than COPY: ENOENT is 58P01
   (undefined_file), EACCES is 42501 (insufficient_privilege), and
   anything else is 58030 (io_error). It opens the file before it stats
   it, so a directory -- which opens fine on Linux -- is a separate
   42809 with no hint.

   The hint is attached for exactly the two errnos PG attaches it to:
   it exists to point a confused client at psql's `\\copy`, which is
   only the answer when the server could not see the file at all."
  [^String path]
  (let [file (java.io.File. path)]
    (cond
      (.isDirectory file)
      (ex-info (str "\"" path "\" is a directory")
               {:sqlstate "42809" :error :wrong-object-type})

      (or (not (.exists file)) (not (.canRead file)))
      (let [missing? (not (.exists file))]
        (ex-info (str "could not open file \"" path "\" for reading: "
                      (if missing?
                        "No such file or directory"
                        "Permission denied"))
                 {:sqlstate (if missing? "58P01" "42501")
                  :error :io-error
                  :hint (str "COPY FROM instructs the PostgreSQL server "
                             "process to read a file. You may want a "
                             "client-side facility such as psql's \\copy.")}))

      :else
      (ex-info (str "could not read file \"" path "\"")
               {:sqlstate "58030" :error :io-error}))))

(defn- exec-copy-from-file
  "Execute server-side `COPY t [(cols)] FROM 'file' [WITH (...)]`.

   The file is read by the server process, not the client -- which is
   why PostgreSQL restricts this form to superusers and the
   `pg_read_server_files` role, and why STDIN exists as the
   unprivileged spelling. We do not model that separation.

   A relative path is not rejected: PostgreSQL resolves one against its
   data directory and lets the open fail, so the error a client sees is
   `could not open file` either way. (`relative path not allowed` is a
   COPY *TO* rule.) Ours resolves against the server's working
   directory, which is the same promise -- somewhere the server, not
   the client, can see.

   Everything after the bytes is the STDIN path: the same decoder, the
   same constraint and default handling, the same `COPY n` tag."
  [{:keys [copy-state] :as ctx} parsed]
  (let [^String path (get-in parsed [:target :file])
        file (java.io.File. path)]
    ;; Fail before installing the COPY session, so a bad path leaves no
    ;; half-open COPY behind on the connection.
    (when-not (and (.exists file) (.canRead file) (not (.isDirectory file)))
      (throw (copy-file-error path)))
    (start-copy-in! ctx parsed)
    (try
      (with-open [in (java.io.FileInputStream. file)]
        (let [buf (byte-array 65536)]
          (loop []
            (let [n (.read in buf)]
              (when (pos? n)
                (copy-feed-chunk! ctx (java.util.Arrays/copyOf buf n))
                ;; A failed row latches on :copy-state; stop reading the
                ;; file rather than decode megabytes we will discard.
                (when (nil? (:error @copy-state))
                  (recur)))))))
      (catch java.io.IOException _
        (reset! copy-state nil)
        (throw (copy-file-error path))))
    (copy-finish! ctx)))

(defn- copy-to-lines
  "Run the SELECT a COPY TO reads from and encode its rows.

   The rows come back from the ordinary statement path already
   rendered as text -- the same strings a DataRow would carry -- so
   COPY TO agrees with SELECT by construction rather than by having a
   second renderer that has to be kept in step with the first.

   Returns [column-names lines row-count]. The header, when asked for,
   is encoded like any other row except that FORCE_QUOTE does not
   apply to it, which is what `copyto.c` does."
  [ctx parsed]
  (let [{:keys [options columns table logical-target query ns]} parsed
        logical-table (or logical-target table)
        db (if (:in-tx? @(:tx-state ctx))
             (:speculative-db @(:tx-state ctx))
             (d/db (:conn ctx)))
        relation (when-not query
                   (or (catalog-objects/object-by-storage-name db table)
                       (catalog-objects/object-by-identity db catalog-objects/pg-class-oid
                                                           catalog-objects/public-namespace-oid table)))
        _ (when (= :view (:datahike.pg.object/kind relation))
            (throw (ex-info (str "cannot copy from view \"" logical-table "\"")
                            {:sqlstate "42809" :error :wrong-object-type
                             :hint "Try the COPY (SELECT ...) TO variant."})))
        ;; `CopyGetAttnums` excludes generated columns from the IMPLICIT
        ;; column list, for COPY TO as well as COPY FROM, so `COPY t TO`
        ;; emits only the ordinary ones -- and its output can therefore
        ;; be read back by `COPY t FROM`, which refuses them. `SELECT *`
        ;; includes them, so the implicit list has to be spelled out.
        ;; Naming one explicitly is 42P10, the same error
        ;; `start-copy-in!` already raises for COPY FROM.
        table-columns (when-not query (:columns (row-constraint-plan db table)))
        gen-cols (into #{} (comp (filter #(or (:generated %) (:publisher-generated? %))) (map :name))
                       table-columns)
        _ (when-let [gen (first (filter gen-cols columns))]
            (throw (ex-info (str "column \"" gen "\" is a generated column")
                            {:sqlstate "42P10"
                             :error :invalid-column-reference
                             :detail "Generated columns cannot be used in COPY."})))
        columns (if (and (empty? columns) (seq gen-cols))
                  (into [] (comp (map :name) (remove gen-cols)) table-columns)
                  columns)
        sql (or query
                (str "SELECT "
                     (if (seq columns) (str/join ", " (map dump/quote-ident columns)) "*")
                     " FROM " (when ns (str (dump/quote-ident ns) "."))
                     (dump/quote-ident logical-table)))
        ;; Through `*statement-handler*`, not the handler directly: the
        ;; caller's `*cached-parsed*` is still in scope here, so a bare
        ;; `.execute` re-runs the OUTER plan -- this COPY -- and
        ;; recurses until the stack ends. Exactly the failure
        ;; `nested-executor` was written for, one caller later.
        ^PgWireServer$QueryResult r
        (if-let [run params/*statement-handler*]
          (run sql [] [])
          (.execute ^PgWireServer$QueryHandler (:handler ctx) sql))]
    (when (.error r)
      (throw (ex-info (.error r)
                      {:sqlstate (or (.sqlstate r) "XX000")
                       :error :copy-to-query})))
    (let [col-names (vec (.columnNames r))
          rows (.rows r)
          lines (mapv (fn [row] (copy-out/row-line (vec row) col-names options))
                      rows)]
      [col-names
       (if (= :true (:header options))
         (into [(copy-out/row-line col-names col-names
                                   (assoc options :force-quote nil))]
               lines)
         lines)
       (alength rows)])))

(defn- exec-copy-to
  "Execute `COPY {t [(cols)] | ( query )} TO {STDOUT | 'file'} [WITH (...)]`.

   STDOUT hands the encoded lines to the wire layer, which emits the
   COPY-OUT exchange; a file is written here. Unlike COPY FROM,
   PostgreSQL does reject a relative path for COPY TO outright rather
   than resolving it -- writing somewhere surprising is worse than
   failing to read from one."
  [ctx parsed]
  (let [{:keys [target options query]} parsed
        file (when-let [path (:file target)] (java.io.File. ^String path))]
    (when file
      (assert-database-writable! "COPY TO file"))
    (when (= :binary (:format options))
      (throw (ex-info "COPY BINARY is not supported by datahike pgwire"
                      {:error :feature-not-supported :feature "COPY BINARY"})))
    (when (and file (not (.isAbsolute ^java.io.File file)))
      (throw (ex-info "relative path not allowed for COPY to file"
                      {:sqlstate "42602" :error :invalid-name})))
    (when query (copy/validate-query! query))
    (let [[col-names lines n] (copy-to-lines ctx parsed)]
      (if (= :stdout target)
        (doto (PgWireServer$QueryResult/empty (str "COPY " n))
          (.withCopyOutMode (into-array String lines) (count col-names)))
        (let [^String path (:file target)]
          (try
            (with-open [w (java.io.BufferedWriter.
                           (java.io.OutputStreamWriter.
                            (java.io.FileOutputStream. file)
                            java.nio.charset.StandardCharsets/UTF_8))]
              (doseq [^String line lines]
                (.write w line)
                (.write w "\n")))
            (catch java.io.IOException e
              (throw (ex-info (str "could not open file \"" path "\" for writing: "
                                   (.getMessage e))
                              {:sqlstate "58030" :error :io-error
                               :hint (str "COPY TO instructs the PostgreSQL "
                                          "server process to write a file. You "
                                          "may want a client-side facility such "
                                          "as psql's \\copy.")}))))
          (PgWireServer$QueryResult/empty (str "COPY " n)))))))

(defn- copy-decoder-awaits-cr-lookahead? [decoder]
  (let [^StringBuilder buf (:line-buf decoder)
        n (when buf (.length buf))]
    (and (pos? (long (or n 0)))
         (= \return (.charAt buf (dec n))))))

(defn- copy-next-slice-end
  "Choose the next decoder boundary without letting a second source row run
   ahead. A CR needs one character of lookahead to distinguish CRLF from bare
   CR; when the previous call deferred it, feed exactly that one character."
  [decoder ^String chunk start]
  (let [n (.length chunk)]
    (if (copy-decoder-awaits-cr-lookahead? decoder)
      (min n (inc start))
      (loop [i start]
        (if (>= i n)
          n
          (case (.charAt chunk i)
            \newline (inc i)
            \return (min n (+ i 2))
            (recur (inc i))))))))

(def ^:private temp-table-prefix catalog-basis/temp-object-prefix)

(defn- temp-storage-name [session-id logical-name]
  (str temp-table-prefix (str/replace session-id "-" "") "_" logical-name))

(defn- visible-session-schema
  "Return a SQL-facing schema where this session's physical temp namespaces
   appear under their logical names and every other temp namespace is hidden.
   An owned temp table also shadows a permanent table of the same name."
  [schema temp-tables db]
  (let [logical->physical @temp-tables
        physical->logical (clojure.set/map-invert logical->physical)
        shadowed (set (keys logical->physical))
        hints (pgs/schema-hints db)]
    (reduce-kv
     (fn [visible ident props]
       (if-not (keyword? ident)
         (assoc visible ident props)
         (let [table (when ident (namespace ident))]
           (cond
             (contains? physical->logical table)
             (let [hint (get hints ident)]
               (assoc visible
                      (keyword (get physical->logical table) (name ident))
                      (cond-> props
                        (:pg-type hint) (assoc :pg/type (:pg-type hint)))))

             (and table (str/starts-with? table temp-table-prefix))
             visible

             (contains? shadowed table)
             visible

             :else
             (assoc visible ident props)))))
     (with-meta (empty schema)
       (assoc (meta schema) ::pgs/physical-table-names logical->physical))
     schema)))

(defn- table-reference-key? [k]
  (and (keyword? k)
       (or (= k :ns)
           (= k :inherits)
           (= k :seq-name)
           (= k :catalog-target-name)
           (str/includes? (name k) "table"))))

(defn- physicalize-temp-parse
  "Rewrite a SQL parse from session-visible temp names to the unique physical
   namespaces stored in Datahike. Literal strings are left alone; only schema
   keywords and structural table-name fields are rewritten."
  [parsed temp-tables session-id db]
  (let [logical (:table-name parsed)
        new-temp? (and (:temp? parsed)
                       logical
                       (not (contains? @temp-tables logical)))
        ;; Parsing must not make a prepared CREATE TEMP visible. Use a local
        ;; candidate mapping; exec-ddl-create publishes it only after success.
        logical->physical (cond-> @temp-tables
                            new-temp? (assoc logical
                                             (temp-storage-name session-id logical)))
        rewrite-name #(get logical->physical % %)
        new-sequences (set (map #(str logical "_" % "_seq") (:identity-cols parsed)))
        sequence-names (concat
                        new-sequences
                        (when (get (:schema db) :__seq__/name)
                          (map first (d/q '{:find [?name]
                                            :where [[?e :__seq__/name ?name]]} db))))
        sequence-mapping
        (into {}
              (for [[logical physical] logical->physical
                    sequence-name sequence-names
                    :let [physical-prefix (str physical "_")
                          logical-prefix (str logical "_")]
                    :when (or (str/starts-with? sequence-name physical-prefix)
                              (and new-temp? (contains? new-sequences sequence-name)
                                   (str/starts-with? sequence-name logical-prefix)))]
                (if (str/starts-with? sequence-name physical-prefix)
                  [(str logical-prefix (subs sequence-name (count physical-prefix))) sequence-name]
                  [sequence-name (str physical-prefix (subs sequence-name (count logical-prefix)))])))
        rewritten-maps (java.util.IdentityHashMap.)
        rewritten
        (letfn [(rewrite [x]
                  (cond
                    ;; ParamRef and other translator records deliberately do
                    ;; not implement empty; they also contain no schema attrs.
                    (record? x) x

                    (and (keyword? x)
                         (contains? logical->physical (namespace x)))
                    (keyword (rewrite-name (namespace x)) (name x))

                    (map? x)
                    (if (.containsKey rewritten-maps x)
                      (.get rewritten-maps x)
                      (let [result (reduce-kv
                                    (fn [m k v]
                                      (let [v (rewrite v)]
                                        (assoc m (rewrite k)
                                               (cond
                                                 (and (string? v)
                                                      (contains? #{:seq-name :__seq__/name :pg/default-arg :pg/default-value} k)
                                                      (contains? sequence-mapping v))
                                                 (get sequence-mapping v)

                                                 (and (string? v) (table-reference-key? k))
                                                 (rewrite-name v)

                                                 (and (sequential? v) (table-reference-key? k))
                                                 (mapv #(if (string? %) (rewrite-name %) %) v)

                                                 (= k :table-aliases)
                                                 (update-vals v rewrite-name)

                                                 :else v))))
                                    (empty x) x)]
                        (.put rewritten-maps x result)
                        result))

                    (vector? x) (mapv rewrite x)
                    (set? x) (into (empty x) (map rewrite) x)
                    (list? x) (with-meta (apply list (map rewrite x)) (meta x))
                    (seq? x) (doall (map rewrite x))
                    :else x))]
          (rewrite parsed))
        ;; Session-local rows must not survive in the historical indexes.
        ;; Besides matching PostgreSQL's temp-table lifetime, this lets close
        ;; retract the rows and their schema even when the database otherwise
        ;; keeps history.
        rewritten (if (:temp? parsed)
                    (update rewritten :tx-data
                            (fn [tx-data]
                              (mapv (fn [form]
                                      (if (and (map? form)
                                               (keyword? (:db/ident form))
                                               (str/starts-with?
                                                (or (namespace (:db/ident form)) "")
                                                temp-table-prefix))
                                        (assoc form :db/noHistory true)
                                        form))
                                    tx-data)))
                    rewritten)]
    (cond-> rewritten
      (:temp? parsed) (assoc :temp-logical-name logical)
      new-temp? (assoc :new-temp-mapping? true))))

(def ^:private session-column-type-cache (pg-cache/bounded-cache 64))

(defn- session-column-types [db mapping]
  ;; Temporary metadata is deliberately outside the shared catalog basis.
  ;; Parse and repeated Bind token checks can reuse it for this exact snapshot.
  (when (seq mapping)
    (let [key [(pg-cache/identity-key db) mapping]]
      (or (.get ^java.util.Map session-column-type-cache key)
          (let [owned (set (vals mapping))
                columns (into {}
                              (keep (fn [attr]
                                      (when (and (qualified-keyword? attr) (contains? owned (namespace attr)))
                                        [attr (d/pull db '[:pg/type :pg/typmod :pg/array-elem :pg/array-ndim] attr)])))
                              (keys (dbi/-schema db)))]
            (.put ^java.util.Map session-column-type-cache key columns)
            columns)))))

(defn- parse-session-sql [sql schema db temp-tables session-id]
  (let [mapping @temp-tables
        temp-schema? (or (seq mapping)
                         (some (fn [ident]
                                 (and (keyword? ident)
                                      (str/starts-with?
                                       (or (namespace ident) "")
                                       temp-table-prefix)))
                               (keys schema)))
        ;; Range variables in queries and writes retain their schema qualifier.
        ;; Other utility statements currently consume the SQL-facing schema below.
        bind-relations? (and (seq mapping)
                             (contains? #{"select" "with" "insert" "update" "delete" "values" "table" "copy"}
                                        (some->> (cls/tokenize sql) (drop-while #(= "(" (:text %))) first :text str/lower-case)))
        relations (when bind-relations?
                    {:tables mapping
                     :search-path (or (some-> params/*session-state* deref :search-path)
                                      ["$user" "public"])})
        column-types (when bind-relations? (session-column-types db mapping))
        parse-schema (cond
                       bind-relations? (let [owned (set (vals mapping))]
                                         (reduce-kv
                                          (fn [out k v]
                                            (let [ident (if (keyword? k) k (when (keyword? v) v))
                                                  table (when ident (namespace ident))]
                                              (cond
                                                (and (catalog-basis/temp-object-name? table)
                                                     (not (contains? owned table))) out
                                                (contains? column-types k)
                                                (assoc out k (merge v (get column-types k)))
                                                :else (assoc out k v))))
                                          (empty schema) schema))
                       temp-schema? (visible-session-schema schema temp-tables db)
                       :else schema)
        parsed (binding [params/*temp-table-map* (if bind-relations? {} mapping)
                         params/*session-relations* relations]
                 (sql/parse-sql sql parse-schema db true))
    ;; Preserve the ordinary parser's schema identity and deferred values for
    ;; sessions with no temp namespace. Rewriting is only needed once a temp
    ;; table exists or for the CREATE that introduces one.
        parsed (if (and (not bind-relations?) (not (#{:ddl-drop :ddl-alter :truncate} (:type parsed)))
                        (or (seq mapping) (:temp? parsed)))
                 (physicalize-temp-parse parsed temp-tables session-id db)
                 (cond-> parsed
                   bind-relations?
                   (assoc :session-relations relations)))]
      ;; Metadata stamping creates a fresh map even on a parse-LRU hit. Keep
      ;; the underlying SELECT identity for result-shape reuse; its cache key
      ;; independently includes the exact current catalog basis.
    (with-meta (retain-select-shape-plan parsed parsed)
      (assoc (meta parsed) ::catalog-basis (catalog-basis/capture db)))))

(defn- prepared-analysis-context [session-state temp-tables]
  {:search-path (effective-search-path session-state)
   :temp-tables @temp-tables
   :database-name (or (:db-name @session-state) "datahike")
   :selection (select-keys @session-state
                           [:branch :commit-id :as-of :since :history
                            :valid-at :valid-from :valid-to :valid-between
                            :prepared-analysis-generation])})

(defn- parse-prepared-session-sql
  [sql schema db temp-tables session-id session-state analyses previous]
  (binding [params/*session-state* session-state
            datetime-in/*transaction-time* (or (get-in previous [:input-clock-context :time])
                                               datetime-in/*transaction-time*)
            datetime-in/*analysis-zone* (get-in previous [:input-clock-context :zone])]
    (let [context (prepared-analysis-context session-state temp-tables)
          old (when (= sql (or (::temporal-source previous) (:sql previous)))
                (:prepared-analysis previous))
          token (:prepared-analysis-token previous)
          valid? (and old token
                      (locking analyses (.get ^java.util.WeakHashMap analyses token))
                      (prepared/valid? old db context))
          source (if valid? (:source old) sql)
          parsed (parse-session-sql source schema db temp-tables session-id)
          analysis (when-not (= :error (:type parsed))
                     (or (when valid? old)
                         (binding [regoid/*relation-provider* catalog/relation-identity
                                   regoid/*relation-cache* (atom nil)
                                   regoid/*temp-tables* temp-tables]
                           (prepared/analyze (sql/prepared-parser-source sql)
                                             db parsed context))))
        ;; Constructors and assignment coercions must execute the detached
        ;; numeric operands too, rather than retaining their original text.
          parsed (if (and analysis (not valid?) (not= source (:source analysis)))
                   (parse-session-sql (:source analysis) schema db temp-tables session-id)
                   parsed)
          token (when analysis
                  (if valid? token
                      (let [token (Object.)]
                        (locking analyses
                          (.put ^java.util.WeakHashMap analyses token analysis))
                        token)))]
      (cond-> (assoc parsed :sql sql)
        (:uses-input-clock? parsed)
        (assoc :input-clock-context {:time datetime-in/*transaction-time*
                                     :zone (or datetime-in/*analysis-zone* types/*time-zone*)})
        analysis (assoc :prepared-analysis analysis :prepared-analysis-token token)))))

(defn- invalidate-changed-prepared-analyses!
  [^java.util.WeakHashMap analyses db context]
  ;; Observe speculative definitions before rollback can restore the old DB.
  ;; Invalidation is sticky, while weak identity keys let closed/deallocated
  ;; statements disappear without retaining their source or catalog proof.
  (locking analyses
    (doseq [token (vec (.keySet analyses))]
      (when-let [analysis (.get analyses token)]
        (when-not (prepared/valid? analysis db context)
          (.put analyses token nil))))))

(defonce ^:private fallback-unique-admissions (atom {}))

(defn- unique-admission-key [conn]
  (db-ring-key (d/db conn)))

(defn- forget-unique-admissions! [admissions store-id branch]
  (swap! admissions
         (fn [entries]
           (into {}
                 (remove (fn [[[sid b] _]]
                           (and (= sid store-id)
                                (or (nil? branch) (= b branch)))))
                 entries))))

(defn- admit-unique-index-enforcement!
  "Install and order the durable UNIQUE guard before exposing a store/branch.

   Promise entries make concurrent first clients share one transaction and one
   full admission validation. Failed admissions are evicted so an operator can repair
   the store and retry. A remote Kabel reader cannot install a process-local
   predicate in its writer and is rejected until writer-side guard deployment
   exists."
  [conn admissions]
  ;; Its transaction and validation query run under pg-datahike's resolver
  ;; whoever admits: a handler, start-server or add-database!.
  (pg-resolve/with-symbol-resolver
    (let [db (d/db conn)
          config (dbi/-config db)
          store-id (get-in config [:store :id])
          writer-backend (get-in config [:writer :backend])
          _store-id (when-not store-id
                      (throw (ex-info "UNIQUE enforcement needs a durable Datahike store id"
                                      {:error :object-not-in-prerequisite-state
                                       :sqlstate "55000"})))
          _writer-backend (when-not (= :self writer-backend)
                            (throw (ex-info
                                    "UNIQUE enforcement cannot install its guard in a remote writer"
                                    {:error :object-not-in-prerequisite-state
                                     :sqlstate "55000"
                                     :writer-backend writer-backend})))
        ;; Check the guard even on a cache hit. The cache only avoids repeated
        ;; scans; it is not evidence that a process-local hook remains present.
          guard-state (tx-preds/ensure-tx-pred!
                       store-id unique-constraints/predicate-id
                       unique-constraints/validate-report!)
          key (unique-admission-key conn)
          candidate {:writer (:writer db) :result (promise)}
          selected (get (swap! admissions
                               #(if (and (= :present guard-state)
                                         (contains? % key)
                                         (identical? (:writer db) (:writer (get % key))))
                                  % (assoc % key candidate)))
                        key)]
      (if (identical? candidate selected)
        (try
        ;; Both functions execute against the writer's candidate, not a
        ;; snapshot captured by this caller. Nested migration functions finish
        ;; before the full validation runs. Head-conflict replay executes the
        ;; validation again; registry installation itself stays outside replay.
        ;; Even an already-migrated branch receives an admission transaction.
          (transact-recorded!
           conn [[:db.fn/call prepare-pg-schema-tx]
                 [:db.fn/call (fn [db]
                                (unique-constraints/validate-db! db)
                                [])]]
           catalog-basis/tracking-options)
          (deliver (:result candidate) {:ok true})
          true
          (catch Throwable e
            (deliver (:result candidate) {:error e})
            (swap! admissions #(if (identical? candidate (get % key))
                                 (dissoc % key)
                                 %))
            (throw e)))
        (let [{:keys [error]} @(:result selected)]
          (when error (throw error))
          true)))))

(defprotocol EmbeddedTransaction
  (stage-tx! [handler tx-data]
    "Add trusted embedded transaction data to the handler's active SQL transaction.")
  (embedded-replay-data [handler]
    "Return the operations staged by a replay-only handler."))

(defn- make-query-handler*
  "The handler `make-query-handler` scopes; see there."
  ^PgWireServer$QueryHandler [conn & [{:keys [on-query db-name registered-databases initial-branch
                                              initial-statement-timeout initial-date-style
                                              initial-settings
                                              release-conn-on-close?
                                              dispatch-stats
                                              on-create-database on-delete-database
                                              registry-atom
                                              secondary-index-config
                                              secondary-index-build-timeout-ms
                                              tx-wrap]
                                       :as opts}]]
  (when-not (::embedded-staging? opts)
    (admit-unique-index-enforcement!
     conn (or (:unique-admissions opts) fallback-unique-admissions))
    ;; Install the flag before a legacy database takes a statement or
    ;; transaction snapshot. A reservation must then change only positions.
    (let [db (d/db conn)]
      (when (contains? (dbi/-schema db) :__seq__/name)
        (when-let [schema-tx (seq (sequence/install-called-attribute db))]
          (transact-recorded! conn schema-tx)))))
  (let [prepared-analyses (java.util.WeakHashMap.)
        silently-accept (resolve-silently-accept opts)
        max-result-rows (normalize-max-result-rows
                         (get opts :max-result-rows ::default))
        ;; Closure that bumps the caller-supplied stats atom by parse
        ;; result :type. Centralises the rule so the two parse-sql
        ;; call sites (parse + execute's non-cached branch) stay in
        ;; lock-step.
        bump-dispatch! (when dispatch-stats
                         (fn [parsed]
                           (let [bucket (if (= :system (:type parsed))
                                          :fast-path-count
                                          :full-parse-count)]
                             (swap! dispatch-stats update bucket (fnil inc 0)))))
        session-state (atom (cond-> {:db-name (or db-name "datahike")}
                              ;; When the factory saw `database=X:feature`
                              ;; in the StartupMessage, pin the branch so
                              ;; every query on this session reads/writes-
                              ;; read-path against it without needing an
                              ;; explicit SET.
                              initial-branch (assoc :branch initial-branch)
                              (some? initial-statement-timeout)
                              (assoc :statement-timeout initial-statement-timeout)
                              initial-date-style
                              (assoc :date-style initial-date-style)))
        ;; A StartupMessage parameter IS a session setting in PostgreSQL:
        ;; libpq turns PGTZ into `TimeZone`, and pg_regress runs every
        ;; file under `PGTZ=America/Los_Angeles`, which we answered in
        ;; UTC. One PostgreSQL would refuse is skipped rather than
        ;; failing the connection.
        _ (guc/apply-startup-settings! session-state initial-settings)
        ;; session-id is unique per handler so the global lock-registry can
        ;; distinguish this connection's locks from others'.
        session-id (str (java.util.UUID/randomUUID))
        ;; The session values a translated expression needs at RUN time.
        ;; `pg_backend_pid()` and `txid_current()` were answerable only as
        ;; a whole statement, so `SELECT pg_backend_pid(), 1` and
        ;; `WHERE pid = pg_backend_pid()` were 42883; a translated call
        ;; reads them from the session-state atom instead, which it closes
        ;; over, so it needs no binding of this statement to be in place.
        _ (swap! session-state assoc
                 :session-id session-id
                 :backend-pid (Math/abs (bit-and 0x7fffffff (.hashCode ^String session-id)))
                 :current-tx-id (fn [] (try (:max-tx (d/db conn)) (catch Throwable _ 0))))
        ;; Transaction state: {:in-tx? bool :aborted? bool :tx-buffer [] :speculative-db db :eid->tempid {}
        ;;                      :session-id str :owned-locks #{[table id]...}}
        tx-state (atom {:in-tx? false :aborted? false
                        :session-id session-id
                        :owned-locks #{}})
        ;; A translated `pg_advisory_xact_lock(…)` has to know whether a
        ;; transaction is open, and it reads the session through this atom
        ;; -- so the atom carries the transaction state itself, by
        ;; reference, rather than a copy that would go stale.
        _ (swap! session-state assoc :tx-state tx-state)
        ;; SQL-level prepared statements (PREPARE name AS ... ; EXECUTE
        ;; name(args)). Session-scoped: dropped on close / DISCARD ALL.
        ;; Keyed by lowercased name → {:sql "..." :types [...]}.
        sql-prepared (atom {})
        ;; SQL cursors (DECLARE name CURSOR FOR select; FETCH n FROM name;
        ;; CLOSE name). DECLARE captures a snapshot and metadata; FETCH
        ;; executes bounded LIMIT/OFFSET pages against that snapshot. These
        ;; are distinct from extended-query wire portals, whose current
        ;; backing result remains eager.
        cursors (atom {})
        ;; COPY-IN session state. Set when exec-copy-from-stdin returns
        ;; a copyInMode QueryResult; the wire layer then routes
        ;; CopyData / CopyDone / CopyFail messages here. Holds:
        ;;   {:decoder format-decoder
        ;;    :decode-step-fn   fn taking [decoder chunk] → [d' rows eod?]
        ;;    :decode-finalize-fn  fn taking [decoder] → [rows eod?]
        ;;    :columns ["id" "name" ...]
        ;;    :ns "users"  :table "users"
        ;;    :rows-processed long
        ;;    :pending-rows  vec of partial-batch rows
        ;;    :batch-size    long}
        ;; The client's whole query string, set by the wire layer per
        ;; message (see setQueryString).
        query-string (atom nil)
        copy-state (atom nil)
        ;; Logical-to-physical names for this session's temp tables. Physical
        ;; namespaces include session-id, so concurrent sessions can create
        ;; the same logical name without sharing schema or rows.
        temp-tables (atom {})
        ;; Deferred-CC INSERT batching state (see exec-insert's batchable
        ;; branch). Set by beginBatchScope to a per-handler atom; nil when
        ;; the handler isn't being driven by a wire layer that supports
        ;; batching. The scope flag is also the signal that we're allowed
        ;; to return `(.withBatchable r)` results — direct .execute callers
        ;; never call beginBatchScope, so they always get synchronous
        ;; commits.
        ;;
        ;; Holds: {:spec-db <speculative-db>}  — the speculative-db built
        ;; up by sequential dc/with calls across batchable INSERTs. The
        ;; wire layer keeps the parallel tx-data list and CC tags; we
        ;; only need the running spec-db so the next dc/with sees prior
        ;; rows in the same scope.
        batch-state (atom nil)
        group-time (volatile! nil)
        transaction-time (fn []
                           (or (:transaction-time @tx-state)
                               datetime-in/*transaction-time*
                               @group-time
                               (let [instant (.truncatedTo (java.time.Instant/now) java.time.temporal.ChronoUnit/MICROS)
                                     time (java.sql.Timestamp/from instant)]
                                 (when @batch-state (vreset! group-time time))
                                 time)))
        ;; A URL-pinned branch handler owns one reference acquired through
        ;; d/connect. Datahike may return the same cached connection to several
        ;; wire sessions, so each handler must release exactly its own reference.
        conn-released? (atom false)]
    (reify EmbeddedTransaction
      (stage-tx! [_ tx-data]
        (assert-database-writable! "embedded transaction")
        (let [{:keys [in-tx? aborted? read-only?]} @tx-state]
          (when-not (and in-tx? (not aborted?) (not read-only?))
            (throw (IllegalStateException. "Expected an active writable SQL transaction")))
          (execute-ddl-in-tx tx-state tx-data "EMBEDDED TRANSACTION")))

      (embedded-replay-data [_]
        (let [{:keys [in-tx? aborted? read-only? tx-buffer tx-options ddl-version]} @tx-state]
          (when-not (and (::embedded-staging? opts) in-tx? (not aborted?) (not read-only?)
                         (zero? (or ddl-version 0)) (empty? tx-options))
            (throw (IllegalStateException. "Expected a staged mirror DML transaction")))
          (guard-catalog-tx
           (with-retraction-overlap-guard (durable-replay-buffer tx-buffer) (d/db conn) nil))))

      PgWireServer$QueryHandler
      (close [_]
        ;; pgwire client disconnected — equivalent to a PG backend
        ;; terminating. Release all row locks, advisory locks held by this
        ;; session, drop session-scoped temp tables, and clear transaction
        ;; state.
        (invalidate-rolled-back-ddl! tx-state)
        (release-session-locks! session-id)
        (locks/release-advisory-locks! session-id)
        ;; Drop CREATE TEMP tables — they live only for the session.
        ;; Best-effort: a table already dropped by hand, or one whose
        ;; create rolled back, simply has nothing to retract.
        (doseq [t (vals @temp-tables)]
          (try (drop-table-tx! conn t)
               (catch Exception _ nil)))
        (reset! temp-tables {})
        (reset! copy-state nil)
        (reset! tx-state {:in-tx? false :aborted? false
                          :session-id session-id
                          :owned-locks #{}})
        (when (and release-conn-on-close?
                   (compare-and-set! conn-released? false true))
          (d/release conn)))

      ;; --- COPY-IN sub-protocol callbacks --------------------------------
      ;; The wire layer in PgWireServer.java routes CopyData / CopyDone /
      ;; CopyFail messages here while the connection is in COPY-IN state
      ;; (entered when a previous execute() returned a copyInMode-flagged
      ;; QueryResult). The session lives on the :copy-state atom; ctx is
      ;; built fresh per call from this reify's closures (we don't have
      ;; the per-execute ctx available here because we're not inside an
      ;; execute() call — we're a separate Java callback).

      (copyChunk [_ chunk-bytes]
        ;; Errors are latched on :copy-state, not thrown: staying in
        ;; COPY-IN protocol mode and reporting the typed error at
        ;; CopyDone. Throwing here made the Java loop emit XX000 while
        ;; accidentally leaving its COPY state active.
        ;;
        ;; `*date-style*` must be bound HERE as well as in execute().
        ;; It is what the ported datetime parser reads for field ORDER,
        ;; and this callback runs on its own thread outside execute(),
        ;; so COPY decoded every date at the root default: under
        ;; `SET datestyle TO DMY`, a cast of `8/10/2017` gave
        ;; 2017-10-08 and the same text through COPY gave 2017-08-10.
        ;; Silently, and into a column.
        (binding [types/*date-style* (or (:date-style @session-state) [:iso :mdy])
                  types/*time-zone* (or (:time-zone @session-state) types/utc-zone)]
          (copy-feed-chunk! {:conn conn
                             :schema (:schema (d/db conn))
                             :copy-state copy-state
                             :tx-state tx-state}
                            chunk-bytes)))

      (copyComplete [_]
        (copy-finish! {:conn conn
                       :schema (:schema (d/db conn))
                       :copy-state copy-state
                       :tx-state tx-state}))

      (setQueryString [_ sql]
        ;; The wire layer hands over the string the client sent, which
        ;; `.execute` never sees whole: a Simple Query arrives here
        ;; already split into statements. PREPARE records it so
        ;; pg_prepared_statements can report what PostgreSQL does.
        (reset! query-string sql))

      (copyAbort [_ _reason]
        (when (:in-tx? @tx-state)
          (swap! tx-state assoc :aborted? true))
        (reset! copy-state nil))

      ;; --- Deferred-CC INSERT batching ---------------------------------
      ;; The wire layer calls beginBatchScope once per connection; that
      ;; flips the per-handler batch-state atom from nil to
      ;; {:spec-db nil}. exec-insert keys on that scalar to decide
      ;; whether to take the batchable path. Direct .execute callers
      ;; (test fixtures, embedded use) never call beginBatchScope, so
      ;; batch-state stays nil and every INSERT commits synchronously
      ;; via execute-insert.
      (beginBatchScope [_]
        ;; Idempotent: only the first call activates scope; subsequent
        ;; calls leave a running spec-db (if any) intact.
        (compare-and-set! batch-state nil {:spec-db nil}))

      ;; flushBatch is called by the wire layer when it must drain
      ;; the per-connection buffer (Sync, end-of-Q, or before a non-
      ;; batchable statement). The argument is the in-arrival-order
      ;; list of tx-data payloads we returned via withBatchable.
      ;;
      ;; dc/with at append time already validated each row against
      ;; the running spec-db, so the only failure modes we can hit
      ;; here are system-level (konserve I/O) or cross-connection
      ;; races (another connection's commit landed between our
      ;; dc/with and this transact and invalidated the row's
      ;; uniqueness). Both are documented PG situations where an
      ;; Error at COMMIT is acceptable.
      (flushBatch [_ tx-data-list]
        ;; Clear the running spec-db so the next batchable INSERT
        ;; (after this flush) re-anchors on the now-committed live
        ;; db. Scope itself stays open until the connection closes.
        (when @batch-state
          (swap! batch-state assoc :spec-db nil))
        (when (and tx-data-list (pos? (.size tx-data-list)))
          (try
            ;; Each chunk's tempids were already freshened per-Execute
            ;; (freshen-tx-tempids), so concatenating is collision-free.
            (let [combined (vec (mapcat identity tx-data-list))]
              (when (seq combined)
                (transact-recorded! conn combined)))
            nil
            (catch Exception e
              (classified-error "INSERT (batched) error: " e)))))

      ;; Discard the running batch (no commit). Called by the wire layer
      ;; when an error aborts the extended-query message group, so the
      ;; held rows roll back and the next batch re-anchors on the live db.
      (discardBatch [_]
        (when @batch-state
          (swap! batch-state assoc :spec-db nil)))

      ;; Commit (or, if the group errored, roll back) the implicit
      ;; transaction opened by writes in an extended-query message group.
      ;; Called by the wire layer at Sync. An EXPLICIT transaction
      ;; (:implicit? false) is left untouched — it spans Syncs until the
      ;; client's COMMIT/ROLLBACK. Returns nil on success / no-op, or an
      ;; error QueryResult if the commit's transact fails (e.g. 40001
      ;; serialization_failure, deferred constraint). See
      ;; doc/design-alignment.md.
      (commitImplicit [_]
        (when (and (:in-tx? @tx-state) (:implicit? @tx-state))
          (if (:aborted? @tx-state)
            (do (invalidate-rolled-back-ddl! tx-state)
                (restore-temp-tables! tx-state temp-tables)
                (end-tx! session-id tx-state cursors) nil)
            (try
              (transact-tx-buffer! conn tx-state)
              (end-tx! session-id tx-state cursors)
              nil
              (catch Exception e
                (invalidate-rolled-back-ddl! tx-state)
                (restore-temp-tables! tx-state temp-tables)
                (end-tx! session-id tx-state cursors)
                (classified-error "COMMIT (implicit) failed: " e))))))

      ;; Roll back the implicit transaction WITHOUT committing — called by
      ;; the wire layer when a statement in the group failed, so the whole
      ;; group rolls back as a unit (PG implicit-transaction semantics). No
      ;; effect on an explicit BEGIN block, which the client's own
      ;; COMMIT/ROLLBACK governs.
      (rollbackImplicit [_]
        (when (and (:in-tx? @tx-state) (:implicit? @tx-state))
          (invalidate-rolled-back-ddl! tx-state)
          (restore-temp-tables! tx-state temp-tables)
          (end-tx! session-id tx-state cursors))
        nil)

      ;; --- Extended Query protocol methods -------------------------------

      (planCacheToken [_]
        (let [db (if (:in-tx? @tx-state)
                   (or (:speculative-db @tx-state) (d/db conn))
                   (apply-temporal (d/db conn) session-state))]
          [@schema-cache-generation @temp-tables (session-column-types db @temp-tables)
           (catalog-basis/capture db)
           (select-keys @session-state
                        [:branch :commit-id :as-of :since :history
                         :valid-at :valid-from :valid-to :valid-between
                         :search-path :prepared-analysis-generation])]))

      (markTransactionFailed [_]
        (when (:in-tx? @tx-state)
          (release-locks-to! tx-state (peek (:savepoints @tx-state)))
          (swap! tx-state assoc :aborted? true)))

      (bindSnapshot [_ sql parameter-count]
        (acquire-first-snapshot! conn tx-state session-state sql (if (pos? parameter-count) :bind-parameters :bind)))

      (bindSnapshot [this sql parameter-count parsed]
        (.bindSnapshot this sql parameter-count)
        (when (contains? #{:select :set-operation :full-join} (:type parsed))
          (let [db (read-command-db conn tx-state session-state (::temporal-override parsed) nil
                                    (when-not (:for-update parsed) parsed))]
            (if (and (:for-update parsed) (identical? db (:speculative-db @tx-state)))
              (vary-meta db assoc ::read-view/basis-tx (:begin-max-tx @tx-state)
                         ::read-view/base-eid (::read-view/base-eid (meta (:tx-buffer @tx-state))))
              db))))

      (executePortal [this parsed bound snapshot]
        (if (instance? datahike.pg.read_view.PointView snapshot)
          (let [matches? (identical? parsed (:parsed snapshot))]
            (binding [*point-view* (when matches? snapshot)
                      *portal-read-db* (if matches? (:base snapshot) @(:full snapshot))]
              (.executePrepared this parsed bound)))
          (binding [*portal-read-db* snapshot]
            (.executePrepared this parsed bound))))

      (parse [this sql param-oids]
        (acquire-first-snapshot! conn tx-state session-state sql :parse)
        ;; Translate once, return the parsed map as opaque state. The
        ;; wire layer caches it under the Parse stmt name and feeds it
        ;; back via executePrepared. Revalidation distinguishes refreshing
        ;; the lowered plan from reanalyzing its original OID literals.
        ;; `*registered-databases*` bound here so any catalog probe on
        ;; `pg_database` that lands during parse materialization sees
        ;; this server's actual registry instead of the legacy fallback.
        (let [declared-param-oids
              (into {}
                    (keep-indexed (fn [i o]
                                    ;; OID 0 means "unspecified; infer it",
                                    ;; not a real PostgreSQL type. Keeping it
                                    ;; in the map made a bare `$1` advertise
                                    ;; OID 0 instead of the text fallback.
                                    (when (pos? (long o)) [(inc i) o])))
                    (seq param-oids))]
          (binding [catalog-basis/*capture-cache* (or catalog-basis/*capture-cache*
                                                      (java.util.IdentityHashMap.))
                    catalog/*registered-databases* registered-databases
                    params/*session-state* session-state
                    params/*session-prepared* sql-prepared
                    params/*session-cursors* cursors
                    params/*query-string* @query-string
                    datetime-in/*transaction-time* (transaction-time)
                    ;; The date/timestamp OUTPUT format is this session's
                    ;; setting, and the renderer runs on this thread.
                    types/*date-style* (or (:date-style @session-state) [:iso :mdy])
                    types/*time-zone* (or (:time-zone @session-state) types/utc-zone)
                    fns/*compensated-float-sum?*
                    (= :compensated (:float-sum @session-state))
                    params/*cancel* (current-cancel)
                    ;; Parameter types declared by the Parse message affect
                    ;; expression resolution and lowering, not merely the
                    ;; later ParameterDescription. For example, PostgreSQL
                    ;; resolves `-($1)`, `pg_typeof($1)`, and overloads such
                    ;; as `generate_series(1,$1)` from these OIDs while it
                    ;; builds the plan. parse-sql includes this binding in
                    ;; its cache key, so plans for different declarations
                    ;; remain isolated.
                    params/*declared-param-oids* declared-param-oids
                    ;; A plpgsql call is resolved while the statement is
                    ;; TRANSLATED, and the closure it emits needs a
                    ;; handler to run the body's statements through.
                    ;; Translation happens here for every client that
                    ;; uses the extended protocol, which is every
                    ;; pgjdbc client by default.
                    params/*statement-handler* (or params/*statement-handler* (nested-executor this))]
            (let [{source :sql override :override} (sql-temporal/preprocess sql)
                  db (read-command-db conn tx-state session-state override sql)
                  parsed (parse-prepared-session-sql source (dbi/-schema db) db
                                                     temp-tables session-id session-state
                                                     prepared-analyses *previous-prepared*)]
            ;; Surface parse-time errors (undefined relation/column,
            ;; syntax errors) as a Parse-message failure, matching
            ;; PostgreSQL: it validates the statement at Parse and raises
            ;; immediately, so `PREPARE`/`conn.prepare()` fails up front
            ;; rather than only when the portal is Executed. The wire
            ;; layer (handleParse's caller) turns a PgProtocolException
            ;; into an ErrorResponse + extended-query error-skip until
            ;; Sync. Without this, a client (e.g. asyncpg) that prepares
            ;; a SELECT on a nonexistent table sees a spurious success.
              (when (= :error (:type parsed))
                (throw (PgWireServer$PgProtocolException.
                        (or (:sqlstate parsed) "42601")
                        (or (:message parsed) "statement could not be parsed")
                        (:error-fields parsed))))
              (let [;; Attach the original SQL so downstream code that reads
                  ;; `(:sql parsed)` (e.g. SAVEPOINT name regex) keeps
                  ;; working even though parse-sql may not have set it for
                  ;; non-system types.
                  ;;
                  ;; :declared-param-oids carries the Parse message's own
                  ;; type declarations (1-indexed to match `$N`; 0 = "you
                  ;; infer it"). describeParams and describeResult read the
                  ;; same map that was bound during translation above.
                    parsed (cond-> (assoc parsed :sql sql
                                          :declared-param-oids declared-param-oids)
                             override (assoc ::temporal-source source
                                             ::temporal-override override))]
                (when bump-dispatch! (bump-dispatch! parsed))
            ;; Pre-compute result metadata for row-producing system
            ;; queries so describeResult emits a proper RowDescription
            ;; under Extended Query mode. Pure dispatch — no side
            ;; effects — so safe even for nextval / advisory-lock / etc.
                (if (and (= :system (:type parsed))
                         (:system-type parsed))
                  (if-let [md (system-result-metadata parsed)]
                    (assoc parsed :metadata md)
                    parsed)
                  parsed))))))

      (reparse [this sql param-oids previous]
        (binding [*previous-prepared* previous]
          (.parse this sql param-oids)))

      (describeParams [_ parsed]
        ;; Return a Java int[] of parameter OIDs so Describe('S', …)
        ;; emits a useful ParameterDescription. parse-sql infers OIDs
        ;; for the common INSERT VALUES / UPDATE SET / WHERE col OP ?
        ;; shapes; anything we can't infer falls back to TEXT.
        ;;
        ;; CRITICAL: never advertise OID 0 here. Real PostgreSQL always
        ;; resolves an otherwise-undetermined parameter to a concrete type
        ;; (text) and never returns 0 in a ParameterDescription. asyncpg
        ;; treats a 0 it sees as "an unknown custom type" and tries to
        ;; introspect it — but the introspection query's own `$1::oid[]`
        ;; param also comes back 0, so it introspects 0 again, recursing
        ;; until Python's RecursionError. Defaulting to TEXT matches PG and
        ;; the bind path (an oid-0 param was already decoded as a text
        ;; string), so binding behaviour is unchanged.
        ;; A client-declared non-zero OID wins over our inference, the
        ;; same precedence handleParse applies — PG only resolves the
        ;; slots the client left as 0. Without this a `$1` the client
        ;; declared as int2 would describe as text (issue #27).
        (let [n (or (:param-count parsed) 0)
              hints (:param-oids parsed)
              declared (:declared-param-oids parsed)
              arr (int-array n)]
          (when (pos? n)
            (dotimes [i n]
              (aset arr i (int (let [d (get declared (inc i))
                                     o (get hints (inc i))]
                                 (cond
                                   (and d (pos? d)) d
                                   (and o (pos? o)) o
                                   :else PgWireServer/OID_TEXT))))))
          arr))

      (describeResult [this parsed]        ;; Return the column metadata for a prepared SELECT without
        ;; executing. DML returns nil (NoData).
        ;;
        ;; The OID advertised here drives pgjdbc's client-side typing
        ;; decisions: setMaxFieldSize truncation rules, getObject class
        ;; (Long vs String), etc. So we resolve from the schema via
        ;; compute-schema-oids, matching the simple-query path — any -1
        ;; sentinels (no schema attr, e.g. aggregates) fall back to
        ;; OID_TEXT since we don't yet have values to infer from.

        (cond
          ;; `EXECUTE name(...)` produces whatever its PREPAREd template
          ;; produces, so Describe has to report THAT shape. It reported
          ;; NoData, and Execute then streamed DataRows the client had
          ;; no field structure for -- pgjdbc raises "Received resultset
          ;; tuples, but no field structure for them" and the statement
          ;; fails. Only over the extended protocol; the simple path
          ;; sends a RowDescription with the rows.
          (and (= :system (:type parsed))
               (= :execute-prepared (:system-type parsed))
               (get @sql-prepared (:name parsed)))
          (.describeResult ^PgWireServer$QueryHandler this
                           (:parsed (get @sql-prepared (:name parsed))))

          ;; `FETCH` produces the DECLAREd cursor's columns, and the
          ;; cursor already knows them -- `handle-fetch-cursor` builds
          ;; its QueryResult from `(:columns rec)`/`(:oids rec)`. This
          ;; reported NoData, so Execute then streamed DataRows the
          ;; client had no field structure for, and EVERY cursor read
          ;; over the extended protocol failed:
          ;;
          ;;   fetch 2 from cur
          ;;   -> IllegalStateException: Received resultset tuples,
          ;;      but no field structure for them
          ;;
          ;; while the same statement over a simple query worked, which
          ;; is why the suites never saw it. The identical bug, with the
          ;; identical message, is the one fixed for EXECUTE above.
          (and (= :system (:type parsed))
               (= :fetch-cursor (:system-type parsed))
               (get @cursors (:name parsed)))
          (let [rec (get @cursors (:name parsed))]
            (PgWireServer$QueryResult.
             (into-array String (:columns rec))
             (int-array (map types/oid->wire-int (:oids rec)))
             (into-array (Class/forName "[Ljava.lang.String;") (make-array String 0 0))
             nil))

          ;; INSERT/UPDATE/DELETE … RETURNING produces rows, so its
          ;; prepared form must Describe the RETURNING column shape —
          ;; otherwise a client that Describes before Execute (asyncpg
          ;; fetchmany/executemany-with-RETURNING) gets NoData and then
          ;; chokes when Execute streams DataRows ("number of columns in
          ;; the result row != what was described"). Resolve each
          ;; RETURNING column's OID from the table's schema; `*` expands
          ;; to all user columns; anything unresolved falls back to text.
          (and (#{:insert :update :delete} (:type parsed))
               (seq (:returning parsed)))
          (let [db (if (:in-tx? @tx-state)
                     (or (:speculative-db @tx-state) (d/db conn))
                     (d/db conn))
                schema (dbi/-schema db)
                table-ns (or (:ns parsed) (:table parsed))
                source-scopes (when (seq (:from-aliases parsed))
                                (binding [params/*analysis-only?* true]
                                  (:source-scopes (joined-write-plan parsed schema db))))
                {:keys [items oids]} (returning-columns (:returning parsed) db table-ns
                                                        (:alias parsed) schema source-scopes)
                names (mapv :name items)
                oids (int-array (map types/oid->wire-int oids))]
            (PgWireServer$QueryResult.
             (into-array String names)
             oids
             (into-array (Class/forName "[Ljava.lang.String;")
                         (make-array String 0 0))
             "SELECT 0"))

          (= :select (:type parsed))
          (let [;; Use the in-tx speculative-db when a transaction is
                ;; open so OIDs for tables created in the uncommitted
                ;; transaction resolve correctly — otherwise Describe
                ;; advertises an OID derived from the committed schema
                ;; (or the alias-name fallback), which can disagree with
                ;; the int4/int8 width the Execute path actually sends,
                ;; corrupting binary-format decoding on the client.
                db (statement-read-db conn tx-state session-state (::temporal-override parsed))
                ;; Bare `$N` output columns are typed from the Parse
                ;; message's declared OID — see effective-item-oids
                ;; (issue #27). Statically unknown columns go out as text.
                [aliases oids] (select-output-shape parsed db (effective-item-oids parsed))
                oids (int-array (map #(types/oid->wire-int (or % PgWireServer/OID_TEXT)) oids))
                sources (compute-column-sources parsed db)
                qr (.asRowSet
                    (PgWireServer$QueryResult.
                     (into-array String aliases)
                     oids
                     (into-array (Class/forName "[Ljava.lang.String;")
                                 (make-array String 0 0))
                     "SELECT 0"))]
            (if sources
              (-> qr
                  (.withColumnSources (first sources) (second sources))
                  (.withColumnTypmods (nth sources 2)))
              (if-let [typmods (values-typmods parsed)]
                (.withColumnTypmods qr typmods)
                qr)))

          ;; UNION / UNION ALL / INTERSECT / EXCEPT — the executor
          ;; runs each branch separately and combines, but pgjdbc on
          ;; Extended Query needs RowDescription before the first
          ;; DataRow at Execute time. Without a Describe response
          ;; here, the client falls through to "Received resultset
          ;; tuples, but no field structure for them" the moment
          ;; Execute writes its DataRows. Use the first sub-result's
          ;; metadata: SQL set ops require all branches to agree on
          ;; arity + column types, so the first branch is canonical.
          (= :set-operation (:type parsed))
          (when-let [sub (first (:sub-results parsed))]
            (let [db (statement-read-db conn tx-state session-state (::temporal-override parsed))
                  aliases (first (select-output-shape
                                  sub (or (:enriched-db sub) db) nil))
                  oids (int-array
                        (map int (set-operation-output-oids (:sub-results parsed) db)))]
              (PgWireServer$QueryResult.
               (into-array String aliases)
               oids
               (into-array (Class/forName "[Ljava.lang.String;")
                           (make-array String 0 0))
               "SELECT 0")))

          ;; FULL JOIN — same contract as a set operation: the
          ;; executor runs two halves and combines them, and without a
          ;; Describe response here the client meets its DataRows with
          ;; no RowDescription ("Received resultset tuples, but no field
          ;; structure for them") and the connection is out of step for
          ;; every statement after it. Both halves project the same
          ;; columns, so the left one describes the result.
          (= :full-join (:type parsed))
          (when-let [sub (:left-query parsed)]
            (let [db (statement-read-db conn tx-state session-state (::temporal-override parsed))
                  db (or (:enriched-db sub) db)
                  [aliases oids] (select-output-shape sub db (effective-item-oids sub))
                  oids (int-array (map #(types/oid->wire-int (or % PgWireServer/OID_TEXT)) oids))]
              (PgWireServer$QueryResult.
               (into-array String (or (:find-aliases parsed) aliases))
               oids
               (into-array (Class/forName "[Ljava.lang.String;")
                           (make-array String 0 0))
               "SELECT 0")))

          ;; Any system query whose parse attached :metadata (via
          ;; system-result-metadata) — covers :current-database, :now,
          ;; :version, :nextval, advisory locks,
          ;; :get-primary-keys, :show, etc. No-row
          ;; system commands (SET, BEGIN, DECLARE CURSOR, …) have no
          ;; :metadata — they fall through to nil, i.e. NoData, which
          ;; is protocol-legal for a row-less command.
          (and (= :system (:type parsed)) (:metadata parsed))
          (describe-from-metadata (:metadata parsed))))

      (executePrepared [this parsed bound-params]        ;; bound-params is a 1-indexed Object[] (element 0 unused). We
        ;; thread it through via dynamic bindings so the existing
        ;; `execute` dispatch body handles everything else unchanged.
        ;; This is the extended-query path,
        ;; where a write outside an explicit BEGIN opens an implicit
        ;; transaction committed at Sync (commitImplicit) — making a
        ;; pipelined group (executemany / JDBC batch) atomic.
        (acquire-first-snapshot! conn tx-state session-state (:sql parsed) :execute)
        (let [point-view *point-view*
              read? (contains? #{:select :set-operation :full-join} (:type parsed))
              db (if read?
                   (read-command-db conn tx-state session-state (::temporal-override parsed) nil)
                   (statement-read-db conn tx-state session-state (::temporal-override parsed)))
              bound (binding [regoid/*db* db
                              regoid/*relation-db* nil
                              regoid/*search-path* (effective-search-path session-state)
                              regoid/*relation-provider* catalog/relation-identity
                              regoid/*relation-cache* (or regoid/*relation-cache* (atom nil))
                              regoid/*database-name* (or (:db-name @session-state) "datahike")
                              regoid/*temp-tables* temp-tables
                              types/*date-style* (or (:date-style @session-state) [:iso :mdy])
                              types/*time-zone* (or (:time-zone @session-state) types/utc-zone)]
                      (try
                        (decode-session-text-params (vec bound-params) (:declared-param-oids parsed))
                        (catch PgWireServer$PgProtocolException e
                          (when (:in-tx? @tx-state)
                            (swap! tx-state assoc :aborted? true))
                          (throw e))))]
          (binding [*point-view* nil
                    *portal-read-db* (when read? db)
                    catalog-basis/*capture-cache* (or catalog-basis/*capture-cache*
                                                      (java.util.IdentityHashMap.))
                    regoid/*db* db
                    regoid/*relation-db* nil
                    regoid/*search-path* (effective-search-path session-state)
                    regoid/*relation-provider* catalog/relation-identity
                    regoid/*relation-cache* (or regoid/*relation-cache* (atom nil))
                    regoid/*database-name* (or (:db-name @session-state) "datahike")
                    regoid/*temp-tables* temp-tables
                    params/*statement-time* (java.util.Date.)
                    datetime-in/*transaction-time* (transaction-time)
                    params/*scalar-subquery-cache* (atom {})
                    ;; The extended protocol renders its rows here, so the
                    ;; session's date style has to be in scope on this
                    ;; path too -- a driver that binds parameters was
                    ;; getting ISO whatever the session had set.
                    types/*date-style* (or (:date-style @session-state) [:iso :mdy])
                    types/*time-zone* (or (:time-zone @session-state) types/utc-zone)
                    fns/*compensated-float-sum?*
                    (= :compensated (:float-sum @session-state))
                    params/*cancel* (current-cancel)
                    params/*statement-handler* (or params/*statement-handler* (nested-executor this))
                    *max-result-rows* max-result-rows]
            (or
             ;; Tier-1 compiled lane: plain autocommit SELECT with no
             ;; session modifiers runs its compiled executor directly.
             (fast-select-prepared conn parsed bound session-state tx-state on-query point-view)
             ;; The general executor must receive the complete Bind-time view.
             (let [full-db (if point-view @(:full point-view) db)]
               (binding [*portal-read-db* (when read? full-db)
                         regoid/*db* full-db
                         *cached-parsed* parsed
                         *cached-bound* bound
                       ;; Translator/evaluator parameter vectors are 0-based;
                       ;; *cached-bound* retains the wire protocol's unused
                       ;; slot 0 for ParamRef substitution.
                         params/*bound-params* (vec (rest bound))
                         *implicit-tx-group* (if *nested-statement?* *implicit-tx-group* :extended)]
                 (.execute this (or (:sql parsed) ""))))))))

      (executeInGroup [this sql]
        (.executeInGroup this sql false))

      (endQueryGroup [_]
        (vreset! group-time nil)
        nil)

      (executeInGroup [this sql multi-statement?]
        ;; Simple-query group member: a write opens/joins the 'Q''s
        ;; implicit transaction (committed at end-of-'Q' via
        ;; commitImplicit) so a multi-statement Simple Query is atomic.
        (binding [*implicit-tx-group* (if multi-statement? :simple-multi :simple)]
          (.execute this sql)))

      (execute [this sql]
        (acquire-first-snapshot! conn tx-state session-state sql :execute)
        ;; Use the query planner for SQL execution.
        ;; *registered-databases* bound here too so Simple Query (which
        ;; doesn't go through `parse` first) sees the registry when it
        ;; hits pg_database.
        (binding [*prepared-ddl-observer*
                  #(invalidate-changed-prepared-analyses!
                    prepared-analyses (statement-read-db conn tx-state session-state)
                    (prepared-analysis-context session-state temp-tables))
                  catalog-basis/*capture-cache* (or catalog-basis/*capture-cache*
                                                    (java.util.IdentityHashMap.))
                  catalog/*registered-databases* registered-databases
                  regoid/*db* (statement-read-db conn tx-state session-state)
                  regoid/*relation-db* nil
                  regoid/*search-path* (effective-search-path session-state)
                  regoid/*relation-provider* catalog/relation-identity
                  regoid/*relation-cache* (or regoid/*relation-cache* (atom nil))
                  regoid/*database-name* (or (:db-name @session-state) "datahike")
                  regoid/*temp-tables* temp-tables
                  params/*statement-time* (java.util.Date.)
                  datetime-in/*transaction-time* (transaction-time)
                  params/*scalar-subquery-cache* (atom {})
                  params/*session-state* session-state
                  ;; pg_prepared_statements and pg_cursors are views over
                  ;; this connection's own session, not over the database.
                  params/*session-prepared* sql-prepared
                  params/*session-cursors* cursors
                  params/*query-string* @query-string
                  types/*date-style* (or (:date-style @session-state) [:iso :mdy])
                  types/*time-zone* (or (:time-zone @session-state) types/utc-zone)
                  fns/*compensated-float-sum?*
                  (= :compensated (:float-sum @session-state))
                  params/*cancel* (current-cancel)
                  ;; A plpgsql body runs its statements through the
                  ;; handler that reached it, so it shares this
                  ;; transaction, these temp tables and this session --
                  ;; PostgreSQL's SPI, with the connection it already has.
                  params/*statement-handler* (nested-executor this)
                  *max-result-rows* max-result-rows
                  dq/*disable-planner* false]
          (with-stmt-timeout (:statement-timeout @session-state)
        ;; If aborted, reject everything except ROLLBACK / ROLLBACK TO /
        ;; SAVEPOINT … — the latter two match PG behavior where a client
        ;; can ROLLBACK TO a still-valid savepoint to recover without
        ;; aborting the whole tx. SQLSTATE 25P02 is the canonical code for
        ;; "current transaction is aborted, commands ignored until end of
        ;; transaction block" (in_failed_sql_transaction). Tag tx status
        ;; 'E' so the wire layer carries the right ReadyForQuery marker.
        ;; Check aborted-tx state. Allowed while aborted: COMMIT (which
        ;; rolls back), ROLLBACK, and ROLLBACK TO. RELEASE is *not* allowed:
        ;; PostgreSQL returns 25P02 and preserves the savepoint so a later
        ;; ROLLBACK TO can still recover.
            (if (and (:aborted? @tx-state)
                     (not (contains? #{:commit :rollback :rollback-to-savepoint}
                                     (:kind (cls/classify sql)))))
              (tag-tx-status
               (error-result
                "current transaction is aborted, commands ignored until end of transaction block"
                "25P02")
               tx-state)
              ;; A `$N` in Simple Query has nothing to bind to — PG
              ;; raises 42P02 rather than executing. Checked here rather
              ;; than in parse-sql because the extended path shares that
              ;; function and resolves placeholders at Bind.
              ;;
              ;; `execute` serves BOTH protocols — executePrepared
              ;; delegates here with *cached-parsed* bound — so that
              ;; binding is what distinguishes them. Without the guard
              ;; every prepared statement with a parameter would be
              ;; rejected.
              (if-let [pe (and (nil? *cached-parsed*)
                               (not *nested-statement?*)
                               (sql/simple-query-param-error sql))]
                (error-result (:message pe) (:sqlstate pe))
                (try
                  (when on-query (on-query sql))
                  (let [;; Check for temporal SET commands first
                        temporal-set (parse-temporal-set sql)
                        timeout-ms  (when-not temporal-set (parse-statement-timeout sql))]
                    (cond
                      temporal-set
                      (let [[k v] temporal-set]
                        (if v
                          (swap! session-state assoc k
                                 (case k
                                   :history   true
                                   :branch    (keyword v)
                                   :commit-id (try (java.util.UUID/fromString v)
                                                   (catch Exception _
                                                     (throw (ex-info "invalid commit UUID"
                                                                     {:error :invalid-text-representation
                                                                      :type "uuid"
                                                                      :value v}))))
                                   (parse-instant v)))
                          (swap! session-state dissoc k))
                        (empty-result "SET"))
                      timeout-ms
                      (do (if (zero? timeout-ms)
                            (swap! session-state dissoc :statement-timeout)
                            (swap! session-state assoc :statement-timeout timeout-ms))
                          (empty-result "SET"))
                      :else
                      (let [;; SQL:2011 `FOR VALID_TIME …` per-statement
                            ;; preprocessor: strip the clause and apply its
                            ;; override to apply-temporal for this query only.
                            ;; Session-state is untouched. See
                            ;; `datahike.pg.sql.temporal/preprocess`.
                            {stripped-sql :sql per-stmt-override :override}
                            (sql-temporal/preprocess sql)
                            sql stripped-sql
                            db (read-command-db conn tx-state session-state per-stmt-override sql)
                            schema (dbi/-schema db)
                            statement-basis (catalog-basis/capture db)
                      ;; Prepared-statement path: reuse the Parse-time result
                      ;; and resolve ParamRef placeholders against the bound
                      ;; values decoded by the wire layer. Simple Query and
                      ;; non-parameterized prepared statements re-parse — bump
                      ;; the dispatch counter only on the re-parse branch
                      ;; (Extended-Query Parse already counted at this.parse).
                            {parsed :parsed templated-bound :bound}
                            (if-let [cached *cached-parsed*]
                              (let [basis-current?
                                    (= (::catalog-basis (meta cached)) statement-basis)]
                                {:parsed
                                 (if-let [bound *cached-bound*]
                                   (let [;; Query-local rows and bound-value
                                       ;; materialisation are execution state.
                                       ;; Rebuild them only after choosing the
                                       ;; exact transaction/cursor/temporal DB
                                       ;; above. Catalog and execution refresh
                                       ;; share this one reparse.
                                         execution-materialization?
                                         (execution-local-plan? cached)
                                         cached (if (or (not basis-current?)
                                                        execution-materialization?)
                                                  (binding [params/*bound-params* (vec (rest bound))
                                                            params/*declared-param-oids*
                                                            (:declared-param-oids cached)]
                                                    (assoc (parse-prepared-session-sql sql schema db
                                                                                       temp-tables session-id session-state prepared-analyses cached)
                                                           :sql (:sql cached)
                                                           :declared-param-oids
                                                           (:declared-param-oids cached)))
                                                  cached)]
                                     (retain-select-shape-plan
                                      (coerce-bound-insert-candidates
                                       (resolve-param-refs cached bound) schema db)
                                      cached))
                                   cached)})
                              ;; Simple-protocol plan stability: rewrite
                              ;; bare number literals to $N so every cache
                              ;; layer (AST, parse result, datalog parse,
                              ;; plan) keys on ONE shape per statement
                              ;; family, then execute like a one-shot
                              ;; prepared statement. Any parse error on
                              ;; the templated form falls back to the
                              ;; original SQL untouched. Only reachable
                              ;; with *cached-parsed* nil (this if-let's
                              ;; else-branch), so the extended-query path
                              ;; never re-templates its $N statements.
                              (or (when-let [{tsql :sql tvals :params
                                              toids :param-oids}
                                             (template/parameterize-numbers sql)]
                                    ;; The literals' types have to be in
                                    ;; scope for the translation, not
                                    ;; recovered afterwards -- see
                                    ;; params/*declared-param-oids*. They are
                                    ;; also part of the parse-cache key, so
                                    ;; two statements that template alike but
                                    ;; typed differently do not share a plan.
                                    (let [p (binding [params/*declared-param-oids*
                                                      (when (seq toids)
                                                        (into {} (map-indexed
                                                                  (fn [i o] [(inc i) o]))
                                                              toids))]
                                              (parse-session-sql tsql schema db
                                                                 temp-tables session-id))]
                                      (when (and p (not= :error (:type p))
                                                 ;; Runtime subqueries reparse
                                                 ;; their inner SELECT during
                                                 ;; execution. A one-shot
                                                 ;; numeric template would
                                                 ;; leave its generated $N
                                                 ;; placeholders trapped in
                                                 ;; that inner SQL after the
                                                 ;; outer ParamRefs were
                                                 ;; resolved. Parse the
                                                 ;; original literal SQL for
                                                 ;; these plans instead.
                                                 (not (:runtime-subqueries? p))
                                                 ;; Rows produced while parsing a
                                                 ;; parameterized child cannot
                                                 ;; be repaired by substituting
                                                 ;; its outer ParamRefs. Parse
                                                 ;; the original literal SQL so
                                                 ;; the child receives values.
                                                 (not (:materialisation-params? p))
                                                 (contains? #{:select :update :delete}
                                                            (:type p)))
                                        (when bump-dispatch! (bump-dispatch! p))
                                        ;; ParamRefs are 1-indexed; prepend
                                        ;; an unused slot like the wire path.
                                        (let [bound (into [nil] tvals)]
                                          {:parsed (retain-select-shape-plan
                                                    (resolve-param-refs p bound)
                                                    p)
                                           ;; UPDATE/DELETE re-translate their
                                           ;; WHERE AST at execute time and eval
                                           ;; SET expressions against
                                           ;; *cached-bound* — carry the values
                                           ;; to the dispatch arms below, exactly
                                           ;; as executePrepared's binding does.
                                           :bound (when (not= :select (:type p))
                                                    bound)}))))
                                  {:parsed (let [p (parse-session-sql sql schema db
                                                                      temp-tables session-id)]
                                             (when bump-dispatch! (bump-dispatch! p))
                                             p)}))
                            ;; Even an otherwise unchanged SELECT with
                            ;; :in-args is rebuilt by resolve-nextval-markers
                            ;; below. Anchor its translated shape before that
                            ;; pass so result metadata remains cacheable.
                            parsed (retain-select-shape-plan
                                    parsed
                                    (or (::select-shape-plan parsed) parsed))
                            ;; Validate GENERATED ALWAYS against the translated
                            ;; row shape while implicit identity values are still
                            ;; distinguishable nextval markers. Once markers are
                            ;; resolved they are ordinary longs and provenance is
                            ;; intentionally gone.
                            _ (when (and (= :insert (:type parsed)) (not (:override-system? parsed)))
                                (reject-explicit-always-identities!
                                 (:tx-data parsed) (:table parsed) db))
                            ;; Sibling pass to ParamRef substitution: any
                            ;; `nextval('s')` markers left in tx-data/in-args
                            ;; resolve here against the live conn (PG's
                            ;; non-transactional nextval semantics).
                            ;;
                            ;; MUST run before freshen-tx-tempids: translate-
                            ;; insert puts the SAME marker object in both the
                            ;; `:db.fn/call` unique-check arg and the outer
                            ;; entity-map, and resolve-nextvals! dedups by
                            ;; object identity so one textual `nextval(...)`
                            ;; advances the sequence once. freshen-tx-tempids
                            ;; postwalk-rebuilds tx-data, which clones the
                            ;; marker into two distinct objects — running it
                            ;; first would defeat the dedup and double-bump.
                            parsed (if (= :insert (:type parsed))
                                     parsed
                                     (resolve-nextval-markers parsed conn tx-state session-state))
                            ;; Give a reused INSERT a fresh tempid per
                            ;; execution. parse-sql is LRU-cached and
                            ;; prepared statements are reused, so the cached
                            ;; gensym tempid would otherwise repeat across
                            ;; rows committed together in one implicit-tx
                            ;; group (executemany) and collapse them onto a
                            ;; single entity. See freshen-tx-tempids.
                            parsed (freshen-tx-tempids parsed)
                        ;; ctx is the dispatch context shared across every
                        ;; per-type executor. Keys:
                        ;;   :conn           — Datahike conn for THIS db
                        ;;   :session-id     — UUID, unique per pgwire connection
                        ;;   :session-state  — atom of session GUCs / temporal vars
                        ;;   :tx-state       — atom of {:in-tx? :aborted? :tx-buffer …}
                        ;;   :sql-prepared   — atom of session-scope PREPAREd stmts
                        ;;   :cursors        — atom of session-scope DECLAREd cursors
                        ;;   :silently-accept — set of reject-kinds to swallow as success
                        ;;   :handler        — the QueryHandler reify (for re-entrancy)
                        ;;   :sql            — the original SQL string
                        ;;   :db             — speculative or live Datahike db value
                        ;;   :schema         — (dbi/-schema db); cached to avoid repeated reach-in
                        ;;   :on-create-database / :on-delete-database
                        ;;                   — operator-supplied provisioning hooks for SQL
                        ;;                     CREATE/DROP DATABASE; nil → 0A000
                        ;;   :registry-atom  — server-level {name → conn} atom; CREATE/DROP
                        ;;                     DATABASE swap! through it
                        ;;   :copy-state     — atom holding the COPY-IN session
                        ;;                     (decoder, decoder fns, target table, batch
                        ;;                     accumulator, rows-processed counter); set
                        ;;                     by exec-copy-from-stdin, mutated by
                        ;;                     copyChunk/copyComplete/copyAbort callbacks
                            ctx {:conn conn
                                 :session-id session-id
                                 :session-state session-state
                                 :tx-state tx-state
                                 :sql-prepared sql-prepared
                                 :cursors cursors
                                 :copy-state copy-state
                                 :temp-tables temp-tables
                                 :batch-state batch-state
                                 :silently-accept silently-accept
                                 :handler this
                                 :sql sql
                                 :db db
                                 :schema schema
                                 :on-create-database on-create-database
                                 :on-delete-database on-delete-database
                                 :registry-atom registry-atom
                                 :unique-admissions
                                 (or (:unique-admissions opts)
                                     fallback-unique-admissions)
                                 :secondary-index-config secondary-index-config
                                 :secondary-index-build-timeout-ms
                                 secondary-index-build-timeout-ms
                                   ;; Optional `(fn [tx-data] -> tx-data)`
                                   ;; called BEFORE every INSERT/UPDATE/
                                   ;; DELETE's d/transact. Lets framework
                                   ;; consumers (e.g. datahike-accounting)
                                   ;; inject [:db.fn/call validate tx-data]
                                   ;; so their transactor-side validators
                                   ;; fire for SQL writes too. Default:
                                   ;; identity (no wrap).
                                   ;;
                                   ;; SCOPE: fires on auto-commit paths
                                   ;; (typical psql Simple Query) — both
                                   ;; the regular and batchable INSERT
                                   ;; flows. NOT yet wrapping in-tx
                                   ;; (BEGIN/COMMIT) writes, which buffer
                                   ;; via dc/with against a speculative
                                   ;; db and flush at commit; that path
                                   ;; would need wrap firing both
                                   ;; speculatively per-statement and at
                                   ;; commit. Track-issue follow-up.
                                 :tx-wrap (or tx-wrap identity)}]
                          ;; Implicit-transaction (extended-query groups):
                          ;; a write outside an explicit BEGIN opens an
                          ;; implicit tx so the rest of its message group
                          ;; (up to Sync) commits/rolls-back atomically.
                          ;; See open-implicit-tx! / commitImplicit and
                          ;; doc/design-alignment.md.
                        (reject-read-only-write! tx-state session-state parsed)
                        (when (and *implicit-tx-group*
                                   (not *snapshot-db*)
                                   (not (:in-tx? @tx-state))
                                   (or (contains? write-parse-types (:type parsed))
                                       (:for-update parsed)
                                       (and (#{:simple-multi :extended} *implicit-tx-group*)
                                            (copy-from? parsed))))
                          (open-implicit-tx! ctx))
                        (binding [params/*runtime-db* db
                                  params/*session-relations* (:session-relations parsed)
                                  regoid/*db* db
                                  regoid/*relation-db* db
                                    ;; Row projections (RETURNING, CHECK,
                                    ;; ON CONFLICT) run their plans the
                                    ;; way a SELECT runs, so a deferred
                                    ;; sequence call resolves.
                                  params/*row-execute*
                                  (fn [plan plan-db]
                                    (:results (select-rows (assoc ctx :db plan-db) plan)))
                                  *statement-catalog-basis*
                                  (when (contains? #{:insert :update :delete :truncate} (:type parsed))
                                    (if-let [certificate
                                             (when (:catalog-dependency-shape parsed)
                                               (schema-cached
                                                db [::admission-certificate
                                                    (:catalog-dependency-shape parsed)
                                                    (:catalog-target-name parsed)
                                                    (:table parsed) (:ns parsed)]
                                                #(catalog-admission/capture
                                                  db parsed
                                                  (cached-row-constraint-metadata db (:table parsed)))))]
                                      (vary-meta statement-basis assoc
                                                 ::catalog-admission/certificate certificate)
                                      statement-basis))]
                          (case (:type parsed)
                              ;; PostgreSQL aborts the transaction on ANY
                              ;; error inside a block. The exec-* paths
                              ;; that raise set `:aborted?` themselves, but
                              ;; a system handler returning an `error-result`
                              ;; did not -- so `DECLARE CURSOR WITH HOLD`
                              ;; inside a BEGIN reported its 0A000 and the
                              ;; NEXT statement ran, where PostgreSQL
                              ;; answers 25P02. One funnel, so every system
                              ;; statement gets it.
                            :system                (let [r (exec-system ctx parsed)]
                                                     (when (and (.error ^PgWireServer$QueryResult r)
                                                                (:in-tx? @tx-state))
                                                       (swap! tx-state assoc :aborted? true))
                                                     r)
                            :select                (exec-locking-statement
                                                    exec-select
                                                    (assoc ctx :reuse-statement-catalogs?
                                                           (nil? *cached-parsed*))
                                                    parsed)
                            :insert                (exec-locking-statement exec-insert ctx parsed)
                            ;; Templated simple-protocol UPDATE/DELETE ride
                            ;; the prepared-statement machinery: the exec
                            ;; paths re-translate WHERE and evaluate SET
                            ;; against *cached-bound* (1-indexed, slot 0
                            ;; unused), so bind the templater's captured
                            ;; literals here. `or` keeps the real
                            ;; executePrepared binding when not templated.
                            :update                (binding [*cached-bound*
                                                             (or templated-bound *cached-bound*)]
                                                     (exec-update ctx parsed))
                            :delete                (binding [*cached-bound*
                                                             (or templated-bound *cached-bound*)]
                                                     (exec-delete ctx parsed))
                            :truncate              (execute-ddl-invalidating
                                                    tx-state #(exec-truncate ctx parsed))
                            ;; Every DDL exec-* invalidates the per-schema cache.
                            ;; PG metadata (`:pg/not-null` etc.) lives on schema-
                            ;; attribute entities but not in `(dbi/-schema db)`, so
                            ;; identity-keyed caches can't detect a constraint
                            ;; add via ALTER TABLE without an explicit bust.
                            :ddl-create            (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create ctx parsed))
                            :ddl-create-view       (execute-ddl-invalidating
                                                    tx-state #(execute-ddl-create-view ctx parsed))
                            :ddl-create-sequence   (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-sequence ctx parsed))
                            :ddl-alter-sequence    (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-alter-sequence ctx parsed))
                            :ddl-add-column-identity (execute-ddl-invalidating
                                                      tx-state #(exec-add-column-identity ctx parsed))
                            :ddl-create-role       (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-role ctx parsed))
                            :ddl-drop-role         (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-role ctx parsed))
                            :ddl-schema            (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-schema ctx parsed))
                            :ddl-move-table-schema (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-schema ctx parsed))
                            :ddl-create-table-as   (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-table-as ctx parsed))
                            :ddl-create-table-like (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-table-like parsed))
                            :ddl-create-matview    (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-matview ctx parsed))
                            :ddl-refresh-matview   (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-refresh-matview ctx parsed))
                            :ddl-drop-matview      (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-matview ctx parsed))
                            :ddl-create-trigger    (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-trigger ctx parsed))
                            :ddl-drop-trigger      (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-trigger ctx parsed))
                            :ddl-create-function   (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-function ctx parsed))
                            :ddl-drop-function     (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-function ctx parsed))
                            :ddl-create-enum       (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-enum ctx parsed))
                            :ddl-alter-enum        (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-alter-enum ctx parsed))
                            :ddl-rename-enum       (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-rename-enum ctx parsed))
                            :ddl-drop-enum         (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-enum ctx parsed))
                            :ddl-create-composite  (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-composite ctx parsed))
                            :ddl-create-domain     (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-domain ctx parsed))
                            :ddl-drop-domain       (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-domain ctx parsed))
                            :savepoint             (exec-savepoint ctx parsed)
                            :release-savepoint     (exec-release-savepoint ctx parsed)
                            :rollback-to-savepoint (exec-rollback-to-savepoint ctx parsed)
                            :ddl-create-index      (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-create-index ctx parsed))
                            :ddl-drop-index        (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-index ctx parsed))
                            :ddl-alter             (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-alter ctx parsed))
                            :ddl-drop              (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop ctx parsed))
                            :ddl-drop-view         (execute-ddl-invalidating
                                                    tx-state #(execute-ddl-drop-view
                                                               (:conn ctx) parsed (:tx-state ctx)))
                            :ddl-drop-sequence     (execute-ddl-invalidating
                                                    tx-state #(exec-ddl-drop-sequence ctx parsed))
                            :set-operation         (exec-set-operation ctx parsed)
                            :full-join             (exec-full-join ctx parsed)
                            :error                 (exec-error ctx parsed)
                                  ;; fallback
                            (error-result (str "Unknown parse result type: " (:type parsed))))))))
                  (catch Exception e
                    (when (:in-tx? @tx-state) (swap! tx-state assoc :aborted? true))
                    (classified-error "" e)))))))))))

;; ============================================================================
;; Server lifecycle
;; ============================================================================

(defn- ->wire-notice
  ^PgWireServer$Notice [{:keys [severity sqlstate message fields]}]
  (PgWireServer$Notice. severity (or sqlstate "00000") (str message)
                        (when (seq fields)
                          (java.util.HashMap. ^java.util.Map
                           (into {} (map (fn [[k v]] [(name k) (str v)])) fields)))))

(defn- collecting-notices
  "Run `f` with a notice collector in scope and hang whatever it recorded
   on the QueryResult it returns. The wire layer emits one
   NoticeResponse each, ahead of the statement's own response.

   One seam for every entry point that runs a statement, so a notice
   raised deep in translation or execution reaches the client without
   each site knowing how."
  [f]
  (let [acc (atom [])
        result (binding [params/*notices* acc] (f))]
    (when (and (instance? PgWireServer$QueryResult result) (seq @acc))
      (set! (.-notices ^PgWireServer$QueryResult result)
            (java.util.ArrayList. ^java.util.Collection (mapv ->wire-notice @acc))))
    result))

(defn- scoped-handler
  "`handler`, every call made with Datahike resolving query symbols through
   `datahike.pg.resolve/symbol-resolver`, and every statement run with a
   notice collector in scope."
  ^PgWireServer$QueryHandler [^PgWireServer$QueryHandler h database-read-only?]
  (let [run (if database-read-only?
              (fn [f]
                (binding [*database-read-only?* true]
                  (pg-resolve/with-symbol-resolver (f))))
              (fn [f] (pg-resolve/with-symbol-resolver (f))))
        statement (fn [f]
                    (let [^PgWireServer$QueryResult result (collecting-notices #(run f))]
                      (when (and result (.error result))
                        (.markTransactionFailed h))
                      result))]
    (reify EmbeddedTransaction
      (stage-tx! [_ tx-data] (run #(stage-tx! h tx-data)))
      (embedded-replay-data [_] (run #(embedded-replay-data h)))
      PgWireServer$QueryHandler
      (execute [_ sql] (statement #(.execute h sql)))
      (executeInGroup [_ sql] (statement #(.executeInGroup h sql)))
      (executeInGroup [_ sql multi-statement?]
        (statement #(.executeInGroup h sql multi-statement?)))
      (endQueryGroup [_] (run #(.endQueryGroup h)))
      (bindSnapshot [_ sql n] (run #(.bindSnapshot h sql n)))
      (bindSnapshot [_ sql n parsed] (run #(.bindSnapshot h sql n parsed)))
      (executePortal [_ parsed params snapshot] (statement #(.executePortal h parsed params snapshot)))
      (parse [_ sql oids] (run #(.parse h sql oids)))
      (reparse [_ sql oids previous] (run #(.reparse h sql oids previous)))
      (describeParams [_ parsed] (run #(.describeParams h parsed)))
      (describeResult [_ parsed] (run #(.describeResult h parsed)))
      (executePrepared [_ parsed params] (statement #(.executePrepared h parsed params)))
      (planCacheToken [_] (run #(.planCacheToken h)))
      (setQueryString [_ sql] (.setQueryString h sql))
      (markTransactionFailed [_] (run #(.markTransactionFailed h)))
      (close [_] (run #(.close h)))
      (copyChunk [_ chunk] (run #(.copyChunk h chunk)))
      (copyComplete [_] (run #(.copyComplete h)))
      (copyAbort [_ reason] (run #(.copyAbort h reason)))
      (beginBatchScope [_] (run #(.beginBatchScope h)))
      (flushBatch [_ tx-data] (run #(.flushBatch h tx-data)))
      (discardBatch [_] (run #(.discardBatch h)))
      (commitImplicit [_] (run #(.commitImplicit h)))
      (rollbackImplicit [_] (run #(.rollbackImplicit h))))))

(defn make-query-handler
  "Create a PgWireServer.QueryHandler that dispatches SQL to Datahike.

   conn: a Datahike connection
   opts: optional map with
     :on-query         (fn [sql])  invoked on every SQL string
     :compat           :strict (default) | :permissive — named bundle
                       of features to silently accept, see compat-presets.
     :silently-accept  a set of reject-kinds to swallow on top of the
                       preset. Valid kinds: :grant :revoke :policy :rls
                       :create-extension. These return a synthetic
                       success tag (e.g. \"GRANT\") instead of SQLSTATE
                       0A000.
     :db-name          string — the database name this handler represents.
                       Returned by `current_database()`; defaults to
                       \"datahike\" when omitted.
     :registered-databases
                       seq of strings — all database names registered at
                       the server. Surfaced in the virtual `pg_database`
                       catalog so \\l and DatabaseMetaData enumerate the
                       server's tenancy. Typically supplied by
                       `start-server` with the keys of its registry;
                       omit for single-DB / bare-handler use.
     :dispatch-stats   optional atom; when supplied, the handler bumps
                       :fast-path-count or :full-parse-count on each
                       parse-sql invocation depending on whether
                       catalog/system-query? matched. Used by tests
                       and observability tooling to detect when an
                       upgrade silently demotes a probe to the slow
                       path.
     :max-result-rows positive integer — maximum rows returned by one SELECT
                       before SQLSTATE 54000 (default 100000). Set false to
                       disable the guard. Safe query shapes push cap+1 into
                       Datahike; every shape is checked before wire encoding.

   Supports temporal session variables:
     SET datahike.as_of = '2024-01-15T00:00:00Z'
     SET datahike.since = '2024-01-01T00:00:00Z'
     SET datahike.history = 'true'
     RESET datahike.as_of"
  ^PgWireServer$QueryHandler [conn & [opts]]
  ;; Every symbol a statement's queries name resolves through pg-datahike's
  ;; own table (datahike.pg.resolve), bound here for each call rather than
  ;; installed for the process: an application embedding this keeps its own
  ;; resolver.
  (scoped-handler
   (pg-resolve/with-symbol-resolver
     (make-query-handler* conn opts))
   (:database-read-only? opts)))

(defn ^:no-doc stage-embedded-replay
  "Stage mirror DML against an immutable writer basis and return transaction data."
  [db stage!]
  (with-open [handler (make-query-handler (delay db) {::embedded-staging? true})]
    (stage! handler)
    (embedded-replay-data handler)))

(defn- reject-unknown-db-handler
  "QueryHandler that rejects every query with SQLSTATE 3D000. Returned
   when the StartupMessage's `database` param doesn't match any entry
   in the registry — matches PG's behaviour for a non-existent DB."
  [db-name]
  (reify PgWireServer$QueryHandler
    (close [_])
    (parse [_ _ _]
      (throw (PgWireServer$PgProtocolException.
              "3D000" (str "database \"" db-name "\" does not exist"))))
    (describeParams [_ _] (int-array 0))
    (executePrepared [_ _ _]
      (-> (PgWireServer$QueryResult. (str "database \"" db-name "\" does not exist"))
          (.withSqlstate "3D000")))
    (execute [_ _]
      (-> (PgWireServer$QueryResult. (str "database \"" db-name "\" does not exist"))
          (.withSqlstate "3D000")))))

(defn- normalize-registry
  "Accept either a single Datahike conn or a {name → conn} map and
   return a map. When given a single conn, name it `default-name` so
   `start-server` callers that don't care about multi-tenancy still get
   working `current_database()` + `pg_database` without extra ceremony."
  [conn-or-registry default-name]
  (if (map? conn-or-registry)
    conn-or-registry
    {default-name conn-or-registry}))

(defn- parse-db-name
  "Split a StartupMessage `database` value into [base-name branch].
   Accepts `base[:branch]` — `:branch` is optional and, when present,
   seeds the handler's session-state so every query against the
   connection reads/writes-read-path against that branch.

   Returns [base-name branch-keyword-or-nil]."
  [^String database]
  (if-let [idx (and database (.indexOf database ":"))]
    (if (neg? idx)
      [database nil]
      [(.substring database 0 idx)
       (keyword (.substring database (inc idx)))])
    [database nil]))

(defn- connect-branch
  "Acquire a Datahike connection whose reader and writer are both pinned to
   `branch`. The returned connection is reference-counted by Datahike and must
   be released once by the query handler that requested it."
  [conn branch]
  (d/connect (assoc (:config @conn) :branch branch)))

(defn make-query-handler-factory
  "Build a QueryHandlerFactory that routes on the StartupMessage's
   `database` parameter.

   registry: {name → conn} map of database name to Datahike conn.
   opts:     forwarded to make-query-handler (e.g. :on-query, :compat).

   Clients that pass `database=X` land on `(registry \"X\")`. An optional
   `:branch` suffix — `database=X:feature` — pins the connection's
   session-state to the `:feature` branch from the first query. Both
   the `current_database()` reply and the `pg_database` catalog still
   report the base name; the branch is a session-state detail.

   Unknown base-names get a handler that errors every query with 3D000
   invalid_catalog_name — matching PG's behaviour on a non-existent db.

   Intended for callers who want to wrap their own PgWireServer (e.g.
   custom host/port binding); `start-server` uses it internally."
  ^PgWireServer$QueryHandlerFactory [registry-or-atom & [opts]]
  ;; Accept either a plain map (legacy) or an atom around one (new).
  ;; Wrapping a plain map in a fresh atom gives a single, internal
  ;; mutable surface for the SQL `CREATE/DROP DATABASE` handlers and
  ;; `add-database!` / `remove-database!` to share — without
  ;; changing the call shapes that were already public.
  (let [registry-atom (if (instance? clojure.lang.Atom registry-or-atom)
                        registry-or-atom
                        (atom registry-or-atom))
        unique-admissions (or (:unique-admissions opts) (atom {}))
        opts (assoc opts
                    :registry-atom registry-atom
                    :unique-admissions unique-admissions)]
    (reify PgWireServer$QueryHandlerFactory
      (validateStartup [_ startup-params]
        (let [registry @registry-atom
              raw (or (.get ^java.util.Map startup-params "database")
                      (first (keys registry)))
              [requested _] (parse-db-name raw)]
          (when-not (and (contains? registry requested)
                         (or (not (:database-read-only? opts)) (not (str/includes? raw ":"))))
            (throw (PgWireServer$PgProtocolException.
                    "3D000"
                    (str "database \"" requested "\" does not exist"))))))
      (create [_]
        ;; No startup params available (shouldn't happen with the real
        ;; Java server, but keep it safe). Use the first registered name.
        (let [registry @registry-atom
              names (vec (keys registry))]
          (make-query-handler (get registry (first names))
                              (assoc opts :db-name (first names)
                                     :registered-databases names))))
      (create [_ startup-params]
        (let [registry @registry-atom
              names (vec (keys registry))
              raw (or (.get ^java.util.Map startup-params "database")
                      (first names))
              [requested branch] (parse-db-name raw)
              initial-timeout
              (parse-startup-statement-timeout
               (.get ^java.util.Map startup-params "options"))
              ;; libpq turns PGDATESTYLE into a startup parameter, which
              ;; is how pg_regress asks for `Postgres, MDY` -- it never
              ;; sends a SET. Ignoring it meant every date in that whole
              ;; suite was rendered in the wrong style.
              initial-date-style
              (some-> (or (.get ^java.util.Map startup-params "DateStyle")
                          (.get ^java.util.Map startup-params "datestyle")
                          (some-> ^String (.get ^java.util.Map startup-params "options")
                                  (->> (re-find #"(?i)-c\s*datestyle=([^\s]+)"))
                                  second))
                      (types/parse-date-style [:iso :mdy]))
              initial-settings (startup-settings startup-params)
              handler-opts (cond-> (assoc opts
                                          :db-name requested
                                          :registered-databases names
                                          :initial-settings initial-settings)
                             (some? initial-timeout)
                             (assoc :initial-statement-timeout initial-timeout)
                             (some? initial-date-style)
                             (assoc :initial-date-style initial-date-style))]
          (if-let [conn (get registry requested)]
            (if branch
              (let [branch-conn (connect-branch conn branch)]
                (try
                  (admit-unique-index-enforcement! branch-conn unique-admissions)
                  (make-query-handler branch-conn
                                      (assoc handler-opts
                                             :release-conn-on-close? true))
                  (catch Throwable e
                    (d/release branch-conn)
                    (throw e))))
              (make-query-handler conn handler-opts))
            (reject-unknown-db-handler requested)))))))

(defn password-authenticator
  "Adapt `(fn [connection password-chars] -> boolean)` to the pgwire
   PasswordAuthenticator interface. `connection` contains `:user`,
   `:database`, `:remote-address`, `:tls?`, and `:startup-parameters`.

   The password is a mutable char array which is cleared immediately after the
   callback returns. Do not retain it. Authentication failures must return
   false rather than exposing a reason to the client."
  ^PgWireServer$PasswordAuthenticator [f]
  (reify PgWireServer$PasswordAuthenticator
    (authenticate [_ context password]
      (boolean
       (f {:user (.getUser context)
           :database (.getDatabase context)
           :remote-address (.getRemoteAddress context)
           :tls? (.isTls context)
           :startup-parameters (into {} (.getStartupParameters context))}
          password)))))

(defn users-authenticator
  "Build a constant-time password authenticator from `{username password}`.
   Intended for small deployment-owned credential maps, not as a user store."
  ^PgWireServer$PasswordAuthenticator [users]
  (when-let [[user _] (first (filter (fn [[user password]]
                                       (or (str/blank? (str user))
                                           (str/blank? (str password))))
                                     users))]
    (throw (ex-info "pgwire usernames and passwords must be nonblank"
                    {:type :datahike.pg/invalid-auth-config
                     :user user})))
  (let [digest (fn [^String value]
                 (.digest (MessageDigest/getInstance "SHA-256")
                          (.getBytes value StandardCharsets/UTF_8)))
        expected (into {} (map (fn [[user password]]
                                 [(str user) (digest (str password))])) users)
        missing (byte-array 32)]
    (password-authenticator
     (fn [{:keys [user]} password]
       (let [candidate-bytes (.getBytes (String. ^chars password)
                                        StandardCharsets/UTF_8)]
         (try
           (let [candidate (.digest (MessageDigest/getInstance "SHA-256")
                                    candidate-bytes)]
             (MessageDigest/isEqual ^bytes (get expected user missing)
                                    ^bytes candidate))
           (finally
             (Arrays/fill candidate-bytes (byte 0)))))))))

(defn ssl-context-from-pkcs12
  "Load a server SSLContext from a PKCS#12 keystore.

   `password` unlocks both the keystore and its private key. Operators can
   generate or convert this deployment artefact with `keytool` or OpenSSL."
  ^SSLContext [path password]
  (let [password-chars (.toCharArray (str password))
        keystore (KeyStore/getInstance "PKCS12")]
    (try
      (with-open [in (FileInputStream. (str path))]
        (.load keystore in password-chars))
      (let [kmf (KeyManagerFactory/getInstance
                 (KeyManagerFactory/getDefaultAlgorithm))
            context (SSLContext/getInstance "TLS")]
        (.init kmf keystore password-chars)
        (.init context (.getKeyManagers kmf) nil (SecureRandom.))
        context)
      (finally
        (Arrays/fill password-chars \u0000)))))

(defn- loopback-host? [host]
  (try
    (let [addresses (InetAddress/getAllByName (str host))]
      (and (pos? (alength addresses))
           (every? #(.isLoopbackAddress ^InetAddress %) addresses)))
    (catch Exception _ false)))

(defn- resolve-wire-security [{:keys [host users authenticator ssl-context tls
                                      require-tls?]}]
  (when (and users authenticator)
    (throw (ex-info ":users and :authenticator are mutually exclusive"
                    {:type :datahike.pg/invalid-auth-config})))
  (when (and ssl-context tls)
    (throw (ex-info ":ssl-context and :tls are mutually exclusive"
                    {:type :datahike.pg/invalid-tls-config})))
  (let [auth (cond
               (instance? PgWireServer$PasswordAuthenticator authenticator)
               authenticator

               authenticator (password-authenticator authenticator)
               users (users-authenticator users))
        ssl (or ssl-context
                (when tls
                  (ssl-context-from-pkcs12 (:keystore tls)
                                           (:keystore-password tls))))
        public? (not (loopback-host? host))]
    (when (and public?
               (not (and auth ssl)))
      (throw (ex-info
              "non-loopback pgwire binds require password authentication and TLS"
              {:type :datahike.pg/unsafe-bind :host host})))
    (when (and require-tls? (nil? ssl))
      (throw (ex-info ":require-tls? needs :tls or :ssl-context"
                      {:type :datahike.pg/invalid-tls-config})))
    [auth ssl (or public? require-tls?)]))

(defn start-server
  "Start a PostgreSQL wire protocol server for one or more Datahike
   connections.

   `conn-or-registry` is either:
     - a single Datahike conn (convenience — treated as
       `{\"datahike\" conn}`), or
     - a map `{name → conn}` of database name to conn. Clients route
       via the StartupMessage `database` parameter (e.g.
       `jdbc:postgresql://…/prod` lands on the `\"prod\"` conn).

   Options:
     :port      — Port to listen on (default 5432)
     :host      — Host to bind to (default \"127.0.0.1\")
     :users     — Small deployment-owned `{username password}` map. Mutually
                  exclusive with :authenticator.
     :authenticator
                — PgWireServer.PasswordAuthenticator or
                  `(fn [connection password-chars] -> boolean)`.
     :ssl-context
                — Preconfigured javax.net.ssl.SSLContext.
     :tls       — `{:keystore path :keystore-password secret}` shorthand for
                  a PKCS#12 server keystore. Mutually exclusive with
                  :ssl-context.
     :require-tls?
                — Reject plaintext startup before requesting a password.
                  Automatically true for every non-loopback bind.
     :on-query  — Callback (fn [sql-string]) for logging
     :database-read-only?
                — Reject SQL writes for every database on this listener.
     :max-result-rows
                — Maximum rows returned by one SELECT before SQLSTATE 54000
                  (default 100000). Set false to disable the guard.
     :default   — Database name used when `conn-or-registry` is a bare
                  conn (default \"datahike\"). Ignored when a map is
                  supplied.
     :on-create-database
                — Hook (fn [db-name parsed-options]) -> conn that runs
                  when a SQL client issues `CREATE DATABASE name [WITH …]`.
                  Without this hook configured, `CREATE DATABASE`
                  returns SQLSTATE 0A000 (provisioning from SQL is a
                  deployment policy decision, not a default). See
                  `datahike.pg.sql.database/db-from-template` for the
                  common template-driven helper.
     :on-delete-database
                — Hook (fn [db-name conn parsed-options]) that runs on
                  `DROP DATABASE name`. Should release the conn and
                  delete the backing store. Symmetric with
                  `:on-create-database`; without it, DROP DATABASE
                  returns 0A000.
     :database-template
                — Convenience shorthand: a partial datahike config
                  template that pg-datahike uses to build both
                  `:on-create-database` and `:on-delete-database` via
                  `db-from-template` / `db-delete-from-template`. The
                  template can interpolate `{{name}}` in string values
                  (handy for file backends with per-database paths).
                  Mutually composable with the explicit hooks; if both
                  are given, the explicit hook wins.

   Returns a map with :server (PgWireServer), :registry-atom (an atom
   holding the live {name → conn} map — mutated by SQL CREATE/DROP
   DATABASE and `add-database!` / `remove-database!`), :port, :host.

   Examples:
     ;; single DB, no SQL provisioning
     (def srv (pg/start-server conn {:port 5433}))

     ;; multi-DB, static
     (def srv (pg/start-server {\"prod\" prod-conn
                                \"staging\" staging-conn}
                               {:port 5432}))

     ;; SQL CREATE/DROP DATABASE provisioned in-memory
     (def srv (pg/start-server {}
                {:port 5432
                 :database-template {:store {:backend :memory}
                                     :schema-flexibility :write}}))

     (pg/stop-server srv)"
  [conn-or-registry & [{:keys [port host default
                               on-create-database on-delete-database
                               database-template]
                        :or {port 5432 host "127.0.0.1" default "datahike"}
                        :as opts}]]
  (let [registry (normalize-registry conn-or-registry default)
        registry-atom (atom registry)
        ;; Build hooks from template if not explicitly supplied. The
        ;; explicit hook wins over the template-built one — operators
        ;; who want different create/delete behavior just pass the fns.
        on-create (or on-create-database
                      (when database-template
                        (require 'datahike.pg.sql.database)
                        ((resolve 'datahike.pg.sql.database/db-from-template)
                         database-template)))
        on-delete (or on-delete-database
                      (when database-template
                        (require 'datahike.pg.sql.database)
                        ((resolve 'datahike.pg.sql.database/db-delete-from-template)
                         database-template)))
        unique-admissions (atom {})
        factory-opts (-> (select-keys opts [:on-query :compat :silently-accept
                                            :dispatch-stats :tx-wrap
                                            :max-result-rows :database-read-only?
                                            :secondary-index-config
                                            :secondary-index-build-timeout-ms])
                         (assoc :unique-admissions unique-admissions)
                         (cond-> on-create (assoc :on-create-database on-create)
                                 on-delete (assoc :on-delete-database on-delete)))
        _ (doseq [[_ conn] registry]
            (admit-unique-index-enforcement! conn unique-admissions))
        factory  (make-query-handler-factory registry-atom factory-opts)
        [auth ssl require-tls?] (resolve-wire-security (assoc opts :host host))
        server   (PgWireServer. (int port) ^String host factory auth ssl
                                (boolean require-tls?))]
    (.start server)
    (println (str "Datahike PgWire server listening on " host ":" port
                  " — databases: " (vec (keys registry))))
    {:server server :registry-atom registry-atom
     :unique-admissions unique-admissions :port port :host host}))

(defn add-database!
  "Add a Datahike conn to a running pg-datahike server's registry under
   `name`. Subsequent client connections with `database=name` will
   route to it. Returns the new registry contents.

   Symmetric with the SQL `CREATE DATABASE` path: `add-database!` is
   the Clojure-side knob, `:on-create-database` is the SQL-side
   knob, and they share the same atom so either source is visible
   to both."
  [server-result name conn]
  (admit-unique-index-enforcement!
   conn (or (:unique-admissions server-result) fallback-unique-admissions))
  (swap! (:registry-atom server-result) assoc name conn))

(defn remove-database!
  "Remove a database from a running pg-datahike server's registry.
   Does NOT release the conn or delete the backing store — that's
   the operator's call. Returns the new registry contents."
  [server-result name]
  (when-let [conn (get @(:registry-atom server-result) name)]
    (forget-unique-admissions!
     (or (:unique-admissions server-result) fallback-unique-admissions)
     (get-in (dbi/-config (d/db conn)) [:store :id]) nil))
  (swap! (:registry-atom server-result) dissoc name))

(defn databases
  "Return the current set of database names registered with the server."
  [server-result]
  (set (keys @(:registry-atom server-result))))

(defn stop-server
  "Stop a running PgWire server."
  [{:keys [^PgWireServer server]}]
  (when server
    (.stop server)
    (println "Datahike PgWire server stopped.")))
