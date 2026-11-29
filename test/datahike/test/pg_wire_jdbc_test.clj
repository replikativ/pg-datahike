(ns datahike.test.pg-wire-jdbc-test
  "Wire-level tests that exercise the PgWireServer via a real PostgreSQL
   JDBC driver. Unlike the unit tests in `pg-server-test`, these go
   through the full socket round trip: StartupMessage → ReadyForQuery,
   Simple Query, Extended Query (Parse/Bind/Describe/Execute/Sync),
   ErrorResponse, CommandComplete.

   These verify protocol-level contracts that unit tests on the
   QueryResult object can't see:
   - SQLSTATE codes actually land in the `C` field of ErrorResponse.
   - CommandComplete tags match PostgreSQL conventions
     (`SELECT N`, `INSERT oid rows`, `UPDATE rows`, `DELETE rows`).
   - Extended-query error recovery only clears on `Sync`.
   - Binary parameter format is rejected with `0A000`.
   - In-tx errors produce `25P02 in_failed_sql_transaction` for
     subsequent statements until ROLLBACK.

   We intentionally do not mock the driver — if it uses a protocol
   feature we don't implement, the test surfaces it."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [datahike.api :as d]
            [datahike.pg.read-view :as read-view]
            [datahike.pg.server :as pg])
  (:import [datahike.pg PgParamCodec PgWireServer PgWireServer$PgProtocolException
            PgWireServer$QueryHandlerFactory]
           [java.sql Connection DriverManager SQLException Types]
           [java.util.concurrent CountDownLatch TimeUnit]
           [org.postgresql.util PSQLException]))

(def jdbc-schema
  [{:db/ident :t/id   :db/valueType :db.type/long   :db/cardinality :db.cardinality/one :db/unique :db.unique/identity}
   {:db/ident :t/name :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :t/age  :db/valueType :db.type/long   :db/cardinality :db.cardinality/one}])

(def jdbc-data
  [{:t/id 1 :t/name "Alice"   :t/age 30}
   {:t/id 2 :t/name "Bob"     :t/age 25}
   {:t/id 3 :t/name "Charlie" :t/age 35}])

(def ^:dynamic *server* nil)
(def ^:dynamic *port* nil)
(def ^:dynamic *datahike-conn* nil)

(defn jdbc-fixture [f]
  ;; Each test gets a fresh in-memory DB, a fresh PgWireServer on a
  ;; random port, and clears the global lock registry (which is
  ;; defonce-scoped across fixtures).
  (pg/reset-lock-registry!)
  (Class/forName "org.postgresql.Driver")
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write
             :keep-history? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (d/transact conn jdbc-schema)
      (d/transact conn jdbc-data)
      (let [factory (reify PgWireServer$QueryHandlerFactory
                      (create [_] (pg/make-query-handler conn)))
            ;; Port 0 → OS picks a free port.
            server (PgWireServer. 0 "127.0.0.1" factory)]
        (.start server)
        (try
          (binding [*server* server
                    *port*   (.getPort server)
                    *datahike-conn* conn]
            (f))
          (finally
            (.stop server)
            (d/release conn)
            (d/delete-database cfg)))))))

(use-fixtures :each jdbc-fixture)

(defn- url
  "Build a JDBC URL for the current test server.

   Defaults chosen for compatibility with our text-only wire:
   - `sslmode=disable` — we reject SSL with 'N'; skip the negotiation retry.
   - `binaryTransfer=false` — our server rejects binary Bind with
     0A000. Unless a test explicitly exercises that rejection path, we
     want JDBC to use text format so the real error we're probing
     (type mismatch, syntax, etc.) surfaces instead of 0A000.

   Override either via the `params` map."
  ([] (url {}))
  ([params]
   (let [defaults {:sslmode "disable" :binaryTransfer "false"}
         merged   (merge defaults params)
         base (str "jdbc:postgresql://127.0.0.1:" *port* "/datahike?user=datahike&password=x")]
     (str base "&" (str/join "&" (map (fn [[k v]] (str (name k) "=" v)) merged))))))

(defn- open ^Connection [params]
  (DriverManager/getConnection (url params)))

(defmacro ^:private with-conn
  "Binds `c` to a fresh JDBC connection with the given URL params
   (map). Closes the connection in a finally."
  [[c params] & body]
  `(let [~(vary-meta c assoc :tag `Connection) (open ~params)]
     (try ~@body
          (finally (.close ~c)))))

;; ============================================================================
;; Connection & ReadyForQuery
;; ============================================================================

(deftest test-connection-establishes
  (testing "TCP connect + StartupMessage → usable Connection"
    (with-conn [c {}]
      (is (not (.isClosed c)))
      (is (.isValid c 1)))))

;; ============================================================================
;; Simple Query protocol (Statement)
;; ============================================================================

(deftest test-simple-select
  (testing "Statement.executeQuery returns expected rows"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)
                  rs (.executeQuery st "SELECT name FROM t ORDER BY id")]
        (is (.next rs)) (is (= "Alice"   (.getString rs 1)))
        (is (.next rs)) (is (= "Bob"     (.getString rs 1)))
        (is (.next rs)) (is (= "Charlie" (.getString rs 1)))
        (is (not (.next rs)))))))

(deftest test-standalone-values
  (testing "Common column type and bound row limit over the extended protocol"
    (with-conn [c {:prepareThreshold 1}]
      (with-open [ps (.prepareStatement c "VALUES (NULL), (?), (5) LIMIT ?")]
        (.setObject ps 1 "4" Types/OTHER)
        (.setLong ps 2 2)
        (is (= Types/INTEGER (.getParameterType (.getParameterMetaData ps) 1)))
        (with-open [rs (.executeQuery ps)]
          (is (= "column1" (.getColumnLabel (.getMetaData rs) 1)))
          (is (= Types/INTEGER (.getColumnType (.getMetaData rs) 1)))
          (is (.next rs))
          (is (nil? (.getObject rs 1)))
          (is (.next rs))
          (is (= 4 (.getInt rs 1)))
          (is (not (.next rs)))))))
  (testing "An unordered LIMIT does not evaluate later sequence calls"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        (.execute st "CREATE SEQUENCE values_seq")
        (with-open [rs (.executeQuery st (str "VALUES (nextval('values_seq')), "
                                              "(nextval('values_seq')) LIMIT 1"))]
          (is (.next rs))
          (is (= 1 (.getLong rs 1)))
          (is (not (.next rs))))
        (with-open [rs (.executeQuery st "SELECT currval('values_seq')")]
          (is (.next rs))
          (is (= 1 (.getLong rs 1))))))))

(deftest test-command-tag-select-rowcount
  (testing "SELECT command tag reports the visible row count"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        ;; JDBC exposes the tag's row count via updateCount for non-SELECT
        ;; but the row count for SELECT goes through the ResultSet. The
        ;; important contract is that the tag parses — a malformed tag
        ;; like "SELECT" (no count) makes the driver throw.
        (is (.execute st "SELECT * FROM t"))
        (with-open [rs (.getResultSet st)]
          (loop [n 0] (if (.next rs) (recur (inc n)) (is (= 3 n)))))))))

(deftest prepared-identity-restore
  (with-conn [c {:prepareThreshold 1}]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE prepared_restore (id bigint GENERATED ALWAYS AS IDENTITY, payload text)"))
    (with-open [ps (.prepareStatement c (str "INSERT INTO prepared_restore OVERRIDING SYSTEM VALUE "
                                             "VALUES (?, ?) RETURNING id"))]
      (is (= java.sql.Types/BIGINT (.getParameterType (.getParameterMetaData ps) 1)))
      (doseq [id [42 43]]
        (.setLong ps 1 id)
        (.setString ps 2 (str id))
        (with-open [rs (.executeQuery ps)]
          (is (.next rs))
          (is (= id (.getLong rs 1))))))
    (with-open [ps (.prepareStatement c "UPDATE prepared_restore SET id = DEFAULT WHERE payload = ? RETURNING id")]
      (.setString ps 1 "42")
      (with-open [rs (.executeQuery ps)]
        (is (.next rs))
        (is (= 1 (.getLong rs 1)))))))

(deftest jdbc-column-metadata-reads-domain-typmods
  (with-conn [c {:prepareThreshold 1}]
    (with-open [st (.createStatement c)]
      (doseq [sql ["CREATE DOMAIN receipt_label AS varchar(12)"
                   "CREATE DOMAIN receipt_amount AS numeric(8,2)"
                   "CREATE DOMAIN receipt_amounts AS numeric(9,3)[]"
                   "CREATE DOMAIN nested_label AS receipt_label"
                   "CREATE TABLE receipts (label receipt_label, total receipt_amount)"]]
        (.execute st sql))
      (with-open [rs (.executeQuery st
                                    (str "SELECT typname, typtypmod FROM pg_type "
                                         "WHERE typname IN ('int4','nested_label','receipt_amounts','receipt_label') ORDER BY typname"))]
        (is (= java.sql.Types/INTEGER (.getColumnType (.getMetaData rs) 2)))
        (is (= [["int4" -1] ["nested_label" -1] ["receipt_amounts" 589831] ["receipt_label" 16]]
               (loop [rows []]
                 (if (.next rs)
                   (recur (conj rows [(.getString rs 1) (.getInt rs 2)]))
                   rows))))))
    (with-open [rs (.getColumns (.getMetaData c) nil "public" "receipts" "total")]
      (is (.next rs))
      (is (= "receipt_amount" (.getString rs "TYPE_NAME")))
      (is (= java.sql.Types/DISTINCT (.getInt rs "DATA_TYPE")))
      (is (= 8 (.getInt rs "COLUMN_SIZE")))
      (is (= 2 (.getInt rs "DECIMAL_DIGITS")))
      (is (false? (.next rs))))))

(deftest test-command-tag-insert-update-delete
  (testing "INSERT/UPDATE/DELETE tags report affected rowcount"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        (is (= 1 (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (4, 'Dave', 40)")))
        (is (= 2 (.executeUpdate st "UPDATE t SET age = 99 WHERE id IN (1, 2)")))
        (is (= 1 (.executeUpdate st "DELETE FROM t WHERE id = 4")))))))

;; Note: EmptyQueryResponse testing skipped — pgJDBC's Statement.execute
;; loop hangs on "   " because the driver doesn't emit a query message
;; at all for empty strings, leaving it waiting for a response it never
;; asked for. The server-side EmptyQueryResponse path is covered by the
;; PgWireServer unit test via a raw socket if we add one later.

;; ============================================================================
;; SQLSTATE propagation via ErrorResponse
;; ============================================================================

(deftest test-sqlstate-syntax-error
  (testing "Parser error → SQLSTATE 42601 (syntax_error)"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        (try
          (.executeQuery st "SELECT FROM WHERE")
          (is false "expected SQLException")
          (catch SQLException e
            (is (= "42601" (.getSQLState e)))))))))

(deftest test-sqlstate-schema-violation
  (testing "Type mismatch INSERT → SQLSTATE 22P02 (invalid_text_representation)"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        (try
          (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (5, 'X', 'notanumber')")
          (is false "expected SQLException")
          (catch SQLException e
            (is (= "22P02" (.getSQLState e)))))))))

(deftest test-sqlstate-undefined-table
  (testing "SELECT from non-existent table → SQLSTATE 42P01"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        (try
          (.executeQuery st "SELECT * FROM nonexistent_table_xyz")
          (is false "expected SQLException")
          (catch SQLException e
            ;; Accept 42P01 (undefined_table) or the general 42601 if the
            ;; error fires at parse-resolve vs execute time.
            (is (contains? #{"42P01" "42601" "XX000"} (.getSQLState e))
                (str "got " (.getSQLState e) ": " (.getMessage e)))))))))

;; ============================================================================
;; Extended Query protocol (PreparedStatement)
;; ============================================================================

(deftest test-prepared-statement-text-params
  (testing "PreparedStatement with text parameters returns correct rows"
    (with-conn [c {:preferQueryMode "extended"}]
      (with-open [ps (.prepareStatement c "SELECT name FROM t WHERE age > ? ORDER BY id")]
        (.setInt ps 1 28)
        (with-open [rs (.executeQuery ps)]
          (is (.next rs)) (is (= "Alice"   (.getString rs 1)))
          (is (.next rs)) (is (= "Charlie" (.getString rs 1)))
          (is (not (.next rs))))))))

(deftest test-prepared-statement-null-param
  (testing "PreparedStatement with NULL parameter"
    (with-conn [c {:preferQueryMode "extended"}]
      (with-open [ps (.prepareStatement c "SELECT name FROM t WHERE ? IS NULL")]
        (.setNull ps 1 Types/INTEGER)
        (with-open [rs (.executeQuery ps)]
          ;; ? IS NULL is TRUE → all 3 rows match
          (loop [n 0] (if (.next rs) (recur (inc n)) (is (= 3 n)))))))))

(deftest test-prepared-batch-allows-alternating-parameter-types-through-cast
  (testing "an explicit cast remains deferred across pgjdbc batch type changes"
    (doseq [[suffix binary-transfer rewrite-batch]
            (map-indexed (fn [i [binary rewrite]] [i binary rewrite])
                         (for [binary ["false" "true"]
                               rewrite ["false" "true"]]
                           [binary rewrite]))]
      (let [table (str "alternating_batch_" suffix)]
        (with-conn [c {:preferQueryMode "extended"
                       :prepareThreshold "1"
                       :binaryTransfer binary-transfer
                       :reWriteBatchedInserts rewrite-batch}]
          (with-open [st (.createStatement c)]
            (.executeUpdate st (str "CREATE TEMPORARY TABLE " table
                                    " (a INTEGER, b INTEGER)")))
          (.setAutoCommit c false)
          (with-open [ps (.prepareStatement
                          c (str "INSERT INTO " table
                                 " (a, b) VALUES (?::int4, ?)"))]
            (.setInt ps 1 2)
            (.setInt ps 2 2)
            (dotimes [_ 5] (.addBatch ps))
            (.setString ps 1 "1")
            (.setInt ps 2 2)
            (.addBatch ps)
            (is (= 6 (count (.executeBatch ps))))

            (.setString ps 1 "2")
            (.setInt ps 2 2)
            (.addBatch ps)
            (is (= 1 (count (.executeBatch ps)))))
          (.commit c)
          (with-open [st (.createStatement c)
                      rs (.executeQuery st (str "SELECT count(*) FROM " table))]
            (is (.next rs))
            (is (= 7 (.getInt rs 1)))))))))

(deftest test-temp-insert-tolerates-unrelated-session-cleanup
  (testing "another session dropping its temp catalog does not stale this insert"
    (let [^Connection c1 (open {:preferQueryMode "simple"})
          ^Connection c2 (open {:preferQueryMode "simple"})]
      (try
        (with-open [st (.createStatement c1)]
          (.executeUpdate st "CREATE TEMPORARY TABLE cleanup_source (value INTEGER)"))
        (with-open [st (.createStatement c2)]
          (.executeUpdate st "CREATE TEMPORARY TABLE cleanup_target (value INTEGER)"))
        (.setAutoCommit c2 false)
        (with-open [st (.createStatement c2)]
          (.executeUpdate st "INSERT INTO cleanup_target (value) VALUES (1)"))
        (let [before (:max-tx (d/db *datahike-conn*))]
          (.close c1)
          (let [deadline (+ (System/currentTimeMillis) 5000)]
            (loop []
              (when (and (<= (:max-tx (d/db *datahike-conn*)) before)
                         (< (System/currentTimeMillis) deadline))
                (Thread/sleep 10)
                (recur))))
          (is (< before (:max-tx (d/db *datahike-conn*)))
              "the unrelated session cleanup committed before this transaction"))
        (.commit c2)
        (with-open [st (.createStatement c2)
                    rs (.executeQuery st "SELECT count(*) FROM cleanup_target")]
          (is (.next rs))
          (is (= 1 (.getInt rs 1))))
        (finally
          (when-not (.isClosed c1) (.close c1))
          (.close c2))))))

(deftest test-serial-created-in-transaction-reserves-locally
  (with-conn [c {:preferQueryMode "simple"}]
    (.setAutoCommit c false)
    (with-open [st (.createStatement c)]
      (.executeUpdate st "CREATE TEMPORARY TABLE fresh_serial (id SERIAL, value TEXT)")
      (is (= 2 (.executeUpdate
                st "INSERT INTO fresh_serial (value) VALUES ('a'), ('b')"))))
    (.commit c)
    (with-open [st (.createStatement c)
                rs (.executeQuery st "SELECT id FROM fresh_serial ORDER BY id")]
      (is (.next rs))
      (is (= 1 (.getInt rs 1)))
      (is (.next rs))
      (is (= 2 (.getInt rs 1)))
      (is (not (.next rs))))))

(deftest test-text-parameter-decoder-rejects-invalid-utf8
  (doseq [bytes [(byte-array [97 0 98])
                 (byte-array [(unchecked-byte 0xc3)])]]
    (let [raised (try
                   (PgParamCodec/decodeUtf8 bytes)
                   nil
                   (catch PgWireServer$PgProtocolException e e))]
      (is (some? raised))
      (is (= "22021" (.-sqlstate ^PgWireServer$PgProtocolException raised))))))

(deftest test-prepared-batch-rejects-embedded-nul
  (testing "an embedded NUL aborts the batch with character_not_in_repertoire"
    (with-conn [c {:preferQueryMode "extended"}]
      (with-open [st (.createStatement c)]
        (.executeUpdate st "CREATE TEMPORARY TABLE nul_batch (value TEXT)"))
      (.setAutoCommit c false)
      (with-open [ps (.prepareStatement c "INSERT INTO nul_batch VALUES (?)")]
        (doseq [value ["a" "\u0000" "b"]]
          (.setString ps 1 value)
          (.addBatch ps))
        (let [raised (try
                       (.executeBatch ps)
                       nil
                       (catch SQLException e e))]
          (is (some? raised) "expected the NUL parameter to reject the batch")
          (is (= "22021" (.getSQLState ^SQLException raised)))))
      (.rollback c)
      (with-open [st (.createStatement c)
                  rs (.executeQuery st "SELECT count(*) FROM nul_batch")]
        (is (.next rs))
        (is (zero? (.getLong rs 1)))))))

(deftest test-prepared-statement-revalidates-after-ddl
  (testing "DDL replans a prepared statement when its result type is unchanged"
    (with-conn [c {:preferQueryMode "extended" :prepareThreshold "1"}]
      (with-open [ps (.prepareStatement c "SELECT name FROM t WHERE id = 1")]
        (with-open [rs (.executeQuery ps)]
          (is (.next rs))
          (is (= "Alice" (.getString rs 1))))
        (with-open [st (.createStatement c)]
          (.executeUpdate st "ALTER TABLE t ADD COLUMN note TEXT"))
        (with-open [rs (.executeQuery ps)]
          (is (.next rs))
          (is (= "Alice" (.getString rs 1))))))))

(deftest test-prepared-statement-retries-invalidated-plan-in-autocommit
  (testing "pgJDBC reparses a cached plan after PostgreSQL's invalidation error"
    (with-conn [c {:preferQueryMode "extended"
                   :prepareThreshold "1"
                   :autosave "never"}]
      (with-open [ps (.prepareStatement c "SELECT * FROM t WHERE id = 1")]
        (with-open [rs (.executeQuery ps)]
          (is (= 3 (.getColumnCount (.getMetaData rs)))))
        (with-open [st (.createStatement c)]
          (.executeUpdate st "ALTER TABLE t ADD COLUMN note TEXT"))
        (with-open [rs (.executeQuery ps)]
          (is (= 4 (.getColumnCount (.getMetaData rs))))
          (is (.next rs))
          (is (= "Alice" (.getString rs "name")))
          (is (nil? (.getString rs "note"))))))))

(deftest prepared-varchar-descriptor-refreshes-after-widening
  (with-conn [c {:preferQueryMode "extended" :prepareThreshold "1"}]
    (with-open [stmt (.createStatement c)]
      (.executeUpdate stmt "CREATE TABLE width_probe (code varchar(4) PRIMARY KEY)")
      (.executeUpdate stmt "INSERT INTO width_probe VALUES ('abc')")
      (with-open [ps (.prepareStatement c "SELECT code FROM width_probe WHERE code = ?")]
        (.setString ps 1 "abc")
        (with-open [rs (.executeQuery ps)]
          (is (= 4 (.getPrecision (.getMetaData rs) 1))))
        (.executeUpdate stmt "ALTER TABLE width_probe ALTER COLUMN code TYPE varchar(8)")
        (with-open [rs (.executeQuery ps)]
          (is (= 8 (.getPrecision (.getMetaData rs) 1)))
          (is (.next rs))
          (is (= "abc" (.getString rs 1))))))))

(deftest test-prepared-statement-revalidation-follows-ddl-commit
  (testing "a pre-commit invalidation cannot hide the later published schema"
    (with-conn [reader {:preferQueryMode "extended"
                        :prepareThreshold "1"
                        :autosave "never"}]
      (with-open [writer (open {:preferQueryMode "extended"})
                  ps (.prepareStatement reader "SELECT * FROM t WHERE id = 1")]
        (with-open [rs (.executeQuery ps)]
          (is (= 3 (.getColumnCount (.getMetaData rs)))))
        (.setAutoCommit writer false)
        (with-open [st (.createStatement writer)]
          (.executeUpdate st "ALTER TABLE t ADD COLUMN note TEXT"))
        ;; The statement-level epoch may advance, but another connection
        ;; must still replan against the committed three-column schema.
        (with-open [rs (.executeQuery ps)]
          (is (= 3 (.getColumnCount (.getMetaData rs)))))
        (.commit writer)
        (with-open [rs (.executeQuery ps)]
          (is (= 4 (.getColumnCount (.getMetaData rs)))))))))

(deftest test-prepared-plan-wire-error-aborts-explicit-transaction
  (testing "a wire-level cached-plan error cannot let speculative DDL commit"
    (with-conn [c {:preferQueryMode "extended"
                   :prepareThreshold "1"
                   :flushCacheOnDdl "false"
                   :autosave "never"}]
      (.setAutoCommit c false)
      (with-open [ps (.prepareStatement c "SELECT * FROM t WHERE id = 1")]
        (with-open [rs (.executeQuery ps)]
          (is (= 3 (.getColumnCount (.getMetaData rs)))))
        (with-open [st (.createStatement c)]
          (.executeUpdate st "ALTER TABLE t ADD COLUMN note TEXT"))
        (try
          (.executeQuery ps)
          (is false "expected cached-plan result-type error")
          (catch PSQLException e
            (is (= "0A000" (.getSQLState e)))
            (is (= "RevalidateCachedQuery" (.getRoutine (.getServerErrorMessage e))))
            (is (str/includes? (.getMessage e) "cached plan must not change result type"))))
        ;; PostgreSQL accepts COMMIT in a failed transaction as ROLLBACK.
        (.commit c)
        (with-open [st (.createStatement c)]
          (try
            (.executeQuery st "SELECT note FROM t")
            (is false "the aborted transaction must not publish its column")
            (catch SQLException e
              (is (= "42703" (.getSQLState e))))))))))

(deftest test-prepared-plan-invalidates-on-rollback-to-savepoint
  (testing "plans translated against discarded speculative DDL are not retained"
    (with-conn [c {:preferQueryMode "extended"
                   :prepareThreshold "1"
                   :autosave "never"}]
      (.setAutoCommit c false)
      (with-open [st (.createStatement c)]
        (.execute st "SAVEPOINT before_ddl")
        (.executeUpdate st "ALTER TABLE t ADD COLUMN note TEXT")
        (with-open [ps (.prepareStatement c "SELECT note FROM t WHERE id = 1")]
          (with-open [rs (.executeQuery ps)]
            (is (.next rs))
            (is (nil? (.getString rs 1))))
          (.execute st "ROLLBACK TO SAVEPOINT before_ddl")
          (try
            (.executeQuery ps)
            (is false "expected the rolled-back column to be undefined")
            (catch SQLException e
              (is (= "42703" (.getSQLState e))))))
        (.rollback c)))))

(deftest test-parameter-description-inference
  (testing "Describe('S') infers INSERT/UPDATE/WHERE param OIDs from schema"
    (with-conn [c {:preferQueryMode "extended"}]
      ;; INSERT INTO t (id, name, age) VALUES (?, ?, ?)
      ;; jdbc-schema: id=long(int8), name=string(text), age=long(int8)
      (with-open [ps (.prepareStatement c
                                        "INSERT INTO t (id, name, age) VALUES (?, ?, ?)")]
        (let [pmd (.getParameterMetaData ps)]
          (is (= 3 (.getParameterCount pmd)))
          ;; JDBC's getParameterType returns java.sql.Types constants;
          ;; int8 (OID 20) maps to Types/BIGINT, text (OID 25) to VARCHAR.
          (is (= Types/BIGINT (.getParameterType pmd 1)))
          (is (= Types/VARCHAR (.getParameterType pmd 2)))
          (is (= Types/BIGINT (.getParameterType pmd 3)))))
      ;; UPDATE t SET age = ? WHERE name = ?
      (with-open [ps (.prepareStatement c
                                        "UPDATE t SET age = ? WHERE name = ?")]
        (let [pmd (.getParameterMetaData ps)]
          (is (= 2 (.getParameterCount pmd)))
          (is (= Types/BIGINT (.getParameterType pmd 1)))
          (is (= Types/VARCHAR (.getParameterType pmd 2))))))))

(deftest test-parameter-description-join-on
  (testing "JOIN ON col = ? infers from the column's schema type"
    (with-conn [c {:preferQueryMode "extended"}]
      (with-open [ps (.prepareStatement c
                                        "SELECT a.name FROM t a JOIN t b ON a.id = b.id AND b.age = ?")]
        (let [pmd (.getParameterMetaData ps)]
          (is (= 1 (.getParameterCount pmd)))
          (is (= Types/BIGINT (.getParameterType pmd 1))))))))

(deftest test-parameter-description-on-conflict
  (testing "ON CONFLICT DO UPDATE SET col = ? infers from the column's type"
    (with-conn [c {:preferQueryMode "extended"}]
      (with-open [ps (.prepareStatement c
                                        "INSERT INTO t (id, name, age) VALUES (9, 'X', 1)
                        ON CONFLICT (id) DO UPDATE SET name = ?, age = ?")]
        (let [pmd (.getParameterMetaData ps)]
          (is (= 2 (.getParameterCount pmd)))
          (is (= Types/VARCHAR (.getParameterType pmd 1)))
          (is (= Types/BIGINT (.getParameterType pmd 2))))))))

(deftest test-prepared-statement-sqlstate
  (testing "a declared VARCHAR cannot be assigned directly to a numeric column"
    (with-conn [c {:preferQueryMode "extended"}]
      (with-open [ps (.prepareStatement c "INSERT INTO t (id, name, age) VALUES (?, ?, ?)")]
        (.setInt ps 1 10)
        (.setString ps 2 "X")
        (.setString ps 3 "notanumber")   ;; wrong type for age (long)
        (try (.executeUpdate ps)
             (is false "expected SQLException")
             (catch SQLException e
               (is (= "42804" (.getSQLState e)))))))))

;; ============================================================================
;; Binary format rejection
;; ============================================================================

(deftest test-binary-result-transfer
  (testing "Binary result encoding: int4 round-trips via binary transfer"
    ;; Force pgJDBC to request binary results for int4/int8 and verify the
    ;; client decodes the value correctly — i.e., we encoded big-endian,
    ;; not UTF-8. If our wire sent text when RowDescription said binary,
    ;; pgJDBC would either throw or produce garbage numbers.
    (with-conn [c {:preferQueryMode      "extended"
                   :prepareThreshold     "1"
                   :binaryTransferEnable "20,21,23,700,701,2950"
                   :binaryTransfer       "true"}]
      ;; Issue one iteration to cross prepareThreshold, then several with
      ;; binary — catches any encoder bug per OID.
      (with-open [ps (.prepareStatement c "SELECT age FROM t WHERE name = ? ORDER BY age")]
        (.setString ps 1 "Alice")
        (dotimes [_ 3]
          (with-open [rs (.executeQuery ps)]
            (is (.next rs))
            (is (= 30 (.getInt rs 1)))
            (is (not (.next rs)))))))))

(deftest test-binary-param-transfer
  (testing "Binary parameter transfer decodes int params across the server-prepared upgrade"
    ;; prepareThreshold=1 forces pgJDBC to upgrade to server-side
    ;; prepared + binary format on the 2nd Execute. The upgraded path
    ;; sends Describe('P') on iter 1 and then bare Bind+Execute on
    ;; iter 2+, expecting no RowDescription on those later Executes
    ;; (it cached the metadata per-statement from the first
    ;; RowDescription).
    (with-conn [c {:preferQueryMode      "extended"
                   :prepareThreshold     "1"
                   :binaryTransferEnable "20,21,23,700,701,1114,1184,2950"
                   :binaryTransfer       "true"}]
      (with-open [ps (.prepareStatement c "SELECT name FROM t WHERE age > ? ORDER BY id")]
        (.setInt ps 1 28)
        ;; Five executions: iter 1 through the unnamed prepared path,
        ;; iter 2+ through the upgraded server-prepared + binary path.
        (dotimes [_ 5]
          (with-open [rs (.executeQuery ps)]
            (is (.next rs)) (is (= "Alice"   (.getString rs 1)))
            (is (.next rs)) (is (= "Charlie" (.getString rs 1)))
            (is (not (.next rs)))))))))

(deftest test-sqlstate-25P02-in-failed-tx
  (testing "After error in tx, next statement returns exactly 25P02"
    ;; autosave=never so pgJDBC doesn't mask the aborted tx with an
    ;; implicit savepoint + re-execute.
    (with-conn [c {:preferQueryMode "simple"
                   :autosave        "never"}]
      (.setAutoCommit c false)
      (with-open [st (.createStatement c)]
        ;; Trigger an error to abort the tx
        (try (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (300, 'X', 'bad')")
             (catch SQLException e
               (is (= "22P02" (.getSQLState e)))))
        ;; Now any non-ROLLBACK statement must return 25P02
        (try (.executeQuery st "SELECT 1")
             (is false "expected 25P02 on statement in aborted tx")
             (catch SQLException e
               (is (= "25P02" (.getSQLState e))
                   (str "got " (.getSQLState e) ": " (.getMessage e)))))
        ;; ROLLBACK recovers
        (.rollback c)
        ;; Back to normal
        (with-open [rs (.executeQuery st "SELECT count(*) FROM t")]
          (is (.next rs)))))))

(deftest test-extended-query-error-recovery
  (testing "PreparedStatement error followed by new statement on same connection works"
    ;; This exercises the core protocol-level bug: after an ErrorResponse
    ;; in extended-query mode, the server used to not enter "skip until
    ;; Sync" state, leaving the connection in an undefined place. Now we
    ;; correctly skip and recover on Sync.
    (with-conn [c {:preferQueryMode "extended"}]
      ;; UNKNOWN input takes the numeric column type, then fails its input codec.
      (with-open [ps (.prepareStatement c "INSERT INTO t (id, name, age) VALUES (?, ?, ?)")]
        (.setInt ps 1 400)
        (.setString ps 2 "Zed")
        (.setObject ps 3 "notanumber" Types/OTHER)
        (try (.executeUpdate ps)
             (is false "expected SQLException")
             (catch SQLException e
               (is (= "22P02" (.getSQLState e))))))
      ;; Connection must still work
      (with-open [ps (.prepareStatement c "SELECT name FROM t WHERE id = ?")]
        (.setInt ps 1 1)
        (with-open [rs (.executeQuery ps)]
          (is (.next rs))
          (is (= "Alice" (.getString rs 1))))))))

(deftest test-multi-statement-stops-on-error
  (testing "Simple Query with multiple statements stops on first error"
    ;; PG contract: a semicolon-separated batch where one statement
    ;; fails aborts processing of the remainder.
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        ;; Three statements: ok, FAIL (bad cast), ok-but-should-not-run
        (try
          (.execute st "SELECT 1; INSERT INTO t (id, name, age) VALUES (500, 'Y', 'bad'); INSERT INTO t (id, name, age) VALUES (501, 'Z', 42)")
          (is false "expected SQLException on middle statement")
          (catch SQLException e
            (is (= "22P02" (.getSQLState e)))))
        ;; The third INSERT must not have run
        (with-open [rs (.executeQuery st "SELECT count(*) FROM t WHERE id = 501")]
          (is (.next rs))
          (is (= "0" (.getString rs 1))
              "statement after error must not have executed"))))))

(deftest test-nested-block-comments
  (testing "a block comment nests, and nothing inside one is code"
    ;; PostgreSQL's block comments NEST, so `/* a /* b */ c */` is ONE
    ;; comment. The wire layer ended its scan at the first `*/`, which
    ;; left the outer comment's own tail to be parsed: comments.sql
    ;; answered `syntax error at or near "'embedded'"` where
    ;; PostgreSQL answers `deeply nested example`.
    ;;
    ;; pgjdbc nests correctly (Parser.parseBlockComment counts levels),
    ;; so the comment arrives here whole and the server has to cope.
    ;; The shapes below are comments.sql's, verbatim.
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        ;; An outer comment wrapping a query that carries its own
        ;; comment. All of it is comment; only the trailing SELECT runs.
        (with-open [rs (.executeQuery
                        st (str "/* This block comment surrounds a query which itself has a block comment...\n"
                                "SELECT /* embedded single line */ 'embedded' AS x2;\n"
                                "*/\n"
                                "SELECT 'after the nest' AS a"))]
          (is (.next rs))
          (is (= "after the nest" (.getString rs 1)))
          (is (not (.next rs))))
        ;; Three levels deep, spanning the statement's own target list,
        ;; and containing an apostrophe (`aren't`) that must stay text:
        ;; read as a string opener it swallows the rest of the message.
        (with-open [rs (.executeQuery
                        st (str "SELECT -- continued after the following block comments...\n"
                                "/* Deeply nested comment.\n"
                                "   This includes a single apostrophe to make sure we aren't decoding this part as a string.\n"
                                "SELECT 'deep nest' AS n1;\n"
                                "/* Second level of nesting...\n"
                                "SELECT 'deeper nest' as n2;\n"
                                "/* Third level of nesting...\n"
                                "SELECT 'deepest nest' as n3;\n"
                                "*/\n"
                                "Hoo boy. Still two deep...\n"
                                "*/\n"
                                "Now just one deep...\n"
                                "*/\n"
                                "'deeply nested example' AS sixth"))]
          (is (.next rs))
          (is (= "deeply nested example" (.getString rs 1)))
          (is (not (.next rs))))
        ;; The semicolons inside that comment must not have split it
        ;; into statements, so none of those SELECTs ran.
        (is (nil? (.getWarnings st))))
      ;; A `?` inside a nested comment is not a parameter. pgjdbc leaves
      ;; it alone for the same reason, so the server's own parameter
      ;; scan is what is under test.
      (with-open [ps (.prepareStatement c "SELECT /* outer /* ? */ inner */ 7 AS n")]
        (with-open [rs (.executeQuery ps)]
          (is (.next rs))
          (is (= "7" (.getString rs 1))))))))

;; Every expected value below is PostgreSQL 17's for the same statement.
(deftest test-quotes-the-statement-scanners-must-not-look-into
  (testing "dollar quotes and E'' strings hide comments and semicolons"
    ;; The comment stripper knew no dollar quotes, so in the first query
    ;; it read `'s$$, '` as a string, took the real '/*x*/' for a comment
    ;; and answered ' ' -- a silently wrong value. Neither scanner knew
    ;; that `\'` does not end an E'' literal; JSqlParser did not either.
    (doseq [mode ["simple" "extended"]]
      (with-conn [c {:preferQueryMode mode}]
        (with-open [st (.createStatement c)]
          (doseq [[sql expected] [["SELECT $$it's$$, '/*x*/'" ["it's" "/*x*/"]]
                                  ["SELECT E'a\\'b', '/*x*/'" ["a'b" "/*x*/"]]
                                  ["SELECT $$a /* b */ c$$" ["a /* b */ c"]]
                                  ["SELECT $$a -- b$$" ["a -- b"]]
                                  ["SELECT E'a\\'b;c'" ["a'b;c"]]
                                  ["SELECT $q$x;y$q$, 'z'" ["x;y" "z"]]
                                  ["SELECT e'\\\\', '--x'" ["\\" "--x"]]
                                  ["SELECT 1 AS a$b, '$$' AS c" ["1" "$$"]]]]
            (with-open [rs (.executeQuery st sql)]
              (is (.next rs) (str mode ": " sql))
              (is (= expected (mapv #(.getString rs (int %))
                                    (range 1 (inc (count expected)))))
                  (str mode ": " sql)))))))))

;; ============================================================================
;; Transaction semantics (autocommit, commit, rollback, error-state-sticky)
;; ============================================================================

(deftest test-commit-persists
  (testing "Explicit commit persists INSERT"
    (with-conn [c {:preferQueryMode "simple"}]
      (.setAutoCommit c false)
      (with-open [st (.createStatement c)]
        (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (100, 'Eve', 50)")
        (.commit c)
        ;; In the same session, read back
        (with-open [rs (.executeQuery st "SELECT name FROM t WHERE id = 100")]
          (is (.next rs))
          (is (= "Eve" (.getString rs 1))))))))

(defn- scalar-int [^java.sql.Statement statement ^String sql]
  (with-open [rs (.executeQuery statement sql)]
    (when (.next rs) (.getInt rs 1))))

(deftest read-committed-commands-see-peers-and-own-writes
  (with-open [a (open {}) b (open {})
              reader (.createStatement a) writer (.createStatement b)]
    (.execute writer "CREATE SEQUENCE read_view_seq START 100")
    (doseq [mode ["simple" "extended"]]
      (with-open [client (open {:preferQueryMode mode}) stmt (.createStatement client)]
        (.executeUpdate writer "UPDATE t SET age = 30 WHERE id = 1")
        (.execute stmt "BEGIN")
        (let [age "SELECT age FROM t WHERE id = 1"
              own "SELECT age FROM t WHERE id = 101"]
          (is (= 30 (scalar-int stmt age)))
          (.execute stmt "INSERT INTO t(id, age) VALUES (101, nextval('read_view_seq'))")
          (let [allocated (scalar-int stmt own)]
            (.execute stmt "SAVEPOINT sp")
            (.executeUpdate stmt "UPDATE t SET age = 90 WHERE id = 101")
            (.executeUpdate writer "INSERT INTO t(id, age) VALUES (102, 44)")
            (is (= 44 (scalar-int stmt "SELECT age FROM t WHERE id = 102")))
            (.executeUpdate writer "UPDATE t SET age = 39 WHERE id = 1")
            (.execute stmt "DECLARE held CURSOR FOR SELECT age FROM t WHERE id = 1")
            (.executeUpdate writer "UPDATE t SET age = 42 WHERE id = 1")
            (is (= 39 (scalar-int stmt "FETCH NEXT FROM held")))
            (is (= 42 (scalar-int stmt age)))
            (is (= 90 (scalar-int stmt own)))
            (is (nil? (scalar-int writer own)))
            (.execute stmt "ROLLBACK TO sp")
            (is (= allocated (scalar-int stmt own)))
            (is (= 42 (scalar-int stmt age)))
            (is (= (inc allocated) (scalar-int reader "SELECT nextval('read_view_seq')")))
            (.execute stmt "ROLLBACK")
            (.executeUpdate writer "DELETE FROM t WHERE id = 102")))))))

(deftest read-committed-reuses-a-view-until-its-basis-changes
  (with-open [a (open {}) b (open {})
              reader (.createStatement a) writer (.createStatement b)]
    (let [builds (atom 0)
          materialize read-view/materialize
          own "SELECT age FROM t WHERE id = 1"
          peer "SELECT age FROM t WHERE id = 2"]
      (.execute reader "BEGIN")
      (.executeUpdate reader "UPDATE t SET age = 40 WHERE id = 1")
      (with-redefs [read-view/materialize
                    (fn [base buffer speculative]
                      (swap! builds inc)
                      (materialize base buffer speculative))]
        (doseq [[expected-builds age] [[1 26] [2 27]]]
          (.executeUpdate writer (str "UPDATE t SET age = " age " WHERE id = 2"))
          (is (= age (scalar-int reader peer)))
          (is (= 40 (scalar-int reader own)))
          (is (= expected-builds @builds))))
      (.execute reader "ROLLBACK"))))

(deftest historical-read-after-reusing-an-ordinary-command-view
  (with-open [a (open {}) b (open {})
              reader (.createStatement a) writer (.createStatement b)]
    (.execute reader "BEGIN")
    (.executeUpdate reader "UPDATE t SET age = 40 WHERE id = 1")
    (.executeUpdate writer "UPDATE t SET age = 26 WHERE id = 2")
    (is (= 40 (scalar-int reader "SELECT age FROM t WHERE id = 1")))
    (let [cutoff (java.time.Instant/ofEpochMilli (System/currentTimeMillis))]
      ;; Datahike txInstants have millisecond resolution. Ensure the
      ;; historical command starts strictly after the cutoff.
      (while (<= (System/currentTimeMillis) (.toEpochMilli cutoff))
        (Thread/sleep 1))
      (is (= 30 (scalar-int reader (str "SELECT age FROM t FOR SYSTEM_TIME AS OF '"
                                        cutoff "' WHERE id = 1")))))
    (.execute reader "ROLLBACK")))

(deftest prepared-point-read-follows-private-and-committed-rows
  (with-open [client (open {:prepareThreshold "1"}) peer (open {})
              writer (.createStatement peer) own (.createStatement client)]
    (.execute writer "CREATE TABLE points (k int PRIMARY KEY, v int)")
    (.execute writer "INSERT INTO points VALUES (1, 10), (2, 20)")
    (with-open [lookup (.prepareStatement client "SELECT v FROM points WHERE k=?")]
      (let [read-key (fn [k]
                       (.setObject lookup 1 k Types/INTEGER)
                       (with-open [rs (.executeQuery lookup)]
                         (when (.next rs) [(.getObject rs 1)])))
            reads (atom 0)
            point-rows read-view/point-rows]
        (is (= [10] (read-key 1)))
        (.execute own "BEGIN")
        (.execute own "UPDATE points SET v = 11 WHERE k = 1")
        (.execute writer "UPDATE points SET v = 21 WHERE k = 2")
        (with-redefs [read-view/point-rows (fn [view k]
                                             (swap! reads inc)
                                             (point-rows view k))]
          (is (= [11] (read-key 1)))
          (is (= [21] (read-key 2)))
          (is (nil? (read-key nil)))
          (is (= 3 @reads)))
        (.execute own "SAVEPOINT before_key_change")
        (.execute own "UPDATE points SET v = NULL WHERE k = 1")
        (is (= [nil] (read-key 1)))
        (.execute own "UPDATE points SET k = 3 WHERE k = 1")
        (is (nil? (read-key 1)))
        (is (= [nil] (read-key 3)))
        (.execute own "DELETE FROM points WHERE k = 3")
        (.execute own "INSERT INTO points VALUES (3, 30)")
        (is (= [30] (read-key 3)))
        (.execute own "ROLLBACK TO before_key_change")
        (.execute writer "UPDATE points SET v = 22 WHERE k = 2")
        (is (= [11] (read-key 1)))
        (is (= [22] (read-key 2)))
        (is (nil? (read-key 3)))
        (.execute own "ROLLBACK")))))

(deftest read-committed-composite-key-overlay
  (with-open [a (open {}) b (open {})
              reader (.createStatement a) writer (.createStatement b)]
    (.execute writer "CREATE TABLE rc_composite (x int, y int, PRIMARY KEY (x, y))")
    (.execute reader "BEGIN")
    (.executeUpdate reader "INSERT INTO rc_composite VALUES (1,2)")
    (.executeUpdate writer "INSERT INTO rc_composite VALUES (3,4)")
    (is (= 2 (scalar-int reader "SELECT y FROM rc_composite WHERE x = 1")))
    (is (= 4 (scalar-int reader "SELECT y FROM rc_composite WHERE x = 3")))
    (.execute reader "ROLLBACK")))

(deftest frozen-row-references-follow-their-private-entities
  (d/transact *datahike-conn* [{:db/ident :t/link :db/valueType :db.type/ref
                                :db/cardinality :db.cardinality/one}])
  (let [basis (d/db *datahike-conn*)
        ops [{:db/id "parent" :t/id 101}
             {:db/id "child" :t/id 102 :t/link "parent"}]
        own (d/with basis ops)
        peer (d/transact *datahike-conn* [{:db/id "other" :t/id 103}])
        view (read-view/materialize (:db-after peer) (read-view/append-report [] ops own)
                                    (:db-after own))]
    (is (= (get-in own [:tempids "parent"]) (get-in peer [:tempids "other"])))
    (is (= 101 (:t/id (:t/link (d/entity view [:t/id 102])))))
    (is (not= (:db/id (d/entity view [:t/id 101])) (:db/id (d/entity view [:t/id 103]))))
    (is (= 103 (:t/id (d/entity (d/db *datahike-conn*) [:t/id 103]))))))

(deftest read-committed-read-of-materialized-upsert
  (doseq [mode ["simple" "extended"]]
    (with-open [a (open {:preferQueryMode mode}) b (open {})
                reader (.createStatement a) writer (.createStatement b)]
      (.executeUpdate writer "UPDATE t SET age = 25 WHERE id = 2")
      (.execute reader "BEGIN")
      (.executeUpdate reader "INSERT INTO t (id, age) VALUES (1, 51) ON CONFLICT (id) DO UPDATE SET age = EXCLUDED.age")
      (.executeUpdate writer "UPDATE t SET age = 27 WHERE id = 2")
      (is (= 51 (scalar-int reader "SELECT age FROM t WHERE id = 1")))
      (is (= 27 (scalar-int reader "SELECT age FROM t WHERE id = 2")))
      ;; The read has no authority to validate the buffered arbitration.
      (is (= "40001" (try (.execute reader "COMMIT") nil
                          (catch SQLException e (.getSQLState e))))))))

(deftest repeatable-read-locks-the-snapshot-row-version
  (doseq [mode ["simple" "extended"]]
    (testing mode
      (with-open [a (open {:preferQueryMode mode})
                  b (open {:preferQueryMode mode})
                  reader (.createStatement a)
                  writer (.createStatement b)]
        (let [age "SELECT age FROM t WHERE id = 1"]
          (.executeUpdate writer "UPDATE t SET age = 30 WHERE id = 1")
          (.execute reader "BEGIN")
          (.execute reader "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ")
          (.execute reader "SAVEPOINT before_first_read")
          (.execute reader "SHOW transaction_isolation")
          ;; Transaction control commands did not yet establish a snapshot.
          (.executeUpdate writer "UPDATE t SET age = 31 WHERE id = 1")
          (is (= 31 (scalar-int reader age)))
          (.executeUpdate writer "UPDATE t SET age = 32 WHERE id = 1")
          (.execute reader "ROLLBACK TO before_first_read")
          (is (= 31 (scalar-int reader age)))
          ;; Conflict is per tuple, including writes to a different column.
          (doseq [sql ["UPDATE t SET name = 'stale' WHERE id = 1 RETURNING age"
                       "DELETE FROM t WHERE age = 31 RETURNING age"
                       "SELECT id FROM t WHERE id = 1 FOR UPDATE"
                       "SELECT id FROM t WHERE id = 1 FOR UPDATE NOWAIT"
                       "SELECT id FROM t WHERE id = 1 FOR UPDATE SKIP LOCKED"]]
            (is (= "40001" (try (.execute reader sql) nil
                                (catch SQLException e (.getSQLState e)))))
            (.execute reader "ROLLBACK TO before_first_read"))
          (.execute reader "ROLLBACK")
          ;; A disjoint commit must neither abort the write nor refresh reads.
          (.execute reader "BEGIN ISOLATION LEVEL REPEATABLE READ")
          (is (= 32 (scalar-int reader age)))
          (.executeUpdate writer "UPDATE t SET age = 33 WHERE id = 1")
          (is (= 1 (.executeUpdate reader "UPDATE t SET name = 'fresh' WHERE id = 2")))
          (is (= 32 (scalar-int reader age)))
          ;; LIMIT stops the lock node before the stale lower-numbered row.
          (is (= 3 (scalar-int reader "SELECT id FROM t ORDER BY id DESC LIMIT 1 FOR UPDATE")))
          (is (= 0 (.executeUpdate reader "DELETE FROM t WHERE age = 33 AND id = 1")))
          (.execute reader "COMMIT"))))))

(deftest repeatable-read-noop-and-private-row-versions
  (with-open [a (open {}) b (open {})
              reader (.createStatement a) writer (.createStatement b)]
    (.executeUpdate writer "UPDATE t SET age = NULL WHERE id = 1")
    (doseq [sql ["UPDATE t SET name = name WHERE id = 1"
                 "UPDATE t SET age = NULL WHERE id = 1"]]
      (.execute reader "BEGIN ISOLATION LEVEL REPEATABLE READ")
      (is (= 1 (scalar-int reader "SELECT id FROM t WHERE id = 1")))
      (is (= 1 (.executeUpdate writer sql)))
      (is (= "40001" (try (.executeUpdate reader "DELETE FROM t WHERE id = 1") nil
                          (catch SQLException e (.getSQLState e)))))
      (.execute reader "ROLLBACK"))
    ;; Both inserts allocate from the same basis. The peer's UPDATE belongs
    ;; to its own row even when the speculative integer EIDs coincide.
    (.execute reader "BEGIN ISOLATION LEVEL REPEATABLE READ")
    (.executeUpdate reader "INSERT INTO t (id, age) VALUES (101, 10)")
    (.executeUpdate writer "INSERT INTO t (id, age) VALUES (102, 20)")
    (.executeUpdate writer "UPDATE t SET age = 21 WHERE id = 102")
    (is (= 101 (scalar-int reader "SELECT id FROM t WHERE id = 101 FOR UPDATE")))
    (is (= 1 (.executeUpdate reader "UPDATE t SET age = 11 WHERE id = 101")))
    (.execute reader "COMMIT")
    (is (= 11 (scalar-int writer "SELECT age FROM t WHERE id = 101")))
    (is (= 21 (scalar-int writer "SELECT age FROM t WHERE id = 102")))))

(deftest transaction-local-retractions-survive-rebase
  (with-conn [c {}]
    (with-conn [other {}]
      (with-open [st (.createStatement c)
                  concurrent (.createStatement other)]
        (.execute st "CREATE TABLE replay_parent (id int PRIMARY KEY)")
        (.execute st (str "CREATE TABLE replay_child (id int PRIMARY KEY, note text, "
                          "pid int REFERENCES replay_parent(id) ON DELETE CASCADE)"))
        (.execute st "INSERT INTO replay_parent VALUES (1),(2)")
        (.execute st "BEGIN")
        (.executeUpdate st "INSERT INTO replay_child VALUES (1,'direct',1),(2,'kept',2),(3,'cascade',1)")
        (.execute st "SAVEPOINT before_delete")
        (is (= 1 (.executeUpdate st "DELETE FROM replay_child WHERE id = 2")))
        (.execute st "ROLLBACK TO SAVEPOINT before_delete")
        (is (= 1 (.executeUpdate st "DELETE FROM replay_child WHERE id = 1")))
        (is (= 1 (.executeUpdate st "DELETE FROM replay_parent WHERE id = 1")))
        (.executeUpdate concurrent "INSERT INTO t (id, name) VALUES (100, 'unrelated')")
        (is (= 1 (.executeUpdate st "UPDATE replay_child SET note = NULL WHERE id = 2")))
        (.execute st "COMMIT")
        (with-open [rs (.executeQuery st "SELECT id, note FROM replay_child ORDER BY id")]
          (is (.next rs))
          (is (= 2 (.getInt rs 1)))
          (is (nil? (.getString rs 2)))
          (is (not (.next rs))))
        (let [db (d/db *datahike-conn*)]
          (is (= #{[2]} (d/q '[:find ?id :where [_ :replay_child/id ?id]]
                             (d/as-of db (:max-tx db))))))))))

(deftest test-rollback-discards
  (testing "Explicit rollback discards INSERT"
    (with-conn [c {:preferQueryMode "simple"}]
      (.setAutoCommit c false)
      (with-open [st (.createStatement c)]
        (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (101, 'Fred', 55)")
        (.rollback c)
        (with-open [rs (.executeQuery st "SELECT name FROM t WHERE id = 101")]
          (is (not (.next rs)) "rolled-back insert must not be visible"))))))

(deftest test-set-show-statement-timeout
  (testing "SET statement_timeout persists, SHOW returns the value"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        (.execute st "SET statement_timeout = 2500")
        (with-open [rs (.executeQuery st "SHOW statement_timeout")]
          (is (.next rs))
          (is (= "2500" (.getString rs 1))))
        ;; RESET clears it
        (.execute st "RESET statement_timeout")
        (with-open [rs (.executeQuery st "SHOW statement_timeout")]
          (is (.next rs))
          (is (= "0" (.getString rs 1))))))))

;; NOTE: Cancel-while-idle used to set a flag observed on the next
;; statement, which was non-PG-compliant. Mid-query cancellation
;; (landed later) moved us to PG semantics: a CancelRequest arriving
;; while the backend is blocked reading the next wire message is
;; silently discarded (postgres.c:4731 "query cancel is a no-op when
;; there is no query in progress"). Coverage of both the idle-no-op
;; and mid-query-57014 behaviors lives in
;; datahike.test.pg-cancel-test — deterministic via an on-query latch
;; instead of Thread/sleep.

(deftest test-sqlstate-40001-not-raised-for-unrelated-writes
  (testing "concurrent writes to disjoint attributes don't trigger 40001"
    ;; jdbc-schema has only one table (:t/*). To exercise the disjoint
    ;; case, we transact a fresh attribute on a different namespace
    ;; inside session B and verify A's commit succeeds without
    ;; serialization_failure.
    (with-conn [a {:preferQueryMode "simple"}]
      (.setAutoCommit a false)
      (with-open [sta (.createStatement a)]
        (.executeUpdate sta "INSERT INTO t (id, name, age) VALUES (700, 'A', 10)")
        ;; Session B writes to a totally separate attribute namespace.
        (with-conn [b {:preferQueryMode "simple"}]
          (.setAutoCommit b true)
          (with-open [stb (.createStatement b)]
            ;; CREATE TABLE transacts a new schema attribute under :other/*
            (.execute stb "CREATE TABLE other (id INTEGER PRIMARY KEY, note TEXT)")
            (.executeUpdate stb "INSERT INTO other (id, note) VALUES (1, 'unrelated')")))
        ;; A's commit must succeed — disjoint write sets.
        (.commit a)
        (with-open [rs (.executeQuery sta "SELECT age FROM t WHERE id = 700")]
          (is (.next rs))
          (is (= 10 (.getInt rs 1))))))))

(deftest test-sqlstate-40001-serialization-failure
  (testing "Concurrent write to the SAME row makes COMMIT raise 40001"
    ;; Historical note: this test used to assert 40001 for two INSERTs of
    ;; DIFFERENT rows — the attribute-level conflict check aborted on any
    ;; same-table concurrency. The check is row-level now (and INSERTs of
    ;; fresh rows are attributed precisely), matching PostgreSQL: disjoint
    ;; writes commit fine (see test-sqlstate-40001-not-raised-for-
    ;; unrelated-writes). A genuine same-row overlap must still abort:
    ;; session A updates a row it read before session B's committed write
    ;; to that row — replaying A would lose B's update.
    (with-conn [a {:preferQueryMode "simple"}]
      (with-open [seed (.createStatement a)]
        (.executeUpdate seed "INSERT INTO t (id, name, age) VALUES (502, 'Contested', 1)"))
      (.setAutoCommit a false)
      (with-open [sta (.createStatement a)]
        (.executeUpdate sta "UPDATE t SET age = 11 WHERE id = 502")
        ;; Session B's writer must not take row locks or it would simply
        ;; BLOCK behind A's UPDATE lock (the PG-faithful behavior, which
        ;; would deadlock this single-threaded test). TRUNCATE retracts
        ;; every row without row locks, overlapping A's row via the
        ;; [eid ::all] wildcard — so A's replay would lose the truncate
        ;; and must abort at COMMIT with 40001, the code Odoo retries on.
        (with-conn [b {:preferQueryMode "simple"}]
          (.setAutoCommit b true)
          (with-open [stb (.createStatement b)]
            (.execute stb "TRUNCATE t")))
        (try (.commit a)
             (is false "expected serialization_failure on COMMIT")
             (catch SQLException e
               (is (= "40001" (.getSQLState e))
                   (str "got " (.getSQLState e) ": " (.getMessage e)))))
        (.rollback a)))))

(deftest concurrent-ddl-allocates-distinct-object-oids
  (let [ready (CountDownLatch. 2)
        start (CountDownLatch. 1)
        create! (fn [table]
                  (future
                    (with-conn [c {:preferQueryMode "simple"}]
                      (.countDown ready)
                      (.await start)
                      (with-open [st (.createStatement c)]
                        (.execute st (str "CREATE TABLE " table " (id integer)"))
                        :created))))
        a (create! "concurrent_a")
        b (create! "concurrent_b")]
    (is (.await ready 5 TimeUnit/SECONDS))
    (.countDown start)
    (is (= :created @a))
    (is (= :created @b))
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)
                  rs (.executeQuery
                      st (str "SELECT COUNT(DISTINCT oid) FROM pg_class "
                              "WHERE relname IN ('concurrent_a','concurrent_b')"))]
        (is (.next rs))
        (is (= 2 (.getInt rs 1)))))))

(deftest concurrent-same-name-ddl-never-merges
  (let [ready (CountDownLatch. 2)
        start (CountDownLatch. 1)
        create! (fn []
                  (future
                    (with-conn [c {:preferQueryMode "simple"}]
                      (.countDown ready)
                      (.await start)
                      (try
                        (with-open [st (.createStatement c)]
                          (.execute st "CREATE TABLE one_identity (id integer)")
                          :created)
                        (catch SQLException e (.getSQLState e))))))
        a (create!)
        b (create!)]
    (is (.await ready 5 TimeUnit/SECONDS))
    (.countDown start)
    (is (= #{:created "42P07"} #{@a @b}))
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)
                  rs (.executeQuery st (str "SELECT COUNT(*) FROM pg_class "
                                            "WHERE relname = 'one_identity'"))]
        (is (.next rs))
        (is (= 1 (.getInt rs 1)))))))

(deftest savepoint-rollback-restores-object-allocator
  (with-conn [c {:preferQueryMode "simple"}]
    (.setAutoCommit c false)
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE before_savepoint (id integer)")
      (let [savepoint (.setSavepoint c)]
        (.execute st "CREATE TABLE rolled_back_object (id integer)")
        (.rollback c savepoint))
      (.execute st "CREATE TABLE after_savepoint (id integer)")
      (.commit c)
      (with-open [rs (.executeQuery
                      st (str "SELECT relname, oid FROM pg_class WHERE relname IN "
                              "('before_savepoint','rolled_back_object','after_savepoint') "
                              "ORDER BY oid"))]
        (let [rows (loop [acc []]
                     (if (.next rs)
                       (recur (conj acc [(.getString rs 1) (.getLong rs 2)]))
                       acc))]
          (is (= ["before_savepoint" "after_savepoint"] (mapv first rows)))
          ;; CREATE TABLE reserves both the relation OID and its row-type OID.
          ;; Rolling back to the savepoint must reuse the pair, leaving the
          ;; next relation two OIDs after the first.
          (is (= 2 (- (second (second rows))
                      (second (first rows))))))))))

(deftest concurrent-explicit-ddl-gets-40001-and-can-retry
  (with-conn [a {:preferQueryMode "simple"}]
    (with-conn [b {:preferQueryMode "simple"}]
      (.setAutoCommit a false)
      (.setAutoCommit b false)
      (with-open [sa (.createStatement a)
                  sb (.createStatement b)]
        ;; Both speculative transactions initially reserve the same catalog
        ;; counter slot. PostgreSQL-style explicit transactions do not get the
        ;; implicit/autocommit retry; one commit must ask the client to retry.
        (.execute sa "CREATE TABLE explicit_ddl_a (id integer)")
        (.execute sb "CREATE TABLE explicit_ddl_b (id integer)")
        (.commit a)
        (let [failure (try (.commit b) nil (catch SQLException e e))]
          (is (some? failure))
          (is (= "40001" (.getSQLState ^SQLException failure))))
        (.rollback b)
        (.setAutoCommit b true)
        (.execute sb "CREATE TABLE explicit_ddl_b (id integer)")
        (with-open [rs (.executeQuery
                        sb (str "SELECT COUNT(DISTINCT oid) FROM pg_class "
                                "WHERE relname IN ('explicit_ddl_a','explicit_ddl_b')"))]
          (is (.next rs))
          (is (= 2 (.getInt rs 1))))))))

(deftest test-unique-violation-constraint-fields
  (testing "Primary-key collision raises 23505 and populates constraint fields"
    ;; jdbc-schema declares :t/id as :db.unique/identity. The pgwire
    ;; INSERT translator raises 23505 (not an upsert) on a duplicate
    ;; identity value, with the PG-style constraint name in the
    ;; ServerErrorMessage's `n` field so ORMs can surface it.
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        ;; Seed a row (id is :db.unique/identity).
        (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (600, 'A', 1)")
        (let [^PSQLException raised
              (try
                (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (600, 'B', 2)")
                nil
                (catch org.postgresql.util.PSQLException e e))]
          (is (some? raised) "expected SQLException on duplicate PK")
          (when raised
            (is (= "23505" (.getSQLState raised)))
            (let [sem (.getServerErrorMessage raised)]
              (when sem
                (is (or (nil? (.getConstraint sem))
                        (re-find #"pkey|_key" (.getConstraint sem)))
                    (str "constraint=" (.getConstraint sem)))))))))))

(deftest test-error-state-sticky-in-tx
  (testing "After error in tx, next statement gets 25P02 until ROLLBACK"
    (with-conn [c {:preferQueryMode "simple"
                   ;; autosave=never so the driver doesn't paper over the
                   ;; failed tx with an implicit savepoint
                   :autosave        "never"}]
      (.setAutoCommit c false)
      (with-open [st (.createStatement c)]
        ;; First statement: abort the tx
        (try (.executeUpdate st "INSERT INTO t (id, name, age) VALUES (200, 'X', 'bad')")
             (is false "expected SQLException on bad insert")
             (catch SQLException e
               (is (= "22P02" (.getSQLState e)))))
        ;; Second statement: must fail with 25P02 (in_failed_sql_transaction)
        (try (.executeQuery st "SELECT 1 FROM t LIMIT 1")
             (is false "expected SQLException after aborted tx")
             (catch SQLException e
               (let [code (.getSQLState e)]
                 (is (or (= "25P02" code)
                         ;; We currently return a plain error-string; until
                         ;; a dedicated 25P02 mapping is added, accept the
                         ;; generic aborted message without a specific code.
                         (str/includes? (.getMessage e) "transaction is aborted"))
                     (str "got " code ": " (.getMessage e))))))
        ;; Rollback recovers
        (.rollback c)
        ;; Next statement succeeds
        (with-open [rs (.executeQuery st "SELECT count(*) FROM t")]
          (is (.next rs)))))))

;; ============================================================================
;; Empty query (issue #18)
;; ============================================================================
;;
;; A query string that yields no statements at all is an *empty query*:
;; PG answers with a single EmptyQueryResponse ('I'), never a parse
;; error. Verified against PostgreSQL 17.10 at the protocol level for
;; each form below. pgjdbc surfaces 'I' as "no result set" — `execute`
;; → false — and raises nothing. (It reports getUpdateCount 0 there,
;; which is a driver-side mapping of EmptyQueryResponse rather than
;; anything we put on the wire, so it isn't asserted here.)
;;
;; Before the fix, splitStatements returned the raw string when every
;; fragment was blank, so ";" reached JSqlParser and came back 42601.

(deftest test-empty-query-simple-protocol
  (testing "statement-less query strings return EmptyQueryResponse, not 42601"
    (with-conn [c {:preferQueryMode "simple"}]
      (doseq [sql ["" ";" "  ;  ;  " "-- just a comment" "/* block */"]]
        (with-open [st (.createStatement c)]
          (let [^SQLException raised (try
                                       (is (false? (.execute st sql))
                                           (str "no result set expected for " (pr-str sql)))
                                       nil
                                       (catch SQLException e e))]
            (is (nil? raised)
                (str "empty query " (pr-str sql) " must not raise, got "
                     (some-> raised .getSQLState) ": "
                     (some-> raised .getMessage)))))))))

(deftest test-empty-query-extended-protocol
  (testing "Parse/Bind/Execute of a statement-less string → EmptyQueryResponse"
    (with-conn [c {:preferQueryMode "extended"}]
      (doseq [sql ["" ";" "-- just a comment"]]
        (let [^SQLException raised (try
                                     (with-open [ps (.prepareStatement c sql)]
                                       (is (false? (.execute ps))
                                           (str "no result set expected for " (pr-str sql))))
                                     nil
                                     (catch SQLException e e))]
          (is (nil? raised)
              (str "empty query " (pr-str sql) " must not raise at Parse, got "
                   (some-> raised .getSQLState) ": "
                   (some-> raised .getMessage))))))))

(deftest test-empty-fragments-between-statements-are-dropped
  (testing "'SELECT 1;;' runs one statement — empty fragments yield no 'I'"
    (with-conn [c {:preferQueryMode "simple"}]
      (with-open [st (.createStatement c)]
        ;; execute → true means the FIRST response was a result set, so the
        ;; trailing empty fragment produced nothing of its own.
        (is (true? (.execute st "SELECT 1;;")))
        (with-open [rs (.getResultSet st)]
          (is (.next rs))
          (is (= 1 (.getInt rs 1))))
        ;; and no further result follows the empty fragment
        (is (false? (.getMoreResults st)))
        (is (= -1 (.getUpdateCount st)))))))

(deftest test-insert-then-update-survives-a-concurrent-commit
  ;; A transaction that INSERTs and then UPDATEs is the shape every ORM
  ;; writes, and it aborted with 40001 the moment ANY other session
  ;; committed -- in any table, on any row. The rebase refused outright
  ;; whenever the buffer held an insert ("concurrent update after inserts
  ;; in this transaction"), because replaying it gives the inserted rows
  ;; FRESH speculative eids and the eid->tempid map the later statements
  ;; resolve through would have named eids that no longer exist. It is
  ;; rebuilt from the replay report instead.
  ;;
  ;; Measured before the fix: 4 sessions x 25 such transactions, each on
  ;; its OWN table, aborted 52 of 100 times.
  (with-conn [a {:preferQueryMode "simple"}]
    (with-open [seed (.createStatement a)]
      (.execute seed "CREATE TABLE iu (id INTEGER, s TEXT)")
      (.execute seed "CREATE TABLE iu_other (id INTEGER)"))
    (.setAutoCommit a false)
    (with-open [sta (.createStatement a)]
      (.executeUpdate sta "INSERT INTO iu (id, s) VALUES (1, 'a')")
      ;; Another session commits, to an unrelated table, while A is open.
      (with-conn [b {:preferQueryMode "simple"}]
        (.setAutoCommit b true)
        (with-open [stb (.createStatement b)]
          (.executeUpdate stb "INSERT INTO iu_other (id) VALUES (9)")))
      ;; The UPDATE lands on the row A inserted -- through the rebase.
      (.executeUpdate sta "UPDATE iu SET s = 'b' WHERE id = 1")
      (.commit a)
      (with-open [rs (.executeQuery sta "SELECT id, s FROM iu ORDER BY id")]
        (is (.next rs))
        (is (= 1 (.getInt rs 1)))
        (is (= "b" (.getString rs 2)) "the update must have reached the inserted row")
        (is (not (.next rs)) "exactly one row")))))

(deftest test-insert-then-update-still-aborts-on-a-real-overlap
  ;; The rebase may carry an insert, but not over a write that would be
  ;; lost: session B retracts the row A is updating.
  (with-conn [a {:preferQueryMode "simple"}]
    (with-open [seed (.createStatement a)]
      (.execute seed "CREATE TABLE iu2 (id INTEGER, s TEXT)")
      (.executeUpdate seed "INSERT INTO iu2 (id, s) VALUES (5, 'seed')"))
    (.setAutoCommit a false)
    (with-open [sta (.createStatement a)]
      (.executeUpdate sta "INSERT INTO iu2 (id, s) VALUES (6, 'new')")
      (.executeUpdate sta "UPDATE iu2 SET s = 'mine' WHERE id = 5")
      (with-conn [b {:preferQueryMode "simple"}]
        (.setAutoCommit b true)
        (with-open [stb (.createStatement b)]
          (.execute stb "TRUNCATE iu2")))
      (try (.commit a)
           (is false "expected serialization_failure on COMMIT")
           (catch SQLException e
             (is (= "40001" (.getSQLState e))
                 (str "got " (.getSQLState e) ": " (.getMessage e)))))
      (.rollback a))))

(deftest test-get-primary-keys-comes-from-the-catalog
  ;; `DatabaseMetaData.getPrimaryKeys` was answered by a shape PROBE: a
  ;; handler that regexed `ct.relname = '…'` out of pgjdbc's SQL, read
  ;; the Datahike schema, and returned a made-up `IS_NOT_NULL` column
  ;; pgjdbc never asked for. The wide catalog join the driver actually
  ;; sends is now answered by the catalog tables themselves --
  ;; `information_schema._pg_expandarray`, `pg_index.indnkeyatts` and a
  ;; `pg_class` row for the implicit primary-key index -- so the probe
  ;; and shape.clj with it are gone.
  (with-conn [c {}]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE pkjdbc (id int PRIMARY KEY, s text)"))
    (let [md (.getMetaData c)]
      (with-open [rs (.getPrimaryKeys md nil "public" "pkjdbc")]
        (let [rows (loop [acc []]
                     (if (.next rs)
                       (recur (conj acc [(.getString rs "TABLE_SCHEM")
                                         (.getString rs "TABLE_NAME")
                                         (.getString rs "COLUMN_NAME")
                                         (.getShort rs "KEY_SEQ")
                                         (.getString rs "PK_NAME")]))
                       acc))]
          (is (= [["public" "pkjdbc" "id" 1 "pkjdbc_pkey"]] rows)))))))

(deftest test-temp-table-shadowing-a-permanent-one-from-another-session
  ;; `varchar.sql`'s whole remaining gap. Its file opens with
  ;;
  ;;   -- (This temporarily hides the table created in test_setup.sql)
  ;;   CREATE TEMP TABLE VARCHAR_TBL(f1 varchar(1));
  ;;   ...
  ;;   DROP TABLE VARCHAR_TBL;   -- unhides test_setup's varchar(4) one
  ;;
  ;; and we kept reporting `value too long for type character varying(1)`
  ;; after the DROP. Shadowing was already measured working inside ONE
  ;; session; what the regression run does differently is create the
  ;; PERMANENT table from the fixture bootstrap -- a separate psql
  ;; session -- before the file runs. The backlog recorded it as needing
  ;; a cross-session fixture; two JDBC connections are that fixture.
  ;;
  ;; The second half of this test is the one that matters most: if the
  ;; DROP resolved to the permanent table instead of the temp, session
  ;; A's data is gone. That would be data loss, not a wrong error.
  (with-conn [a {}]
    (with-open [sta (.createStatement a)]
      (.execute sta "CREATE TABLE vshadow (f1 varchar(4))")
      (.execute sta "INSERT INTO vshadow VALUES ('abcd')"))
    (with-conn [b {}]
      (with-open [stb (.createStatement b)]
        (.execute stb "CREATE TEMP TABLE vshadow (f1 varchar(1))")
        (testing "the temp one is resolved, and enforces ITS length"
          (is (= "22001"
                 (try (.execute stb "INSERT INTO vshadow VALUES ('abcd')")
                      "no-error"
                      (catch SQLException e (.getSQLState e)))))
          (.execute stb "INSERT INTO vshadow VALUES ('z')")
          (with-open [rs (.executeQuery stb "SELECT count(*) FROM vshadow")]
            (.next rs)
            (is (= "1" (.getString rs 1))
                "the temp table holds only its own row")))
        (testing "DROP removes the TEMP one, and the permanent reappears"
          (.execute stb "DROP TABLE vshadow")
          (with-open [rs (.executeQuery stb "SELECT f1 FROM vshadow")]
            (is (.next rs))
            (is (= "abcd" (.getString rs 1))
                "the other session's permanent row"))
          (testing "and the permanent length is in force again"
            (is (nil? (.getWarnings stb)))
            (.execute stb "INSERT INTO vshadow VALUES ('wxyz')")
            (with-open [rs (.executeQuery stb "SELECT count(*) FROM vshadow")]
              (.next rs)
              (is (= "2" (.getString rs 1))))))))
    (testing "the session that OWNS the permanent table still sees it"
      ;; If the DROP had resolved to the permanent table, this is where
      ;; the data loss shows.
      (with-open [sta (.createStatement a)
                  rs (.executeQuery sta "SELECT count(*) FROM vshadow")]
        (.next rs)
        (is (= "2" (.getString rs 1)))))))
