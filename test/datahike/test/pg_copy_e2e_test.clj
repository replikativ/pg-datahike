(ns datahike.test.pg-copy-e2e-test
  "End-to-end integration test for `COPY ... FROM STDIN` against
   an in-process pg-datahike server. Drives the full wire-protocol
   COPY-IN sub-protocol via pgjdbc's `CopyManager` API — the same
   API that `psql \\copy` uses under the hood, so this exercises
   the same bytes that pg_dump's default-format output produces."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [java.io StringReader]
           [java.sql Connection DriverManager]
           [org.postgresql.copy CopyIn]
           [org.postgresql PGConnection]
           [org.postgresql.copy CopyManager]))

(def ^:dynamic *conn* nil)
(def ^:dynamic *port* nil)

(defn- jdbc-url [port]
  (str "jdbc:postgresql://localhost:" port "/datahike"
       "?user=datahike&password=datahike"))

(defn- copy-fixture [f]
  (Class/forName "org.postgresql.Driver")
  (pg/reset-lock-registry!)
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write
             :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          srv  (pg/start-server conn {:port 0})
          port (.getPort ^datahike.pg.PgWireServer (:server srv))]
      (try
        ;; Define a target table over JDBC so the schema layer
        ;; matches what a real psql / pg_dump round-trip would set up.
        (with-open [c (DriverManager/getConnection (jdbc-url port))]
          (with-open [stmt (.createStatement c)]
            (.execute stmt
                      (str "CREATE TABLE users ("
                           "id INTEGER PRIMARY KEY, "
                           "name TEXT, "
                           "email TEXT, "
                           "active BOOLEAN)"))))
        (binding [*conn* conn *port* port]
          (f))
        (finally
          (.stop ^datahike.pg.PgWireServer (:server srv))
          (d/release conn)
          (d/delete-database cfg))))))

(use-fixtures :each copy-fixture)

(defn- copy-in-text
  "Drive a `COPY users FROM stdin` using pgjdbc's CopyManager and the
   given text-format payload. Returns the row count reported by
   the server in the CommandComplete tag."
  [^Connection c ^String sql ^String body]
  (let [pgconn (.unwrap c PGConnection)
        cm    (CopyManager. pgconn)
        in    (StringReader. body)]
    (.copyIn cm sql in)))

(defn- open-copy
  ^CopyIn [^Connection c ^String sql]
  (.copyIn (CopyManager. (.unwrap c PGConnection)) sql))

(defn- query-rows [^Connection c sql]
  (with-open [stmt (.createStatement c)
              rs   (.executeQuery stmt sql)]
    (let [n (.getColumnCount (.getMetaData rs))]
      (loop [out []]
        (if (.next rs)
          (recur (conj out (mapv #(.getObject rs (int %)) (range 1 (inc n)))))
          out)))))

;; ============================================================================
;; Text format
;; ============================================================================

(deftest copy-sequence-default-survives-failed-row
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_ids (id int GENERATED ALWAYS AS IDENTITY, v int NOT NULL)"))
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY copy_ids(v) FROM STDIN" "\\N\n")))
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY copy_ids(id,v) FROM STDIN" "\\N\t6\n")))
    (is (= 1 (copy-in-text c "COPY copy_ids(v) FROM STDIN" "7\n")))
    (is (= [[2 7]] (query-rows c "SELECT id,v FROM copy_ids")))
    (is (= 1 (copy-in-text c "COPY copy_ids(id,v) FROM STDIN" "99\t8\n")))
    (is (= [[2 7] [99 8]] (query-rows c "SELECT id,v FROM copy_ids ORDER BY id")))))

(deftest copy-into-inheritance-keeps-the-row-in-its-physical-table
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))
              st (.createStatement c)]
    (.execute st "CREATE TABLE copy_child (PRIMARY KEY(id)) INHERITS (users)")
    (.execute st "INSERT INTO users(id,name) VALUES(7,'parent')")
    (is (= 1 (copy-in-text c "COPY copy_child(id,name) FROM STDIN" "7\tchild\n")))
    (is (= [[7 "child"] [7 "parent"]]
           (query-rows c "SELECT id,name FROM users WHERE id=7 ORDER BY name")))
    (is (= [[7 "parent"]] (query-rows c "SELECT id,name FROM ONLY users")))
    (is (= [[7 "child"]] (query-rows c "SELECT id,name FROM ONLY copy_child")))))

(deftest copy-default-marker
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_defaults ("
                        "id int PRIMARY KEY, v text NOT NULL DEFAULT 'fallback')")))
    (is (= 2 (copy-in-text c "COPY copy_defaults FROM STDIN WITH (DEFAULT '\\D')"
                           "1\t\\D\n2\tvalue\n")))
    (is (= [[1 "fallback"] [2 "value"]]
           (query-rows c "SELECT id,v FROM copy_defaults ORDER BY id")))
    (let [e (try
              (copy-in-text c "COPY copy_defaults FROM STDIN WITH (DEFAULT '\\D')"
                            "\\D\tvalue\n")
              nil
              (catch java.sql.SQLException e e))]
      (is (= "22P04" (.getSQLState ^java.sql.SQLException e))))
    (is (= 1 (copy-in-text c
                           "COPY copy_defaults FROM STDIN WITH (FORMAT csv, DEFAULT '\\D')"
                           "3,\"\\D\"\n")))
    (is (= "\\D" (ffirst (query-rows c "SELECT v FROM copy_defaults WHERE id=3"))))))

(deftest copy-preserves-explicit-nulls-in-columns-with-defaults
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_nullable ("
                        "id int PRIMARY KEY, label text DEFAULT 'fallback', "
                        "quantity int DEFAULT (20 + 22))")))
    (is (= 1 (copy-in-text c "COPY copy_nullable FROM STDIN" "1\t\\N\t7\n")))
    (is (= 1 (copy-in-text c "COPY copy_nullable (id) FROM STDIN" "2\n")))
    (let [select "SELECT id, label, quantity FROM copy_nullable ORDER BY id"
          initial [[1 nil 7] [2 "fallback" 42]]
          finished (conj initial [3 "explicit" nil])]
      (is (= initial (query-rows c select)))
      (.setAutoCommit c false)
      (is (= 1 (copy-in-text c "COPY copy_nullable FROM STDIN" "3\texplicit\t\\N\n")))
      (is (= finished (query-rows c select)))
      (.commit c)
      (with-open [reader (DriverManager/getConnection (jdbc-url *port*))]
        (is (= finished (query-rows reader select)))))))

(deftest copy-decodes-utf8-across-wire-frame-boundaries
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [^CopyIn copy (open-copy c "COPY users(id,name) FROM STDIN")
          bytes (.getBytes "1\tGrüße 🌍\n" java.nio.charset.StandardCharsets/UTF_8)]
      ;; One byte per CopyData message exercises every boundary inside the
      ;; two-byte and four-byte characters.
      (dotimes [offset (alength bytes)]
        (.writeToCopy copy bytes offset 1))
      (is (= 1 (.endCopy copy))))
    (is (= [["Grüße 🌍"]]
           (query-rows c "SELECT name FROM users WHERE id=1")))))

(deftest copy-rejects-truncated-utf8
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [^CopyIn copy (open-copy c "COPY users(id,name) FROM STDIN")
          prefix (.getBytes "1\t" java.nio.charset.StandardCharsets/UTF_8)
          truncated (byte-array [(unchecked-byte 0xE2) (unchecked-byte 0x82)])]
      (.writeToCopy copy prefix 0 (alength prefix))
      (.writeToCopy copy truncated 0 (alength truncated))
      (let [e (try (.endCopy copy) nil
                   (catch java.sql.SQLException e e))]
        (is (= "22021" (.getSQLState ^java.sql.SQLException e)))))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM users")))))

(deftest copy-rejects-malformed-utf8-and-nul
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (doseq [^bytes invalid [(byte-array [(unchecked-byte 0xE2)
                                         (unchecked-byte 0x28)
                                         (unchecked-byte 0xA1)])
                            (byte-array [0])]]
      (let [^CopyIn copy (open-copy c "COPY users(id,name) FROM STDIN")
            prefix (.getBytes "1\t" java.nio.charset.StandardCharsets/UTF_8)]
        (.writeToCopy copy prefix 0 (alength prefix))
        (.writeToCopy copy invalid 0 (alength invalid))
        (let [e (try (.endCopy copy) nil
                     (catch java.sql.SQLException e e))]
          (is (= "22021" (.getSQLState ^java.sql.SQLException e))))))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM users")))))

(deftest copy-ignores-invalid-bytes-after-text-end-marker
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [^CopyIn copy (open-copy c "COPY users(id,name) FROM STDIN")
          prefix (.getBytes "1\tok\n\\.\n" java.nio.charset.StandardCharsets/UTF_8)
          invalid (byte-array [(unchecked-byte 0xFF)])
          payload (byte-array (+ (alength prefix) 1))]
      (System/arraycopy prefix 0 payload 0 (alength prefix))
      (aset-byte payload (alength prefix) (aget invalid 0))
      (.writeToCopy copy payload 0 (alength payload))
      (is (= 1 (.endCopy copy))))
    (is (= [[1 "ok"]] (query-rows c "SELECT id,name FROM users")))))

(deftest copy-defaults-follow-supplied-column-order
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_order_a (id int GENERATED ALWAYS AS IDENTITY, v int)")
      (.execute st "CREATE TABLE copy_order_b (id int GENERATED ALWAYS AS IDENTITY, v int)"))
    ;; A supplied DEFAULT marker is evaluated where it occurs: id first,
    ;; then the invalid v field. The failed statement still reserves id=1.
    (is (thrown? java.sql.SQLException
                 (copy-in-text c
                               "COPY copy_order_a(id,v) FROM STDIN WITH (DEFAULT '\\D')"
                               "\\D\tnot-an-int\n")))
    (is (= 1 (copy-in-text c "COPY copy_order_a(v) FROM STDIN" "10\n")))
    (is (= [[2 10]] (query-rows c "SELECT id,v FROM copy_order_a")))
    ;; Reversing the supplied columns makes coercion fail before the marker,
    ;; so no identity value is consumed.
    (is (thrown? java.sql.SQLException
                 (copy-in-text c
                               "COPY copy_order_b(v,id) FROM STDIN WITH (DEFAULT '\\D')"
                               "not-an-int\t\\D\n")))
    (is (= 1 (copy-in-text c "COPY copy_order_b(v) FROM STDIN" "10\n")))
    (is (= [[1 10]] (query-rows c "SELECT id,v FROM copy_order_b")))))

(deftest invalid-default-marker-is-detected-before-row-conversion
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE SEQUENCE copy_preflight_seq")
      (.execute st (str "CREATE TABLE copy_preflight ("
                        "generated int DEFAULT nextval('copy_preflight_seq'), "
                        "plain int)"))
      (.execute st "CREATE TABLE copy_preflight_plain (a int, b int)"))
    ;; The second marker has no default. PostgreSQL discovers that while
    ;; parsing the raw row, before evaluating the valid sequence marker.
    (let [e (try
              (copy-in-text c
                            "COPY copy_preflight FROM STDIN WITH (DEFAULT '\\D')"
                            "\\D\t\\D\n")
              nil
              (catch java.sql.SQLException e e))]
      (is (= "22P04" (.getSQLState ^java.sql.SQLException e))))
    (is (= 1 (copy-in-text c "COPY copy_preflight(plain) FROM STDIN" "7\n")))
    (is (= [[1 7]] (query-rows c "SELECT generated,plain FROM copy_preflight")))
    (doseq [body ["\\D\n" "\\D\t2\textra\n"]]
      (let [^java.sql.SQLException e (try
                                       (copy-in-text c
                                                     "COPY copy_preflight_plain FROM STDIN WITH (DEFAULT '\\D')"
                                                     body)
                                       nil
                                       (catch java.sql.SQLException e e))]
        (is (re-find #"unexpected default marker" (.getMessage e)))))
    (let [^java.sql.SQLException e (try
                                     (copy-in-text c
                                                   "COPY copy_preflight_plain FROM STDIN WITH (DEFAULT '\\D')"
                                                   "1\t2\t\\D\n")
                                     nil
                                     (catch java.sql.SQLException e e))]
      (is (re-find #"extra data" (.getMessage e))))))

(deftest cancel-request-between-copy-frames-does-not-leak
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [^PGConnection pgconn (.unwrap c PGConnection)
          ^CopyIn copy (.copyIn (CopyManager. pgconn)
                                "COPY users(id,name) FROM STDIN")
          first-row (.getBytes "1\tbefore\n" java.nio.charset.StandardCharsets/UTF_8)
          second-row (.getBytes "2\tafter\n" java.nio.charset.StandardCharsets/UTF_8)]
      (.writeToCopy copy first-row 0 (alength first-row))
      ;; CancelRequest uses its own connection and has no acknowledgement.
      ;; Give its accept task a short scheduling window before the next frame.
      (.cancelQuery pgconn)
      (Thread/sleep 50)
      (.writeToCopy copy second-row 0 (alength second-row))
      (let [e (try (.endCopy copy) nil
                   (catch java.sql.SQLException e e))]
        (is (= "57014" (.getSQLState ^java.sql.SQLException e)))))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM users")))
    ;; The COPY statement boundary clears both flag and interrupt state.
    (is (= [[1]] (query-rows c "SELECT 1")))))

(deftest copy-keeps-one-statement-time-for-defaults
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_time (id int PRIMARY KEY, at timestamp DEFAULT now())"))
    (let [^CopyIn copy (open-copy c "COPY copy_time(id) FROM STDIN")
          first-row (.getBytes "1\n" java.nio.charset.StandardCharsets/UTF_8)
          second-row (.getBytes "2\n" java.nio.charset.StandardCharsets/UTF_8)]
      (.writeToCopy copy first-row 0 (alength first-row))
      (Thread/sleep 20)
      (.writeToCopy copy second-row 0 (alength second-row))
      (is (= 2 (.endCopy copy))))
    (let [[first-time second-time]
          (map first (query-rows c "SELECT at FROM copy_time ORDER BY id"))]
      (is (= first-time second-time)))))

(deftest statement-timeout-covers-the-copy-stream
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "SET statement_timeout = '20ms'"))
    (let [^CopyIn copy (open-copy c "COPY users(id,name) FROM STDIN")
          row (.getBytes "1\tlate\n" java.nio.charset.StandardCharsets/UTF_8)]
      (Thread/sleep 75)
      (.writeToCopy copy row 0 (alength row))
      (let [e (try (.endCopy copy) nil
                   (catch java.sql.SQLException e e))]
        (is (= "57014" (.getSQLState ^java.sql.SQLException e)))))
    ;; Clear it before the verification query. The 20ms timeout is
    ;; session-scoped and this SELECT runs on the same connection, so
    ;; on a loaded machine the check itself was cancelled -- the test
    ;; failed by its own setup rather than by anything COPY did.
    (with-open [st (.createStatement c)]
      (.execute st "SET statement_timeout = 0"))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM users")))))

(deftest copy-late-row-failure-rolls-back-the-whole-statement
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_atomic (id int, v int NOT NULL)"))
    ;; The former implementation committed every 1,000 rows.  A failure in
    ;; row 1,001 therefore leaked a complete prefix of a failed COPY.
    (let [body (str (apply str (map #(str % "\t" % "\n") (range 1 1001)))
                    "1001\t\\N\n")]
      (is (thrown? java.sql.SQLException
                   (copy-in-text c "COPY copy_atomic(id,v) FROM STDIN" body))))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM copy_atomic")))))

(deftest copy-late-unique-failure-preserves-sequence-cutoff
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_cutoff ("
                        "id int GENERATED ALWAYS AS IDENTITY, v int UNIQUE)")))
    (let [body (str (apply str (map #(str % "\n") (range 1 1001)))
                    ;; Row 1,001 evaluates its identity default and then fails.
                    "1\n"
                    ;; This row must never be evaluated.
                    "1002\n")]
      (is (thrown? java.sql.SQLException
                   (copy-in-text c "COPY copy_cutoff(v) FROM STDIN" body))))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM copy_cutoff")))
    (is (= 1 (copy-in-text c "COPY copy_cutoff(v) FROM STDIN" "2000\n")))
    (is (= [[1002 2000]] (query-rows c "SELECT id,v FROM copy_cutoff")))))

(deftest copy-prepares-each-row-before-reading-the-next-one
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_error_order ("
                        "id int GENERATED ALWAYS AS IDENTITY, "
                        "v int CHECK (v > 0))")))
    (let [error (try
                  (copy-in-text c "COPY copy_error_order(v) FROM STDIN"
                                "-1\nnot-an-int\n")
                  nil
                  (catch java.sql.SQLException e e))]
      (is (= "23514" (.getSQLState ^java.sql.SQLException error))))
    ;; The CHECK-failing first row consumed its default; the later coercion
    ;; error was never reached.
    (is (= 1 (copy-in-text c "COPY copy_error_order(v) FROM STDIN" "1\n")))
    (is (= [[2 1]] (query-rows c "SELECT id,v FROM copy_error_order")))))

(deftest copy-processes-valid-rows-before-a-later-decoder-error
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_decode_order ("
                        "id int GENERATED ALWAYS AS IDENTITY, v int)")))
    ;; The first NL-terminated row is valid.  The later bare CR conflicts with
    ;; that established EOL style and fails during decoder finalization.
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY copy_decode_order(v) FROM STDIN"
                               "10\n20\r")))
    (is (= 1 (copy-in-text c "COPY copy_decode_order(v) FROM STDIN" "30\n")))
    (is (= [[2 30]] (query-rows c "SELECT id,v FROM copy_decode_order")))))

(deftest copy-processes-a-bare-cr-row-before-a-later-decoder-error
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_cr_decode_order ("
                        "id int GENERATED ALWAYS AS IDENTITY, v int)")))
    ;; This is the opposite streaming boundary: the first row establishes CR,
    ;; then the following NL is inconsistent.  Resolving CR lookahead must
    ;; publish row 1 to candidate evaluation before parsing the later error.
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY copy_cr_decode_order(v) FROM STDIN"
                               "10\r20\n")))
    (is (= 1 (copy-in-text c "COPY copy_cr_decode_order(v) FROM STDIN" "30\r")))
    (is (= [[2 30]] (query-rows c "SELECT id,v FROM copy_cr_decode_order")))))

(deftest copy-fail-discards-every-received-row
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_cancelled (id int)"))
    (let [cm (CopyManager. (.unwrap c PGConnection))
          ^CopyIn copy (.copyIn cm "COPY copy_cancelled(id) FROM STDIN")
          bytes (.getBytes ^String (apply str (map #(str % "\n") (range 1 1201)))
                           java.nio.charset.StandardCharsets/UTF_8)]
      (.writeToCopy copy bytes 0 (alength bytes))
      (.cancelCopy copy))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM copy_cancelled")))))

(deftest copy-participates-in-an-explicit-transaction
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_tx (id int)")
      (.execute st "BEGIN"))
    (is (= 2 (copy-in-text c "COPY copy_tx(id) FROM STDIN" "1\n2\n")))
    ;; Rows are visible to later statements in the same transaction.
    (is (= [[2]] (query-rows c "SELECT count(*) FROM copy_tx")))
    (with-open [st (.createStatement c)]
      (.execute st "ROLLBACK"))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM copy_tx")))))

(deftest copy-commits-with-an-explicit-transaction
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_commit (id int)")
      (.execute st "BEGIN"))
    (is (= 2 (copy-in-text c "COPY copy_commit(id) FROM STDIN" "1\n2\n")))
    (with-open [st (.createStatement c)]
      (.execute st "COMMIT"))
    (is (= [[1] [2]] (query-rows c "SELECT id FROM copy_commit ORDER BY id")))))

(deftest two-copy-statements-in-one-transaction-use-distinct-tempids
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_twice (id int)")
      (.execute st "BEGIN"))
    (is (= 2 (copy-in-text c "COPY copy_twice(id) FROM STDIN" "1\n2\n")))
    (is (= 2 (copy-in-text c "COPY copy_twice(id) FROM STDIN" "3\n4\n")))
    (with-open [st (.createStatement c)]
      (.execute st "COMMIT"))
    (is (= [[1] [2] [3] [4]]
           (query-rows c "SELECT id FROM copy_twice ORDER BY id")))))

(deftest transaction-local-copy-replays-delete-and-truncate-in-order
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))
              st (.createStatement c)]
    (.execute st "CREATE TABLE copy_parent (id int PRIMARY KEY)")
    (.execute st "CREATE TABLE copy_child (id int REFERENCES copy_parent(id))")
    (.execute st "BEGIN")
    (.executeUpdate st "INSERT INTO copy_parent VALUES (1),(2)")
    (is (= 2 (copy-in-text c "COPY copy_child(id) FROM STDIN" "1\n2\n")))
    (is (= 1 (.executeUpdate st "DELETE FROM copy_child WHERE id = 1")))
    (.execute st "COMMIT")
    (is (= [[2]] (query-rows c "SELECT id FROM copy_child")))
    (.execute st "BEGIN")
    (is (= 1 (copy-in-text c "COPY copy_child(id) FROM STDIN" "1\n")))
    (.execute st "TRUNCATE copy_parent, copy_child")
    (.execute st "COMMIT")
    (is (= [] (query-rows c "SELECT id FROM copy_parent")))
    (is (= [] (query-rows c "SELECT id FROM copy_child")))))

(deftest qualified-truncate-replays-copy-without-touching-the-public-table
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))
              st (.createStatement c)]
    (.execute st "CREATE SCHEMA replay_scope")
    (.execute st "CREATE TABLE replay_scope.users (id int PRIMARY KEY)")
    (.execute st "INSERT INTO public.users (id) VALUES (99)")
    (.execute st "BEGIN")
    (is (= 1 (copy-in-text c "COPY replay_scope.users (id) FROM STDIN" "10\n")))
    (.execute st "TRUNCATE replay_scope.users")
    (is (= 1 (copy-in-text c "COPY replay_scope.users (id) FROM STDIN" "20\n")))
    (.execute st "COMMIT")
    (is (= [[20]] (query-rows c "SELECT id FROM replay_scope.users")))
    (is (= [[99]] (query-rows c "SELECT id FROM public.users")))))

(deftest copy-rolls-back-to-savepoint
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_savepoint (id int)")
      (.execute st "BEGIN")
      (.execute st "SAVEPOINT before_copy"))
    (is (= 2 (copy-in-text c "COPY copy_savepoint(id) FROM STDIN" "1\n2\n")))
    (with-open [st (.createStatement c)]
      (.execute st "ROLLBACK TO SAVEPOINT before_copy")
      (.execute st "COMMIT"))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM copy_savepoint")))))

(deftest copy-uses-a-sequence-created-in-the-surrounding-transaction
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "BEGIN")
      (.execute st (str "CREATE TABLE copy_local_sequence ("
                        "id int GENERATED ALWAYS AS IDENTITY, v int)")))
    (is (= 2 (copy-in-text c "COPY copy_local_sequence(v) FROM STDIN" "10\n20\n")))
    (is (= [[1 10] [2 20]]
           (query-rows c "SELECT id,v FROM copy_local_sequence ORDER BY id")))
    (with-open [st (.createStatement c)]
      (.execute st "COMMIT"))
    (is (= [[1 10] [2 20]]
           (query-rows c "SELECT id,v FROM copy_local_sequence ORDER BY id")))))

(deftest large-copy-with-existing-sequence-commits-inside-begin
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_existing_sequence ("
                        "id int GENERATED ALWAYS AS IDENTITY, v int)"))
      (.execute st "BEGIN"))
    ;; More reservations than the 512-entry recent-commit conflict ring.
    (let [body (apply str (map #(str % "\n") (range 600)))]
      (is (= 600 (copy-in-text c
                               "COPY copy_existing_sequence(v) FROM STDIN"
                               body))))
    (with-open [st (.createStatement c)]
      (.execute st "COMMIT"))
    (is (= [[600]]
           (query-rows c "SELECT count(*) FROM copy_existing_sequence")))))

(deftest copy-native-identity-is-rechecked-at-publication
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_concurrent (id int PRIMARY KEY, v int)"))
    (let [cm (CopyManager. (.unwrap c PGConnection))
          ^CopyIn copy (.copyIn cm "COPY copy_concurrent(id,v) FROM STDIN")
          bytes (.getBytes "1\t10\n" java.nio.charset.StandardCharsets/UTF_8)]
      (.writeToCopy copy bytes 0 (alength bytes))
      ;; Land a conflicting native write after candidate preparation but before
      ;; CopyDone. Datahike identity tempids would otherwise upsert onto it.
      (d/transact *conn* [{:db/id "concurrent-row"
                           :copy_concurrent/id 1
                           :copy_concurrent/v 99
                           :copy_concurrent/db-row-exists true}])
      (let [error (try (.endCopy copy) nil
                       (catch java.sql.SQLException e e))]
        (is (= "23505" (.getSQLState ^java.sql.SQLException error)))))
    (is (= [[1 99]]
           (query-rows c "SELECT id,v FROM copy_concurrent")))))

(deftest copy-self-fk-can-reference-a-row-in-a-later-batch
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st (str "CREATE TABLE copy_self_fk (id int PRIMARY KEY, "
                        "parent_id int REFERENCES copy_self_fk(id))")))
    (let [body (str "1\t1001\n"
                    (apply str (map #(str % "\t\\N\n") (range 2 1001)))
                    "1001\t\\N\n")]
      (is (= 1001 (copy-in-text c
                                "COPY copy_self_fk(id,parent_id) FROM STDIN"
                                body))))
    (is (= [[1001]]
           (query-rows c "SELECT parent_id FROM copy_self_fk WHERE id = 1")))))

(deftest failed-copy-aborts-an-explicit-transaction
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE copy_failed_tx (id int NOT NULL)")
      (.execute st "BEGIN"))
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY copy_failed_tx(id) FROM STDIN" "\\N\n")))
    (is (thrown? java.sql.SQLException
                 (query-rows c "SELECT count(*) FROM copy_failed_tx")))
    (with-open [st (.createStatement c)]
      (.execute st "ROLLBACK"))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM copy_failed_tx")))))

(deftest copy-text-format-basic
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin"
                          (str "1\talice\talice@example.com\tt\n"
                               "2\tbob\tbob@example.com\tf\n"
                               "3\tcarol\tcarol@example.com\tt\n"))]
      (is (= 3 n) "COPY should report 3 rows")
      (is (= 3 (count (query-rows c "SELECT id, name FROM users")))))))

(deftest copy-accepts-a-schema-qualified-table
  ;; `COPY public.users` built its attributes in the `public` namespace
  ;; — `:public/id` instead of `:users/id` — so the transaction failed
  ;; with "Bad entity attribute". The row-marker line right next to it
  ;; already used the table name, so the two disagreed.
  ;;
  ;; It matters because pg_dump ALWAYS emits the qualified form:
  ;; restoring a real PostgreSQL dump died on its first COPY block.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n (copy-in-text c "COPY public.users (id, name, email, active) FROM stdin"
                          (str "1\talice\talice@example.com\tt\n"
                               "2\tbob\tbob@example.com\tf\n"))]
      (is (= 2 n) "a schema-qualified COPY should load its rows")
      (is (= [[1 "alice"] [2 "bob"]]
             (query-rows c "SELECT id, name FROM users ORDER BY id"))))))

(deftest copy-text-format-with-null
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin"
                          (str "1\talice\t\\N\tt\n"
                               "2\t\\N\tbob@example.com\t\\N\n"))]
      (is (= 2 n))
      (let [rows (query-rows c "SELECT id, name, email FROM users ORDER BY id")]
        (is (= 2 (count rows)))
        ;; Row 1: email = NULL
        ;; Row 2: name = NULL
        ;; pgjdbc returns nil / Java null for SQL NULL
        (is (or (nil? (nth (first rows) 2)) (= "" (nth (first rows) 2))))
        (is (or (nil? (nth (second rows) 1)) (= "" (nth (second rows) 1))))))))

(deftest copy-text-format-with-escapes
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    ;; pg_dump-style: tabs and newlines inside string fields are
    ;; backslash-escaped.
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin"
                          "1\twith\\ttab\tline\\nwith\\nnewlines\tt\n")]
      (is (= 1 n))
      (let [rows (query-rows c "SELECT name, email FROM users")
            row (first rows)]
        (is (= "with\ttab" (first row)))
        (is (= "line\nwith\nnewlines" (second row)))))))

(deftest copy-text-format-eod-marker
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    ;; Bytes after `\.` on its own line are discarded
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin"
                          (str "1\talice\ta@x\tt\n"
                               "2\tbob\tb@x\tf\n"
                               "\\.\n"
                               "3\tignored\ti@x\tt\n"))]
      (is (= 2 n))
      (is (= 2 (count (query-rows c "SELECT * FROM users")))))))

;; ============================================================================
;; CSV format
;; ============================================================================

(deftest copy-csv-format-basic
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin WITH (FORMAT 'csv')"
                          (str "1,alice,alice@example.com,t\n"
                               "2,bob,bob@example.com,f\n"))]
      (is (= 2 n))
      (is (= 2 (count (query-rows c "SELECT id FROM users")))))))

(deftest copy-csv-format-quoted-fields
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin WITH (FORMAT 'csv')"
                          (str "1,\"hello, world\",\"line1\nline2\",t\n"
                               "2,\"with \"\"embedded\"\" quote\",e@x,f\n"))]
      (is (= 2 n))
      (let [rows (query-rows c "SELECT name, email FROM users ORDER BY id")]
        (is (= "hello, world" (first (first rows))))
        (is (= "line1\nline2"  (second (first rows))))
        (is (= "with \"embedded\" quote" (first (second rows))))))))

(deftest copy-csv-format-header-skip
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin WITH (FORMAT 'csv', HEADER true)"
                          (str "id,name,email,active\n"
                               "1,alice,a@x,t\n"
                               "2,bob,b@x,f\n"))]
      (is (= 2 n) "Header row must not be counted in COPY <n>")
      (is (= 2 (count (query-rows c "SELECT id FROM users")))))))

(deftest copy-csv-format-null-marker
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    ;; Custom NULL — only unquoted NIL becomes null
    (let [n (copy-in-text c "COPY users (id, name, email, active) FROM stdin WITH (FORMAT 'csv', NULL 'NIL')"
                          (str "1,alice,NIL,t\n"
                               "2,\"NIL\",b@x,f\n"))]
      (is (= 2 n))
      (let [rows (query-rows c "SELECT id, name, email FROM users ORDER BY id")]
        ;; Row 1: email = NULL (unquoted NIL matches null marker)
        (is (or (nil? (nth (first rows) 2)) (= "" (nth (first rows) 2))))
        ;; Row 2: name = "NIL" (quoted, so literal string)
        (is (= "NIL" (nth (second rows) 1)))))))

;; ============================================================================
;; Large fixture / batching
;; ============================================================================

(deftest copy-large-fixture
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [n-rows 2500
          body (apply str
                      (for [i (range n-rows)]
                        (format "%d\tname-%d\temail%d@x\tt\n" i i i)))
          n (copy-in-text c "COPY users (id, name, email, active) FROM stdin" body)]
      (is (= n-rows n) "All rows reported")
      (is (= n-rows (count (query-rows c "SELECT id FROM users")))))))

;; ============================================================================
;; Error paths
;; ============================================================================

(deftest copy-rejects-short-and-wide-rows
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY users(id,name) FROM STDIN" "1\n")))
    (is (thrown? java.sql.SQLException
                 (copy-in-text c "COPY users(id,name) FROM STDIN" "1\ta\textra\n")))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM users")))))

(deftest copy-unknown-column-fails-before-copy-mode
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [^java.sql.SQLException e (try
                                     (copy-in-text c "COPY users (missing) FROM stdin" "value\n")
                                     nil
                                     (catch java.sql.SQLException e e))]
      (is (instance? java.sql.SQLException e))
      (is (= "42703" (.getSQLState ^java.sql.SQLException e)))
      (is (re-find #"column.*missing.*does not exist" (.getMessage e))))))

(deftest copy-binary-rejected-cleanly
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (thrown-with-msg? java.sql.SQLException #"BINARY"
                          (with-open [stmt (.createStatement c)]
                            (.execute stmt "COPY users FROM stdin WITH BINARY"))))))

;; ============================================================================
;; Server-side files
;; ============================================================================
;;
;; `COPY ... FROM 'file'` shares everything after the bytes with STDIN,
;; so what is worth testing here is the part that differs: where the
;; bytes come from, and what a path the server cannot read reports.
;; PostgreSQL reports the latter through `errcode_for_file_access`, so
;; the SQLSTATE names the file problem rather than COPY.

(defn- temp-data-file
  ^java.io.File [^String suffix ^String body]
  (doto (java.io.File/createTempFile "pgdh-copy" suffix)
    (.deleteOnExit)
    (->> (#(java.nio.file.Files/write (.toPath ^java.io.File %)
                                      (.getBytes body "UTF-8")
                                      ^"[Ljava.nio.file.OpenOption;" (into-array java.nio.file.OpenOption []))))))

(defn- exec! [^Connection c ^String sql]
  (with-open [st (.createStatement c)]
    (.executeUpdate st sql)))

(deftest copy-from-server-side-file
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [f (temp-data-file ".txt" "1\tada\ta@x\tt\n2\tgrace\tg@x\tf\n")]
      (is (= 2 (exec! c (str "COPY users FROM '" (.getAbsolutePath f) "'"))))
      (is (= [[1 "ada" "a@x" true] [2 "grace" "g@x" false]]
             (query-rows c "SELECT id,name,email,active FROM users ORDER BY id"))))))

(deftest copy-from-server-side-csv-file
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [f (temp-data-file ".csv" "id,name,email,active\n3,\"van, damme\",v@x,t\n")]
      (is (= 1 (exec! c (str "COPY users FROM '" (.getAbsolutePath f)
                             "' WITH (FORMAT csv, HEADER true)"))))
      (is (= [[3 "van, damme" "v@x" true]]
             (query-rows c "SELECT id,name,email,active FROM users"))))))

(deftest copy-from-file-reports-the-file-problem-not-copy
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [missing (str (System/getProperty "java.io.tmpdir")
                       "/pgdh-copy-does-not-exist-" (java.util.UUID/randomUUID))]
      ;; 58P01 undefined_file, as `errcode_for_file_access` maps ENOENT.
      (is (= "58P01" (try (exec! c (str "COPY users FROM '" missing "'"))
                          nil
                          (catch java.sql.SQLException e (.getSQLState e)))))
      ;; PostgreSQL opens before it stats, so a directory is its own
      ;; error: 42809 wrong_object_type.
      (is (= "42809" (try (exec! c (str "COPY users FROM '"
                                        (System/getProperty "java.io.tmpdir") "'"))
                          nil
                          (catch java.sql.SQLException e (.getSQLState e))))))))

(deftest copy-from-file-leaves-no-half-open-copy-behind
  ;; The path is checked BEFORE the COPY-IN session is installed. When it
  ;; was checked after, a bad path left `:copy-state` set and the next
  ;; statement on the connection was swallowed as COPY data.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (thrown? java.sql.SQLException
                 (exec! c "COPY users FROM '/nonexistent/pgdh/copy.txt'")))
    (is (= 1 (copy-in-text c "COPY users FROM STDIN" "5\tzoe\tz@x\tt\n")))
    (is (= [[5 "zoe"]] (query-rows c "SELECT id,name FROM users")))))

(deftest program-reports-the-feature-it-lacks
  ;; The parse is structural, so an unsupported target says which target
  ;; it is rather than failing as a syntax error -- and says it for
  ;; either direction.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (doseq [[sql expect] [["COPY users FROM PROGRAM 'cat /etc/hostname'"
                           #"COPY \.\.\. FROM PROGRAM is not supported"]
                          ["COPY users TO PROGRAM 'cat'"
                           #"COPY \.\.\. TO PROGRAM is not supported"]]]
      (is (re-find expect
                   (try (exec! c sql) ""
                        (catch java.sql.SQLException e (.getMessage e))))
          sql))))

;; ============================================================================
;; COPY ... TO
;; ============================================================================
;;
;; COPY TO is not a sub-protocol the way COPY FROM STDIN is -- the
;; server does all the talking -- so what these cover is that the wire
;; exchange is well-formed and that the bytes are the ones PostgreSQL
;; writes. The field-level encoding has its own unit coverage in
;; `pg-copy-out-format-test`, checked against a real PostgreSQL 17.

(defn- copy-out-text
  "Drive a `COPY ... TO STDOUT` and return what the server sent."
  [^Connection c ^String sql]
  (let [buf (java.io.ByteArrayOutputStream.)]
    (.copyOut (CopyManager. (.unwrap c PGConnection)) sql buf)
    (.toString buf "UTF-8")))

(deftest copy-to-stdout-round-trips-through-the-wire
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= 2 (copy-in-text c "COPY users FROM STDIN"
                           "1\tada\ta@x\tt\n2\tgrace\t\\N\tf\n")))
    (is (= "1\tada\ta@x\tt\n2\tgrace\t\\N\tf\n"
           (copy-out-text c "COPY users TO STDOUT")))
    (is (= "1,ada,a@x,t\n2,grace,,f\n"
           (copy-out-text c "COPY users TO STDOUT WITH (FORMAT csv)")))
    (is (= "id,name\n1,ada\n2,grace\n"
           (copy-out-text c (str "COPY users (id,name) TO STDOUT "
                                 "WITH (FORMAT csv, HEADER true)"))))))

(deftest copy-query-to-stdout
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= 2 (copy-in-text c "COPY users FROM STDIN"
                           "1\tada\ta@x\tt\n2\tgrace\tg@x\tf\n")))
    ;; The query text reaches the real parser verbatim -- including the
    ;; parentheses inside it, which is why the split is made on
    ;; characters rather than on this namespace's tokens.
    (is (= "2\n1\n"
           (copy-out-text c (str "COPY (SELECT id FROM users "
                                 "WHERE (id + 0) > 0 ORDER BY id DESC) "
                                 "TO STDOUT"))))))

(deftest legacy-force-quote-applies-to-query-copy
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= 2 (copy-in-text c "COPY users FROM STDIN"
                           "1\tada\ta@x\tt\n2\tgrace\t\\N\tf\n")))
    (is (= "name,email\n\"ada\",a@x\n\"grace\",\n"
           (copy-out-text c (str "COPY (SELECT name,email FROM users ORDER BY id) "
                                 "TO STDOUT CSV HEADER FORCE QUOTE name"))))))

(defn- copy-error-state [^Connection c sql]
  (try (copy-out-text c sql) nil
       (catch java.sql.SQLException e (.getSQLState e))))

(deftest copy-query-validates-before-effects
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (exec! c "INSERT INTO users(id,name) VALUES (1,'original')")
    (exec! c "CREATE SEQUENCE copy_guard_seq")
    (doseq [query ["SELECT nextval('copy_guard_seq') INTO TEMP copy_guard_created FROM users"
                   "(SELECT id INTO copy_guard_created FROM users)"
                   "WITH src AS (SELECT id FROM users) SELECT id INTO copy_guard_created FROM src"]]
      (is (= "0A000" (copy-error-state c (str "COPY (" query ") TO STDOUT")))))
    (is (= [[false]] (query-rows c "SELECT is_called FROM copy_guard_seq")))
    (is (= "42P01" (try (query-rows c "SELECT * FROM copy_guard_created") nil
                        (catch java.sql.SQLException e (.getSQLState e)))))
    (doseq [query ["INSERT INTO users(id,name) VALUES (9,'new')"
                   "UPDATE users SET name='changed' WHERE id=1"
                   "DELETE FROM users WHERE id=1"]]
      (is (= "0A000" (copy-error-state c (str "COPY (" query ") TO STDOUT")))))
    ;; The wire statement splitter rejects this shape before COPY parsing.
    (is (= "0A000" (copy-error-state
                    c "COPY (SELECT id FROM users; DELETE FROM users) TO STDOUT")))
    (is (= [[1 "original"]] (query-rows c "SELECT id,name FROM users")))
    (testing "DML RETURNING still executes exactly once"
      (is (= "2\n" (copy-out-text
                    c "COPY (INSERT INTO users(id,name) VALUES (2,'second') RETURNING id) TO STDOUT")))
      (is (= [[1 "original"] [2 "second"]]
             (query-rows c "SELECT id,name FROM users ORDER BY id"))))))

(deftest copy-query-validation-precedes-file-effects
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (let [file (java.io.File/createTempFile "pgdh-copy-query-guard-" ".txt")]
      (try
        (spit file "unchanged")
        (is (= "0A000" (try
                         (exec! c (str "COPY (SELECT 1 INTO copy_file_created) TO '"
                                       (.getAbsolutePath file) "'"))
                         nil
                         (catch java.sql.SQLException e (.getSQLState e)))))
        (is (= "unchanged" (slurp file)))
        (finally (.delete file))))
    (is (= "42602" (try
                     (exec! c (str "COPY (INSERT INTO users(id,name) VALUES (9,'new') "
                                   "RETURNING id) TO 'pgdh-relative-guard.txt'"))
                     nil
                     (catch java.sql.SQLException e (.getSQLState e)))))
    (is (= [[0]] (query-rows c "SELECT count(*) FROM users")))))

(deftest copy-relation-form-refuses-views
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (exec! c "INSERT INTO users(id,name) VALUES (1,'source')")
    (exec! c "CREATE VIEW copy_guard_view AS SELECT id FROM users")
    (is (= "42809" (copy-error-state c "COPY copy_guard_view TO STDOUT")))
    (is (= "1\n" (copy-out-text c "COPY (SELECT * FROM copy_guard_view) TO STDOUT")))
    (testing "an owning temporary table shadows the view"
      (exec! c "CREATE TEMP TABLE copy_guard_view(id int)")
      (exec! c "INSERT INTO copy_guard_view VALUES (7)")
      (is (= "7\n" (copy-out-text c "COPY copy_guard_view TO STDOUT")))
      (is (= "42809" (copy-error-state c "COPY public.copy_guard_view TO STDOUT"))))
    (exec! c "CREATE TEMP TABLE users(id int)")
    (exec! c "INSERT INTO users VALUES (7)")
    (is (= "1\tsource\t\\N\t\\N\n" (copy-out-text c "COPY public.users TO STDOUT")))
    (is (= 1 (copy-in-text c "COPY public.users(id,name) FROM STDIN" "2\tpermanent\n")))
    (is (= 1 (copy-in-text c "COPY pg_temp.users(id) FROM STDIN" "8\n")))
    (is (= [[1] [2]] (query-rows c "SELECT id FROM public.users ORDER BY id")))
    (is (= [[7] [8]] (query-rows c "SELECT id FROM pg_temp.users ORDER BY id")))
    (exec! c "TRUNCATE public.users")
    (is (= [[0]] (query-rows c "SELECT count(*) FROM public.users")))
    (is (= [[7] [8]] (query-rows c "SELECT id FROM users ORDER BY id")))))

(deftest copy-to-file-and-back
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= 2 (copy-in-text c "COPY users FROM STDIN"
                           "1\tada\ta@x\tt\n2\tgrace\tg@x\tf\n")))
    (let [out (java.io.File/createTempFile "pgdh-copy-out" ".csv")]
      (.deleteOnExit out)
      (is (= 2 (exec! c (str "COPY users TO '" (.getAbsolutePath out)
                             "' WITH (FORMAT csv)"))))
      (exec! c "DELETE FROM users")
      (is (= 2 (exec! c (str "COPY users FROM '" (.getAbsolutePath out)
                             "' WITH (FORMAT csv)"))))
      (is (= [[1 "ada" "a@x" true] [2 "grace" "g@x" false]]
             (query-rows c "SELECT id,name,email,active FROM users ORDER BY id"))))))

(deftest copy-to-file-refuses-a-relative-path
  ;; PostgreSQL resolves a relative path for COPY FROM and lets the open
  ;; fail, but rejects one outright for COPY TO: writing somewhere
  ;; surprising is worse than failing to read from one.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= "42602" (try (exec! c "COPY users TO 'somewhere.csv'") nil
                        (catch java.sql.SQLException e (.getSQLState e)))))))

(deftest copy-to-is-a-read-not-a-write
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= 1 (copy-in-text c "COPY users FROM STDIN" "1\tada\ta@x\tt\n")))
    (exec! c "SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY")
    (try
      (is (= "1\tada\ta@x\tt\n" (copy-out-text c "COPY users TO STDOUT")))
      (finally
        (exec! c "SET SESSION CHARACTERISTICS AS TRANSACTION READ WRITE")))))

;; ============================================================================
;; What review found in COPY: the CSV end-of-data marker, generated
;; columns in COPY TO, and the whole of ProcessCopyOptions.
;; Expectations are a PostgreSQL 17.7 oracle's.
;; ============================================================================

(defn- state-of [^Connection c ^String sql]
  (try (exec! c sql) nil (catch java.sql.SQLException e (.getSQLState e))))

(defn- message-of [^Connection c ^String sql]
  (try (exec! c sql) nil (catch java.sql.SQLException e (.getMessage e))))

(deftest csv-recognises-the-end-of-data-marker
  ;; The CSV decoder documented `\.` as "not recognised inside CSV
  ;; streams". `copyfromparse.c:1383` recognises it as the FIRST
  ;; character of a line in CSV mode too -- and psql forwards its own
  ;; terminator to the server like any other line, so every CSV
  ;; `COPY … FROM STDIN` block either gained a junk row or failed
  ;; outright with `missing data for column`.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (exec! c "CREATE TABLE cs1 (a text)")
    (copy-in-text c "COPY cs1 FROM stdin WITH (FORMAT csv)" "z\ny\n\\.\n")
    (is (= [["z"] ["y"]] (query-rows c "SELECT a FROM cs1 ORDER BY a DESC")))
    (testing "and with more than one column, where it used to be a hard failure"
      (exec! c "CREATE TABLE cs2 (a text, b text)")
      (copy-in-text c "COPY cs2 FROM stdin WITH (FORMAT csv)" "p,q\nr,s\n\\.\n")
      (is (= [["p" "q"] ["r" "s"]] (query-rows c "SELECT a,b FROM cs2 ORDER BY a"))))
    (testing "but only as the first character of a line, and only with an
              end of line after it -- `\\.x` is data, and so is a quoted one"
      (exec! c "CREATE TABLE cs3 (a text)")
      (copy-in-text c "COPY cs3 FROM stdin WITH (FORMAT csv)" "\"\\.\"\n\\.x\n\\.\n")
      (is (= [["\\."] ["\\.x"]] (query-rows c "SELECT a FROM cs3 ORDER BY a"))))))

(deftest copy-to-omits-generated-columns
  ;; `CopyGetAttnums` excludes a generated column from the IMPLICIT
  ;; list for COPY TO as well as COPY FROM -- which is what makes
  ;; `COPY t TO` output readable by `COPY t FROM`. We emitted it, so
  ;; our own output could not be reloaded.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (exec! c (str "CREATE TABLE cg (id int PRIMARY KEY, nm text, "
                  "gen int GENERATED ALWAYS AS (id*2) STORED)"))
    (exec! c "INSERT INTO cg VALUES (1,'a'),(2,'b')")
    (is (= "1\ta\n2\tb\n" (copy-out-text c "COPY cg TO stdout")))
    (is (= "id,nm\n1,a\n2,b\n" (copy-out-text c "COPY cg TO stdout (FORMAT csv, HEADER)")))
    (testing "naming one explicitly is 42P10, as it already was for COPY FROM"
      (is (= "42P10" (state-of c "COPY cg (gen) TO stdout"))))
    (testing "but COPY (SELECT * …) TO is a query, and includes it"
      (is (= "1\ta\t2\n2\tb\t4\n" (copy-out-text c "COPY (SELECT * FROM cg) TO stdout"))))))

(deftest copy-validates-its-options-before-entering-copy-mode
  ;; None of `ProcessCopyOptions`' cross-option checks existed. On a
  ;; COPY FROM that cost twice: the statement was accepted, the
  ;; connection entered COPY mode, and the SQL that followed was eaten
  ;; as row data -- the hazard `start-copy-in!`'s own comment warns of.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (exec! c "CREATE TABLE co (a int, b text)")
    (doseq [[sql msg]
            [["COPY co TO stdout (FORMAT text, FORCE_QUOTE (a))"
              "COPY FORCE_QUOTE requires CSV mode"]
             ["COPY co TO stdout (FORMAT csv, FORCE_NOT_NULL (b))"
              "COPY FORCE_NOT_NULL cannot be used with COPY TO"]
             ["COPY co TO stdout (FORMAT csv, FORCE_NULL (b))"
              "COPY FORCE_NULL cannot be used with COPY TO"]
             ["COPY co TO stdout (FORMAT text, QUOTE '\"')"
              "COPY QUOTE requires CSV mode"]
             ["COPY co TO stdout (FORMAT text, ESCAPE '\\')"
              "COPY ESCAPE requires CSV mode"]
             ["COPY co TO stdout (FORMAT text, DELIMITER 'a')"
              "COPY delimiter cannot be \"a\""]
             ["COPY co TO stdout (DELIMITER '.')"
              "COPY delimiter cannot be \".\""]
             ["COPY co TO stdout (FORMAT csv, DELIMITER ',', QUOTE ',')"
              "COPY delimiter and quote must be different"]
             ["COPY co TO stdout (FORMAT csv, QUOTE 'ab')"
              "COPY quote must be a single one-byte character"]
             ["COPY co TO stdout (FORMAT csv, ESCAPE 'ab')"
              "COPY escape must be a single one-byte character"]
             ["COPY co TO stdout (FORMAT csv, NULL ',')"
              "COPY delimiter character must not appear in the NULL specification"]
             ["COPY co TO stdout (FORMAT csv, NULL '\"')"
              "CSV quote character must not appear in the NULL specification"]
             ["COPY co TO stdout (FREEZE)"
              "COPY FREEZE cannot be used with COPY TO"]
             ["COPY co TO stdout (DEFAULT '\\D')"
              "COPY DEFAULT cannot be used with COPY TO"]
             ["COPY co TO stdout (ON_ERROR ignore)"
              "COPY ON_ERROR cannot be used with COPY TO"]
             ["COPY co TO stdout (FORMAT csv, HEADER match)"
              "cannot use \"match\" with HEADER in COPY TO"]
             ["COPY co TO stdout (DELIMITER '||')"
              "COPY delimiter must be a single one-byte character"]
             ["COPY co TO stdout (FORMAT bogus)"
              "COPY format \"bogus\" not recognized"]]]
      (is (= (str "ERROR: " msg) (message-of c sql)) sql))))

(deftest a-refused-copy-from-does-not-swallow-the-next-statement
  ;; The reason the checks have to run before COPY mode is entered.
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (exec! c "CREATE TABLE cw (a int, b text)")
    (is (= "0A000" (state-of c "COPY cw FROM stdin WITH (FORMAT csv, FORCE_QUOTE (a))")))
    (is (= [["survived"]] (query-rows c "SELECT 'survived'")))
    (is (= "0A000" (state-of c "COPY cw FROM stdin WITH (FORMAT text, FORCE_NOT_NULL (b))")))
    (is (= [["survived"]] (query-rows c "SELECT 'survived'")))
    (is (= "42601" (state-of c "COPY cw FROM stdin WITH (FORMAT bogus)")))
    (is (= [["survived"]] (query-rows c "SELECT 'survived'")))))

(deftest copy-into-a-native-table-keeps-existing-row-membership
  (d/transact *conn* [{:db/ident :native_copy/id :db/valueType :db.type/long
                       :db/cardinality :db.cardinality/one}
                      {:db/ident :native_copy/note :db/valueType :db.type/string
                       :db/cardinality :db.cardinality/one}])
  (d/transact *conn* [{:native_copy/id 1}])
  (with-open [c (DriverManager/getConnection (jdbc-url *port*))]
    (is (= 1 (copy-in-text c "COPY native_copy (id, note) FROM STDIN" "2\tloaded\n")))
    (is (= [[1 nil] [2 "loaded"]]
           (query-rows c "SELECT id, note FROM native_copy ORDER BY id")))))
