(ns datahike.test.pg-sql-cte-test
  "WITH / WITH RECURSIVE end-to-end through the pgwire server.

   - Plain non-recursive CTE on every DML path (SELECT/UPDATE/DELETE/INSERT)
     is materialised at parse-sql time and the outer statement sees the
     CTE rows as a virtual `:<cte>/<col>` table.

   - WITH RECURSIVE in SELECT goes through `translate-recursive-cte` →
     `materialize-recursive-cte!`, which runs the lowered Datalog rule
     against the speculative db and persists the fixed-point rows as
     virtual attrs the outer SELECT then reads.

   - Data-modifying CTE bodies (`WITH x AS (INSERT … RETURNING …)`) are
     skipped at parse time rather than crashing on JSqlParser's
     ParenthesedInsert → ParenthesedSelect cast.

   The recursive path needs the datahike query planner enabled. We
   bind `*disable-planner* false` inside `materialize-recursive-cte!`
   itself (and `server.execute` also binds it at the handler entry),
   so the deftests don't have to set the env var."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [datahike.pg.server :as pg]
            [datahike.pg.sql :as sql]
            [datahike.pg.sql.stmt :as stmt])
  (:import [datahike.pg PgWireServer$QueryResult]
           [java.sql Connection DriverManager PreparedStatement SQLException]
           [org.postgresql PGStatement]))

(def ^:dynamic *conn* nil)
(def ^:dynamic *port* nil)

(defn cte-fixture [f]
  (pg/reset-lock-registry!)
  (Class/forName "org.postgresql.Driver")
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write
             :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      ;; Seed through SQL DDL/DML — the representative path: tables created
      ;; via SQL carry the row-marker attribute UPDATE/DELETE row matching
      ;; anchors on. (Seeding via d/transact leaves the marker out, and the
      ;; query engine now — correctly — rejects the resulting anchorless
      ;; get-else-only row-match queries; see #923-era strictness.)
      (let [h (pg/make-query-handler conn)]
        (doseq [sql ["CREATE TABLE emp (id INTEGER PRIMARY KEY, name TEXT, dept TEXT, salary DOUBLE PRECISION)"
                     "CREATE TABLE node (id INTEGER PRIMARY KEY, parent INTEGER, name TEXT)"
                     "INSERT INTO emp (id, name, dept, salary) VALUES (1, 'Alice', 'Eng', 90000.0), (2, 'Bob', 'Eng', 85000.0), (3, 'Carol', 'Sales', 70000.0), (4, 'Dave', 'Sales', 75000.0), (5, 'Eve', 'Eng', 95000.0)"
                     ;; Small tree: root(1) -> a(2),b(3); a -> a1(4),a2(5)
                     "INSERT INTO node (id, parent, name) VALUES (1, 0, 'root'), (2, 1, 'a'), (3, 1, 'b'), (4, 2, 'a1'), (5, 2, 'a2')"]]
          (let [r (.execute h sql)]
            (when (.-error r)
              (throw (ex-info "fixture seed failed" {:sql sql :err (.-error r)}))))))
      (let [{:keys [^datahike.pg.PgWireServer server]} (pg/start-server {"cte" conn} {:port 0})]
        (try
          (binding [*conn* conn *port* (.getPort server)]
            (f))
          (finally
            (.stop server)
            (d/release conn)
            (d/delete-database cfg)))))))

(use-fixtures :each cte-fixture)

(defn- jdbc ^Connection []
  (DriverManager/getConnection
   (str "jdbc:postgresql://127.0.0.1:" *port*
        "/cte?user=x&password=x&sslmode=disable&binaryTransfer=false")))

(defn- named-jdbc ^Connection []
  (DriverManager/getConnection
   (str "jdbc:postgresql://127.0.0.1:" *port*
        "/cte?user=x&password=x&sslmode=disable&binaryTransfer=false"
        "&preferQueryMode=extended&prepareThreshold=1")))

(defn- rows
  "Run a SELECT and collect each row as a vector of column values
   read positionally as strings (`getString`). String form keeps the
   golden-value assertions stable across JDBC type plumbing."
  [^Connection c sql]
  (with-open [st (.createStatement c)
              rs (.executeQuery st sql)]
    (let [n (.. rs getMetaData getColumnCount)]
      (loop [acc []]
        (if (.next rs)
          (recur (conj acc (mapv #(.getString rs ^long %) (range 1 (inc n)))))
          acc)))))

(defn- update-count ^long [^Connection c sql]
  (with-open [st (.createStatement c)]
    (.executeUpdate st sql)))

(defn- prepared-rows [^PreparedStatement statement]
  (with-open [rs (.executeQuery statement)]
    (let [n (.. rs getMetaData getColumnCount)]
      (loop [acc []]
        (if (.next rs)
          (recur (conj acc (mapv #(.getString rs ^long %) (range 1 (inc n)))))
          acc)))))

(defn- named-statement ^PreparedStatement [^Connection c sql]
  (let [statement (.prepareStatement c sql)]
    (.setPrepareThreshold ^PGStatement statement 1)
    statement))

(defn- result-rows [^PgWireServer$QueryResult result]
  (mapv vec (seq (.rows result))))

(deftest parse-and-describe-do-not-run-materialized-nextval
  (let [handler (pg/make-query-handler *conn*)]
    (.execute handler "CREATE SEQUENCE materialization_effect_seq START 10")
    (let [parsed (.parse handler
                         (str "WITH q AS (SELECT nextval('materialization_effect_seq') AS v) "
                              "SELECT v FROM q")
                         (int-array 0))
          description (.describeResult handler parsed)]
      ;; Describe may derive metadata from the parsed shape, but neither
      ;; protocol phase owns an execution or a sequence side effect.
      (is (not= :error (:type parsed)))
      (is (some? description))
      (is (= ["v"] (vec (.columnNames description))))
      (is (= [["10" "f"]]
             (result-rows
              (.execute handler
                        "SELECT last_value, is_called FROM materialization_effect_seq")))))))

(deftest prepared-create-table-as-refreshes-its-derived-source
  (let [handler (pg/make-query-handler *conn*)]
    (.execute handler "CREATE TABLE materialization_ctas_source (v integer)")
    (.execute handler "INSERT INTO materialization_ctas_source VALUES (1)")
    (let [parsed (.parse handler
                         (str "CREATE TABLE materialization_ctas_target AS "
                              "SELECT v FROM "
                              "(SELECT v FROM materialization_ctas_source) q "
                              "ORDER BY v")
                         (int-array 0))]
      (.execute handler "INSERT INTO materialization_ctas_source VALUES (2)")
      (.executePrepared handler parsed (object-array [nil]))
      (is (= [["1"] ["2"]]
             (result-rows
              (.execute handler
                        "SELECT v FROM materialization_ctas_target ORDER BY v")))))))

(deftest named-prepared-materializations-read-each-execution-snapshot
  (with-open [c (named-jdbc)
              cte (named-statement
                   c "WITH q AS (SELECT id FROM emp) SELECT id FROM q ORDER BY id")
              derived (named-statement
                       c "SELECT id FROM (SELECT id FROM emp) q ORDER BY id")
              derived-set (named-statement
                           c "SELECT id FROM
                                (SELECT id FROM emp UNION SELECT id FROM emp) q
                              ORDER BY id")]
    ;; Execute twice before mutating so this remains a named-server-plan test
    ;; even if a driver changes exactly when threshold 1 is promoted.
    (doseq [statement [cte derived derived-set]]
      (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
             (prepared-rows statement)))
      (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
             (prepared-rows statement))))
    (is (= 1 (update-count c "INSERT INTO emp VALUES (6, 'Fox', 'Eng', 81000)")))
    (doseq [statement [cte derived derived-set]]
      (is (= [["1"] ["2"] ["3"] ["4"] ["5"] ["6"]]
             (prepared-rows statement))))))

(deftest simple-set-operation-does-not-cache-derived-rows
  (with-open [c (jdbc)]
    (let [sql "SELECT id FROM (SELECT id FROM emp) q UNION ALL SELECT 0 ORDER BY 1"]
      (is (= [["0"] ["1"] ["2"] ["3"] ["4"] ["5"]] (rows c sql)))
      (is (= 1 (update-count c "INSERT INTO emp VALUES (6, 'Fox', 'Eng', 81000)")))
      (is (= [["0"] ["1"] ["2"] ["3"] ["4"] ["5"] ["6"]]
             (rows c sql))))))

(deftest sql-prepare-materialization-reads-each-execution-snapshot
  (with-open [c (jdbc)]
    (update-count c (str "PREPARE materialized_sql AS "
                         "WITH q AS (SELECT id FROM emp) "
                         "SELECT id FROM q ORDER BY id"))
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
           (rows c "EXECUTE materialized_sql")))
    (is (= 1 (update-count c "INSERT INTO emp VALUES (6, 'Fox', 'Eng', 81000)")))
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"] ["6"]]
           (rows c "EXECUTE materialized_sql")))
    (update-count c "DEALLOCATE materialized_sql")))

(deftest prepared-derived-insert-materializes-once-per-execution
  (with-open [c (named-jdbc)]
    (update-count c "CREATE TABLE materialized_sink (id serial PRIMARY KEY, label text)")
    (with-open [statement
                (named-statement
                 c "INSERT INTO materialized_sink (label)
                      SELECT name FROM (SELECT id, name FROM emp WHERE id = ?) q")]
      (.setInt statement 1 1)
      (is (= 1 (.executeUpdate statement)))
      (.setInt statement 1 2)
      (is (= 1 (.executeUpdate statement)))
      (is (= [["1" "Alice"] ["2" "Bob"]]
             (rows c "SELECT id, label FROM materialized_sink ORDER BY id"))))))

(deftest named-prepared-materialization-sees-speculative-and-savepoint-state
  (with-open [c (named-jdbc)
              statement (named-statement
                         c "WITH q AS (SELECT id FROM emp) SELECT id FROM q ORDER BY id")]
    (.setAutoCommit c false)
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
           (prepared-rows statement)))
    (is (= 1 (update-count c "INSERT INTO emp VALUES (6, 'Fox', 'Eng', 81000)")))
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"] ["6"]]
           (prepared-rows statement)))
    (let [savepoint (.setSavepoint c "before_seven")]
      (is (= 1 (update-count c "INSERT INTO emp VALUES (7, 'Gus', 'Eng', 80000)")))
      (is (= [["1"] ["2"] ["3"] ["4"] ["5"] ["6"] ["7"]]
             (prepared-rows statement)))
      (.rollback c savepoint)
      (is (= [["1"] ["2"] ["3"] ["4"] ["5"] ["6"]]
             (prepared-rows statement))))
    (.rollback c)))

(deftest parameterized-materialization-refreshes-on-catalog-revalidation
  (with-open [c (named-jdbc)
              statement
              (named-statement
               c "SELECT id FROM (SELECT id FROM emp WHERE id >= ?) q ORDER BY id")]
    (.setInt statement 1 3)
    (is (= [["3"] ["4"] ["5"]] (prepared-rows statement)))
    (is (= [["3"] ["4"] ["5"]] (prepared-rows statement)))
    (update-count c "ALTER TABLE emp ADD COLUMN note text")
    (is (= 1 (update-count c "INSERT INTO emp (id, name, dept, salary)
                              VALUES (6, 'Fox', 'Eng', 81000)")))
    ;; Catalog and row refresh share one bound reparse; the `$1` must not
    ;; fall back to its Parse-time sentinel during DDL revalidation.
    (is (= [["3"] ["4"] ["5"] ["6"]]
           (prepared-rows statement)))))

(deftest named-prepared-temp-materialization-is-session-local-and-fresh
  (with-open [c (named-jdbc)]
    (update-count c "CREATE TEMP TABLE temp_materialized (v integer)")
    (is (= 1 (update-count c "INSERT INTO temp_materialized VALUES (1)")))
    (with-open [statement
                (named-statement
                 c "WITH q AS
                        (SELECT v FROM
                           (SELECT v FROM temp_materialized WHERE v >= ?) nested_temp)
                      SELECT v FROM q ORDER BY v")]
      (.setInt statement 1 1)
      (is (= [["1"]] (prepared-rows statement)))
      (is (= [["1"]] (prepared-rows statement)))
      (is (= 1 (update-count c "INSERT INTO temp_materialized VALUES (2)")))
      (is (= [["1"] ["2"]] (prepared-rows statement))))))

(deftest cursor-materialization-keeps-the-declare-snapshot
  (with-open [reader (jdbc) writer (jdbc)]
    (.setAutoCommit reader false)
    (update-count reader
                  "DECLARE materialized_cursor CURSOR FOR
                     WITH q AS (SELECT id FROM emp)
                     SELECT id FROM q ORDER BY id")
    (is (= 1 (update-count writer "INSERT INTO emp VALUES (6, 'Fox', 'Eng', 81000)")))
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
           (rows reader "FETCH ALL FROM materialized_cursor")))
    (.commit reader)
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"] ["6"]]
           (rows reader "WITH q AS (SELECT id FROM emp) SELECT id FROM q ORDER BY id")))))

(deftest create-table-as-select-materializes-schema-and-rows
  (with-open [c (jdbc)]
    ;; CTAS is tagged with the row count it stored -- `SELECT 3`, as the
    ;; SELECT that produced the rows would have been. This used to assert
    ;; zero, which recorded the bug rather than PostgreSQL's answer.
    (is (= 3 (update-count
              c "CREATE TABLE eng_copy AS
                     SELECT id, name FROM emp WHERE dept = 'Eng'")))
    (is (= [["1" "Alice"] ["2" "Bob"] ["5" "Eve"]]
           (rows c "SELECT id, name FROM eng_copy ORDER BY id")))
    (is (= [["integer" "text"]]
           (rows c "SELECT pg_typeof(id), pg_typeof(name) FROM eng_copy LIMIT 1")))))

(deftest create-table-as-aggregate-result
  (with-open [c (jdbc)]
    ;; Two groups stored, so `SELECT 2` -- the rows the CTAS wrote, not
    ;; the rows its SELECT read.
    (is (= 2 (update-count
              c "CREATE TABLE dept_counts AS
                     SELECT dept, count(*) AS n FROM emp GROUP BY dept")))
    (is (= [["Eng" "3"] ["Sales" "2"]]
           (rows c "SELECT dept, n FROM dept_counts ORDER BY dept")))))

;; ---------------------------------------------------------------------------
;; Plain (non-recursive) CTE lifted to every DML path
;; ---------------------------------------------------------------------------

(deftest with-on-select-still-works
  ;; Regression for the existing PlainSelect path — the WITH lift refactor
  ;; must not change behaviour here.
  (with-open [c (jdbc)]
    (is (= [["Eve"   "95000"]
            ["Alice" "90000"]
            ["Bob"   "85000"]]
           (rows c "WITH eng AS (SELECT name, salary FROM emp WHERE dept = 'Eng')
                    SELECT name, salary FROM eng ORDER BY salary DESC")))))

(deftest explain-is-a-non-executing-api-boundary
  (with-open [c (jdbc)
              st (.createStatement c)]
    (.execute st "BEGIN")
    (with-open [rs (.executeQuery st "EXPLAIN (VERBOSE, COSTS OFF) SELECT * FROM emp")]
      (is (= "QUERY PLAN" (.. rs getMetaData (getColumnLabel 1))))
      (is (.next rs))
      (is (re-find #"^Datahike Query " (.getString rs 1))))
    ;; A supported EXPLAIN must not poison the surrounding transaction.
    (is (= [["5"]] (rows c "SELECT count(*) FROM emp")))
    (.execute st "COMMIT")
    (let [e (is (thrown? SQLException
                         (rows c "EXPLAIN (ANALYZE TRUE) SELECT * FROM emp")))]
      (is (= "0A000" (.getSQLState ^SQLException e))))))

(deftest postgres-explain-costs-off-slice
  ;; PostgreSQL 17 src/test/regress/sql/explain.sql:64. Keep the literal-only
  ;; form from issue #93: JSqlParser rejects PostgreSQL's parenthesized EXPLAIN
  ;; options unless the compatibility prefix is stripped before AST parsing.
  (with-open [c (jdbc)
              st (.createStatement c)
              rs (.executeQuery st "EXPLAIN (COSTS OFF) SELECT 42")]
    (is (= "QUERY PLAN" (.. rs getMetaData (getColumnLabel 1))))
    (is (.next rs))
    (is (re-find #"^Datahike Query " (.getString rs 1)))
    (is (false? (.next rs)))))

(deftest values-cte-materializes-declared-columns
  ;; PostgreSQL's scalar regression tests use this shape heavily for
  ;; tables of bit patterns. Values is a Select body in JSqlParser, but it
  ;; is not a PlainSelect; force-casting it in materialize-set-op! leaked a
  ;; ClassCastException instead of producing the CTE rows.
  (with-open [c (jdbc)]
    (is (= [["1" "a"] ["2" "b"]]
           (rows c "WITH testdata(bits, label) AS
                      (VALUES (2, 'b'), (1, 'a'))
                    SELECT bits, label FROM testdata ORDER BY bits")))
    (is (= [["bit" "1"] ["bit" "2"]]
           (rows c "WITH testdata(bits) AS
                      (VALUES (x'00000001'), (x'00000002'))
                    SELECT pg_typeof(bits), bits::integer
                    FROM testdata ORDER BY bits")))))

(deftest with-on-delete-resolves-cte-in-where
  ;; Before the materialize-withs! lift, parse-sql only ran the WITH-list
  ;; fold inside the PlainSelect branch. WITH x AS (…) DELETE … WHERE
  ;; id IN (SELECT … FROM x) parsed but the WHERE subquery couldn't
  ;; resolve the CTE alias at execute time, surfacing as a "Cannot
  ;; resolve any more clauses" error. Now the CTE rides on :enriched-db
  ;; and build-delete-tx queries against it.
  (with-open [c (jdbc)]
    (is (= 2
           (update-count
            c "WITH src AS (SELECT id FROM emp WHERE dept = 'Sales')
               DELETE FROM emp WHERE id IN (SELECT id FROM src)")))
    (is (= [["Alice"] ["Bob"] ["Eve"]]
           (rows c "SELECT name FROM emp ORDER BY name")))))

(deftest with-on-update-resolves-cte-in-where
  (with-open [c (jdbc)]
    (is (= 2
           (update-count
            c "WITH src AS (SELECT id FROM emp WHERE dept = 'Sales')
               UPDATE emp SET dept = 'Retail' WHERE id IN (SELECT id FROM src)")))
    (is (= [["Carol" "Retail"] ["Dave" "Retail"]]
           (rows c "SELECT name, dept FROM emp WHERE dept = 'Retail' ORDER BY name")))))

(deftest data-modifying-cte-rejected-as-unsupported
  ;; JSqlParser's WithItem.getSelect() unsafely casts to ParenthesedSelect,
  ;; so naively walking a WITH list with a DML body throws a CCE that
  ;; surfaces as XX000. Our materialize-withs! uses .getParenthesedStatement
  ;; instead.
  ;;
  ;; PostgreSQL RUNS a data-modifying CTE and feeds its RETURNING rows to
  ;; the outer query. We don't implement that. Skipping the item silently
  ;; left the CTE unmaterialised, so the outer SELECT returned zero rows
  ;; and looked like a legitimately empty result — the same class of
  ;; silent wrong answer as an unresolvable column. Say so instead.
  (with-open [c (jdbc)]
    (let [e (is (thrown? org.postgresql.util.PSQLException
                         (rows c "WITH i AS (INSERT INTO emp(id, name, dept, salary)
                                             VALUES (99, 'Z', 'Eng', 1.0) RETURNING id)
                                  SELECT id FROM i")))]
      (is (= "0A000" (.getSQLState ^org.postgresql.util.PSQLException e)))
      (is (re-find #"data-modifying" (.getMessage ^org.postgresql.util.PSQLException e))))
    ;; Side-effect rule: the INSERT inside the CTE must not have run.
    (is (empty? (rows c "SELECT id FROM emp WHERE id = 99")))

    ;; PostgreSQL permits the RECURSIVE keyword even when the CTE body is
    ;; data-modifying rather than recursive. JSqlParser still marks the item
    ;; recursive, so this must take the same explicit unsupported path before
    ;; recursive SELECT-shape validation touches WithItem.getSelect().
    (let [e (is (thrown? org.postgresql.util.PSQLException
                         (rows c "WITH RECURSIVE i AS (
                                    INSERT INTO emp(id, name, dept, salary)
                                    VALUES (100, 'Y', 'Eng', 2.0) RETURNING id
                                  ) SELECT id FROM i")))]
      (is (= "0A000" (.getSQLState ^org.postgresql.util.PSQLException e)))
      (is (re-find #"data-modifying" (.getMessage ^org.postgresql.util.PSQLException e))))
    (is (empty? (rows c "SELECT id FROM emp WHERE id = 100")))))

(deftest cte-names-are-not-writable-relations
  ;; PostgreSQL with.sql's `WITH with_test AS (...) INSERT INTO with_test`
  ;; resolves the INSERT target only among stored relations. A CTE can still
  ;; be the SELECT source, and a same-named physical table remains the target.
  (with-open [c (jdbc)]
    (let [e (is (thrown? SQLException
                         (update-count c "WITH phantom AS (SELECT 42)
                                          INSERT INTO phantom VALUES (1)")))]
      (is (= "42P01" (.getSQLState ^SQLException e))))
    (is (zero? (update-count c "CREATE TABLE shadowed (i INTEGER)")))
    (is (= 1 (update-count c "WITH shadowed AS (SELECT 42 AS i)
                               INSERT INTO shadowed SELECT * FROM shadowed")))
    (is (= [["42"]] (rows c "SELECT i FROM shadowed")))))

;; ---------------------------------------------------------------------------
;; WITH RECURSIVE in SELECT
;; ---------------------------------------------------------------------------

(deftest with-recursive-range
  ;; Anchor is a scanless `(SELECT 1)` — the case that requires the
  ;; planner's fixpoint executor (datahike PR #825) instead of the
  ;; legacy engine's recursive-rule path.
  (with-open [c (jdbc)]
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
           (rows c "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM t WHERE n < 5)
                    SELECT n FROM t ORDER BY n")))))

(deftest recursive-self-reference-through-comma-join
  ;; A comma-separated FROM item is an implicit CROSS JOIN and can carry the
  ;; recursive self-reference just like an explicit JOIN. asyncpg's type
  ;; introspection uses `FROM (...) ti, typeinfo_tree tt`; classifying that
  ;; CTE as non-recursive leaves the outer scan with a phantom relation.
  (with-open [c (jdbc)]
    (is (= [["1"] ["2"] ["3"]]
           (rows c "WITH RECURSIVE t(n) AS (
                      SELECT 1
                      UNION ALL
                      SELECT t.n + 1 FROM node seed, t
                      WHERE seed.id = 1 AND t.n < 3
                    ) SELECT n FROM t ORDER BY n")))))

(deftest correlated-case-keeps-outer-scope-inside-recursive-scalar
  ;; asyncpg's type introspection has this shape for domain basetypes.  It is
  ;; only exercised after a domain exists, which made the conformance failure
  ;; order-dependent: isolated array introspection stayed green.
  (with-open [c (jdbc)]
    (update-count c "CREATE TABLE type_outer (oid int, kind text)")
    (update-count c "INSERT INTO type_outer VALUES (7, 'd'), (8, 'b')")
    (is (= [["7"] [nil]]
           (rows c (str "SELECT CASE WHEN kind = 'd' THEN ("
                        "WITH RECURSIVE bases(oid, depth) AS ("
                        "SELECT t2.oid, 0 FROM type_outer t2 WHERE t2.oid = t.oid "
                        "UNION ALL "
                        "SELECT t2.oid, b.depth + 1 FROM type_outer t2, bases b "
                        "WHERE b.oid = t2.oid AND false) "
                        "SELECT oid FROM bases ORDER BY depth DESC LIMIT 1) "
                        "ELSE NULL END FROM type_outer t ORDER BY oid"))))
    (is (= [["7"]]
           (rows c (str "SELECT CASE WHEN t.kind = 'd' THEN "
                        "(SELECT t.oid) ELSE NULL END "
                        "FROM type_outer AS t WHERE t.oid = 7")))
        "qualified columns in the CASE condition share its deferred outer row")
    (is (= [["8"]]
           (rows c (str "SELECT CASE WHEN t.kind = 'd' THEN "
                        "(SELECT t.oid FROM type_outer AS t "
                        " WHERE t.oid = 8 LIMIT 1) ELSE NULL END "
                        "FROM type_outer AS t WHERE t.oid = 7")))
        "an inner alias shadows a same-named outer alias")))

(deftest postgres-recursive-scalar-values-anchor
  ;; PostgreSQL 17 src/test/regress/sql/with.sql:26-33. VALUES is a SELECT
  ;; body in JSqlParser, including when it is used as a scalar subquery in a
  ;; projection. Lower its sole expression directly so the recursive anchor
  ;; binds n instead of leaking an unbound CTE entity variable.
  (with-open [c (jdbc)]
    (is (= [["1"] ["2"] ["3"] ["4"] ["5"]]
           (rows c "WITH RECURSIVE t(n) AS (
                      SELECT (VALUES(1))
                      UNION ALL
                      SELECT n+1 FROM t WHERE n < 5
                    ) SELECT * FROM t")))
    (is (= [["1"]] (rows c "SELECT (VALUES(1))")))
    (let [e (is (thrown? SQLException
                         (rows c "SELECT (VALUES(1), (2))")))]
      (is (= "21000" (.getSQLState ^SQLException e))))
    (let [e (is (thrown? SQLException
                         (rows c "SELECT (VALUES(1, 2))")))]
      (is (= "42601" (.getSQLState ^SQLException e))))))

(deftest postgres-demand-limited-recursion
  ;; PostgreSQL 18 with.sql:64–76. Both counters are infinite if the
  ;; consumer asks for the complete result.
  (with-open [c (jdbc)]
    (let [ten (mapv #(vector (str %)) (range 1 11))]
      (is (= ten (rows c "WITH RECURSIVE t(n) AS (
                            VALUES (1) UNION ALL SELECT n+1 FROM t
                          ) SELECT * FROM t LIMIT 10")))
      (is (= ten (rows c "WITH RECURSIVE t(n) AS (
                            SELECT 1 UNION SELECT n+1 FROM t
                          ) SELECT * FROM t LIMIT 10"))))
    (is (= [["1"] ["1"] ["1"] ["1"]]
           (rows c "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT n FROM t)
                    SELECT n FROM t LIMIT 4")))
    (is (= [["1"]]
           (rows c "WITH RECURSIVE t(n) AS (SELECT 1 UNION SELECT n FROM t)
                    SELECT n FROM t LIMIT 4")))))

(deftest recursive-demand-stops-before-the-next-generation
  (with-open [c (jdbc)]
    (let [counter "WITH RECURSIVE t(n) AS (SELECT 2147483647 UNION ALL SELECT n+1 FROM t)
                   SELECT n FROM t LIMIT "]
      (is (= [["2147483647"]] (rows c (str counter 1))))
      (let [e (is (thrown? SQLException (rows c (str counter 2))))]
        (is (= "22003" (.getSQLState ^SQLException e)))))
    (let [e (is (thrown? SQLException
                         (rows c "WITH RECURSIVE t(n) AS (
                                    SELECT 1 UNION SELECT a.n FROM t a JOIN t b ON a.n=b.n
                                  ) SELECT n FROM t LIMIT 1")))]
      (is (= "42P19" (.getSQLState ^SQLException e))))))

(deftest correlated-lateral-recursive-demand-reports-unsupported
  (with-open [c (jdbc)]
    (let [e (is (thrown? SQLException
                         (rows c "SELECT v.x,q.n FROM (VALUES (1),(2)) v(x)
                                  LEFT JOIN LATERAL (
                                    WITH RECURSIVE t(n) AS (SELECT 1 UNION SELECT n FROM t)
                                    SELECT n FROM t WHERE n=v.x LIMIT 1
                                  ) q ON true ORDER BY v.x")))]
      (is (= "0A000" (.getSQLState ^SQLException e))))))

(deftest recursive-demand-observes-server-row-cap
  (let [handler (pg/make-query-handler *conn* {:max-result-rows 2})
        counter "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM t)
                 SELECT n FROM t LIMIT "]
    (is (= "54000" (.sqlstate (.execute handler (str counter 1000)))))
    (is (= 2 (count (result-rows (.execute handler (str counter 2))))))
    (is (empty? (result-rows (.execute handler (str counter 0)))))))

(deftest recursive-demand-polls-cancellation-while-filtering
  (with-open [c (jdbc)
              st (.createStatement c)]
    (.execute st "SET statement_timeout = 250")
    (let [e (is (thrown? SQLException
                         (rows c "WITH RECURSIVE t(n) AS (SELECT 1 UNION ALL SELECT n FROM t)
                                  SELECT n FROM t WHERE n=2 LIMIT 1")))]
      (is (= "57014" (.getSQLState ^SQLException e))))
    (.execute st "RESET statement_timeout")
    (is (= [["1"]] (rows c "SELECT 1")))))

(deftest recursive-demand-preserves-relation-scope
  (with-open [c (jdbc)]
    (update-count c "CREATE TABLE counter (n INTEGER)")
    (update-count c "INSERT INTO counter VALUES (99)")
    (is (= [["1"] ["2"]]
           (rows c "WITH RECURSIVE counter(n) AS (
                      SELECT 1 UNION ALL SELECT n+1 FROM counter
                    ) SELECT n FROM counter LIMIT 2")))
    (is (= [["99"]] (rows c "SELECT n FROM counter")))))

(deftest odoo-menu-recursive-cycle-check
  (with-open [c (named-jdbc)]
    (update-count c "CREATE TABLE menu (id INTEGER PRIMARY KEY, parent_id INTEGER)")
    (update-count c "INSERT INTO menu VALUES (1,NULL),(2,1),(3,2),(4,5),(5,6),(6,4)")
    (let [cycle-check (fn [start]
                        (str "WITH RECURSIVE __reachability AS (
                                SELECT id AS source, parent_id AS destination FROM menu
                                WHERE id IN (" start ") AND parent_id IS NOT NULL
                                UNION
                                SELECT r.source, t.parent_id FROM __reachability r
                                JOIN menu t ON r.destination=t.id AND t.parent_id IS NOT NULL
                              ) SELECT 1 FROM __reachability WHERE source=destination LIMIT 1"))]
      (is (= [] (rows c (cycle-check 3))))
      (with-open [check (named-statement c (cycle-check 4))]
        (is (= [["1"]] (prepared-rows check)))
        (update-count c "UPDATE menu SET parent_id=NULL WHERE id=6")
        (is (= [] (prepared-rows check)))))))

(deftest postgres-recursive-set-operation-shape-slice
  ;; PostgreSQL with.sql lines 916-924. A recursive reference is legal only
  ;; under UNION [ALL]; INTERSECT/EXCEPT must fail before fixed-point lowering.
  (with-open [c (jdbc)]
    (doseq [op ["INTERSECT" "INTERSECT ALL" "EXCEPT"]]
      (let [e (is (thrown? SQLException
                           (rows c (str "WITH RECURSIVE x(n) AS "
                                        "(SELECT 1 " op " SELECT n+1 FROM x) "
                                        "SELECT * FROM x"))))]
        (is (= "42601" (.getSQLState ^SQLException e)))
        (is (re-find #"does not have the form non-recursive-term UNION"
                     (.getMessage ^SQLException e)))))))

(deftest recursive-keyword-does-not-make-every-cte-recursive
  ;; WITH RECURSIVE permits ordinary CTE items; fixed-point lowering applies
  ;; only when an item references itself.
  (with-open [c (jdbc)]
    (is (= [["1"]]
           (rows c "WITH RECURSIVE x(n) AS (SELECT 1),
                          y(n) AS (SELECT * FROM x)
                    SELECT * FROM y")))
    ;; PostgreSQL with.sql lines 936-942 additionally nests a WITH inside the
    ;; ordinary item. That scope is not implemented yet, but it must not be
    ;; misclassified as recursive or reported as a nonexistent relation.
    (let [e (is (thrown? SQLException
                         (rows c "WITH RECURSIVE x(n) AS (
                                    WITH x1 AS (SELECT 1 AS n)
                                    SELECT 0 UNION SELECT * FROM x1
                                  ) SELECT * FROM x")))]
      (is (= "0A000" (.getSQLState ^SQLException e)))
      (is (re-find #"nested WITH" (.getMessage ^SQLException e))))))

(deftest malformed-recursive-self-references-fail-before-lowering
  ;; PostgreSQL with.sql lines 930-935. These previously reached Datahike as
  ;; queries containing unbound CTE entity vars.
  (with-open [c (jdbc)]
    (let [e (is (thrown? SQLException
                         (rows c "WITH RECURSIVE x(n) AS (SELECT n FROM x)
                                  SELECT * FROM x")))]
      (is (= "42601" (.getSQLState ^SQLException e)))
      (is (re-find #"does not have the form non-recursive-term UNION"
                   (.getMessage ^SQLException e))))
    (let [e (is (thrown? SQLException
                         (rows c "WITH RECURSIVE x(n) AS (
                                    SELECT n FROM x UNION ALL SELECT 1
                                  ) SELECT * FROM x")))]
      (is (= "42P19" (.getSQLState ^SQLException e)))
      (is (re-find #"must not appear within its non-recursive term"
                   (.getMessage ^SQLException e))))))

(deftest unsupported-recursive-shape-does-not-leak-invalid-datalog
  ;; Forward CTE dependencies under WITH RECURSIVE are legal PostgreSQL but
  ;; not yet available to either fixed-point compiler. Keep that capability
  ;; gap explicit instead of leaving x unmaterialised and leaking
  ;; "Query for unknown vars" from Datahike.
  (with-open [c (jdbc)]
    (let [e (is (thrown? SQLException
                         (rows c "WITH RECURSIVE
                                    x(id) AS (SELECT * FROM y UNION ALL
                                              SELECT id+1 FROM x WHERE id < 5),
                                    y(id) AS (VALUES (1))
                                  SELECT * FROM x")))]
      (is (= "0A000" (.getSQLState ^SQLException e)))
      (is (re-find #"recursive CTE shape" (.getMessage ^SQLException e))))))

(deftest recursive-cte-uses-anchor-column-names
  (with-open [c (jdbc)]
    (is (= [["1" "1"] ["1" "2"] ["1" "3"] ["1" "4"] ["1" "5"]]
           (rows c (str "WITH RECURSIVE walk AS ("
                        "SELECT n.id AS root, n.id AS child FROM node n WHERE n.parent = 0 "
                        "UNION "
                        "SELECT w.root, n.id FROM walk w "
                        "JOIN node n ON n.parent = w.child "
                        "JOIN node r ON r.id = w.root) "
                        "SELECT root, child FROM walk ORDER BY child"))))))

(deftest postgres-recursive-outer-join-slice
  ;; PostgreSQL with.sql lines 977-992. The recursive relation may not occupy
  ;; the nullable side of an outer join during fixed-point evaluation.
  (with-open [c (jdbc)]
    (doseq [recursive-from ["y LEFT JOIN x ON x.n = y.id"
                            "x RIGHT JOIN node y ON x.n = y.id"
                            "x FULL JOIN node y ON x.n = y.id"]]
      (let [e (is (thrown? SQLException
                           (rows c (str "WITH RECURSIVE x(n) AS ("
                                        "SELECT 1 UNION ALL "
                                        "SELECT x.n+1 FROM " recursive-from
                                        " WHERE x.n < 10) SELECT * FROM x"))))]
        (is (= "42P19" (.getSQLState ^SQLException e)))
        (is (re-find #"recursive reference to query \"x\" must not appear within an outer join"
                     (.getMessage ^SQLException e)))))))

(deftest postgres-recursive-clause-restrictions-slice
  ;; PostgreSQL with.sql lines 1000-1017. These clauses are rejected during
  ;; recursive-query validation, before a potentially unbounded fixed point.
  (with-open [c (jdbc)]
    (doseq [[term state message]
            [["SELECT count(*) FROM x" "42803" "aggregate functions"]
             ["SELECT n+1 FROM x WHERE n < 3 ORDER BY 1" "0A000" "ORDER BY"]
             ["SELECT n+1 FROM x WHERE n < 3 LIMIT 2 OFFSET 1" "0A000" "OFFSET"]
             ["SELECT n+1 FROM x WHERE n < 3 FOR UPDATE" "0A000" "FOR UPDATE/SHARE"]]]
      (testing term
        (let [e (try
                  (rows c (str "WITH RECURSIVE x(n) AS "
                               "(SELECT 1 UNION ALL " term ") "
                               "SELECT * FROM x"))
                  nil
                  (catch SQLException e e))]
          (is (some? e))
          (when e
            (is (= state (.getSQLState ^SQLException e)))
            (is (re-find (re-pattern message) (.getMessage ^SQLException e)))))))))

(deftest cte-backed-update-sees-the-cte
  ;; The WITH clause rides into the query that computes the SET values,
  ;; so the CTE is one relation among the rest. Before, an UPDATE whose
  ;; FROM named a CTE matched nothing and reported UPDATE 0, and a
  ;; subquery in SET raised "relation does not exist".
  (with-open [c (jdbc)]
    (.executeUpdate (.createStatement c) "CREATE TABLE ct (id int PRIMARY KEY, n int)")
    (.executeUpdate (.createStatement c) "INSERT INTO ct VALUES (1,10),(2,20),(3,30)")
    (testing "a CTE as the FROM relation"
      (is (= 3 (.executeUpdate (.createStatement c)
                               (str "WITH d AS (SELECT id, n * 2 AS n2 FROM ct) "
                                    "UPDATE ct t SET n = d.n2 FROM d WHERE d.id = t.id"))))
      (is (= [["1" "20"] ["2" "40"] ["3" "60"]] (rows c "SELECT id, n FROM ct ORDER BY id"))))
    (testing "a CTE read by a subquery in SET"
      (is (= 3 (.executeUpdate (.createStatement c)
                               (str "WITH d AS (SELECT max(n) AS m FROM ct) "
                                    "UPDATE ct SET n = (SELECT m FROM d)"))))
      (is (= [["1" "60"] ["2" "60"] ["3" "60"]] (rows c "SELECT id, n FROM ct ORDER BY id"))))
    (testing "and RETURNING still projects the updated row"
      (is (= [["1"] ["2"] ["3"]]
             (rows c (str "WITH d AS (SELECT id FROM ct) "
                          "UPDATE ct t SET n = 1 FROM d WHERE d.id = t.id RETURNING t.id")))))))

(deftest with-recursive-update-from-cte
  ;; Lock-in for the UPDATE WITH RECURSIVE path with a 2-column CTE — the
  ;; shape that previously triggered datahike's delta-driven-expand fast
  ;; path. That shortcut bypassed the rec body's :function ops (sql-+ on
  ;; depth, get-else for nullable columns) and silently emitted
  ;; `[entity-id, propagated]` tuples, so children's depth never updated.
  ;; Tightened in datahike PR #826.
  (with-open [c (jdbc)]
    (.executeUpdate (.createStatement c) "ALTER TABLE node ADD COLUMN depth INTEGER")
    (.executeUpdate
     (.createStatement c)
     "WITH RECURSIVE walk(id, depth) AS (
        SELECT id, 0 FROM node WHERE parent = 0
        UNION ALL
        SELECT n.id, w.depth + 1 FROM node n
          JOIN walk w ON n.parent = w.id
      )
      UPDATE node SET depth = walk.depth FROM walk WHERE node.id = walk.id")
    (is (= [["1" "0"]
            ["2" "1"]
            ["3" "1"]
            ["4" "2"]
            ["5" "2"]]
           (rows c "SELECT id, depth FROM node ORDER BY id")))))

(deftest with-recursive-tree-depth
  ;; Real-world shape: tree traversal with depth annotation. Anchor scans
  ;; the parent==0 row (data-pattern base case). Recursive branch joins
  ;; node against the previous iteration via t.id.
  (with-open [c (jdbc)]
    (is (= [["1" "root" "0"]
            ["2" "a"    "1"]
            ["3" "b"    "1"]
            ["4" "a1"   "2"]
            ["5" "a2"   "2"]]
           (rows c "WITH RECURSIVE tree(id, name, depth) AS (
                      SELECT id, name, 0 FROM node WHERE parent = 0
                      UNION ALL
                      SELECT n.id, n.name, t.depth+1 FROM node n
                        JOIN tree t ON n.parent = t.id
                    )
                    SELECT id, name, depth FROM tree ORDER BY id")))))

(deftest a-cte-is-visible-from-a-doubly-nested-scalar-subquery
  ;; PostgreSQL scopes a CTE to its own level and to every level inside
  ;; it -- scanNameSpaceForCTE walks outward until it finds the name.
  ;;
  ;; A CTE is materialised here under a SYNTHETIC namespace and reached
  ;; through a name mapping, and that mapping was bound around the
  ;; nested PARSE but not around the nested EXECUTION. A subquery one
  ;; level further down runs from a closure invoked during that
  ;; execution, by which time the mapping was gone -- so one level of
  ;; nesting resolved and two answered `relation "y" does not exist`.
  (with-open [c (jdbc)]
    (testing "one level, which always worked"
      (is (= [["5"]] (rows c "WITH y AS (SELECT 5 AS id) SELECT (SELECT id FROM y)"))))
    (testing "two levels"
      (is (= [["5"]]
             (rows c (str "WITH x AS (SELECT 10 AS id), y AS (SELECT 5 AS id) "
                          "SELECT (SELECT (SELECT id FROM y) FROM x)")))))
    (testing "and the inner CTE's value taking part in the outer one's expression"
      (is (= [["15"]]
             (rows c (str "WITH x AS (SELECT 10 AS id), y AS (SELECT 5 AS id) "
                          "SELECT (SELECT id + (SELECT id FROM y) FROM x)")))))
    (testing "two CTEs side by side still resolve independently"
      (is (= [["10" "5"]]
             (rows c (str "WITH x AS (SELECT 10 AS id), y AS (SELECT 5 AS id) "
                          "SELECT (SELECT id FROM x), (SELECT id FROM y)")))))))

(deftest recursive-distinct-cycle-reads-the-executing-snapshot
  (with-open [c (named-jdbc)
              other (jdbc)
              st (named-statement
                  c (str "WITH RECURSIVE t AS (SELECT id,parent FROM node WHERE id IN (1,2) "
                         "UNION SELECT n.id,n.parent FROM node n JOIN t p ON n.parent=p.id) "
                         "SELECT id,parent FROM t ORDER BY id DESC"))]
    (let [initial [["5" "2"] ["4" "2"] ["3" "1"] ["2" "1"] ["1" "0"]]]
      (is (= initial (prepared-rows st)))
      (.setAutoCommit c false)
      (update-count c "UPDATE node SET parent=2 WHERE id=1")
      (is (= (assoc initial 4 ["1" "2"]) (prepared-rows st)))
      (.rollback c)
      (is (= initial (prepared-rows st)))
      (.commit c)
      (update-count other "UPDATE node SET parent=NULL WHERE id=3")
      (is (= (vec (remove #(= "3" (first %)) initial)) (prepared-rows st))))))

(deftest recursive-working-rows-filter-and-order-the-typed-projection
  (with-open [c (jdbc)]
    (update-count c "CREATE TABLE view_tree (id int PRIMARY KEY, parent int, model varchar, label jsonb, active boolean)")
    (update-count c (str "INSERT INTO view_tree VALUES "
                         "(1,NULL,NULL,'{\"en\":\"Root\"}',true),"
                         "(2,1,'','{\"en\":\"Child\"}',true),"
                         "(3,1,'other','{}',true),"
                         "(4,2,NULL,'{}',true),"
                         "(5,2,NULL,'{}',false)"))
    (let [q (str "WITH RECURSIVE t AS ("
                 "SELECT id,parent,model,label->>'en' AS label FROM view_tree WHERE id IN (1) "
                 "UNION SELECT n.id,n.parent,n.model,n.label->>'en' FROM view_tree n "
                 "JOIN t p ON n.parent=p.id "
                 "WHERE coalesce(n.model,'')=coalesce(p.model,'') AND n.active IS TRUE) "
                 "SELECT id,parent,model,label FROM t ORDER BY id DESC")
          calls (atom 0)
          execute stmt/bound-working-rows]
      (let [db (d/db *conn*)
            filtered (d/filter db (fn [_ _] true))]
        (binding [sql/*parse-cache* (java.util.HashMap.)]
          (is (some? (:bound-working (sql/parse-sql q (:schema db) db true))))
          (is (nil? (:bound-working (sql/parse-sql q (:schema db) filtered true))))
          (is (nil? (:bound-working (sql/parse-sql q (:schema db) db false))))))
      (with-redefs [stmt/bound-working-rows (fn [db spec]
                                              (swap! calls inc)
                                              (execute db spec))]
        (is (= [["4" "2" nil nil] ["2" "1" "" "Child"] ["1" nil nil "Root"]]
               (rows c q)))
        (is (pos? @calls))))))

(deftest recursive-consumer-preserves-positional-column-aliases
  (with-open [c (jdbc)]
    (is (= [["2" "5"] ["2" "4"] ["1" "3"] ["1" "2"] ["0" "1"]]
           (rows c (str "WITH RECURSIVE t AS (SELECT id,parent FROM node WHERE id IN (1,2) "
                        "UNION SELECT n.id,n.parent FROM node n JOIN t p ON n.parent=p.id) "
                        "SELECT id,parent FROM t AS a(parent,id) ORDER BY id DESC,parent DESC"))))))
