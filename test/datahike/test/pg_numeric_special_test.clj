(ns datahike.test.pg-numeric-special-test
  "NaN and +-Infinity as NUMERIC.

   PostgreSQL has had all three since 14, and none of them could exist
   here: `'NaN'::numeric` raised 22P02, because BigDecimal has no
   representation for any of them. They are carried by a small record
   instead -- the same shape PgBit and PgArray already use for values
   Clojure has no native equivalent of.

   Arithmetic involving one routes through double, which is exact for
   every case that can arise: `Inf - Inf` is NaN, `Inf * 0` is NaN,
   `x / Inf` is 0. Ordering is PostgreSQL's total order -- NaN above
   everything, then +Infinity, then the finite values, then -Infinity.

   Expectations are a PostgreSQL 17 oracle's."
  (:require [clojure.test :refer [deftest is use-fixtures testing]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [java.sql Connection DriverManager SQLException]
           [org.postgresql.util PSQLException]))

(def ^:dynamic *port* nil)

(defn ns-fixture [f]
  (pg/reset-lock-registry!)
  (Class/forName "org.postgresql.Driver")
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          {:keys [^datahike.pg.PgWireServer server]} (pg/start-server {"n" conn} {:port 0})]
      (try (binding [*port* (.getPort server)] (f))
           (finally (.stop server) (d/release conn) (d/delete-database cfg))))))

(use-fixtures :each ns-fixture)

(defn- jdbc
  (^Connection [] (jdbc nil))
  (^Connection [query-mode]
   (DriverManager/getConnection
    (str "jdbc:postgresql://127.0.0.1:" *port*
         "/n?user=x&password=x&sslmode=disable&binaryTransfer=false"
         (when query-mode (str "&preferQueryMode=" query-mode))))))

(defn- one [^Connection c sql]
  (with-open [st (.createStatement c) rs (.executeQuery st sql)]
    (when (.next rs) (.getString rs 1))))

(defn- one-row [^Connection c sql]
  (with-open [st (.createStatement c) rs (.executeQuery st sql)]
    (when (.next rs)
      (let [n (.getColumnCount (.getMetaData rs))]
        (mapv #(.getString rs (int %)) (range 1 (inc n)))))))

(defn- rows [^Connection c sql]
  (with-open [st (.createStatement c) rs (.executeQuery st sql)]
    (loop [out []]
      (if (.next rs)
        (recur (conj out [(.getString rs 1) (.getString rs 2)]))
        out))))

(deftest numeric-specials-parse-and-render
  (with-open [c (jdbc)]
    (is (= "NaN" (one c "SELECT 'NaN'::numeric")))
    (is (= "Infinity" (one c "SELECT 'Infinity'::numeric")))
    (is (= "-Infinity" (one c "SELECT '-Infinity'::numeric")))
    (testing "the same spellings numeric_in accepts, which are float8in's"
      (is (= "NaN" (one c "SELECT 'nan'::numeric")))
      (is (= "Infinity" (one c "SELECT 'inf'::numeric"))))
    (is (= "numeric" (one c "SELECT pg_typeof('NaN'::numeric)")))))

(deftest arithmetic-follows-ieee
  (with-open [c (jdbc)]
    (is (= "NaN" (one c "SELECT 'NaN'::numeric + 1")))
    (is (= "NaN" (one c "SELECT 'NaN'::numeric * 0")))
    (is (= "NaN" (one c "SELECT 'Infinity'::numeric - 'Infinity'::numeric")))
    (is (= "Infinity" (one c "SELECT 'Infinity'::numeric * 2")))
    (testing "quoted unknown operands resolve from a cast expression's OID"
      (is (= "NaN" (one c "SELECT 'NaN'::numeric / '0'")))
      (is (= "NaN" (one c "SELECT 'NaN'::numeric % '0'")))
      (is (= "0" (one c "SELECT '1'::numeric / 'Infinity'")))
      (let [e (is (thrown? SQLException
                           (one c "SELECT 'Infinity'::numeric / '0'")))]
        (is (= "22012" (.getSQLState ^SQLException e)))))
    (testing "a defrecord IS a map, and translate-binary-arith used
              `map?` to spot an aggregate marker -- so these came back as
              the printed form of a compound-aggregate descriptor"
      (is (not (re-find #"compound-agg" (str (one c "SELECT 'NaN'::numeric + 1"))))))))

(deftest numeric-aggregates-preserve-special-values
  (with-open [c (jdbc)]
    (testing "NaN propagates through numeric SUM and AVG"
      (is (= "NaN"
             (one c "SELECT sum('NaN'::numeric) FROM generate_series(1,3)")))
      (is (= "NaN"
             (one c "SELECT avg('NaN'::numeric) FROM generate_series(1,3)"))))
    (testing "infinities follow PostgreSQL's numeric aggregate table"
      ;; PostgreSQL 17 aggregates.sql lines 94-113 exercise the same five
      ;; orderings for float8 and numeric. Keep the exact three-aggregate
      ;; projection so the regression slice stays executable here.
      (doseq [type ["float8" "numeric"]
              [values expected]
              [["('1'), ('infinity')" "Infinity"]
               ["('infinity'), ('1')" "Infinity"]
               ["('infinity'), ('infinity')" "Infinity"]
               ["('-infinity'), ('infinity')" "NaN"]
               ["('-infinity'), ('-infinity')" "-Infinity"]]]
        (is (= [expected expected "NaN"]
               (one-row c
                        (str "SELECT sum(x::" type "), avg(x::" type
                             "), var_pop(x::" type ") FROM (VALUES "
                             values ") v(x)"))))))))

(deftest special-division-and-modulo-matrix
  (with-open [c (jdbc)]
    (is (= "NaN" (one c "SELECT 'Infinity'::numeric % 1")))
    (is (= "NaN" (one c "SELECT '-Infinity'::numeric % 4.2")))
    (is (= "4.2" (one c "SELECT 4.2 % 'Infinity'::numeric")))
    (is (= "-1" (one c "SELECT -1 % '-Infinity'::numeric")))
    (with-open [st (.createStatement c)
                rs (.executeQuery
                    st
                    (str "WITH v(x) AS (VALUES('0'::numeric),('1'),('-1'),"
                         "('4.2'),('inf'),('-inf'),('nan')) "
                         "SELECT x1, x2, x1 / x2, x1 % x2, div(x1, x2) "
                         "FROM v AS v1(x1), v AS v2(x2) WHERE x2 != 0"))]
      (let [md (.getMetaData rs)]
        (is (= ["x1" "x2" "?column?" "?column?" "div"]
               (mapv #(.getColumnLabel md %) (range 1 6))))
        (is (= 5 (.getColumnCount md))))
      (is (= 42 (loop [n 0]
                  (if (.next rs) (recur (inc n)) n)))))))

(deftest ordering-is-postgres-total-order
  (with-open [c (jdbc)]
    (is (= "t" (one c "SELECT 'NaN'::numeric = 'NaN'::numeric")))
    (is (= "t" (one c "SELECT 'NaN'::numeric > 1000000")))
    (is (= "t" (one c "SELECT 'Infinity'::numeric > 1e308")))
    (is (= "f" (one c "SELECT '-Infinity'::numeric > 0")))))

(deftest special-power-follows-postgres-posix-table
  (with-open [c (jdbc)]
    (testing "the identities Java Math/pow does not implement"
      (is (= "1" (one c "SELECT power('NaN'::numeric, 0)")))
      (is (= "1" (one c "SELECT power(1::numeric, 'NaN')")))
      (is (= "1" (one c "SELECT power(-1::numeric, 'Infinity')")))
      (is (= "1" (one c "SELECT power(-1::numeric, '-Infinity')"))))
    (testing "infinite bases retain the sign for positive odd exponents"
      (is (= "-Infinity" (one c "SELECT power('-Infinity'::numeric, 3)")))
      (is (= "Infinity" (one c "SELECT power('-Infinity'::numeric, 4)")))
      (is (= "0" (one c "SELECT power('-Infinity'::numeric, -3)")))
      (is (= "-Infinity"
             (one c (str "SELECT power('-Infinity'::numeric, "
                         "99999999999999999999999999999999999999999)")))
          "parity must not narrow an arbitrary-precision exponent to int64"))
    (testing "PostgreSQL numeric.sql lines 730-748"
      (doseq [[base exponent expected]
              [["-1" "inf" "1"]
               ["-2" "3" "-8.0000000000000000"]
               ["-2" "-1" "-0.5000000000000000"]
               ["-2" "inf" "Infinity"]
               ["-2" "-inf" "0"]
               ["inf" "-2" "0"]
               ["inf" "-inf" "0"]
               ["-inf" "2" "Infinity"]
               ["-inf" "3" "-Infinity"]
               ["-inf" "-2" "0"]
               ["-inf" "-3" "0"]
               ["-inf" "0" "1"]
               ["-inf" "inf" "Infinity"]
               ["-inf" "-inf" "0"]]]
        (is (= expected
               (one c (str "SELECT power('" base "'::numeric, '"
                           exponent "'::numeric)")))))
      (doseq [[base exponent]
              [["0" "-1"] ["0" "-inf"] ["-2" "3.3"]
               ["-2" "-1.5"] ["-inf" "4.5"]]]
        (is (thrown? SQLException
                     (one c (str "SELECT power('" base "'::numeric, '"
                                 exponent "'::numeric)"))))))
    (testing "domain errors still precede the special result table"
      (is (thrown-with-msg? SQLException #"zero raised to a negative power"
                            (one c "SELECT power(0::numeric, '-Infinity')")))
      (is (thrown-with-msg? SQLException #"negative number raised to a non-integer"
                            (one c "SELECT power('-Infinity'::numeric, 4.5)"))))))

(deftest scalar-functions-pass-specials-through
  (with-open [c (jdbc)]
    (is (= "Infinity" (one c "SELECT round('Infinity'::numeric)")))
    (is (= "NaN" (one c "SELECT abs('NaN'::numeric)")))
    (is (= "Infinity" (one c "SELECT abs('-Infinity'::numeric)")))
    (is (= "NaN" (one c "SELECT sign('NaN'::numeric)")))
    (is (= "1" (one c "SELECT sign('Infinity'::numeric)")))
    (testing "numeric transcendental overloads retain special values"
      (is (= "Infinity" (one c "SELECT sqrt('Infinity'::numeric)")))
      (is (= "0" (one c "SELECT exp('-Infinity'::numeric)")))
      (is (= "Infinity" (one c "SELECT ln('Infinity'::numeric)")))
      (is (= "-Infinity" (one c "SELECT power('-Infinity'::numeric, 3)")))
      (is (thrown-with-msg? SQLException #"cannot take square root"
                            (one c "SELECT sqrt('-Infinity'::numeric)"))))
    (testing "homogeneous function calls resolve unknown arguments"
      (is (= "NaN" (one c "SELECT div('NaN'::numeric, '0')")))
      (is (thrown-with-msg? SQLException #"division"
                            (one c "SELECT div('Infinity'::numeric, '0')")))
      (is (thrown-with-msg? SQLException #"negative"
                            (one c "SELECT log('-Infinity'::numeric, '10')"))))
    (testing "numeric ceil and floor do not manufacture a floating negative zero"
      (is (= "0" (one c "SELECT ceil(-0.000001::numeric)")))
      (is (= "0" (one c "SELECT ceiling(-0.000001::numeric)")))
      (is (= "-1" (one c "SELECT floor(-0.000001::numeric)"))))
    (testing "numeric_inc is the PostgreSQL numeric addition helper"
      (is (= "5.2" (one c "SELECT numeric_inc(4.2::numeric)")))
      (is (= "Infinity" (one c "SELECT numeric_inc('Infinity'::numeric)")))
      (is (= "-Infinity" (one c "SELECT numeric_inc('-Infinity'::numeric)")))
      (is (= "NaN" (one c "SELECT numeric_inc('NaN'::numeric)"))))
    (testing "width_bucket accepts special operands but rejects special bounds"
      (is (= "11" (one c "SELECT width_bucket('Infinity'::numeric, 1, 10, 10)")))
      (is (= "0" (one c "SELECT width_bucket('-Infinity'::numeric, 1, 10, 10)")))
      (is (= "889" (one c "SELECT width_bucket('NaN', 3.0, 4.0, 888)")))
      (is (thrown-with-msg? SQLException #"bounds cannot be NaN"
                            (one c "SELECT width_bucket(0, 'NaN', 4.0, 888)")))
      (is (thrown-with-msg? SQLException #"bounds cannot be NaN"
                            (one c "SELECT width_bucket(0, 3.0, 'NaN', 888)")))
      (is (= "10" (one c "SELECT width_bucket(0, -1e100::numeric, 1, 10)")))
      (is (= "10" (one c "SELECT width_bucket(0, -1e100::float8, 1, 10)")))
      (is (= "10" (one c "SELECT width_bucket(1, 1e100::numeric, 0, 10)")))
      (is (= "10" (one c "SELECT width_bucket(1, 1e100::float8, 0, 10)")))
      (is (thrown-with-msg? SQLException #"bounds must be finite"
                            (one c "SELECT width_bucket(0::numeric, 'Infinity'::numeric, 5, 10)")))
      (is (thrown-with-msg? SQLException #"integer out of range"
                            (one c "SELECT width_bucket(1::float8, 0, 1, 2147483647)")))
      (is (thrown-with-msg? SQLException #"integer out of range"
                            (one c "SELECT width_bucket(0::float8, 1, 0, 2147483647)"))))
    (testing "scale has nothing to report for a special"
      (is (nil? (one c "SELECT scale('NaN'::numeric)"))))
    (testing "and the optional second argument still works -- the
              pass-through wrapper has to be variadic"
      (is (= "1.01" (one c "SELECT round(1.005::numeric, 2)"))))))

(deftest casts-out-of-a-special
  (with-open [c (jdbc)]
    (is (= "NaN" (one c "SELECT 'NaN'::numeric::float8")))
    (is (= "Infinity" (one c "SELECT 'Infinity'::numeric::float8")))
    (is (thrown-with-msg? SQLException #"cannot convert NaN to integer"
                          (one c "SELECT 'NaN'::numeric::int")))
    (is (thrown-with-msg? SQLException #"cannot convert infinity to integer"
                          (one c "SELECT 'Infinity'::numeric::int")))))

(deftest float-specials-cast-to-numeric
  (with-open [c (jdbc)]
    (doseq [[source expected] [["'NaN'::float8" "NaN"]
                               ["'Infinity'::float8" "Infinity"]
                               ["'-Infinity'::float8" "-Infinity"]
                               ["'NaN'::float4" "NaN"]
                               ["'Infinity'::float4" "Infinity"]
                               ["'-Infinity'::float4" "-Infinity"]]]
      (is (= expected (one c (str "SELECT " source "::numeric")))))
    (doseq [target ["float8" "float4"]
            [source expected] [["'NaN'::numeric" "NaN"]
                               ["'Infinity'::numeric" "Infinity"]
                               ["'-Infinity'::numeric" "-Infinity"]]]
      (is (= expected (one c (str "SELECT " source "::" target)))))))

(deftest constrained-numeric-rejects-infinity-but-allows-nan
  (with-open [c (jdbc)]
    (is (= "NaN" (one c "SELECT 'NaN'::numeric(4,4)")))
    (is (thrown-with-msg? SQLException #"numeric field overflow"
                          (one c "SELECT 'Infinity'::numeric(4,4)")))
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE constrained_special (n numeric(3,-3))")
      (.executeUpdate st "INSERT INTO constrained_special VALUES ('NaN')")
      (is (thrown-with-msg? SQLException #"numeric field overflow"
                            (.executeUpdate st "INSERT INTO constrained_special VALUES ('Inf')"))))))

(deftest parse-time-numeric-errors-preserve-detail-fields
  (doseq [query-mode [nil "simple"]]
    (with-open [c (jdbc query-mode)]
      (try
        (one c "SELECT 'Infinity'::numeric(4,4)")
        (is false (or query-mode "extended"))
        (catch PSQLException e
          (is (= "22003" (.getSQLState e)))
          (is (= (str "A field with precision 4, scale 4 "
                      "cannot hold an infinite value.")
                 (some-> e .getServerErrorMessage .getDetail))))))))

(deftest numeric-specials-persist-in-tables
  (with-open [c (jdbc)]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE measurements (id int PRIMARY KEY, n numeric)")
      ;; This is the first transaction-breaking statement in PostgreSQL's
      ;; numeric regression test. Keep it in an explicit transaction so a
      ;; rejected special cannot hide behind an auto-commit boundary.
      (.execute st "BEGIN")
      (.executeUpdate st (str "INSERT INTO measurements VALUES "
                              "(1, 'NaN'), (2, 'Infinity'), "
                              "(3, '-Infinity'), (4, 1.25)"))
      (.execute st "COMMIT"))
    (testing "star projection decodes the at-rest representation"
      (is (= [["1" "NaN"] ["2" "Infinity"] ["4" "1.25"] ["3" "-Infinity"]]
             (rows c "SELECT * FROM measurements ORDER BY n DESC"))))
    (testing "unknown literals use numeric typinput and an indexable stored key"
      (is (= "1" (one c "SELECT id FROM measurements WHERE n = 'NaN'"))))
    (testing "UPDATE expressions receive SQL values, not storage sentinels"
      (with-open [st (.createStatement c)]
        (.executeUpdate st "UPDATE measurements SET n = n + 1 WHERE id = 2"))
      (is (= "Infinity" (one c "SELECT n FROM measurements WHERE id = 2")))
      (with-open [st (.createStatement c)]
        (.executeUpdate st "UPDATE measurements SET n = n * 0 WHERE id = 2"))
      (is (= "NaN" (one c "SELECT n FROM measurements WHERE id = 2"))))))

(deftest values-common-type-preserves-numeric-specials
  (with-open [c (jdbc)]
    (is (= [["NaN" "NaN"] ["Infinity" "Infinity"] ["0" "0"]
            ["-Infinity" "-Infinity"]]
           (rows c (str "WITH v(x) AS (VALUES ('0'::numeric), ('inf'), "
                        "('-inf'), ('nan')) "
                        "SELECT x, x::text FROM v ORDER BY x DESC"))))
    (testing "each CTE occurrence has its own column-definition alias"
      (is (= [["Infinity" "NaN"]]
             (rows c (str "WITH v(x) AS (VALUES ('0'::numeric), ('inf'), ('nan')) "
                          "SELECT x1, x2 FROM v AS v1(x1), v AS v2(x2) "
                          "WHERE x1 = 'inf'::numeric AND x2 = 'nan'::numeric")))))))
