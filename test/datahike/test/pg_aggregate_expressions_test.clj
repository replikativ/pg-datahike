(ns datahike.test.pg-aggregate-expressions-test
  "Expressions OVER aggregates, in the select list and in HAVING.

   An aggregate's value does not exist until the grouping step, so
   nothing computed from one can be a Datalog clause in the same query.
   PostgreSQL draws the same line -- scan and aggregate below, projection
   above -- and this is that split: each aggregate is hoisted into a
   hidden column and what surrounds it becomes a form evaluated per
   group.

   Before, only binary ARITHMETIC over aggregates worked, through a
   bespoke tree with a four-operator evaluator. Everything else was
   broken, mostly silently:

     round(avg(x), 2)        No matching ctor found for class BigDecimal
     coalesce(sum(x), 0)     answered {\":fn\": \"sum\", …} -- the internal
                             marker map, as DATA
     upper(max(s))           the same
     abs(sum(x))             PersistentArrayMap cannot be cast to Number
     avg(x)::int             the cast was DROPPED (15.0000000000000000)
     sum(x) FILTER (…) + 1   \"expression of type AnalyticExpression is
                             not supported\"
     CASE WHEN count(*) …    refused outright
     HAVING sum(x) + 1 > 11  the predicate was DROPPED -- every group

   Expectations are a PostgreSQL 17 oracle's."
  (:require [clojure.test :refer [deftest is use-fixtures testing]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [java.sql Connection DriverManager SQLException]))

(def ^:dynamic *port* nil)

(defn ae-fixture [f]
  (pg/reset-lock-registry!)
  (Class/forName "org.postgresql.Driver")
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          {:keys [^datahike.pg.PgWireServer server]} (pg/start-server {"ae" conn} {:port 0})]
      (try
        (binding [*port* (.getPort server)] (f))
        (finally (.stop server) (d/release conn) (d/delete-database cfg))))))

(use-fixtures :each ae-fixture)

(defn- jdbc ^Connection []
  (DriverManager/getConnection
   (str "jdbc:postgresql://127.0.0.1:" *port*
        "/ae?user=x&password=x&sslmode=disable&binaryTransfer=false")))

(defn- exec! [^Connection c sql]
  (with-open [st (.createStatement c)] (.execute st sql)))

(defn- col [^Connection c n sql]
  (with-open [st (.createStatement c) rs (.executeQuery st sql)]
    (loop [acc []] (if (.next rs) (recur (conj acc (.getString rs (int n)))) acc))))

(defn- rows [^Connection c sql]
  (with-open [st (.createStatement c) rs (.executeQuery st sql)]
    (let [n (.getColumnCount (.getMetaData rs))]
      (loop [acc []]
        (if (.next rs)
          (recur (conj acc (mapv #(.getString rs (int %)) (range 1 (inc n)))))
          acc)))))

(defn- sqlstate [^Connection c sql]
  (try
    (col c 1 sql)
    nil
    (catch SQLException e (.getSQLState e))))

(defn- seed! [^Connection c]
  (exec! c "CREATE TABLE ae (id int, dept text, n int, m numeric(8,2), s text)")
  (exec! c (str "INSERT INTO ae VALUES "
                "(1,'a',10,1.50,'x'),(2,'a',20,2.25,'y'),"
                "(3,'b',30,NULL,NULL),(4,'b',NULL,4.00,'w')")))

(deftest ordered-set-capability-errors-are-explicit
  (with-open [c (jdbc)]
    (testing "the implemented scalar-fraction percentile remains available"
      (is (= ["3"]
             (col c 1 (str "SELECT percentile_disc(0.5) WITHIN GROUP "
                           "(ORDER BY x) FROM generate_series(1,5) x")))))
    (testing "hypothetical-set aggregates are an explicit capability boundary"
      (doseq [fname ["rank" "dense_rank" "percent_rank" "cume_dist"]]
        (is (= "0A000"
               (sqlstate c
                         (str "SELECT " fname "(3) WITHIN GROUP (ORDER BY x) "
                              "FROM generate_series(1,5) x"))))))
    (testing "array fractions do not leak a PgArray-to-Number cast"
      (doseq [fname ["percentile_cont" "percentile_disc"]]
        (is (= "0A000"
               (sqlstate c
                         (str "SELECT " fname "(ARRAY[0,0.5,1]) WITHIN GROUP "
                              "(ORDER BY x) FROM generate_series(1,5) x"))))))
    (testing "ordered-set names outside WITHIN GROUP use function resolution"
      (is (= "42883"
             (sqlstate c "SELECT percentile_cont(0.5, 0.5)"))))
    (testing "an unknown custom ordered-set aggregate is undefined"
      (is (= "42883"
             (sqlstate c
                       (str "SELECT test_rank(3) WITHIN GROUP (ORDER BY x) "
                            "FROM generate_series(1,5) x")))))))

(deftest aggregate-filter-planning-errors-do-not-reach-datalog
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE filter_outer (b1 boolean, n int)")
    (exec! c "INSERT INTO filter_outer VALUES (true, 1)")
    (testing "a bare boolean FILTER predicate admits only true rows"
      (is (= ["0"]
             (col c 1 "SELECT max(0) FILTER (WHERE b1) FROM filter_outer"))))
    (testing "a table-free scalar aggregate can filter on an outer binding"
      (is (= ["0"]
             (col c 1
                  (str "SELECT (SELECT max(0) FILTER (WHERE b1)) "
                       "FROM filter_outer")))))
    (testing "an aggregate nested in FILTER is a grouping error"
      (is (= "42803"
             (sqlstate c
                       (str "SELECT max(n) FILTER (WHERE sum(n) > 0) "
                            "FROM filter_outer")))))))

(deftest nested-outer-join-groups-do-not-reach-datalog
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE join_group_l (f1 int, f2 int)")
    (exec! c "CREATE TABLE join_group_r (f1 bigint, f2 oid)")
    (doseq [column ["f1" "f2"]]
      (is (= "0A000"
             (sqlstate
              c
              (str "SELECT " column ", count(*) FROM join_group_l x(x0,x1) "
                   "LEFT JOIN (join_group_l LEFT JOIN join_group_r USING(" column ")) "
                   "ON (x0 = 0) GROUP BY " column)))))))

(deftest scalar-functions-over-aggregates
  (with-open [c (jdbc)]
    (seed! c)
    (is (= ["20.00"] (col c 1 "SELECT round(avg(n),2) FROM ae")))
    (is (= ["40"]    (col c 1 "SELECT abs(sum(n)-100) FROM ae")))
    (is (= ["Y"]     (col c 1 "SELECT upper(max(s)) FROM ae")))
    (is (= ["1"]     (col c 1 "SELECT length(min(s)) FROM ae")))
    (is (= ["60"]    (col c 1 "SELECT greatest(sum(n),5) FROM ae")))
    (is (= ["121"]   (col c 1 "SELECT sum(n)*2+1 FROM ae"))
        "arithmetic over aggregates, which is all that used to work")
    (is (= ["many"]  (col c 1 (str "SELECT case when count(*)>2 then 'many' "
                                   "else 'few' end FROM ae")))
        "an aggregate in a CASE condition was refused outright")))

(deftest cast-over-an-aggregate-converts
  (with-open [c (jdbc)]
    (seed! c)
    ;; A cast over an aggregate used to be PEELED and dispatched as the
    ;; inner aggregate, on the grounds that it "only re-types the
    ;; result". It does not: `avg(n)::int` rounds.
    (is (= ["20"] (col c 1 "SELECT avg(n)::int FROM ae")))
    (is (= ["20"] (col c 1 "SELECT cast(avg(n) as int) FROM ae")))
    (is (= ["2.6"] (col c 1 "SELECT avg(m)::numeric(6,1) FROM ae")))
    (is (= ["4"] (col c 1 "SELECT count(*)::text FROM ae"))
        "and the shapes that DID work through the peel still do")
    (is (= ["integer"] (col c 1 "SELECT pg_typeof(count(*)::int4) FROM ae")))
    (is (= ["numeric"] (col c 1 "SELECT pg_typeof(stddev(n)) FROM ae"))
        "an aggregate inside a scalar call now collapses the group")))

(deftest filter-aggregates-nest-too
  (with-open [c (jdbc)]
    (seed! c)
    ;; JSqlParser surfaces `agg(x) FILTER (…)` as an AnalyticExpression,
    ;; which never reached the aggregate branch at all.
    (is (= ["51"] (col c 1 "SELECT sum(n) FILTER (WHERE n>10)+1 FROM ae")))
    (is (= ["0"]  (col c 1 (str "SELECT coalesce(sum(n) FILTER (WHERE n>100),0) "
                                "FROM ae"))))))

(deftest grouped-projections
  (with-open [c (jdbc)]
    (seed! c)
    (is (= [["a" "15.0"] ["b" "30.0"]]
           (rows c "SELECT dept, round(avg(n),1) FROM ae GROUP BY dept ORDER BY dept")))
    (is (= [["a" "32"] ["b" "32"]]
           (rows c "SELECT dept, sum(n)+count(*) FROM ae GROUP BY dept ORDER BY dept")))))

(deftest grouped-projections-inline-sibling-scalars
  (with-open [c (jdbc)]
    (seed! c)
    (is (= [["a" "32"] ["b" "32"]]
           (rows c (str "SELECT dept, sum(n) + length(dept) * 2 "
                        "FROM ae GROUP BY dept ORDER BY dept")))
        "derived grouped-column expressions are evaluated above aggregation")
    (is (= [["a" "30"] ["b" "30"]]
           (rows c (str "SELECT dept, sum(n) + random() * 0 "
                        "FROM ae GROUP BY dept ORDER BY dept")))
        "a volatile sibling runs per output group without becoming a grouping key")
    (is (= [["a" "30"] ["b" "30"]]
           (rows c (str "SELECT dept, random() * 0 + sum(n) "
                        "FROM ae GROUP BY dept ORDER BY dept")))
        "aggregate/scalar order in the AST does not change volatility semantics")))

(deftest corr-resolves-unknown-literals-as-float8
  (with-open [c (jdbc)]
    (seed! c)
    (is (= ["NaN"] (col c 1 "SELECT corr(id, 'NaN') FROM ae")))
    (is (= [nil] (col c 1 "SELECT corr(0.1, 'NaN') FROM ae")))
    (is (= ["NaN"] (col c 1 "SELECT corr('NaN', 'NaN') FROM ae")))))

(deftest derived-tables-materialize-logical-aggregate-projections
  (with-open [c (jdbc)]
    (seed! c)
    (is (= [["61" "60"]]
           (rows c (str "SELECT a.f1, b.f1 "
                        "FROM (SELECT sum(n)+1 AS f1 FROM ae) a, "
                        "     (SELECT sum(n) AS f1 FROM ae) b "
                        "WHERE a.f1 = b.f1 + 1"))))))

(deftest compound-projections-preserve-select-list-order
  (with-open [c (jdbc)]
    (seed! c)
    (with-open [st (.createStatement c)
                rs (.executeQuery
                    st
                    (str "SELECT sum(n)+1 AS after_sum, dept, max(n)-1 AS before_max "
                         "FROM ae GROUP BY dept ORDER BY dept"))]
      (let [md (.getMetaData rs)]
        (is (= ["after_sum" "dept" "before_max"]
               (mapv #(.getColumnLabel md %) (range 1 4)))))
      (is (= [["31" "a" "19"] ["31" "b" "29"]]
             (loop [acc []]
               (if (.next rs)
                 (recur (conj acc (mapv #(.getString rs (int %)) (range 1 4))))
                 acc)))))))

(deftest having-over-an-expression
  (with-open [c (jdbc)]
    (seed! c)
    ;; HAVING was a shape matcher -- aggregate on the left, literal on
    ;; the right -- and silently dropped everything else, which returns
    ;; EVERY group rather than erroring.
    (is (= ["a"] (col c 1 (str "SELECT dept FROM ae GROUP BY dept "
                               "HAVING max(n) > min(n) ORDER BY dept"))))
    (is (= [] (col c 1 (str "SELECT dept FROM ae GROUP BY dept "
                            "HAVING NOT (count(*) > 1) ORDER BY dept"))))
    (is (= ["b"] (col c 1 (str "SELECT dept FROM ae GROUP BY dept "
                               "HAVING round(avg(n),0) > 20 ORDER BY dept"))))
    (is (= ["b"] (col c 1 (str "SELECT dept FROM ae GROUP BY dept "
                               "HAVING dept <> 'a' ORDER BY dept")))
        "a plain grouping column in HAVING, not an aggregate at all")
    (is (= ["a" "b"] (col c 1 (str "SELECT dept FROM ae GROUP BY dept "
                                   "HAVING count(*) BETWEEN 2 AND 2 ORDER BY dept"))))
    (testing "the shapes the matcher did handle still work"
      (is (= [["a" "2"] ["b" "2"]]
             (rows c (str "SELECT dept, count(*) FROM ae GROUP BY dept "
                          "HAVING count(*) > 1 ORDER BY dept"))))
      (is (= ["b"] (col c 1 (str "SELECT dept FROM ae GROUP BY dept "
                                 "HAVING sum(m) > 3.9 ORDER BY dept")))))))

(deftest having-does-not-see-select-aliases
  (with-open [c (jdbc)]
    (seed! c)
    ;; PostgreSQL resolves names in HAVING against the FROM relations
    ;; only -- GROUP BY and ORDER BY are the two clauses that also see
    ;; output names. It answers `column "total" does not exist`, and so
    ;; do we now; the old matcher accepted it.
    (is (thrown-with-msg?
         org.postgresql.util.PSQLException #"(?i)total"
         (col c 1 (str "SELECT dept, sum(n) AS total FROM ae GROUP BY dept "
                       "HAVING total > 1"))))))

(deftest distinct-is-read-by-every-aggregate
  ;; DISTINCT was read by `count` alone -- it has its own
  ;; `filter-count-distinct` -- and silently dropped by every other
  ;; aggregate, because the one test for it compared the RESOLVED,
  ;; namespaced symbol against a bare `'count-distinct` and so was
  ;; never true.
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE ag (v int, g text)")
    (exec! c "INSERT INTO ag VALUES (1,'a'),(2,'a'),(2,'a'),(5,'b')")
    (is (= ["8"] (col c 1 "SELECT sum(DISTINCT v) FROM ag")))
    (is (= ["2.6666666666666667"] (col c 1 "SELECT avg(DISTINCT v) FROM ag")))
    (is (= ["a,b"] (col c 1 "SELECT string_agg(DISTINCT g, ',') FROM ag")))
    (testing "PostgreSQL implements DISTINCT by SORTING, so a collection
              aggregate comes out ascending -- {1,2,5}, not the scan order"
      (is (= ["{1,2,5}"] (col c 1 "SELECT array_agg(DISTINCT v) FROM ag")))
      (is (= ["[1, 2, 5]"] (col c 1 "SELECT json_agg(DISTINCT v) FROM ag")))
      (is (= ["[1, 2, 5]"] (col c 1 "SELECT jsonb_agg(DISTINCT v) FROM ag"))))
    (testing "per GROUP, not per query"
      (is (= [["a" "2" "3" "{1,2}"] ["b" "1" "5" "{5}"]]
             (rows c (str "SELECT g, count(DISTINCT v), sum(DISTINCT v), "
                          "array_agg(DISTINCT v) FROM ag GROUP BY g ORDER BY g")))))
    (testing "a DISTINCT and a non-DISTINCT aggregate in one SELECT.
              This is why it is a wrapper per aggregate and not a
              deduplicated find set: the find set is one per query, so
              one of the two would always be wrong"
      (is (= [["8" "10"]] (rows c "SELECT sum(DISTINCT v), sum(v) FROM ag")))
      (is (= [["2.6666666666666667" "2.5000000000000000"]]
             (rows c "SELECT avg(DISTINCT v), avg(v) FROM ag"))))
    (testing "with FILTER, which PostgreSQL applies BEFORE deduplicating"
      (is (= ["7"] (col c 1 "SELECT sum(DISTINCT v) FILTER (WHERE v > 1) FROM ag"))))
    (testing "with an in-aggregate ORDER BY"
      (is (= ["{5,2,1}"] (col c 1 "SELECT array_agg(DISTINCT v ORDER BY v DESC) FROM ag")))
      (is (= ["b,a"] (col c 1 "SELECT string_agg(DISTINCT g, ',' ORDER BY g DESC) FROM ag"))))
    (testing "and in a larger expression"
      (is (= ["10"] (col c 1 "SELECT sum(DISTINCT v) + count(DISTINCT g) FROM ag"))))))

(deftest bool_or_exists
  ;; `bool_and` and its alias `every` were mapped; `bool_or` was not, so
  ;; it answered `function bool_or(boolean) does not exist`.
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE bo (v int)")
    (exec! c "INSERT INTO bo VALUES (1),(5)")
    (is (= ["t"] (col c 1 "SELECT bool_or(v > 3) FROM bo")))
    (is (= ["f"] (col c 1 "SELECT bool_or(v > 9) FROM bo")))
    (is (= ["t"] (col c 1 "SELECT bool_or(DISTINCT v > 3) FROM bo")))
    (testing "an empty group is NULL, as for bool_and"
      (is (= [nil] (col c 1 "SELECT bool_or(v > 3) FROM bo WHERE false"))))))
