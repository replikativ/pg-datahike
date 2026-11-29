(ns datahike.test.pg-whole-row-test
  "Whole-row references: a bare identifier naming a table in scope is a
   COMPOSITE value in PostgreSQL, not a column.

     SELECT t FROM t        ->  (1,a)
     SELECT to_json(t) …    ->  {\"id\":1,\"nm\":\"a\"}
     SELECT row_to_json(t)  ->  {\"id\":1,\"nm\":\"a\"}
     SELECT json_agg(t) …   ->  [{\"id\":1,…}, {\"id\":2,…}]

   `ctx/relation-in-scope?` already exempted the name from the 42703
   unknown-column check, so these parsed — but nothing produced a value,
   so every one of them silently returned NULL. `json_agg(t)` was the
   worst of it: `[null, null]`.

   This is also the shape PostgREST emits on every read, which is why it
   is worth more than its size.

   Expectations captured from PostgreSQL 17."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [datahike.pg PgWireServer$QueryResult]))

(def ^:dynamic ^datahike.pg.PgWireServer$QueryHandler *h* nil)

(defn- fixture [f]
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)}
             :schema-flexibility :write :keep-history? false
             :max-string-length 0}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try (binding [*h* (pg/make-query-handler conn)] (f))
           (finally (d/release conn) (d/delete-database cfg))))))

(use-fixtures :each fixture)

(defn- run [sql] (.execute *h* sql))
(defn- rows [sql] (mapv vec (.-rows ^PgWireServer$QueryResult (run sql))))
(defn- v [sql] (ffirst (rows sql)))
(defn- err [sql] (.-error ^PgWireServer$QueryResult (run sql)))

(defn- seed! []
  (run "CREATE TABLE wr (id int, nm text)")
  (run "INSERT INTO wr VALUES (1,'a'),(2,'b')"))

(deftest whole-row-is-a-composite-not-null
  (seed!)
  (testing "bare table name in the select list"
    (is (= [["(1,a)"] ["(2,b)"]] (rows "SELECT wr FROM wr ORDER BY id"))))

  (testing "through a FROM alias"
    (is (= [["(1,a)"] ["(2,b)"]] (rows "SELECT x FROM wr x ORDER BY id"))))

  (testing "db_id is not a field — PG's whole row has only declared columns"
    (is (= "(1,a)" (v "SELECT wr FROM wr WHERE id = 1")))))

(deftest whole-row-through-the-json-family
  (seed!)
  (testing "to_json / row_to_json render compact objects"
    (is (= [["{\"id\":1,\"nm\":\"a\"}"] ["{\"id\":2,\"nm\":\"b\"}"]]
           (rows "SELECT to_json(wr) FROM wr ORDER BY id")))
    (is (= [["{\"id\":1,\"nm\":\"a\"}"] ["{\"id\":2,\"nm\":\"b\"}"]]
           (rows "SELECT row_to_json(wr) FROM wr ORDER BY id"))))

  (testing "to_jsonb spaces them — the two families differ in punctuation"
    (is (= [["{\"id\": 1, \"nm\": \"a\"}"] ["{\"id\": 2, \"nm\": \"b\"}"]]
           (rows "SELECT to_jsonb(wr) FROM wr ORDER BY id"))))

  (testing "json_agg over whole rows no longer leaks PgRecord internals"
    ;; Was [{":fields": null, ":type-oid": null}, …]: serialize-jsonb
    ;; emitted without normalising, and PgRecord is a defrecord so
    ;; `map?` is true for it.
    (let [s (v "SELECT json_agg(wr) FROM wr")]
      (is (not (re-find #":fields|:type-oid" s)) s)
      (is (re-find #"\"id\"" s) s)
      (is (re-find #"\"nm\"" s) s))))

(deftest array-punctuation-follows-the-family
  (testing "json is compact, jsonb is spaced — for ARRAYS as well as objects"
    (is (= "[1,2]"  (v "SELECT to_json(ARRAY[1,2])")))
    (is (= "[1, 2]" (v "SELECT to_jsonb(ARRAY[1,2])")))))

(deftest a-column-wins-over-the-relation-name
  ;; PostgreSQL resolves a bare identifier as a COLUMN first and only
  ;; then as a relation, so a table with a column of its own name keeps
  ;; the column meaning.
  (run "CREATE TABLE s (s int, other int)")
  (run "INSERT INTO s VALUES (7, 8)")
  (is (= "7" (v "SELECT s FROM s"))))

(deftest row-to-json-requires-a-composite
  (seed!)
  (testing "row_to_json is declared row_to_json(record); PG rejects a scalar"
    (is (re-find #"function row_to_json\(\w+\) does not exist"
                 (or (err "SELECT row_to_json(1)") ""))))
  (testing "to_json takes anyelement and accepts a scalar"
    (is (= "1" (v "SELECT to_json(1)")))))

(deftest the-json-family-keeps-column-order
  ;; composite_to_json walks the tuple descriptor in order (json.c);
  ;; jsonb sorts its keys length-first, then bytewise (jsonb.c). The
  ;; existing table's two columns are both 2 bytes, so the orders
  ;; coincide and hid this: these names tell them apart. Expectations
  ;; are PostgreSQL 17's.
  (run "CREATE TABLE wo (id int, zz int, a int, bbb int, cc int)")
  (run "INSERT INTO wo VALUES (1,2,3,4,5)")
  (testing "the json family emits CREATE TABLE order"
    (is (= "{\"id\":1,\"zz\":2,\"a\":3,\"bbb\":4,\"cc\":5}"
           (v "SELECT row_to_json(wo) FROM wo")))
    (is (= "{\"id\":1,\"zz\":2,\"a\":3,\"bbb\":4,\"cc\":5}"
           (v "SELECT to_json(wo) FROM wo"))))
  (testing "jsonb sorts, length first"
    (is (= "{\"a\": 3, \"cc\": 5, \"id\": 1, \"zz\": 2, \"bbb\": 4}"
           (v "SELECT to_jsonb(wo) FROM wo"))))
  (testing "a derived relation keeps its select-list order"
    (is (= "{\"b\":1,\"aa\":2}" (v "SELECT row_to_json(x) FROM (SELECT 1 AS b, 2 AS aa) x"))))
  (testing "json_agg is the json family's: compact, ordered, and a line
            feed before a composite element (json_agg_transfn)"
    (is (= "[{\"id\":1,\"zz\":2,\"a\":3,\"bbb\":4,\"cc\":5}]"
           (v "SELECT json_agg(w) FROM wo w")))
    (run "INSERT INTO wo VALUES (6,7,8,9,10)")
    ;; ORDER BY inside an aggregate is ignored for a whole-row argument
    ;; (jsonb_agg too), so this asserts the rendering, not the order.
    (let [s (v "SELECT json_agg(w) FROM wo w")]
      (is (re-find #"\}, \n \{" s) s)
      (is (re-find #"\{\"id\":\d+,\"zz\":" s) s))
    (is (= "[1, 6]" (v "SELECT json_agg(id ORDER BY id) FROM wo")))
    (testing "and the ORDER BY is applied, not merely agreed with: the
              json family had no ordered form at all, so this returned
              the scan order and passed only while that order was
              already sorted"
      (run "INSERT INTO wo VALUES (2,0,0,0,0)")
      (is (= "[1, 2, 6]" (v "SELECT json_agg(id ORDER BY id) FROM wo")))
      (is (= "[6, 2, 1]" (v "SELECT json_agg(id ORDER BY id DESC) FROM wo")))
      (is (= "[1, 2, 6]" (v "SELECT jsonb_agg(id ORDER BY id) FROM wo")))
      (is (= "[6, 2, 1]" (v "SELECT jsonb_agg(id ORDER BY id DESC) FROM wo"))))))
