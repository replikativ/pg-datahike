(ns datahike.test.pg-join-scaling-test
  "Equi-join translation shape + scaling guard.

   Inner equi-joins must compile to shared-variable data patterns
   (hash-joinable, O(n)) — not get-else bindings plus an equality
   predicate, which the engine executes as a cross product (O(n²) time
   and heap; an 8k-row self-join OOMed a 2 GB heap before the fix).
   The shape assertions are deterministic; the timing check is a
   coarse backstop with a ~50× margin over the fixed implementation so
   CI noise can't flake it, while the quadratic regression (~2.5 s at
   this size, growing 4× per doubling) trips it reliably."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.db.interface :as dbi]
            [datahike.pg.server :as pg]
            [datahike.pg.sql.stmt :as stmt]
            [datahike.query.resource :as resource])
  (:import [datahike.pg PgWireServer$QueryHandler]
           [net.sf.jsqlparser.parser CCJSqlParserUtil]))

(defn- with-n-rows [n f]
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write
             :keep-history? false}
        _ (d/create-database cfg)
        conn (d/connect cfg)
        h (pg/make-query-handler conn {})]
    (try
      (.execute h "CREATE TABLE sj(id INTEGER, grp INTEGER)")
      (doseq [batch (partition-all 2000 (range n))]
        (.execute h (str "INSERT INTO sj(id,grp) VALUES "
                         (str/join ","
                                   (map #(str "(" % "," (mod % 100) ")") batch)))))
      (f conn h)
      (finally
        (d/release conn)
        (d/delete-database cfg)))))

(defn- data-pattern? [c]
  (and (vector? c) (= 3 (count c)) (symbol? (first c)) (keyword? (second c))))

(deftest equi-join-compiles-to-shared-var-patterns
  (with-n-rows 10
    (fn [conn _]
      (let [q (-> (CCJSqlParserUtil/parse
                   "SELECT count(*) FROM sj a JOIN sj b ON a.id = b.id")
                  (stmt/translate-select (dbi/-schema (d/db conn)) (d/db conn))
                  :query)
            patterns (filter data-pattern? (:where q))
            id-patterns (filter #(= :sj/id (second %)) patterns)]
        (testing "both sides bind :sj/id via plain patterns sharing one var"
          (is (= 2 (count id-patterns)) (pr-str (:where q)))
          (is (= 1 (count (distinct (map #(nth % 2) id-patterns))))
              (pr-str id-patterns)))
        (testing "no equality predicate between two get-else vars remains"
          (is (not-any? (fn [c]
                          (and (vector? c) (= 1 (count c))
                               (seq? (first c)) (= '= (ffirst c))))
                        (:where q))
              (pr-str (:where q))))))))

(deftest where-constant-compiles-to-value-bound-pattern
  (with-n-rows 10
    (fn [conn _]
      (let [q (-> (CCJSqlParserUtil/parse "SELECT grp FROM sj WHERE id = 7")
                  (stmt/translate-select (dbi/-schema (d/db conn)) (d/db conn))
                  :query)]
        (is (some #(and (data-pattern? %) (= :sj/id (second %)) (= 7 (nth % 2)))
                  (:where q))
            (pr-str (:where q)))))))

(deftest self-join-scales-linearly
  (with-n-rows 4000
    (fn [_ ^PgWireServer$QueryHandler h]
      (let [t0 (System/nanoTime)
            r (.execute h "SELECT count(*) FROM sj a JOIN sj b ON a.id = b.id")
            ms (/ (- (System/nanoTime) t0) 1e6)]
        (is (nil? (.error r)))
        (is (= [["4000"]] (mapv vec (.rows r))))
        (is (< ms 1500)
            (format "4k self-join took %.0f ms — quadratic regression?" ms))))))

(deftest disjunctive-self-join-uses-integer-keys
  (with-n-rows 220
    (fn [conn ^PgWireServer$QueryHandler h]
      (let [sql (str "SELECT count(*) FROM sj a, sj b WHERE "
                     "b.grp = a.grp OR b.grp = a.id OR b.id = a.grp")
            db (d/db conn)
            {:keys [query]} (stmt/translate-select (CCJSqlParserUtil/parse sql)
                                                   (dbi/-schema db) db)
            rows (mapv (fn [id] [id (mod id 100)]) (range 220))
            expected (count (for [[a x] rows, [b y] rows
                                  :when (or (= y x) (= y a) (= b x))]
                              [a b]))]
        (is (some #(and (seq? %) (= 'or-join (first %))
                        (every? (fn [arm] (every? data-pattern? (rest arm))) (drop 2 %)))
                  (:where query))
            (pr-str (:where query)))
        (binding [resource/*max-intermediate-slots* 10000]
          (let [r (.execute h sql)]
            (is (nil? (.error r)) (.error r))
            (is (= [[(str expected)]] (mapv vec (.rows r)))))
          (is (= "54000" (.sqlstate (.execute h "SELECT a.id, b.id FROM sj a CROSS JOIN sj b"))))
          (is (= [["42"]] (mapv vec (.rows (.execute h "SELECT 42"))))))))))

(deftest disjunctive-equality-keeps-row-pairs-and-excludes-null-matches
  (with-n-rows 4
    (fn [_ ^PgWireServer$QueryHandler h]
      (is (nil? (.error (.execute h "INSERT INTO sj VALUES (1,NULL), (1,NULL), (99,NULL), (20,2)"))))
      (let [r (.execute h (str "SELECT a.id,b.id FROM sj a CROSS JOIN sj b WHERE "
                               "a.id=b.id OR a.id=b.grp OR a.grp=b.id"))]
        (is (nil? (.error r)) (.error r))
        (is (= {["0" "0"] 1 ["1" "1"] 9 ["2" "2"] 1 ["3" "3"] 1
                ["99" "99"] 1 ["20" "20"] 1 ["2" "20"] 1 ["20" "2"] 1}
               (frequencies (map vec (.rows r)))))))))
