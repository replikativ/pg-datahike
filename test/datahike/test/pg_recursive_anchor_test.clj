(ns datahike.test.pg-recursive-anchor-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [datahike.pg.server :as pg]
            [datahike.pg.sql :as sql]
            [datahike.pg.sql.anchor-binding :as anchor]
            [datahike.pg.sql.stmt :as stmt])
  (:import [datahike.pg PgWireServer$QueryHandler]))

(defn- walk [ids]
  (str "  WITH RECURSIVE t AS (SELECT id,parent FROM tree WHERE id IN (" ids ")"
       " UNION SELECT n.id,n.parent FROM tree n JOIN t p ON n.parent=p.id)"
       " SELECT id,parent FROM t ORDER BY id"))

(deftest recognize-only-a-single-plain-int4-list
  (let [single (anchor/literal-list (walk "0"))
        multiple (anchor/literal-list (walk "42, 2147483647, 42"))]
    (is (= #{0} (:values single)))
    (is (= #{42 2147483647} (:values multiple)))
    (is (= (:shape single) (:shape multiple)))
    (doseq [ids ["" "01" "-1" "2147483648" "999999999999999999999" "2.0"
                 "1,NULL" "1::int" "1," "1 2" "1/*x*/,2" "1\u2003,2" "1,\u001f2"
                 "$1" "'24'"]]
      (is (nil? (anchor/literal-list (walk ids))) ids))
    (is (nil? (anchor/literal-list (str (walk "1") " AND x IN (2)"))))
    (is (not= (:shape single) (:shape (anchor/literal-list (str (walk "0") " DESC")))))))

(defn- query [^PgWireServer$QueryHandler handler statement]
  (let [r (.execute handler statement)]
    (is (nil? (.error r)) statement)
    (mapv vec (.rows r))))

(deftest independent-recursive-anchor-values-share-a-translation
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write :keep-history? false :max-string-length 0}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (with-open [h (pg/make-query-handler conn)]
          (query h "CREATE TABLE tree(id int PRIMARY KEY,parent int)")
          (query h "INSERT INTO tree VALUES (1,NULL),(2,1),(3,1),(4,2),(5,NULL),(6,5)")
          (let [compile-plan stmt/bound-working-plan calls (atom 0)]
            (binding [sql/*parse-cache* (java.util.HashMap.)]
              (with-redefs [stmt/bound-working-plan
                            (fn [& args] (swap! calls inc) (apply compile-plan args))]
                (is (= [["2" "1"] ["4" "2"]] (query h (walk "2"))))
                (is (= [["5" nil] ["6" "5"]] (query h (walk "5"))))
                (is (= [["2" "1"] ["4" "2"] ["5" nil] ["6" "5"]]
                       (query h (walk "5,2,2"))))
                (is (some? (.error (.execute ^PgWireServer$QueryHandler h (walk "5\u2003,2")))))
                (is (= [] (query h (walk "2147483647"))))
                (query h "BEGIN")
                (query h "UPDATE tree SET parent=5 WHERE id=4")
                (is (= [["4" "5"] ["5" nil] ["6" "5"]] (query h (walk "5"))))
                (query h "ROLLBACK")
                (is (= [["5" nil] ["6" "5"]] (query h (walk "5"))))
                (is (= 1 @calls))))))
        (finally (d/release conn) (d/delete-database cfg))))))
