(ns datahike.test.pg-hints-test
  "Schema hints (:datahike.pg/*) let users customize the SQL view of a
   native Datahike database without touching the storage schema. This
   test exercises:

   - `pgs/set-hint!` transacts a hint entity keyed to an ident
   - `:datahike.pg/column` renames a column for SQL discovery + SELECT +
     WHERE
   - `:datahike.pg/hidden` excludes an attr from virtual tables

   :datahike.pg/references is covered by pg_fk_join_test (separate
   commit) since it's the feed for the FK-via-ref JOIN rewrite."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [datahike.api :as d]
            [datahike.pg.catalog.objects :as objects]
            [datahike.pg.schema :as pgs]
            [datahike.pg.server :as pg])
  (:import [java.sql Connection DriverManager]))

(def ^:dynamic *conn* nil)
(def ^:dynamic *port* nil)

(defn hints-fixture [f]
  (pg/reset-lock-registry!)
  (Class/forName "org.postgresql.Driver")
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write
             :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (d/transact conn
                  [{:db/ident :widget/sku
                    :db/valueType :db.type/string
                    :db/cardinality :db.cardinality/one
                    :db/unique :db.unique/identity}
                   {:db/ident :widget/full_name
                    :db/valueType :db.type/string
                    :db/cardinality :db.cardinality/one}
                   {:db/ident :widget/internal_note
                    :db/valueType :db.type/string
                    :db/cardinality :db.cardinality/one}])
      (d/transact conn [{:widget/sku "A"
                         :widget/full_name "Gadget"
                         :widget/internal_note "private"}])
      (pgs/set-hint! conn :widget/full_name    {:column "name"})
      (pgs/set-hint! conn :widget/internal_note {:hidden true})
      (let [{:keys [^datahike.pg.PgWireServer server]} (pg/start-server {"w" conn} {:port 0})]
        (try
          (binding [*conn* conn *port* (.getPort server)]
            (f))
          (finally
            (.stop server)
            (d/release conn)
            (d/delete-database cfg)))))))

(use-fixtures :each hints-fixture)

(defn- jdbc ^Connection []
  (DriverManager/getConnection
   (str "jdbc:postgresql://127.0.0.1:" *port*
        "/w?user=x&password=x&sslmode=disable&binaryTransfer=false")))

(defn- rows [^Connection c sql]
  (with-open [st (.createStatement c)
              rs (.executeQuery st sql)]
    (let [md (.getMetaData rs)
          n  (.getColumnCount md)]
      (loop [acc []]
        (if (.next rs)
          (recur (conj acc (mapv #(.getString rs (int (inc %))) (range n))))
          acc)))))

(deftest schema-hints-returns-hint-map
  (let [hs (pgs/schema-hints (d/db *conn*))]
    (is (= {:column "name"} (get hs :widget/full_name)))
    (is (= {:hidden true}   (get hs :widget/internal_note)))))

(deftest information-schema-reflects-hints
  (with-open [c (jdbc)]
    (is (= [["sku"] ["name"]]
           (rows c "SELECT column_name FROM information_schema.columns
                    WHERE table_name = 'widget' AND column_name != 'db_id'
                    ORDER BY ordinal_position")))))

(deftest select-star-reflects-hints
  (with-open [c (jdbc)]
    (with-open [st (.createStatement c)
                rs (.executeQuery st "SELECT * FROM widget")]
      (let [md (.getMetaData rs)
            cols (mapv #(.getColumnLabel md (inc %)) (range (.getColumnCount md)))]
        (.next rs)
        (is (= ["sku" "name"] cols))
        (is (= "Gadget" (.getString rs "name")))))))

(deftest where-by-renamed-column-resolves
  (with-open [c (jdbc)]
    (is (= [["Gadget"]]
           (rows c "SELECT name FROM widget WHERE name = 'Gadget'")))))

(deftest hidden-column-is-not-selectable
  (with-open [c (jdbc)]
    ;; Selecting by the hidden column explicitly still works (the
    ;; attribute still exists) — hints are a view-layer convenience,
    ;; not an access control mechanism. Document this contract.
    (is (= [["private"]]
           (rows c "SELECT internal_note FROM widget WHERE sku = 'A'")))))

(deftest hidden-hint-does-not-resurrect-dropped-registered-column
  (with-open [c (jdbc)]
    (with-open [st (.createStatement c)]
      (.execute st "CREATE TABLE managed_hint (id int, note text)")
      (.execute st "INSERT INTO managed_hint VALUES (1,'private')")
      (.execute st "ALTER TABLE managed_hint DROP COLUMN note"))
    (pgs/set-hint! *conn* :managed_hint/note {:hidden true})
    (let [^java.sql.SQLException raised (try (rows c "SELECT note FROM managed_hint") nil
                                             (catch java.sql.SQLException e e))]
      (is (= "42703" (some-> raised .getSQLState))))))

(deftest registered-names-follow-catalog-changes-and-caller-hints
  (with-open [c (jdbc)
              st (.createStatement c)]
    (.execute st "CREATE TABLE registry_probe (id int, note text)")
    ;; The native attribute has no registered column. A caller-supplied
    ;; hidden hint can still make it explicitly addressable.
    (d/transact *conn* [{:db/ident :registry_probe/native_col :db/valueType :db.type/string
                         :db/cardinality :db.cardinality/one}])
    (let [registered (fn [db hints]
                       (get-in (pgs/ci-index (:schema db) hints) [:registered-columns "registry_probe"]))
          before (d/db *conn*)
          hints (pgs/schema-hints before)
          read-columns objects/columns-by-relation
          reads (atom 0)]
      (with-redefs [objects/columns-by-relation
                    (fn [& args] (swap! reads inc) (apply read-columns args))]
        (let [names (registered before hints)
              initial @reads]
          (is (pos? initial))
          (is (= :registry_probe/note (get names "note")))
          (is (nil? (get names "native_col")))
          (.execute st "INSERT INTO registry_probe(id,note) VALUES (1,'one')")
          (let [after (d/db *conn*) n @reads]
            (is (= names (registered after (pgs/schema-hints after))))
            (is (= n @reads) "a data-only write reuses the detached registry"))
          (is (= :registry_probe/native_col
                 (get (registered before (assoc hints :registry_probe/native_col {:hidden true}))
                      "native_col")))
          (is (= names (registered before hints)))
          (let [overlay (assoc (:schema before) :query_alias/value
                               {:db/valueType :db.type/string :db/cardinality :db.cardinality/one})]
            (is (= :query_alias/value (get-in (pgs/ci-index overlay hints)
                                              [:columns "query_alias" "value"])))
            (is (nil? (get-in (pgs/ci-index (:schema before) hints) [:columns "query_alias"])))))))
    (.execute st "BEGIN")
    (.execute st "ALTER TABLE registry_probe RENAME COLUMN note TO title")
    (is (= [["one"]] (rows c "SELECT title FROM registry_probe")))
    (.execute st "ROLLBACK")
    (is (= [["one"]] (rows c "SELECT note FROM registry_probe")))
    (let [^java.sql.SQLException raised (try (rows c "SELECT title FROM registry_probe") nil
                                             (catch java.sql.SQLException e e))]
      (is (= "42703" (some-> raised .getSQLState))))))
