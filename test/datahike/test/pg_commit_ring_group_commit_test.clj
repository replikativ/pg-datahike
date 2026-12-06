(ns datahike.test.pg-commit-ring-group-commit-test
  "Reproduction: the commit ring reports a gap for transactions that
   Datahike's writer committed together as one group.

   The writer applies queued transactions one after another in memory and
   then writes them in one durable commit. Each report keeps its own
   `:db-before`, but every report's `:db-after` is the head of the whole
   group (datahike `writer.cljc`, \"making every :db-after the head that
   actually landed\"). `transact-recorded!` records each transaction as
   `prev = (:max-tx db-before)`, `max = (:max-tx db-after)`. For a group of
   two it records [10 12] and [11 12], which do not chain, so
   `ring-write-eas` answers ::gap for any window that contains the group.
   A COMMIT whose window holds a gap is refused with 40001
   (`commit-tx-buffer!`'s `(= ::gap their-eas) true`), although nothing
   overlapped.

   Group commits happen whenever transactions queue at the writer while a
   commit is in flight. SQL COMMITs are serialized by `commit-check-lock`,
   but `nextval!`, DDL and other direct `transact-recorded!` callers are
   not, so they can share a group with a COMMIT."
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [datahike.pg PgWireServer$QueryHandler PgWireServer$QueryResult]))

(def ^:private ring #'pg/recent-commit-writes)
(def ^:private transact-recorded! #'pg/transact-recorded!)
(def ^:private coverage #'pg/ring-write-eas)
(def ^:private ring-key #'pg/db-ring-key)

(defn- file-config [dir]
  {:store {:backend :file :path dir :id (random-uuid)}
   :schema-flexibility :write
   :keep-history? true})

(defn- concurrent-round!
  "Update each of `eids` from its own thread at once. Returns the reports."
  [conn eids round]
  (let [start (promise)
        futs (mapv (fn [e]
                     (future
                       @start
                       (transact-recorded! conn [[:db/add e :x/v (+ (* 1000 round) e)]])))
                   eids)]
    (deliver start true)
    (mapv deref futs)))

(deftest batched-transactions-break-the-ring-chain
  (let [dir (str "target/pg-ring-group-" (random-uuid))
        cfg (file-config dir)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (d/transact conn [{:db/ident :x/v :db/valueType :db.type/long
                           :db/cardinality :db.cardinality/one}])
        (d/transact conn (mapv (fn [i] {:x/v i}) (range 16)))
        (let [eids (vec (sort (d/q '[:find [?e ...] :where [?e :x/v]] (d/db conn))))]
          (reset! @ring clojure.lang.PersistentQueue/EMPTY)
          ;; Try a few rounds until the writer actually groups two
          ;; transactions; on a fast store it may not on the first try.
          (loop [round 0]
            (let [begin (:max-tx (d/db conn))
                  reports (concurrent-round! conn eids round)
                  end (:max-tx (d/db conn))
                  groups (group-by #(:max-tx (:db-after %)) reports)
                  batched (some (fn [[_ rs]] (when (> (count rs) 1) rs)) groups)]
              (if (and (nil? batched) (< round 20))
                (recur (inc round))
                (do
                  (is (some? batched)
                      "the writer grouped at least two concurrent transactions")
                  (when batched
                    (testing "Datahike: batched reports share :db-after but not :db-before"
                      (is (apply = (map #(:max-tx (:db-after %)) batched)))
                      (is (apply distinct? (map #(:max-tx (:db-before %)) batched))))
                    (testing "pg-datahike: the ring covers a window of ordinary, recorded commits"
                      (is (not= ::pg/gap (@coverage (@ring-key (d/db conn)) begin end))
                          (str "window (" begin ", " end "] holds only recorded, disjoint commits, "
                               "but the ring reports a gap, so a COMMIT spanning it gets 40001. "
                               "Groups: " (into (sorted-map)
                                                (map (fn [[k rs]]
                                                       [k (mapv #(:max-tx (:db-before %)) rs)]))
                                                groups))))))))))
        (finally
          (d/release conn)
          (d/delete-database cfg))))))

(defn- exec! [^PgWireServer$QueryHandler h sql]
  (.execute h sql))

(defn- sqlstate [^PgWireServer$QueryResult r]
  (when (.error r) (.sqlstate r)))

(defn- commit-outcomes
  "Run 5 attempts of: A begins and updates row 1; the other sessions run
   autocommit UPDATEs on rows 2..9 (concurrently or one after another);
   A commits. Returns A's sqlstate per attempt (nil = committed)."
  [concurrent?]
  (pg/reset-lock-registry!)
  (let [dir (str "target/pg-ring-group-" (random-uuid))
        cfg {:store {:backend :file :path dir :id (random-uuid)}
             :max-string-length 0
             :schema-flexibility :write
             :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (let [setup (pg/make-query-handler conn)]
          (doseq [sql ["CREATE TABLE t (id int PRIMARY KEY, v int)"
                       "INSERT INTO t VALUES (1, 0), (2, 0), (3, 0), (4, 0), (5, 0), (6, 0), (7, 0), (8, 0), (9, 0)"]]
            (exec! setup sql)))
        (vec
         (for [attempt (range 5)]
           (let [a (pg/make-query-handler conn)
                 _ (exec! a "BEGIN")
                 _ (exec! a (str "UPDATE t SET v = " (inc attempt) " WHERE id = 1"))
                 others (repeatedly 8 #(pg/make-query-handler conn))
                 work (fn [h row]
                        (dotimes [i 20]
                          (exec! h (str "UPDATE t SET v = " i " WHERE id = " row))))]
             (if concurrent?
               (let [start (promise)
                     futs (mapv (fn [h row] (future @start (work h row))) others (range 2 10))]
                 (deliver start true)
                 (run! deref futs))
               (doall (map work others (range 2 10))))
             (sqlstate (exec! a "COMMIT")))))
        (finally
          (d/release conn)
          (d/delete-database cfg))))))

(deftest control-sequential-autocommit-updates-commit-cleanly
  ;; Same workload with the other sessions one after another: the writer
  ;; has nothing to group, the ring chains, and A commits.
  (is (every? nil? (commit-outcomes false))))

(deftest grouped-autocommit-updates-make-an-unrelated-commit-fail
  (let [outcomes (commit-outcomes true)]
    (is (every? nil? outcomes)
        (str "a COMMIT that overlaps nothing must succeed; per attempt: " outcomes))))
