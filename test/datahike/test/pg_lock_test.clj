(ns datahike.test.pg-lock-test
  "Tests for row-level locking (SELECT ... FOR UPDATE) in the pgwire server.

   Covers SKIP LOCKED, NOWAIT, blocking (acquire-or-error), and lock release
   on COMMIT/ROLLBACK. Each handler acts as an independent pgwire session —
   the server-wide lock registry arbitrates between them."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [datahike.pg PgWireServer$QueryHandler PgWireServer$QueryResult]))

(def lock-test-schema
  [{:db/ident       :t/id
    :db/valueType   :db.type/long
    :db/cardinality :db.cardinality/one
    :db/unique      :db.unique/identity}
   {:db/ident       :t/name
    :db/valueType   :db.type/string
    :db/cardinality :db.cardinality/one}])

(def lock-test-data
  [{:t/id 1 :t/name "one"}
   {:t/id 2 :t/name "two"}
   {:t/id 3 :t/name "three"}])

(def ^:dynamic *conn* nil)

(defn lock-test-fixture [f]
  ;; The row-lock registry is server-wide (defonce) so entries from previous
  ;; tests can persist across fixture boundaries. Reset before each test.
  (pg/reset-lock-registry!)
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)} :max-string-length 0
             :schema-flexibility :write}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          _ (d/transact conn lock-test-schema)
          _ (d/transact conn lock-test-data)]
      (try
        (binding [*conn* conn] (f))
        (finally
          (d/release conn)
          (d/delete-database cfg))))))

(use-fixtures :each lock-test-fixture)

(defn- mk-session ^PgWireServer$QueryHandler []
  (pg/make-query-handler *conn*))

(defn- ex [^PgWireServer$QueryHandler handler sql]
  (let [^PgWireServer$QueryResult r (.execute handler sql)]
    {:err (.error r)
     :sqlstate (.sqlstate r)
     :rows (vec (map vec (.rows r)))
     :tag (.commandTag r)}))

(defn- ids [result]
  (set (map (fn [row] (Long/parseLong (first row))) (:rows result))))

;; ============================================================================
;; SKIP LOCKED
;; ============================================================================

(deftest skip-locked-single-session
  (testing "Single session: FOR UPDATE SKIP LOCKED returns all matching rows"
    (let [s (mk-session)]
      (ex s "BEGIN")
      (let [r (ex s "SELECT id FROM t ORDER BY id FOR UPDATE SKIP LOCKED")]
        (is (nil? (:err r)))
        (is (= #{1 2 3} (ids r))))
      (ex s "COMMIT"))))

(deftest skip-locked-cross-session
  (testing "SKIP LOCKED hides rows locked by another session"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1 FOR UPDATE SKIP LOCKED")
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t ORDER BY id FOR UPDATE SKIP LOCKED")]
        (is (nil? (:err r)))
        (is (= #{2 3} (ids r)) "s2 sees only rows not held by s1"))
      (ex s2 "ROLLBACK")
      (ex s1 "COMMIT"))))

(deftest skip-locked-released-on-commit
  (testing "Locks held by s1 are released on COMMIT, visible to s2"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1 FOR UPDATE SKIP LOCKED")
      (ex s1 "COMMIT")
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t ORDER BY id FOR UPDATE SKIP LOCKED")]
        (is (= #{1 2 3} (ids r)) "s2 sees all rows after s1 committed"))
      (ex s2 "ROLLBACK"))))

(deftest skip-locked-released-on-rollback
  (testing "Locks held by s1 are released on ROLLBACK, visible to s2"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1 FOR UPDATE SKIP LOCKED")
      (ex s1 "ROLLBACK")
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t ORDER BY id FOR UPDATE SKIP LOCKED")]
        (is (= #{1 2 3} (ids r))))
      (ex s2 "ROLLBACK"))))

(deftest skip-locked-same-session-reacquire
  (testing "Same session re-locking a row it already holds is a no-op"
    (let [s (mk-session)]
      (ex s "BEGIN")
      (let [r1 (ex s "SELECT id FROM t WHERE id=1 FOR UPDATE SKIP LOCKED")
            r2 (ex s "SELECT id FROM t WHERE id=1 FOR UPDATE SKIP LOCKED")]
        (is (= #{1} (ids r1)))
        (is (= #{1} (ids r2)) "re-acquire in same session still returns the row"))
      (ex s "COMMIT"))))

(deftest update-rebases-after-released-concurrent-holder
  (testing "A later UPDATE rebases after a concurrent holder already committed"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (is (= "UPDATE 1" (:tag (ex s1 "UPDATE t SET name='first' WHERE id=1"))))
      (ex s2 "BEGIN")
      (is (= "UPDATE 1" (:tag (ex s2 "UPDATE t SET name='other' WHERE id=2"))))
      (is (= "COMMIT" (:tag (ex s2 "COMMIT"))))
      ;; s2 released row 2 just before s1's first lock probe. Waiting alone
      ;; therefore cannot reveal the stale snapshot; the post-lock watermark
      ;; check must rebase and rebuild this statement.
      (is (= "UPDATE 1" (:tag (ex s1 "UPDATE t SET name=name || '-second' WHERE id=2"))))
      (is (= "COMMIT" (:tag (ex s1 "COMMIT"))))
      (is (= [["other-second"]] (:rows (ex s1 "SELECT name FROM t WHERE id=2")))))))

(deftest delete-rebases-after-released-concurrent-holder
  (testing "A later DELETE rebases after a concurrent holder already committed"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (is (= "UPDATE 1" (:tag (ex s1 "UPDATE t SET name='first' WHERE id=1"))))
      (ex s2 "BEGIN")
      (is (= "UPDATE 1" (:tag (ex s2 "UPDATE t SET name='other' WHERE id=2"))))
      (is (= "COMMIT" (:tag (ex s2 "COMMIT"))))
      (is (= "DELETE 1" (:tag (ex s1 "DELETE FROM t WHERE id=2"))))
      (is (= "COMMIT" (:tag (ex s1 "COMMIT"))))
      (is (empty? (:rows (ex s1 "SELECT id FROM t WHERE id=2")))))))

;; ============================================================================
;; NOWAIT
;; ============================================================================

(deftest nowait-no-conflict
  (testing "NOWAIT succeeds when no rows are locked by others"
    (let [s (mk-session)]
      (ex s "BEGIN")
      (let [r (ex s "SELECT id FROM t ORDER BY id FOR UPDATE NOWAIT")]
        (is (nil? (:err r)))
        (is (= #{1 2 3} (ids r))))
      (ex s "COMMIT"))))

(deftest nowait-errors-on-conflict
  (testing "NOWAIT raises error when any row held by another session"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1 FOR UPDATE NOWAIT")
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t ORDER BY id FOR UPDATE NOWAIT")]
        (is (some? (:err r)) "s2 should error because s1 holds row 1"))
      (ex s2 "ROLLBACK")
      (ex s1 "COMMIT"))))

(deftest nowait-succeeds-on-disjoint
  (testing "NOWAIT succeeds when holding different rows"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1 FOR UPDATE NOWAIT")
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t WHERE id=2 FOR UPDATE NOWAIT")]
        (is (nil? (:err r)) "s2 should succeed on a different row")
        (is (= #{2} (ids r))))
      (ex s2 "COMMIT")
      (ex s1 "COMMIT"))))

;; ============================================================================
;; FOR NO KEY UPDATE — treated same as FOR UPDATE in A2
;; ============================================================================

(deftest no-key-update-skip-locked
  (testing "FOR NO KEY UPDATE SKIP LOCKED behaves like FOR UPDATE SKIP LOCKED"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1 FOR NO KEY UPDATE SKIP LOCKED")
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t ORDER BY id FOR NO KEY UPDATE SKIP LOCKED")]
        (is (= #{2 3} (ids r))))
      (ex s2 "ROLLBACK")
      (ex s1 "COMMIT"))))

;; ============================================================================
;; Three-way interleavings
;; ============================================================================

(deftest three-sessions-disjoint
  (testing "Three sessions each lock a different row"
    (let [s1 (mk-session) s2 (mk-session) s3 (mk-session)]
      (ex s1 "BEGIN")
      (ex s2 "BEGIN")
      (ex s3 "BEGIN")
      (is (= #{1} (ids (ex s1 "SELECT id FROM t WHERE id=1 FOR UPDATE SKIP LOCKED"))))
      (is (= #{2} (ids (ex s2 "SELECT id FROM t WHERE id=2 FOR UPDATE SKIP LOCKED"))))
      (is (= #{3} (ids (ex s3 "SELECT id FROM t WHERE id=3 FOR UPDATE SKIP LOCKED"))))
      ;; Fourth attempt from any session should see nothing locked
      (is (= #{} (ids (ex s1 "SELECT id FROM t WHERE id IN (2,3) FOR UPDATE SKIP LOCKED"))))
      (ex s1 "COMMIT") (ex s2 "COMMIT") (ex s3 "COMMIT"))))

;; ============================================================================
;; Queries without FOR UPDATE don't touch the registry
;; ============================================================================

(deftest plain-select-does-not-lock
  (testing "SELECT without FOR UPDATE leaves the registry untouched"
    (let [s1 (mk-session)
          s2 (mk-session)]
      (ex s1 "BEGIN")
      (ex s1 "SELECT id FROM t WHERE id=1")   ;; no FOR UPDATE
      (ex s2 "BEGIN")
      (let [r (ex s2 "SELECT id FROM t WHERE id=1 FOR UPDATE NOWAIT")]
        (is (nil? (:err r)) "s2 should not see a lock")
        (is (= #{1} (ids r))))
      (ex s2 "COMMIT")
      (ex s1 "COMMIT"))))

(deftest upsert-holds-conflict-target-until-transaction-end
  (with-open [holder (mk-session)
              peer (mk-session)]
    (is (nil? (:err (ex holder "CREATE TABLE lockprobe(id int PRIMARY KEY, v int)"))))
    (is (nil? (:err (ex holder "INSERT INTO lockprobe VALUES (1,1)"))))
    (doseq [[action returning locks?]
            [["DO NOTHING" [] false]
             ["DO UPDATE SET v=excluded.v WHERE false" [] true]
             ["DO UPDATE SET v=excluded.v WHERE true" [["1"]] true]]]
      (testing action
        (let [probe "SELECT id FROM lockprobe WHERE id=1 FOR UPDATE NOWAIT"]
          (is (nil? (:err (ex holder "BEGIN"))))
          (let [r (ex holder (str "INSERT INTO lockprobe VALUES (1,2) ON CONFLICT(id) "
                                  action " RETURNING id"))]
            (is (nil? (:err r)))
            (is (= returning (:rows r))))
          (is (nil? (:err (ex peer "BEGIN"))))
          (let [r (ex peer probe)]
            (if locks?
              (is (= "55P03" (:sqlstate r)))
              (is (= [["1"]] (:rows r)))))
          (ex peer "ROLLBACK")
          (ex holder "ROLLBACK")
          (is (nil? (:err (ex peer "BEGIN"))))
          (is (= [["1"]] (:rows (ex peer probe))))
          (ex peer "ROLLBACK"))))))

(defn- run-after-holder-commit [holder peer sql]
  (let [waiting (promise)
        acquire @#'pg/acquire-lock!]
    (with-redefs-fn
      {#'pg/acquire-lock! (fn [& args]
                            (let [result (apply acquire args)]
                              (when (= :conflict result) (deliver waiting true))
                              result))}
      (fn []
        (let [r (future (ex peer sql))]
          (is (= true (deref waiting 3000 :timeout)))
          (is (= "COMMIT" (:tag (ex holder "COMMIT"))))
          (deref r 3000 {}))))))

(deftest upsert-rechecks-the-conflict-key-after-a-writer-commits
  (with-open [holder (mk-session)
              peer (mk-session)]
    (is (nil? (:err (ex holder "CREATE TABLE recheck(k int PRIMARY KEY, v int, ticket serial)"))))
    (doseq [[holder-sql expected]
            [["UPDATE recheck SET v=3 WHERE k=1" [["1" "8"]]]
             ["UPDATE recheck SET k=2 WHERE k=1" [["1" "8"] ["2" "1"]]]
             ["DELETE FROM recheck WHERE k=1" [["1" "8"]]]]]
      (testing holder-sql
        (ex holder "DELETE FROM recheck")
        (ex holder "INSERT INTO recheck(k,v,ticket) VALUES(1,1,0)")
        (ex holder "BEGIN")
        (is (nil? (:err (ex holder holder-sql))))
        (ex peer "BEGIN")
        (let [r (run-after-holder-commit
                 holder peer (str "INSERT INTO recheck(k,v) VALUES(1,8) ON CONFLICT(k) "
                                  "DO UPDATE SET v=excluded.v WHERE recheck.v=3 RETURNING v"))]
          (is (= [["8"]] (:rows r)))
          (when (= holder-sql "UPDATE recheck SET k=2 WHERE k=1")
            (is (= [["2"]] (:rows (ex holder "SELECT k FROM recheck WHERE k=2 FOR UPDATE NOWAIT")))))
          (is (= "COMMIT" (:tag (ex peer "COMMIT"))))
          (is (= expected (:rows (ex holder "SELECT k,v FROM recheck ORDER BY k")))))))
    ;; Each source row reserved its omitted default exactly once, even when
    ;; the locked target vanished and arbitration switched to insertion.
    (is (= [["3"]] (:rows (ex peer "SELECT lastval()"))))))

(deftest lock-identity-survives-projection-and-alias
  (with-open [holder (mk-session)
              peer (mk-session)]
    (ex holder "BEGIN")
    (is (= [["one"]] (:rows (ex holder "SELECT x.name FROM t AS x WHERE x.id=1 FOR UPDATE"))))
    (ex peer "BEGIN")
    (is (= [["two"] ["three"]]
           (:rows (ex peer "SELECT name FROM t ORDER BY id FOR UPDATE SKIP LOCKED"))))
    (ex peer "ROLLBACK")
    (ex holder "ROLLBACK")))

(deftest upsert-preserves-repeatable-read-snapshot
  (with-open [holder (mk-session)
              peer (mk-session)]
    (ex holder "CREATE TABLE repeatable(k int PRIMARY KEY, v int)")
    (ex holder "INSERT INTO repeatable VALUES(1,1)")
    (ex peer "BEGIN ISOLATION LEVEL REPEATABLE READ")
    (is (= [["1"]] (:rows (ex peer "SELECT v FROM repeatable WHERE k=1"))))
    (ex holder "BEGIN")
    (is (= "UPDATE 1" (:tag (ex holder "UPDATE repeatable SET v=3 WHERE k=1"))))
    (is (= "COMMIT" (:tag (ex holder "COMMIT"))))
    (is (= "40001" (:sqlstate (ex peer (str "INSERT INTO repeatable VALUES(1,8) "
                                            "ON CONFLICT(k) DO UPDATE SET v=excluded.v")))))
    (ex peer "ROLLBACK")))

(deftest lock-demand-and-statement-lifetime
  (with-open [holder (mk-session)
              peer (mk-session)]
    (let [ordered "SELECT name FROM t ORDER BY id "
          probe #(ex peer (str ordered "FOR UPDATE SKIP LOCKED"))]
      (is (= [["one"]] (:rows (ex holder (str ordered "LIMIT 1 FOR UPDATE")))))
      (is (= [["one"] ["two"] ["three"]] (:rows (probe))))
      (ex holder "BEGIN")
      (is (empty? (:rows (ex holder (str ordered "LIMIT 0 OFFSET 1 FOR UPDATE")))))
      (is (= [["one"] ["two"] ["three"]] (:rows (probe))))
      (is (= [["two"]] (:rows (ex holder (str ordered "LIMIT 1 OFFSET 1 FOR UPDATE")))))
      (is (= [["three"]] (:rows (probe))))
      (is (= [["three"]]
             (:rows (ex peer (str ordered "LIMIT 1 FOR UPDATE SKIP LOCKED")))))
      (ex holder "ROLLBACK")
      (ex holder "CREATE TABLE dest(v text)")
      (is (= "INSERT 0 1"
             (:tag (ex holder (str "INSERT INTO dest(v) " ordered "LIMIT 1 FOR UPDATE")))))
      (is (= [["one"]] (:rows (ex holder "SELECT v FROM dest"))))
      (is (= [["one"] ["two"] ["three"]] (:rows (probe)))))))

(deftest upsert-reads-unrelated-tables-at-statement-snapshot
  (with-open [holder (mk-session)
              peer (mk-session)]
    (ex holder "CREATE TABLE target(k int PRIMARY KEY, v int)")
    (ex holder "CREATE TABLE setting(n int)")
    (ex holder "INSERT INTO target VALUES (1,1)")
    (ex holder "INSERT INTO setting VALUES (5)")
    (ex holder "BEGIN")
    (ex holder "UPDATE target SET v=3 WHERE k=1")
    (ex holder "UPDATE setting SET n=9")
    (ex peer "BEGIN")
    (let [r (run-after-holder-commit
             holder peer (str "INSERT INTO target VALUES (1,8) ON CONFLICT(k) "
                              "DO UPDATE SET v=(SELECT n FROM setting) "
                              "WHERE target.v=3 RETURNING v"))]
      (is (= [["5"]] (:rows r)))
      (is (= "COMMIT" (:tag (ex peer "COMMIT")))))))

(deftest locking-insert-source-preserves-projection-and-writer-hook
  (with-open [session (mk-session)]
    (ex session "CREATE SEQUENCE src_seq")
    (ex session "CREATE TABLE dst(k int PRIMARY KEY,n bigint)")
    (ex session "INSERT INTO dst VALUES(1,0)")
    (is (= "23505" (:sqlstate
                    (ex session (str "INSERT INTO dst(k,n) "
                                     "SELECT id,nextval('src_seq') FROM t ORDER BY id FOR UPDATE")))))
    (is (= [["1"]] (:rows (ex session "SELECT lastval()"))))
    (with-open [holder (mk-session)]
      (ex holder "BEGIN")
      (ex holder "SELECT id FROM t WHERE id=2 FOR UPDATE")
      (is (= "23505" (:sqlstate
                      (ex session (str "INSERT INTO dst(k,n) "
                                       "SELECT id,nextval('src_seq') FROM t ORDER BY id FOR UPDATE NOWAIT")))))
      (is (= [["2"]] (:rows (ex session "SELECT lastval()"))))
      (is (= "23505" (:sqlstate
                      (ex session (str "INSERT INTO dst(k,n) SELECT x.id,"
                                       "(SELECT max(y.id) FROM t y WHERE y.id=x.id) FROM t x "
                                       "ORDER BY x.id FOR UPDATE NOWAIT")))))
      (ex holder "ROLLBACK"))
    (let [wrapped (atom 0)]
      (with-open [h (pg/make-query-handler *conn* {:tx-wrap (fn [ops] (swap! wrapped inc) ops)})]
        (is (= "INSERT 0 1" (:tag (ex h "INSERT INTO dst(k,n) SELECT id,0 FROM t WHERE id=2 FOR UPDATE"))))
        (is (pos? @wrapped))))))

(deftest repeatable-read-detects-embedded-noop-update-returning
  (with-open [a (mk-session)
              b (mk-session)
              wrapped (pg/make-query-handler *conn*
                                             {:tx-wrap (fn [ops] [[:db.fn/call (fn [_ data] data) ops]])})]
    (doseq [[writer assignment] [[b "name = name"] [wrapped "name = NULL"]]]
      (testing assignment
        (when (= assignment "name = NULL")
          (is (= "UPDATE 1" (:tag (ex b "UPDATE t SET name = NULL WHERE id = 1")))))
        (is (= "BEGIN" (:tag (ex a "BEGIN ISOLATION LEVEL REPEATABLE READ"))))
        (is (= [["1"]] (:rows (ex a "SELECT id FROM t WHERE id = 1"))))
        (let [result (ex writer (str "UPDATE t SET " assignment " WHERE id = 1 RETURNING id"))]
          (is (= "UPDATE 1" (:tag result)))
          (is (= [["1"]] (:rows result))))
        (is (= "40001" (:sqlstate (ex a "DELETE FROM t WHERE id = 1 RETURNING id"))))
        (is (= "ROLLBACK" (:tag (ex a "ROLLBACK"))))))))

(deftest statement-error-releases-locks-before-client-rollback
  (with-open [a (mk-session) b (mk-session)]
    (doseq [savepoint? [false true]]
      (let [lock-row (fn [^PgWireServer$QueryHandler s id]
                       (ex s (str "SELECT id FROM t WHERE id=" id " FOR UPDATE NOWAIT")))
            probe-row (fn [id]
                        (ex b "BEGIN")
                        (let [result (lock-row b id)]
                          (ex b "ROLLBACK")
                          (:sqlstate result)))]
        (is (nil? (:err (ex a "BEGIN"))))
        (is (nil? (:err (lock-row a 1))))
        (is (nil? (:err (ex a "SELECT pg_advisory_xact_lock(101)"))))
        (is (nil? (:err (ex a "SELECT pg_advisory_lock(103)"))))
        (when savepoint?
          (is (nil? (:err (ex a "SAVEPOINT s")))))
        (is (nil? (:err (lock-row a 2))))
        (is (nil? (:err (ex a "SELECT pg_advisory_xact_lock(102)"))))
        (is (= "22012" (:sqlstate (ex a "SELECT 1/0"))))
        (is (= "25P02" (:sqlstate (ex a "SELECT 1"))))
        (is (= (when savepoint? "55P03") (probe-row 1)))
        (is (nil? (probe-row 2)))
        (ex b "BEGIN")
        (doseq [[key available?] [[101 (not savepoint?)] [102 true] [103 false]]]
          (is (= [[(if available? "t" "f")]]
                 (:rows (ex b (str "SELECT pg_try_advisory_xact_lock(" key ")"))))))
        (ex b "ROLLBACK")
        (when savepoint?
          (is (nil? (:err (ex a "ROLLBACK TO s"))))
          (is (nil? (:err (lock-row a 2))))
          (is (= "55P03" (probe-row 2))))
        (ex a "ROLLBACK")
        (is (= [["t"]] (:rows (ex a "SELECT pg_advisory_unlock(103)"))))))))

(deftest repeatable-read-key-share-tests-key-versions
  (with-open [reader (mk-session) writer (mk-session)]
    (doseq [[write conflict?]
            [["UPDATE t SET name='other' WHERE id=1" false]
             ["UPDATE t SET id=id WHERE id=1" false]
             ["UPDATE t SET id=10 WHERE id=1" true]
             ["DELETE FROM t WHERE id=1" true]]]
      (testing write
        (is (= "BEGIN" (:tag (ex reader "BEGIN ISOLATION LEVEL REPEATABLE READ"))))
        (let [before (:rows (ex reader "SELECT id,name FROM t WHERE id=1"))]
          (is (= 1 (count before)))
          (is (nil? (:err (ex writer write))))
          (let [locked (ex reader "SELECT id,name FROM t WHERE id=1 FOR KEY SHARE NOWAIT")]
            (if conflict?
              (is (= "40001" (:sqlstate locked)))
              (is (= before (:rows locked))))))
        (is (= "ROLLBACK" (:tag (ex reader "ROLLBACK"))))
        (when conflict?
          (ex writer "DELETE FROM t WHERE id=10")
          (is (nil? (:err (ex writer "INSERT INTO t VALUES (1,'restored')")))))))))

(deftest key-share-rejects-a-restored-unique-key
  (with-open [reader (mk-session) writer (mk-session)]
    (is (nil? (:err (ex writer "CREATE TABLE key_changes(id integer PRIMARY KEY, u integer UNIQUE)"))))
    (is (nil? (:err (ex writer "INSERT INTO key_changes VALUES(1,NULL)"))))
    (doseq [initial ["NULL" "5"]
            single-commit? [true false]]
      (testing (str "unique key " initial ", one writer transaction " single-commit?)
        (is (nil? (:err (ex writer (str "UPDATE key_changes SET u=" initial)))))
        (ex reader "BEGIN ISOLATION LEVEL REPEATABLE READ")
        (is (= [["1"]] (:rows (ex reader "SELECT id FROM key_changes"))))
        (when single-commit? (ex writer "BEGIN"))
        (is (nil? (:err (ex writer "UPDATE key_changes SET u=10"))))
        (is (nil? (:err (ex writer (str "UPDATE key_changes SET u=" initial)))))
        (when single-commit? (is (= "COMMIT" (:tag (ex writer "COMMIT")))))
        (is (= "40001" (:sqlstate (ex reader "SELECT id FROM key_changes FOR KEY SHARE NOWAIT"))))
        (is (= "ROLLBACK" (:tag (ex reader "ROLLBACK"))))))))
