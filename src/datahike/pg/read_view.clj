(ns datahike.pg.read-view
  "The applied row facts of a private SQL buffer, for READ COMMITTED reads.
   Each published DML statement contributes its immutable report datoms.
   The journal grows with staged row changes and shares report vectors
   across savepoints. A mixed buffer is usable only while the recorded
   operation count covers it. Never infer missing facts by rerunning SQL."
  (:require [datahike.constants :as constants]
            [datahike.core :as dc]
            [datahike.db.utils :as dbu]))

(def untracked-buffer (with-meta [] {::untracked true}))

(defn covered? [buffer]
  (= (count buffer) (::count (meta buffer))))

(defn append-report [buffer operations report]
  (let [next-buffer (into buffer operations)]
    (if (and (not (::untracked (meta buffer))) (or (empty? buffer) (covered? buffer)))
      (vary-meta next-buffer
                 (fn [m]
                   (-> m
                       (assoc ::count (count next-buffer)
                              ::base-eid (or (::base-eid m) (:max-eid (:db-before report))))
                       (update ::reports (fnil conj []) (:tx-data report)))))
      next-buffer)))

(defn rebased [buffer report]
  ;; A validated write rebase assigns fresh EIDs. Its report describes the
  ;; whole buffer on that basis, superseding the individual old reports.
  (if (covered? buffer)
    (append-report [] buffer report)
    buffer))

(defn materialize
  "Project recorded row changes onto the latest committed DB. Read only
   facts actually produced by the statements, without invoking their SQL or
   transaction functions. Private entities, including reference targets,
   get fresh IDs so a peer's insert can reuse their speculative numbers."
  [base buffer spec]
  (let [{::keys [reports base-eid]} (meta buffer)
        id (fn [eid] (if (> (long eid) (long base-eid)) (str "read-view-" eid) eid))
        facts (reduce (fn [m report]
                        (reduce (fn [m ^datahike.datom.Datom d]
                                  (let [a (dbu/attr-ident spec (.-a d))]
                                    ;; Datahike derives composite tuples from
                                    ;; their components and forbids direct writes.
                                    (if (or (>= (.-e d) constants/tx0)
                                            (:db/tupleAttrs (get (:schema spec) a)))
                                      m
                                      (assoc m [(.-e d) a (.-v d)] (:added d)))))
                                m report))
                      {} reports)
        ops (reduce-kv
             (fn [out [e a v] asserted?]
               (cond
                 asserted? (update out :add conj [:db/add (id e) a (if (dbu/ref? spec a) (id v) v)])
                 ;; A final retraction for a newly allocated entity/value
                 ;; has no corresponding fact in the committed database.
                 (or (> (long e) (long base-eid))
                     (and (dbu/ref? spec a) (> (long v) (long base-eid)))) out
                 :else (update out :remove conj [:db/retract e a v])))
             {:remove [] :add []} facts)]
    (if (or (seq (:remove ops)) (seq (:add ops)))
      (vary-meta (:db-after (dc/with base (into (:remove ops) (:add ops))))
                 assoc ::basis-tx (:max-tx base) ::base-eid (:max-eid base))
      base)))
