(ns datahike.pg.read-view
  "The applied row facts of a private SQL buffer, for READ COMMITTED reads.
   Each published DML statement contributes its immutable report datoms.
   The journal grows with staged row changes and shares report vectors
   across savepoints. A mixed buffer is usable only while the recorded
   operation count covers it. Never infer missing facts by rerunning SQL."
  (:require [datahike.api :as d]
            [datahike.constants :as constants]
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

(defrecord PointView [base parsed plan changes full])

(defn point-plan
  "Recognize the lowered integer-key equality, row marker and single scalar
   projection. Only this exact query can consume the row-local facts."
  [{:keys [query in-args declared-param-oids]} schema]
  (let [[seek marker projection] (:where query)]
    (when (and (vector? seek) (vector? marker) (vector? projection))
      (let [[eid attr key-var] seek
            [get-value result] projection
            col (when (seq? get-value) (nth get-value 3 nil))
            [db-var param _] (:in query)]
        (when (and (qualified-keyword? attr) (qualified-keyword? col)
                   (= (namespace attr) (namespace col))
                   (:db/unique (get schema attr))
                   (= :db.type/long (:db/valueType (get schema attr)) (:db/valueType (get schema col)))
                   (= :db.cardinality/one (:db/cardinality (get schema col)))
                   (not (:db/unique (get schema col)))
                   (contains? #{20 21 23} (get declared-param-oids 1))
                   (= [{:idx 1}
                       {:idx 1 :datahike.pg.sql.params/coercion [:seek-key :db.type/long]}]
                      (mapv #(when (map? %) (into {} %)) in-args))
                   (every? symbol? [eid key-var result param])
                   (= 4 (count (set [eid key-var result param])))
                   (= query {:find [result] :in ['$ param key-var]
                             :where [[eid attr key-var]
                                     [eid (keyword (namespace attr) "db-row-exists") true]
                                     [(list 'get-else db-var eid col :__null__) result]]}))
          {:key attr :marker (second marker) :column col})))))

(defn column-changes
  "Index one frozen buffer on demand. Key changes, private entities and
   updates with effects outside the projected scalar use the full view."
  [buffer spec column]
  (when-not (dbu/tuple-source? spec column)
    (let [{::keys [reports base-eid]} (meta buffer)]
      (reduce
       (fn [changes report]
         (let [next-changes
               (reduce (fn [changes ^datahike.datom.Datom datom]
                         (let [eid (.-e datom)]
                           (cond
                             (>= eid constants/tx0) changes
                             (and (<= eid (long base-eid))
                                  (= column (dbu/attr-ident spec (.-a datom))))
                             (assoc-in changes [eid (.-v datom)] (:added datom))
                             :else (reduced nil))))
                       changes report)]
           (or next-changes (reduced nil))))
       {} reports))))

(defn point-rows
  "Apply the same final retractions and assertions as materialize to
   the requested cardinality-one value on the portal's committed basis."
  [{:keys [base plan changes]} key-value]
  (let [{:keys [key marker column]} plan
        eid (when (integer? key-value) (:e (first (d/datoms base :avet key key-value))))]
    (if (and eid (seq (d/datoms base :eavt eid marker true)))
      (let [delta (get changes eid)
            assertion (some (fn [[v added?]] (when added? v)) delta)
            committed (:v (first (d/datoms base :eavt eid column)))]
        [[(or assertion (when-not (contains? delta committed) committed) :__null__)]])
      [])))
