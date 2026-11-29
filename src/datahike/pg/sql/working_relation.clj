(ns datahike.pg.sql.working-relation
  "A recursive UNION over a physical child relation and typed parent tuples."
  (:require [datahike.api :as d]
            [datahike.pg.sql.expr :as expr]
            [datahike.pg.sql.fns :as fns]
            [datahike.pg.schema :as pgs]
            [datahike.pg.sql.derived :as derived]
            [datahike.pg.sql.params :as params]
            [datahike.pg.types :as types])
  (:import [net.sf.jsqlparser.schema Column Table]
           [net.sf.jsqlparser.expression JsonExpression LongValue StringValue]
           [net.sf.jsqlparser.expression.operators.conditional AndExpression]
           [net.sf.jsqlparser.expression.operators.relational EqualsTo InExpression IsBooleanExpression ParenthesedExpressionList]
           [net.sf.jsqlparser.statement.select Join OrderByElement PlainSelect SelectItem]))

(defn- plain-column? [e]
  (and (instance? Column e) (derived/local-column? e)
       (not (expr/bare-session-value-column? e))))

(defn- physical-projection? [e]
  (or (plain-column? e)
      (and (instance? JsonExpression e)
           (plain-column? (.getExpression ^JsonExpression e))
           (= ["->>"] (mapv str (.getOperators ^JsonExpression e)))
           (every? #(instance? StringValue %) (.getIdents ^JsonExpression e)))))

(defn- operand? [e]
  (or (plain-column? e) (instance? StringValue e) (instance? LongValue e)
      (when-let [args (derived/plain-call-args e #{"coalesce"})]
        (and (= 2 (count args)) (plain-column? (first args)) (instance? StringValue (second args))))))

(defn- row-filter? [e]
  (cond
    (nil? e) true
    (instance? ParenthesedExpressionList e)
    (and (= 1 (count e)) (row-filter? (first e)))
    (instance? AndExpression e)
    (and (row-filter? (.getLeftExpression ^AndExpression e))
         (row-filter? (.getRightExpression ^AndExpression e)))
    (instance? EqualsTo e)
    (and (operand? (.getLeftExpression ^EqualsTo e)) (operand? (.getRightExpression ^EqualsTo e)))
    (instance? IsBooleanExpression e)
    (let [value (.getLeftExpression ^IsBooleanExpression e)]
      (plain-column? (if (and (instance? ParenthesedExpressionList value) (= 1 (count value)))
                       (first value) value)))
    (instance? InExpression e)
    (let [rhs (.getRightExpression ^InExpression e)]
      (and (plain-column? (.getLeftExpression ^InExpression e))
           (instance? ParenthesedExpressionList rhs) (every? #(instance? LongValue %) rhs)))
    :else false))

(defn- table-name [t]
  (when (and (instance? Table t) (nil? (.getSchemaName ^Table t))
             (empty? (some-> (.getAlias ^Table t) .getAliasColumns))
             (nil? (.getPivot ^Table t)) (nil? (.getUnPivot ^Table t))
             (nil? (.getSampleClause ^Table t)) (nil? (.getIndexHint ^Table t))
             (nil? (.getSqlServerHints ^Table t)))
    (params/unquote-ident (.getName ^Table t))))

(defn shape? [^PlainSelect outer cte ^PlainSelect anchor ^PlainSelect step]
  (let [joins (.getJoins step)
        ^Join j (first joins)]
    (and (= 1 (count (.getWithItemsList outer)))
         (derived/plain-shape? outer :ordered-consumer)
         (nil? (.getWhere outer)) (empty? (.getJoins outer))
         (= cte (table-name (.getFromItem outer)))
         (seq (.getOrderByElements outer))
         (every? #(plain-column? (.getExpression ^OrderByElement %)) (.getOrderByElements outer))
         (every? #(and (nil? (.getAlias ^SelectItem %))
                       (plain-column? (.getExpression ^SelectItem %))) (.getSelectItems outer))
         (derived/plain-shape? anchor) (derived/plain-shape? step)
         (some? (table-name (.getFromItem anchor)))
         (= (table-name (.getFromItem anchor)) (table-name (.getFromItem step)))
         (empty? (.getJoins anchor))
         (= 1 (count joins)) (derived/unmodified-join? j)
         (= cte (table-name (.getRightItem j)))
         (= 1 (count (.getOnExpressions j))) (instance? EqualsTo (first (.getOnExpressions j)))
         (every? #(physical-projection? (.getExpression ^SelectItem %))
                 (concat (.getSelectItems anchor) (.getSelectItems step)))
         (row-filter? (.getWhere anchor)) (row-filter? (.getWhere step)))))

(defn- parent-slot [eid columns clause]
  (when (and (vector? clause) (= 2 (count clause)))
    (let [[form v] clause
          attr (when (seq? form) (nth form 3 nil))]
      (when (and (symbol? v) (contains? columns attr)
                 (= form (list 'get-else '$ eid attr :__null__)))
        [v (columns attr)]))))

(defn identity-consumer?
  "Prove the outer executor would only read the working slots in order.
   Timestamp slots arrive decoded from the translated anchor and step."
  [cte columns parsed]
  (let [{:keys [find where in with] :as query} (:query parsed)
        [eid :as marker] (first where)
        slots (into {} (map-indexed (fn [i c] [(keyword cte (:name c)) i]) columns))
        reads (into {} (keep (fn [clause] (when-let [[var slot] (parent-slot eid slots clause)]
                                            [var slot]))) (rest where))
        decoders (into {}
                       (keep (fn [[form v]]
                               (when (and (seq? form) (= 2 (count form))
                                          (some #{(first form)} (rest in))
                                          (symbol? (first form))
                                          (.startsWith (name (first form)) "?column-decode"))
                                 (when-let [i (reads (second form))]
                                   (when (contains? #{types/oid-timestamp types/oid-timestamptz}
                                                    (:oid (nth columns i)))
                                     [v i])))))
                       (rest where))]
    (and (= marker [eid (pgs/row-marker-attr cte) true])
         (= with [eid])
         (every? #{:where :find :in :with} (keys query))
         (zero? (or (:hidden-count parsed) 0))
         (seq (:sql-order-by parsed))
         (= (count where) (+ 1 (count reads) (count decoders)))
         (= (mapv (merge reads decoders) find) (vec (range (count columns)))))))

(defn bind-step
  "Replace one positive parent equijoin with a relation input. Keep the
   translator's scalar functions, source membership and SQL predicates."
  [cte columns parsed schema]
  (let [q (:query parsed) where (:where q)
        scalar-oids #{types/oid-int2 types/oid-int4 types/oid-int8 types/oid-text
                      types/oid-varchar types/oid-bool}
        slots (into {} (keep-indexed (fn [i c] (when (scalar-oids (:oid c))
                                                 [(keyword cte (:name c)) i])) columns))
        marker (pgs/row-marker-attr cte)
        parent-markers (filter #(and (vector? %) (= [marker true] (next %))) where)
        [parent] (first parent-markers)
        parent-keys (filter #(and (vector? %) (= parent (first %)) (contains? slots (second %))) where)
        [[_ key-attr key-var :as pk]] parent-keys
        links (filter #(and (vector? %) (= 3 (count %)) (not= parent (first %))
                            (keyword? (second %)) (= key-var (last %))) where)
        [[child link-attr :as link]] links
        reads (keep #(when-let [slot (parent-slot parent slots %)] [% slot]) where)
        input (into [[key-var (slots key-attr)]] (map second reads))
        removed (into (set [pk link (first parent-markers)]) (map first reads))
        retained (filterv (complement removed) where)]
    (when (and (= 1 (count parent-markers) (count parent-keys) (count links))
               (symbol? child) (symbol? key-var) (= (:with q) [parent])
               (= :db.type/long (get-in schema [link-attr :db/valueType]))
               (= :db.cardinality/one (get-in schema [link-attr :db/cardinality]))
               (contains? #{types/oid-int2 types/oid-int4 types/oid-int8} (:oid (nth columns (slots key-attr))))
               (= (count input) (count (distinct (map first input))))
               (not-any? #{parent} (tree-seq coll? seq [retained (:find q)])))
      {:link link-attr :key-slot (slots key-attr) :slots (mapv second input)
       :indexed? (boolean (or (get-in schema [link-attr :db/index]) (get-in schema [link-attr :db/unique])))
       :step (assoc (select-keys parsed [:in-args :hidden-count])
                    :query (-> q (dissoc :with)
                               (assoc :where retained)
                               (update :in #(conj (vec (or % ['$])) [(into [child] (map first input))]))))})))

(defn rows [db {:keys [anchor step link key-slot slots indexed?]} visible-rows]
  (let [lookup (if indexed?
                 (fn [k] (map :e (d/datoms db :avet link k)))
                 (let [index (delay (reduce (fn [m datom]
                                              (params/check-cancel!)
                                              (update m (:v datom) (fnil conj []) (:e datom)))
                                            {} (d/datoms db :aevt link)))]
                   (fn [k] (get @index k))))]
    (loop [candidates (visible-rows anchor db) seen #{} output []]
      (params/check-cancel!)
      (let [frontier (into [] (remove #(contains? seen (fns/row-value-key %))) (fns/distinct-by-value candidates))]
        (if (empty? frontier)
          output
          (let [input (into [] (mapcat (fn [row]
                                         (params/check-cancel!)
                                         (let [k (nth row key-slot)]
                                           (when-not (fns/sql-null? k)
                                             (map (fn [eid]
                                                    (params/check-cancel!)
                                                    (into [eid] (map row slots)))
                                                  (lookup k))))))
                            frontier)]
            (recur (when (seq input) (visible-rows (update step :in-args #(conj (vec %) input)) db))
                   (into seen (map fns/row-value-key) frontier)
                   (into output frontier))))))))
