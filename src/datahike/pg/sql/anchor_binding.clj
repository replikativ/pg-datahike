(ns datahike.pg.sql.anchor-binding
  "Share a compiled recursive UNION across integer lists in its anchor."
  (:require [datahike.pg.sql.classify :as cls]))

(set! *warn-on-reflection* true)

(defn- keyword-token? [tok ^String word]
  (and (= :ident (:type tok)) (.equalsIgnoreCase word (:text tok))))

(defn- int4-token [tok]
  ;; Restrict the entire list to one SQL literal type. In particular, a
  ;; bigint literal can require a different comparison than an int4.
  (when (and (= :number (:type tok))
             (re-matches #"(?:0|[1-9][0-9]{0,9})" (:text tok)))
    (let [v (parse-long (:text tok))]
      (when (<= v Integer/MAX_VALUE) v))))

(defn literal-list
  "Identify one IN list in WITH RECURSIVE. The key keeps all other SQL
   verbatim. The ordinary compiler must confirm the anchor consumes it."
  [^String sql]
  (when (.regionMatches sql true
                        (loop [i 0]
                          (if (and (< i (.length sql)) (Character/isWhitespace (.charAt sql i)))
                            (recur (inc i)) i))
                        "WITH" 0 4)
    (let [[with recursive & body] (cls/tokenize-all sql)]
      (when (and (keyword-token? with "WITH") (keyword-token? recursive "RECURSIVE"))
        (let [[in open & elements] (drop-while #(not (keyword-token? % "IN")) body)]
          (when (and in (= "(" (:text open)))
            (loop [[number separator & more] elements values #{} start (:end open)]
              (when-let [v (int4-token number)]
                (when (and separator
                           (cls/parser-whitespace-only? sql start (:pos number))
                           (cls/parser-whitespace-only? sql (:end number) (:pos separator)))
                  (let [values (conj values v)]
                    (case (:text separator)
                      "," (recur more values (:end separator))
                      ")" (when-not (some #(keyword-token? % "IN") more)
                            {:shape [::anchor (subs sql 0 (:end open)) (subs sql (:pos separator))]
                             :values values})
                      nil)))))))))))

(defn prepare
  "Detach the one positive SQL IN predicate from a proven working relation.
   All joins, post-filters, and the SQL equality operator stay in the plan."
  [parsed values]
  (when-let [query (get-in parsed [:bound-working :anchor :query])]
    (let [where (:where query)
          matches (keep-indexed
                   (fn [i [form :as clause]]
                     (when (and (vector? clause) (= 1 (count clause)) (seq? form)
                                (= 3 (count form)) (= 'datahike.pg.query-fns/sql-in? (first form))
                                (= values (second form)) (symbol? (last form)))
                       [i (last form)]))
                   where)]
      (when (= 1 (count matches))
        (let [[i col] (first matches)
              input (gensym "?working-ids")]
          (assoc-in parsed [:bound-working :anchor :query]
                    (-> query
                        (update :in #(conj (vec (or % ['$])) input))
                        (assoc-in [:where i] [(list 'datahike.pg.query-fns/sql-in? input col)]))))))))

(defn bind-values [template values]
  (update-in template [:bound-working :anchor :in-args] #(conj (vec %) values)))
