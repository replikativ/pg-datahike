(ns datahike.pg.sql.rewrite
  "Token-driven SQL source rewrites. Normalize SQL before JSqlParser
   sees it by excising or injecting source-level spans — all based on
   positions captured by the datahike.pg.sql.classify tokenizer.

   Each rule is a pure function `(tokens) -> seq of spans`, where a
   span is `[start end replacement]`. The rewriter applies all non-
   overlapping spans right-to-left (so earlier offsets stay stable)
   and returns the new SQL string.

   Why this exists: the previous preprocess-sql was a pile of regex
   `str/replace` calls that could false-positive on keywords inside
   string literals, dollar-quotes, or comments (`SELECT 'REFERENCES'`
   was vulnerable to the inline-REFERENCES stripper). Token-based
   rules only match tokens of the right kind, so a keyword inside a
   :string or :comment is invisible to them.

   Callers: sql/preprocess-sql."
  (:require [clojure.string :as str]
            [datahike.pg.errors :as errors]
            [datahike.pg.sql.classify :as cls]
            [datahike.pg.sql.params :as params]))

;; ============================================================================
;; Core rewriter
;; ============================================================================

(defn- overlaps? [[_ a-end] [b-start]]
  (< b-start a-end))

(defn- drop-overlaps
  "Given spans sorted by :start ascending, drop any span whose start
   falls inside a prior span."
  [spans]
  (reduce (fn [acc span]
            (if (and (seq acc) (overlaps? (peek acc) span))
              acc
              (conj acc span)))
          []
          spans))

(defn rewrite
  "Apply rules to sql and return the rewritten string.
   Each rule is a `(tokens) -> seq of [start end replacement]` fn.
   Throws exceptions from rules upward (callers rely on this for
   unsupported-feature detection — e.g. FK ON DELETE CASCADE)."
  [^String sql rules]
  (let [toks (vec (cls/tokenize-all sql))
        spans (->> rules
                   (mapcat (fn [rule] (rule toks)))
                   (sort-by first)
                   drop-overlaps
                   (sort-by first >))]
    (reduce (fn [s [start end replacement]]
              (str (subs s 0 start) replacement (subs s end)))
            sql
            spans)))

;; ============================================================================
;; Token helpers
;; ============================================================================

(defn- ident-tok? [tok]   (= :ident   (:type tok)))
(defn- punct? [tok text] (and (= :punct (:type tok)) (= text (:text tok))))

(defn- kw-text
  "lowercase :ident text, or nil for non-idents."
  [tok]
  (when (ident-tok? tok) (str/lower-case (:text tok))))

(defn- non-comment-before
  "The most recent non-comment token strictly before idx, or nil."
  [toks ^long idx]
  (loop [i (dec idx)]
    (cond
      (neg? i) nil
      (= :comment (:type (nth toks i))) (recur (dec i))
      :else (nth toks i))))

(defn- skip-non-comment
  "Advance from idx through a predicate over non-comment tokens. Returns
   index of the first token that doesn't satisfy pred (or count of toks
   at EOF). Comment tokens pass through invisibly."
  [toks ^long idx pred]
  (loop [i idx]
    (let [t (nth toks i nil)]
      (cond
        (nil? t) i
        (= :comment (:type t)) (recur (inc i))
        (pred t) (recur (inc i))
        :else i))))

(defn- match-paren-group
  "If toks[idx] is `(`, advance through matching parens and return the
   index one past the closing `)`. Otherwise return idx. Quoted strings
   inside parens are already distinct tokens so paren counting is safe."
  [toks ^long idx]
  (let [t (nth toks idx nil)]
    (if (punct? t "(")
      (loop [i (inc idx), depth 1]
        (let [x (nth toks i nil)]
          (cond
            (nil? x) i
            (punct? x "(") (recur (inc i) (inc depth))
            (punct? x ")") (if (= depth 1) (inc i) (recur (inc i) (dec depth)))
            :else (recur (inc i) depth))))
      idx)))

;; ============================================================================
;; Rules
;; ============================================================================

(defn- skip-match-type
  "Index past an optional `MATCH FULL | MATCH PARTIAL | MATCH SIMPLE`,
   which PostgreSQL's grammar puts between the referenced-column list and
   the `ON DELETE` / `ON UPDATE` clauses. Returns idx unchanged when the
   next token is not `match`.

   Only for an INLINE reference, where it carries no information: the
   three MATCH types differ only when SOME of the referencing columns are
   NULL and others are not, and an inline reference is one column. A
   table-level `FOREIGN KEY (a, b) ... MATCH FULL` is a different
   question, and not this rule's -- JSqlParser parses that form itself."
  [toks ^long idx]
  (if (and (= "match" (kw-text (nth toks idx nil)))
           (contains? #{"full" "partial" "simple"}
                      (kw-text (nth toks (inc idx) nil))))
    (+ idx 2)
    idx))

(defn- match-on-action
  "Given toks and an index pointing at what might be `ON DELETE/UPDATE
   action`, return {:end-idx … :verb … :action …} if matched, nil
   otherwise. :action is a lowercase string like \"cascade\" / \"set null\"."
  [toks ^long idx]
  (let [t1 (nth toks idx nil)
        t2 (nth toks (inc idx) nil)
        t3 (nth toks (+ idx 2) nil)
        t4 (nth toks (+ idx 3) nil)
        k1 (kw-text t1)
        k2 (kw-text t2)
        k3 (kw-text t3)
        k4 (kw-text t4)]
    (when (and (= "on" k1) (contains? #{"delete" "update"} k2))
      (cond
        (and (= "no" k3) (= "action" k4))
        {:end-idx (+ idx 4) :verb k2 :action "no action"}
        (and (= "set" k3) (contains? #{"null" "default"} k4))
        {:end-idx (+ idx 4) :verb k2 :action (str k3 " " k4)}
        (contains? #{"cascade" "restrict"} k3)
        {:end-idx (+ idx 3) :verb k2 :action k3}))))

(defn- foreign-key-actions
  "Read the consecutive ON DELETE/UPDATE clauses and their final token position."
  [toks start]
  (loop [idx start, actions {}]
    (if-let [{:keys [end-idx verb action]} (match-on-action toks idx)]
      (do
        (when (contains? actions verb)
          (throw (ex-info "duplicate foreign-key action" {:sqlstate "42601"})))
        (when (and (= "delete" verb)
                   (contains? #{"set null" "set default"} action)
                   (punct? (nth toks (skip-non-comment toks end-idx (constantly false)) nil) "("))
          (throw (ex-info "foreign-key action column list is not supported"
                          {:error :feature-not-supported
                           :feature "ON DELETE SET NULL/DEFAULT with a column list"})))
        (recur end-idx (assoc actions verb action)))
      [actions idx])))

(defn- find-inline-col-name
  "Find the column's leading identifier, skipping parenthesized type
   modifiers and column expressions while walking back to its boundary."
  [toks ^long idx]
  (let [start-idx (loop [i (dec idx), depth 0]
                    (let [t (nth toks i nil)]
                      (cond
                        (nil? t) 0
                        (punct? t ")") (recur (dec i) (inc depth))
                        (and (pos? depth) (punct? t "(")) (recur (dec i) (dec depth))
                        (and (zero? depth) (or (punct? t ",") (punct? t "("))) (inc i)
                        :else (recur (dec i) depth))))
        t (nth toks (skip-non-comment toks start-idx (constantly false)) nil)]
    (when (contains? #{:ident :quoted} (:type t))
      (:text t))))

(defn- find-enclosing-close-paren
  "From `idx` walk forward at the current paren depth until the matching
   close `)` of the outer paren. Returns its position or nil."
  [toks ^long idx]
  (loop [i idx, depth 0]
    (let [t (nth toks i nil)]
      (cond
        (nil? t) nil
        (punct? t "(") (recur (inc i) (inc depth))
        (and (punct? t ")") (zero? depth)) (:pos t)
        (punct? t ")") (recur (inc i) (dec depth))
        :else (recur (inc i) depth)))))

(defn- token-range-text
  "Reconstruct the source between tokens [from, to) by concatenating
   :text values, with single spaces between adjacent tokens. Cheap
   substitute for slicing the original SQL — accurate enough for
   identifiers + a parenthesised col list, which is what we need for
   `REFERENCES name [(col)]`."
  [toks ^long from ^long to]
  (str/join " "
            (keep (fn [t]
                    (when (not= :comment (:type t))
                      (:text t)))
                  (subvec toks from to))))

(defn- referenced-relation-end [toks idx]
  (loop [idx (skip-non-comment toks idx (constantly false))]
    (if (contains? #{:ident :quoted} (:type (nth toks idx nil)))
      (let [after-name (skip-non-comment toks (inc idx) (constantly false))]
        (if (punct? (nth toks after-name nil) ".")
          (recur (skip-non-comment toks (inc after-name) (constantly false)))
          after-name))
      idx)))

(declare fk-column-count)

(defn inline-references-rule
  "Inline `col TYPE … REFERENCES name [(cols)] [ON (DELETE|UPDATE) action]`.
   JSqlParser doesn't accept the inline form, so lift it to the equivalent
   table-level `FOREIGN KEY` before parsing.  This keeps every supported
   action on the normal FK metadata/enforcement path, including the default
   NO ACTION form; stripping that form used to silently disable both orphan
   INSERT checks and parent-side DELETE checks.

   **SET DEFAULT / ON UPDATE non-trivial** raise
      0A000; not yet implemented at the runtime side.

   Leaves table-level FOREIGN KEY clauses to the table-level rule."
  [toks]
  ;; Wrap so the outer caller can pass the SQL string for substr lookups.
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if (not= "references" (kw-text t))
            (recur (inc i) acc)
            (let [prev (non-comment-before toks i)]
              (if (and (punct? prev ")") (fk-column-count toks i))
                (recur (inc i) acc)
                (let [[name-token prefix] (take 2 (remove #(= :comment (:type %))
                                                          (rseq (subvec toks 0 i))))
                      named? (and (= "constraint" (kw-text prefix))
                                  (contains? #{:ident :quoted} (:type name-token)))
                      start (:pos (if named? prefix t))
                      after-name-idx (referenced-relation-end toks (inc i))
                      after-cols-idx (match-paren-group toks after-name-idx)
                      ;; `MATCH FULL` sits here, before the ON clauses.
                      ;; It used to be left behind while the REFERENCES
                      ;; around it was lifted away, so the column
                      ;; definition became `a int   MATCH FULL,` and the
                      ;; whole CREATE TABLE failed to parse.
                      after-match-idx (skip-match-type toks after-cols-idx)
                      [actions end-idx] (foreign-key-actions toks after-match-idx)
                      end-pos (:end (nth toks (dec end-idx)))]
                  (doseq [[verb action] actions
                          :when (or (= "set default" action)
                                    (and (= "update" verb)
                                         (contains? #{"cascade" "set null"} action)))]
                    (throw (ex-info "unsupported foreign-key action"
                                    {:error :feature-not-supported
                                     :feature (str "foreign-key action ON "
                                                   (str/upper-case verb) " "
                                                   (str/upper-case action))})))
                  (let [col-name (find-inline-col-name toks i)
                          ;; `REFERENCES name [(col)]` — reconstruct from
                          ;; the tokens between `references` (inc i) and
                          ;; the action clause start (after-cols-idx).
                          ;; after-name-idx points one past the table name
                          ;; (at `(` of the col list), so we need (inc i).
                          ;; The MATCH clause is deliberately NOT carried
                          ;; into the lifted FK: see `skip-match-type`.
                        ref-target (str (token-range-text toks (inc i) after-cols-idx)
                                          ;; JSqlParser requires an explicit
                                          ;; referenced-column list although
                                          ;; PostgreSQL does not.  Carry an
                                          ;; internal sentinel through the AST;
                                          ;; DDL lowering replaces it with the
                                          ;; parent's primary-key columns.
                                        (when (= after-name-idx after-cols-idx)
                                          " (__pg_default_pk__)"))
                        close-paren-pos (find-enclosing-close-paren toks (inc i))
                        inject (when col-name
                                 (str ", " (when named? (str "CONSTRAINT " (:text name-token) " "))
                                      "FOREIGN KEY (" col-name ") "
                                      "REFERENCES " ref-target
                                      (apply str (for [[verb action] actions]
                                                   (str " ON " (str/upper-case verb) " "
                                                        (str/upper-case action))))
                                      " "))
                        acc' (conj acc [start end-pos " "])
                        acc'' (if (and inject close-paren-pos)
                                (conj acc' [close-paren-pos close-paren-pos inject])
                                acc')]
                    (recur (long end-idx) acc'')))))))))))

(def unnamed-check-sentinel
  "Injected by `alter-add-check-rule`; recognised as \"no name given\"."
  "CONSTRAINT __pg_unnamed_check__")

(defn alter-add-check-rule
  "Name an `ALTER TABLE ... ADD CHECK (...)`.

   JSqlParser's ALTER grammar accepts `ADD CONSTRAINT <name> CHECK (...)`
   but not the unnamed `ADD CHECK (...)` that PostgreSQL also allows and
   that the regression suite writes. Injecting `CONSTRAINT
   __pg_unnamed_check__` makes it parse; the executor treats that
   sentinel as no name and generates PostgreSQL's own (`t_check`,
   `t_check1`, ...), which is what an unnamed CHECK gets anyway."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i (dec n))
        acc
        (let [t (nth toks i)]
          (if (and (= "add" (kw-text t))
                   (= "check" (kw-text (nth toks (inc i) nil)))
                   (punct? (nth toks (+ i 2) nil) "("))
            (recur (+ i 2)
                   (conj acc [(:pos (nth toks (inc i)))
                              (:pos (nth toks (inc i)))
                              (str unnamed-check-sentinel " ")]))
            (recur (inc i) acc)))))))

(defn- fk-column-count
  "How many columns the table-level `FOREIGN KEY (...)` ending at the `)`
   before `ref-idx` names. Walks back to the matching `(` and counts the
   top-level commas."
  [toks ^long ref-idx]
  (let [close-idx (loop [k (dec ref-idx)]
                    (cond (neg? k) nil
                          (punct? (nth toks k) ")") k
                          :else (recur (dec k))))]
    (when close-idx
      (loop [k (dec close-idx), depth 0, commas 0]
        (cond
          (neg? k) nil
          (punct? (nth toks k) ")") (recur (dec k) (inc depth) commas)
          (punct? (nth toks k) "(") (if (zero? depth)
                                      (let [key-token (non-comment-before toks k)
                                            key-idx (loop [i (dec k)]
                                                      (if (= :comment (:type (nth toks i nil)))
                                                        (recur (dec i))
                                                        i))]
                                        (when (and (= "key" (kw-text key-token))
                                                   (= "foreign" (kw-text (non-comment-before toks key-idx))))
                                          (inc commas)))
                                      (recur (dec k) (dec depth) commas))
          (and (zero? depth) (punct? (nth toks k) ","))
          (recur (dec k) depth (inc commas))
          :else (recur (dec k) depth commas))))))

(defn table-level-fk-match-rule
  "Supply omitted referenced columns and strip supported MATCH clauses from a TABLE-LEVEL
   foreign key -- `FOREIGN KEY (...) REFERENCES t (...) MATCH FULL`, in
   CREATE TABLE and in ALTER TABLE ADD CONSTRAINT alike. JSqlParser's
   grammar has no production for it in either position.

   Stripping is exact for a ONE-COLUMN key: the three MATCH types differ
   only when some referencing columns are NULL and others are not, which
   one column cannot do. For a multi-column key MATCH FULL and MATCH
   PARTIAL are real, different constraints -- MATCH FULL forbids mixing
   NULL and non-NULL across the key -- and accepting the syntax while
   enforcing MATCH SIMPLE would be a silently wrong answer. Those raise.

   (The inline spelling, `col int REFERENCES t (c) MATCH FULL`, is
   handled by `inline-references-rule`, which lifts the whole reference
   to a table-level FK; it is one column by construction.)"
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if (not= "references" (kw-text t))
            (recur (inc i) acc)
            (let [prev (non-comment-before toks i)
                  ncols (when (punct? prev ")") (fk-column-count toks i))]
              (if-not ncols
                (recur (inc i) acc)
                (let [after-name-idx (referenced-relation-end toks (inc i))
                      after-cols-idx (match-paren-group toks after-name-idx)
                      after-match-idx (skip-match-type toks after-cols-idx)
                      _ (foreign-key-actions toks after-match-idx)
                      mt (kw-text (nth toks (inc after-cols-idx) nil))
                      name-end (:end (non-comment-before toks after-name-idx))
                      acc (cond-> acc
                            (and (> after-name-idx (inc i)) (= after-name-idx after-cols-idx))
                            (conj [name-end name-end " (__pg_default_pk__)"]))]
                  (if-not (and (= "match" (kw-text (nth toks after-cols-idx nil)))
                               (contains? #{"full" "partial" "simple"} mt))
                    (recur (inc i) acc)
                    (do
                      (when (and (> ncols 1) (not= "simple" mt))
                        (throw (ex-info "unsupported foreign-key match type"
                                        {:error :feature-not-supported
                                         :feature (str "MATCH " (str/upper-case mt)
                                                       " on a " ncols "-column FOREIGN KEY")
                                         :detail (str "MATCH " (str/upper-case mt)
                                                      " constrains how NULLs may be"
                                                      " mixed across the key columns;"
                                                      " only MATCH SIMPLE is"
                                                      " implemented for a"
                                                      " multi-column key")})))
                      (recur (+ (long after-cols-idx) 2)
                             (conj acc [(:pos (nth toks after-cols-idx))
                                        (:end (nth toks (inc after-cols-idx)))
                                        " "])))))))))))))

(defonce ^:private anon-index-counter (atom 0))

(defn create-index-anonymous-rule
  "`CREATE [UNIQUE] INDEX ON …` → inject `idx_auto_<N>` between INDEX
   and ON. PG allows unnamed indexes; JSqlParser doesn't. The counter
   is process-wide and monotonic; collisions across handler sessions
   are harmless because the name is thrown away by the :create-index
   no-op handler anyway."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if-not (= "create" (kw-text t))
            (recur (inc i) acc)
            (let [i1 (inc i)
                  t1 (nth toks i1 nil)
                  i2 (if (= "unique" (kw-text t1)) (inc i1) i1)
                  t2 (nth toks i2 nil)
                  i3 (if (= "index" (kw-text t2)) (inc i2) i2)
                  t3 (nth toks i3 nil)]
              (if (and (= "index" (kw-text t2))
                       (= "on" (kw-text t3)))
                (let [insert-pos (:pos t3)
                      n-idx (swap! anon-index-counter inc)]
                  (recur (inc i3)
                         (conj acc [insert-pos insert-pos
                                    (str "idx_auto_" n-idx " ")])))
                (recur (inc i) acc)))))))))

(defn select-from-rule
  "`SELECT FROM …` (empty projection) → `SELECT 1 FROM …`. PG allows
   projection-less SELECT in EXISTS subqueries; JSqlParser doesn't."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if (and (= "select" (kw-text t))
                   (= "from" (kw-text (nth toks (inc i) nil))))
            (let [insert-pos (:pos (nth toks (inc i)))]
              (recur (+ i 2)
                     (conj acc [insert-pos insert-pos "1 "])))
            (recur (inc i) acc)))))))

;; ---------------------------------------------------------------------------
;; AS <reserved-keyword> alias rewriter
;; ---------------------------------------------------------------------------
;; PostgreSQL accepts most reserved keywords as column aliases after
;; `AS` (e.g. `SELECT 1 AS update` is valid PG — `update` becomes the
;; column label). JSqlParser 5's grammar is stricter and errors out on
;; many of these. ORMs that emit privilege/metadata queries frequently
;; use reserved words as aliases (Metabase's `build_privilege_map`
;; uses `AS select, AS update, AS insert, ...`).
;;
;; Rewrite: when we see `AS <reserved-kw>` where `<reserved-kw>` is an
;; unquoted ident that JSqlParser would reject, wrap it in PG's
;; double-quote identifier syntax (`AS "<kw>"`). PG treats both forms
;; as the same alias so the downstream behaviour is unchanged.
;;
;; Must skip `CAST(<expr> AS <type>)` — the `AS` there introduces a
;; type-name, not an alias, and some type names (`int`, `text`, …)
;; overlap with the reserved-word set.

(def ^:private alias-reserved-kws
  "Reserved keywords that JSqlParser 5.x rejects as an unquoted alias
   after `AS`. Empirically determined with
   `SELECT 1 AS <kw>` against 5.2. PG accepts all of these; we just
   need to double-quote them before JSqlParser sees them."
  #{"select" "from" "where" "group" "order" "having"
    "and" "or" "not" "in" "like" "between"
    "when" "else" "join" "union" "intersect" "except"
    "as" "with" "all" "any" "some" "exists"
    "null" "true" "false" "is" "on"
    "asc" "desc" "cross" "inner" "outer" "left" "right" "full"
    "limit" "offset" "fetch" "for" "of"
    "by" "into" "values" "returning" "using" "sample"
    ;; Found by testing every alias PostgreSQL's own regression corpus
    ;; uses (1057 distinct) against JSqlParser 5.2: these six are the
    ;; ones it still rejected. `SELECT q1 AS plus, -q1 AS minus FROM
    ;; INT8_TBL` -- the second statement of the int8 file -- failed on
    ;; `minus` alone.
    "constraint" "distinct" "minus" "semi" "unbounded" "unique"})

(defn- inside-cast-parens?
  "True if the token at idx sits inside an unmatched paren group opened
   by a `CAST` keyword (ignoring nested plain-paren groups). Used to
   distinguish `CAST(x AS int)` (type context) from `SELECT x AS int`
   (alias context)."
  [toks ^long idx]
  (loop [i (dec idx), depth 0]
    (if (neg? i)
      false
      (let [t (nth toks i)]
        (cond
          (punct? t ")") (recur (dec i) (inc depth))
          (punct? t "(")
          (if (pos? depth)
            (recur (dec i) (dec depth))
            ;; Found the opening paren at our nesting level. Look at
            ;; the previous non-comment token to decide.
            (let [prev (non-comment-before toks i)]
              (= "cast" (kw-text prev))))
          :else (recur (dec i) depth))))))

(defn- create-relation-as?
  "True for the statement-level AS in CREATE TABLE/VIEW name AS SELECT.
   SELECT/WITH/VALUES starts a query here, not a reserved-word alias."
  [toks ^long as-idx]
  (let [prior-kws (keep kw-text (take as-idx toks))
        next-kw (some-> (nth toks (inc as-idx) nil) kw-text)]
    (and (contains? #{"select" "with" "values"} next-kw)
         (= "create" (first prior-kws))
         (not-any? #{"select" "with" "values"} prior-kws)
         (some #{"table" "view"} prior-kws))))

(defn quote-reserved-alias-rule
  "Find `AS <reserved-kw>` outside of `CAST(... AS ...)` contexts and
   replace `<reserved-kw>` with `\"<reserved-kw>\"` so JSqlParser
   accepts it as an identifier. Quote every bare SAMPLE token because it
   is an ordinary PostgreSQL identifier and a JSqlParser keyword."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (cond
            (= "sample" (kw-text t))
            (recur (inc i) (conj acc [(:pos t) (:end t) "\"sample\""]))

            (not= "as" (kw-text t))
            (recur (inc i) acc)

            :else
            (let [next-t (nth toks (inc i) nil)
                  nt-kw (kw-text next-t)]
              (if (and nt-kw
                       (contains? alias-reserved-kws nt-kw)
                       (not (inside-cast-parens? toks (inc i)))
                       (not (create-relation-as? toks i)))
                (let [start (:pos next-t)
                      end (:end next-t)
                      ;; FOLD before quoting. The source token is
                      ;; unquoted, so PostgreSQL would have lower-cased
                      ;; it; quoting it verbatim here would make the
                      ;; synthetic quotes preserve a case the user never
                      ;; asked to preserve, and `SELECT 1 AS Select`
                      ;; would be labelled `Select` where PG says
                      ;; `select`. The quotes exist only to get the
                      ;; reserved word past the parser.
                      quoted (str "\"" (params/fold-identifier (:text next-t)) "\"")]
                  (recur (+ i 2)
                         (conj acc [start end quoted])))
                (recur (inc i) acc)))))))))

;; ============================================================================
;; COLLATE — strip both qualified (`COLLATE pg_catalog.default`) and bare
;; (`COLLATE "C"` / `COLLATE default`) forms. We don't track collations.
;; ============================================================================

(defn collate-rule
  "Strip `COLLATE <name>`, `COLLATE <qual>.<name>`, `COLLATE \"<name>\"`.

   Token-driven: the matcher only fires on `:ident COLLATE` tokens, so
   the substring `COLLATE` inside a string literal or a comment is
   invisible to it (those are `:string` / `:comment` tokens)."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if-not (= "collate" (kw-text t))
            (recur (inc i) acc)
            (let [t1 (nth toks (inc i) nil)
                  t2 (nth toks (+ i 2) nil)
                  t3 (nth toks (+ i 3) nil)]
              (cond
                ;; COLLATE <ident> . <ident>
                (and (ident-tok? t1) (punct? t2 ".")
                     (or (ident-tok? t3) (= :quoted (:type t3))))
                (recur (+ i 4) (conj acc [(:pos t) (:end t3) " "]))
                ;; COLLATE <ident> | COLLATE "<quoted>"
                (or (ident-tok? t1) (= :quoted (:type t1)))
                (recur (+ i 2) (conj acc [(:pos t) (:end t1) " "]))
                :else
                (recur (inc i) acc)))))))))

;; ============================================================================
;; OPERATOR(qual.op) — psql `\d` family emits operator-schema-qualified
;; references. JSqlParser doesn't accept the wrapper. Collapse to the
;; bare op symbol; we don't honour cross-schema operator scoping.
;; ============================================================================

(defn operator-paren-rule
  "Match `OPERATOR ( <ident> . <op> )` and replace the whole span with
   the bare operator symbol. The op token may be any `:op` — single or
   multi-char (`~`, `!~`, `~*`, `||`, etc.)."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if-not (= "operator" (kw-text t))
            (recur (inc i) acc)
            (let [t1 (nth toks (inc i) nil)
                  t2 (nth toks (+ i 2) nil)
                  t3 (nth toks (+ i 3) nil)
                  t4 (nth toks (+ i 4) nil)
                  t5 (nth toks (+ i 5) nil)]
              (if (and (punct? t1 "(")
                       (ident-tok? t2)
                       (punct? t3 ".")
                       (= :op (:type t4))
                       (punct? t5 ")"))
                (recur (+ i 6)
                       (conj acc [(:pos t) (:end t5) (:text t4)]))
                (recur (inc i) acc)))))))))

;; ============================================================================
;; (PRIMARY KEY (<col>)) — INHERITS table body that contains only a PK.
;; JSqlParser requires a column before table constraints. DDL omits
;; the reserved db_id column inserted here.
;; ============================================================================

(defn primary-key-only-body-rule
  "Match `( PRIMARY KEY ( <ident> [, <ident>]* ) )` as a complete
   parenthesised body — i.e. nothing else inside the outer `(...)` —
   and insert a parser-only column before the primary key."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if-not (punct? t "(")
            (recur (inc i) acc)
            (let [t1 (nth toks (inc i) nil)
                  t2 (nth toks (+ i 2) nil)
                  t3 (nth toks (+ i 3) nil)]
              (if (and (= "primary" (kw-text t1))
                       (= "key" (kw-text t2))
                       (punct? t3 "("))
                (let [;; Walk to the inner `)` matching t3.
                      inner-end-idx (loop [k (inc (+ i 3)), depth 1]
                                      (let [x (nth toks k nil)]
                                        (cond
                                          (nil? x) nil
                                          (punct? x "(") (recur (inc k) (inc depth))
                                          (punct? x ")") (if (= depth 1)
                                                           k
                                                           (recur (inc k) (dec depth)))
                                          :else (recur (inc k) depth))))
                      ;; The token immediately after the inner `)` must be
                      ;; the outer `)`. Otherwise the body has more than
                      ;; just `PRIMARY KEY(...)` and we leave it alone.
                      outer-end (when inner-end-idx
                                  (let [x (nth toks (inc inner-end-idx) nil)]
                                    (when (punct? x ")") x)))]
                  (if outer-end
                    (recur (+ (long inner-end-idx) 2)
                           (conj acc [(:end t) (:end t) "db_id bigint, "]))
                    (recur (inc i) acc)))
                (recur (inc i) acc)))))))))

;; ============================================================================
;; ALTER TABLE … ALTER [COLUMN] name [SET DATA] TYPE <type> [USING <expr>]
;; The AST parser only understands the shorter form without USING. Keep the
;; expressions for the executor while normalizing the parser input.
;; ============================================================================

(defn- alter-type-clauses [toks]
  (let [toks (vec (remove #(= :comment (:type %)) toks))]
    (when (= ["alter" "table"] (mapv kw-text (take 2 toks)))
      (keep (fn [tokens]
              (let [tokens (vec (take-while #(not (punct? % ";")) tokens))
                    idx (if (= "column" (kw-text (nth tokens 1 nil))) 2 1)
                    column (nth tokens idx nil)
                    type-tokens (subvec tokens (min (inc idx) (count tokens)))
                    full-type? (= ["set" "data" "type"] (mapv kw-text (take 3 type-tokens)))]
                (when (and (= "alter" (kw-text (first tokens)))
                           (contains? #{:ident :quoted} (:type column))
                           (or full-type? (= "type" (kw-text (first type-tokens)))))
                  (let [using-idx
                        (loop [i (if full-type? 3 1), depth 0]
                          (when-let [token (nth type-tokens i nil)]
                            (cond
                              (and (zero? depth) (= "using" (kw-text token))) i
                              (contains? #{"(" "["} (:text token)) (recur (inc i) (inc depth))
                              (contains? #{")" "]"} (:text token)) (recur (inc i) (dec depth))
                              :else (recur (inc i) depth))))
                        using (when using-idx (nth type-tokens using-idx))]
                    {:column (params/unquote-ident (:text column))
                     :using (when using [(:end using) (:end (peek tokens))])
                     :using-removal (when using [(:pos using) (:end (peek tokens)) " "])
                     :type-prefix (when full-type?
                                    [(:pos (first type-tokens)) (:pos (nth type-tokens 2)) ""])}))))
            ;; Within the first action, skip the table name and optional
            ;; relation syntax by locating the second ALTER keyword.
            (let [[first-action & others] (cls/split-top-level-commas (subvec toks 2))]
              (cons (drop-while #(not= "alter" (kw-text %)) first-action) others))))))

(defn alter-type-using-expressions
  "Map column name to its USING expression from the original ALTER TABLE."
  [sql]
  (when (re-find #"(?i)\busing\b" sql)
    (into {}
          (keep (fn [{:keys [column using]}]
                  (when-let [[start end] using]
                    [column (str/trim (subs sql start end))])))
          (alter-type-clauses (cls/tokenize-all sql)))))

(defn type-using-rule [toks]
  (mapcat #(keep % [:type-prefix :using-removal]) (alter-type-clauses toks)))

(defn drop-column-restrict-rule
  "Remove the explicit default RESTRICT from ALTER TABLE DROP [COLUMN].
   JSqlParser supports CASCADE here but rejects RESTRICT."
  [toks]
  (let [tokens (remove #(= :comment (:type %)) toks)]
    (when (= ["alter" "table"] (mapv kw-text (take 2 tokens)))
      (let [tokens (vec tokens)
            target (if (= ["if" "exists"] (mapv kw-text (take 2 (drop 2 tokens)))) 4 2)
            target (if (= "only" (kw-text (nth tokens target nil))) (inc target) target)
            after-target (referenced-relation-end tokens target)
            actions (cond->> (drop after-target tokens)
                      (= "*" (:text (nth tokens after-target nil))) rest)]
        (keep (fn [action]
                (when (= "drop" (kw-text (first action)))
                  (let [args (rest action)
                        constraint? (= "constraint" (kw-text (first args)))
                        args (if (= "column" (kw-text (first args))) (rest args) args)
                        args (if (= ["if" "exists"] (mapv kw-text (take 2 args))) (drop 2 args) args)
                        [column restrict & tail] args]
                    (when (and (not constraint?)
                               (contains? #{:ident :quoted} (:type column))
                               (= "restrict" (kw-text restrict))
                               (or (empty? tail)
                                   (and (= 1 (count tail)) (punct? (first tail) ";"))))
                      [(:pos restrict) (:end restrict) " "]))))
              (cls/split-top-level-commas actions))))))

;; ============================================================================
;; INDEX/KEY varchar — quote a reserved-word column name. PG accepts
;; `index varchar` as a column declaration; JSqlParser rejects the
;; reserved word in column position. Quote it so the AST builds.
;; ============================================================================

(defn path-type-name-rule
  "Quote `path` where it names a TYPE. JSqlParser reserves the word, so
   `CREATE TABLE t (v path)`, `x::path` and `CAST(x AS path)` are all
   parse errors, while the quoted spelling parses identically in every
   one of them. The other six geometric types have no such problem.

   Only in a type position: after `::`, after `AS` inside a CAST, or
   following an identifier inside a column definition. `path` is an
   ordinary column name too -- `SELECT path FROM t` must stay as it is,
   and PostgreSQL folds an unquoted name to lower case anyway, so the
   replacement is the lower-cased quoted form."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (let [t (nth toks i)]
          (if-not (= "path" (kw-text t))
            (recur (inc i) acc)
            (let [prev (non-comment-before toks i)
                  prev-kw (kw-text prev)
                  nxt (nth toks (inc i) nil)
                  type-position?
                  (or (= "::" (:text prev))
                      (= "as" prev-kw)
                      ;; `col path` / `col path[]` in a column list: an
                      ;; identifier before it and a comma, `)` or `[`
                      ;; after.
                      (and (ident-tok? prev)
                           (or (nil? nxt)
                               (punct? nxt ",")
                               (punct? nxt ")")
                               (punct? nxt "["))))]
              (if type-position?
                (recur (inc i) (conj acc [(:pos t) (:end t) "\"path\""]))
                (recur (inc i) acc)))))))))

(defn reserved-column-name-rule
  "Match `<INDEX|KEY> varchar` and quote the first ident: `\"INDEX\" varchar`."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i (dec n))
        acc
        (let [t  (nth toks i)
              t1 (nth toks (inc i) nil)
              kw (kw-text t)]
          (if (and (or (= "index" kw) (= "key" kw))
                   (= "varchar" (kw-text t1)))
            (recur (+ i 2)
                   (conj acc [(:pos t) (:end t)
                              (str "\"" (:text t) "\"")]))
            (recur (inc i) acc)))))))

;; ============================================================================
;; <expr> IS [NOT] (TRUE|FALSE|UNKNOWN) — JSqlParser only accepts a
;; "boolean primary" on the left of IS. `IN (…)`, `EXISTS (…)`,
;; comparison expressions etc. parse fine standalone but trip the
;; grammar when followed by IS. Wrap the LHS in parens — this lifts
;; the arbitrary predicate to a boolean primary.
;;
;; Surfaced by Odoo's view-loading queries (`<col> IN (SELECT …) IS NOT TRUE`).
;; ============================================================================

(def ^:private is-bool-clause-boundaries
  "Tokens that delimit a boolean expression in WHERE / ON / HAVING /
   CASE-WHEN context. We walk back from `IS` over balanced parens until
   one of these (at depth 0) — that token sits one before the LHS."
  #{"where" "and" "or" "having" "on" "when" "then" "else" "by" "select"})

(defn- bool-is-tail?
  "True if `(IS [NOT] (TRUE|FALSE|UNKNOWN))` starts at index i. Returns
   the index of the boolean literal on match, nil otherwise."
  [toks ^long i]
  (when (= "is" (kw-text (nth toks i nil)))
    (let [t1 (nth toks (inc i) nil)
          not? (= "not" (kw-text t1))
          bl-idx (if not? (+ i 2) (inc i))
          bl (nth toks bl-idx nil)]
      (when (#{"true" "false" "unknown"} (kw-text bl))
        bl-idx))))

(defn boolean-is-rule
  "Wrap the LHS of `<expr> IS [NOT] (TRUE|FALSE|UNKNOWN)` in parens
   when it isn't already a single parenthesised group. JSqlParser's
   grammar requires a `boolean_primary` on the left; an `IN (…)` or
   `EXISTS (…)` parses standalone but trips when followed by IS.

   Walking back: balanced-paren walk until a clause-boundary keyword
   (WHERE / AND / OR / …), comma, semicolon, or unmatched `(` — the
   token immediately after that boundary is where the LHS starts."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i n)
        acc
        (if-not (bool-is-tail? toks i)
          (recur (inc i) acc)
          (let [boundary-idx
                (loop [k (dec i), depth 0]
                  (cond
                    (neg? k) -1
                    (punct? (nth toks k) ")") (recur (dec k) (inc depth))
                    (and (zero? depth) (punct? (nth toks k) "(")) k
                    (punct? (nth toks k) "(") (recur (dec k) (dec depth))
                    (and (zero? depth)
                         (or (is-bool-clause-boundaries (kw-text (nth toks k)))
                             (= "," (:text (nth toks k)))
                             (= ";" (:text (nth toks k)))))
                    k
                    :else (recur (dec k) depth)))
                lhs-start-idx (inc boundary-idx)
                lhs-start-tok (nth toks lhs-start-idx nil)
                lhs-end-tok   (nth toks (dec i) nil)]
            (if (or (nil? lhs-start-tok) (nil? lhs-end-tok)
                    ;; LHS is already exactly one parenthesised group.
                    (and (punct? lhs-start-tok "(")
                         (= (dec i)
                            ;; Find the matching `)` index from lhs-start-idx
                            (loop [k (inc lhs-start-idx), d 1]
                              (cond
                                (>= k i) -1
                                (punct? (nth toks k) "(") (recur (inc k) (inc d))
                                (punct? (nth toks k) ")") (if (= d 1) k (recur (inc k) (dec d)))
                                :else (recur (inc k) d))))))
              (recur (inc i) acc)
              (recur (inc i)
                     (-> acc
                         (conj [(:pos lhs-start-tok) (:pos lhs-start-tok) "("])
                         (conj [(:end lhs-end-tok)   (:end lhs-end-tok)   ")"]))))))))))

;; ============================================================================
;; CREATE / ALTER SEQUENCE used to need two rules here — one to strip
;; `NO MINVALUE`/`NO MAXVALUE`/`NO CYCLE`, one to strip `IF NOT EXISTS` —
;; because JSqlParser's CreateSequence grammar has no production for
;; either. Both are gone: sequence DDL is now token-classified in full
;; (classify/classify-create-sequence) and never reaches JSqlParser, so
;; the option list is parsed rather than deleted before parsing. See
;; issue #21.
;; ============================================================================

;; ============================================================================
;; CREATE TABLE … (cols) PARTITION BY <strategy> (<expr>) — declarative
;; partitioning is not modelled. The clause is lifted out for the parser
;; and the decision (refuse, or load a plain parent under :pg-dump) is
;; made at execute.
;; ============================================================================

(defn- create-table-column-list-start
  "Opening parenthesis of a CREATE TABLE column list."
  [code]
  (when (= "create" (kw-text (first code)))
    (let [table (skip-non-comment code 1
                                  #(contains? #{"global" "local" "temp" "temporary" "unlogged"}
                                              (kw-text %)))]
      (when (= "table" (kw-text (nth code table nil)))
        (let [name-start (if (= "if" (kw-text (nth code (inc table) nil)))
                           (+ table 4)
                           (inc table))
              after-name (loop [i (inc name-start)]
                           (if (punct? (nth code i nil) ".") (recur (+ i 2)) i))]
          (when (punct? (nth code after-name nil) "(")
            after-name))))))

(defn- create-table-options-start
  "First token after a CREATE TABLE column list."
  [code]
  (when-let [open (create-table-column-list-start code)]
    (let [after-cols (match-paren-group code open)]
      (when (punct? (nth code (dec after-cols) nil) ")")
        after-cols))))

(defn- table-oids-rule
  "Accept the legacy opt-out and reject OID storage before parsing DDL."
  [toks]
  (let [code (vec (remove #(= :comment (:type %)) toks))]
    (when-let [start (create-table-options-start code)]
      (loop [i start]
        (let [t (nth code i nil)
              next-token (nth code (inc i) nil)
              keyword (kw-text t)]
          (cond
            (or (nil? t) (= "as" keyword) (punct? t ";")) nil
            (and (= "without" keyword) (= "oids" (kw-text next-token)))
            [[(:pos t) (:end next-token) " "]]
            (and (= "with" keyword) (= "oids" (kw-text next-token)))
            (throw (errors/pg-error :syntax-error {:message "syntax error at or near \"OIDS\""}))
            (and (= "with" keyword) (punct? next-token "("))
            (let [end (match-paren-group code (inc i))]
              (when (punct? (nth code (dec end) nil) ")")
                (doseq [[name equals value :as option]
                        (->> (subvec code (+ i 2) (dec end))
                             (partition-by #(punct? % ","))
                             (remove #(punct? (first %) ",")))
                        :when (= "oids" (or (kw-text name)
                                            (when (= :quoted (:type name)) (:value name))))]
                  (let [boolean-word (some-> (or (kw-text value)
                                                 (when (= :string (:type value)) (:value value)))
                                             str/lower-case)]
                    (cond
                      (or (= 1 (count option))
                          (and (= "=" (:text equals))
                               (or (#{"true" "on"} boolean-word)
                                   (= "1" (:text value)))))
                      (throw (errors/pg-error :feature-not-supported
                                              {:message "tables declared WITH OIDS are not supported"}))

                      (not (and (= 3 (count option)) (= "=" (:text equals))
                                (or (#{"false" "off"} boolean-word)
                                    (= "0" (:text value)))))
                      (throw (errors/pg-error :syntax-error
                                              {:message "oids requires a Boolean value"})))))
                (recur end)))
            (punct? t "(") (recur (match-paren-group code i))
            :else (recur (inc i))))))))

(defn- public-inheritance-qualifiers [toks]
  (let [code (vec (remove #(= :comment (:type %)) toks))]
    (when-let [start (create-table-options-start code)]
      (let [open (inc start)]
        (when (and (= "inherits" (kw-text (nth code start nil)))
                   (punct? (nth code open nil) "("))
          (let [end (match-paren-group code open)]
            (when (and end (punct? (nth code (dec end) nil) ")"))
              (into []
                    (keep (fn [i]
                            (let [prev (nth code (dec i))
                                  t (nth code i)
                                  dot (nth code (inc i))]
                              (when (and (or (punct? prev "(") (punct? prev ","))
                                         (punct? dot "."))
                                (if (or (= "public" (kw-text t))
                                        (and (= :quoted (:type t)) (= "public" (:value t))))
                                  (let [parent (nth code (+ i 2))]
                                    {:parent (params/unquote-ident (:text parent))
                                     :span [(:pos t) (:end dot) ""]})
                                  (throw (errors/pg-error :feature-not-supported
                                                          {:feature "inheritance in non-public schemas"})))))))
                    (range (inc open) (dec end))))))))))

(defn public-inheritance-rule
  "Normalize public-qualified parents for JSqlParser."
  [toks]
  (mapv :span (public-inheritance-qualifiers toks)))

(defn qualified-inheritance-parents [toks]
  (into #{} (map :parent) (public-inheritance-qualifiers toks)))

(defn partition-by-clause
  "The table-level `PARTITION BY <strategy> (...)` clause of a CREATE
   TABLE, as {:strategy \"RANGE\" :span [start end]}, or nil.

   Look after the column list and optional INHERITS clause, before
   table access and storage options."
  [toks]
  (let [code (vec (remove #(= :comment (:type %)) toks))]
    (when-let [start (create-table-options-start code)]
      (let [inherits? (and (= "inherits" (kw-text (nth code start nil)))
                           (punct? (nth code (inc start) nil) "("))
            i (if inherits? (match-paren-group code (inc start)) start)
            t (nth code i nil)
            strategy-token (nth code (+ i 2) nil)
            strategy (or (kw-text strategy-token)
                         (when (= :quoted (:type strategy-token)) (:value strategy-token)))]
        (when (and (= "partition" (kw-text t))
                   (= "by" (kw-text (nth code (inc i) nil)))
                   strategy
                   (punct? (nth code (+ i 3) nil) "("))
          (let [end (match-paren-group code (+ i 3))]
            (when (punct? (nth code (dec end) nil) ")")
              (when-not (#{"range" "list" "hash"} (str/lower-case strategy))
                (throw (errors/pg-error :invalid-parameter-value
                                        {:message (str "unrecognized partitioning strategy \"" strategy "\"")})))
              (when inherits?
                (throw (ex-info "cannot create partitioned table as inheritance child"
                                {:error :invalid-object-definition :sqlstate "42P17"})))
              {:strategy (str/upper-case strategy)
               :span [(:pos t) (:end (nth code (dec end)))]})))))))

(defn partition-by-rule
  "Remove the table-level `PARTITION BY` clause, which JSqlParser cannot
   parse. This is NOT the policy: declarative partitioning is not
   modelled, and parse-sql records the strategy on the CREATE TABLE plan
   so the executor refuses it (0A000) unless the session accepts
   `:partitioned-table` (the :pg-dump compat preset, where the parent
   loads as an ordinary empty table). Deciding at execute keeps the
   parse -- and the parse cache -- independent of session settings."
  [toks]
  (when-let [{[start end] :span} (partition-by-clause toks)]
    [[start end " "]]))

;; ============================================================================
;; DEFAULT <fn>(<args>) — JSqlParser's grammar rejects a function call with
;; a string-literal argument in a DEFAULT clause (5.2 and 5.3 — the parser
;; expects `::` after the close paren, hinting at PG cast-syntax ambiguity
;; in the DEFAULT-expression production). The exact same call wrapped in
;; an extra paren — `DEFAULT (nextval('seq'))` — parses cleanly with
;; identical AST. So we rewrite source-level.
;;
;; This unblocks pg_dump output, which always emits `DEFAULT nextval(<seq>)`
;; for SERIAL/BIGSERIAL/IDENTITY columns.
;; ============================================================================

(def ^:private default-paren-stop-words
  "Words that end a DEFAULT clause rather than start a function call:
   the column-constraint keywords, plus the identity spelling where
   DEFAULT is part of `GENERATED BY DEFAULT AS IDENTITY`."
  #{"not" "null" "check" "unique" "primary" "references" "generated"
    "collate" "as" "values" "on" "partition"})

(defn default-fn-call-paren-rule
  "Match `DEFAULT <fn>(...)` where the call isn't already wrapped in
   extra parens, and inject parens around the call. Same semantics,
   parser-friendly form.

   ANY function name, not a fixed list. The list was {nextval, currval,
   lastval}, which covered the pg_dump output that motivated the rule
   but nothing else; the grammar's problem is with the DEFAULT-expression
   production, not with those three names. `DEFAULT abs(-3)` (a signed
   argument) and `DEFAULT left('ab', 1)` (a name the grammar reserves for
   LEFT JOIN) both failed to parse and both parse wrapped.

   Skipped when the token after DEFAULT is already `(` \u2014 assume the
   user already wrapped, leave alone."
  [toks]
  (let [n (count toks)]
    (loop [i 0, acc []]
      (if (>= i (- n 3))
        acc
        (let [t0 (nth toks i)]
          (if-not (= "default" (kw-text t0))
            (recur (inc i) acc)
            (let [t1 (nth toks (inc i) nil)
                  t2 (nth toks (+ i 2) nil)]
              (cond
                ;; Already parenthesised — caller did the dance.
                (punct? t1 "(") (recur (inc i) acc)

                ;; <fn>(...)
                (and (some? t1)
                     (re-matches #"[A-Za-z_][A-Za-z0-9_$]*" (str (kw-text t1)))
                     (not (contains? default-paren-stop-words (kw-text t1)))
                     (punct? t2 "("))
                (let [close-idx
                      (loop [k (+ i 3), depth 1]
                        (cond
                          (>= k n) -1
                          (punct? (nth toks k) "(") (recur (inc k) (inc depth))
                          (punct? (nth toks k) ")")
                          (if (= depth 1) k (recur (inc k) (dec depth)))
                          :else (recur (inc k) depth)))]
                  (if (neg? close-idx)
                    (recur (inc i) acc)
                    (let [open-pos  (:pos t1)
                          close-end (:end (nth toks close-idx))]
                      (recur (inc (long close-idx))
                             (-> acc
                                 (conj [open-pos open-pos "("])
                                 (conj [close-end close-end ")"]))))))

                :else (recur (inc i) acc)))))))))

(defn- arithmetic-default-token? [tok]
  (or (= :number (:type tok))
      (and (= :op (:type tok)) (contains? #{"+" "-" "*" "/" "%"} (:text tok)))
      (punct? tok "(")
      (punct? tok ")")))

(defn- default-constraint-start? [tok next-tok]
  (let [word (kw-text tok)]
    (or (contains? #{"check" "unique" "primary" "references" "generated" "collate"} word)
        (and (= "not" word) (= "null" (kw-text next-tok))))))

(defn- arithmetic-default-parens [code start column-list-end]
  (loop [idx start, depth 0, operands 0]
    (let [token (nth code idx)]
      (if (and (< idx column-list-end) (arithmetic-default-token? token))
        (cond
          (punct? token "(") (recur (inc idx) (inc depth) operands)
          (punct? token ")") (when (pos? depth) (recur (inc idx) (dec depth) operands))
          (= :number (:type token)) (recur (inc idx) depth (inc operands))
          :else (recur (inc idx) depth operands))
        (when (and (zero? depth)
                   (<= 2 operands)
                   (or (= idx column-list-end)
                       (punct? token ",")
                       (default-constraint-start? token (nth code (inc idx) nil)))
                   (not= idx (match-paren-group code start)))
          (let [open (:pos (nth code start))
                last-token (nth code (dec idx))]
            (when (or (= :number (:type last-token)) (punct? last-token ")"))
              (let [close (:end last-token)]
                [[open open "("] [close close ")"]]))))))))

(defn- arithmetic-default-spans [code open close]
  (loop [idx (inc open), spans []]
    (if (>= idx close)
      spans
      (let [token (nth code idx)]
        (cond
          (punct? token "(")
          (recur (match-paren-group code idx) spans)

          (= "default" (kw-text token))
          (recur (inc idx) (into spans (arithmetic-default-parens code (inc idx) close)))

          :else (recur (inc idx) spans))))))

(defn arithmetic-default-paren-rule
  "Wrap a numeric arithmetic column DEFAULT that JSqlParser's column grammar
   cannot parse bare. Only numeric operands, arithmetic operators and grouped
   terms qualify, preserving PostgreSQL's restrictions on unwrapped defaults."
  [toks]
  (let [toks (drop-while #(= :comment (:type %)) toks)]
    (when (= "create" (kw-text (first toks)))
      (let [code (vec (remove #(= :comment (:type %)) toks))]
        (when-let [open (create-table-column-list-start code)]
          (let [close (dec (match-paren-group code open))]
            (when (punct? (nth code close nil) ")")
              (arithmetic-default-spans code open close))))))))

(defn json-path-operator-spacing-rule
  "Put a lexical boundary around PostgreSQL's `#>` and `#>>` operators.

   JSqlParser parses the spaced forms as JsonExpression, but reads a tight
   `value::jsonb#>array[...]` as the ordinary `>` comparison between a cast
   whose type name absorbed `#` and the array. PostgreSQL's regression SQL
   uses that whitespace-free spelling. The tokenizer already recognizes the
   complete operator and excludes strings/comments, so this rewrite is both
   narrow and representation-independent."
  [toks]
  (keep (fn [{:keys [type text pos end]}]
          (when (and (= :op type) (#{"#>" "#>>"} text))
            [pos end (str " " text " ")]))
        toks))

(defn hash-xor-rule
  "Rewrite PostgreSQL's bare `#` XOR operator to JSqlParser's `XOR`
   keyword. The tokenizer keeps strings, quoted identifiers and comments
   opaque, and the exact-token check leaves JSON `#>` / `#>>` untouched.

   JSqlParser assigns XOR a lower precedence than `&` / `|` / shifts;
   expr/normalize-xor-tree corrects that AST grouping after parsing."
  [toks]
  (keep (fn [{:keys [type text pos end]}]
          (when (and (= :op type) (= "#" text))
            [pos end " XOR "]))
        toks))

(def ^:private like-operator-spellings
  {"~~" " LIKE " "!~~" " NOT LIKE " "~~*" " ILIKE " "!~~*" " NOT ILIKE "})

(defn like-operator-rule
  "Spell PostgreSQL's LIKE operators as keywords. `~~ !~~ ~~* !~~*` ARE
   `LIKE`, `NOT LIKE`, `ILIKE`, `NOT ILIKE` (pg_operator: textlike and
   friends -- the keyword forms are parsed into these operators).
   JSqlParser has no such tokens and read `a ~~ b` as `a ~ (~b)`, a regex
   match against the bitwise NOT of the pattern. The tokenizer emits each
   spelling as one :op token and keeps strings and comments opaque."
  [toks]
  (keep (fn [{:keys [type text pos end]}]
          (when-let [kw (and (= :op type) (like-operator-spellings text))]
            [pos end kw]))
        toks))

(defn negative-numeric-scale-rule
  "Encode a negative NUMERIC/DECIMAL scale for JSqlParser.

   PostgreSQL stores scales as signed 11-bit values in atttypmod, while
   JSqlParser 5.2 rejects the minus token in `numeric(p,-s)`. Valid positive
   scales stop at 1000, so the packed range 1048..2047 is unambiguous and
   can be decoded immediately by the shared typmod readers. Strings and
  comments remain opaque because this matches classified tokens only."
  [toks]
  (let [significant (vec (remove #(= :comment (:type %)) toks))]
    (into []
          (keep (fn [i]
                  (let [type-tok (nth significant i nil)
                        open     (nth significant (inc i) nil)
                        precision (nth significant (+ i 2) nil)
                        comma    (nth significant (+ i 3) nil)
                        minus    (nth significant (+ i 4) nil)
                        scale    (nth significant (+ i 5) nil)
                        close    (nth significant (+ i 6) nil)]
                    (when (and (contains? #{"numeric" "decimal"} (kw-text type-tok))
                               (punct? open "(")
                               (= :number (:type precision))
                               (punct? comma ",")
                               (= :op (:type minus)) (= "-" (:text minus))
                               (= :number (:type scale))
                               (punct? close ")"))
                      (let [n (try (Long/parseLong (:text scale))
                                   (catch Exception _ nil))]
                        (when (and n (<= 0 n 1000))
                          [(:pos minus) (:end scale)
                           (str (bit-and (- n) 0x7ff))]))))))
          (range (count significant)))))

(defn wide-integer-literal-rule
  "Make integer literals wider than Java long parseable by JSqlParser.

   PostgreSQL assigns an integer constant to numeric when it does not fit
   int4 or int8. JSqlParser instead constructs LongValue and fails before
   we can apply PostgreSQL's type inference. Appending `e0` selects its
   DoubleValue AST without changing the number; our expression lowering
   rebuilds DoubleValue from its original token as BigDecimal, so no
   floating-point conversion or scale change occurs."
  [toks]
  (keep (fn [{:keys [type text end]}]
          (when (and (= :number type)
                     (not (re-find #"[.eE]" text))
                     (try
                       (Long/parseLong text)
                       false
                       (catch NumberFormatException _ true)))
            [end end "e0"]))
        toks))

(defn dollar-quoted-string-rule
  "Translate PostgreSQL dollar-quoted string literals to ordinary SQL string
   literals before JSqlParser sees them.

   JSqlParser 5.2 represents `$$body$$` as an unqualified Column instead of a
   StringValue. That is especially dangerous for casts: `$$''$$::json` was
   resolved as a missing column and returned zero rows instead of invoking the
   json input function. Our tokenizer already recognizes complete untagged and
   tagged dollar quotes as one :string token and exposes their decoded body, so
   this rewrite is lexical and cannot affect placeholders, quoted identifiers,
   comments, or dollar signs inside another string. Doubling single quotes
   preserves the body under standard-conforming string semantics."
  [toks]
  (keep (fn [{:keys [type value pos end dollar-quoted? closed?]}]
          (when (and (= :string type)
                     dollar-quoted?
                     closed?)
            [pos end (str "'" (str/replace value "'" "''") "'")]))
        toks))

(def ^:private relation-position-words
  "Words after which a table name may appear, so a `*` following that
   name is the inheritance marker rather than multiplication."
  #{"from" "join" "update" "into" "only"})

(defn inheritance-star-rule
  "`FROM parent*` means \"and every table that inherits from it\", which
   is already what a bare `parent` means -- PostgreSQL has defaulted to
   including descendants since 7.1, and the `*` is the old explicit
   spelling kept for compatibility. JSqlParser has no such syntax, so
   the marker is dropped.

   Only after a word that introduces a relation, so the `*` in
   `SELECT a * b FROM t` and `SELECT count(*)` is untouched."
  [toks]
  (let [sig (vec (remove #(= :comment (:type %)) toks))]
    (keep (fn [i]
            (let [prev (nth sig (dec i) nil)
                  t (nth sig i nil)
                  nxt (nth sig (inc i) nil)]
              (when (and (= :op (:type nxt)) (= "*" (:text nxt))
                         (contains? #{:ident :quoted} (:type t))
                         prev (= :ident (:type prev))
                         (contains? relation-position-words
                                    (str/lower-case (:text prev))))
                [(:pos nxt) (:end nxt) ""])))
          (range 1 (count sig)))))

(defn only-keyword-rule
  "Preserve ONLY on the individual table token as a parser comment.
   JSqlParser rejects ONLY in JOIN and DELETE, and omits it from the
   Table node for a FROM item. The table's first token retains comments."
  [toks]
  (let [sig (vec (remove #(= :comment (:type %)) toks))]
    (keep (fn [i]
            (let [prev (nth sig (dec i) nil)
                  t (nth sig i nil)
                  nxt (nth sig (inc i) nil)]
              (when (and (= :ident (:type t))
                         (= "only" (str/lower-case (:text t)))
                         (contains? #{:ident :quoted} (:type nxt))
                         prev (= :ident (:type prev))
                         (contains? #{"from" "join" "update"}
                                    (str/lower-case (:text prev))))
                ;; Through to the next token's start, so the space goes too.
                [(:pos t) (:pos nxt) (if-let [marker params/*only-table-marker*]
                                       (str marker " ")
                                       "")])))
          (range 1 (count sig)))))

(defn order-by-using-rule
  "`ORDER BY x USING <` is PostgreSQL's way of naming the ordering
   OPERATOR rather than a direction, and JSqlParser has no such clause.
   For the btree ordering operators it is exactly a direction -- `<` is
   ASC and `>` is DESC (`<=` / `>=` likewise; PostgreSQL resolves them
   through the same operator family) -- so the clause is rewritten to
   the direction it means. Any other operator is left alone, and the
   parse error that follows is the truthful answer: we cannot order by
   an arbitrary operator.

   `select`, `select_distinct` and `select_distinct_on` all trip on this
   in their first statements."
  [toks]
  (let [sig (vec (remove #(= :comment (:type %)) toks))
        n (count sig)]
    (loop [i 0, in-order-by? false, acc []]
      (if (>= i n)
        acc
        (let [t (nth sig i)
              kw (kw-text t)]
          (cond
            (and (= "order" kw) (= "by" (kw-text (nth sig (inc i) nil))))
            (recur (+ i 2) true acc)

            ;; ORDER BY ends at the first clause that can follow it.
            (and in-order-by? (contains? #{"limit" "offset" "fetch" "for" "union"
                                           "intersect" "except" "window"} kw))
            (recur (inc i) false acc)

            (and in-order-by? (= "using" kw))
            (let [op (nth sig (inc i) nil)
                  dir (case (:text op)
                        ("<" "<=") "ASC"
                        (">" ">=") "DESC"
                        nil)]
              (if dir
                (recur (+ i 2) true (conj acc [(:pos t) (:end op) dir]))
                (recur (inc i) true acc)))

            :else (recur (inc i) in-order-by? acc)))))))

(defn select-into-table-rule
  "`SELECT … INTO [TABLE|TEMP|UNLOGGED] name … FROM …` creates a table
   from the result, which is `CREATE TABLE name AS SELECT …` spelled the
   other way round. JSqlParser has no INTO clause in a SELECT, so the
   clause is lifted to the front and the statement becomes the CREATE
   TABLE AS it means.

   Only the top-level form is rewritten: `INSERT … SELECT` has no INTO
   of this kind, and PL/pgSQL's `SELECT INTO variable` never reaches
   this layer."
  [toks]
  (let [sig (vec (remove #(= :comment (:type %)) toks))
        n (count sig)
        first-kw (kw-text (first sig))]
    (when (= "select" first-kw)
      (loop [i 1, depth 0]
        (if (>= i n)
          []
          (let [t (nth sig i)
                kw (kw-text t)]
            (cond
              (punct? t "(") (recur (inc i) (inc depth))
              (punct? t ")") (recur (inc i) (dec depth))
              (and (zero? depth) (= "from" kw)) []
              (and (zero? depth) (= "into" kw))
              ;; `INTO [TABLE|TEMPORARY|TEMP|UNLOGGED] <name>`. The
              ;; persistence words are kept: they mean the same thing in
              ;; front of CREATE TABLE, and `INTO TEMP t` is a temporary
              ;; table however it is spelled.
              (let [[after mods]
                    (loop [j (inc i), mods []]
                      (let [w (kw-text (nth sig j nil))]
                        (cond
                          (= "table" w) (recur (inc j) mods)
                          (contains? #{"temp" "temporary" "unlogged" "local" "global"} w)
                          (recur (inc j) (conj mods (:text (nth sig j))))
                          :else [j mods])))
                    name-tok (nth sig after nil)]
                (when (and name-tok (= :ident (:type name-tok)))
                  [;; drop the INTO clause where it stands …
                   [(:pos t) (:end name-tok) ""]
                   ;; … and say the same thing in front of the SELECT.
                   [(:pos (first sig)) (:pos (first sig))
                    (str "CREATE " (str/join " " mods) (when (seq mods) " ")
                         "TABLE " (:text name-tok) " AS ")]]))
              :else (recur (inc i) depth))))))))

(defn adjacent-string-literal-rule
  "Two string literals separated by a NEWLINE are one string in SQL --
   `'first line'` then `' - next line'` is `'first line - next line'`.
   PostgreSQL requires the newline (without one the two are a syntax
   error); JSqlParser accepts neither. Each adjacent pair is folded, so a
   run of any length collapses to one literal."
  [toks]
  (let [sig (vec (remove #(= :comment (:type %)) toks))
        n (count sig)]
    (loop [i 0, acc []]
      (if (>= i (dec n))
        acc
        (let [a (nth sig i)
              b (nth sig (inc i))]
          (if (and (= :string (:type a)) (= :string (:type b)))
            ;; Fold b into a: drop b's opening quote and a's closing one.
            (recur (inc i)
                   (conj acc [(dec (:end a)) (inc (:pos b)) ""]))
            (recur (inc i) acc)))))))

;; ============================================================================
;; Canonical rule set for preprocess-sql
;; ============================================================================

(defn- substring-length-only [code open close]
  (loop [idx (inc open) length-token nil]
    (if (>= idx close)
      length-token
      (let [token (get code idx)
            word (kw-text token)]
        (cond
          (punct? token "(") (recur (match-paren-group code idx) length-token)
          (punct? token ",") nil
          (and (= "from" word) (not= "distinct" (kw-text (get code (dec idx))))) nil
          (= "for" word) (when-not length-token (recur (inc idx) token))
          :else (recur (inc idx) length-token))))))

(defn- substring-length-only-rule [toks]
  (when (some #(and (ident-tok? %) (.equalsIgnoreCase "substring" ^String (:text %))) toks)
    (let [code (into [] (remove #(= :comment (:type %))) toks)]
      (mapcat (fn [idx]
                (let [open (inc idx)
                      token (get code idx)]
                  (when (and (= "substring" (kw-text token))
                             (punct? (get code open) "(")
                             (not (punct? (get code (dec idx)) ".")))
                    (let [close (dec (match-paren-group code open))]
                      (when (punct? (get code close) ")")
                        (when-let [length-token (substring-length-only code open close)]
                          (let [end (:pos (get code close))]
                            ;; PostgreSQL inserts a start of 1 and coerces
                            ;; the length to int4 before resolving the call.
                            [[(:pos length-token) (:end length-token) "FROM 1 FOR ("]
                             [end end ")::int4"]])))))))
              (range (count code))))))

(defn- distinct-on-close? [toks close]
  (loop [i (dec close) depth 1]
    (let [token (get toks i)]
      (cond
        (nil? token) false
        (punct? token ")") (recur (dec i) (inc depth))
        (punct? token "(") (if (= 1 depth)
                             (and (= "on" (kw-text (get toks (dec i))))
                                  (= "distinct" (kw-text (get toks (- i 2)))))
                             (recur (dec i) (dec depth)))
        :else (recur (dec i) depth)))))

(defn- at-local-rule [toks]
  (when (some #(and (ident-tok? %) (.equalsIgnoreCase "local" ^String (:text %))) toks)
    (let [toks (into [] (remove #(= :comment (:type %))) toks)]
      (keep-indexed
       (fn [i token]
         (when (and (= "local" (kw-text token))
                    (= "at" (kw-text (get toks (dec i)))))
           (let [lhs-index (- i 2)
                 lhs (get toks lhs-index)
                 word (kw-text lhs)
                 before (kw-text (get toks (dec lhs-index)))]
             ;; AT can also name the column in SELECT at local, where LOCAL
             ;; is its output alias. A postfix expression must have a left
             ;; operand, including after a DISTINCT ON projection prefix.
             (when (and (or (#{:ident :quoted :string :number :param} (:type lhs))
                            (punct? lhs "]")
                            (and (punct? lhs ")")
                                 (not (distinct-on-close? toks lhs-index))))
                        (not (#{"select" "all" "distinct" "returning" "when" "then" "else"
                                "not" "and" "or" "from" "where" "having" "as"} word))
                        (not (and (= "by" word) (#{"order" "group" "partition"} before)))
                        (not (and (= "zone" word) (= "time" before)
                                  (= "at" (kw-text (get toks (- lhs-index 2)))))))
               [(:pos (nth toks (dec i))) (:end token)
                "AT TIME ZONE (pg_catalog.current_setting('TimeZone'))"]))))
       toks))))

(def default-rules
  "Token-driven rewrites applied in `datahike.pg.sql/preprocess-sql`
   before JSqlParser sees the SQL. Each rule operates on tokens, not
   on raw source, so a keyword the rule matches inside a string literal
   or comment is invisible to it.

   Order matters only for rules that target the same source span; all
   rules here are disjoint."
  [path-type-name-rule
   inline-references-rule
   table-level-fk-match-rule
   alter-add-check-rule
   create-index-anonymous-rule
   select-from-rule
   quote-reserved-alias-rule
   inheritance-star-rule
   only-keyword-rule
   order-by-using-rule
   select-into-table-rule
   adjacent-string-literal-rule
   at-local-rule
   substring-length-only-rule
   collate-rule
   operator-paren-rule
   primary-key-only-body-rule
   public-inheritance-rule
   type-using-rule
   drop-column-restrict-rule
   reserved-column-name-rule
   boolean-is-rule
   default-fn-call-paren-rule
   arithmetic-default-paren-rule
   negative-numeric-scale-rule
   wide-integer-literal-rule
   dollar-quoted-string-rule
   hash-xor-rule
   like-operator-rule
   json-path-operator-spacing-rule
   table-oids-rule
   partition-by-rule])
