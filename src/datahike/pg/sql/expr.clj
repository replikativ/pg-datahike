(ns datahike.pg.sql.expr
  "Expression + predicate translation.

   Converts JSqlParser expression nodes (arithmetic, comparisons, CASE,
   CAST, function calls, IN / BETWEEN / EXISTS subqueries, JSON
   operators, …) into Datalog find-element expressions and
   where-clause predicates.

   Two families of entry points:

   - **Expression side** (`translate-expr`): evaluates to a value or
     binds a var. Produces `?v` symbols via materialization when the
     result feeds into a SELECT projection, ORDER BY key, aggregate
     argument, or outer SQL function call.

   - **Predicate side** (`translate-predicate`): produces a vec of
     Datalog where-clauses that filter rows. Recursively handles
     AND / OR / NOT, comparison ops with three-valued-logic null
     guards, IN-list / IN-subquery, BETWEEN, IS NULL, EXISTS and
     NOT EXISTS (including the correlated-subquery path with
     entity-var unification + not-join fallback), LIKE / ILIKE,
     JSON operators (@>, <@, ?, ?|, ?&), and regex match.

   `translate-expr` and `translate-predicate` are mutually recursive
   through `translate-case-expr` (WHEN predicates) and
   `translate-comparison` (operand expressions). Everything lives in
   one namespace so the recursion is a regular in-ns `declare` and
   doesn't cross any ns boundary.

   Back-edge to sql.clj: the EXISTS / IN-subquery branches need to
   recursively re-enter the parser for sub-SQL. Rather than import
   `datahike.pg.sql` (which would create a load cycle), we receive
   `parse-sql` through the ctx's `:parse-sql` slot — populated by
   `datahike.pg.sql/parse-sql` at top-level ctx construction and
   inherited by sub-ctxs (for CTE / correlated subquery / derived
   tables) when they copy from their outer ctx.

   Every translate-* fn takes a ctx first-argument (built by
   `datahike.pg.sql.ctx/make-ctx`) and returns either a value, a
   fresh var, or a vector of where-clauses (for the predicate side).
   Side effects flow through the ctx's atoms (`:where-clauses`,
   `:in-args`, `:param-placeholders`, `:entity-vars`, `:col->var`)."
  (:require [clojure.set :as set]
            [datahike.api :as d]
            [datahike.db.interface :as dbi]
            [datahike.pg.sql.oid-infer :as oid-infer]
            [datahike.pg.sql.assignment-target :as assignment-target]
            [clojure.string :as str]
            [datahike.pg.arrays :as pg-arr]
            [datahike.pg.bits :as pg-bits]
            [datahike.pg.catalog.objects :as catalog-objects]
            [datahike.pg.catalog.regoid :as regoid]
            [datahike.pg.pg-catalog :as pg-catalog]
            [datahike.pg.errors :as errors]
            [datahike.pg.records :as pg-rec]
            [datahike.pg.geo :as geo]
            [datahike.pg.mac :as mac]
            [datahike.pg.jsonb :as jb]
            [datahike.pg.locks :as locks]
            [datahike.pg.schema :as pgs]
            [datahike.pg.sequence :as sequence]
            [datahike.pg.datetime.carrier :as carrier]
            [datahike.pg.datetime.in :as in]
            [datahike.pg.sql.cast :as sql-cast]
            [datahike.pg.sql.coerce :as coerce]
            [datahike.pg.input :as input]
            [datahike.pg.sql.ctx :as ctx]
            [datahike.pg.sql.derived :as derived]
            [datahike.pg.sql.fns :as fns]
            [datahike.pg.plpgsql.parse :as pl-parse]
            [datahike.pg.plpgsql.exec :as pl-exec]
            [datahike.pg.sql.classify :as cls]
            [datahike.pg.sql.guc :as guc]
            [datahike.pg.sql.params :as params]
            [datahike.pg.sql.rewrite :as rw]
            [datahike.pg.sql.set-ops :as set-ops]
            [datahike.pg.types :as types]
            [datahike.pg.tsearch :as tsearch]
            [datahike.pg.vector :as pg-vector]
            [datahike.pg.resolve :as pg-resolve])
  (:import [net.sf.jsqlparser.schema Column Table]
           [net.sf.jsqlparser.expression
            Alias ArrayExpression Function LongValue DoubleValue StringValue NullValue
            BooleanValue Parenthesis NotExpression CaseExpression WhenClause
            SignedExpression CastExpression TimeKeyExpression JsonExpression
            ExtractExpression TrimFunction BinaryExpression
            TimezoneExpression ArrayConstructor JdbcParameter JdbcNamedParameter
            RowConstructor IntervalExpression]
           [net.sf.jsqlparser.expression.operators.relational
            DoubleAnd EqualsTo ExistsExpression ExpressionList
            GreaterThan GreaterThanEquals InExpression IsBooleanExpression
            IsDistinctExpression IsUnknownExpression
            IsNullExpression JsonOperator LikeExpression MinorThan
            MinorThanEquals NotEqualsTo ParenthesedExpressionList
            RegExpMatchOperator Matches Between GeometryDistance CosineSimilarity]
           [net.sf.jsqlparser.expression.operators.conditional
            AndExpression OrExpression XorExpression]
           [net.sf.jsqlparser.expression.operators.arithmetic
            Addition Subtraction Multiplication Division Modulo Concat
            BitwiseAnd BitwiseOr BitwiseXor BitwiseLeftShift BitwiseRightShift]
           [net.sf.jsqlparser.statement.select
            PlainSelect SelectItem AllColumns ParenthesedSelect Join Values
            Select SetOperationList FromItem ParenthesedFromItem OrderByElement WithItem]
           [net.sf.jsqlparser.parser CCJSqlParserUtil]))

(defn- unwrap-parenthesed-select
  "The select inside any number of parentheses."
  [node]
  (if (instance? ParenthesedSelect node)
    (recur (.getSelect ^ParenthesedSelect node))
    node))

(def ^:dynamic *defer-stateful-projection?*
  "True only while translating an ordinary SELECT-list expression."
  false)

(def ^:dynamic *defer-all-projection-computations?*
  "True while lowering an INSERT SELECT source for row-wise evaluation."
  false)

(set! *warn-on-reflection* true)

;; Unqualified alias so the copied body's `unquote-ident` reads from
;; params — same pattern used by ctx / catalog / ddl.
(def ^:private unquote-ident params/unquote-ident)

;; ---------------------------------------------------------------------------
;; Forward declarations for the mutually-recursive translate-* family.

(declare jsonb-column? json-column? reject-json-operator!)
(declare coerce-unknown-literal coerce-comparison-operands catalog-def-lookup! statement-clock
         column-vtype column-pg-type)

(def ^:private ^:const max-inline-numeric-precision
  "BigDecimals wider than this travel as Datalog inputs instead of query-form
   constants. The cutoff is far above ordinary application numerics while
   bounding the cost of Clojure's scale-insensitive numeric hash."
  4096)
(declare source-oid string-value-text op-sym->sql render-view-definition)

(defn- session-schema-path [ctx state]
  (let [db (or params/*runtime-db* (:db ctx))
        path (or (some-> state deref :search-path) ["$user" "public"])]
    (if (and db (contains? (dbi/-schema db) :datahike.pg.object/identity-key))
      (mapv :datahike.pg.object/name (catalog-objects/explicit-search-namespaces db path types/pg-role-name))
      (into [] (comp (filter #{"public" "pg_catalog"}) (distinct)) path))))

(declare translate-expr
         column-value!
         translate-predicate
         translate-case-expr
         translate-cast-expr
         translate-predicate-expr
         translate-comparison
         check-comparison-types!
         translate-function-call
         translate-binary-arith
         strict-subquery-values
         strict-subquery-rows
         strict-subquery-row
         strict-scalar-subquery
         scalar-subquery-output-oid
         array-subquery-output-oid
         in-left-asts
         row-expression?
         row-comparison-expression?
         translate-row-comparison
         analyze-in-subquery!
         analyze-exists-subquery!
         uncorrelated-in-values-var!
         uncorrelated-in-rows-var!
         row-in-result-var!
         outer-alias-set
         correlated-in-var!
         correlated-row-in-var!
         operand-type-oid
         flatten-json-chain
         interpret-form
         parse-timestamp-string)

(defn- numeric-target-for-oid [oid]
  (when oid
    (case (long oid)
      21 :long
      23 :long
      20 :long
      700 :float
      701 :double
      1700 :bigdec
      nil)))

(defn- coerce-function-unknowns
  "Apply a function spec's argument-resolution rule to raw AST operands.
   PostgreSQL uses a known argument type to resolve unknown literals in
   homogeneous calls (for example div(numeric, unknown))."
  [ctx fname arg-exprs]
  (let [{rule :unknown-args arg-oids :arg-oids} (get fns/sql-function-specs fname)
        homogeneous-count (cond
                            (= :homogeneous rule) (count arg-exprs)
                            (map? rule) (:homogeneous-prefix rule))]
    (cond
      ;; PostgreSQL's unknown literal inputs are coerced during analysis,
      ;; even when a separate argument will make a strict call return NULL.
      (= :declared rule)
      (do (fns/check-arity! fname (count arg-exprs))
          (mapv (fn [arg oid]
                  (if (instance? StringValue arg)
                    (let [text (string-value-text arg)]
                      (if (= oid types/oid-jsonpath)
                        (jb/jsonpath-literal text)
                        (sql-cast/cast-scalar text (types/oid->pg-name oid) {})))
                    arg))
                arg-exprs arg-oids))

      homogeneous-count
      (let [homogeneous-args (take homogeneous-count arg-exprs)
            targets (keep #(numeric-target-for-oid
                            (try (source-oid ctx %)
                                 (catch Throwable _ nil)))
                          homogeneous-args)
            ;; Resolve from every known argument, not merely the first.
            ;; PostgreSQL promotes integer + numeric to numeric, and a
            ;; float argument outranks numeric for these overloads.
            rank {:long 0 :bigdec 1 :float 2 :double 3}
            target (when (seq targets) (apply max-key rank targets))]
        (if target
          (mapv (fn [idx arg]
                  (if (and (< idx homogeneous-count)
                           (instance? StringValue arg))
                    (coerce/coerce-numeric (string-value-text arg) target)
                    arg))
                (range) arg-exprs)
          arg-exprs))
      :else arg-exprs)))

(defn- no-such-function
  "42883 for a call with no matching overload, worded as PostgreSQL's
   ParseFuncOrColumn does."
  [fname arg-oids]
  (errors/pg-error
   :undefined-function
   {:message (str "function " fname "("
                  (str/join ", " (map #(get types/oid->pg-name % "unknown") arg-oids))
                  ") does not exist")
    :hint (str "No function matches the given name and argument "
               "types. You might need to add explicit type casts.")}))

(defn- ambiguous-function [fname arg-oids]
  (errors/pg-error :ambiguous-function
                   {:message (str "function " fname "("
                                  (str/join ", " (map #(get types/oid->pg-name % "unknown") arg-oids))
                                  ") is not unique")
                    :hint (str "Could not choose a best candidate function. "
                               "You might need to add explicit type casts.")}))

(defn- call-arg-oids
  "The argument types a 42883 names: an untyped literal is PostgreSQL's
   `unknown`, and so is an argument this layer cannot type."
  [ctx arg-exprs]
  (mapv (fn [arg]
          (when-not (oid-infer/untyped-literal? arg)
            (try (source-oid ctx arg)
                 (catch Throwable _ nil))))
        arg-exprs))

(defn- validate-function-argument-types!
  "Validate extension-function signatures during analysis. Untyped string and
   NULL literals remain eligible for PostgreSQL's unknown coercion; a known,
   incompatible type means function lookup failed and must be 42883, not a
   later typinput error."
  [ctx fname arg-exprs]
  (when-let [expected (get-in fns/sql-function-specs [fname :arg-oids])]
    (let [actual (call-arg-oids ctx arg-exprs)]
      (when (some false?
                  (map (fn [want got] (or (nil? got) (types/implicit-coercible? got want)))
                       expected actual))
        (throw (no-such-function fname actual))))))

(defn validate-aggregate-call!
  "PostgreSQL resolves an aggregate by its argument types at analysis
   (ParseFuncOrColumn); no overload means 42883. Checked against every
   pg_proc aggregate signature. Without this, `sum(text)` failed at run
   time with a ClassCastException (XX000), `sum(text) OVER ()` with 0A000,
   and `bool_and(int)` silently answered false. Untyped literals and
   expressions we cannot type are accepted."
  [ctx fname arg-exprs]
  (let [arg-exprs (remove #(instance? net.sf.jsqlparser.statement.select.AllColumns %) arg-exprs)
        unknown? (mapv oid-infer/untyped-literal? arg-exprs)
        oids (call-arg-oids ctx arg-exprs)]
    (case (types/aggregate-resolution fname oids unknown?)
      :none (throw (no-such-function fname oids))
      :ambiguous (throw (ambiguous-function fname oids))
      nil)))

(def ^:private vector-function-names
  "pgvector installs these in its extension schema, which is public in
   our compatibility profile, not in pg_catalog."
  #{"vector_dims" "vector_norm" "l2_distance"
    "vector_l2_squared_distance" "l1_distance" "inner_product"
    "cosine_distance"})

(defn resolution-name
  "The lower-cased name a call resolves under.

   A qualifier is dropped only when it names the schema the function
   actually lives in -- `pg_catalog` for the builtins (pgjdbc and
   friends qualify their catalog calls), `public` for the pgvector
   functions. Every other spelling keeps its qualifier and so resolves
   to nothing, which is PostgreSQL's answer too: `public.upper('a')` is
   42883 there, because `upper` is in pg_catalog.

   Every path that reads a function name goes through this: the scalar
   translator, the aggregate and window paths, and a FROM-clause
   function. `pg_catalog.count(*)` used to report that `count` does not
   exist, on a server where `count(*)` answers."
  [^String name]
  (let [;; JSqlParser renders a qualified ANALYTIC name with a space
        ;; (`pg_catalog row_number`), not with the dot it parsed.
        spaced (str/replace name \space \.)
        ;; A QUOTED name keeps its case and loses its quotes; an unquoted
        ;; one folds down, which is all quoting does in PostgreSQL's
        ;; lexer. The quotes used to stay part of the name, so
        ;; `SELECT "upper"('a')` and psycopg2's `SELECT "pg_notify"(…)`
        ;; -- it quotes every identifier it composes -- resolved to
        ;; nothing and answered 42883.
        fold (fn [^String seg]
               (if (and (> (count seg) 1)
                        (str/starts-with? seg "\"") (str/ends-with? seg "\""))
                 (str/replace (subs seg 1 (dec (count seg))) "\"\"" "\"")
                 (str/lower-case seg)))
        raw-name (str/join "." (map fold (str/split spaced #"\.")))
        strip (fn [^String prefix] (subs raw-name (count prefix)))]
    (cond
      (str/starts-with? raw-name "pg_catalog.")
      (let [n (strip "pg_catalog.")]
        (if (contains? vector-function-names n) raw-name n))

      (str/starts-with? raw-name "public.")
      (let [n (strip "public.")]
        (if (contains? vector-function-names n) n raw-name))

      :else raw-name)))

(defn call-node-name+args
  "[name, argument expressions] of a call node -- a plain Function or an
   AnalyticExpression (OVER / FILTER / WITHIN GROUP) -- or nil for
   anything else."
  [node]
  (cond
    (instance? Function node)
    (let [^Function f node]
      [(resolution-name (.getName f))
       (if (.isAllColumns f) [] (vec (or (.getParameters f) [])))])

    (instance? net.sf.jsqlparser.expression.AnalyticExpression node)
    (let [^net.sf.jsqlparser.expression.AnalyticExpression a node
          e (.getExpression a)]
      ;; lag/lead/nth_value keep their later arguments in the
      ;; offset and default slots rather than in the expression.
      [(resolution-name (.getName a))
       (-> (cond
             (nil? e) []
             (instance? ExpressionList e) (vec e)
             :else [e])
           (into (remove nil?) [(.getOffset a) (.getDefaultValue a)]))])

    :else nil))

(defn validate-aggregate-node!
  "`validate-aggregate-call!` for an aggregate call node: a plain Function
   or an AnalyticExpression (OVER / FILTER). Names that are not PostgreSQL
   aggregates are left to the function lookup."
  [ctx node]
  (let [[fname args] (call-node-name+args node)]
    (when fname
      (validate-aggregate-call! ctx fname args))))

(defn known-function-name?
  "True for a name that IS a function -- PostgreSQL's catalog decides,
   as it does when it tells 42883 (\"no such function\") from 42809
   (\"there is one, but not of the kind this clause needs\"), plus the
   names we implement beyond pg_proc (the extension manifest: pgvector
   distances, `uuidv4`, `date_add`, …).

   Asking our own implementation tables alone got this wrong in both
   directions for the names `translate-function-call` handles by
   literal string and tabulates nowhere: `nextval('s') OVER ()` said
   the function does not exist, on a server where `nextval('s')`
   answers."
  [fname]
  (or (types/proc-name? fname)
      (contains? oid-infer/sql-fn->return-oid fname)
      (contains? fns/sql-function-specs fname)
      (contains? fns/sql-fn->clj-fn fname)))

(defn- function-candidates
  "Every stored `LANGUAGE sql` overload of this name taking this many
   arguments."
  [db fname arity]
  (when db
    (mapv #(d/entity db (first %))
          (d/q '{:find [?e] :in [$ ?n ?a]
                 :where [[?e :datahike.pg.function/name ?n]
                         [?e :datahike.pg.function/arity ?a]]}
               db fname arity))))

(defn- candidate-accepts?
  "Whether `cand`'s declared argument types can take a call with these
   actual argument OIDs. An OID of nil is an untyped literal --
   PostgreSQL's `unknown`, which fits anything -- and two types in the
   same cast category (int2/int4/int8, or the string types) are
   interchangeable here because PostgreSQL would coerce between them.

   This is a coarse stand-in for `func_select_candidate`
   (parse_func.c). It is deliberately permissive: its job is to keep a
   call off an overload whose body would be nonsense for it, not to
   reproduce PostgreSQL's preference ranking."
  [db cand actual-oids]
  (let [declared (read-string (:datahike.pg.function/arg-types cand))]
    (every? true?
            (map (fn [decl-name actual-oid]
                   (or (nil? actual-oid)
                       (let [decl-oid (oid-infer/sql-type-name->oid decl-name db)]
                         (or (nil? decl-oid)
                             (= decl-oid actual-oid)
                             (when-let [category (types/cast-category (types/oid->pg-name decl-oid))]
                               (= category (types/cast-category (types/oid->pg-name actual-oid))))))))
                 declared actual-oids))))

(defn- all-text-params? [cand]
  (let [declared (read-string (:datahike.pg.function/arg-types cand))]
    (and (seq declared)
         (every? #{"text"} declared))))

(defn user-sql-function
  "The stored `LANGUAGE sql` function a call of this name and these
   argument types resolves to, or nil when none does.

   One overload of the arity is used as-is. An exact declared signature
   wins among several overloads. Otherwise filter by coercion; if that leaves more
   than one and every argument is an untyped literal, the all-`text`
   overload wins, which is PostgreSQL's unknown-prefers-text rule and
   the case `polymorphism` exercises (`dfunc('Hi','City')` is the
   text/text overload, not int/int). Anything still ambiguous resolves
   to nothing and the caller raises 42883."
  [db fname arity actual-oids]
  (let [cands (function-candidates db fname arity)]
    (cond
      (empty? cands) nil
      (= 1 (count cands)) (first cands)
      :else
      (or (when (every? some? actual-oids)
            (some (fn [cand]
                    (let [declared (read-string (:datahike.pg.function/arg-types cand))]
                      (when (= actual-oids (mapv #(oid-infer/sql-type-name->oid % db) declared))
                        cand)))
                  cands))
          (let [fits (filterv #(candidate-accepts? db % actual-oids) cands)]
            (cond
              (= 1 (count fits)) (first fits)
              (and (> (count fits) 1) (every? nil? actual-oids))
              (first (filter all-text-params? fits))
              :else nil))))))

(defn- sql-function-body-expr
  "The single expression a `LANGUAGE sql` body returns, when the body is
   one `SELECT <expr>` with nothing else -- no FROM, no WHERE, no
   grouping, no ordering, no set operation. That is the shape
   PostgreSQL's `inline_function` accepts, and the only one this inlines
   so far: a body with a FROM is a subquery, which needs the caller's
   arguments substituted into the AST rather than into this translation.

   nil when the body is any other shape; the caller turns that into a
   0A000 naming the function."
  [^String body]
  (try
    (let [stmt (CCJSqlParserUtil/parse body)]
      (when (instance? PlainSelect stmt)
        (let [^PlainSelect ps stmt
              items (.getSelectItems ps)]
          (when (and (= 1 (count items))
                     (nil? (.getFromItem ps))
                     (nil? (.getWhere ps))
                     (nil? (.getGroupBy ps))
                     (nil? (.getHaving ps))
                     (nil? (.getOrderByElements ps))
                     (nil? (.getLimit ps))
                     (nil? (.getDistinct ps))
                     (nil? (.getWithItemsList ps)))
            (.getExpression ^SelectItem (first items))))))
    (catch Throwable _ nil)))

(defn- sql-function-body-subquery
  "The body as a scalar subquery -- `(SELECT max(i) FROM t)` -- for a
   body that is one SELECT but not a bare expression. nil when the body
   is not a single SELECT at all."
  [^String body]
  (try
    (let [stmt (CCJSqlParserUtil/parse body)]
      (when (or (instance? PlainSelect stmt) (instance? SetOperationList stmt))
        (doto (ParenthesedSelect.)
          (.setSelect ^Select stmt))))
    (catch Throwable _ nil)))

(defn from-sql-function
  "The stored `LANGUAGE sql` overload of this name and arity for use as
   a RELATION, or nil.

   Not only set-returning ones: PostgreSQL puts any function in FROM,
   and a scalar one is a relation of a single row and a single column.
   `SELECT * FROM getrngfunc1(1) AS t1` is one row in PostgreSQL's own
   `rangefuncs`, and refusing it was both wrong and worded as though
   the function were set-returning.

   FROM position has no argument types to resolve with -- the arguments
   are constant expressions, not typed values -- so a name with several
   overloads of the same arity resolves to nothing rather than a guess."
  [db fname arity]
  (let [cands (function-candidates db fname arity)]
    (when (= 1 (count cands)) (first cands))))

(defn substitute-function-args
  "The body with every parameter reference replaced by the SQL text of
   the matching argument, parenthesised so precedence survives:
   `SELECT * FROM t WHERE i > n` called as `f(1+1)` becomes
   `SELECT * FROM t WHERE i > (1+1)`.

   This is `substitute_actual_parameters` (clauses.c) done on the source
   rather than the AST, because the consumer re-parses it anyway. The
   tokenizer is the classifier's, so a parameter's name inside a string
   literal, a comment or a quoted identifier is left alone.

   A name is a parameter only when it stands alone: `t.n` and `n.x` are
   qualified references, and PostgreSQL would call a bare `n` that is
   also a column of the body's FROM ambiguous rather than either one.

   Returns nil when an argument is used more than once and is not a bare
   literal or column -- duplicating it would evaluate it twice, which is
   the case `inline_function` refuses over."
  [^String body arg-names arg-exprs]
  (let [by-name (into {} (keep-indexed (fn [i nm]
                                         (when nm [(str/lower-case nm) i]))
                                       arg-names))
        texts (mapv #(str "(" (str %) ")") arg-exprs)
        ;; Safe to write more than once: a literal or a bare column
        ;; reference. Anything else -- a function call, a subquery, an
        ;; arithmetic expression -- would be EVALUATED twice, which is
        ;; the hazard `inline_function` declines over. `ast-columns` is
        ;; not the test: it does not descend into a subselect, so a
        ;; scalar subquery looked constant.
        simple? (mapv #(or (instance? Column %)
                           (instance? LongValue %)
                           (instance? StringValue %)
                           (instance? DoubleValue %)
                           (instance? NullValue %)
                           (instance? JdbcParameter %))
                      arg-exprs)
        uses (atom (vec (repeat (count arg-exprs) 0)))
        toks (vec (cls/tokenize-all body))
        spans (keep (fn [[prev t nxt]]
                      (let [idx (cond
                                  (= :param (:type t)) (some-> (:idx t) dec)
                                  (and (= :ident (:type t))
                                       (not= "." (:text prev))
                                       (not= "." (:text nxt)))
                                  (get by-name (str/lower-case (:text t))))]
                        (when (and idx (< -1 idx (count texts)))
                          (swap! uses update idx inc)
                          [(:pos t) (:end t) (nth texts idx)])))
                    (map vector (cons nil toks) toks (concat (rest toks) [nil])))
        spans (vec spans)]
    (when (every? true?
                  (map-indexed (fn [i n] (or (< n 2) (nth simple? i true)))
                               @uses))
      (rw/rewrite body (list (constantly spans))))))

(defn- strict-null-guard
  "A STRICT function is NULL whenever any argument is NULL, whatever its
   body says: a strict function whose body ignores its parameter and
   returns a constant still answers NULL for a NULL argument.

   Inlining alone loses that -- the body no longer knows it was reached
   through a strict call -- which is why PostgreSQL's `inline_function`
   refuses to inline a strict function unless its body uses every
   parameter AND contains only strict constructs. Guarding the result
   instead keeps the bodies PostgreSQL gives up on (a COALESCE or a CASE
   inside a strict function) while answering what PostgreSQL answers.

   The one thing this does not reproduce is that PostgreSQL never
   EVALUATES the body of a strict call: a body that raised on a NULL
   argument would raise here and answer NULL there."
  [ctx values result]
  (let [fn-param (symbol (str "?pg-strict" (swap! (:var-counter ctx) inc)))
        guard (fn [& args]
                (if (some #(or (nil? %) (fns/sql-null? %)) (butlast args))
                  :__null__
                  (last args)))
        result-var (ctx/fresh-var! ctx)]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj guard)
    (swap! (:where-clauses ctx) conj
           [(apply list fn-param (concat values [result])) result-var])
    result-var))

(defn inline-sql-function
  "Inline a call to a stored `LANGUAGE sql` function, the way
   PostgreSQL's `inline_function` (optimizer/util/clauses.c) does:
   translate the arguments, then translate the body with the parameters
   bound to those translated values.

   Binding TRANSLATED values, rather than substituting the argument's
   AST as PostgreSQL does, means an argument used twice in the body is
   evaluated once. That removes PostgreSQL's whole `usecounts` analysis
   -- it has to refuse to inline when a repeated parameter's argument is
   volatile or expensive, and we do not.

   What we do keep from it: the recursion guard, and STRICT, which
   requires that the body use every parameter."
  [ctx fn-ent arg-exprs]
  (let [fname (:datahike.pg.function/name fn-ent)
        key (:datahike.pg.function/key fn-ent)
        body (:datahike.pg.function/body fn-ent)
        arg-names (read-string (:datahike.pg.function/arg-names fn-ent))]
    (when (contains? params/*sql-fn-active* key)
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "cannot inline recursive SQL function \"" fname "\"")})))
    (when (:datahike.pg.function/setof? fn-ent)
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "set-returning SQL function \"" fname
                             "\" in an expression")})))
    (let [body-expr (or (sql-function-body-expr body)
                        ;; A body with a FROM is a scalar subquery. With no
                        ;; parameters there is nothing to substitute into
                        ;; it, so it can be spliced whole. With parameters
                        ;; it cannot yet: the subquery is translated by a
                        ;; runtime closure that runs outside the dynamic
                        ;; binding, so its arguments would have to be
                        ;; substituted into the AST instead.
                        (when (empty? arg-names)
                          (sql-function-body-subquery body)))]
      (when-not body-expr
        (throw (errors/pg-error
                :feature-not-supported
                {:message (str "SQL function \"" fname
                               "\" has a body this server cannot inline")
                 :detail (if (seq arg-names)
                           (str "A body that reads from a table is supported "
                                "only for a function with no arguments.")
                           "Only a single SELECT is supported as a body.")})))
      (let [values (mapv #(translate-expr ctx %) arg-exprs)
            bindings (into {}
                           (concat
                            ;; by 1-based position, for a body spelling $n
                            (map-indexed (fn [i v] [(inc i) v]) values)
                            ;; and by name, when the parameter has one
                            (keep-indexed (fn [i nm]
                                            (when nm
                                              [(str/lower-case nm) (nth values i)]))
                                          arg-names)))
            result (binding [params/*sql-fn-args* bindings
                             params/*sql-fn-active* (conj params/*sql-fn-active* key)]
                     (translate-expr ctx body-expr))]
        (if (:datahike.pg.function/strict? fn-ent)
          (strict-null-guard ctx values result)
          result)))))

(def ^:private plpgsql-ast-cache
  "Parsed bodies, by source. A body is parsed once per definition
   rather than once per row."
  (atom {}))

(defn- plpgsql-ast [^String body]
  (or (get @plpgsql-ast-cache body)
      (let [ast (pl-parse/parse-body body)]
        (swap! plpgsql-ast-cache assoc body ast)
        ast)))

(defn call-plpgsql-function
  "A plpgsql function called in an expression.

   plpgsql cannot be inlined: it is imperative, so there is no
   expression to substitute. It is CALLED, once per row, which is what
   PostgreSQL does too -- and why a plpgsql function in a WHERE clause
   is expensive there as well.

   The call is a runtime function clause: the arguments are translated
   normally, and the closure runs the body against the handler of the
   statement that reached here, so the body sees the same transaction."
  [ctx fn-ent arg-exprs]
  (let [fname (:datahike.pg.function/name fn-ent)
        body (:datahike.pg.function/body fn-ent)
        arg-names (read-string (:datahike.pg.function/arg-names fn-ent))
        arg-types (read-string (:datahike.pg.function/arg-types fn-ent))
        strict? (:datahike.pg.function/strict? fn-ent)
        return-type (:type (read-string (:datahike.pg.function/return-type fn-ent)))
        void? (= "void" return-type)
        ;; A parameter is typed by its declaration, by name and by $n.
        type-map (into {} (mapcat (fn [i nm t]
                                    (cond-> [[(pl-parse/positional-name (inc i)) t]]
                                      nm (conj [(str/lower-case nm) t])))
                                  (range) arg-names arg-types))
        ast (plpgsql-ast body)
        ;; An argument that translates to a nested form has to become a
        ;; variable of its own: Datalog takes a variable or a constant
        ;; as a predicate argument, not another form. `f(1+1)` said
        ;; "Nested expression forms are not supported" without this.
        values (mapv (fn [e]
                       (let [v (translate-expr ctx e)]
                         (if (seq? v) (ctx/materialize-arg! ctx v) v)))
                     arg-exprs)
        handler params/*statement-handler*
        _ (when-not handler
            (throw (errors/pg-error
                    :feature-not-supported
                    {:message (str "plpgsql function \"" fname
                                   "\" cannot run in this context")})))
        call (fn [& args]
               (if (and strict? (some #(or (nil? %) (fns/sql-null? %)) args))
                 :__null__
                 (let [named (map-indexed
                              (fn [i v]
                                [(or (nth arg-names i nil)
                                     (pl-parse/positional-name (inc i)))
                                 (when-not (fns/sql-null? v) v)])
                              args)
                       ;; A parameter is reachable positionally whether
                       ;; or not it was named, as `$n` is in PostgreSQL;
                       ;; the parser has renamed those references.
                       positional (map-indexed
                                   (fn [i v] [(pl-parse/positional-name (inc i))
                                              (when-not (fns/sql-null? v) v)])
                                   args)]
                   ;; The depth is read HERE, not captured when the
                   ;; statement was translated: a recursive call
                   ;; re-enters translation, and a captured 0 meant
                   ;; every level bound 1 and the guard never fired.
                   ;;
                   ;; 32 rather than PostgreSQL's much larger effective
                   ;; limit: a level here is a whole parse, translation
                   ;; and query execution, so it costs a few hundred JVM
                   ;; frames. At 100 the JVM stack went first, and the
                   ;; connection died instead of reporting 54001.
                   (binding [params/*routine-depth* (inc params/*routine-depth*)]
                     (when (> params/*routine-depth* 32)
                       (throw (ex-info "stack depth limit exceeded"
                                       {:sqlstate "54001" :error :stack-depth})))
                     (let [{:keys [value]}
                           (try
                             (pl-exec/run-body handler ast (concat positional named)
                                               false type-map)
                             (catch clojure.lang.ExceptionInfo e
                               ;; Mark it as the body's own error so the
                               ;; fast lane reports it rather than
                               ;; re-running the statement to find out.
                               (throw (ex-info (ex-message e)
                                               (assoc (ex-data e)
                                                      params/routine-error-key true)
                                               (ex-cause e)))))]
                       (cond
                         ;; `void` is the empty string in PostgreSQL's
                         ;; output, not NULL.
                         void? ""
                         (nil? value) :__null__
                         ;; A statement gives its result back as TEXT, so
                         ;; the body's answer arrives as a string. It has
                         ;; to come back in the function's DECLARED type
                         ;; or the caller cannot compute with it:
                         ;; `2 * f(1)` was a ClassCastException.
                         ;; …and the catch that used to be here restored
                         ;; exactly the ClassCastException named above:
                         ;; a body whose text does not fit the declared
                         ;; return type handed untyped TEXT back to the
                         ;; caller's expression. PostgreSQL raises the
                         ;; type's own input error instead.
                         (string? value)
                         (sql-cast/cast-scalar value return-type {})
                         :else value))))))
        fn-param (symbol (str "?pg-plpgsql" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)]
    ;; Its value depends on the database at call time, so the plan is
    ;; not shared: a body that reads a table must not answer from a plan
    ;; cached before the table changed.
    (params/session-dependent!)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj call)
    (swap! (:where-clauses ctx) conj [(apply list fn-param values) result-var])
    result-var))

(defn undefined-function!
  "Raise the 42883 PostgreSQL raises for a call it cannot resolve, with
   the argument types in the message."
  [ctx fname arg-exprs]
  (throw (no-such-function fname (call-arg-oids ctx arg-exprs))))

(defn validate-decorated-call!
  "`f(x) OVER (…)` and `f(x) FILTER (WHERE …)` resolve `f` like any other
   call. Only a window function or an aggregate may carry OVER, only an
   aggregate may carry FILTER; a plain function with either is 42809, and
   a name nothing implements is 42883 -- what ParseFuncOrColumn and
   transformWindowFuncCall report.

   Neither was raised. With OVER, an unknown name became a window spec
   and failed at execution with 0A000 \"not supported\", and a scalar
   function built a spec over a projection the query never produced, so
   the client got datalog's own \"Cannot parse :find\" under XX000. With
   FILTER it was worse: an unresolved name fell through to a default
   aggregate, so `SELECT nosuchfn(a) FILTER (WHERE true) FROM t`
   answered a COUNT -- a number, where PostgreSQL raises.

   `clause` is \"OVER\" or \"FILTER\"; `allowed?` says the name already
   resolved to something that clause accepts."
  [ctx fname arg-exprs clause allowed?]
  (when-not allowed?
    (if (known-function-name? fname)
      (throw (errors/pg-error
              :wrong-object-type
              {:message (str clause " specified, but " fname
                             " is not "
                             (if (= clause "OVER")
                               "a window function nor an aggregate function"
                               "an aggregate function"))}))
      (undefined-function! ctx fname arg-exprs))))

(defn window-function-name?
  "A window function this server computes (window.clj), by the catalog
   return-type table that names exactly those."
  [fname]
  (contains? oid-infer/sql-window->return-oid fname))

(def ^:dynamic *conjunctive-where*
  "True while translating top-level AND-ed conjuncts of a WHERE (or an
   INNER JOIN's ON), where emitting a *data pattern* is sound: the
   pattern constrains the whole query exactly like the predicate it
   replaces. Enables the indexable fast paths (ctx/bind-col-value!,
   ctx/unify-inner-equijoin!). MUST be re-bound false inside OR / NOT
   branches — a data pattern added to the global :where set from inside
   a disjunct would constrain rows the disjunct shouldn't touch. Bound
   true by stmt.clj at the WHERE / inner-ON entry points; default false
   keeps every other context (CASE conditions, HAVING, projections,
   outer-join ON) on the predicate path."
  false)

(defn decode-e-string
  "Decode a PostgreSQL `E'...'` string body, per src/backend/parser/scan.l.

   Ordinary literals do NOT process escapes under
   `standard_conforming_strings = on` — only `E''` strings do, and this
   is the only place that difference is realised.

   The grammar is exact, not approximate:
     xeoctesc    \\[0-7]{1,3}
     xehexesc    \\x[0-9A-Fa-f]{1,2}
     xeunicode   \\uXXXX  |  \\UXXXXXXXX   (exactly 4 / exactly 8)
     single char b f n r t v  ->  the control character
     ANY other \\c          ->  c itself (PostgreSQL's documented
                                fallthrough: E'a\\qb' is `aqb`)
     ''                     ->  a single quote

   Decodes the RAW body rather than JSqlParser's `getNotExcapedValue`,
   because PostgreSQL accepts both `''` and `\\'` as a quote and the
   pre-collapsed form has already lost the distinction."
  ^String [^String body]
  (let [n (count body)
        sb (StringBuilder. n)
        hex? (fn [^Character ch] (and ch (Character/isLetterOrDigit ch)
                                      (>= (Character/digit (char ch) 16) 0)))
        oct? (fn [^Character ch] (and ch (<= (int \0) (int ch) (int \7))))]
    (loop [i 0]
      (if (>= i n)
        (.toString sb)
        (let [c (.charAt body i)]
          (cond
            ;; '' -> '
            (and (= c \') (< (inc i) n) (= (.charAt body (inc i)) \'))
            (do (.append sb \') (recur (+ i 2)))

            (not= c \\)
            (do (.append sb c) (recur (inc i)))

            (>= (inc i) n)
            (do (.append sb c) (recur (inc i)))

            :else
            (let [d (.charAt body (inc i))]
              (cond
                ;; \uXXXX / \UXXXXXXXX — the digit count is exact, and a
                ;; short one is an ERROR rather than a fallthrough.
                (or (= d \u) (= d \U))
                (let [want (if (= d \u) 4 8)
                      start (+ i 2)
                      end (+ start want)
                      digits (when (<= end n) (subs body start end))]
                  (if (and digits (every? #(hex? %) digits))
                    (let [cp (Long/parseLong digits 16)]
                      (when (zero? cp)
                        (throw (ex-info "invalid byte sequence for encoding \"UTF8\": 0x00"
                                        {:error :character-not-in-repertoire
                                         :sqlstate "22021"})))
                      (.appendCodePoint sb (int cp))
                      (recur end))
                    (throw (ex-info "invalid Unicode escape"
                                    {:error :invalid-escape-sequence
                                     :sqlstate "22025"
                                     :hint "Unicode escapes must be \\uXXXX or \\UXXXXXXXX."}))))

                ;; \xNN — one or two hex digits
                (= d \x)
                (let [d1 (when (< (+ i 2) n) (.charAt body (+ i 2)))
                      d2 (when (< (+ i 3) n) (.charAt body (+ i 3)))
                      ds (cond (and (hex? d1) (hex? d2)) (str d1 d2)
                               (hex? d1) (str d1)
                               :else nil)]
                  (if ds
                    (let [v (Integer/parseInt ds 16)]
                      (when (zero? v)
                        (throw (ex-info "invalid byte sequence for encoding \"UTF8\": 0x00"
                                        {:error :character-not-in-repertoire
                                         :sqlstate "22021"})))
                      (.append sb (char v))
                      (recur (+ i 2 (count ds))))
                    ;; `\x` with no hex digit falls through to plain `x`
                    (do (.append sb \x) (recur (+ i 2)))))

                ;; \0 .. \377 — one to three octal digits
                (oct? d)
                (let [ds (loop [j (inc i) acc (StringBuilder.)]
                           (if (and (< j n) (< (.length acc) 3) (oct? (.charAt body j)))
                             (recur (inc j) (.append acc (.charAt body j)))
                             (.toString acc)))
                      v (Integer/parseInt ds 8)]
                  (when (zero? v)
                    (throw (ex-info "invalid byte sequence for encoding \"UTF8\": 0x00"
                                    {:error :character-not-in-repertoire
                                     :sqlstate "22021"})))
                  (.append sb (char v))
                  (recur (+ i 1 (count ds))))

                :else
                (do (.append sb (case d
                                  \b \backspace
                                  \f \formfeed
                                  \n \newline
                                  \r \return
                                  \t \tab
                                  \v (char 11)
                                  d))
                    (recur (+ i 2)))))))))))

(defn string-value-text
  "Extract the text of a JSqlParser `StringValue`, applying SQL/PG
   semantics for the `N'...'` (national character) prefix.

   PG observed behaviour: `N'foo '` (with trailing space) stores as
   `'foo'` — a CHAR-style trailing-space trim. `'foo '` (no prefix)
   preserves the trailing space. The PG docs say `N'...'` is
   identical to `'...'`, but empirically (any 12+ release) PG
   coerces `N` literals through CHAR, which strips trailing blanks.
   The Chinook fixture relies on this — its source SQL has trailing
   spaces inside `N'...'` that PG strips, and our roundtrip needs
   to match.

   Pass-through for non-`N` prefixes (`E'...'`, `B'...'`, etc.) and
   for unprefixed strings."
  [^net.sf.jsqlparser.expression.StringValue sv]
  (let [v (.getNotExcapedValue sv)
        prefix (.getPrefix sv)]
    (cond
      (and v prefix (.equalsIgnoreCase ^String prefix "N"))
      ;; CHAR-coerce: rstrip trailing ASCII spaces.
      (str/replace v #" +$" "")

      ;; E'...' is the ONLY string form that processes escapes. Decode
      ;; the raw body, not the `''`-collapsed one — see decode-e-string.
      (and prefix (.equalsIgnoreCase ^String prefix "E"))
      (decode-e-string (.getValue sv))

      :else v)))

(defn- oid-env
  "The environment `oid-infer/expr-oid` needs, pulled off a translation ctx."
  [ctx]
  {:db            (:db ctx)
   :schema        (:schema ctx)
   :table-aliases (:table-aliases ctx)
   :default-table (:default-table ctx)
   :from-binding-oids params/*from-binding-oids*
   :scalar-subquery-oid #(scalar-subquery-output-oid ctx %)
   :array-subquery-oid #(array-subquery-output-oid ctx %)
   :hints         (:hints ctx)})

(defn- source-oid
  "The OID of `expr`'s value, when it can be inferred. Used to tell a
   `date` from a `timestamp` when rendering to text: Datahike has only
   :db.type/instant, so both columns arrive as java.util.Date and the
   value itself carries no answer."
  [ctx expr]
  (try (oid-infer/expr-oid expr (oid-env ctx)) (catch Throwable _ nil)))

(def ^:private geo-oid->type-name
  {types/oid-point "point" types/oid-lseg "lseg" types/oid-path "path"
   types/oid-box "box" types/oid-polygon "polygon" types/oid-line "line"
   types/oid-circle "circle"})

(defn- geo-type-of-oid [oid] (get geo-oid->type-name oid))

(defn- timestamptz-zone
  "The session TimeZone when `expr` is a timestamptz and the zone is not
   UTC, else nil. A timestamptz is an instant, so its calendar fields,
   its day, its month, depend on the zone they are read in; a timestamp
   is already a wall clock. Captured at translation, which is sound
   because TimeZone is in the plan-cache key."
  [ctx expr]
  (let [z types/*time-zone*]
    (when (and z (not (contains? #{"Z" "UTC"} (str z)))
               (= types/oid-timestamptz (source-oid ctx expr)))
      z)))

(defn- row-operand? [expr]
  (or (instance? RowConstructor expr)
      (and (instance? ParenthesedExpressionList expr)
           (> (.size ^ParenthesedExpressionList expr) 1))
      (and (instance? Function expr)
           (= "row" (str/lower-case (str (.getName ^Function expr)))))))

(defn- regex-operator-symbol [op-type]
  (case op-type
    "MATCH_CASESENSITIVE" "~"
    "MATCH_CASEINSENSITIVE" "~*"
    "NOT_MATCH_CASESENSITIVE" "!~"
    "NOT_MATCH_CASEINSENSITIVE" "!~*"
    op-type))

(defn- check-pattern-match-operands!
  "Pattern matching (`~ ~* !~ !~*`, and LIKE/ILIKE, which PostgreSQL
   resolves as the operators `~~ ~~* !~~ !~~*`) is defined on the string
   category -- LIKE also on bytea. Anything else has no operator (42883);
   row against row is the row-comparison 0A000 (parse_expr.c
   make_row_comparison_op). Without this, `1 ~ 'a'` and `ROW(..) ~~ ROW(..)`
   failed with a ClassCastException and `'abc' ~ 1` answered false."
  [ctx op left right like?]
  (when (and (row-operand? left) (row-operand? right))
    (throw (errors/pg-error
            :feature-not-supported
            {:message (str "could not determine interpretation of row comparison operator " op)
             :hint "Row comparison operators must be associated with btree operator families."})))
  (let [oid-of #(if (row-operand? %) 2249 (source-oid ctx %))
        allowed? (fn [oid]
                   (or (nil? oid)
                       (= :S (get types/oid->category oid))
                       (and like? (= oid types/oid-bytea))))
        type-name (fn [expr oid]
                    (if (instance? StringValue expr)
                      "unknown"
                      (get types/oid->pg-name oid (if (= 2249 oid) "record" "?"))))
        lo (oid-of left) ro (oid-of right)]
    (when-not (and (allowed? lo) (allowed? ro))
      (throw (errors/pg-error
              :undefined-function
              {:message (str "operator does not exist: " (type-name left lo) " " op " "
                             (type-name right ro))
               :hint (str "No operator matches the given name and argument "
                          "types. You might need to add explicit type casts.")})))))

(defn- enum-name-of-expr
  "Recover the declared enum type from a cast or stored enum column. Enum
   values themselves are strings, so runtime inspection cannot distinguish
   two enum types (or an enum from text); the SQL expression must carry it."
  [ctx expr]
  (cond
    (instance? CastExpression expr)
    (let [type-name (some-> ^CastExpression expr .getColDataType str str/lower-case)]
      (when (params/registered-enum-values (:db ctx) type-name)
        (-> type-name (str/split #"\.") last params/unquote-ident)))

    (instance? Column expr)
    (when-let [resolved (try (ctx/resolve-column ^Column expr
                                                 (:table-aliases ctx)
                                                 (:default-table ctx)
                                                 (:col-overrides ctx)
                                                 (:derived-aliases ctx)
                                                 (:ci-index ctx))
                             (catch Throwable _ nil))]
      (when-let [attr (ctx/attr-of ctx resolved)]
        (ffirst
         (d/q '{:find [?name]
                :in [$ ?ident]
                :where [[?e :db/ident ?ident]
                        [?e :datahike.pg/enum-of ?name]]}
              (:db ctx) attr))))

    :else nil))

(defn- user-type-oid [ctx expr]
  (let [db (:db ctx)
        type (cond
               (instance? CastExpression expr) (some-> ^CastExpression expr .getColDataType str)
               (and db (instance? Column expr))
               (let [resolved (ctx/resolve-column expr (:table-aliases ctx) (:default-table ctx)
                                                  (:col-overrides ctx) (:derived-aliases ctx) (:ci-index ctx))
                     attr (ctx/attr-of ctx resolved)
                     entity (when attr (d/entity db attr))
                     domain (:datahike.pg/domain-of entity)]
                 ;; Subscripting a domain over an array yields the base
                 ;; array's element or slice type.
                 (or (when-not (and domain (.getArrayConstructor ^Column expr)
                                    (:array-type (params/domain-spec-by-name db domain)))
                       domain)
                     (:datahike.pg/enum-of entity))))]
    (when type
      (:datahike.pg.object/oid (pgs/user-type-object db type)))))

(defn enum-spec-for-exprs [ctx exprs]
  "Return the registry spec for the first enum-typed SQL expression. Public
   for statement lowering, which must use the same type recovery for ORDER BY
   and aggregates as predicate lowering does."
  (when-let [enum-name (some #(enum-name-of-expr ctx %) exprs)]
    (some #(when (= enum-name (:name %)) %)
          (pgs/enum-types (:db ctx)))))

(defn check-enum-labels!
  "Raise 22P02 for an untyped literal among `exprs` that is not a label of
   the enum `spec`. PostgreSQL reads the literal with enum_in when the
   statement is parsed, so `m > 'xyz'` fails even over no rows."
  [spec exprs]
  (doseq [e exprs
          :when (instance? StringValue e)
          :let [label (.getNotExcapedValue ^StringValue e)]
          :when (not (contains? (set (:values spec)) label))]
    (throw (errors/pg-error :invalid-text-representation
                            {:type (:name spec) :value label :enum? true}))))

(defn enum-rank-var!
  "Bind the declaration-order rank of enum `value` and return its logic var.
   SQL NULL remains the null sentinel so the normal server-side NULL ordering
   path continues to apply."
  [ctx spec value]
  (let [rank-by-label (zipmap (:values spec) (range))
        fn-param (symbol (str "?enum-rank-" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        rank-fn (fn [v]
                  (if (fns/sql-null? v)
                    :__null__
                    (get rank-by-label (str v) Long/MAX_VALUE)))]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj rank-fn)
    (swap! (:where-clauses ctx) conj [(list fn-param value) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(def common-type-fns
  "The functions whose result type PostgreSQL resolves with
   `select_common_type` over their arguments rather than taking the
   first one's."
  #{"coalesce" "nullif" "greatest" "least"})

(defn- validate-common-enum-literals! [ctx expressions construct]
  (when-let [literals (seq (filter #(instance? StringValue %) expressions))]
    (let [db (:db ctx)
          oids (mapv #(when-not (oid-infer/untyped-literal? %) (source-oid ctx %)) expressions)]
      (when (some #(pgs/enum-name-for-oid db %) oids)
        (when-let [type-name (pgs/enum-name-for-oid db (types/select-common-type oids construct false))]
          (let [labels (params/registered-enum-values db type-name)]
            (doseq [literal literals
                    :let [label (string-value-text literal)]]
              (when-not (contains? labels label)
                (throw (errors/pg-error :invalid-text-representation
                                        {:type type-name :value label :enum? true})))
              (params/assert-enum-label-safe! db type-name label))))))))

(defn coerce-to-common!
  "Coerce `v` to the common type of `arg-exprs`, per PostgreSQL's
   `select_common_type`, and return the coerced variable -- or `v`
   unchanged when every argument already has that type.

   CASE, COALESCE, NULLIF, GREATEST and LEAST all resolve one type for
   the whole construct and coerce each branch to it. Returning a branch
   value as-is is visibly wrong when the branches differ:
   `coalesce(n, f)` over a numeric and a float8 is float8 in PostgreSQL,
   so it prints 1.5 where the untouched numeric prints 1.50."
  [ctx v arg-exprs construct]
  (let [oids (mapv #(when-not (oid-infer/untyped-literal? %) (source-oid ctx %)) arg-exprs)
        common (types/select-common-type oids construct false)]
    (if-not (and common (some #(and % (not= % common)) oids))
      v
      (let [tname (get types/oid->pg-name common)
            cast1 (fn [x]
                    (if (or (nil? x) (= :__null__ x))
                      x
                      (try (sql-cast/cast-scalar x tname {:explicit? true})
                           (catch Throwable _ x))))]
        (if (or (symbol? v) (seq? v))
          (let [p (symbol (str "?common-cast" (swap! (:var-counter ctx) inc)))
                out (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) v)
                vv (if (seq? v) (ctx/materialize-arg! ctx v) v)]
            (swap! (:in-params ctx) conj p)
            (swap! (:in-args ctx) conj cast1)
            (ctx/add-clause! ctx [(list p vv) out])
            out)
          ;; already a value: fold now
          (cast1 v))))))

(defn- int-width-of
  "The declared integer width of a single expression, or nil."
  [ctx e]
  (get types/oid->integer-width
       (try (oid-infer/expr-oid e (oid-env ctx)) (catch Throwable _ nil))))

(defn- coerce-pg-array
  "Coerce a runtime value to a pg-arr record so the ANY/ALL/containment
   ops can index into it uniformly. Inputs come from four places:

     - an ArrayConstructor literal that already produced a pg-arr;
     - a native PG array column stored as canonical PG text
       (`\"{1,2,3}\"`), reconstructed via `from-pg-text`;
     - a catalog column (e.g. pg_constraint.conkey) stored the same
       way (no schema-side `:pg/array-elem`);
     - a Clojure collection from a function call.

   Two-arity form `(coerce-pg-array v elem-type)` is preferred when
   the call site knows the element keyword from schema metadata
   (translate-time capture from `:pg/array-elem`). The single-arity
   form auto-detects: tries `:int8` first (catches int catalogs and
   any int-typed user array), then `:float8`, then falls back to
   `:text` (which always succeeds because tokens parse as raw strings).

   Returns a `pg-arr/array` or nil if the value isn't array-shaped.
   Best-effort: a parse failure means the value wasn't an array, so
   the calling op can return false / true per ANY/ALL semantics."
  ([v] (coerce-pg-array v nil))
  ([v elem-type]
   (cond
     (pg-arr/array? v)
     v

     (and (string? v)
          (let [text (clojure.string/triml v)]
            (or (clojure.string/starts-with? text "{")
                (clojure.string/starts-with? text "["))))
     (let [trial (fn [t] (try (pg-arr/from-pg-text v t) (catch Throwable _ nil)))]
       (or (when elem-type (trial elem-type))
           (trial :int8)
           (trial :float8)
           (trial :text)))

     (sequential? v)
     (pg-arr/array (or elem-type :unknown) (vec v))

     :else nil)))

(declare translate-deferred-form)

(defn int2vector->array
  "An int2vector -- `pg_index.indkey`, `pg_proc.proargtypes` -- as a
   PgArray. PostgreSQL writes this type as SPACE-separated numbers
   rather than in braces, so the ordinary array reader sees a scalar and
   `a.attnum = ANY(i.indkey)` matched nothing: that is how pgjdbc and
   Metabase ask which columns an index covers. Only callers that know
   the value IS an int2vector use this -- `ANY('12')` over an untyped
   literal stays the malformed-array error PostgreSQL gives."
  [v]
  (cond
    (pg-arr/array? v) v
    ;; the ordinary braces form still wins when the value has one
    (and (string? v) (str/starts-with? (str/triml v) "{")) (coerce-pg-array v)
    (and (string? v) (re-matches #"\s*-?\d+(?:\s+-?\d+)*\s*" v))
    (pg-arr/array :int8 (mapv #(Long/parseLong %)
                              (str/split (str/trim v) #"\s+")))
    (and (string? v) (str/blank? v)) (pg-arr/array :int8 [])
    :else (coerce-pg-array v)))

(def ^:private advisory-fn-kinds
  "The advisory-lock functions a translated expression can answer, and
   what each does. They were whole-statement handlers only, so
   `SELECT pg_try_advisory_lock(1), 2` -- or the same call inside a CASE,
   which is how a migration tool guards a step -- was 42883."
  {"pg_advisory_lock"                  {:op :lock       :xact? false :mode :exclusive}
   "pg_advisory_xact_lock"             {:op :lock       :xact? true  :mode :exclusive}
   "pg_try_advisory_lock"              {:op :try-lock   :xact? false :mode :exclusive}
   "pg_try_advisory_xact_lock"         {:op :try-lock   :xact? true  :mode :exclusive}
   "pg_advisory_unlock"                {:op :unlock     :xact? false :mode :exclusive}
   "pg_advisory_unlock_all"            {:op :unlock-all :xact? false :mode :exclusive}
   ;; The SHARED half of the family: two shared holders coexist, an
   ;; exclusive holder excludes everyone. PostgreSQL's own advisory_lock
   ;; regression file takes both modes on the same key in one statement.
   "pg_advisory_lock_shared"           {:op :lock       :xact? false :mode :shared}
   "pg_advisory_xact_lock_shared"      {:op :lock       :xact? true  :mode :shared}
   "pg_try_advisory_lock_shared"       {:op :try-lock   :xact? false :mode :shared}
   "pg_try_advisory_xact_lock_shared"  {:op :try-lock   :xact? true  :mode :shared}
   "pg_advisory_unlock_shared"         {:op :unlock     :xact? false :mode :shared}})

(defn- advisory-key
  "The registry key for an advisory call's arguments: one bigint, or the
   PAIR for the two-key namespace, which PostgreSQL keeps distinct from
   the single-key one."
  [vals]
  (let [vals (mapv (fn [v] (if (number? v) (long v) v)) (remove #(= :__null__ %) vals))]
    (case (count vals)
      1 (first vals)
      2 (vec vals)
      nil)))

(declare zone-crossing jsonb-column?)

(defn- json-typed-args
  "Arguments of the json constructors as `datum_to_json` makes them, by
   each argument's SQL type -- see `jsonb/json-scalar`. A json/jsonb
   argument is left alone: it is already json."
  [ctx params args]
  (mapv (fn [p a]
          (if (jsonb-column? ctx p)
            a
            (ctx/materialize-arg! ctx (list 'datahike.pg.query-fns/json-scalar
                                            (source-oid ctx p) a))))
        params args))

(def ^:private named-parameters
  "Functions that take PostgreSQL's `name => value` arguments, by their
   parameter names in order, with the default each takes when left out."
  {"make_interval" [["years" 0] ["months" 0] ["weeks" 0] ["days" 0]
                    ["hours" 0] ["mins" 0] ["secs" 0]]
   "jsonb_path_query_first" [["target"] ["path"] ["vars" "{}"] ["silent" false]]})

(defn- named-args->positional
  "`make_interval(days => 10)` as `make_interval(0, 0, 0, 10)`: named
   arguments placed by name after the positional ones, with the defaults
   filling the gaps. JSqlParser hands each named argument over as an
   OracleNamedFunctionParameter, which no translator reads."
  [fname arg-exprs]
  (let [named? #(instance? net.sf.jsqlparser.expression.OracleNamedFunctionParameter %)]
    (if-not (some named? arg-exprs)
      arg-exprs
      (let [spec (or (get named-parameters fname)
                     (throw (errors/pg-error :undefined-function
                                             {:message (str "function " fname
                                                            " does not accept named arguments")})))
            positional (vec (take-while (complement named?) arg-exprs))
            remaining (drop (count positional) spec)
            allowed (set (map first remaining))
            by-name (reduce (fn [named arg]
                              (when-not (named? arg)
                                (throw (ex-info "positional argument cannot follow named argument"
                                                {:sqlstate "42601"})))
                              (let [^net.sf.jsqlparser.expression.OracleNamedFunctionParameter p arg
                                    n (str/lower-case (.getName p))]
                                (when (contains? named n)
                                  (throw (ex-info (str "argument name \"" n "\" used more than once")
                                                  {:sqlstate "42601"})))
                                (when-not (contains? allowed n)
                                  (throw (errors/pg-error :undefined-function
                                                          {:message (str "function " fname "(" n " => unknown) does not exist")})))
                                (assoc named n (.getExpression p))))
                            {} (drop (count positional) arg-exprs))]
        (vec (concat positional
                     (for [[n default] remaining]
                       (or (get by-name n)
                           (cond
                             (integer? default) (LongValue. (long default))
                             (boolean? default) (BooleanValue. (boolean default))
                             (string? default) (StringValue. ^String default)
                             :else (throw (errors/pg-error :undefined-function
                                                           {:message (str "missing argument " n " for " fname)})))))))))))

(defn- session-temporal-context! [ctx]
  (let [state params/*session-state*
        defaults {:time-zone (or types/*time-zone* types/utc-zone)
                  :date-style types/*date-style*}
        session-fn (fn []
                     (if state
                       (let [{:keys [time-zone date-style]} @state]
                         {:time-zone (or time-zone types/utc-zone)
                          :date-style (or date-style [:iso :mdy])})
                       defaults))
        fn-param (ctx/fresh-var! ctx)]
    (params/session-dependent!)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj session-fn)
    (ctx/materialize-arg! ctx (list fn-param))))

(defn- timezone-operand-oid [ctx operand]
  (first (call-arg-oids ctx [(params/unwrap-scalar-parens operand)])))

(def ^:private timezone-value-oids
  #{nil types/oid-time types/oid-timetz types/oid-date types/oid-timestamp types/oid-timestamptz})

(defn- timezone-kind! [fname zone-oid value-oid]
  (when-not (and (contains? timezone-value-oids value-oid)
                 (or (nil? zone-oid)
                     (#{types/oid-time types/oid-interval} zone-oid)
                     (types/implicit-coercible? zone-oid types/oid-text)))
    (throw (no-such-function fname [zone-oid value-oid])))
  (cond
    (= value-oid types/oid-timestamp) :timestamp
    (#{types/oid-time types/oid-timetz} value-oid) :timetz
    :else :timestamptz))

(defn- timezone-interval-kind [zone-oid]
  (cond
    (= zone-oid types/oid-time) :time
    (= zone-oid types/oid-interval) true
    :else false))

(defn- timezone-value! [ctx v value-oid]
  (cond
    (#{types/oid-date types/oid-time} value-oid)
    ;; DATE uses the preferred timestamptz overload. Place its midnight in
    ;; the session zone before applying the zone supplied by the query.
    ;; TIME has a single implicit candidate, timetz, in the same session.
    (ctx/materialize-arg!
     ctx (list 'datahike.pg.query-fns/sql-timezone-local
               (ctx/materialize-arg! ctx v)
               (if (= value-oid types/oid-date) types/oid-timestamp value-oid)
               (session-temporal-context! ctx)))

    (and (nil? value-oid) (string? v))
    (sql-cast/cast-scalar v "timestamptz" {:explicit? true :prefer-local-datetime? true})

    :else (ctx/materialize-arg! ctx v)))

(def ^:private viewdef-oid-inputs
  (into #{types/oid-oid}
        (keep (fn [{:keys [source target context]}]
                (when (and (= target types/oid-oid) (= context "i")) source)))
        pg-catalog/casts))

(defn- viewdef-by-name? [fname oids]
  (let [[relation modifier] oids
        by-name? (or (nil? relation) (types/implicit-coercible? relation types/oid-text))
        by-oid? (or (nil? relation) (contains? viewdef-oid-inputs relation))]
    (case (count oids)
      1 (cond
          by-name? true
          by-oid? false
          :else (throw (no-such-function fname oids)))
      2 (cond
          ;; With an unknown modifier, PostgreSQL can use the one known
          ;; argument type to distinguish a wrap width from a pretty flag.
          (nil? modifier)
          (cond
            (and relation by-name?) true
            (and relation by-oid? (types/implicit-coercible? relation types/oid-int4)) false
            by-oid? (throw (errors/pg-error
                            :ambiguous-function
                            {:message (str "function " fname "("
                                           (str/join ", " (map #(get types/oid->pg-name % "unknown") oids))
                                           ") is not unique")
                             :hint (str "Could not choose a best candidate function. "
                                        "You might need to add explicit type casts.")}))
            :else (throw (no-such-function fname oids)))

          (and by-name? (types/implicit-coercible? modifier types/oid-bool)) true
          (and by-oid? (or (types/implicit-coercible? modifier types/oid-bool)
                           (types/implicit-coercible? modifier types/oid-int4))) false
          :else (throw (no-such-function fname oids)))
      (throw (no-such-function fname oids)))))

(defn translate-function-call
  "Translate a non-aggregate SQL function to a Datalog function binding.
   Adds the binding clause to where-clauses and returns the result variable."
  [ctx ^Function f]
  (let [;; NOT lower-cased here: `resolution-name` folds an UNQUOTED name
        ;; and strips the quotes from a quoted one, which is the only
        ;; thing quoting does. Folding first made `"UPPER"('a')` resolve
        ;; to `upper`, where PostgreSQL says the function does not exist.
        raw-name (resolution-name (.getName f))
        fname raw-name
        ;; The SQL keyword call forms -- `substring(s FROM 1 FOR 2)`,
        ;; `position('a' IN s)`, `trim(BOTH ' ' FROM s)` -- put their
        ;; operands in a NamedExpressionList and leave .getParameters
        ;; empty, so they arrived with no arguments at all.
        params (or (.getParameters f)
                   (some-> (.getNamedParameters f) .getExpressions))
        ;; JSqlParser flattens `f((a, b))` -- ONE row argument -- into the
        ;; argument list (a, b); only the list's class tells them apart.
        params (if (and (instance? ParenthesedExpressionList params)
                        (> (.size ^ParenthesedExpressionList params) 1))
                 [params]
                 params)
        arg-exprs (when params (vec params))
        arg-exprs (named-args->positional fname arg-exprs)
        _ (validate-function-argument-types! ctx fname arg-exprs)
        _ (when (common-type-fns fname)
            (validate-common-enum-literals! ctx arg-exprs (str/upper-case fname)))
        arg-exprs (coerce-function-unknowns ctx fname arg-exprs)
        lazy-args? (= fname "coalesce")
        raw-args (when arg-exprs
                   (mapv #(if (instance? net.sf.jsqlparser.expression.Expression %)
                            (if lazy-args?
                              (translate-deferred-form
                               ctx (fn [] (translate-expr ctx %)))
                              (translate-expr ctx %))
                            %)
                         arg-exprs))
        ;; `position(sub IN str)` names its operands the other way round
        ;; from the function it resolves to -- PostgreSQL's gram.y swaps
        ;; them before analysis, so do the same for the keyword form only.
        raw-args (if (and (= fname "position")
                          (nil? (.getParameters f))
                          (= 2 (count raw-args)))
                   [(second raw-args) (first raw-args)]
                   raw-args)
        ;; Materialize complex sub-expressions into intermediate vars
        args (binding [ctx/*defer-expression-materialization* lazy-args?]
               (when raw-args
                 (mapv #(ctx/materialize-arg! ctx %) raw-args)))
        ;; Strict-function nullability: `upper(s)` is NULL wherever s is,
        ;; and the result var is the operand a null-guard has to name.
        result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) args)]
    (cond
      ;; SQL value functions with a precision modifier parse as ordinary
      ;; Function nodes (`current_timestamp(0)`, `localtime(3)`). They are
      ;; stable within one statement and are not catalog function lookups.
      (contains? #{"current_timestamp" "current_time"
                   "localtimestamp" "localtime"} fname)
      (let [fn-param (symbol (str "?sql-time" (swap! (:var-counter ctx) inc)))
            zone types/*time-zone*
            temporal-fn (fn [& [precision]] (statement-clock fname precision zone))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj temporal-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; PostgreSQL exposes date(timestamp) as the function-style spelling
      ;; of an explicit cast. It is used by the upstream expressions suite
      ;; and by application SQL generated independently of `::date`.
      (= fname "date")
      (let [fn-param (symbol (str "?date-cast" (swap! (:var-counter ctx) inc)))
            ;; `date(timestamptz)` is `::date`, so it reads the instant's
            ;; day in the session zone, as the cast does.
            shift (zone-crossing (source-oid ctx (first params)) types/oid-date
                                 types/*time-zone*)
            date-fn (fn [v]
                      (sql-cast/cast-scalar
                       (shift v) "date" {:parse-timestamp parse-timestamp-string}))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj date-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; date_part(field, timestamptz) is EXTRACT's function spelling and
      ;; reads the fields in the session zone, as EXTRACT does. Any other
      ;; argument takes the generic path below.
      (and (= fname "date_part") (= 2 (count args))
           (timestamptz-zone ctx (second params)))
      (let [[field v] args]
        (swap! (:where-clauses ctx) conj
               [(list 'datahike.pg.query-fns/sql-extract field v
                      (timestamptz-zone ctx (second params)))
                result-var])
        result-var)

      ;; The datetime functions whose answer depends on the session
      ;; TimeZone, which travels as a leading constant -- safe because it
      ;; is in the plan-cache key. The zone-free constructors are plain
      ;; table entries.
      (= fname "make_timestamptz")
      (do (swap! (:where-clauses ctx) conj
                 [(apply list 'datahike.pg.query-fns/sql-make-timestamptz
                         (or types/*time-zone* java.time.ZoneOffset/UTC) args)
                  result-var])
          result-var)

      ;; age(timestamptz, timestamptz) reads both wall clocks in the
      ;; session zone; age(timestamp, timestamp) reads them as they are.
      ;; A date or an untyped literal resolves to the timestamptz form.
      (= fname "age")
      (let [oids (map #(source-oid ctx %) params)
            tz? (not (some #{types/oid-timestamp} oids))
            zone (when tz? (or types/*time-zone* java.time.ZoneOffset/UTC))]
        (swap! (:where-clauses ctx) conj
               [(if (= 1 (count args))
                  (list 'datahike.pg.query-fns/sql-age-current
                        (or types/*time-zone* java.time.ZoneOffset/UTC) tz? (first args))
                  (apply list 'datahike.pg.query-fns/sql-age zone args))
                result-var])
        result-var)

      ;; to_timestamp(text, text): the session zone places a wall clock the
      ;; input gives no zone for.
      (and (= fname "to_timestamp") (= 2 (count args)))
      (do (swap! (:where-clauses ctx) conj
                 [(list 'datahike.pg.query-fns/sql-to-timestamp-fmt
                        (or types/*time-zone* java.time.ZoneOffset/UTC) (first args) (second args))
                  result-var])
          result-var)

      (and (= fname "timezone") (= 1 (count args)))
      (let [value-oid (timezone-operand-oid ctx (first arg-exprs))]
        (when-not (contains? timezone-value-oids value-oid)
          (throw (no-such-function fname [value-oid])))
        (let [session (session-temporal-context! ctx)]
          (swap! (:where-clauses ctx) conj
                 [(list 'datahike.pg.query-fns/sql-timezone-local (first args) (or value-oid 0) session)
                  result-var]))
        result-var)

      ;; timezone(zone, value) is `value AT TIME ZONE zone`.
      (and (= fname "timezone") (= 2 (count args)))
      (let [zone-oid (timezone-operand-oid ctx (first arg-exprs))
            value-oid (timezone-operand-oid ctx (second arg-exprs))
            kind (timezone-kind! fname zone-oid value-oid)]
        (swap! (:where-clauses ctx) conj
               [(list 'datahike.pg.query-fns/sql-at-time-zone
                      (timezone-value! ctx (second args) value-oid) (first args) kind
                      (timezone-interval-kind zone-oid))
                result-var])
        result-var)

      ;; ROW(a, b, …) — anonymous composite constructor. JSqlParser parses
      ;; it as a Function named "row". Build a PgRecord at runtime from the
      ;; field values, inferring each field's OID from its value (nested
      ;; ROW → another PgRecord → record OID 2249). A ::type cast wrapping
      ;; the ROW retypes it to the named composite; here it stays anonymous.
      (= fname "row")
      (let [fn-param (symbol (str "?row" (swap! (:var-counter ctx) inc)))
            ;; Field types come from the field EXPRESSIONS where known: a
            ;; value alone cannot tell money from numeric or date from
            ;; timestamp, and record_out renders each field by its type.
            static-oids (mapv #(source-oid ctx %) params)
            row-fn   (fn [& vals]
                       (pg-rec/->PgRecord
                        2249
                        (mapv (fn [v static]
                                {:oid (or static (types/infer-oid-from-value v)) :value v})
                              vals static-oids)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj row-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; PG privilege-check functions (has_*_privilege). We run without
      ;; a privilege model — one user, one schema, all granted — so
      ;; return `true` unconditionally. Metabase's describe-database
      ;; step queries these to filter out unreadable tables. Register
      ;; every variant so qualifier / arg-count mismatch doesn't fall
      ;; through to the unknown-function path.
      (contains? #{"has_table_privilege"
                   "has_any_column_privilege"
                   "has_column_privilege"
                   "has_sequence_privilege"
                   "has_database_privilege"
                   "has_schema_privilege"
                   "has_function_privilege"
                   "has_language_privilege"
                   "has_server_privilege"
                   "has_foreign_data_wrapper_privilege"
                   "pg_has_role"}
                 fname)
      (let [fn-param (symbol (str "?priv" (swap! (:var-counter ctx) inc)))
            priv-fn (fn [& _args] true)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj priv-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; The session functions, in an expression. Each was answerable
      ;; only as a whole statement (classify + a handler), so
      ;; `SELECT pg_backend_pid(), 1` and `WHERE pid = pg_backend_pid()`
      ;; raised 42883 on a server where `SELECT pg_backend_pid()` works.
      ;; Both read what the session-state atom carries: a Datalog
      ;; function runs off this connection's thread, and the atom is the
      ;; one thing it can still reach.
      ;; `pg_sleep` and `pg_notify` answer without reading the session at
      ;; all, so unlike the ones below they stay cacheable. Both were
      ;; whole-statement handlers, which made `SELECT pg_sleep(0), 2`
      ;; 42883 on a server where `SELECT pg_sleep(0)` works.
      ;;
      ;; A `void` function renders as the EMPTY STRING in PostgreSQL, not
      ;; as NULL -- `SELECT pg_sleep(0), 2` prints `|2`.
      (= fname "pg_sleep")
      (let [fn-param (symbol (str "?sleep" (swap! (:var-counter ctx) inc)))
            ;; Capped, as the statement handler capped it: `pg_sleep(99999)`
            ;; is a denial of service, not a query.
            impl-fn (fn [secs]
                      (let [ms (long (min 60000 (Math/round (* 1000.0 (double (if (number? secs) secs 0))))))]
                        (when (pos? ms) (Thread/sleep ms))
                        ""))
            arg (if (seq arg-exprs)
                  (translate-expr ctx (first arg-exprs))
                  0)
            arg (if (seq? arg) (ctx/materialize-arg! ctx arg) arg)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param arg) result-var])
        result-var)

      ;; There is no LISTEN delivery here, so notifying is observably the
      ;; same as delivering to zero subscribers -- the statement handler
      ;; already treated it that way.
      (= fname "pg_notify")
      (let [fn-param (symbol (str "?notify" (swap! (:var-counter ctx) inc)))
            args (mapv (fn [a]
                         (let [v (translate-expr ctx a)]
                           (if (seq? v) (ctx/materialize-arg! ctx v) v)))
                       arg-exprs)
            impl-fn (fn [& _] "")]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; The advisory locks, in an expression. They need the SESSION --
      ;; the registry is keyed by it -- so they read it from the
      ;; session-state atom, the one thing a Datalog function running off
      ;; this connection's thread can reach, and the plan is marked
      ;; session-dependent so it is not shared.
      (contains? advisory-fn-kinds fname)
      (let [_ (params/session-dependent!)
            {:keys [xact? op mode]} (get advisory-fn-kinds fname)
            fn-param (symbol (str "?adv" (swap! (:var-counter ctx) inc)))
            state params/*session-state*
            args (mapv (fn [a]
                         (let [v (translate-expr ctx a)]
                           (if (seq? v) (ctx/materialize-arg! ctx v) v)))
                       arg-exprs)
            impl-fn
            (fn [& vals]
              (let [sid (some-> state deref :session-id)
                    key (advisory-key vals)]
                (cond
                  (nil? sid) :__null__
                  ;; `pg_advisory_xact_lock` outside a transaction is
                  ;; 25P01 in PostgreSQL, and the statement handler
                  ;; raised it; keep that.
                  (and xact? (not (some-> state deref :tx-state deref :in-tx?)))
                  (throw (errors/pg-error
                          :no-active-transaction
                          {:message (str fname " requires a transaction")}))
                  :else
                  (case op
                    :lock       (do (locks/advisory-lock! key sid xact? mode) "")
                    :try-lock   (boolean (locks/advisory-lock-try! key sid xact? mode))
                    ;; PostgreSQL returns false AND warns when you did
                    ;; not hold the lock (lock.c's LockRelease ->
                    ;; `you don't own a lock of type %s`). We returned
                    ;; false silently, which was advisory_lock.sql's
                    ;; entire remaining gap: eight WARNING lines, four
                    ;; per statement, one per unlock in the SELECT list.
                    ;;
                    ;; The notices atom is captured while TRANSLATING,
                    ;; like the session state above: this runs as a
                    ;; Datalog function, off this connection's thread,
                    ;; where the dynamic var is nil and the warning
                    ;; would be silently dropped.
                    :unlock     (let [held? (boolean (locks/advisory-unlock! key sid mode))]
                                  (when-not held?
                                    (params/notice!
                                     "WARNING"
                                     (str "you don't own a lock of type "
                                          (if (= :shared mode)
                                            "ShareLock" "ExclusiveLock"))))
                                  held?)
                    ;; `pg_advisory_unlock_all()` releases the SESSION-level
                    ;; locks; a transaction-level one is held until the
                    ;; transaction ends, which is what PostgreSQL's own
                    ;; advisory_lock test asserts.
                    :unlock-all (do (locks/release-advisory-locks! sid :session) "")))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      (= fname "pg_backend_pid")
      (let [_ (params/session-dependent!)
            fn-param (symbol (str "?pid" (swap! (:var-counter ctx) inc)))
            state params/*session-state*
            impl-fn (fn [] (or (some-> state deref :backend-pid) 0))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      ;; The transaction id is read when the row is produced, not when
      ;; the statement is translated: the session carries a thunk, so a
      ;; prepared statement re-executed later reports the transaction it
      ;; runs in rather than the one it was planned in.
      (= fname "txid_current")
      (let [_ (params/session-dependent!)
            fn-param (symbol (str "?txid" (swap! (:var-counter ctx) inc)))
            state params/*session-state*
            impl-fn (fn []
                      (if-let [f (some-> state deref :current-tx-id)]
                        (or (f) 0)
                        0))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      ;; current_database() / current_schema() used inline as a value
      ;; expression — the sole-select path is classified by
      ;; datahike.pg.sql.classify, but column-position use lands here.
      (= fname "current_database")
      (let [_ (params/session-dependent!)
            fn-param (symbol (str "?cur-db" (swap! (:var-counter ctx) inc)))
            state params/*session-state*
            impl-fn (fn [] (or (some-> state deref :db-name) "datahike"))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      (= fname "current_schema")
      (let [_ (params/session-dependent!)
            fn-param (symbol (str "?cur-sch" (swap! (:var-counter ctx) inc)))
            state params/*session-state*
            impl-fn (fn [] (or (first (session-schema-path ctx state)) :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      (= fname "pg_get_serial_sequence")
      (let [oids (call-arg-oids ctx arg-exprs)
            _ (when-not (and (= 2 (count oids))
                             (every? #(or (nil? %) (types/implicit-coercible? % types/oid-text)) oids))
                (throw (no-such-function fname oids)))
            fn-param (symbol (str "?serial-sequence" (swap! (:var-counter ctx) inc)))
            db (:db ctx)
            impl-fn (fn [table-name column-name]
                      (if (or (fns/sql-null? table-name) (fns/sql-null? column-name))
                        :__null__
                        (let [oid (binding [regoid/*db* db regoid/*relation-db* db]
                                    (regoid/relation-name-oid table-name))
                              relation (catalog-objects/object-by-address db catalog-objects/pg-class-oid oid)
                              table (or (:datahike.pg.object/storage-name relation)
                                        (:datahike.pg.object/name relation)
                                        (peek (regoid/parse-qualified-name table-name)))
                              column (catalog-objects/column-by-name db oid column-name)]
                          (when-not column
                            (throw (errors/pg-error :undefined-column {:table table :column column-name})))
                          (if-let [name (first (sort-by #(sequence/id-by-name db %)
                                                        (sequence/owned-by-column db table column)))]
                            (let [sequence-object (sequence/object-by-storage-name db name)
                                  namespace-oid (catalog-objects/object-namespace-oid db sequence-object)
                                  schema (:datahike.pg.object/name (catalog-objects/namespace-by-oid db namespace-oid))]
                              (str (fns/quote-identifier (or schema "public")) "."
                                   (fns/quote-identifier (or (:datahike.pg.object/name sequence-object) name))))
                            :__null__))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      (= fname "pg_get_viewdef")
      (let [fn-param (symbol (str "?viewdef" (swap! (:var-counter ctx) inc)))
            by-name? (viewdef-by-name? fname (call-arg-oids ctx arg-exprs))
            db (:db ctx)
            definitions (if db
                          (into {}
                                (map (fn [[name definition]]
                                       [(long
                                         (or (:datahike.pg.object/oid
                                              (catalog-objects/object-by-identity
                                               db catalog-objects/pg-class-oid
                                               catalog-objects/public-namespace-oid
                                               name))
                                             (Math/abs (.hashCode ^String name))))
                                        definition]))
                                (d/q '{:find [?name ?definition]
                                       :where [[?e :datahike.pg/view-name ?name]
                                               [?e :datahike.pg/view-definition ?definition]]}
                                     db))
                          {})
            impl-fn (fn [reference & modifiers]
                      (if (some #(or (nil? %) (fns/sql-null? %)) (cons reference modifiers))
                        :__null__
                        (let [oid (if by-name?
                                    (binding [regoid/*db* db
                                              regoid/*relation-db* db]
                                      (regoid/relation-name-oid reference))
                                    (sql-cast/cast-to-integer reference "oid"))]
                          (if-let [definition (get definitions oid)]
                            (render-view-definition db definition regoid/*search-path*)
                            :__null__))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; NOW() → current timestamp as java.util.Date
      (= fname "now")
      (let [fn-param (symbol (str "?now-fn" (swap! (:var-counter ctx) inc)))
            now-fn params/transaction-time]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj now-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      ;; nextval() inside an ordinary SELECT projection cannot advance the
      ;; sequence from inside Datahike's query engine: doing so would make a
      ;; query retry repeat an external effect, and INSERT ... SELECT must be
      ;; able to stop before evaluating source rows after a target error.
      ;; Emit one inert marker per source row instead.  The SELECT executor
      ;; resolves result markers after row shaping; INSERT candidate
      ;; preparation resolves them one candidate at a time.
      (= fname "nextval")
      (let [_ (when-not *defer-stateful-projection?*
                (throw (errors/pg-error
                        :feature-not-supported
                        {:feature "nextval outside a SELECT-list projection"})))
            _ (fns/check-arity! fname (count args))
            fn-param (symbol (str "?nextval-marker-"
                                  (swap! (:var-counter ctx) inc)))
            row-token (when-let [table (:default-table ctx)]
                        (ctx/entity-var! ctx table))
            marker-fn (if row-token
                        (fn [row sequence-name]
                          {:fn :nextval :seq-name (str sequence-name)
                           ;; Keep otherwise-identical volatile projections
                           ;; distinct until the executor reaches the SQL
                           ;; DISTINCT stage. The token is never exposed.
                           :row-token row})
                        (fn [sequence-name]
                          {:fn :nextval :seq-name (str sequence-name)}))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj marker-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param (cond-> [] row-token (conj row-token)
                                             true (into args)))
                result-var])
        result-var)

      ;; current_user() / session_user() / user() / system_user() —
      ;; PG canonicalises all four to the role of the current
      ;; connection. We're single-tenant so they all return the
      ;; static handler name. The bare-identifier forms (no parens)
      ;; are handled in `translate-expr`.
      ;; The server's own version string, the same one the startup
      ;; parameters report. A plain function, so `version()` works
      ;; wherever an expression does -- `SELECT version(), 1` was 42883
      ;; because only a whole-statement shortcut knew the name.
      (= fname "version")
      (let [fn-param (symbol (str "?version" (swap! (:var-counter ctx) inc)))
            v (str "PostgreSQL " datahike.pg.PgWireServer/SERVER_VERSION
                   " (Datahike PgWire compatibility layer)")
            impl-fn (fn [] v)]
        (fns/check-arity! fname (count args))
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      (contains? #{"current_user" "session_user" "user" "system_user"} fname)
      (let [fn-param (symbol (str "?cur-user" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [] types/pg-role-name)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
        result-var)

      ;; current_setting(name [, missing_ok]) — return a GUC
      ;; parameter as text. We expose the static set of settings
      ;; that JDBC / psycopg2 / asyncpg / Metabase actually probe on
      ;; connect; everything else throws (PG: error 42704) unless
      ;; the caller passes missing_ok=true, in which case we return
      ;; NULL. The version is PgWireServer's, the release we implement.
      (= fname "current_setting")
      (let [;; The value now comes from the session, so the PLAN must not
            ;; be shared between sessions -- the same cached plan would
            ;; otherwise serve one connection's search_path to another.
            ;; Marked unconditionally rather than only for the settings
            ;; that are session-tracked, because the GUC name arrives as
            ;; a value and is not always known while translating. These
            ;; are overwhelmingly connect-time probes, so the lost
            ;; sharing is cheap and the alternative is a correctness bug.
            _ (params/session-dependent!)
            ;; Captured HERE, while the binding is in scope: a Datalog
            ;; function runs off this connection's thread, where the
            ;; dynamic var is nil. Reading it inside impl-fn silently
            ;; returned the compiled-in default -- which is how the first
            ;; attempt at this fix still answered the old value.
            state params/*session-state*
            fn-param (symbol (str "?cur-setting" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [name & [missing-ok]]
                      (or (guc/read-setting state name)
                          (when missing-ok :__null__)
                          (throw (ex-info "unrecognized configuration parameter"
                                          {:error :undefined-object
                                           :kind "configuration parameter"
                                           :name name}))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; set_config(name, value, is_local) — assign a run-time parameter
      ;; and RETURN the new value as text.
      ;;
      ;; asyncpg turns `jit` off around its type-introspection query and
      ;; reads the result back, so this is on the path of every codec
      ;; lookup rather than a corner. It used to pass through as an
      ;; unresolved datalog symbol; once unknown functions started
      ;; raising 42883 that became a hard failure during PREPARE, which
      ;; asyncpg does not recover from.
      ;;
      ;; The value is STORED, through the same `guc/set-setting!` that
      ;; `SET` uses, and then echoed -- PostgreSQL treats the two
      ;; spellings as one act. This branch used to echo without storing,
      ;; on the reasoning that nothing a client sets this way changes
      ;; how we execute. That stopped being true: `set_config('timezone',
      ;; 'Europe/Berlin', false)` has to move timestamptz output exactly
      ;; as `SET timezone` does, and `search_path` was already honoured
      ;; by the statement-shaped `:set-config` path in server.clj, so
      ;; the same call answered differently depending on whether it
      ;; stood alone. A name we do not model is still echoed, not
      ;; refused: asyncpg toggles `jit` here.
      ;;
      ;; The session-state atom is captured at TRANSLATION time for the
      ;; same reason `current_setting` captures it -- the dynamic var is
      ;; nil on the thread this runs on -- and the plan is marked
      ;; session-dependent so the server-wide cache cannot hand one
      ;; session's writer to another.
      (= fname "set_config")
      (let [state params/*session-state*
            fn-param (symbol (str "?set-config" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [setting value & [is-local]]
                      (let [v (when-not (or (nil? value) (= :__null__ value))
                                (str value))
                            named? (not (or (nil? setting)
                                            (= :__null__ setting)))
                            ;; The third argument is `is_local`: the
                            ;; change lasts only to the end of the
                            ;; transaction, as `SET LOCAL`'s does.
                            local? (contains? #{true "t" "true" "on"} is-local)
                            ;; The answer is the setting AS IT NOW STANDS,
                            ;; which is only the same as `v` when the value
                            ;; was accepted verbatim: a reset (`v` nil)
                            ;; answers the default, and `'europe/berlin'`
                            ;; answers `Europe/Berlin`. Falls back to the
                            ;; echo for a name we neither model nor
                            ;; default, which must not raise -- see the
                            ;; `jit` note. Read INSIDE the scope, because
                            ;; outside a transaction a local change is
                            ;; undone as it leaves.
                            answer #(or (when named? (guc/read-setting state setting))
                                        v
                                        :__null__)]
                        (if (and state named?)
                          (guc/scoped! state local?
                                       (fn []
                                         (guc/set-setting! state (str setting) [v])
                                         (answer)))
                          (answer))))]
        (params/session-dependent!)
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; format_type(oid, typmod) — return canonical type name.
      ;; typmod is currently ignored (we don't track VARCHAR(N) etc.;
      ;; that lands when :pg/atttypmod is plumbed through DDL).
      (= fname "format_type")
      (let [fn-param (symbol (str "?fmt-type" (swap! (:var-counter ctx) inc)))
            impl-fn (fn ([oid] (types/format-type oid -1))
                      ([oid typmod] (types/format-type oid typmod)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; obj_description(oid, catalog) / col_description(oid, attnum)
      ;; — PG returns the COMMENT ON text. We don't track comments;
      ;; returning NULL (instead of 0 rows) lets Metabase render an
      ;; empty description column rather than dropping the row.
      (contains? #{"obj_description" "col_description" "shobj_description"} fname)
      (let [fn-param (symbol (str "?desc" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [& _args] :__null__)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; pg_get_userbyid(oid) — single-tenant: every oid maps to the
      ;; static handler role.
      (= fname "pg_get_userbyid")
      (let [fn-param (symbol (str "?get-user" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [_oid] types/pg-role-name)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (or (first args) :__null__)) result-var])
        result-var)

      ;; pg_get_indexdef(oid [, column, pretty]) — relational lowering.
      ;; The CREATE INDEX text is pre-baked into pg_index.indexdef at
      ;; catalog-data time; here we emit the lookup-by-oid pattern so
      ;; the surrounding SELECT composes correctly with WHERE / JOIN /
      ;; ORDER BY. Two-arg `column` form returns a single column name;
      ;; we don't model that yet — return the full def.
      (contains? #{"pg_get_indexdef" "pg_get_constraintdef" "pg_get_triggerdef" "pg_get_partkeydef"} fname)
      (let [[key-attr def-attr] (case fname
                                  "pg_get_indexdef" [:pg_index/indexrelid :pg_index/indexdef]
                                  "pg_get_constraintdef" [:pg_constraint/oid :pg_constraint/condef]
                                  "pg_get_triggerdef" [:pg_trigger/oid :pg_trigger/tgdef]
                                  "pg_get_partkeydef" [:datahike.pg.object/oid :datahike.pg.partition/key-definition])]
        (catalog-def-lookup! ctx (or (first args) :__null__) key-attr def-attr result-var))

      (and (= fname "isfinite")
           (= types/oid-interval (first (call-arg-oids ctx arg-exprs))))
      (let [fn-param (symbol (str "?isfinite-interval" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj fns/sql-isfinite-interval)
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; abs on a declared integer column is width-checked:
      ;; abs(INT_MIN) is out of range in PostgreSQL, while Java's abs
      ;; WRAPS and returns the negative input unchanged -- an absolute
      ;; value that is negative.
      (and (= fname "abs")
           (= 1 (count args))
           (int-width-of ctx (first params)))
      (let [w (int-width-of ctx (first params))
            fn-param (symbol (str "?abs-i" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj (fn [v] (fns/sql-int-abs w v)))
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; VOLATILE zero-argument functions. A datalog function binding with
      ;; no inputs is evaluated ONCE for the whole query, so `SELECT
      ;; random() FROM t` handed every row the same draw where PostgreSQL
      ;; draws per row (provolatile = 'v'). Feeding the entity var in as
      ;; an ignored argument is what makes the binding row-varying.
      ;;
      ;; With no FROM there is no entity var and nothing to vary over --
      ;; and a single row is exactly one draw, so folding is right there.
      ;; Every function pg_proc marks volatile gets this, not a list of
      ;; names: `gen_random_uuid()` handed every row of an UPDATE the
      ;; same UUID.
      (and (contains? types/volatile-proc-names fname)
           (contains? fns/sql-fn->clj-fn fname)
           (:default-table ctx))
      (let [_ (fns/check-arity! fname (count args))
            fn-param (symbol (str "?vol-" fname (swap! (:var-counter ctx) inc)))
            clj-fn (get fns/sql-fn->clj-fn fname)
            spec (get fns/sql-function-specs fname)
            impl (if (or (contains? fns/non-strict-fns fname)
                         (= false (:strict? spec)))
                   clj-fn
                   (fns/null-safe clj-fn))
            evar (ctx/entity-var! ctx (:default-table ctx))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj (fn [_row & more] (apply impl (or more nil))))
        (if (:aggregate-projection? ctx)
          ;; A volatile scalar beside an aggregate belongs above the
          ;; grouping step: PostgreSQL evaluates it once per output group,
          ;; not once per input row.  Returning the form directly lets
          ;; split-aggregate-projection retain it in the deferred projection.
          ;; The wrapper ignores its first argument, so nil is the appropriate
          ;; synthetic row token when no input entity survives grouping.
          (apply list fn-param nil args)
          (do
            (swap! (:where-clauses ctx) conj
                   [(apply list fn-param evar args) result-var])
            result-var)))

      ;; regtype carries an OID; the output boundary formats its SQL name.
      (= fname "pg_typeof")
      (let [arg-expr (first params)
            oid-env (oid-env ctx)
            arg-oid (try
                      (if (and (oid-infer/untyped-literal? arg-expr)
                               (not (pg-bits/bit-string-literal? arg-expr))) 705
                          (or (user-type-oid ctx arg-expr)
                              (oid-infer/expr-oid arg-expr oid-env)))
                      (catch Throwable _ nil))
            type-oid (or arg-oid types/oid-text)
            fn-param (symbol (str "?pg-typeof" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [v]
                      ;; pg_typeof is non-strict: NULL still has its static
                      ;; type. Its argument nevertheless executes, including
                      ;; a deferred nextval under DISTINCT or ORDER BY where
                      ;; this function runs inside the Datalog query.
                      (if (params/call-marker? v)
                        {:fn :projection :projection-fn (fn [_] type-oid)
                         :args [v]}
                        type-oid))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (or (first args) :__null__)) result-var])
        result-var)

      ;; --- Array-returning functions -------------------------------------
      ;; current_schemas(bool) reports existing explicit path entries,
      ;; optionally including pg_catalog in its implicit search position.
      (= fname "current_schemas")
      (let [_ (params/session-dependent!)
            state params/*session-state*
            fn-param (symbol (str "?cur-schemas" (swap! (:var-counter ctx) inc)))
            arg (if (seq args) (first args) true)
            impl-fn (fn [include-implicit]
                      (if (or (nil? include-implicit) (= :__null__ include-implicit))
                        :__null__
                        (let [path (session-schema-path ctx state)]
                          (pg-arr/array :name
                                        (if (and include-implicit (not (some #{"pg_catalog"} path)))
                                          (into ["pg_catalog"] path) path)))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param arg) result-var])
        result-var)

      ;; string_to_array(s, sep [, null_str]) → text[]
      (= fname "string_to_array")
      (let [fn-param (symbol (str "?str-to-arr" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [s sep & [null-str]]
                      (if (or (nil? s) (= :__null__ s))
                        :__null__
                        (let [pat (if (or (nil? sep) (= "" sep))
                                    #""
                                    (java.util.regex.Pattern/compile
                                     (java.util.regex.Pattern/quote (str sep))))
                              pieces (if (= sep "")
                                       (mapv str (seq s))
                                       (vec (.split pat (str s) -1)))
                              coerced (mapv #(if (and null-str (= % null-str)) nil %)
                                            pieces)]
                          (pg-arr/array :text coerced))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; regexp_split_to_array(s, pattern) → text[]
      (= fname "regexp_split_to_array")
      (let [fn-param (symbol (str "?re-split-arr" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [s re & _flags]
                      (if (or (nil? s) (= :__null__ s))
                        :__null__
                        (pg-arr/array :text
                                      (vec (.split (java.util.regex.Pattern/compile (str re))
                                                   (str s) -1)))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; --- Array meta functions -----------------------------------------
      (#{"array_dims" "array_ndims"} fname)
      (let [[oid :as oids] (call-arg-oids ctx arg-exprs)
            element-oid (or (types/array-oid->element-oid oid)
                            (let [{:keys [typelem typcategory]} (types/catalog-type oid)]
                              (when (and (= "A" typcategory) (pos? typelem)) typelem)))
            _ (when (or (not= 1 (count oids)) (and oid (nil? element-oid)))
                (throw (no-such-function fname oids)))
            _ (when-not element-oid
                (throw (ex-info "could not determine polymorphic type because input has type unknown"
                                {:sqlstate "42804"})))
            element-type (types/oid->elem-kw element-oid)
            fn-param (symbol (str "?arr-shape" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr]
                      (let [a (coerce-pg-array arr element-type)]
                        (if (and a (pos? (pg-arr/length a)))
                          (if (= fname "array_ndims")
                            (pg-arr/ndim a)
                            (apply str
                                   (for [d (range 1 (inc (pg-arr/ndim a)))]
                                     (str "[" (pg-arr/lbound a d) ":" (pg-arr/ubound a d) "]"))))
                          :__null__)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; array_length(arr, dim) — NULL for empty or out-of-range dim,
      ;; per-dim count otherwise. Note PG returns NULL for length-0
      ;; even when dim is in range, so we check positivity.
      ;; `coerce-pg-array` reconstructs the PgArray when arr is a
      ;; stored canonical-text string from a native array column.
      (= fname "array_length")
      (let [fn-param (symbol (str "?arr-len" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr dim]
                      (if-let [a (coerce-pg-array arr)]
                        (let [n (pg-arr/length-d a (long dim))]
                          (if (and n (pos? (long n))) n :__null__))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (or (second args) 1)) result-var])
        result-var)

      (= fname "array_upper")
      (let [fn-param (symbol (str "?arr-upper" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr dim]
                      (if-let [a (coerce-pg-array arr)]
                        (let [n (pg-arr/length-d a (long dim))]
                          (if (and n (pos? (long n)))
                            (pg-arr/ubound a (long dim))
                            :__null__))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (or (second args) 1)) result-var])
        result-var)

      (= fname "array_lower")
      (let [fn-param (symbol (str "?arr-lower" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr dim]
                      (if-let [a (coerce-pg-array arr)]
                        (if (and (pos? (pg-arr/length a))
                                 (<= (long dim) (pg-arr/ndim a)))
                          (pg-arr/lbound a (long dim))
                          :__null__)
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (or (second args) 1)) result-var])
        result-var)

      ;; cardinality(arr) — total leaf count across all dimensions
      ;; (PG: differs from array_length, which is per-dim and NULL for
      ;; empty). 0 for empty array; sum across all dims for multi-dim.
      (= fname "cardinality")
      (let [fn-param (symbol (str "?card" (swap! (:var-counter ctx) inc)))
            ;; NULL in, NULL out -- cardinality of an unknown array is not 0.
            impl-fn (fn [arr]
                      (if-let [a (coerce-pg-array arr)]
                        (count (pg-arr/flat-elements a))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args)) result-var])
        result-var)

      ;; array_to_string(arr, sep [, null_replace])
      ;; array_to_string(arr, sep [, null_str]) — flattens ALL
      ;; dimensions to leaves and joins with sep. PG: per-leaf
      ;; iteration via ArrayGetNItems regardless of ndim
      ;; (varlena.c:3888). NULL elements are silently skipped when
      ;; null_str is absent; rendered as null_str when provided.
      (= fname "array_to_string")
      (let [fn-param (symbol (str "?arr-to-str" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr sep & [null-replace]]
                      (if-let [a (coerce-pg-array arr)]
                        (let [leaves (pg-arr/flat-elements a)
                              mapped (if null-replace
                                       (mapv #(if (nil? %) (str null-replace) (str %)) leaves)
                                       (keep (fn [e] (when (some? e) (str e))) leaves))]
                          (str/join (str sep) mapped))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; --- Array operator-style functions -------------------------------
      ;; array_append(arr, x) — PG rejects multi-dim
      ;; (`array_userfuncs.c:172-174`); only 1-D supported. NULL arr →
      ;; NULL; NULL x → appended as a NULL leaf. Empty arr starts
      ;; index at 1 (we keep lbound=1 for the result).
      (= fname "array_append")
      (let [fn-param (symbol (str "?arr-app" (swap! (:var-counter ctx) inc)))
            ;; array_append is NOT strict in its array argument: PostgreSQL
            ;; treats a NULL array as empty, so `array_append(NULL, 9)` is
            ;; `{9}` rather than NULL (array_userfuncs.c).
            impl-fn (fn [arr v]
                      (if-let [a (or (coerce-pg-array arr)
                                     (when (or (nil? arr) (= :__null__ arr))
                                       (pg-arr/array :unknown [])))]
                        (do
                          (when (pg-arr/multidim? a)
                            (throw (ex-info "array_append rejects multi-dim"
                                            {:error :array-element-error
                                             :detail "array_append: argument must be empty or one-dimensional array"
                                             :ndim (pg-arr/ndim a)})))
                          (pg-arr/array (:elem-type a)
                                        (conj (:elements a) v)
                                        nil
                                        (:lbounds a)))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (second args)) result-var])
        result-var)

      ;; array_prepend(x, arr) — PG rejects multi-dim
      ;; (`array_userfuncs.c:257-259`). 1-D only. PG inserts at
      ;; lbound-1 then restores lbound (line 268-274), so the result
      ;; lbound is unchanged from the input.
      (= fname "array_prepend")
      (let [fn-param (symbol (str "?arr-prep" (swap! (:var-counter ctx) inc)))
            ;; Not strict in the array argument either -- see array_append.
            impl-fn (fn [v arr]
                      (if-let [a (or (coerce-pg-array arr)
                                     (when (or (nil? arr) (= :__null__ arr))
                                       (pg-arr/array :unknown [])))]
                        (do
                          (when (pg-arr/multidim? a)
                            (throw (ex-info "array_prepend rejects multi-dim"
                                            {:error :array-element-error
                                             :detail "array_prepend: argument must be empty or one-dimensional array"
                                             :ndim (pg-arr/ndim a)})))
                          (pg-arr/array (:elem-type a)
                                        (into [v] (:elements a))
                                        nil
                                        (:lbounds a)))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (second args)) result-var])
        result-var)

      ;; array_cat(a, b) and `||` — PG handles 3 cases via
      ;; cat-rejecting-mismatch in arrays.clj (line 316-548 of
      ;; array_userfuncs.c). NULL handling: a||NULL=a, NULL||b=b
      ;; (line 348-359). Both NULL → NULL.
      (= fname "array_cat")
      (let [fn-param (symbol (str "?arr-cat" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [a b]
                      (let [pa (coerce-pg-array a)
                            pb (coerce-pg-array b)]
                        (cond
                          (and pa pb) (pg-arr/concat-arrs pa pb)
                          pa pa
                          pb pb
                          :else :__null__)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (second args)) result-var])
        result-var)

      (= fname "array_sort")
      (let [[array-oid & flag-oids :as oids] (call-arg-oids ctx arg-exprs)
            elem-oid (types/array-oid->element-oid array-oid)
            _ (when (or (not (<= 1 (count oids) 3))
                        (and array-oid (nil? elem-oid))
                        (some #(and % (not= % types/oid-bool)) flag-oids))
                (throw (no-such-function fname oids)))
            _ (when-not elem-oid
                (throw (ex-info "could not determine polymorphic type because input has type unknown"
                                {:sqlstate "42804"})))
            elem-type (types/oid->elem-kw elem-oid)
            fn-param (symbol (str "?array-sort" (swap! (:var-counter ctx) inc)))
            read-bool (fn [v] (if (string? v) (input/parse-bool v) v))
            impl-fn (fn [v & flags]
                      (if (or (fns/sql-null? v) (some fns/sql-null? flags))
                        :__null__
                        (let [descending? (read-bool (first flags))
                              nulls-first? (if (= 2 (count flags))
                                             (read-bool (second flags))
                                             descending?)]
                          (fns/array-sort (coerce-pg-array v elem-type) descending? nulls-first?))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (ctx/add-clause! ctx [(apply list fn-param args) result-var])
        result-var)

      ;; array_position(arr, v [, start]) — PG rejects multi-dim
      ;; (`array_userfuncs.c:1345`). Returns position relative to
      ;; lbound. NULL arr → NULL; not-found → NULL; matches IS NOT
      ;; DISTINCT FROM (so NULL element matches NULL search target).
      (= fname "array_position")
      (let [fn-param (symbol (str "?arr-pos" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr v & [start]]
                      (if-let [a (coerce-pg-array arr)]
                        (do
                          (when (pg-arr/multidim? a)
                            (throw (ex-info "array_position rejects multi-dim"
                                            {:error :feature-not-supported
                                             :feature "array_position on multidimensional array"
                                             :detail "searching for elements in multidimensional arrays is not supported"
                                             :ndim (pg-arr/ndim a)})))
                          (let [lb (pg-arr/lbound a 1)
                                start-off (max 0 (- (long (or start lb)) (long lb)))
                                elts (subvec (:elements a) start-off)
                                idx (first (keep-indexed
                                            (fn [i e] (when (= e v) (+ i start-off (long lb))))
                                            elts))]
                            (or idx :__null__)))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param (first args) (second args) (drop 2 args)) result-var])
        result-var)

      ;; array_remove(arr, v) — PG rejects multi-dim
      ;; (`arrayfuncs.c:6423-6426`). 1-D only. Removes ALL elements
      ;; matching v (IS NOT DISTINCT FROM). Result lbound preserved.
      (= fname "array_remove")
      (let [fn-param (symbol (str "?arr-rem" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr v]
                      (if-let [a (coerce-pg-array arr)]
                        (do
                          (when (pg-arr/multidim? a)
                            (throw (ex-info "array_remove rejects multi-dim"
                                            {:error :feature-not-supported
                                             :feature "array_remove on multidimensional array"
                                             :detail "removing elements from multidimensional arrays is not supported"
                                             :ndim (pg-arr/ndim a)})))
                          (pg-arr/array (:elem-type a)
                                        (vec (remove #(= % v) (:elements a)))
                                        nil
                                        (:lbounds a)))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (second args)) result-var])
        result-var)

      ;; array_replace(arr, from, to) — replaces ALL leaf occurrences
      ;; regardless of dim (`arrayfuncs.c:6662`). Shape preserved.
      (= fname "array_replace")
      (let [fn-param (symbol (str "?arr-rep" (swap! (:var-counter ctx) inc)))
            impl-fn (fn [arr from to]
                      (if-let [a (coerce-pg-array arr)]
                        (pg-arr/replace-leaves a #(if (= % from) to %))
                        :__null__))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param (first args) (second args) (nth args 2 nil)) result-var])
        result-var)

      ;; COALESCE(a, b, ...) → first non-null/non-sentinel arg
      (= fname "coalesce")
      (let [param-vars (vec (ctx/collect-vars args))
            _ (ctx/make-columns-optional! ctx param-vars)
            fn-param (symbol (str "?coalesce-fn" (swap! (:var-counter ctx) inc)))
            coalesce-fn (let [forms args pv param-vars]
                          (fn [& vals]
                            (let [bindings (zipmap pv vals)]
                              (reduce (fn [_ form]
                                        (let [value (interpret-form form bindings)]
                                          (if (or (nil? value) (= :__null__ value))
                                            :__null__
                                            (reduced value))))
                                      :__null__ forms))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj coalesce-fn)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param param-vars) result-var])
        result-var)

      ;; NULLIF(a, b) → [(when (not= ?a ?b) ?a) ?result]
      (= fname "nullif")
      ;; NULLIF(a, b) = a if a != b, else :__null__
      (let [_ (ctx/make-columns-optional! ctx [(first args)])
            [a b] args
            fn-param (symbol (str "?nullif-fn" (swap! (:var-counter ctx) inc)))
            nullif-fn (fn [x y] (if (or (= :__null__ x)
                                        (= x y)
                                        (and (number? x) (number? y) (== x y)))
                                  :__null__ x))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj nullif-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param a b) result-var])
        result-var)

      ;; Polymorphic quote_literal/quote_nullable call the argument type's
      ;; output function before quoting, including OID aliases and money.
      (contains? #{"quote_literal" "quote_nullable"} fname)
      (let [_ (fns/check-arity! fname (count args))
            oid (source-oid ctx (first params))
            fn-param (ctx/fresh-var! ctx)
            quote-fn (if (= fname "quote_nullable") fns/sql-quote-nullable fns/sql-quote-literal)
            render #(quote-fn (types/->pg-text % oid))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (fn [v]
                 (if (params/call-marker? v)
                   {:fn :projection :projection-fn render :args [v]}
                   (render v))))
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; CONCAT(a, b, ...) → [(str ?a ?b ...) ?result]
      (= fname "concat")
      ;; Not `str`: a temporal argument renders as java.util.Date.toString
      ;; that way. Same reason as `||` — see types/temporal->pg-text.
      (let [oids (mapv #(source-oid ctx %) params)
            fn-param (symbol (str "?pg-concat-fn" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (fn [& vs] (apply str (map types/->pg-text vs (concat oids (repeat nil))))))
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; CONCAT_WS(separator, value, ...) skips NULL values but a NULL
      ;; separator makes the whole result NULL. It is variadic and non-strict
      ;; in every argument after the separator.
      (= fname "concat_ws")
      (let [oids (mapv #(source-oid ctx %) params)
            fn-param (symbol (str "?pg-concat-ws-fn" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (fn [sep & vs]
                 (if (fns/sql-null? sep)
                   :__null__
                   (let [rendered (keep-indexed
                                   (fn [i v]
                                     (when-not (fns/sql-null? v)
                                       (types/->pg-text v (nth oids (inc i) nil))))
                                   vs)]
                     (str/join (str sep) rendered)))))
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; SUBSTR/SUBSTRING(s, start [, len])
      ;; Through sql-substring rather than a raw `subs`: `subs` throws on
      ;; the `:__null__` sentinel ("class Keyword cannot be cast to
      ;; String") and on any offset outside the string, where PostgreSQL
      ;; clamps and returns as much as overlaps.
      (or (= fname "substr") (= fname "substring"))
      (let [[s start len] args]
        (swap! (:where-clauses ctx) conj
               [(if (< 2 (count args))
                  (list 'datahike.pg.query-fns/sql-substring s start (or len :__null__))
                  (list 'datahike.pg.query-fns/sql-substring s start))
                result-var])
        result-var)

      (= fname "date_trunc")
      (let [operands (mapv params/unwrap-scalar-parens arg-exprs)
            [_ source-oid :as oids] (call-arg-oids ctx operands)
            result-oid (fns/date-trunc-resolution oids)
            _ (case result-oid
                :none (throw (no-such-function fname oids))
                :ambiguous (throw (ambiguous-function fname oids))
                nil)
            ;; A literal coerced during Parse keeps that input time zone
            ;; even when the resulting instant is truncated after SET.
            source (second operands)
            args (if (and (nil? source-oid) (instance? StringValue source))
                   (assoc args 1 (sql-cast/cast-scalar (string-value-text source) "timestamptz"
                                                       {:explicit? true :prefer-local-datetime? true}))
                   args)
            session (if (= result-oid types/oid-timestamptz)
                      (session-temporal-context! ctx)
                      {})
            fn-param (ctx/fresh-var! ctx)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj (partial fns/sql-date-trunc source-oid result-oid))
        (swap! (:where-clauses ctx) conj [(apply list fn-param session args) result-var])
        result-var)

      ;; DATE_ADD(unit, amount, epoch-seconds) → add amount to timestamp
      (= fname "date_add")
      (if (contains? #{types/oid-date types/oid-time types/oid-timestamp
                       types/oid-timestamptz}
                     (source-oid ctx (first params)))
        ;; PostgreSQL 18's date_add(timestamptz, interval [, zone]) is a
        ;; different signature from the legacy three-number compatibility
        ;; helper below. Until interval has a structural carrier, reject it
        ;; at the SQL boundary instead of adding strings or nils.
        (throw (errors/pg-error :feature-not-supported
                                {:feature "date_add with an interval"}))
        (let [[_unit amount ts] args]
          (swap! (:where-clauses ctx) conj [(list '+ ts amount) result-var])
          result-var))

      ;; DATE_DIFF(unit, end, start) → difference in days (epoch seconds / 86400)
      (= fname "date_diff")
      (let [[unit end-ts start-ts] args
            fn-param (symbol (str "?date-diff" (swap! (:var-counter ctx) inc)))
            diff-fn (fn [unit end start]
                      (when (and end start (number? end) (number? start))
                        (let [diff (- (long end) (long start))
                              ;; Normalize: accept both singular and plural
                              u (let [raw (if (keyword? unit) (name unit) (str unit))]
                                  (str/replace raw #"s$" ""))]
                          (case u
                            "year"   (let [e (java.time.Instant/ofEpochSecond (long end))
                                           s (java.time.Instant/ofEpochSecond (long start))]
                                       (- (.getYear (.atZone e java.time.ZoneOffset/UTC))
                                          (.getYear (.atZone s java.time.ZoneOffset/UTC))))
                            "month"  (let [e (.atZone (java.time.Instant/ofEpochSecond (long end)) java.time.ZoneOffset/UTC)
                                           s (.atZone (java.time.Instant/ofEpochSecond (long start)) java.time.ZoneOffset/UTC)]
                                       (+ (* 12 (- (.getYear e) (.getYear s)))
                                          (- (.getMonthValue e) (.getMonthValue s))))
                            "week"   (quot diff (* 7 86400))
                            "day"    (quot diff 86400)
                            "hour"   (quot diff 3600)
                            "minute" (quot diff 60)
                            "second" diff
                            diff))))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj diff-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param unit end-ts start-ts) result-var])
        result-var)

      ;; Temporal to_char has its own picture language -- formatting.c's
      ;; DCH side, ported in datahike.pg.datetime.format. The argument's
      ;; TYPE picks the overload and the session zone is passed for the
      ;; timestamptz one (safe: TimeZone is in the plan-cache key).
      (and (= fname "to_char")
           (contains? #{types/oid-date types/oid-time types/oid-timestamp
                        types/oid-timestamptz types/oid-interval}
                      (source-oid ctx (first params))))
      (do (swap! (:where-clauses ctx) conj
                 [(list 'datahike.pg.query-fns/sql-to-char-datetime
                        (source-oid ctx (first params))
                        (or types/*time-zone* java.time.ZoneOffset/UTC)
                        (first args) (second args))
                  result-var])
          result-var)

      ;; User-defined enum input is database metadata, so the pure scalar
      ;; helper cannot validate it without this translation-time closure.
      (contains? #{"enum_first" "enum_last" "enum_range"} fname)
      (let [argc (count args)
            valid-arity? (if (= fname "enum_range") (contains? #{1 2} argc) (= 1 argc))
            _ (when-not valid-arity?
                (throw (errors/pg-error :undefined-function
                                        {:function fname :arity argc})))
            spec (enum-spec-for-exprs ctx arg-exprs)
            _ (when-not spec
                (throw (ex-info (str "function " fname " does not exist")
                                {:error :undefined-function :sqlstate "42883"})))
            values (:values spec)
            safe-value (fn [value]
                         (when (some? value)
                           (params/assert-enum-label-safe!
                            (:db ctx) (:name spec) value)))
            impl (case fname
                   "enum_first" (fn [_] (safe-value (first values)))
                   "enum_last" (fn [_] (safe-value (last values)))
                   "enum_range"
                   (fn
                     ([_]
                      (doseq [value values] (safe-value value))
                      (pg-arr/array :text values))
                     ([lo hi]
                      (let [lo (when-not (fns/sql-null? lo) (str lo))
                            hi (when-not (fns/sql-null? hi) (str hi))
                            start (if lo (.indexOf ^java.util.List values lo) 0)
                            end (if hi (.indexOf ^java.util.List values hi) (dec (count values)))
                            selected (if (and (<= 0 start) (<= start end))
                                       (subvec values start (inc end))
                                       [])]
                        (doseq [value selected] (safe-value value))
                        (pg-arr/array :text selected)))))
            fn-param (symbol (str "?fn-" fname "-" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj impl)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      (= fname "pg_input_is_valid")
      (let [_ (fns/check-arity! fname (count args))
            db (:db ctx)
            valid? (fn [value type-name]
                     (if-let [values (params/registered-enum-values db type-name)]
                       (contains? values (str value))
                       (fns/pg-input-valid? value type-name)))
            fn-param (symbol (str "?fn-pg-input-is-valid-"
                                  (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj (fns/null-safe valid?))
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; A function whose meaning depends on the ARGUMENT TYPE, not on
      ;; the value. `length` is the case this exists for: on an lseg or
      ;; a path it is the geometric length, and the generic `length`
      ;; answered with the character count of the canonical text -- 13
      ;; for `[(0,0),(3,4)]`, where PostgreSQL says 5. A plausible
      ;; number and no error. The value cannot tell us: a geometric
      ;; value is canonical TEXT, so only the static type can.
      (and (= 1 (count args))
           (contains? #{"length"} fname)
           (#{"lseg" "path"} (or (geo-type-of-oid (first (call-arg-oids ctx arg-exprs))) "")))
      (let [tname (geo-type-of-oid (first (call-arg-oids ctx arg-exprs)))
            fn-param (symbol (str "?fn-geo-" fname "-"
                                  (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (fns/null-safe (fn [v] (geo/geometric-length tname (str v)))))
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; Known mapped functions. Emit via an in-param wrapping `null-safe`
      ;; so SQL NULL propagates (UPPER(NULL)=NULL etc.) instead of throwing
      ;; when a raw Clojure fn receives the `:__null__` keyword sentinel.
      (contains? fns/sql-fn->clj-fn fname)
      (let [;; Resolve the arity here, at translate time, the way PG
            ;; resolves against pg_proc during parse/analyze: a bad
            ;; argument count is 42883, not a runtime ArityException
            ;; surfacing as XX000.
            _ (fns/check-arity! fname (count args))
            _ (when (contains? #{"to_regproc" "to_regprocedure" "regproc" "regprocedure"
                                 "to_regclass" "to_regnamespace" "to_regtype" "regclass" "regtype" "regnamespace"} fname)
                (params/session-dependent!))
            clj-fn (get fns/sql-fn->clj-fn fname)
            ;; Strictness is the rule, not a law -- see fns/non-strict-fns.
            spec (get fns/sql-function-specs fname)
            wrapped (if (or (contains? fns/non-strict-fns fname)
                            (= false (:strict? spec)))
                      clj-fn
                      (fns/null-safe clj-fn))
            fn-param (symbol (str "?fn-" fname "-"
                                  (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj wrapped)
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; jsonb_build_object(k1, v1, k2, v2, ...) → in-param fn
      (= fname "json_build_object")
      (let [fn-param (symbol (str "?json-build-obj" (swap! (:var-counter ctx) inc)))
            args (json-typed-args ctx params args)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/json-build-object)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      (= fname "json_build_array")
      (let [fn-param (symbol (str "?json-build-arr" (swap! (:var-counter ctx) inc)))
            args (json-typed-args ctx params args)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/json-build-array)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      (contains? #{"jsonb_build_object" "jsonb_build_array"} fname)
      (let [fn-param (ctx/fresh-var! ctx)
            constructor (jb/jsonb-constructor (= fname "jsonb_build_object")
                                              (mapv #(source-oid ctx %) params))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj constructor)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; jsonb_strip_nulls(jsonb) → single-arg in-param fn
      (contains? #{"jsonb_strip_nulls" "json_strip_nulls"} fname)
      (let [fn-param (symbol (str "?jsonb-strip-nulls" (swap! (:var-counter ctx) inc)))
            ;; Same transformation, different RENDERING: a json result is
            ;; compact where a jsonb one is spaced. Returning text here
            ;; rather than a Clojure value is what lets the family decide,
            ;; since the output path cannot tell them apart.
            json? (= fname "json_strip_nulls")]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (if json?
                 (comp jb/serialize-json jb/jsonb-strip-nulls)
                 jb/jsonb-strip-nulls))
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; jsonb_typeof(jsonb) → string type name
      (contains? #{"jsonb_typeof" "json_typeof"} fname)
      (let [fn-param (symbol (str "?jsonb-typeof" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/jsonb-typeof)
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; jsonb_array_length(jsonb) → integer
      (contains? #{"jsonb_array_length" "json_array_length"} fname)
      (let [fn-param (symbol (str "?jsonb-arr-len" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/jsonb-array-length)
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; to_jsonb(any) / to_json(any) / row_to_json(record) →
      ;; parse/pass-through. `row_to_json` is `to_json` restricted to a
      ;; composite; with whole-row references producing a PgRecord it
      ;; needs no separate implementation, and it is the call PostgREST
      ;; puts on every read.
      (contains? #{"to_jsonb" "to_json" "row_to_json"} fname)
      (let [args (if (jsonb-column? ctx (first params)) args (json-typed-args ctx params args))
            json-family? (contains? #{"to_json" "row_to_json"} fname)
            fn-param (symbol (str "?to-jsonb" (swap! (:var-counter ctx) inc)))
            ;; to_jsonb does NOT parse its argument: a text value becomes
            ;; a json STRING. Only an argument that already IS json/jsonb
            ;; passes through, and at runtime both are Clojure strings —
            ;; so the column type decides, as it does for `||` and `-`.
            already-json? (jsonb-column? ctx (first params))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (cond
                 ;; row_to_json is declared `row_to_json(record)`, so
                 ;; PostgreSQL rejects a non-composite argument at
                 ;; lookup: `row_to_json(1)` is
                 ;; `function row_to_json(integer) does not exist`.
                 ;; to_json takes `anyelement` and accepts it.
                 (= fname "row_to_json")
                 (fn [v]
                   (when-not (or (nil? v) (= :__null__ v) (pg-rec/record? v))
                     (throw (errors/pg-error
                             :undefined-function
                             {:function (str "row_to_json("
                                             (get types/oid->pg-name
                                                  (types/infer-oid-from-value v)
                                                  "unknown")
                                             ")")
                              :hint (str "No function matches the given name "
                                         "and argument types. You might need "
                                         "to add explicit type casts.")})))
                   (jb/to-json v already-json?))

                 json-family? #(jb/to-json % already-json?)
                 :else        #(jb/to-jsonb % already-json?)))
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; jsonb_pretty(jsonb) → formatted JSON string
      (= fname "jsonb_pretty")
      (let [fn-param (symbol (str "?jsonb-pretty" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/jsonb-pretty)
        (swap! (:where-clauses ctx) conj [(list fn-param (first args)) result-var])
        result-var)

      ;; jsonb_set(target, path, new_value) or (target, path, new_value, create_missing?)
      (= fname "jsonb_set")
      (let [fn-param (symbol (str "?jsonb-set" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/jsonb-set)
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; jsonb_extract_path(target, key1, key2, ...) → jsonb
      ;; Equivalent to #> operator
      (contains? #{"jsonb_extract_path" "json_extract_path"} fname)
      (let [target (first args)
            path (rest args)
            fn-param (symbol (str "?jsonb-path" (swap! (:var-counter ctx) inc)))
            result-var (ctx/fresh-var! ctx)
            json-family? (= fname "json_extract_path")]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj
               (fn [value steps]
                 (let [result (jb/jsonb-get-path value steps)]
                   (if (= :__null__ result)
                     :__null__
                     ((if json-family? jb/serialize-json jb/serialize-jsonb)
                      result)))))
        (swap! (:where-clauses ctx) conj [(list fn-param target (vec path)) result-var])
        result-var)

      ;; jsonb_extract_path_text(target, key1, key2, ...) → text
      ;; Same as jsonb_extract_path but returns text
      (contains? #{"jsonb_extract_path_text" "json_extract_path_text"} fname)
      (let [target (first args)
            path (rest args)
            fn-param (symbol (str "?jsonb-pathtext" (swap! (:var-counter ctx) inc)))
            result-var (ctx/fresh-var! ctx)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj jb/jsonb-get-path-text)
        (swap! (:where-clauses ctx) conj [(list fn-param target (vec path)) result-var])
        result-var)

      ;; jsonb_insert(target, path, new_value [, insert_after])
      (= fname "jsonb_insert")
      (let [fn-param (symbol (str "?jsonb-insert" (swap! (:var-counter ctx) inc)))
            result-var (ctx/fresh-var! ctx)]
        (swap! (:in-params ctx) conj fn-param)
        ;; The optional `insert_after` flag has to reach jsonb-insert —
        ;; dropping it silently turned every call into insert-before.
        (swap! (:in-args ctx) conj
               (fn ([t p v] (jb/serialize-jsonb (jb/jsonb-insert t p v)))
                 ([t p v a] (jb/serialize-jsonb (jb/jsonb-insert t p v a)))))
        (swap! (:where-clauses ctx) conj [(apply list fn-param args) result-var])
        result-var)

      ;; jsonb_object_keys(jsonb) → returns set of keys; serialized as JSON array string
      (contains? #{"jsonb_object_keys" "json_object_keys"} fname)
      (let [target (first args)
            fn-param (symbol (str "?jsonb-keys" (swap! (:var-counter ctx) inc)))
            result-var (ctx/fresh-var! ctx)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj (fn [v] (jb/serialize-jsonb (vec (jb/jsonb-object-keys v)))))
        (swap! (:where-clauses ctx) conj [(list fn-param target) result-var])
        result-var)

      ;; Set-returning functions — when used in SELECT, serialize result
      ;; jsonb_object_agg(key, value) — builds jsonb object from key-value pairs
      ;; array_agg is handled by the aggregate path (sql-aggregate->datalog
      ;; now includes it; stmt.clj routes it through translate-select's
      ;; aggregate branch which collects values across rows into a PgArray
      ;; via datahike.pg.sql.fns/filter-array-agg).

      ;; Set-returning jsonb functions — when used in SELECT, serialize result
      ;; (proper FROM-clause expansion requires LATERAL which is future work)
      (contains? #{"jsonb_each" "jsonb_each_text" "jsonb_array_elements" "jsonb_array_elements_text"} fname)
      (let [target (first args)
            srf-fn (case fname
                     "jsonb_each"              (fn [v] (jb/serialize-jsonb (vec (jb/jsonb-each v))))
                     "jsonb_each_text"         (fn [v] (jb/serialize-jsonb (vec (jb/jsonb-each-text v))))
                     "jsonb_array_elements"    (fn [v] (jb/serialize-jsonb (jb/jsonb-array-elements v)))
                     "jsonb_array_elements_text" (fn [v] (jb/serialize-jsonb (vec (jb/jsonb-array-elements-text v)))))
            fn-param (symbol (str "?jsonb-srf" (swap! (:var-counter ctx) inc)))
            result-var (ctx/fresh-var! ctx)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj srf-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param target) result-var])
        result-var)

      ;; PG's format() function — text formatting with %I (quoted
      ;; identifier), %L (quoted literal), %s (raw string), %%
      ;; (escape). Java's String.format chokes on %I/%L, so we
      ;; can't just delegate. Metabase's describe-fields query uses
      ;; FORMAT('%I.%I', schema, table) to build qualified names —
      ;; not optional.
      ;; format() -- varlena.c's text_format, ported in `fns/sql-format`.
      ;; Each argument renders through its type's output function, so the
      ;; types travel with the call.
      (= fname "format")
      (let [oids (mapv #(source-oid ctx %) (rest params))
            fn-param (symbol (str "?pg-format" (swap! (:var-counter ctx) inc)))]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj (partial fns/sql-format oids))
        (swap! (:where-clauses ctx) conj
               [(apply list fn-param args) result-var])
        result-var)

      ;; Unknown function.
      ;;
      ;; Names datalog could resolve used to be passed through, "so a
      ;; caller reaches a Clojure fn we did not enumerate". That made
      ;; every `clojure.core` name a SQL function of this server:
      ;; `slurp('/etc/passwd')` read a file and `spit('/tmp/x','y')`
      ;; wrote one, for any client that can connect. What it did not
      ;; hit was an error from our internals rather than PostgreSQL's
      ;; -- `deref(1)` a ClassCastException, `eval(1)` datalog's own
      ;; "Unknown function", both XX000.
      ;;
      ;; A function this database defines. Looked up LAST, so nothing
      ;; built in can be shadowed -- PostgreSQL would resolve by argument
      ;; types and could pick a user function over a built-in of the same
      ;; name, which name+arity resolution cannot do safely.
      (user-sql-function (:db ctx) fname (count arg-exprs)
                         (call-arg-oids ctx arg-exprs))
      (let [ent (user-sql-function (:db ctx) fname (count arg-exprs)
                                   (call-arg-oids ctx arg-exprs))]
        (if (= "plpgsql" (:datahike.pg.function/language ent))
          (call-plpgsql-function ctx ent arg-exprs)
          (inline-sql-function ctx ent arg-exprs)))

      ;; A SQL client names the functions the catalog has; every other
      ;; name is 42883, worded as ParseFuncOrColumn words it.
      :else
      (throw (no-such-function fname (call-arg-oids ctx arg-exprs))))))

(defn- interpreted-fn
  "The function a projection form's head names, when the head is a
   literal symbol rather than a bound fn-param.

   The heads this translator emits are datalog aggregates and pure
   helpers -- `count`, `min`, one of `datahike.pg.query-fns`. They
   resolve as the engine resolves them while pg-datahike runs a query
   (`datahike.pg.resolve/symbol-resolver`), whatever resolver the
   process has: resolving through the runtime would make every public
   of `clojure.core` reachable the moment a user-derived symbol got
   this far. A constant head nothing resolves is our bug, not NULL."
  [op]
  (when (symbol? op)
    (or (pg-resolve/symbol-resolver op)
        (when-not (str/starts-with? (name op) "?")
          (throw (ex-info (str "No function for projection head " op)
                          {:type :datahike.pg/unresolved-function :symbol op}))))))

(defn interpret-form
  "Interpret a Clojure-like form against a variable bindings map.
   Handles: arithmetic (+, -, *, /, rem), comparisons (>, <, >=, <=, =, not=),
   boolean (and, or, not), nil checks (nil?, some?), identity, and str.
   Constants and unbound symbols pass through unchanged."
  [form bindings]
  (cond
    (and (symbol? form) (contains? bindings form))
    (get bindings form)

    (or (number? form) (string? form) (keyword? form) (boolean? form) (nil? form))
    form

    (seq? form)
    (let [[op & args] form]
      (case op
        +   (let [[a b :as values] (mapv #(interpret-form % bindings) args)]
              (if (some params/call-marker? values)
                {:fn :projection :projection-fn + :args values}
                (when (and (some? a) (some? b)
                           (not= :__null__ a) (not= :__null__ b))
                  (+ a b))))
        -   (let [[a b :as values] (mapv #(interpret-form % bindings) args)]
              (if (some params/call-marker? values)
                {:fn :projection :projection-fn - :args values}
                (when (and (some? a) (some? b)
                           (not= :__null__ a) (not= :__null__ b))
                  (- a b))))
        *   (let [[a b :as values] (mapv #(interpret-form % bindings) args)]
              (if (some params/call-marker? values)
                {:fn :projection :projection-fn * :args values}
                (when (and (some? a) (some? b)
                           (not= :__null__ a) (not= :__null__ b))
                  (* a b))))
        /   (let [[a b :as values] (mapv #(interpret-form % bindings) args)]
              (if (some params/call-marker? values)
                {:fn :projection :projection-fn / :args values}
                (when (and (some? a) (some? b)
                           (not= :__null__ a) (not= :__null__ b)
                           (not (zero? b)))
                  (/ a b))))
        rem (let [[a b :as values] (mapv #(interpret-form % bindings) args)]
              (if (some params/call-marker? values)
                {:fn :projection :projection-fn rem :args values}
                (when (and (some? a) (some? b)
                           (not= :__null__ a) (not= :__null__ b)
                           (not (zero? b)))
                  (rem a b))))
        (> >= < <=)
        (let [[a b] (mapv #(interpret-form % bindings) args)]
          (and (some? a) (some? b) (not= :__null__ a) (not= :__null__ b)
               (case op
                 >  (> a b)
                 >= (>= a b)
                 <  (< a b)
                 <= (<= a b))))
        =     (let [[a b] (mapv #(interpret-form % bindings) args)]
                (= a b))
        not=  (let [[a b] (mapv #(interpret-form % bindings) args)]
                (not= a b))
        ;; Kleene, not Clojure truthiness: the `:__null__` sentinel is
        ;; TRUTHY, so `every?`/`some?`/`not` all read UNKNOWN as TRUE.
        ;; Reduce pairwise through the same tables the datalog path uses.
        and   (reduce fns/sql-and3 true (mapv #(interpret-form % bindings) args))
        or    (reduce fns/sql-or3 false (mapv #(interpret-form % bindings) args))
        not   (fns/sql-not3 (interpret-form (first args) bindings))
        nil?  (let [v (interpret-form (first args) bindings)]
                (nil? v))
        some? (let [v (interpret-form (first args) bindings)]
                (some? v))
        identity (interpret-form (first args) bindings)
        str   (apply str (mapv #(interpret-form % bindings) args))
        ;; Fallback: a generated fn-param symbol bound by the Datalog
        ;; runtime to a user-registered fn (e.g. `?pg-format6` for
        ;; format(), `?case-fn7`, `?in-set8`) — call it on the
        ;; interpreted args, or resolve the literal symbol the
        ;; translator emitted (`count`, `min`, one of ours).
        (let [evaluated-args (mapv #(interpret-form % bindings) args)
              f-from-bindings (when (symbol? op) (get bindings op))
              f (or (when (fn? f-from-bindings) f-from-bindings)
                    (interpreted-fn op))]
          (when f
            (if (some params/call-marker? evaluated-args)
              {:fn :projection :projection-fn f :args evaluated-args}
              (apply f evaluated-args))))))

    :else form))

(defn split-aggregate-projection
  "Split the Datalog clauses a select item emitted into the ones that
   belong to the QUERY and the projection FORM that has to run after it.

   An aggregate's value does not exist until the grouping step, so
   nothing computed FROM one can be a clause in the same query --
   `round(avg(x), 2)` emits `[(?pg-round ?agg ?scale) ?out]`, and `?agg`
   is a find element, not a binding. PostgreSQL draws the same line: the
   scan and the aggregate below, the projection above.

   Every SSA-style binding emitted while translating this SELECT item is
   above that line once its output feeds the final projection. Those bindings
   are inlined back into one nested form. Source-column bindings were emitted
   before this item's clause slice and therefore remain query inputs; this is
   what keeps an ordinary grouped column in the same expression
   (`sum(x) + id * 2`) available without making the derived scalar a new
   grouping key.

   Returns [query-clauses projection-form]."
  [v clauses agg-vars]
  (let [out-of (fn [c] (when (and (vector? c) (= 2 (count c)) (seq? (first c)))
                         (second c)))
        ;; `get-else` is a source-column read, not projection work. Inlining
        ;; it would hide the source variable from the 42803 grouping check
        ;; and leave post-processing without a db/eid execution context.
        source-binding? (fn [c]
                          (and (vector? c) (seq? (first c))
                               (= 'get-else (ffirst c))))
        by-out (into {} (keep (fn [c]
                                (when (and (not (source-binding? c))
                                           (out-of c))
                                  [(out-of c) (first c)])))
                     clauses)
        expanded (volatile! (set agg-vars))
        inline (fn inline [x]
                 (cond
                   (and (symbol? x) (contains? by-out x))
                   (do (vswap! expanded conj x)
                       (inline (get by-out x)))

                   (seq? x) (apply list (map inline x))
                   :else x))
        form (inline v)
        keep-cs (vec (remove (fn [c]
                               (contains? @expanded (out-of c)))
                             clauses))]
    [keep-cs form]))

(defn translate-deferred-form
  "Translate one lazy SQL operand into an interpreted form.

   Translation normally emits SSA-style Datalog bindings eagerly. CASE and
   COALESCE must instead evaluate only the selected operand, so capture the
   bindings emitted by this operand, inline the dependency chain feeding its
   result, and retain only source-column reads needed to supply runtime vars."
  [ctx translate]
  (let [before (vec @(:where-clauses ctx))
        start (count before)
        value (translate)
        after (vec @(:where-clauses ctx))
        emitted (subvec after start)
        [retained form] (split-aggregate-projection value emitted #{})]
    (reset! (:where-clauses ctx) (into before retained))
    form))

(defn- normalize-array-read-dimensions [dimensions]
  (let [slice? (some #(= :slice (:kind %)) dimensions)]
    {:slice? slice?
     :dimensions
     (mapv (fn [dimension]
             (if slice?
               (if (= :element (:kind dimension))
                 {:kind :slice
                  :lower 1 :lower-provided? true
                  :upper (:index dimension) :upper-provided? true}
                 (cond-> {:kind :slice
                          :lower-provided? (contains? dimension :lower)
                          :upper-provided? (contains? dimension :upper)}
                   (contains? dimension :lower) (assoc :lower (:lower dimension))
                   (contains? dimension :upper) (assoc :upper (:upper dimension))))
               dimension))
           dimensions)}))

(defn- name-byte
  "Fetch a byte from PostgreSQL's zero-based, NUL-padded NameData."
  [^String value index]
  (when (<= 0 index 63)
    (let [bytes (.getBytes value java.nio.charset.StandardCharsets/UTF_8)
          b (if (< index (min 63 (alength bytes)))
              (bit-and 0xff (aget bytes (int index)))
              0)]
      (sql-cast/internal-char-output b))))

(defn- translate-array-read!
  "Compile a complete PostgreSQL array read without exposing lower-rank rows.

   The inert projection stages the strict container before its subscripts, then
   evaluates all upper/index expressions followed by all lower expressions. A
   NULL container therefore skips stateful indices, while a NULL index is
   observed only after every supplied index has run."
  [ctx expression]
  (let [{:keys [base dimensions]} (oid-infer/array-read-chain expression)
        {:keys [slice? dimensions]} (normalize-array-read-dimensions dimensions)
        base-oid (source-oid ctx base)
        name? (= types/oid-name base-oid)
        _ (when (and name? slice?)
            (throw (errors/pg-error
                    :feature-not-supported
                    {:message "slices of fixed-length arrays not implemented"})))
        base-elem-type (some-> base-oid
                               types/array-oid->element-oid
                               types/oid->elem-kw)
        _ (when (and base-oid
                     (not name?)
                     (not (contains? types/array-oid->element-oid base-oid)))
            (throw (errors/pg-error
                    :feature-not-supported
                    {:feature (str "subscripted reads of "
                                   (types/format-type base-oid -1))})))
        base-form (translate-deferred-form ctx #(translate-expr ctx base))
        bounds (into (into []
                           (keep-indexed
                            (fn [i dimension]
                              (let [key (if slice? :upper :index)]
                                (when (contains? dimension key)
                                  {:path [i key] :expression (get dimension key)}))))
                           dimensions)
                     (when slice?
                       (keep-indexed
                        (fn [i dimension]
                          (when (contains? dimension :lower)
                            {:path [i :lower] :expression (:lower dimension)}))
                        dimensions)))
        bounds-typechecked
        (doseq [{:keys [expression]} bounds
                :when (instance? net.sf.jsqlparser.expression.Expression expression)]
          (when (and (not (oid-infer/untyped-literal? expression))
                     (not (pgs/assignment-cast-exists?
                           (:db ctx) (source-oid ctx expression) types/oid-int4)))
            (throw (ex-info "array subscript must have type integer"
                            {:error :datatype-mismatch :sqlstate "42804"}))))
        compiled-bounds
        (do
          bounds-typechecked
          (mapv (fn [{:keys [expression] :as bound}]
                  (assoc bound :form
                         (if (instance? net.sf.jsqlparser.expression.Expression expression)
                           (translate-deferred-form ctx #(translate-expr ctx expression))
                           expression)))
                bounds))
        forms (into [base-form] (map :form) compiled-bounds)
        variables (vec (ctx/collect-vars forms))
        fn-param (symbol (str "?array-read-" (swap! (:var-counter ctx) inc)))
        out-var (ctx/fresh-var! ctx)
        build-marker
        (fn [& values]
          (let [bindings (zipmap variables values)
                interpret #(interpret-form % bindings)
                null? #(or (nil? %) (= :__null__ %))
                cast-bound (fn [value]
                             (if (null? value)
                               :__null__
                               (sql-cast/cast-scalar value "int4" {:explicit? false})))
                decode (if name?
                         identity
                         (fn [container]
                           (or (coerce-pg-array container base-elem-type)
                               (throw (errors/pg-error
                                       :feature-not-supported
                                       {:feature "subscripted reads of this value"})))))
                finish
                (fn [array resolved]
                  (if (some null? resolved)
                    :__null__
                    (let [runtime-dimensions
                          (reduce (fn [ds [{:keys [path]} value]]
                                    (assoc-in ds path value))
                                  dimensions
                                  (map vector compiled-bounds resolved))
                          value
                          (cond
                            name? (when (= 1 (count resolved))
                                    (name-byte array (first resolved)))
                            slice? (pg-arr/slice-at
                                    array
                                    (mapv #(select-keys % [:lower :upper
                                                           :lower-provided?
                                                           :upper-provided?])
                                          runtime-dimensions))
                            :else (pg-arr/element-at-indices
                                   array (mapv :index runtime-dimensions)))]
                      (if (nil? value) :__null__ value))))
                resume-staged
                (fn [base-value resolved-prefix current-value remaining]
                  {:fn :assignment
                   :assignment-fn
                   (fn [resolve-value]
                     (let [container (resolve-value base-value)]
                       (if (null? container)
                         :__null__
                         (let [array (decode container)
                               initial (cond-> resolved-prefix
                                         (some? current-value)
                                         (conj (cast-bound
                                                (resolve-value current-value))))
                               resolved
                               (reduce (fn [out {:keys [form]}]
                                         (conj out
                                               (cast-bound
                                                (resolve-value (interpret form)))))
                                       initial remaining)]
                           (finish array resolved)))))})
                base-value (interpret base-form)]
            (cond
              ;; No bound has run yet, so resolving a deferred container can
              ;; still preserve strict-fetch semantics and skip every index.
              (params/call-marker? base-value)
              (resume-staged base-value [] nil compiled-bounds)

              (null? base-value) :__null__

              :else
              (let [array (decode base-value)]
                (loop [remaining compiled-bounds, resolved []]
                  (if-let [bound (first remaining)]
                    (let [value (interpret (:form bound))]
                      (if (params/call-marker? value)
                        ;; Preserve the already evaluated prefix and the exact
                        ;; marker object. The resolver continues with later
                        ;; forms only after this value resolves and casts.
                        (resume-staged base-value resolved value (next remaining))
                        (recur (next remaining) (conj resolved (cast-bound value)))))
                    (finish array resolved)))))))
        form (apply list fn-param variables)]
    (ctx/make-columns-optional! ctx variables)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj build-marker)
    (if ctx/*defer-expression-materialization*
      form
      (do (ctx/add-clause! ctx [form out-var]) out-var))))

(defn translate-case-expr
  "Translate a CASE WHEN expression by compiling a Clojure function
   and passing it as an :in parameter. Returns the result variable.

   Supports both searched CASE (CASE WHEN cond THEN ...) and simple
   CASE (CASE expr WHEN val THEN ...).

   The CASE function takes all referenced variables as arguments and
   evaluates the cond expression at query time."
  [ctx ^CaseExpression case-expr]
  (let [when-clauses (.getWhenClauses case-expr)
        else-expr (.getElseExpression case-expr)
        _ (validate-common-enum-literals! ctx
                                          (into (cond-> [] else-expr (conj else-expr))
                                                (map #(.getThenExpression ^WhenClause %) when-clauses))
                                          "CASE")
        switch-expr (.getSwitchExpression case-expr)
        result-var (ctx/fresh-var! ctx)
        ;; For simple CASE (CASE x WHEN v THEN r), translate the switch expression
        switch-val (when switch-expr (translate-expr ctx switch-expr))
        ;; Translate conditions and then-values
        branches (mapv (fn [^WhenClause wc]
                         (let [when-val (.getWhenExpression wc)
                               then-val (.getThenExpression wc)
                               _ (when switch-expr
                                   (check-comparison-types! ctx '= switch-expr when-val))
                               test (translate-deferred-form
                                     ctx
                                     #(if switch-val
                                        (list 'datahike.pg.query-fns/sql-eq? switch-val
                                              (translate-expr ctx when-val))
                                        (translate-predicate-expr ctx when-val)))
                               then (translate-deferred-form
                                     ctx #(translate-expr ctx then-val))]
                           ;; Detect unsupported: aggregate refs in CASE branches
                           (when (or (map? test) (map? then))
                             (throw (ex-info "aggregate in CASE not supported"
                                             {:error :feature-not-supported
                                              :feature "aggregate function in CASE branch"
                                              :detail "CASE expressions referencing aggregate functions (e.g. CASE WHEN COUNT(*) > 1) are not supported in Datahike SQL. Use a subquery."
                                              :expr (str case-expr)})))
                           {:test test :then then}))
                       when-clauses)
        else-val (when else-expr
                   (translate-deferred-form
                    ctx #(translate-expr ctx else-expr)))
        ;; Collect all symbols (variables) from the branches
        all-forms (concat (mapcat (fn [{:keys [test then]}] [test then]) branches)
                          (when else-val [else-val]))
        param-vars (vec (ctx/collect-vars all-forms))
        ;; Build the function parameter symbol (for :in)
        fn-param (symbol (str "?case-fn" (swap! (:var-counter ctx) inc)))
        ;; Build the cond body as a Clojure fn.
        ;; Use :__null__ sentinel for missing ELSE (SQL NULL), not nil,
        ;; because Datahike function bindings ignore nil results.
        effective-else (if (nil? else-val) :__null__ else-val)
        case-fn (let [branch-data (mapv (fn [{:keys [test then]}] [test then]) branches)
                      pv param-vars
                      else-v effective-else
                      ;; A branch value that evaluates to nil is SQL NULL,
                      ;; and NULL has to leave here as the `:__null__`
                      ;; sentinel: a datalog function binding that yields
                      ;; nil FILTERS THE ROW, so `CASE WHEN id=1 THEN NULL
                      ;; ELSE 2 END` returned four rows where PostgreSQL
                      ;; returns five. `effective-else` covers a MISSING
                      ;; ELSE; this covers an explicit NULL in either arm.
                      nulled  (fn [v] (if (nil? v) :__null__ v))]
                  (fn [& args]
                    (let [bindings (zipmap pv args)]
                      ;; A branch is taken only when its test is TRUE.
                      ;; UNKNOWN is not: `CASE WHEN NULL THEN 'y' ELSE 'n'`
                      ;; is 'n', and the sentinel is truthy, so a bare
                      ;; `(when (interpret-form …))` took the branch.
                      ;;
                      ;; The hit is wrapped in a vector so that "a branch
                      ;; matched and produced FALSE or NULL" stays
                      ;; distinguishable from "no branch matched".
                      ;; `(or (some …) else)` could not tell those apart, so
                      ;; `CASE WHEN true THEN false ELSE true END` answered
                      ;; true. And the ELSE is evaluated only on a miss --
                      ;; CASE short-circuits, so `CASE WHEN 1=1 THEN 1 ELSE
                      ;; 2/0 END` must never run the division.
                      (if-let [hit (reduce (fn [_ [test-form then-form]]
                                             (when (true? (interpret-form test-form bindings))
                                               (reduced [(nulled (interpret-form then-form bindings))])))
                                           nil
                                           branch-data)]
                        (first hit)
                        (nulled (interpret-form else-v bindings))))))]
    ;; Make column args optional so entities with NULLs aren't excluded
    (ctx/make-columns-optional! ctx param-vars)
    ;; Register the :in parameter and its runtime value
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj case-fn)
    ;; Add the function-call binding: [(?case-fn ?a ?b ...) ?result]
    (swap! (:where-clauses ctx) conj
           [(apply list fn-param param-vars) result-var])
    ;; PostgreSQL gives ELSE the first (most significant) position when
    ;; selecting CASE's common type.
    (coerce-to-common! ctx result-var
                       (concat (when else-expr [else-expr])
                               (mapv (fn [^WhenClause wc] (.getThenExpression wc))
                                     when-clauses))
                       "CASE")))

(defn- materialize-nested!
  "Bottom-up, bind every compound ARGUMENT of a form to its own variable.

   Datahike resolves function/predicate arguments FLAT -- only top-level
   ?var symbols are substituted -- and rejects a nested seq argument
   outright (datahike.query.analyze/check-fn-args), because it would
   otherwise reach the function as a literal, never-evaluated list. So a
   projected boolean like

     (sql-and3 (sql-eq3? ?a 10) (sql-eq3? ?b 20))

   has to be flattened into its own clauses:

     [(sql-eq3? ?a 10) ?m1] [(sql-eq3? ?b 20) ?m2] [(sql-and3 ?m1 ?m2) ?r]

   `(quote x)` is the one seq shape datahike does accept as an argument,
   so it is passed through untouched."
  [ctx form]
  (if (and (seq? form) (not= 'quote (first form)))
    (let [[op & args] form]
      (cons op (mapv (fn [a]
                       (if (and (seq? a) (not= 'quote (first a)))
                         (ctx/materialize-arg! ctx (materialize-nested! ctx a))
                         a))
                     args)))
    form))

(defn- like-escape-char
  "The ESCAPE character of a LIKE, defaulting to backslash.

   JSqlParser hands the clause over as a StringValue whose `toString`
   KEEPS the quotes, so taking its first character gave `'` and every
   `ESCAPE x` escaped the quote character instead of x: `'a%c' LIKE
   'a$%c' ESCAPE '$'` answered false, and the same in WHERE answered no
   rows."
  [^LikeExpression e]
  (let [esc (.getEscape e)
        text (cond
               (nil? esc) nil
               (instance? StringValue esc) (.getValue ^StringValue esc)
               :else (let [t (str esc)]
                       (if (and (> (count t) 1)
                                (str/starts-with? t "'")
                                (str/ends-with? t "'"))
                         (subs t 1 (dec (count t)))
                         t)))]
    (if (str/blank? text)
      (Character/valueOf \\)
      (Character/valueOf (char (first text))))))

(defn like-pattern->regex
  "Compile a SQL LIKE pattern to a java.util.regex.Pattern.

   `%` is `.*`, `_` is `.`, everything else is quoted, and `escape`
   (default `\\`) escapes the next character. Anchored at both ends,
   because LIKE matches the WHOLE string.

   Public and shared: the UPDATE SET condition evaluator needs exactly this
   compilation, and adding a third copy of it beside the two already in
   this namespace is how the LIKE branches drift apart."
  ([pattern case-insensitive?] (like-pattern->regex pattern case-insensitive? \\))
  ([pattern case-insensitive? ^Character escape]
   (let [^String pat-str (str pattern)
         re-sb (StringBuilder. "^")]
     (loop [i 0]
       (when (< i (count pat-str))
         (let [c (.charAt pat-str i)]
           (if (= c (.charValue escape))
             (if (< (inc i) (count pat-str))
               (do (.append re-sb (java.util.regex.Pattern/quote
                                   (str (.charAt pat-str (inc i)))))
                   (recur (+ i 2)))
               (recur (inc i)))
             (case c
               \% (do (.append re-sb ".*") (recur (inc i)))
               \_ (do (.append re-sb ".") (recur (inc i)))
               (do (.append re-sb (java.util.regex.Pattern/quote (str c)))
                   (recur (inc i))))))))
     (.append re-sb "$")
     (re-pattern (cond->> (str re-sb) case-insensitive? (str "(?i)"))))))

(defn- any-all-op-fn
  "Runtime `x <op> ANY(arr)` / `x <op> ALL(arr)`.

   Kleene over the elements: ALL is the AND, ANY the OR, so a NULL element
   makes the answer UNKNOWN only when no other element has already settled
   it -- `2 <> ALL(ARRAY[2,NULL])` is FALSE because an element that EQUALS
   settles it, while `2 <> ALL(ARRAY[3,NULL])` is UNKNOWN.

   One definition for both operators. The `=` and `<>` branches each had
   their own copy forty lines apart, and only the `<>` one had been made
   three-valued -- so `3 = ANY(ARRAY[1,NULL])` answered FALSE where
   PostgreSQL says NULL."
  ([kind cmp] (any-all-op-fn kind cmp coerce-pg-array))
  ([kind cmp read-arr]
   (fn [c a]
     (let [arr (read-arr a)
           els (when arr (pg-arr/flat-elements arr))]
       (cond
         ;; An EMPTY array settles the answer whatever the scalar is,
         ;; NULL included: there is no element to be unknown about.
         ;; `NULL > ANY(ARRAY[]::int[])` is FALSE and `NULL > ALL(…)` is
         ;; TRUE in PostgreSQL, where we answered NULL for both.
         (and arr (empty? els)) (= kind "all")
         (or (fns/sql-null? c) (nil? arr)) :__null__
         :else
         (let [cmps (map (fn [el]
                           (if (or (nil? el) (= :__null__ el))
                             :__null__
                             (cmp c el)))
                         els)]
           (if (= kind "all")
             (reduce fns/sql-and3 true cmps)
             (reduce fns/sql-or3 false cmps))))))))

(def ^:private quantified-cmp-fns
  "The per-element comparison each `<op> ANY/ALL(…)` runs. Two-valued on
   purpose: an element that IS NULL is turned into UNKNOWN by
   `any-all-op-fn`'s Kleene fold, so the comparison itself never sees
   one. `clojure.core`'s operators were used here instead, and they
   throw on the `:__null__` sentinel -- `WHERE v > ANY(arr)` over an
   array holding a NULL was a ClassCastException (XX000)."
  {'=    fns/sql-eq?
   'not= fns/sql-ne?
   '<    fns/sql-lt?
   '<=   fns/sql-le?
   '>    fns/sql-gt?
   '>=   fns/sql-ge?})

(def ^:private quantified-literal-ops
  "The per-element predicate a LITERAL `<op> ANY/ALL(…)` expands to, as a
   symbol a datalog clause can name. They are the SQL comparisons, not
   `clojure.core`'s: `=` is type-sensitive for numbers, so `v = ANY(…)`
   over a numeric column missed `1.5` against `1.5M`."
  {'=    'datahike.pg.query-fns/sql-eq?
   'not= 'datahike.pg.query-fns/sql-ne?
   '<    'datahike.pg.query-fns/sql-lt?
   '<=   'datahike.pg.query-fns/sql-le?
   '>    'datahike.pg.query-fns/sql-gt?
   '>=   'datahike.pg.query-fns/sql-ge?})

(defn quantified-rhs
  "`[kind arr-expr]` when `r` is `ANY(x)` or `ALL(x)`, else nil."
  [r]
  (when (instance? Function r)
    (let [^Function f r
          kind (str/lower-case (.getName f))]
      (when (#{"any" "all"} kind)
        [kind (some-> (.getParameters f) (.get 0))]))))

(defn- quantified-array-reader
  "How to read the ARRAY operand of a quantified comparison. An
   int2vector -- `pg_index.indkey`, `pg_proc.proargtypes` -- is written
   SPACE-separated, so the braces reader sees a scalar and the
   comparison matches nothing; that is how pgjdbc and Metabase ask which
   columns an index covers. A COLUMN may hand one over, and so may an
   expression whose declared type says so. An untyped LITERAL may not:
   `12 = ANY('12')` stays the malformed-array error PostgreSQL gives."
  [ctx arr-expr]
  (if (or (instance? Column arr-expr)
          (= types/oid-int2vector
             (try (source-oid ctx arr-expr) (catch Throwable _ nil))))
    int2vector->array
    coerce-pg-array))

(defn quantified-result-var
  "`left <op> ANY/ALL(arr)` as ONE variable, bound by the Kleene runtime.

   THE implementation: the WHERE path and the value path (a projection, a
   CASE test) both call this, for every comparison operator. They used to
   have three runtimes between them -- two copies of the `=`/`<>` value
   form and a two-valued WHERE form built on `clojure.core` -- which
   disagreed with PostgreSQL and with each other: `v > ANY(arr)` in value
   position was 42883 (only `=` and `<>` were recognised), the same
   comparison in WHERE threw on a NULL element, and `<> ANY(i.indkey)`
   did not read an int2vector although `= ANY(i.indkey)` did."
  [ctx op left arr-expr kind]
  (let [cmp (or (get quantified-cmp-fns op)
                (throw (ex-info "unsupported quantified comparison"
                                {:error :feature-not-supported :op op})))
        col-val (translate-expr ctx left)
        arr-val (translate-expr ctx arr-expr)
        col-val (if (seq? col-val) (ctx/materialize-arg! ctx col-val) col-val)
        arr-val (if (seq? arr-val) (ctx/materialize-arg! ctx arr-val) arr-val)
        fn-param (symbol (str "?pg-q" kind (swap! (:var-counter ctx) inc)))
        base-read (quantified-array-reader ctx arr-expr)
        ;; A non-NULL operand that is not array-shaped is `array_in`
        ;; failing, which PostgreSQL raises as 22P02 -- `12 = ANY('12')`
        ;; is an error there. We answered NULL, silently.
        read-arr (fn [a]
                   (when-not (fns/sql-null? a)
                     (or (base-read a)
                         (throw (errors/pg-error
                                 :invalid-text-representation
                                 {:message (str "malformed array literal: "
                                                (pr-str (str a)))
                                  :detail (str "Array value must start with \"{\" "
                                               "or dimension information.")})))))
        op-fn (any-all-op-fn kind cmp read-arr)
        result-var (ctx/fresh-var! ctx)]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj op-fn)
    (swap! (:where-clauses ctx) conj
           [(list fn-param col-val arr-val) result-var])
    result-var))

(defn empty-aggregate-row
  "SQL requires an aggregate over an EMPTY relation to still produce ONE
   row -- COUNT is 0, everything else NULL -- but only when there is no
   GROUP BY, i.e. every `:find` element is an aggregate form. With a
   grouping column in `:find`, an empty result means zero matching groups
   and PostgreSQL returns zero rows.

   Datalog returns no rows at all either way, so the row has to be
   synthesised. Returns `[row]` when the rule applies, else nil.

   Shared deliberately: exec-select applies this to the top-level result,
   and every SCALAR SUBQUERY evaluator needs the identical rule --
   `SELECT (SELECT count(*) FROM t WHERE false)` is 0, not NULL -- but each
   of them ran `d/q` directly and answered NULL."
  ([query] (empty-aggregate-row query nil))
  ([query in-args]
   (let [find-elems (:find query)
         agg? (fn [elem] (and (seq? elem) (symbol? (first elem))))
        ;; A CONSTANT in the select list is not a grouping column, so it
        ;; does not make the result a grouped one: `SELECT 'x',
        ;; count(*) FROM t WHERE false` is ONE row in PostgreSQL, `x|0`.
        ;; Requiring every find element to be an aggregate form meant
        ;; any literal beside the aggregate -- a label, a 1, an aliased
        ;; string -- collapsed the answer to ZERO rows.
        ;;
        ;; A constant does not reach `:find` as a literal: the
        ;; translator binds it to a var with `[(identity "x") ?v1]`, so
        ;; the test has to read the WHERE clauses. A var bound from a
        ;; data pattern has no such clause, which is exactly the
        ;; grouping column that must still produce zero rows.
        ;; The query's `:in` parameters, which is where a literal
        ;; rewritten to `$N` ends up -- `SELECT 1, count(*)` binds `?p1`
        ;; from in-args, not from a WHERE clause.
         param-bindings (zipmap (remove #(= '$ %) (:in query)) (or in-args []))
         const-bindings
        ;; Resolve to a fixpoint: a constant clause may use a var an
        ;; earlier one bound. Only clauses whose arguments are all
        ;; literals or already-known constants are evaluated, and the
        ;; function must itself come from `:in` (where the translator
        ;; puts the emitted pure functions) or be `identity`/`ground`.
         (loop [known param-bindings, n 0]
           (let [known'
                 (reduce
                  (fn [acc clause]
                    (if (and (vector? clause) (= 2 (count clause))
                             (seq? (first clause)) (symbol? (second clause))
                             (not (contains? acc (second clause))))
                      (let [[f & args] (first clause)
                            resolved (map (fn [a]
                                            (cond (contains? acc a) [:ok (get acc a)]
                                                  (symbol? a) [:unknown nil]
                                                  :else [:ok a]))
                                          args)
                            fv (cond (contains? #{'identity 'ground} f) identity
                                     (contains? acc f) (get acc f)
                                     :else nil)]
                        (if (and (ifn? fv) (every? #(= :ok (first %)) resolved))
                          (if-let [v (try [(apply fv (map second resolved))]
                                          (catch Throwable _ nil))]
                            (assoc acc (second clause) (first v))
                            acc)
                          acc))
                      acc))
                  known
                  (:where query))]
             (if (or (= known known') (> n 8)) known' (recur known' (inc n)))))
         resolvable? (fn [elem]
                       (or (agg? elem)
                           (and (symbol? elem) (contains? const-bindings elem))
                           (not (symbol? elem))))]
     (when (and (seq find-elems)
                (some agg? find-elems)
                (every? resolvable? find-elems))
       [(mapv (fn [elem]
                (cond
                  (not (agg? elem))
                  (if (symbol? elem) (get const-bindings elem) elem)

                  :else
                  (let [agg-name (name (first elem))]
                    (if (contains? #{"count" "count-distinct"
                                     "filter-count" "filter-count-distinct"}
                                   agg-name)
                      0
                      nil))))
              find-elems)]))))

(defn- nested-selects-in
  "Immediate SELECT nodes reachable from `node`; SELECT bodies stay opaque so
   every child can be analyzed under its own SQL name-resolution scope."
  [node]
  (let [seen (java.util.IdentityHashMap.)]
    (letfn [(walk [n]
              (cond
                (nil? n) []
                (.containsKey seen n) []
                (instance? Select n) [n]
                (or (string? n) (number? n) (boolean? n) (keyword? n)) []
                :else
                (do
                  (.put seen n true)
                  (cond
                    (instance? java.lang.Iterable n) (mapcat walk n)
                    (.isArray (class n))
                    (when-not (.isPrimitive (.getComponentType (class n)))
                      (mapcat walk n))
                    (.startsWith (.getName (class n)) "net.sf.jsqlparser.")
                    (mapcat (fn [^java.lang.reflect.Method m]
                              (let [mn (.getName m)]
                                (if (and (zero? (count (.getParameterTypes m)))
                                         (or (.startsWith mn "get") (.startsWith mn "is"))
                                         (not= mn "getClass")
                                         (not= mn "getASTNode")
                                         (not= mn "getParent")
                                         (not= mn "getDataType"))
                                  (try (walk (.invoke m n (object-array 0)))
                                       (catch Throwable _ []))
                                  [])))
                            (.getMethods (class n)))
                    :else []))))]
      (vec (walk node)))))

(defn contains-subquery?
  "True when an expression contains a SELECT node at any nesting depth."
  [node]
  (boolean (seq (nested-selects-in node))))

(defn- local-item-alias [^FromItem item]
  (or (try (some-> item .getAlias .getName unquote-ident str/lower-case)
           (catch Throwable _ nil))
      (when (instance? Table item)
        (some-> ^Table item .getName unquote-ident str/lower-case))))

(defn plain-select-scope-nodes
  "The expressions of one SELECT level -- items, WHERE, HAVING, QUALIFY,
   GROUP BY, ORDER BY and join conditions. `params/ast-columns` treats a
   SELECT as a scope boundary, so walking a level means walking these."
  [^PlainSelect ps]
  (let [joins (or (.getJoins ps) [])
        group-exprs (try
                      (some-> ps .getGroupBy .getGroupByExpressionList seq)
                      (catch Throwable _ nil))]
    (concat
     (map #(.getExpression ^SelectItem %) (or (.getSelectItems ps) []))
     [(.getWhere ps) (.getHaving ps)
      (try (.getQualify ps) (catch Throwable _ nil))]
     group-exprs
     (map #(.getExpression ^OrderByElement %) (or (.getOrderByElements ps) []))
     (mapcat #(or (.getOnExpressions ^Join %) []) joins))))

(defn- qualify-view-relations! [db ^Select root]
  (letfn [(walk-scope [^Select select inherited]
            (let [withs (.getWithItemsList select)
                  cte-name (fn [^WithItem item] (some-> item .getAlias .getName unquote-ident))
                  ctes (into inherited (keep cte-name) withs)
                  recursive? (some (fn [^WithItem item] (.isRecursive item)) withs)]
              (reduce (fn [visible ^WithItem item]
                        (let [body (.getParenthesedStatement item)]
                          (when (instance? Select body)
                            (walk-scope body (if recursive? ctes visible))))
                        (conj visible (cte-name item)))
                      inherited withs)
              (cond
                (instance? ParenthesedSelect select)
                (walk-scope (.getSelect ^ParenthesedSelect select) ctes)

                (instance? SetOperationList select)
                (doseq [branch (.getSelects ^SetOperationList select)]
                  (walk-scope branch ctes))

                (instance? PlainSelect select)
                (let [^PlainSelect plain select]
                  (walk-from (.getFromItem plain) ctes)
                  (doseq [^Join join (.getJoins plain)]
                    (walk-from (.getRightItem join) ctes))
                  (doseq [child (mapcat nested-selects-in (plain-select-scope-nodes plain))]
                    (walk-scope child ctes))))))

          (walk-from [item ctes]
            (cond
              (instance? Table item)
              (let [^Table table item
                    name (params/unquote-ident (.getName table))]
                (when (and (str/blank? (.getSchemaName table))
                           (not (contains? ctes name))
                           (pgs/table-oid db name))
                  (.setSchemaName table "public")))

              (instance? Select item)
              (walk-scope item ctes)

              (instance? ParenthesedFromItem item)
              (let [^ParenthesedFromItem from item]
                (walk-from (.getFromItem from) ctes)
                (doseq [^Join join (.getJoins from)]
                  (walk-from (.getRightItem join) ctes)))

              :else
              (doseq [child (nested-selects-in item)]
                (walk-scope child ctes))))]
    (walk-scope root #{})
    root))

(defn- render-view-definition [db definition search-path]
  (let [sql (str/trim definition)
        sql (if (some #{"public"} search-path)
              sql
              (str (qualify-view-relations! db (CCJSqlParserUtil/parse sql))))]
    (if (str/ends-with? sql ";") sql (str sql ";"))))

(defn- row-scope-owner
  "The visible row-scope alias (row-eval) that has a column `cname`."
  [cname visible]
  (some (fn [alias]
          (when (and (contains? visible alias)
                     (contains? (get params/*from-bindings* alias) cname))
            alias))
        params/*row-scope-aliases*))

(defn- local-item-has-column?
  "Whether a FROM item can own a column. Known scalar SRF shapes are
   resolved from syntax; unshaped relations conservatively claim the name."
  [item cname]
  (cond
    (nil? item) false
    (instance? Table item)
    (let [db params/*parse-db*
          tname (unquote-ident (.getName ^Table item))]
      (or (nil? db)
          (contains? (:schema db) (keyword tname cname))))

    (instance? net.sf.jsqlparser.statement.select.TableFunction item)
    (let [tf ^net.sf.jsqlparser.statement.select.TableFunction item
          f (.getFunction tf)
          fname (resolution-name (.getName f))
          known-single? (or (= "generate_series" fname)
                            (and (= "unnest" fname)
                                 (= 1 (count (.getParameters f)))))
          alias (.getAlias tf)
          alias-cols (when alias
                       (mapv (fn [^net.sf.jsqlparser.expression.Alias$AliasColumn c]
                               (str/lower-case (unquote-ident (.-name c))))
                             (.getAliasColumns alias)))]
      (if known-single?
        (let [names (cond-> [(or (local-item-alias item) fname)]
                      (= "ORDINALITY" (some-> (.getWithClause tf) str))
                      (conj "ordinality"))
              names (into (vec alias-cols) (drop (count alias-cols) names))]
          (contains? (set names) cname))
        true))
    :else true))

(defn ctx-level
  "The query level `ctx` is translating: one item per relation in scope,
   with the columns it exposes -- what an unqualified name in a NESTED
   SELECT is resolved against (params/level-owners). A relation whose columns we
   cannot read is marked :columns-unknown? so a name it might own is
   never taken for an outer reference."
  [ctx]
  (let [;; One item per FROM OCCURRENCE: `table-aliases` registers both
        ;; `{alias -> relation}` and `{relation -> relation}` for a single
        ;; item, so counting its entries calls an aliased relation
        ;; ambiguous with itself.
        occurrences (:relation-aliases (meta (:table-aliases ctx)))
        aliases (cond-> (or (:table-aliases ctx) {})
                  (and (:default-table ctx)
                       (not (contains? (or (:table-aliases ctx) {}) (:default-table ctx))))
                  (assoc (:default-table ctx) (:default-table ctx)))]
    {:items (vec (for [[alias relation] (if (seq occurrences)
                                          (map (fn [a] [a (get aliases a a)]) occurrences)
                                          aliases)]
                   (let [cols (when (:schema ctx)
                                (try (not-empty
                                      (into #{} (map :name)
                                            (pgs/column-info (:schema ctx) relation (:db ctx))))
                                     (catch Throwable _ nil)))]
                     {:alias alias
                      :relation relation
                      :columns (or cols #{})
                      :columns-unknown? (nil? cols)})))}))

(defn correlated-subquery-refs
  "Return the outer-column references in `inner`, respecting every
   SELECT's FROM/JOIN alias scope, including derived and set-op
   branches. `outer-level` (expr/ctx-level's shape) lets an
   UNQUALIFIED name be attributed to the enclosing query when no
   relation of the inner SELECT has it; without it only qualified
   references are found."
  ([inner outer-aliases] (correlated-subquery-refs inner outer-aliases nil))
  ([inner outer-aliases outer-level]
   (letfn [(refs [node visible-outers]
             (cond
               (instance? ParenthesedSelect node)
               (refs (.getSelect ^ParenthesedSelect node) visible-outers)

               (instance? SetOperationList node)
               (into #{} (mapcat #(refs % visible-outers))
                     (.getSelects ^SetOperationList node))

               (instance? PlainSelect node)
               (let [^PlainSelect ps node
                     joins (or (.getJoins ps) [])
                     with-items (or (try (.getWithItemsList ps)
                                         (catch Throwable _ nil))
                                    [])
                     local-items (cons (.getFromItem ps)
                                       (map #(.getRightItem ^Join %) joins))
                     locals (into #{} (keep local-item-alias) local-items)
                     visible (set/difference visible-outers locals)
                     scope-nodes (plain-select-scope-nodes ps)
                     from-function-refs
                     (mapcat (fn [item]
                               (when (instance? net.sf.jsqlparser.statement.select.TableFunction item)
                                 (refs (.getFunction ^net.sf.jsqlparser.statement.select.TableFunction item)
                                       visible)))
                             local-items)
                     own-refs (into #{}
                                    (keep (fn [^Column col]
                                            (let [alias (some-> col .getTable .getName
                                                                unquote-ident str/lower-case)
                                                  cname (-> col .getColumnName
                                                            unquote-ident str/lower-case)]
                                              (cond
                                                (contains? visible alias) [alias cname]
                                               ;; An unqualified name belongs to an
                                               ;; ENCLOSING level when no relation of
                                               ;; this SELECT has it -- a row scope's
                                               ;; column (`(SELECT v)`), or the outer
                                               ;; query's (`(SELECT count(*) FROM y
                                               ;; WHERE b IS NULL)`, where b is the
                                               ;; outer relation's).
                                                (nil? alias)
                                                (when-not (some #(local-item-has-column? % cname)
                                                                local-items)
                                                  (when-let [owner
                                                             (or (row-scope-owner cname visible)
                                                                 ;; Only the level this SELECT is
                                                                 ;; nested in: a deeper one is
                                                                 ;; attributed when IT is
                                                                 ;; translated. An item whose
                                                                 ;; columns we cannot read claims
                                                                 ;; nothing, and two items of one
                                                                 ;; level claiming it is 42702.
                                                                 (let [owners (remove :columns-unknown?
                                                                                      (params/level-owners
                                                                                       outer-level cname))]
                                                                   (when (next (distinct (map :relation owners)))
                                                                     (params/ambiguous-column! cname))
                                                                   (:alias (first owners))))]
                                                    (when (contains? visible owner)
                                                      [owner cname])))))))
                                    (mapcat params/ast-columns scope-nodes))
                     children (concat (mapcat nested-selects-in scope-nodes)
                                      (mapcat nested-selects-in local-items))
                    ;; WITH definitions are attached to the SELECT but are
                    ;; outside the ordinary projection/FROM scope nodes.
                    ;; They can themselves correlate to an outer query (the
                    ;; asyncpg domain-type probe does so from a recursive CTE).
                     with-refs
                     (mapcat (fn [^WithItem wi]
                               (when-let [body (try (.getParenthesedStatement wi)
                                                    (catch Throwable _ nil))]
                                 (refs body visible-outers)))
                             with-items)]
                 (into own-refs (concat from-function-refs with-refs
                                        (mapcat #(refs % visible) children))))

              ;; Expression roots (notably CASE) are not SELECT scopes, but
              ;; can both refer directly to an outer column and contain scalar
              ;; SELECTs. `ast-columns` leaves SELECT bodies opaque, so direct
              ;; CASE references are collected here without leaking through an
              ;; inner alias scope; each immediate SELECT child is then handled
              ;; by `refs` under its own FROM shadowing rules.
               :else
               (let [own-refs (into #{}
                                    (keep (fn [^Column col]
                                            (let [alias (some-> col .getTable .getName
                                                                unquote-ident str/lower-case)]
                                              (when (contains? visible-outers alias)
                                                [alias (-> col .getColumnName
                                                           unquote-ident str/lower-case)]))))
                                    (params/ast-columns node))]
                 (into own-refs (mapcat #(refs % visible-outers))
                      ;; Values is itself a Select in JSqlParser. Its columns
                      ;; are handled above; recursing into the node returned by
                      ;; nested-selects-in would revisit the identical object
                      ;; forever. Other expression roots only retain proper
                      ;; child SELECTs here.
                       (remove #(identical? node %) (nested-selects-in node))))))]
     (when (seq outer-aliases)
       (not-empty (refs inner (set outer-aliases)))))))

(defn- nested-subquery-body?
  "True when a SELECT body contains another SELECT below its own scope."
  [inner]
  (cond
    (instance? ParenthesedSelect inner)
    (nested-subquery-body? (.getSelect ^ParenthesedSelect inner))

    (instance? PlainSelect inner)
    (let [^PlainSelect ps inner
          joins (or (.getJoins ps) [])
          nodes (concat (plain-select-scope-nodes ps)
                        [(.getFromItem ps)]
                        (map #(.getRightItem ^Join %) joins))]
      (boolean (seq (mapcat nested-selects-in nodes))))

    :else false))

(defn eval-correlated-scalar
  "Evaluate one SQL fragment for a correlated subquery against `query-db`
   with `*from-bindings*` already bound by the caller. `subquery?` true ->
   `sql` is a full SELECT (run as-is); false -> `sql` is a bare
   scalar/predicate expression, wrapped as `SELECT (<sql>)`.

   Returns the first cell, or `:__null__` -- NEVER nil. A Datalog function
   binding that yields nil FILTERS THE ROW, so a per-row evaluator that
   returned nil for an empty subquery would silently delete outer rows
   instead of giving them SQL NULL.

   One implementation for both callers: the deferred SELECT-list evaluator
   and the per-row WHERE-position binding below."
  [parse-fn sql subquery? inner-schema query-db]
  (let [run-sql (if subquery? sql (str "SELECT (" sql ")"))]
    ;; The ambient namespaces, not `{}`. A CTE is materialised under a
    ;; SYNTHETIC namespace and reached through this mapping, and
    ;; PostgreSQL scopes a CTE to its own level and every level inside
    ;; it (scanNameSpaceForCTE walks outward). Dropping the mapping here
    ;; cut that chain at the second nesting: one level deep
    ;; `(SELECT id FROM y)` resolved, two deep it was `relation "y"
    ;; does not exist`.
    (strict-scalar-subquery parse-fn run-sql inner-schema query-db
                            ctx/*relation-namespaces*)))

(defn- wall-side-against-timestamptz
  "Which operand of a comparison is a wall clock (timestamp, date) set
   against a timestamptz -- PostgreSQL casts that one to timestamptz,
   placing it in the session zone -- or nil."
  [ctx left right]
  (let [lo (source-oid ctx left) ro (source-oid ctx right)
        wall #{types/oid-timestamp types/oid-date}]
    (cond (and (= types/oid-timestamptz lo) (contains? wall ro)) :right
          (and (= types/oid-timestamptz ro) (contains? wall lo)) :left)))

(defn- translate-value-comparison-operands
  "Translate comparison operands in value position after applying the
   same unknown-literal typinput resolution as the WHERE lowering path."
  [ctx left right]
  (let [side (wall-side-against-timestamptz ctx left right)
        zone (or types/*time-zone* java.time.ZoneOffset/UTC)
        [l r] (mapv (fn [operand]
                      (if (instance? net.sf.jsqlparser.expression.Expression operand)
                        (translate-expr ctx operand)
                        operand))
                    (coerce-comparison-operands ctx left right))]
    [(if (= :left side) (list 'datahike.pg.query-fns/sql-wall->tstz zone l) l)
     (if (= :right side) (list 'datahike.pg.query-fns/sql-wall->tstz zone r) r)]))

(declare quantified-subquery->in)

(defn translate-predicate-expr
  "Translate a SQL predicate expression into a Clojure boolean form
   suitable for use inside a cond binding. Unlike translate-predicate which
   returns Datalog where clauses, this returns a single form."
  [ctx expr]
  (cond
    (quantified-subquery->in expr)
    (translate-predicate-expr ctx (quantified-subquery->in expr))

    ;; Kleene AND/OR, not Clojure's. `true AND NULL` is NULL, and NULL is
    ;; carried as the `:__null__` sentinel -- which Clojure's `and` sees
    ;; as truthy, so `(and X :__null__)` answered the sentinel where a
    ;; FALSE operand should have made it false, and `(or false :__null__)`
    ;; answered the sentinel where it should be NULL.
    (instance? AndExpression expr)
    (let [^AndExpression e expr]
      (list 'datahike.pg.query-fns/sql-and3
            (translate-predicate-expr ctx (.getLeftExpression e))
            (translate-predicate-expr ctx (.getRightExpression e))))

    (instance? OrExpression expr)
    (let [^OrExpression e expr]
      (list 'datahike.pg.query-fns/sql-or3
            (translate-predicate-expr ctx (.getLeftExpression e))
            (translate-predicate-expr ctx (.getRightExpression e))))

    (row-comparison-expression? expr)
    (translate-row-comparison ctx expr)

    (instance? Matches expr)
    (let [^Matches e expr
          l (translate-expr ctx (.getLeftExpression e))
          r (translate-expr ctx (.getRightExpression e))]
      (list 'datahike.pg.tsearch/ts-match3 l r))

    ;; `x <op> ANY/ALL(arr)` in VALUE position, for EVERY comparison
    ;; operator. Only `=` and `<>` were recognised here, so `SELECT v >
    ;; ANY(arr)` reached the function table and answered 42883, "function
    ;; any(integer[]) does not exist".
    (and (or (instance? GreaterThan expr)
             (instance? GreaterThanEquals expr)
             (instance? MinorThan expr)
             (instance? MinorThanEquals expr))
         (quantified-rhs (.getRightExpression
                          ^net.sf.jsqlparser.expression.BinaryExpression expr)))
    (let [^net.sf.jsqlparser.expression.BinaryExpression e expr
          op (cond (instance? GreaterThan e) '>
                   (instance? GreaterThanEquals e) '>=
                   (instance? MinorThan e) '<
                   :else '<=)
          [kind arr-expr] (quantified-rhs (.getRightExpression e))]
      (quantified-result-var ctx op (.getLeftExpression e) arr-expr kind))

    ;; Geometric comparison. The operators PostgreSQL HAS compare area
    ;; (box, circle), length (lseg) or point count (path) -- never the
    ;; text. `check-comparison-types!` has already refused the spellings
    ;; it does not have.
    (and (or (instance? EqualsTo expr)
             (instance? NotEqualsTo expr)
             (instance? GreaterThan expr)
             (instance? GreaterThanEquals expr)
             (instance? MinorThan expr)
             (instance? MinorThanEquals expr))
         (let [^net.sf.jsqlparser.expression.BinaryExpression e expr]
           (or (geo-type-of-oid (source-oid ctx (.getLeftExpression e)))
               (geo-type-of-oid (source-oid ctx (.getRightExpression e))))))
    (let [^net.sf.jsqlparser.expression.BinaryExpression e expr
          op (cond
               (instance? EqualsTo e) '=
               (instance? NotEqualsTo e) 'not=
               (instance? GreaterThan e) '>
               (instance? GreaterThanEquals e) '>=
               (instance? MinorThan e) '<
               :else '<=)
          _ (check-comparison-types! ctx op
                                     (.getLeftExpression e)
                                     (.getRightExpression e))
          tname (or (geo-type-of-oid (source-oid ctx (.getLeftExpression e)))
                    (geo-type-of-oid (source-oid ctx (.getRightExpression e))))
          [l r] (translate-value-comparison-operands
                 ctx (.getLeftExpression e) (.getRightExpression e))
          p (symbol (str "?geo-cmp-" (swap! (:var-counter ctx) inc)))]
      (swap! (:in-params ctx) conj p)
      (swap! (:in-args ctx) conj
             (fn [a b]
               (if (or (nil? a) (nil? b) (= :__null__ a) (= :__null__ b))
                 :__null__
                 (geo/compare-values tname op (str a) (str b)))))
      (list p l r))

    (and (or (instance? EqualsTo expr)
             (instance? NotEqualsTo expr)
             (instance? GreaterThan expr)
             (instance? GreaterThanEquals expr)
             (instance? MinorThan expr)
             (instance? MinorThanEquals expr))
         (let [^net.sf.jsqlparser.expression.BinaryExpression e expr]
           (or (= types/oid-vector (source-oid ctx (.getLeftExpression e)))
               (= types/oid-vector (source-oid ctx (.getRightExpression e))))))
    (let [^net.sf.jsqlparser.expression.BinaryExpression e expr
          op (cond
               (instance? EqualsTo e) '=
               (instance? NotEqualsTo e) 'not=
               (instance? GreaterThan e) '>
               (instance? GreaterThanEquals e) '>=
               (instance? MinorThan e) '<
               :else '<=)
          _ (check-comparison-types! ctx op
                                     (.getLeftExpression e)
                                     (.getRightExpression e))
          [l r] (translate-value-comparison-operands
                 ctx (.getLeftExpression e) (.getRightExpression e))
          cmp (cond
                (instance? EqualsTo e) zero?
                (instance? NotEqualsTo e) (complement zero?)
                (instance? GreaterThan e) pos?
                (instance? GreaterThanEquals e) #(not (neg? %))
                (instance? MinorThan e) neg?
                :else #(not (pos? %)))
          p (symbol (str "?vector-value-cmp-" (swap! (:var-counter ctx) inc)))]
      (swap! (:in-params ctx) conj p)
      (swap! (:in-args ctx) conj
             (fn [a b]
               (if (or (nil? a) (nil? b)
                       (= :__null__ a) (= :__null__ b))
                 :__null__
                 (cmp (pg-vector/compare-values a b)))))
      (list p l r))

    ;; Enum ordering is declaration order, not the labels' text order:
    ;; `'happy'::mood > 'sad'` with ('sad','ok','happy') is TRUE. The WHERE
    ;; lowering (translate-comparison) ranks enums; value position -- a
    ;; projection, a CHECK -- compared the label strings.
    (and (or (instance? GreaterThan expr) (instance? GreaterThanEquals expr)
             (instance? MinorThan expr) (instance? MinorThanEquals expr))
         (let [^net.sf.jsqlparser.expression.BinaryExpression e expr]
           (enum-spec-for-exprs ctx [(.getLeftExpression e) (.getRightExpression e)])))
    (let [^net.sf.jsqlparser.expression.BinaryExpression e expr
          spec (enum-spec-for-exprs ctx [(.getLeftExpression e) (.getRightExpression e)])
          _ (check-enum-labels! spec [(.getLeftExpression e) (.getRightExpression e)])
          rank (zipmap (:values spec) (range))
          cmp (cond (instance? GreaterThan e) > (instance? GreaterThanEquals e) >=
                    (instance? MinorThan e) < :else <=)
          p (symbol (str "?enum-value-cmp-" (swap! (:var-counter ctx) inc)))
          ;; An operand outside the enum's labels is invalid input for it.
          rank-of (fn [v]
                    (or (get rank (str v))
                        (throw (errors/pg-error :invalid-text-representation
                                                {:type (:name spec) :value (str v) :enum? true}))))]
      (check-comparison-types! ctx '< (.getLeftExpression e) (.getRightExpression e))
      (swap! (:in-params ctx) conj p)
      (swap! (:in-args ctx) conj
             (fn [a b]
               (if (or (fns/sql-null? a) (fns/sql-null? b))
                 :__null__
                 (cmp (rank-of a) (rank-of b)))))
      (apply list p (translate-value-comparison-operands
                     ctx (.getLeftExpression e) (.getRightExpression e))))

    ;; The NaN-aware comparisons, as in translate-comparison: PostgreSQL
    ;; sorts NaN above everything, and IEEE-754 answers false for every
    ;; comparison involving one.
    (instance? GreaterThan expr)
    (let [^GreaterThan e expr
          l (.getLeftExpression e)
          r (.getRightExpression e)
          _ (check-comparison-types! ctx '> l r)]
      (apply list 'datahike.pg.query-fns/sql-gt3? (translate-value-comparison-operands ctx l r)))

    (instance? GreaterThanEquals expr)
    (let [^GreaterThanEquals e expr
          l (.getLeftExpression e)
          r (.getRightExpression e)
          _ (check-comparison-types! ctx '>= l r)]
      (apply list 'datahike.pg.query-fns/sql-ge3? (translate-value-comparison-operands ctx l r)))

    (instance? MinorThan expr)
    (let [^MinorThan e expr
          l (.getLeftExpression e)
          r (.getRightExpression e)
          _ (check-comparison-types! ctx '< l r)]
      (apply list 'datahike.pg.query-fns/sql-lt3? (translate-value-comparison-operands ctx l r)))

    (instance? MinorThanEquals expr)
    (let [^MinorThanEquals e expr
          l (.getLeftExpression e)
          r (.getRightExpression e)
          _ (check-comparison-types! ctx '<= l r)]
      (apply list 'datahike.pg.query-fns/sql-le3? (translate-value-comparison-operands ctx l r)))

    (instance? EqualsTo expr)
    (let [^EqualsTo e expr
          right (.getRightExpression e)
          _ (check-comparison-types! ctx '= (.getLeftExpression e) right)
          any-arr? (and (instance? Function right)
                        (#{"any" "all"}
                         (str/lower-case (.getName ^Function right))))]
      (if any-arr?
        ;; `col = ANY(arr)` / `= ALL(arr)` in VALUE position -- a
        ;; projection, a CASE test -- through the one quantified runtime.
        (let [[kind arr-expr] (quantified-rhs right)]
          (quantified-result-var ctx '= (.getLeftExpression e) arr-expr kind))
        ;; jsonb `=` in VALUE position (a projection, a CASE test) has
        ;; the same scale-insensitivity as in WHERE, and the same
        ;; reason not to be `=` on the canonical text.
        (let [l (.getLeftExpression e)]
          (apply list
                 (if (or (jsonb-column? ctx l) (jsonb-column? ctx right))
                   'datahike.pg.query-fns/jsonb-eq?
                   'datahike.pg.query-fns/sql-eq3?)
                 (translate-value-comparison-operands ctx l right)))))

    (instance? NotEqualsTo expr)
    ;; `not=` compared the `:__null__` sentinel structurally, so
    ;; `SELECT a <> 10` answered TRUE for a NULL a. It is UNKNOWN.
    (let [^NotEqualsTo e expr
          l (.getLeftExpression e)
          r (.getRightExpression e)
          _ (check-comparison-types! ctx 'not= l r)
          ;; `x <> ANY(arr)` / `x <> ALL(arr)` were not recognised at all --
          ;; only the `=` forms were -- so they reached the function table as
          ;; a call to a function named "all" and raised "function all does
          ;; not exist". `<> ALL` in particular is the array spelling of
          ;; NOT IN, so this is a common idiom.
          any-arr? (and (instance? Function r)
                        (#{"any" "all"} (str/lower-case (.getName ^Function r))))]
      (if any-arr?
        (let [[kind arr-expr] (quantified-rhs r)]
          (quantified-result-var ctx 'not= l arr-expr kind))
        (apply list
               (if (or (jsonb-column? ctx l) (jsonb-column? ctx r))
                 'datahike.pg.query-fns/jsonb-ne?
                 'datahike.pg.query-fns/sql-ne3?)
               (translate-value-comparison-operands ctx l r))))

    (instance? IsNullExpression expr)
    ;; SQL NULL is carried as the `:__null__` sentinel, not nil — a
    ;; datalog function binding that yields nil filters the row, so
    ;; every NULL-producing fn returns the sentinel. `nil?` therefore
    ;; answered false for a value that IS NULL: `SELECT p->'missing' IS
    ;; NULL` said false where PostgreSQL says true.
    (let [^IsNullExpression e expr
          v (translate-expr ctx (.getLeftExpression e))]
      (if (.isNot e)
        (list 'datahike.pg.query-fns/sql-not-null? v)
        (list 'datahike.pg.query-fns/sql-null? v)))

    (instance? NotExpression expr)
    (let [^NotExpression e expr
          inner (translate-predicate-expr ctx (.getExpression e))]
      ;; Kleene NOT: `NOT NULL` is NULL, not TRUE. Clojure's `not` sees
      ;; the `:__null__` sentinel as truthy and answered false.
      ;;
      ;; Datahike also parses `(not <seq>)` inside a function-binding
      ;; clause as negation-as-failure, so `[(not (= ?a 1)) ?v]` doesn't
      ;; bind ?v -- it just filters. `sql-not3` is an ordinary function
      ;; call and so has neither problem, but nested seq args still have
      ;; to be materialised.
      (list 'datahike.pg.query-fns/sql-not3
            (if (seq? inner) (ctx/materialize-arg! ctx inner) inner)))

    ;; col [NOT] IN (literal-list-or-subquery) used inside CASE WHEN /
    ;; nested AND-OR. Lower to a single contains?/or-join form rather
    ;; than the WHERE-clause vector form translate-predicate emits.
    (instance? InExpression expr)
    (let [^InExpression e expr
          not-in? (.isNot e)
          left-ast (.getLeftExpression e)
          left-asts (in-left-asts left-ast)
          row-in? (> (count left-asts) 1)
          left-oids (mapv #(operand-type-oid ctx %) left-asts)
          left-values (mapv #(translate-expr ctx %) left-asts)
          col (first left-values)
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          right (.getRightExpression e)
          inner (when (instance? ParenthesedSelect right)
                  (.getSelect ^ParenthesedSelect right))
          corr-refs (when inner
                      (correlated-subquery-refs inner (outer-alias-set ctx) (ctx-level ctx)))
          _ (when inner
              (analyze-in-subquery! ctx left-asts inner corr-refs))
          subquery-values-var (when (and inner (not row-in?) (not (seq corr-refs)))
                                (uncorrelated-in-values-var! ctx inner))
          subquery-rows-var (when (and inner row-in? (not (seq corr-refs)))
                              (uncorrelated-in-rows-var! ctx inner left-oids))
          _ (when (and row-in? (not inner))
              (throw (errors/pg-error
                      :feature-not-supported
                      {:message "row-valued IN with a literal row list is not implemented"})))
          vals (cond
                 (instance? ParenthesedExpressionList right)
                 (mapv (fn [v]
                         (check-comparison-types! ctx '= left-ast v)
                         (translate-expr ctx v))
                       ^ParenthesedExpressionList right)
                 (instance? ExpressionList right)
                 (mapv (fn [v]
                         (check-comparison-types! ctx '= left-ast v)
                         (translate-expr ctx v))
                       ^ExpressionList right)
                 ;; Uncorrelated subqueries are safe to execute once while
                 ;; translating. Correlated ones become a per-row binding;
                 ;; a failed translation must never masquerade as an empty RHS.
                 (instance? ParenthesedSelect right)
                 nil
                 :else
                 (throw (ex-info "IN form unsupported in predicate-expr context"
                                 {:error :feature-not-supported
                                  :feature (str "IN expression form: " (.getName ^Class (type right)))
                                  :expr (str right)})))
          non-null-vals (filterv some? vals)
          static-null? (not= (count vals) (count non-null-vals))
          has-param? (some symbol? non-null-vals)
          set-form (cond
                     subquery-values-var subquery-values-var
                     has-param?
                     ;; Parameter-laden lists — runtime set construction
                     ;; via in-param fn so each Bind sees the current
                     ;; values. (Same trick we use for IN in WHERE.)
                     (let [fn-param (symbol (str "?in-set" (swap! (:var-counter ctx) inc)))
                           build (fn [& xs]
                                   (cond-> (set xs)
                                     static-null? (conj :__null__)))]
                       (swap! (:in-params ctx) conj fn-param)
                       (swap! (:in-args ctx) conj build)
                       (let [out-var (ctx/fresh-var! ctx)]
                         (swap! (:where-clauses ctx) conj
                                [(apply list fn-param non-null-vals) out-var])
                         out-var))
                     ;; Keep a NULL marker in the set. `x IN (1, NULL)`
                     ;; is UNKNOWN rather than FALSE when x is not 1 --
                     ;; x might have equalled the unknown element -- so
                     ;; sql-in3? has to be able to see that one was there.
                     :else
                     (cond-> (set non-null-vals)
                       static-null? (conj :__null__)))
          base (when-not row-in?
                 (list 'datahike.pg.query-fns/sql-in3? set-form col))]
      (if (seq corr-refs)
        (if row-in?
          (correlated-row-in-var! ctx left-values left-oids inner corr-refs not-in?)
          (correlated-in-var! ctx col inner corr-refs not-in?))
        (if row-in?
          (row-in-result-var! ctx subquery-rows-var left-values not-in?)
          (if not-in?
            (list 'datahike.pg.query-fns/sql-not3 (ctx/materialize-arg! ctx base))
            base))))

    ;; col [NOT] LIKE 'pat' inside CASE WHEN. Reuse the LIKE→regex
    ;; compile from translate-predicate (precomputed Pattern literal).
    (instance? LikeExpression expr)
    (let [^LikeExpression e expr
          not-like? (.isNot e)
          case-insensitive? (.isCaseInsensitive e)
          _ (check-pattern-match-operands!
             ctx (str (when not-like? "!") "~~" (when case-insensitive? "*"))
             (.getLeftExpression e) (.getRightExpression e) true)
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          right-expr (.getRightExpression e)
          pattern (translate-expr ctx right-expr)
          ^Character esc (like-escape-char e)
          ;; The pattern is compiled HERE only when it is one: a column,
          ;; a parameter or NULL reaches this as a logic var or the null
          ;; sentinel, and `(str …)` of those compiled to a regex that
          ;; matches their printed form and nothing else. `s LIKE p` over
          ;; a pattern column answered FALSE for every row, and
          ;; `'a' LIKE NULL` answered false where PostgreSQL answers
          ;; NULL. The WHERE path has always deferred these; this one is
          ;; the same expression in value position.
          literal? (or (instance? StringValue right-expr) (string? pattern))
          base (if literal?
                 (list 'datahike.pg.query-fns/sql-like3? col
                       (like-pattern->regex pattern case-insensitive? esc))
                 (let [cache (volatile! [nil nil])
                       matcher (fn [s pat]
                                 (if (or (nil? s) (= :__null__ s)
                                         (nil? pat) (= :__null__ pat))
                                   :__null__
                                   (let [pat-str (str pat)
                                         [last-str last-re] @cache
                                         re (if (= last-str pat-str)
                                              last-re
                                              (let [r (like-pattern->regex
                                                       pat-str case-insensitive? esc)]
                                                (vreset! cache [pat-str r])
                                                r))]
                                     (boolean (re-find re (str s))))))
                       fn-param (symbol (str "?like-val" (swap! (:var-counter ctx) inc)))]
                   (swap! (:in-params ctx) conj fn-param)
                   (swap! (:in-args ctx) conj matcher)
                   (list fn-param col
                         (if (seq? pattern) (ctx/materialize-arg! ctx pattern) pattern))))]
      (if not-like? (list 'datahike.pg.query-fns/sql-not3 base) base))

    ;; col [NOT] BETWEEN lo AND hi inside CASE WHEN.
    (instance? Between expr)
    (let [^Between e expr
          not-between? (.isNot e)
          left-ast (.getLeftExpression e)
          lo-ast (.getBetweenExpressionStart e)
          hi-ast (.getBetweenExpressionEnd e)
          _ (check-comparison-types! ctx '>= left-ast lo-ast)
          _ (check-comparison-types! ctx '<= left-ast hi-ast)
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          lo  (translate-expr ctx lo-ast)
          hi  (translate-expr ctx hi-ast)
          base (list 'datahike.pg.query-fns/sql-between3? col lo hi)]
      (if not-between? (list 'datahike.pg.query-fns/sql-not3 base) base))

    ;; col IS [NOT] {TRUE|FALSE|UNKNOWN} inside CASE WHEN.
    (instance? IsBooleanExpression expr)
    (let [^IsBooleanExpression e expr
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          ;; JSqlParser exposes both isTrue/isNot — combine.
          true? (.isTrue e)
          not? (.isNot e)
          target true?  ;; whether comparing to TRUE
          base (list '= col target)]
      (if not? (list 'not base) base))

    ;; col IS [NOT] UNKNOWN. For a boolean, UNKNOWN is exactly NULL --
    ;; and the test itself is 2-valued, never UNKNOWN.
    (instance? IsUnknownExpression expr)
    (let [^IsUnknownExpression e expr
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)]
      (if (.isNot e)
        (list 'datahike.pg.query-fns/sql-not-null? col)
        (list 'datahike.pg.query-fns/sql-null? col)))

    ;; a IS [NOT] DISTINCT FROM b -- the NULL-aware `<>`, also 2-valued.
    (instance? IsDistinctExpression expr)
    (let [^IsDistinctExpression e expr
          _ (check-comparison-types! ctx '= (.getLeftExpression e) (.getRightExpression e))
          l (translate-expr ctx (.getLeftExpression e))
          l (if (seq? l) (ctx/materialize-arg! ctx l) l)
          r (translate-expr ctx (.getRightExpression e))
          r (if (seq? r) (ctx/materialize-arg! ctx r) r)
          base (list 'datahike.pg.query-fns/sql-distinct? l r)]
      (if (.isNot e) (list 'not base) base))

    ;; col ~ 'pat' / col !~ 'pat' inside CASE WHEN. Same pre-compile
    ;; trick as the WHERE form.
    (instance? RegExpMatchOperator expr)
    (let [^RegExpMatchOperator e expr
          op-type (str (.getOperatorType e))
          _ (check-pattern-match-operands!
             ctx (regex-operator-symbol op-type)
             (.getLeftExpression e) (.getRightExpression e) false)
          negate? (or (= op-type "NOT_MATCH_CASESENSITIVE")
                      (= op-type "NOT_MATCH_CASEINSENSITIVE"))
          ci? (or (= op-type "MATCH_CASEINSENSITIVE")
                  (= op-type "NOT_MATCH_CASEINSENSITIVE"))
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          pattern (translate-expr ctx (.getRightExpression e))
          re-str (let [s (str pattern)] (if ci? (str "(?i)" s) s))
          re-obj (re-pattern re-str)
          base (list 'datahike.pg.query-fns/sql-like3? col re-obj)]
      (if negate? (list 'datahike.pg.query-fns/sql-not3 base) base))

    ;; A bare value/column expression used as a boolean: must be a
    ;; non-predicate type (literal, Column, Function, etc.). Routing
    ;; through translate-expr on a recognised predicate type would
    ;; ping-pong, so guard explicitly.
    :else
    (cond
      ;; Predicate types that translate-predicate-expr should handle —
      ;; if we reach here it's a gap, fail loudly rather than recurse.
      ;; EXISTS over a plain SELECT has a value form (translate-expr).
      (and (instance? ExistsExpression expr)
           (instance? PlainSelect (unwrap-parenthesed-select
                                   (.getRightExpression ^ExistsExpression expr))))
      (translate-expr ctx expr)

      ;; `@>`, `?`, `&&` ... are boolean-valued operators: their value
      ;; is the condition (NULL stays NULL).
      (or (instance? DoubleAnd expr)
          (and (instance? JsonOperator expr)
               (contains? #{"@>" "<@" "?" "?|" "?&" "@?" "@@"}
                          (.getStringExpression ^JsonOperator expr))))
      (translate-expr ctx expr)

      (or (instance? ExistsExpression expr) (instance? JsonOperator expr))
      (throw (ex-info "predicate not supported in inline boolean context"
                      {:error :feature-not-supported
                       :feature (str "predicate of type " (.getName ^Class (type expr))
                                     " in inline boolean context")
                       :expr (str expr)}))
      :else
      (translate-expr ctx expr))))

(defn parse-timestamp-string
  "A timestamp string to `java.util.Date`, via the ported
   `timestamp_in`.

   This was the SECOND datetime parser -- about 130 lines of patterns
   beside the ones in cast.clj, with its own answers for the ISO basic
   spelling, verbose `GMT+05` zones, a numeric date in DateStyle order
   and a date with a trailing offset. Two parsers meant two answers for
   the same text depending on which path a statement took, which is the
   shape of bug the port exists to remove.

   IT STILL RETURNS ITS INPUT ON FAILURE. That is passthrough-on-failure
   -- `did not parse` and `parsed` become the same value -- and it is
   kept only because a handful of callers test `(string? p)` to decide
   what to do next. The cast path no longer consults it at all; those
   callers are the remaining work, recorded in doc/review-backlog.md.
   New code should call `datahike.pg.datetime.in` directly, which
   raises.

   It uses `timestamptz_in`, not `timestamp_in`, and the difference is
   not cosmetic: `java.util.Date` is an INSTANT, so a literal carrying
   a zone must be converted by it. `timestamp_in` would drop the zone
   and the instant would be wrong by the offset --
   `'… 2:22:22 PM GMT+05:00'` is 14:22:22 as a timestamp and
   19:22:22Z as an instant, and the oracle gives both."
  [^String s]
  (try
    (carrier/->date-value (in/timestamptz-in (str/trim s)
                                             (sql-cast/datetime-ctx)))
    (catch clojure.lang.ExceptionInfo _ s)
    (catch Exception _ s)))

(defn- null-preserving
  "Lift a runtime cast to SQL strictness: NULL in, NULL out -- carried as
   the `:__null__` sentinel, never as nil.

   Both halves matter, and each was wrong somewhere in this cond:

   - Returning nil is not \"NULL\": a datalog function binding that yields
     nil FILTERS THE ROW. `SELECT n::int FROM t` silently dropped every
     row whose n was NULL instead of projecting NULL for it.
   - Letting the sentinel reach the cast body is worse. The temporal
     branches only guarded with `(when v …)`, and `:__null__` is truthy,
     so they fell through to their string parser and `d::timestamp`
     emitted the literal text `:__null__` to the client."
  [f]
  (fn [v] (if (or (nil? v) (= :__null__ v)) :__null__ (f v))))

(defn- zone-crossing
  "The conversion a cast between a point in time and a wall clock needs
   under the session zone `zone`, as a fn of the value -- identity for
   every other cast. Applied in UTC too: the zone then changes nothing,
   but the value still has to become the other kind -- a timestamptz
   literal is an OffsetDateTime, which the `time` input cannot read.

   A timestamptz is an instant; a timestamp or date is a wall clock,
   held as an instant whose UTC reading IS that clock. So
   `timestamptz::date` / `::time` / `::timestamp` read the instant's
   wall clock IN THE ZONE, and `timestamp::timestamptz` /
   `date::timestamptz` place the wall clock in the zone. These all ran
   in UTC: under America/New_York, `'2026-06-15 02:00+00'::timestamptz
   ::date` answered 2026-06-15 where PostgreSQL answers 2026-06-14.

   Text is left alone -- it is parsed in the session zone already."
  [src-oid target-oid zone]
  (let [^java.time.ZoneId zone (or zone java.time.ZoneOffset/UTC)
        instant (fn [v]
                  (cond (instance? java.util.Date v) (.toInstant ^java.util.Date v)
                        (instance? java.time.Instant v) v
                        (instance? java.time.OffsetDateTime v) (.toInstant ^java.time.OffsetDateTime v)
                        :else nil))
        wall (fn [v]
               (cond (instance? java.time.LocalDateTime v) v
                     (instance? java.time.LocalDate v) (.atStartOfDay ^java.time.LocalDate v)
                     :else (when-let [i (instant v)]
                             (java.time.LocalDateTime/ofInstant i java.time.ZoneOffset/UTC))))]
    (cond
      (and (= src-oid types/oid-timestamptz)
           (contains? #{types/oid-date types/oid-time types/oid-timestamp} target-oid))
      (fn [v]
        (if-let [i (when-not (types/infinite-datetime v) (instant v))]
          (java.time.LocalDateTime/ofInstant i zone)
          v))

      ;; timestamptz::timetz is the wall clock WITH the zone's offset at
      ;; that instant (timestamptz_timetz). It answered +00.
      (and (= src-oid types/oid-timestamptz) (= target-oid types/oid-timetz))
      (fn [v]
        (if-let [i (when-not (types/infinite-datetime v) (instant v))]
          (.toOffsetTime (.toOffsetDateTime (java.time.ZonedDateTime/ofInstant i zone)))
          v))

      (and (contains? #{types/oid-timestamp types/oid-date} src-oid)
           (= target-oid types/oid-timestamptz))
      (fn [v]
        (if-let [w (when-not (types/infinite-datetime v) (wall v))]
          (.toOffsetDateTime (.atZone ^java.time.LocalDateTime w zone))
          v))

      :else identity)))

(defn- cast-operand [^CastExpression cast]
  (let [inner (.getLeftExpression cast)]
    (if (and (instance? ParenthesedExpressionList inner) (= 1 (count inner)))
      (first inner)
      inner)))

(defn- text-to-datetime-cast? [^CastExpression cast]
  (let [inner (cast-operand cast)]
    (and (#{:date :time :timestamp} (types/cast-category (str (.getColDataType cast))))
         (instance? CastExpression inner)
         (= :text (types/cast-category (str (.getColDataType ^CastExpression inner)))))))

(defn runtime-datetime-cast?
  "A cast from already typed text requires execution-time conversion."
  [node]
  (when (instance? CastExpression node)
    (or (text-to-datetime-cast? node)
        (runtime-datetime-cast? (cast-operand node)))))

(defn translate-cast-expr
  "Translate a CAST expression to a Datalog function binding.
   For constant values, performs the cast at translation time.
   For variable references, adds a runtime cast binding."
  [ctx ^CastExpression cast-expr]
  (let [inner (.getLeftExpression cast-expr)
        col-data-type (.getColDataType cast-expr)
        ;; Use (str col-data-type) not getDataType so `int[]` / `text[]`
        ;; survive — getDataType returns just the base `"int"` and
        ;; exposes the `[]` via getArrayData.
        type-str (when col-data-type
                   (types/normalize-sql-type-name (str col-data-type)))
        _ (when (and (str/ends-with? type-str "[]")
                     (= :vector
                        (types/cast-category
                         (subs type-str 0 (- (count type-str) 2)))))
            (throw (errors/pg-error
                    :feature-not-supported
                    {:message "vector arrays are not supported"})))
        _ (when-not (pgs/sql-type-exists? (:db ctx) type-str)
            (throw (errors/pg-error :undefined-object
                                    {:kind "type" :name type-str})))
        composite-type (when-let [db (:db ctx)]
                         (some #(when (= type-str (:name %)) %)
                               (pgs/composite-types db)))
        inner-raw (translate-expr ctx inner)
        ;; Type classification from centralized registry
        cast-cat (types/cast-category type-str)
        _ (when (= :reg-oid cast-cat) (params/session-dependent!))
        is-int? (= :integer cast-cat)
        is-float? (= :float cast-cat)
        is-numeric? (= :numeric cast-cat)
        is-money? (= :money cast-cat)
        is-text? (= :text cast-cat)
        is-bool? (= :boolean cast-cat)
        is-date? (= :date cast-cat)
        is-time? (= :time cast-cat)
        is-ts? (= :timestamp cast-cat)
        ;; For display/serialization :date and :time still use the
        ;; timestamp runtime path (via parse-timestamp-string) but we
        ;; remember the original cast category so downstream code
        ;; (value->string) can emit the right PG text format.
        any-ts? (or is-ts? is-date? is-time?)
        is-uuid? (= :uuid cast-cat)
        is-interval? (= :interval cast-cat)
        is-interval? (= :interval cast-cat)
        is-bit? (or (= :bit cast-cat) (= :varbit cast-cat))
        is-array? (= :array cast-cat)
        is-vector? (= :vector cast-cat)
        enum-values (when (and (nil? cast-cat)
                               (not (contains? types/pg-name->oid type-str)))
                      (params/registered-enum-values (:db ctx) type-str))
        is-enum? (some? enum-values)
        domain-spec (params/registered-domain-spec (:db ctx) type-str)
        enum-cast (fn [v]
                    (if (or (nil? v) (= :__null__ v))
                      :__null__
                      (let [label (str v)]
                        (if (contains? enum-values label)
                          (params/assert-enum-label-safe! (:db ctx) type-str label)
                          (throw (ex-info "invalid input value for enum"
                                          {:error :invalid-text-representation
                                           :enum? true :type type-str
                                           :value label}))))))
        ;; `::json` / `::jsonb`. `cast-category` has no json branch, so
        ;; these fell through every arm and the value passed UNCHANGED —
        ;; the cast was a no-op that only set the wire OID, so
        ;; `'"abc'::jsonb` (unclosed quote) answered `"abc` where
        ;; PostgreSQL raises 22P02, and `'{"b":1,"a":2}'::jsonb` was not
        ;; canonicalised.
        json-cast (get {"json" :json "jsonb" :jsonb} type-str)
        ;; Text rendering and bit-to-number reinterpretation consult the
        ;; declared source type. Bit columns are stored as digit strings in
        ;; Datahike, so runtime class alone cannot distinguish bit B'10'
        ;; (integer 2) from text '10' (integer 10).
        src-oid (source-oid ctx inner)
        target-oid (source-oid ctx cast-expr)
        _ (when-not (types/cast-exists? src-oid target-oid)
            (throw (errors/pg-error
                    :cannot-coerce
                    {:source (get types/oid->pg-name src-oid)
                     :target (get types/oid->pg-name target-oid)})))
        ;; The session TimeZone, for the casts that cross between a
        ;; point in time and a wall clock. Captured HERE: TimeZone is in
        ;; the plan-cache key, so a plan holding it is never handed to a
        ;; session in another zone.
        zone-shift (zone-crossing src-oid target-oid types/*time-zone*)
        inner-raw (zone-shift inner-raw)]
    (cond
      is-vector?
      (let [cast1 #(sql-cast/cast-scalar % type-str {:explicit? true})]
        (if (and (not (symbol? inner-raw)) (not (seq? inner-raw)))
          (cast1 inner-raw)
          (let [fn-param (symbol (str "?cast-vector" (swap! (:var-counter ctx) inc)))
                result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)
                inner-val (if (seq? inner-raw)
                            (ctx/materialize-arg! ctx inner-raw)
                            inner-raw)]
            (swap! (:in-params ctx) conj fn-param)
            (swap! (:in-args ctx) conj (null-preserving cast1))
            (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var])
            result-var)))

      is-enum?
      (if (and (not (symbol? inner-raw)) (not (seq? inner-raw)))
        (enum-cast inner-raw)
        (let [fn-param (symbol (str "?cast-enum" (swap! (:var-counter ctx) inc)))
              result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)
              inner-val (if (seq? inner-raw) (ctx/materialize-arg! ctx inner-raw) inner-raw)]
          (swap! (:in-params ctx) conj fn-param)
          (swap! (:in-args ctx) conj enum-cast)
          (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var])
          result-var))

      ;; Both types VALIDATE on input; only jsonb normalises after.
      domain-spec
      (if (and (not (symbol? inner-raw)) (not (seq? inner-raw)))
        (params/cast-domain-value (:db ctx) domain-spec inner-raw)
        (let [fn-param (symbol (str "?domain-cast-" (swap! (:var-counter ctx) inc)))
              result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)
              inner-val (ctx/materialize-arg! ctx inner-raw)]
          (swap! (:in-params ctx) conj fn-param)
          (swap! (:in-args ctx) conj #(params/cast-domain-value (:db ctx) domain-spec %))
          (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var])
          result-var))

      ;; A geometric cast, folded or at runtime. `cast-category` had no
      ;; branch for these either, so the value passed through UNCHANGED
      ;; and `'garbage'::point` answered `garbage` -- text that is not a
      ;; point, in a point column, reported as success. It also meant no
      ;; canonical form, so `'(1,2),(3,4)'::box` and
      ;; `'(3,4),(1,2)'::box` were different text for the same box.
      (= :mac cast-cat)
      (let [tname (types/base-type-name-of type-str)]
        (if (string? inner-raw)
          (if (and (= "macaddr" tname)
                   (mac/macaddr8-bytes inner-raw)
                   (not (mac/macaddr-bytes inner-raw)))
            (mac/mac8->mac inner-raw)
            (mac/mac-in tname inner-raw))
          (let [param (symbol (str "?mac-cast" (swap! (:var-counter ctx) inc)))
                result (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)]
            (swap! (:in-params ctx) conj param)
            (swap! (:in-args ctx) conj
                   (fn [v]
                     (if (or (nil? v) (= :__null__ v))
                       :__null__
                       (mac/mac-in tname v))))
            (swap! (:where-clauses ctx) conj [(list param inner-raw) result])
            result)))

      ;; `::bytea`. There was no branch for it, so the cast fell
      ;; through and returned the TEXT unchanged -- `::bytea` was a
      ;; complete no-op in an expression:
      ;;   length('\x616263'::bytea)  ->  8, not 3
      ;;   encode('\x616263'::bytea, 'hex')  ->  5c78363136323633
      ;; The characters of the literal, hashed and encoded as if they
      ;; were the value. `cast-scalar`'s `:bytes` arm was already
      ;; correct; nothing reached it from here, and the column write
      ;; path did reach it, so one spelling of a bytea worked and the
      ;; other silently did not.
      (= :bytes cast-cat)
      (if (or (string? inner-raw) (bytes? inner-raw))
        (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
        (let [param (symbol (str "?bytea-cast" (swap! (:var-counter ctx) inc)))
              result (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)]
          (swap! (:in-params ctx) conj param)
          (swap! (:in-args ctx) conj
                 (fn [v]
                   (if (or (nil? v) (= :__null__ v))
                     :__null__
                     (sql-cast/cast-scalar v type-str {:explicit? true}))))
          (swap! (:where-clauses ctx) conj [(list param inner-raw) result])
          result))

      (= :geometric cast-cat)
      (let [tname (types/base-type-name-of type-str)]
        (if (string? inner-raw)
          (geo/geometric-in tname inner-raw)
          (let [param (symbol (str "?geo-cast" (swap! (:var-counter ctx) inc)))
                result (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)]
            (swap! (:in-params ctx) conj param)
            (swap! (:in-args ctx) conj
                   (fn [v]
                     (if (or (nil? v) (= :__null__ v))
                       :__null__
                       (geo/geometric-in tname v))))
            (swap! (:where-clauses ctx) conj [(list param inner-raw) result])
            result)))

      json-cast
      (if (string? inner-raw)
        (do (jb/validate-json! inner-raw)
            (if (= :jsonb json-cast) (jb/serialize-jsonb inner-raw) inner-raw))
        (let [param (symbol (str "?json-cast" (swap! (:var-counter ctx) inc)))
              result (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)
              jsonb? (= :jsonb json-cast)]
          (swap! (:in-params ctx) conj param)
          (swap! (:in-args ctx) conj
                 (fn [v]
                   (cond
                     (or (nil? v) (= :__null__ v)) :__null__
                     (string? v) (do (jb/validate-json! v)
                                     (if jsonb? (jb/serialize-jsonb v) v))
                     :else (if jsonb? (jb/serialize-jsonb v) v))))
          (swap! (:where-clauses ctx) conj [(list param inner-raw) result])
          result))

      ;; CAST(<expr> AS bit(n) / bit varying(n)). Needed here as well as
      ;; in sql.clj's literal fast path: only a bare literal is folded
      ;; there, so `(-44)::bit(12)` (a SignedExpression) and any cast of
      ;; a column reach this site instead, and without a branch the
      ;; value passed through UNCHANGED — `(-44)::bit(12)` answered -44.
      ;; Scalar casts delegate to the one shared implementation
      ;; (datahike.pg.sql.cast). This site used to carry its own
      ;; category dispatch with no bit branch at all, so a cast that
      ;; reached HERE rather than sql.clj's literal fast path passed the
      ;; value through untouched — `(-44)::bit(12)` answered -44.
      ;;
      ;; Compile-time fold when the operand is already a value; otherwise
      ;; bind a runtime fn, since the same semantics must apply to a
      ;; column as to a literal.
      ;; Also claim a scalar cast whose OPERAND is already a bit value:
      ;; the is-int?/is-text? branches below predate PgBit and would
      ;; stringify the record ('101'::bit(3)::text) or hand it to
      ;; coerce-numeric ('101'::bit(3)::int).
      (or is-bit?
          (and (pg-bits/pg-bit? inner-raw)
               (or is-int? is-float? is-numeric? is-text?)))
      (let [cast1 #(sql-cast/cast-scalar % type-str
                                         {:explicit? true
                                          :parse-timestamp parse-timestamp-string})]
        (if (and (not (symbol? inner-raw)) (not (seq? inner-raw)))
          (cast1 inner-raw)
          (let [fn-param (symbol (str "?cast-bit" (swap! (:var-counter ctx) inc)))
                result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)
                inner-val (if (seq? inner-raw) (ctx/materialize-arg! ctx inner-raw) inner-raw)]
            (swap! (:in-params ctx) conj fn-param)
            (swap! (:in-args ctx) conj cast1)
            (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var])
            result-var)))

      ;; Routine arrays resolve each leaf as an OID. Retain dimensions and
      ;; lower bounds while changing the element type.
      is-array?
      (let [target-elem (types/cast-array-elem-kw type-str)
            fn-param (symbol (str "?cast-arr" (swap! (:var-counter ctx) inc)))
            cast-fn (fn [v]
                      (cond
                        (nil? v)              :__null__
                        (= :__null__ v)       :__null__
                        (pg-arr/array? v)     (pg-arr/coerce-oid-elements
                                               (assoc v :elem-type (or target-elem (:elem-type v))))
                        ;; A bound array param arrives as canonical PG text
                        ;; ("{16384}") or a Clojure collection — reconstruct it
                        ;; (e.g. asyncpg sends `$1::oid[]` as binary oid[] which
                        ;; the wire layer decodes to "{…}"). Without this the
                        ;; cast returned NULL and `col = any($1)` matched nothing.
                        :else                 (if-let [a (coerce-pg-array v target-elem)]
                                                (pg-arr/coerce-oid-elements
                                                 (assoc a :elem-type (or target-elem (:elem-type a))))
                                                :__null__)))
            result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)
            inner-val (if (seq? inner-raw) (ctx/materialize-arg! ctx inner-raw) inner-raw)]
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj cast-fn)
        (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var])
        result-var)
      :else
      (if (and (not (symbol? inner-raw)) (not (seq? inner-raw))
               (not (and any-ts? (text-to-datetime-cast? cast-expr))))
      ;; Constant value — cast at translation time
        (cond
          ;; Casting NULL yields NULL for every target type. Without this
          ;; the folds below stringify nil — `(str nil)` is "" — so
          ;; `NULL::text` became the EMPTY STRING and every NULL-aware
          ;; construct downstream took the wrong branch:
          ;;   NULL::text IS NULL          -> false
          ;;   coalesce(NULL::text, 'x')   -> ''
          ;;   length(NULL::text)          -> 0
          ;; and `NULL::bool` raised `invalid input syntax for type
          ;; boolean: ""`, which is the empty string being parsed back.
          ;; The runtime (non-constant) branches below all guard with
          ;; `(when v ...)` already; only this compile-time fold did not,
          ;; and `cast-scalar` makes the same check for the same reason.
          (or (nil? inner-raw) (= :__null__ inner-raw)) inner-raw
          ;; Delegate rather than re-implement. The runtime branch below
          ;; already routes these three through cast-scalar; this fold
          ;; kept its own copy, so a NESTED cast -- which reaches here
          ;; rather than sql.clj's bare-literal fast path -- missed
          ;; everything cast-scalar knows. `2.5::numeric::int4` truncated
          ;; to 2 (PostgreSQL rounds to 3) and `99999999999::int8::int4`
          ;; passed through unchecked.
          ;;
          ;; ::numeric still keeps arbitrary precision: cast-scalar parses
          ;; via the string form so a literal's scale survives (0.001000 →
          ;; scale 6), never via double.
          (or is-int? is-float? is-numeric? is-money? (= :internal-char cast-cat))
          (sql-cast/cast-scalar inner-raw type-str
                                {:explicit? true
                                 :parse-timestamp parse-timestamp-string})
          ;; booltext for a bool -- `true::text` is `true`, though its
          ;; output function prints `t`.
          is-text? (if (boolean? inner-raw)
                     (if inner-raw "true" "false")
                     (types/->pg-text inner-raw src-oid))
          is-bool? (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
          is-date? (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
        ;; ::time — extract the LocalTime so serialization emits only
        ;; "HH:MM:SS[.fff]" and drops any date component the input had.
          is-time? (sql-cast/cast-scalar
                    inner-raw type-str
                    {:explicit? true
                     :parse-timestamp parse-timestamp-string})
          ;; Not the bare parser: it returns its INPUT when nothing
          ;; parses, so `'nonsense'::timestamp::text` folded to the
          ;; text `nonsense` -- a value that is not a timestamp,
          ;; rendered as though it were one. `cast-scalar` raises with
          ;; the type's own message.
          ;; `:prefer-local-datetime?` because this value is RENDERED,
          ;; not stored -- a constant-folded cast in a projection. The
          ;; Date carrier is millisecond-only, so without it
          ;; `'…04:05:06.123456'::timestamp::text` folded to `.123`.
          is-ts?   (sql-cast/cast-scalar
                    inner-raw type-str
                    {:explicit? true :prefer-local-datetime? true})
          ;; Delegate, like every sibling. There was no interval branch
          ;; here OR in `cast-scalar`, so a folded interval cast
          ;; returned `inner-raw` -- the user's own text -- and
          ;; `'1 mon'::interval = '30 days'::interval` became a STRING
          ;; comparison, answering false where PostgreSQL says true.
          is-interval? (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
          is-interval? (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
          is-uuid? (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
          (= cast-cat :reg-oid) (sql-cast/cast-scalar inner-raw type-str {:explicit? true})
          :else    inner-raw)
      ;; Variable/expression — add runtime cast binding
        (let [inner-val (ctx/materialize-arg! ctx inner-raw)
              result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner-raw)]
          (cond
            is-date?
            (let [fn-param (symbol (str "?cast-date" (swap! (:var-counter ctx) inc)))
                  ;; Delegate, as the `is-time?` branch beside this one
                  ;; already does. The private copy here knew the
                  ;; non-string shapes -- a stored instant must not
                  ;; round-trip through `str` (issue #13) -- but
                  ;; `cast-scalar` knows them too, and it also knows
                  ;; what FAILURE means. This answered nil for text
                  ;; that is not a date, and nil FILTERS THE ROW: a
                  ;; column cast `s::date` silently dropped every row
                  ;; whose value did not parse, instead of raising.
                  date-fn (fn [v]
                            (sql-cast/cast-scalar
                             (zone-shift v) type-str
                             {:explicit? true
                              :parse-timestamp parse-timestamp-string}))]
              (swap! (:in-params ctx) conj fn-param)
              (swap! (:in-args ctx) conj (null-preserving date-fn))
              (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var]))

            is-time?
            (let [fn-param (symbol (str "?cast-time" (swap! (:var-counter ctx) inc)))
                  time-fn (fn [v]
                            (sql-cast/cast-scalar
                             (zone-shift v) type-str
                             {:explicit? true
                              :parse-timestamp parse-timestamp-string}))]
              (swap! (:in-params ctx) conj fn-param)
              (swap! (:in-args ctx) conj (null-preserving time-fn))
              (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var]))

            is-ts?
          ;; Timestamp cast: use an in-param function for runtime parsing
            (let [ts-fn-param (symbol (str "?cast-ts" (swap! (:var-counter ctx) inc)))
                  ;; `cast-scalar`, not the bare parser: the parser
                  ;; returns its INPUT when nothing parses, so a column
                  ;; cast `s::timestamp` answered the text `nonsense`
                  ;; -- a value that is not a timestamp, presented as
                  ;; one -- where PostgreSQL raises.
                  ts-fn (fn [v]
                          (when v
                            (sql-cast/cast-scalar
                             (zone-shift v) type-str
                             {:explicit? true
                              :parse-timestamp parse-timestamp-string
                              :prefer-local-datetime? true})))]
              (swap! (:in-params ctx) conj ts-fn-param)
              (swap! (:in-args ctx) conj (null-preserving ts-fn))
              (swap! (:where-clauses ctx) conj [(list ts-fn-param inner-val) result-var]))

            (= cast-cat :reg-oid)
            (let [fn-param (ctx/fresh-var! ctx)]
              (swap! (:in-params ctx) conj fn-param)
              (swap! (:in-args ctx) conj
                     (null-preserving #(sql-cast/cast-scalar % type-str {:explicit? true})))
              (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var]))

            is-uuid?
            (let [uuid-fn-param (symbol (str "?cast-uuid" (swap! (:var-counter ctx) inc)))
                  uuid-fn #(if (instance? java.util.UUID %) % (input/parse-uuid (str %)))]
              (swap! (:in-params ctx) conj uuid-fn-param)
              (swap! (:in-args ctx) conj (null-preserving uuid-fn))
              (swap! (:where-clauses ctx) conj [(list uuid-fn-param inner-val) result-var]))

            ;; Numeric / boolean casts on a runtime value. The value may
            ;; arrive as a String — e.g. an extended-protocol parameter
            ;; (`$1::INTEGER`) is sent in text format, so inner-val is the
            ;; String "0". A bare `(long "0")` raises a ClassCastException
            ;; ("String cannot be cast to Number"), so route through the
            ;; string-tolerant coerce helpers via an in-param fn, the same
            ;; way the date/ts/uuid branches above do.
            ;; ::numeric — preserve arbitrary precision / scale. The value
            ;; may already be a BigDecimal (asyncpg sends numeric params in
            ;; binary, decoded to BigDecimal) — keep it; a text param
            ;; (node) parses via the string form so its scale survives.
            ;; Never route through double, which drops precision.
            (or is-numeric? is-money?)
            (let [fn-param (symbol (str "?cast-num" (swap! (:var-counter ctx) inc)))
                  ;; Through cast-scalar, like the int/float branch below.
                  ;; Its own copy of the coercion could not see the
                  ;; `numeric(p,s)` modifier, so a typmod cast on a COLUMN
                  ;; was a no-op while the same cast on a literal (folded
                  ;; above) applied it.
                  cast-fn (fn [v]
                            (sql-cast/cast-scalar
                             v type-str
                             {:explicit? true
                              :parse-timestamp parse-timestamp-string}))]
              (swap! (:in-params ctx) conj fn-param)
              (swap! (:in-args ctx) conj (null-preserving cast-fn))
              (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var]))

            (or is-int? is-float? is-bool?)
            (let [fn-param (symbol (str "?cast-num" (swap! (:var-counter ctx) inc)))
                  ;; Through the shared cast impl so a value whose type is
                  ;; only known at RUNTIME still gets full semantics — a
                  ;; bit string cast to int must reinterpret its bits
                  ;; (5, not the digits 101), and coerce-numeric alone
                  ;; cannot see a PgBit.
                  cast-fn (null-preserving
                           (fn [v] (sql-cast/cast-scalar
                                    (if (and (string? v)
                                             (contains? #{types/oid-bit types/oid-varbit} src-oid))
                                      (pg-bits/parse-bit-literal
                                       v (= src-oid types/oid-varbit))
                                      v)
                                    type-str
                                    {:explicit? true
                                     :parse-timestamp parse-timestamp-string})))]
              (swap! (:in-params ctx) conj fn-param)
              (swap! (:in-args ctx) conj cast-fn)
              (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var]))

            :else
            ;; Text / unknown scalar cast → stringify. EXCEPT a PgRecord (a
            ;; ROW(...) being cast to a named composite, e.g.
            ;; `ROW(..)::test_composite`): keep the record so value->string
            ;; emits canonical record_out text and the column's composite OID
            ;; (from cast-oid) drives the binary codec. `str`-ing it would
            ;; corrupt it to "…PgRecord@hash".
            (let [fn-param (symbol (str "?cast-s" (swap! (:var-counter ctx) inc)))
                  cast-fn  (fn [v]
                             (cond
                               (fns/sql-null? v)  :__null__
                               (pg-rec/record? v)
                               (if composite-type
                                 (pg-rec/with-layout
                                   v (:oid composite-type)
                                   (mapv :oid (:fields composite-type)))
                                 v)
                               ;; bytea: keep the byte[] so value->string emits
                               ;; PG hex `\x…` rather than the Java array toString.
                               (bytes? v)         v
                               ;; Same reason as the numeric branch above: a
                               ;; PgBit reaching `str` stringifies as a
                               ;; defrecord instead of its digit run.
                               :else              (sql-cast/cast-scalar
                                                   v type-str
                                                   {:explicit? true
                                                    :parse-timestamp parse-timestamp-string
                                                    :src-oid src-oid})))]
              (swap! (:in-params ctx) conj fn-param)
              (swap! (:in-args ctx) conj cast-fn)
              (swap! (:where-clauses ctx) conj [(list fn-param inner-val) result-var])))
          result-var)))))

(def ^:private arith-op->null-safe
  "Map Clojure arithmetic op-sym to the fully-qualified fns/null-safe variant
   defined in this ns. Datahike's query engine resolves these symbols at
   run time to the `null-safe` wrapped fns, so `1 + NULL = NULL` rather
   than throwing."
  '{+ datahike.pg.query-fns/sql-+
    - datahike.pg.query-fns/sql--
    * datahike.pg.query-fns/sql-*
    / datahike.pg.query-fns/sql-div
    rem datahike.pg.query-fns/sql-mod})

(defn- int-arith-width
  "The declared integer width this arithmetic node must be checked at,
   or nil when no integer width governs it.

   int2 and int4 do not exist at runtime -- every integer is a Java long
   -- so overflow can only be detected against the width the TRANSLATOR
   can see. The rule mirrors PostgreSQL's operator resolution: the
   widest integer operand wins, and any operand known to be numeric or
   floating point takes the expression out of integer arithmetic
   entirely.

   An UNTYPED operand does not veto. By the time we get here the
   plan-cache rewrite has turned literals into `$N` placeholders, so
   `i4col + 1` presents one typed column and one unknown -- and refusing
   to type that would give up on the single most common shape there is.
   PostgreSQL would coerce the literal to the operator's type, which is
   what taking the known side amounts to. It is safe because the runtime
   op re-checks: a value that turns out NOT to be integral falls through
   to the generic operator, so `i4col + 1.5` still promotes to numeric."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr]
  (let [env (oid-env ctx)
        oid (fn [e] (try (oid-infer/expr-oid e env) (catch Throwable _ nil)))
        oids [(oid (.getLeftExpression expr)) (oid (.getRightExpression expr))]
        known (keep #(when % (get types/oid->integer-width %)) oids)
        non-int? (some (fn [o]
                         (and o (nil? (get types/oid->integer-width o))))
                       oids)
        ;; An unknown operand counts as int4 -- PostgreSQL's type for a
        ;; bare integer literal, which is what an unknown almost always
        ;; is here. This is not a detail: `smallint + 1` is int24pl and
        ;; yields INT4 in PostgreSQL, so taking the column's int2 width
        ;; would reject 32767 + 1, which is perfectly legal.
        ;;
        ;; Only when SOMETHING is typed, though. Two unknowns give us no
        ;; anchor at all, and guessing int4 there would report "integer
        ;; out of range" for `9223372036854775807 + 1`, whose operands
        ;; are int8.
        widths (if (seq known)
                 (concat known (repeat (count (filter nil? oids)) :int4))
                 nil)]
    (when (and (seq widths) (not non-int?))
      (let [rank {:int2 2 :int4 4 :int8 8}]
        (reduce (fn [a b] (if (> (rank b) (rank a)) b a)) widths)))))

(defn- float4-arith-op
  "The float4 runtime op for `op-sym`, or nil.

   PostgreSQL declares `float4 op float4 -> float4` and nothing mixed:
   there is no float4-with-int4 operator, so `real * 2` resolves to
   float8. Both operands must therefore be float4 for this to apply --
   which is also why an untyped operand disqualifies it, unlike the
   integer case where an unknown is PostgreSQL's int4 literal."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr op-sym]
  (let [env (oid-env ctx)
        oid (fn [e] (try (oid-infer/expr-oid e env) (catch Throwable _ nil)))
        left (.getLeftExpression expr)
        right (.getRightExpression expr)
        l0 (oid left)
        r0 (oid right)
        ;; A quoted literal is `unknown`, not text, during PostgreSQL
        ;; operator lookup. Against float4 it therefore selects the
        ;; float4/float4 operator; an actually typed integer literal still
        ;; widens the expression to float8 as documented above.
        l (if (instance? StringValue left) r0 l0)
        r (if (instance? StringValue right) l0 r0)]
    (when (and (= l types/oid-float4) (= r types/oid-float4))
      (get '{+ datahike.pg.query-fns/sql-f4+
             - datahike.pg.query-fns/sql-f4-
             * datahike.pg.query-fns/sql-f4*
             / datahike.pg.query-fns/sql-f4div}
           op-sym))))

(defn- int-arith-op
  "The width-checked runtime op for `op-sym`, or nil to use the generic
   one."
  [ctx expr op-sym]
  (when-let [w (int-arith-width ctx expr)]
    (when-let [sym (get '{+ datahike.pg.query-fns/sql-int+
                          - datahike.pg.query-fns/sql-int-
                          * datahike.pg.query-fns/sql-int*
                          / datahike.pg.query-fns/sql-int-div}
                        op-sym)]
      [sym w])))

(defn- date-arith-op
  "The temporal-arithmetic fn to emit for `expr`, or nil to use the numeric one.

   `date + integer`, `date - integer` and `date - date` are separate
   operators in PostgreSQL (date_pli / date_mii / date_mi). The choice
   has to be made HERE, from the declared column type, because Datahike
   stores `date` and `timestamp` columns alike as java.util.Date — a
   runtime type test cannot tell them apart, and PostgreSQL answers the
   two differently (`timestamp - timestamp` is an interval, `date - date`
   is a count of days). Typing it statically also keeps a timestamp
   column raising rather than quietly acquiring date semantics.

   Only the DATE operand is inspected. The other one deliberately is not:
   by the time we get here the planner has rewritten literals to `$N`
   placeholders for the plan cache, so `d + 1` presents an untyped
   parameter and no amount of static inference will recover the `1`.
   That costs nothing, because PostgreSQL gives `date` no other
   right-hand operator to be confused with, and sql-date- dispatches
   days-vs-difference on the runtime value anyway."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr op-sym]
  (let [env (oid-env ctx)
        oid (fn [e] (try (oid-infer/expr-oid e env) (catch Throwable _ nil)))
        l (.getLeftExpression expr)
        r (.getRightExpression expr)
        loid (oid l)
        roid (oid r)
        date? #(= % types/oid-date)
        integer? #(contains? #{types/oid-int2 types/oid-int4 types/oid-int8} %)
        timestamp? #(contains? #{types/oid-timestamp types/oid-timestamptz} %)
        temporal? #(contains? #{types/oid-date types/oid-time types/oid-timestamp
                                types/oid-timestamptz types/oid-interval} %)]
    (cond
      (and (= op-sym '-) (date? loid) (date? roid))
      'datahike.pg.query-fns/sql-date-
        ;; An unknown right operand is normally a plan-cache parameter for
        ;; an integer literal. Preserve that established date +/- path.
      (and (contains? #{'+ '-} op-sym) (date? loid)
           (or (nil? roid) (integer? roid)))
      (if (= op-sym '+) 'datahike.pg.query-fns/sql-date+ 'datahike.pg.query-fns/sql-date-)
        ;; `integer + date` commutes. `integer - date` is not an operator
        ;; in PostgreSQL, so only `+` picks the right-hand date up.
      (and (= op-sym '+) (date? roid) (or (nil? loid) (integer? loid)))
      'datahike.pg.query-fns/sql-date+
      ;; `date + time` is a timestamp and `date + timetz` a timestamptz
      ;; (datetime_pl / datetimetz_pl), in either order.
      (and (= op-sym '+)
           (or (and (date? loid) (contains? #{types/oid-time types/oid-timetz} roid))
               (and (date? roid) (contains? #{types/oid-time types/oid-timetz} loid))))
      'datahike.pg.query-fns/sql-date+time
      (and (= op-sym '-) (timestamp? loid) (timestamp? roid))
      'datahike.pg.query-fns/sql-timestamp-
      (and (= op-sym '+) (= types/oid-time loid) (= types/oid-time roid))
      (throw (errors/pg-error
              :ambiguous-function
              {:message "operator is not unique: time without time zone + time without time zone"
               :hint "Could not choose a best candidate operator. You might need to add explicit type casts."}))
      (and (= op-sym '+) (= types/oid-timetz loid) (= types/oid-timetz roid))
      (throw (errors/pg-error
              :undefined-function
              {:message "operator does not exist: time with time zone + time with time zone"
               :hint "No operator matches the given name and argument types. You might need to add explicit type casts."}))
      (and (= op-sym '-) (= types/oid-time loid) (= types/oid-time roid))
      'datahike.pg.query-fns/sql-time-

        ;; interval +/- interval.
      (and (contains? #{'+ '-} op-sym)
           (= types/oid-interval loid) (= types/oid-interval roid))
      (if (= op-sym '+) 'datahike.pg.query-fns/sql-interval+
          'datahike.pg.query-fns/sql-interval-)

        ;; timestamp/date +/- interval. The three interval fields are
        ;; applied in three stages with DIFFERENT semantics, so this can
        ;; never be numeric addition: months carry and then CLAMP the day
        ;; to the target month's length, days go through Julian-day
        ;; arithmetic with no clamping, microseconds are added last. So
        ;; `'2001-01-31' + '1 mon'` is February 28 and
        ;; `'2001-01-31' + '30 days'` is March 2 -- two intervals that
        ;; are cmp-EQUAL giving different answers, which is why
        ;; `interval_cmp_value` must not be the carrier's `.equals`.
      ;;
      ;; A timestamptz takes its months and days in the session zone,
      ;; which travels as a leading constant (see `tz-interval-op`).
      (and (contains? #{'+ '-} op-sym)
           (= types/oid-timestamptz loid) (= types/oid-interval roid))
      [(if (= op-sym '+) 'datahike.pg.query-fns/sql-timestamptz+interval
           'datahike.pg.query-fns/sql-timestamptz-interval)
       (or types/*time-zone* java.time.ZoneOffset/UTC)]
      (and (= op-sym '+) (= types/oid-interval loid) (= types/oid-timestamptz roid))
      ['datahike.pg.query-fns/sql-timestamptz+interval
       (or types/*time-zone* java.time.ZoneOffset/UTC)]
      (and (contains? #{'+ '-} op-sym)
           (or (timestamp? loid) (date? loid)) (= types/oid-interval roid))
      (if (= op-sym '+) 'datahike.pg.query-fns/sql-timestamp+interval
          'datahike.pg.query-fns/sql-timestamp-interval)
      (and (= op-sym '+) (= types/oid-interval loid)
           (or (timestamp? roid) (date? roid)))
      'datahike.pg.query-fns/sql-interval+timestamp

        ;; time +/- interval takes the MICROSECONDS only, wrapped into a
        ;; day: a time has nowhere to put months or days.
      (and (contains? #{'+ '-} op-sym)
           (= types/oid-time loid) (= types/oid-interval roid))
      (if (= op-sym '+) 'datahike.pg.query-fns/sql-time+interval
          'datahike.pg.query-fns/sql-time-interval)

        ;; interval * number, number * interval, interval / number.
      (and (= op-sym '*) (= types/oid-interval loid) (not (temporal? roid)))
      'datahike.pg.query-fns/sql-interval*
      (and (= op-sym '*) (= types/oid-interval roid) (not (temporal? loid)))
      'datahike.pg.query-fns/sql-number*interval
      (and (= op-sym '/) (= types/oid-interval loid) (not (temporal? roid)))
      'datahike.pg.query-fns/sql-interval-div

        ;; Any other typed temporal combination must not reach numeric +/-,
        ;; whose Number casts leak a JVM implementation error.
      (or (temporal? loid) (temporal? roid))
      'datahike.pg.query-fns/sql-unsupported-temporal-arithmetic
      :else nil)))

(defn- agg-marker?
  "An aggregate placeholder produced by translate-expr, as distinct from
   any other map-like value."
  [x]
  (and (map? x) (or (:aggregate x) (:compound-agg x))))

(defn- coerce-arithmetic-unknown
  "Resolve a quoted unknown operand from the other arithmetic operand's
   numeric OID. The column-specific path keeps index/type metadata behavior;
   the OID fallback covers casts and function expressions such as
   `'Infinity'::numeric / '0'`."
  [ctx typed-expr unknown-expr]
  (or (when (instance? Column typed-expr)
        (first (coerce-unknown-literal ctx typed-expr unknown-expr)))
      (when (and (instance? StringValue unknown-expr)
                 (not (pg-bits/bit-string-literal? unknown-expr)))
        (when-let [target (numeric-target-for-oid (source-oid ctx typed-expr))]
          (coerce/coerce-numeric (string-value-text unknown-expr) target)))))

(defn- money-arith-op
  "Select PostgreSQL's fixed-width money operator from operand OIDs.
   BigDecimal alone cannot make this decision because numeric uses the
   same Datahike carrier."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr op-sym]
  (let [left (.getLeftExpression expr)
        right (.getRightExpression expr)
        l0 (source-oid ctx left)
        r0 (source-oid ctx right)
        l (if (instance? StringValue left) r0 l0)
        r (if (instance? StringValue right) l0 r0)
        money? #(= types/oid-money %)
        factor? #(contains? #{types/oid-int2 types/oid-int4 types/oid-int8
                              types/oid-float4 types/oid-float8} %)]
    (cond
      (and (= op-sym '+) (money? l) (money? r)) 'datahike.pg.query-fns/sql-money+
      (and (= op-sym '-) (money? l) (money? r)) 'datahike.pg.query-fns/sql-money-
      (and (= op-sym '*)
           (or (and (money? l) (factor? r))
               (and (factor? l) (money? r)))) 'datahike.pg.query-fns/sql-money*
      (and (= op-sym '/) (money? l) (money? r)) 'datahike.pg.query-fns/sql-money-div-money
      (and (= op-sym '/) (money? l) (factor? r)) 'datahike.pg.query-fns/sql-money-div
      :else nil)))

(defn- pg-lsn-arith-op
  "PostgreSQL's pg_lsn operators. `lsn - lsn` is the NUMERIC distance
   between two WAL addresses; `lsn ± numeric` moves an address. They
   reached generic JVM arithmetic, which was handed the `X/Y` text and
   raised `class java.lang.String cannot be cast to java.lang.Number`
   at the client."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr op-sym]
  (let [l (source-oid ctx (.getLeftExpression expr))
        r (source-oid ctx (.getRightExpression expr))
        lsn? #(= types/oid-pg-lsn %)]
    (cond
      (and (= op-sym '-) (lsn? l)) 'datahike.pg.query-fns/sql-pg-lsn-
      (and (= op-sym '+) (or (lsn? l) (lsn? r))) 'datahike.pg.query-fns/sql-pg-lsn+
      :else nil)))

(defn- check-scalar-subquery-arithmetic-types!
  "Do not let a scalar subquery's resolved output type fall back to JVM
   arithmetic. Unlike a quoted literal, `(SELECT '1')` has already crossed
   a query boundary and is TEXT, so PostgreSQL cannot coerce it to integer."
  [ctx op left right]
  (when (or (instance? ParenthesedSelect left)
            (instance? PlainSelect left)
            (instance? ParenthesedSelect right)
            (instance? PlainSelect right))
    (let [left-oid (source-oid ctx left)
          right-oid (source-oid ctx right)
          arithmetic-category? #(contains? #{:N :D :T} (get types/oid->category %))]
      (when (and left-oid right-oid
                 (not (and (arithmetic-category? left-oid)
                           (arithmetic-category? right-oid))))
        (throw (errors/pg-error
                :undefined-function
                {:detail (str "operator does not exist: "
                              (get types/oid->pg-name left-oid "?") " " op " "
                              (get types/oid->pg-name right-oid "?"))
                 :hint (str "No operator matches the given name and argument "
                            "types. You might need to add explicit type casts.")}))))))

(defn translate-binary-arith
  "Translate a binary arithmetic expression. Materializes sub-expression
   operands. When operands are aggregate markers, returns a compound-agg
   descriptor instead of a Datalog form.

   Uses fns/null-safe arithmetic so `col + 1` evaluates to `:__null__` when
   `col` is NULL, matching SQL. The compound-agg path keeps the raw
   op-sym — aggregate compound evaluation is numeric-only and runs
   server-side after the query."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr op-sym]
  (let [left-expr (.getLeftExpression expr)
        right-expr (.getRightExpression expr)
        _ (check-scalar-subquery-arithmetic-types! ctx op-sym left-expr right-expr)
        ;; PG puts prefix `~` at the generic-operator precedence level,
        ;; BELOW `+ - * / %` and `^`, so `~1 + 1` means `~(1 + 1)` = -3
        ;; and `~2 * 3` means `~(2 * 3)` = -7. JSqlParser binds the `~`
        ;; to its own operand instead, giving `(~1) + 1` = -1.
        ;;
        ;; Re-associating here rather than rebuilding the AST keeps it to
        ;; a choice of which operand to feed the arithmetic and what to
        ;; wrap the result in. Same-level operators (`& | << >>`) are
        ;; left-associative in both grammars — `~1 & 3` is `(~1) & 3` in
        ;; PG too — so they deliberately do NOT come through here.
        not-prefix? (and (instance? SignedExpression left-expr)
                         (= \~ (.getSign ^SignedExpression left-expr)))
        effective-left (if not-prefix?
                         (.getExpression ^SignedExpression left-expr)
                         left-expr)
        ;; A quoted literal starts as PostgreSQL's pseudo-type `unknown`.
        ;; Once the other arithmetic operand establishes a column type,
        ;; PostgreSQL runs that type's input function before invoking the
        ;; operator. Comparisons already did this through
        ;; coerce-unknown-literal, but arithmetic sent the raw String to
        ;; Clojure's +/*/... and leaked a String->Number ClassCastException.
        ;; Reuse the same typinput dispatch here for both operand orders.
        coerced-left (coerce-arithmetic-unknown ctx right-expr effective-left)
        coerced-right (coerce-arithmetic-unknown ctx effective-left right-expr)
        ;; A successful typinput result is already a Datalog-compatible
        ;; runtime value, not a JSqlParser node; do not feed it back through
        ;; translate-expr (which quite correctly rejects raw Float/Double
        ;; objects as AST expressions).
        l (if (some? coerced-left)
            coerced-left
            (translate-expr ctx effective-left))
        r (if (some? coerced-right)
            coerced-right
            (translate-expr ctx right-expr))]
    ;; `map?`, not agg-marker? -- a defrecord IS a map, so any
    ;; record-valued operand (a numeric NaN/Infinity carrier, a PgBit, a
    ;; PgArray) was mistaken for an aggregate marker and turned the whole
    ;; expression into a compound-aggregate descriptor. `'NaN'::numeric +
    ;; 1` came back as the descriptor's printed form.
    (if (or (agg-marker? l) (agg-marker? r))
      ;; Compound aggregate expression: return descriptor for SELECT handler
      {:compound-agg true :op op-sym :left l :right r :expr expr}
      (let [lv (if (seq? l) (ctx/materialize-arg! ctx l) l)
            rv (if (seq? r) (ctx/materialize-arg! ctx r) r)
            int-op (int-arith-op ctx expr op-sym)
            date-op (date-arith-op ctx expr op-sym)
            emit-op (or (pg-lsn-arith-op ctx expr op-sym)
                        (money-arith-op ctx expr op-sym)
                        (if (vector? date-op) (first date-op) date-op)
                        (first int-op)
                        (float4-arith-op ctx expr op-sym)
                        (get arith-op->null-safe op-sym op-sym))
            ;; The width -- or a timestamptz's zone -- travels as a
            ;; leading constant argument rather than as separate fns.
            arith (cond
                    (and (vector? date-op) (= emit-op (first date-op)))
                    (list emit-op (second date-op) lv rv)
                    (and int-op (= emit-op (first int-op)))
                    (list emit-op (second int-op) lv rv)
                    :else (list emit-op lv rv))]
        (if not-prefix?
          (list 'datahike.pg.query-fns/sql-bit-not (ctx/materialize-arg! ctx arith))
          arith)))))

(defn translate-binary-fn
  "Translate a binary expression into a call to `fn-sym`, constant-folding
   through `f` when both operands are already values.

   Used by the bitwise operators, whose operands may be either integers
   or bit strings — the dispatch happens inside the runtime fn rather
   than here, because the operand types generally aren't known until
   execution."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr fn-sym f]
  (let [left-expr (.getLeftExpression expr)
        right-expr (.getRightExpression expr)
        coerced-left (coerce-arithmetic-unknown ctx right-expr left-expr)
        coerced-right (coerce-arithmetic-unknown ctx left-expr right-expr)
        l (if (some? coerced-left)
            coerced-left
            (translate-expr ctx left-expr))
        r (if (some? coerced-right)
            coerced-right
            (translate-expr ctx right-expr))
        ;; Fold only when BOTH operands are already values. A column
        ;; reference translates to a Datalog VAR (a symbol), which is
        ;; neither a seq nor a map — folding on "not a seq" applied the
        ;; runtime fn to the symbol itself, and the resulting clause
        ;; matched nothing, so `SELECT flags & 6 FROM t` came back empty.
        value? (fn [x] (or (number? x) (pg-bits/pg-bit? x)))]
    (if (and (value? l) (value? r))
      (f l r)
      (list fn-sym
            (if (seq? l) (ctx/materialize-arg! ctx l) l)
            (if (seq? r) (ctx/materialize-arg! ctx r) r)))))

(defn- translate-vector-distance
  "Lower pgvector's distance operators without involving an ANN index. The
   exact scalar function is retained as the eventual Proximum recheck path."
  [ctx ^net.sf.jsqlparser.expression.BinaryExpression expr f]
  (let [left-expr (.getLeftExpression expr)
        right-expr (.getRightExpression expr)
        l-oid (source-oid ctx left-expr)
        r-oid (source-oid ctx right-expr)
        op-text (if (instance? GeometryDistance expr)
                  (.getStringExpression ^GeometryDistance expr)
                  "<=>")
        unknown? #(or (instance? StringValue %)
                      (instance? NullValue %)
                      (instance? JdbcParameter %)
                      (instance? JdbcNamedParameter %))
        _ (when (or (and (not (unknown? left-expr))
                         (not= types/oid-vector l-oid))
                    (and (not (unknown? right-expr))
                         (not= types/oid-vector r-oid))
                    (and (not= types/oid-vector l-oid)
                         (not= types/oid-vector r-oid)))
            (throw (errors/pg-error
                    :undefined-function
                    {:detail (str "operator does not exist: "
                                  (get types/oid->pg-name l-oid "unknown") " "
                                  op-text " "
                                  (get types/oid->pg-name r-oid "unknown"))
                     :hint (str "No operator matches the given name and argument "
                                "types. You might need to add explicit type casts.")})))
        l (translate-expr ctx left-expr)
        r (translate-expr ctx right-expr)
        ;; Candidate eligibility is deliberately recorded here, where the
        ;; resolved storage attribute and the exact result variable meet.  It
        ;; is only a hint: translate-select checks ORDER BY/LIMIT shape, and
        ;; execution falls back to this exact expression unless a compatible,
        ;; ready secondary index is present.
        unwrap (fn unwrap [x]
                 (cond
                   (instance? Parenthesis x)
                   (unwrap (.getExpression ^Parenthesis x))

                   (instance? CastExpression x)
                   (unwrap (.getLeftExpression ^CastExpression x))

                   :else x))
        left-base (unwrap left-expr)
        right-base (unwrap right-expr)
        [column query-expr query-translated]
        (cond
          (instance? Column left-base) [left-base right-base r]
          (instance? Column right-base) [right-base left-base l]
          :else [nil nil nil])
        query-value (if (instance? JdbcParameter query-expr)
                      (params/->ParamRef (.getIndex ^JdbcParameter query-expr))
                      query-translated)
        l (if (seq? l) (ctx/materialize-arg! ctx l) l)
        r (if (seq? r) (ctx/materialize-arg! ctx r) r)
        strict-f (fn [a b]
                   (if (or (nil? a) (nil? b)
                           (= :__null__ a) (= :__null__ b))
                     :__null__
                     (f (pg-vector/coerce a) (pg-vector/coerce b))))
        fn-param (symbol (str "?vector-distance" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj strict-f)
    (swap! (:where-clauses ctx) conj [(list fn-param l r) result-var])
    (when column
      (let [resolved (ctx/resolve-column
                      column (:table-aliases ctx) (:default-table ctx)
                      (:col-overrides ctx) (:derived-aliases ctx) (:ci-index ctx))
            attr (ctx/attr-of ctx resolved)
            alias (cond
                    (and (vector? resolved) (= :aliased (first resolved)))
                    (second resolved)

                    (keyword? resolved) (namespace resolved)
                    :else nil)]
        (when (and attr alias)
          (swap! (:vector-distance-candidates ctx) conj
                 {:result-var result-var
                  :entity-var (ctx/entity-var! ctx alias)
                  :attribute attr
                  :operator op-text
                  :metric (case op-text
                            "<->" :euclidean
                            "<#>" :inner-product
                            "<=>" :cosine)
                  :query-vector query-value}))))
    result-var))

(defn- generic-bitwise-node?
  [expr]
  (or (instance? BitwiseAnd expr)
      (instance? BitwiseOr expr)
      (instance? BitwiseLeftShift expr)
      (instance? BitwiseRightShift expr)))

(defn- rebuild-generic-bitwise
  "Copy a JSqlParser generic bitwise node with new children. Avoid mutating
   the cached AST: the same parsed tree may be translated concurrently."
  [node left right]
  (cond
    (instance? BitwiseAnd node)        (BitwiseAnd. left right)
    (instance? BitwiseOr node)         (BitwiseOr. left right)
    (instance? BitwiseLeftShift node)  (BitwiseLeftShift. left right)
    (instance? BitwiseRightShift node) (BitwiseRightShift. left right)))

(defn- normalize-xor-tree
  "Give rewritten PostgreSQL `#` the generic-operator precedence.

   JSqlParser parses `a XOR b | c` as `a XOR (b | c)`. PostgreSQL parses
   `a # b | c` as `(a # b) | c`, because both operators occupy one
   left-associative level. Rotate every generic bitwise node on XOR's right
   edge, producing fresh nodes so AST-cache entries remain immutable."
  [left right]
  (if (generic-bitwise-node? right)
    (rebuild-generic-bitwise
     right
     (normalize-xor-tree left
                         (.getLeftExpression
                          ^net.sf.jsqlparser.expression.BinaryExpression right))
     (.getRightExpression
      ^net.sf.jsqlparser.expression.BinaryExpression right))
    (XorExpression. left right)))

(defn- translate-hash-xor
  [ctx ^XorExpression expr]
  (let [normalized (normalize-xor-tree (.getLeftExpression expr)
                                       (.getRightExpression expr))]
    (if (instance? XorExpression normalized)
      (translate-binary-fn ctx normalized
                           'datahike.pg.query-fns/sql-bit-xor fns/sql-bit-xor)
      (translate-expr ctx normalized))))

(defn flatten-json-chain
  "Flatten a JsonExpression into {:base Expression :chain [[key-expr op-str] ...]} pairs.
   JSqlParser encodes chained access recursively: data->'a'->>'b' is
   JsonExpression(base=data, idents=[JsonExpression(base='a', idents=['b'], ops=[->>])], ops=[->])
   We flatten to {:base data-Column, :chain [['a' '->'] ['b' '->>']]}.

   For a single-step access col->>'key':
   JsonExpression(base=col, idents=['key'], ops=[->>])
   → {:base col-Column, :chain [['key' '->>']]}"
  [^JsonExpression je]
  (let [base (.getExpression je)
        idents (vec (.getIdents je))
        ops (vec (.getOperators je))]
    (if (and (= 1 (count idents)) (instance? JsonExpression (first idents)))
      ;; Chained: outer op applies to (base -> inner-base), inner handles the rest.
      ;; data->'a'->>'b': outer op='->', ident=JsonExpression(base='a', idents=['b'], ops=[->>])
      ;; → step (-> base 'a') then flatten inner with base replaced by result
      (let [inner ^JsonExpression (first idents)
            inner-base (.getExpression inner)
            outer-op (first ops)
            ;; Recurse: treat the inner JsonExpression as if its base were already resolved
            inner-chain (:chain (flatten-json-chain inner))]
        {:base base :chain (into [[inner-base outer-op]] inner-chain)})
      ;; Keep the AST node. The RHS of #>/#>> is an arbitrary text[]
      ;; expression (ARRAY constructors, casts, parameters, function calls),
      ;; not merely a string literal. Stringifying it here destroyed the
      ;; expression before either SELECT or UPDATE could evaluate it.
      {:base base :chain [[(first idents) (first ops)]]})))

(declare param-value)

(defn- whole-row-ref-alias
  "The table alias a bare identifier denotes as a PostgreSQL WHOLE-ROW
   reference, or nil when it is an ordinary column.

   PostgreSQL resolves a bare name as a COLUMN first and only then as a
   relation, so a table that happens to have a column of its own name
   keeps the column meaning. `ctx/relation-in-scope?` makes the same
   test for the 42703 exemption; this is the value side of it."
  [ctx expr]
  (when (instance? Column expr)
    (let [^Column col expr]
      (when (nil? (.getTable col))
        (let [nm (unquote-ident (.getColumnName col))
              aliases (:table-aliases ctx)]
          (when (or (contains? aliases nm) (= nm (:default-table ctx))
                    (contains? params/*statement-row-scope-tables* nm))
            ;; The FULL resolution, same as the value path: the short
            ;; arity cannot search the other relations in scope, so a
            ;; column belonging to a JOINED relation looked unresolvable
            ;; and a name that also named a relation -- `FROM t,
            ;; generate_series(1,2) g`, where the SRF's single column is
            ;; called `g` too -- was read as a whole-ROW reference and
            ;; came back as a record.
            (let [attr (ctx/attr-of ctx (ctx/resolve-column
                                         col aliases (:default-table ctx)
                                         (:col-overrides ctx)
                                         (:derived-aliases ctx)
                                         (:ci-index ctx)))]
              (when-not (and attr (get (:schema ctx) attr))
                nm))))))))

(defn- translate-whole-row-ref
  "Bind a var to a PgRecord holding every column of `alias-name`'s table,
   in CREATE TABLE order.

   `db_id` is dropped: it is our surrogate for the entity, and
   PostgreSQL's whole-row value contains only the declared columns —
   including it would put an extra leading field in `(1,a)` and an extra
   key in `row_to_json`.

   Field `:name` is what makes `to_json`/`row_to_json` render
   `{\"id\":1,\"nm\":\"a\"}` — jsonb/normalize-tree reads it, falling back
   to positional `f1`, `f2` without it."
  [ctx alias-name]
  (let [row-scope (get params/*statement-row-scope-tables* alias-name)
        table-name (or row-scope (get (:table-aliases ctx) alias-name alias-name))
        cols (cond->> (remove #(= :db/id (:attr %))
                              (pgs/column-info (:schema ctx) table-name (:db ctx)))
               row-scope (filter #(get-in params/*from-bindings* [alias-name (:name %)])))
        ;; `[:aliased …]` means specifically "the alias differs from the
        ;; table name"; using it unconditionally mis-resolves the plain
        ;; `FROM t` case.
        ;; An inherited column's attribute belongs to the ancestor's
        ;; namespace, so the bare keyword would bind it against the
        ;; ancestor's entity var rather than this row's.
        attr-ref (fn [c] (if (and (= alias-name table-name)
                                  (= alias-name (namespace (:attr c))))
                           (:attr c)
                           [:aliased alias-name (:attr c)]))
        ;; A row scope's fields are its placeholders, not a scan.
        vars (mapv (fn [c]
                     (if row-scope
                       (param-value ctx (:idx (get-in params/*from-bindings*
                                                      [alias-name (:name c)])))
                       (column-value! ctx (attr-ref c))))
                   cols)
        meta-cols (mapv #(select-keys % [:name :oid]) cols)
        rec-fn (fn [& vals]
                 (pg-rec/->PgRecord
                  2249
                  (mapv (fn [c v]
                          {:oid (:oid c)
                           :name (:name c)
                           :value (when-not (= :__null__ v) v)})
                        meta-cols vals)))
        fn-param (symbol (str "?wholerow" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj rec-fn)
    (ctx/add-clause! ctx [(cons fn-param vars) result-var])
    result-var))

(defn- outer-alias-set
  "The FROM aliases (and bare table names) a subquery could correlate
   against, lowercased."
  [ctx]
  (into #{} (comp (map (fn [a] (some-> a name str/lower-case)))
                  (remove nil?))
        (concat (keys (or (:table-aliases ctx) {}))
                [(:default-table ctx)]
                ;; A row scope (row-eval) is an outer relation too: a
                ;; subquery that references it is correlated, evaluated
                ;; per row with the row's values.
                params/*row-scope-aliases*)))

(defn- throw-subquery-error! [p]
  (when (= :error (:type p))
    (throw (ex-info (:message p)
                    {:error :subquery-error
                     :sqlstate (or (:sqlstate p) "XX000")}))))

(defn- leaf-output-oids
  "Visible output OIDs for a translated SELECT leaf. Resolution OIDs retain
   PostgreSQL UNKNOWN where relevant; declared output OIDs fill the remaining
   analyzer gaps. Both vectors are already expanded for SELECT *."
  [p]
  (throw-subquery-error! p)
  (let [declared (vec (:select-item-oids p))
        resolution (vec (:select-item-resolution-oids p))]
    (mapv #(or (nth resolution % nil) (nth declared % nil))
          (range (count declared)))))

(defn- leaf-resolution-oids
  "Visible output OIDs while retaining PostgreSQL UNKNOWN as nil."
  [p]
  (throw-subquery-error! p)
  (let [declared (vec (:select-item-oids p))
        resolution (vec (:select-item-resolution-oids p))]
    (mapv #(nth resolution % nil) (range (count declared)))))

(defn- parsed-output-oids
  "Return a parsed SELECT/set-operation's visible output OIDs, validating
   equal branch widths while resolving set operations left-associatively."
  [p]
  (throw-subquery-error! p)
  (if (= :set-operation (:type p))
    (let [branches (mapv leaf-resolution-oids (:sub-results p))
          width (count (first branches))]
      (when-not (and (seq branches) (every? #(= width (count %)) branches))
        (throw (errors/pg-error
                :syntax-error
                {:message "each UNION query must have the same number of columns"})))
      (reduce (fn [left right]
                (mapv #(types/select-common-type [%1 %2] "UNION" true)
                      left right))
              (first branches)
              (rest branches)))
    (leaf-output-oids p)))

(defn- reject-unapplied-subquery-stages! [p]
  ;; This evaluator sits below the wire SELECT executor. Until these stages
  ;; share one execution pipeline, an explicit 0A000 is safer than consuming
  ;; plausible-looking raw Datalog rows with SQL semantics omitted.
  (when (or (seq (:window-specs p))
            (and (seq (:project-set p))
                 (or (seq (:compound-exprs p)) (seq (:sql-order-by p))))
            ;; `:compound-exprs` was here. They are reconstructed below
            ;; now -- `(SELECT AVG(id) * 1.2 …)` is an aggregate with an
            ;; expression over it, which PostgreSQL simply evaluates.
            (seq (:correlated-subqueries p))
            (:distinct-on-n p)
            ;; HAVING is applied below now -- the same `apply-having`
            ;; the top level and the derived tables use -- so `x IN
            ;; (SELECT grp FROM a GROUP BY grp HAVING COUNT(id) >= 5)`
            ;; is answered rather than refused.
            ;;
            ;; A TABLE-FREE one still is not: `SELECT count(*) HAVING
            ;; false` translates to `{:find [(count ?_eid)] :where []}`,
            ;; whose entity var nothing binds, so running it raises
            ;; `Query for unknown vars`. That shape is broken with or
            ;; without the HAVING -- it was simply never reached before
            ;; -- so the capability boundary stays exactly where it
            ;; really is, as an explicit 0A000 rather than an internal
            ;; error.
            (and (:having p) (empty? (:where (:query p))))
            (:fetch-with-ties? p)
            (:for-update p)
            (seq (:deferred-recursive-ctes p)))
    (throw (errors/pg-error
            :feature-not-supported
            {:message "this subquery requires SELECT post-processing that is not implemented"}))))

(defn- raw-in-subquery-having?
  "True when a SELECT AST has a HAVING clause AND NO FROM ITEM, in any
   set-op branch.

   JSqlParser 5 omits GROUP BY and HAVING from `PlainSelect.toString`
   when the SELECT has no FROM item. IN-subquery execution reparses that
   string, so inspecting only the reparsed plan would silently lose the
   clause -- which is why this reads the original AST.

   Only the FROM-less shape. `SELECT count(*) HAVING false` translates
   to `{:find [(count ?_eid)] :where []}`, whose entity var nothing
   binds, so running it raises Datahike's `Query for unknown vars`; it
   is broken with or without the HAVING. One WITH a FROM is applied
   normally now, so `x IN (SELECT grp FROM a GROUP BY grp HAVING
   COUNT(id) >= 5)` is answered rather than refused."
  [select]
  (cond
    (instance? ParenthesedSelect select)
    (raw-in-subquery-having? (.getSelect ^ParenthesedSelect select))

    (instance? SetOperationList select)
    (boolean (some raw-in-subquery-having?
                   (.getSelects ^SetOperationList select)))

    (instance? PlainSelect select)
    (and (some? (.getHaving ^PlainSelect select))
         (nil? (.getFromItem ^PlainSelect select)))

    :else false))

(defn- apply-subquery-order-limit
  "Apply the server-side SELECT tail used when nullable ORDER BY keys keep
   sorting out of Datalog. Rows still include any hidden sort projections."
  [rows {:keys [sql-order-by sql-offset sql-limit has-aggregates? has-distinct? limit offset]}]
  (let [tick! (params/cancellation-ticker)
        tail-offset (or sql-offset (when (or has-aggregates? has-distinct?) offset))
        tail-limit (or sql-limit (when (or has-aggregates? has-distinct?) limit))
        ordered (if sql-order-by
                  (sort (fn [a b]
                          (tick!)
                          (loop [parts (partition 3 sql-order-by)]
                            (if-let [[idx dir nulls] (first parts)]
                              (let [c (fns/order-key-cmp (nth a idx nil)
                                                         (nth b idx nil)
                                                         dir nulls)]
                                (if (zero? c) (recur (rest parts)) c))
                              0)))
                        rows)
                  rows)
        offset-rows (cond->> ordered tail-offset (drop tail-offset))]
    (into [] (map (fn [row] (tick!) row))
          (cond->> offset-rows tail-limit (take tail-limit)))))

(defn row-bindings
  "Variable bindings for a projection or predicate FORM evaluated against
   one result row: every `:find` element that is a plain variable, read
   off the row by position, plus the query's `:in` parameters.

   That is what lets such a form reference a GROUPING column (`sum(x) +
   id`, or a plain column in HAVING) and a `$N` placeholder as well as the
   aggregate slots the caller adds."
  [query in-args row]
  (let [rv (if (sequential? row) (vec row) [row])]
    (into (into {} (keep-indexed (fn [i e] (when (symbol? e) [e (nth rv i nil)])))
                (:find query))
          (zipmap (rest (:in query)) in-args))))

(defn apply-having
  "Filter result rows by HAVING.

   `having` is {:form <predicate form> :slots [[var idx] …]} -- the
   aggregates hoisted into hidden columns, and a form over them.
   PostgreSQL keeps a group only when the predicate is TRUE, so UNKNOWN
   (a NULL operand) drops it, which is what `true?` says here."
  [results having query in-args]
  (if-let [{:keys [form slots]} having]
    (let [tick! (params/cancellation-ticker)]
      (filterv (fn [row]
                 (tick!)
                 (let [rv (if (sequential? row) (vec row) [row])
                       binds (reduce (fn [m [sym idx]] (assoc m sym (nth rv idx nil)))
                                     (row-bindings query in-args row)
                                     slots)]
                   (true? (interpret-form form binds))))
               results))
    results))

(defn compound-projection-indices
  "Indices that turn the physical compound-projection shape into its SQL
   SELECT-list shape. Hidden aggregate inputs are removed and deferred
   expressions are restored to the positions recorded while lowering."
  [aliases compound-exprs]
  (let [visible-indices (into []
                              (keep-indexed
                               (fn [i a]
                                 (when-not (and (string? a)
                                                (.startsWith ^String a "__compound_"))
                                   i)))
                              aliases)
        positions (mapv :out-pos compound-exprs)
        n-visible (count visible-indices)
        reorder? (and (every? some? positions)
                      (= (count positions) (count (distinct positions)))
                      (every? #(< -1 % n-visible) positions))]
    (if reorder?
      (let [base-count (- n-visible (count compound-exprs))
            compound-at (into {}
                              (map-indexed (fn [i pos] [pos (+ base-count i)]))
                              positions)
            visible-order
            (first
             (reduce (fn [[order next-base] pos]
                       (if-let [compound-idx (get compound-at pos)]
                         [(conj order compound-idx) next-base]
                         [(conj order next-base) (inc next-base)]))
                     [[] 0]
                     (range n-visible)))]
        (mapv #(nth visible-indices %) visible-order))
      visible-indices)))

(defn apply-compound-projections
  "Project visible columns and compound expressions in SELECT-list order.
   INSERT sources can defer evaluating each expression until its candidate
   is consumed, preserving sequence and error order across input rows."
  ([results aliases query in-args compound-exprs]
   (apply-compound-projections results aliases query in-args compound-exprs false))
  ([results aliases query in-args compound-exprs defer?]
   (if (seq compound-exprs)
     (let [tick! (params/cancellation-ticker)
           new-aliases (into (vec aliases) (map :alias compound-exprs))
           visible (compound-projection-indices new-aliases compound-exprs)
           project (fn [row]
                     (tick!)
                     (let [rv (if (sequential? row) (vec row) [row])
                           bindings (row-bindings query in-args rv)
                           values (reduce
                                   (fn [r {:keys [form slots]}]
                                     (let [b (reduce (fn [m [sym idx]] (assoc m sym (nth r idx nil)))
                                                     bindings slots)]
                                       (conj r (if defer?
                                                 {:fn :projection :projection-fn #(interpret-form form b) :args []}
                                                 (let [v (interpret-form form b)]
                                                   (when-not (= :__null__ v) v))))))
                                   rv compound-exprs)]
                       (mapv #(nth values %) visible)))]
       [((if defer? map mapv) project results) (mapv #(nth new-aliases %) visible)])
     [results aliases])))

(defn- run-subquery-leaf
  [p db]
  (params/require-execution! "subquery row production")
  (params/check-cancel!)
  (throw-subquery-error! p)
  (reject-unapplied-subquery-stages! p)
  (let [tick! (params/cancellation-ticker)
        q (cond-> (:query p)
            (:has-distinct? p) (dissoc :limit :offset)
            (and (:limit p) (not (:has-aggregates? p)) (not (:has-distinct? p))) (assoc :limit (:limit p))
            (and (:offset p) (not (:has-aggregates? p)) (not (:has-distinct? p))) (assoc :offset (:offset p))
            params/*cancel* (assoc :cancel params/*cancel*))
        in-args (:in-args p)
        query-db (or (:enriched-db p) db)
        raw (cond
              (:literal-rows p) (:literal-rows p)
              (:literal-row p) [(:literal-row p)]
              (nil? q)
              (throw (ex-info "subquery produced no executable query"
                              {:error :internal-error :sqlstate "XX000"}))
              (seq in-args) (apply d/q q query-db in-args)
              :else (d/q q query-db))
        raw (or (when (and q (empty? (seq raw))) (empty-aggregate-row q)) raw)
        ;; BEFORE the order/limit: HAVING decides which groups exist, so
        ;; it changes what there is to sort and how many to take.
        raw (apply-having raw (:having p) q in-args)
        ;; An expression OVER an aggregate rides as a hidden slot plus a
        ;; form; without reconstructing it the subquery returned the bare
        ;; aggregate, so it was refused rather than answered wrongly.
        [raw _] (if (seq (:compound-exprs p))
                  (apply-compound-projections raw (:find-aliases p) q in-args
                                              (:compound-exprs p))
                  [raw nil])
        raw (if-let [specs (seq (:project-set p))]
              ((requiring-resolve 'datahike.pg.sql.stmt/apply-project-set) raw specs)
              raw)
        raw (if (:has-distinct? p)
              (fns/distinct-by-value (map (fn [row] (tick!) row) raw)) raw)
        raw (apply-subquery-order-limit
             raw (cond-> p
                   (:project-order-by p) (assoc :sql-order-by (:project-order-by p))
                   (:project-limit p) (assoc :sql-limit (:project-limit p))
                   (:project-offset p) (assoc :sql-offset (:project-offset p))))
        hidden (long (or (:hidden-count p) 0))
        ;; apply-compound-projections already trimmed to the visible
        ;; columns, so the hidden-count trim below must not run twice.
        hidden (if (seq (:compound-exprs p)) 0 hidden)]
    (if (pos? hidden)
      (mapv (fn [row]
              (tick!)
              (let [v (if (sequential? row) (vec row) [row])]
                (subvec v 0 (- (count v) hidden))))
            raw)
      (mapv (fn [row] (tick!) (if (sequential? row) (vec row) [row])) raw))))

(defn- validate-parsed-in-plan! [p]
  (if (= :set-operation (:type p))
    (let [ops (:set-ops p)]
      (when (or (not (apply = ops))
                (some #{:intersect-all :except-all :unknown} ops))
        (throw (errors/pg-error
                :feature-not-supported
                {:message "mixed or ALL INTERSECT/EXCEPT operations in an IN subquery are not implemented"})))
      (doseq [branch (:sub-results p)]
        (throw-subquery-error! branch)
        (reject-unapplied-subquery-stages! branch)))
    (reject-unapplied-subquery-stages! p))
  p)

(defn- run-parsed-subquery
  [p db]
  (validate-parsed-in-plan! p)
  (if (= :set-operation (:type p))
    (let [tick! (params/cancellation-ticker)
          checked-row (fn [row] (tick!) row)
          output-oids (parsed-output-oids p)
          rows (mapv (fn [branch]
                       (mapv #(set-ops/coerce-row (checked-row %) output-oids)
                             (run-subquery-leaf branch (or (:enriched-db p) db))))
                     (:sub-results p))]
      ;; Combined under SQL equality, as the server's own set-operation
      ;; executor combines them -- this was `distinct` and `clojure.set`,
      ;; so `'1 mon'::interval IN (SELECT '30 days' INTERSECT SELECT
      ;; '1 mon')` was false. The surviving row is the first-seen one.
      (let [key-of #(fns/row-value-key (checked-row %))
            key-sets #(map (fn [r] (into #{} (map key-of) r)) %)
            all-rows #(map checked-row (mapcat identity rows))
            combined (case (:op p)
                       :union-all (vec (all-rows))
                       :union (fns/distinct-by-value (all-rows))
                       :intersect (let [ks (key-sets (rest rows))]
                                    (filterv (fn [r] (tick!) (every? #(contains? % (key-of r)) ks))
                                             (fns/distinct-by-value (map checked-row (first rows)))))
                       :except (let [ks (key-sets (rest rows))]
                                 (filterv (fn [r] (tick!) (not-any? #(contains? % (key-of r)) ks))
                                          (fns/distinct-by-value (map checked-row (first rows)))))
                       (vec (all-rows)))
            result (apply-subquery-order-limit combined p)]
        result))
    (run-subquery-leaf p db)))

(def ^:private row-op->sym
  {:= '= :<> 'not= :< '< :<= '<= :> '> :>= '>=})

(defn- check-row-field-type! [op left-oid right-oid]
  (let [op-sym (get row-op->sym op '=)]
    (when-not (types/comparison-compatible? op-sym left-oid right-oid)
      (throw (errors/pg-error
              :undefined-function
              {:detail (str "operator does not exist: "
                            (get types/oid->pg-name left-oid "?") " "
                            (get op-sym->sql op-sym (str op-sym)) " "
                            (get types/oid->pg-name right-oid "?"))
               :hint "No operator matches the given name and argument types. You might need to add explicit type casts."})))))

(defn- check-row-runtime-field-type! [op left-oid right-oid]
  ;; comparison-compatible? deliberately treats uncategorized types leniently
  ;; for common-type selection. Operator lookup cannot: PostgreSQL provides
  ;; neither int4[] = int8[] nor enum = text. UNKNOWN remains coercible, and
  ;; equal custom OIDs still name the same operator family.
  (when (and left-oid right-oid
             (not= left-oid right-oid)
             (or (nil? (get types/oid->category left-oid))
                 (nil? (get types/oid->category right-oid))))
    (let [op-sym (get row-op->sym op '=)]
      (throw (errors/pg-error
              :undefined-function
              {:detail (str "operator does not exist: "
                            (get types/oid->pg-name left-oid "?") " "
                            (get op-sym->sql op-sym (str op-sym)) " "
                            (get types/oid->pg-name right-oid "?"))
               :hint "No operator matches the given name and argument types. You might need to add explicit type casts."}))))
  (check-row-field-type! op left-oid right-oid)
  (let [ordering? (contains? #{:< :<= :> :>=} op)
        oids (remove nil? [left-oid right-oid])
        unsupported (some (fn [oid]
                            (when (or (= oid types/oid-jsonb)
                                      ;; These use storage carriers whose JVM
                                      ;; equality is not PostgreSQL equality
                                      ;; (notably 1 day = 24 hours). Typed
                                      ;; dispatch must precede support here.
                                      (contains? #{types/oid-time
                                                   types/oid-interval
                                                   types/oid-timetz}
                                                 oid)
                                      (and ordering?
                                           (or (contains? types/array-oid->element-oid oid)
                                               (nil? (get types/oid->pg-name oid)))))
                              oid))
                          oids)]
    (when unsupported
      (throw (errors/pg-error
              :feature-not-supported
              {:message (str "row comparison for "
                             (or (get types/oid->pg-name unsupported)
                                 "a user-defined type")
                             " is not implemented")})))))

(defn- in-left-asts [left]
  (cond
    (instance? ParenthesedExpressionList left)
    (vec ^ParenthesedExpressionList left)

    (and (instance? Function left)
         (= "row" (some-> ^Function left .getName str/lower-case)))
    (vec (or (some-> ^Function left .getParameters .getExpressions) []))

    :else [left]))

(defn- row-expression?
  "True for an explicit SQL row constructor, not a scalar parenthesis."
  [expr]
  (or (and (instance? ParenthesedExpressionList expr)
           (> (.size ^ParenthesedExpressionList expr) 1))
      (and (instance? Function expr)
           (= "row" (some-> ^Function expr .getName str/lower-case)))))

(defn- row-comparison-op [expr]
  (cond
    (instance? EqualsTo expr) :=
    (instance? NotEqualsTo expr) :<>
    (instance? MinorThan expr) :<
    (instance? MinorThanEquals expr) :<=
    (instance? GreaterThan expr) :>
    (instance? GreaterThanEquals expr) :>=))

(defn- row-comparison-expression?
  "Recognise PostgreSQL row comparisons and row-vs-Sublink comparisons.

   A multi-column scalar subquery is only legal on the right of an explicit
   row expression. A subquery on the left retains ordinary scalar-subquery
   width rules."
  [expr]
  (when (row-comparison-op expr)
    (let [^BinaryExpression expr expr
          left (.getLeftExpression expr)
          right (.getRightExpression expr)]
      (and (row-expression? left)
           (or (row-expression? right)
               (instance? ParenthesedSelect right))))))

(defn- check-row-output-types! [op left-oids right-oids comparison-oids]
  (when (not= (count left-oids) (count right-oids))
    (throw (errors/pg-error
            :syntax-error
            {:message (if (< (count right-oids) (count left-oids))
                        "subquery has too few columns"
                        "subquery has too many columns")})))
  (doseq [[left-oid right-oid comparison-oid]
          (map vector left-oids right-oids comparison-oids)]
    (when (and left-oid comparison-oid)
      (check-row-field-type! op left-oid right-oid))))

(defn- check-in-output-types! [left-oids right-oids right-resolution-oids]
  (check-row-output-types! := left-oids right-oids right-resolution-oids))

(defn- strict-subquery-rows
  "Execute an IN subquery and return all visible rows.

   Expected left OIDs establish row width and per-position operator
   compatibility before any result is consumed. Translation errors remain
   SQL answers rather than being collapsed into an empty RHS."
  ([parse-fn inner schema db left-oids relation-namespaces]
   (strict-subquery-rows parse-fn inner schema db left-oids relation-namespaces
                         {:op := :unknown-from-left? true}))
  ([parse-fn inner schema db left-oids relation-namespaces
    {:keys [op unknown-from-left? expected-width]
     :or {op := unknown-from-left? true}}]
   (params/check-cancel!)
   (let [runtime-db params/*runtime-db*
        ;; Query-local relations live only in the enriched parse-time DB.
        ;; Ordinary prepared subqueries must instead read the current
        ;; execution snapshot.
         runtime-schema (when runtime-db
                          (try (dbi/-schema runtime-db)
                               (catch Throwable _ nil)))
         fallback-schema (when db
                           (try (dbi/-schema db)
                                (catch Throwable _ nil)))
         enriched? (and db runtime-schema
                        (some #(not (contains? runtime-schema %))
                              (keys fallback-schema)))
         db (cond
              (seq relation-namespaces) db
              enriched? db
              runtime-db runtime-db
              :else db)
         p (binding [ctx/*relation-namespaces* relation-namespaces]
             (parse-fn (str inner) schema db))
         _ (params/check-cancel!)
         output-oids (parsed-output-oids p)
         resolution-oids (if (= :set-operation (:type p))
                           output-oids
                           (leaf-resolution-oids p))
         comparison-oids (if unknown-from-left? resolution-oids output-oids)
         _ (when (and expected-width (not= expected-width (count output-oids)))
             (throw (errors/pg-error
                     :syntax-error
                     {:message "subquery must return only one column"})))
         _ (when left-oids
             (check-row-output-types! op left-oids output-oids comparison-oids))
         target-oids (mapv (fn [left-oid output-oid resolution-oid]
                             (if (and unknown-from-left? left-oid (nil? resolution-oid))
                               left-oid
                               output-oid))
                           left-oids output-oids resolution-oids)
         ;; The namespaces stay bound for the EXECUTION as well, not
         ;; just the parse above. A CTE reached from here is
         ;; materialised under a synthetic namespace, and a subquery
         ;; nested one level further down runs from a closure invoked
         ;; HERE -- outside the parse -- so the mapping had already
         ;; gone and `(SELECT (SELECT id FROM y) FROM x)` answered
         ;; `relation "y" does not exist` where one level worked.
         ;; PostgreSQL scopes a CTE to its own level and every level
         ;; inside it (scanNameSpaceForCTE walks outward).
         rows (binding [ctx/*relation-namespaces* relation-namespaces]
                (run-parsed-subquery p db))]
     (if (seq target-oids)
       (mapv #(set-ops/coerce-row % target-oids) rows)
       rows))))

(defn- strict-subquery-values
  "Execute a scalar IN subquery and return every value in its output column.

   Translation errors are SQL answers and must reach the client; multiple
   rows are expected, but multiple visible columns are not."
  ([parse-fn inner schema db]
   (strict-subquery-values parse-fn inner schema db nil {}))
  ([parse-fn inner schema db left-oid]
   (strict-subquery-values parse-fn inner schema db left-oid {}))
  ([parse-fn inner schema db left-oid relation-namespaces]
   (mapv first
         (strict-subquery-rows parse-fn inner schema db
                               [left-oid] relation-namespaces))))

(defn- strict-subquery-row
  "Execute a row-valued scalar subquery with PostgreSQL cardinality rules."
  [parse-fn inner schema db left-oids relation-namespaces op]
  (let [rows (strict-subquery-rows parse-fn inner schema db left-oids
                                   relation-namespaces
                                   {:op op :unknown-from-left? false})]
    (case (count rows)
      0 (vec (repeat (count left-oids) :__null__))
      1 (first rows)
      (throw (ex-info "more than one row returned by a subquery used as an expression"
                      {:error :cardinality-violation :sqlstate "21000"})))))

(defn strict-scalar-subquery
  "Execute a scalar subquery with PostgreSQL width and cardinality rules.

   Translation and execution errors remain SQL errors. Empty results become
   the SQL NULL sentinel because nil would filter a Datalog function binding."
  ([parse-fn inner schema db]
   (strict-scalar-subquery parse-fn inner schema db {}))
  ([parse-fn inner schema db relation-namespaces]
   (let [rows (strict-subquery-rows parse-fn inner schema db nil
                                    relation-namespaces
                                    {:expected-width 1
                                     :unknown-from-left? false})]
     (case (count rows)
       0 :__null__
       1 (let [v (ffirst rows)] (if (some? v) v :__null__))
       (throw (ex-info "more than one row returned by a subquery used as an expression"
                       {:error :cardinality-violation :sqlstate "21000"}))))))

(defn- correlation-oids [ctx corr-refs]
  (reduce (fn [m [alias col]]
            (assoc-in m [alias col]
                      (source-oid ctx (Column. (Table. ^String alias) ^String col))))
          {} corr-refs))

(defn- analyze-in-subquery!
  "Analyze an IN subquery once, before scanning the outer relation.

   Outer references are SQL NULL placeholders accompanied by their declared
   OIDs. This catches missing inner columns, star-expanded arity and operator
   type errors even when the outer relation contains no rows."
  [ctx left-asts inner corr-refs]
  ;; A HAVING inside the IN subquery used to be refused here for every
  ;; shape, because the evaluator below silently ignored it -- refusing
  ;; was right while that was true. It applies it now, so only the
  ;; FROM-less shape, which cannot be executed at all, is still refused.
  (when (raw-in-subquery-having? inner)
    (throw (errors/pg-error
            :feature-not-supported
            {:message "this IN subquery requires SELECT post-processing that is not implemented"})))
  (let [parse-fn (:parse-sql ctx)
        corr-oids (correlation-oids ctx corr-refs)
        null-bindings (reduce (fn [m [alias col]]
                                (assoc-in m [alias col] :__null__))
                              {} corr-refs)
        parsed (binding [params/*from-bindings* null-bindings
                         params/*from-binding-oids* corr-oids
                         params/*lateral-outer-aliases* (set (map first corr-refs))]
                 (parse-fn (str inner) (:schema ctx) (:db ctx)))
        _ (validate-parsed-in-plan! parsed)
        output-oids (parsed-output-oids parsed)
        resolution-oids (if (= :set-operation (:type parsed))
                          output-oids
                          (leaf-resolution-oids parsed))
        left-oids (mapv #(operand-type-oid ctx %) left-asts)]
    (check-in-output-types! left-oids output-oids resolution-oids)
    parsed))

(defn- uncorrelated-in-values-var!
  "Bind an uncorrelated IN subquery's values at query execution time."
  [ctx inner]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        fallback-db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        fn-param (symbol (str "?in-subquery" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn []
                   (strict-subquery-values parse-fn inner schema fallback-db nil
                                           relation-namespaces))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx [(list fn-param) result-var])
    result-var))

(defn- uncorrelated-in-rows-var!
  "Bind all rows of an uncorrelated row-valued IN subquery at execution."
  [ctx inner left-oids]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        fallback-db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        fn-param (symbol (str "?row-in-subquery" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn []
                   (strict-subquery-rows parse-fn inner schema fallback-db left-oids
                                         relation-namespaces))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx [(list fn-param) result-var])
    result-var))

(defn- row-in-result-var!
  "Compare materialized left fields with runtime RHS rows."
  [ctx rows-var left-values not-in?]
  (let [left-values (mapv #(if (seq? %) (ctx/materialize-arg! ctx %) %) left-values)
        fn-param (symbol (str "?row-in" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn [rows & lhs]
                   (let [result (fns/sql-row-in3? rows lhs)]
                     (if not-in? (fns/sql-not3 result) result)))]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx [(apply list fn-param rows-var left-values) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(defn- correlated-in-var!
  "Bind scalar IN/NOT IN as one three-valued result per outer row."
  [ctx col inner corr-refs not-in?]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        corr-refs (vec corr-refs)
        corr-oids (correlation-oids ctx corr-refs)
        arg-vars (mapv (fn [[a c]]
                         (translate-expr ctx (Column. (Table. ^String a) ^String c)))
                       corr-refs)
        col (if (seq? col) (ctx/materialize-arg! ctx col) col)
        fn-param (symbol (str "?corr-in" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        eval-in (fn [lhs & outer-vals]
                  (let [fb (reduce (fn [m [[a c] v]] (assoc-in m [a c] v))
                                   {} (map vector corr-refs outer-vals))
                        values (binding [params/*from-bindings* fb
                                         params/*from-binding-oids* corr-oids
                                         params/*lateral-outer-aliases*
                                         (set (map first corr-refs))]
                                 (strict-subquery-values parse-fn inner schema db nil
                                                         relation-namespaces))
                        result (fns/sql-in3? values lhs)]
                    (if not-in? (fns/sql-not3 result) result)))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj eval-in)
    (ctx/add-clause! ctx [(apply list fn-param col arg-vars) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(defn- correlated-row-in-var!
  "Bind row-valued IN/NOT IN once per outer row."
  [ctx left-values left-oids inner corr-refs not-in?]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        corr-refs (vec corr-refs)
        corr-oids (correlation-oids ctx corr-refs)
        arg-vars (mapv (fn [[a c]]
                         (translate-expr ctx (Column. (Table. ^String a) ^String c)))
                       corr-refs)
        left-values (mapv #(if (seq? %) (ctx/materialize-arg! ctx %) %) left-values)
        left-width (count left-values)
        fn-param (symbol (str "?corr-row-in" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        eval-in (fn [& args]
                  (let [lhs (vec (take left-width args))
                        outer-vals (drop left-width args)
                        fb (reduce (fn [m [[a c] v]] (assoc-in m [a c] v))
                                   {} (map vector corr-refs outer-vals))
                        rows (binding [params/*from-bindings* fb
                                       params/*from-binding-oids* corr-oids
                                       params/*lateral-outer-aliases*
                                       (set (map first corr-refs))]
                               (strict-subquery-rows parse-fn inner schema db left-oids
                                                     relation-namespaces))
                        result (fns/sql-row-in3? rows lhs)]
                    (if not-in? (fns/sql-not3 result) result)))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj eval-in)
    (ctx/add-clause! ctx [(apply list fn-param (concat left-values arg-vars)) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(declare outer-from-column-ref)

(defn- resolved-outer-column-ref [ctx ^Column col]
  (let [col-name (-> col .getColumnName unquote-ident str/lower-case)]
    ;; A row scope (row-eval) is no FROM item of the statement's: the
    ;; name is its column when the statement has no FROM of its own.
    (if-let [owner (and params/*statement-row-scope-tables*
                        (row-scope-owner col-name (set params/*row-scope-aliases*)))]
      [owner col-name]
      (outer-from-column-ref ctx col col-name))))

(defn- outer-from-column-ref [ctx ^Column col col-name]
  (let [resolved (ctx/resolve-column col
                                     (:table-aliases ctx)
                                     (:default-table ctx)
                                     (:col-overrides ctx)
                                     (:derived-aliases ctx)
                                     (:ci-index ctx))
        attr (ctx/attr-of ctx resolved)
        aliases (distinct (concat (:relation-aliases (meta (:table-aliases ctx)))
                                  (keys (:table-aliases ctx))
                                  [(:default-table ctx)]))
        owners (keep (fn [alias]
                       (when alias
                         (let [qualified (Column. (Table. ^String (name alias))
                                                  ^String col-name)]
                           ;; This is an ownership probe across FROM items.
                           ;; A different relation may legitimately lack the
                           ;; column even though another one owns it.
                           (when (try
                                   (= resolved
                                      (ctx/resolve-column qualified
                                                          (:table-aliases ctx)
                                                          (:default-table ctx)
                                                          (:col-overrides ctx)
                                                          (:derived-aliases ctx)
                                                          (:ci-index ctx)))
                                   (catch clojure.lang.ExceptionInfo e
                                     (if (= :undefined-column (:error (ex-data e)))
                                       false
                                       (throw e))))
                             alias))))
                     aliases)
        owner (or (when (some #{(:default-table ctx)} owners)
                    (:default-table ctx))
                  (first owners))]
    (ctx/validate-column! ctx attr)
    (when-not owner
      (throw (errors/pg-error :undefined-column {:column col-name})))
    [(name owner) col-name]))

(defn- row-subquery-correlation-refs [ctx inner]
  (let [qualified (correlated-subquery-refs inner (outer-alias-set ctx) (ctx-level ctx))
        ;; A SELECT without FROM resolves its unqualified columns against
        ;; the outer scope. The first FROM function's arguments are also
        ;; outside the scope of its own output columns and later joins.
        outer-only (when (instance? PlainSelect inner)
                     (let [from (.getFromItem ^PlainSelect inner)]
                       (cond
                         (nil? from) (plain-select-scope-nodes inner)
                         (instance? net.sf.jsqlparser.statement.select.TableFunction from)
                         [(.getFunction ^net.sf.jsqlparser.statement.select.TableFunction from)])))
        unqualified (when (seq outer-only)
                      (into #{}
                            (keep (fn [^Column col]
                                    (when (str/blank?
                                           (some-> col .getTable .getName))
                                      (resolved-outer-column-ref ctx col))))
                            (mapcat params/ast-columns outer-only)))]
    (not-empty (into (set qualified) unqualified))))

(defn- analyze-row-comparison-subquery!
  [ctx op left-oids inner corr-refs]
  (let [corr-oids (correlation-oids ctx corr-refs)
        null-bindings (reduce (fn [m [alias col]]
                                (assoc-in m [alias col] :__null__))
                              {} corr-refs)
        parsed (binding [params/*from-bindings* null-bindings
                         params/*from-binding-oids* corr-oids
                         params/*outer-scope-aliases* (set (map first corr-refs))
                         params/*lateral-outer-aliases* (set (map first corr-refs))]
                 ((:parse-sql ctx) (str inner) (:schema ctx) (:db ctx)))
        _ (validate-parsed-in-plan! parsed)
        output-oids (parsed-output-oids parsed)]
    ;; Unlike IN, a subquery's UNKNOWN output is resolved to text before a
    ;; RowCompareExpr selects its per-field operators.
    (check-row-output-types! op left-oids output-oids output-oids)
    (doseq [[left-oid right-oid] (map vector left-oids output-oids)]
      (check-row-runtime-field-type! op left-oid right-oid))
    output-oids))

(defn- translate-row-fields [ctx asts counterpart-oids]
  (mapv (fn [ast counterpart-oid]
          (let [v (translate-expr ctx ast)]
            (if (and counterpart-oid (oid-infer/untyped-literal? ast))
              (set-ops/coerce-value v counterpart-oid)
              v)))
        asts counterpart-oids))

(defn- row-comparison-result-var!
  [ctx op left-values right-values]
  (let [width (count left-values)
        values (mapv #(if (seq? %) (ctx/materialize-arg! ctx %) %)
                     (concat left-values right-values))
        fn-param (symbol (str "?row-cmp" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn [& args]
                   (fns/sql-row-compare3 op
                                         (take width args)
                                         (drop width args)))]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx [(apply list fn-param values) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(defn- uncorrelated-row-subquery-var!
  [ctx op inner left-oids]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        fallback-db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        fn-param (symbol (str "?row-sublink" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn []
                   (strict-subquery-row parse-fn inner schema fallback-db left-oids
                                        relation-namespaces op))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx [(list fn-param) result-var])
    result-var))

(defn- row-subquery-result-var!
  [ctx op rhs-var left-values]
  (let [left-values (mapv #(if (seq? %) (ctx/materialize-arg! ctx %) %) left-values)
        fn-param (symbol (str "?row-sublink-cmp" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn [rhs & lhs] (fns/sql-row-compare3 op lhs rhs))]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx [(apply list fn-param rhs-var left-values) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(defn- correlated-row-subquery-comparison-var!
  [ctx op inner left-values left-oids corr-refs]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        corr-refs (vec corr-refs)
        corr-oids (correlation-oids ctx corr-refs)
        corr-values (mapv (fn [[alias col]]
                            (translate-expr ctx (Column. (Table. ^String alias)
                                                         ^String col)))
                          corr-refs)
        left-values (mapv #(if (seq? %) (ctx/materialize-arg! ctx %) %) left-values)
        left-width (count left-values)
        fn-param (symbol (str "?corr-row-sublink" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        evaluate (fn [& args]
                   (let [lhs (vec (take left-width args))
                         outer-values (drop left-width args)
                         bindings (reduce (fn [m [[alias col] v]]
                                            (assoc-in m [alias col] v))
                                          {} (map vector corr-refs outer-values))
                         rhs (binding [params/*from-bindings* bindings
                                       params/*from-binding-oids* corr-oids
                                       params/*outer-scope-aliases*
                                       (set (map first corr-refs))
                                       params/*lateral-outer-aliases*
                                       (set (map first corr-refs))]
                               (strict-subquery-row parse-fn inner schema db left-oids
                                                    relation-namespaces op))]
                     (fns/sql-row-compare3 op lhs rhs)))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (ctx/add-clause! ctx
                     [(apply list fn-param (concat left-values corr-values)) result-var])
    (swap! (:nullable-vars ctx) conj result-var)
    result-var))

(defn- translate-row-comparison [ctx expr]
  (let [^BinaryExpression expr expr
        op (row-comparison-op expr)
        left-asts (in-left-asts (.getLeftExpression expr))
        right (.getRightExpression expr)
        inner (when (instance? ParenthesedSelect right)
                (.getSelect ^ParenthesedSelect right))]
    (if inner
      (let [left-oids (mapv #(operand-type-oid ctx %) left-asts)
            corr-refs (row-subquery-correlation-refs ctx inner)
            right-oids (analyze-row-comparison-subquery!
                        ctx op left-oids inner corr-refs)
            left-values (translate-row-fields ctx left-asts right-oids)]
        (if (seq corr-refs)
          (correlated-row-subquery-comparison-var!
           ctx op inner left-values left-oids corr-refs)
          (let [rhs-var (uncorrelated-row-subquery-var! ctx op inner left-oids)]
            (row-subquery-result-var! ctx op rhs-var left-values))))
      (let [right-asts (in-left-asts right)]
        (when-not (= (count left-asts) (count right-asts))
          (throw (errors/pg-error
                  :syntax-error
                  {:message "unequal number of entries in row expressions"})))
        (let [left-oids (mapv #(operand-type-oid ctx %) left-asts)
              right-oids (mapv #(operand-type-oid ctx %) right-asts)]
          (doseq [[left-oid right-oid] (map vector left-oids right-oids)]
            (check-row-runtime-field-type! op left-oid right-oid))
          (row-comparison-result-var!
           ctx op
           (translate-row-fields ctx left-asts right-oids)
           (translate-row-fields ctx right-asts left-oids)))))))

(defn- analyze-exists-subquery!
  "Validate a correlated EXISTS body before the outer relation is scanned."
  [ctx inner corr-refs]
  (let [corr-oids (correlation-oids ctx corr-refs)
        null-bindings (reduce (fn [m [alias col]]
                                (assoc-in m [alias col] :__null__))
                              {} corr-refs)
        parsed (binding [params/*from-bindings* null-bindings
                         params/*from-binding-oids* corr-oids
                         params/*lateral-outer-aliases* (set (map first corr-refs))]
                 ((:parse-sql ctx) (str inner) (:schema ctx) (:db ctx)))]
    (throw-subquery-error! parsed)
    (validate-parsed-in-plan! parsed)))

(defn- analyze-scalar-subquery!
  "Validate scalar width and executable stages before scanning an outer row."
  [ctx inner corr-refs]
  (let [corr-oids (correlation-oids ctx corr-refs)
        null-bindings (reduce (fn [m [alias col]]
                                (assoc-in m [alias col] :__null__))
                              {} corr-refs)
        parsed (binding [params/*from-bindings* null-bindings
                         params/*from-binding-oids* corr-oids
                         params/*outer-scope-aliases* (set (map first corr-refs))
                         params/*lateral-outer-aliases* (set (map first corr-refs))]
                 ((:parse-sql ctx) (str inner) (:schema ctx) (:db ctx)))]
    (throw-subquery-error! parsed)
    (validate-parsed-in-plan! parsed)
    (when (not= 1 (count (parsed-output-oids parsed)))
      (throw (errors/pg-error
              :syntax-error
              {:message "subquery must return only one column"})))
    parsed))

(defn- reject-stateful-array-subquery! [inner]
  (let [selects (cons inner (nested-selects-in inner))]
    (when (some (fn [node]
                  (let [expressions (cond
                                      (instance? PlainSelect node)
                                      (plain-select-scope-nodes node)
                                      (instance? Values node) (.getExpressions ^Values node))]
                    (some #(some (fn [fname] (= "nextval" (resolution-name fname)))
                                 (params/ast-function-names %))
                          expressions)))
                selects)
      (throw (errors/pg-error :feature-not-supported
                              {:feature "stateful ARRAY subquery projection"})))))

(defn scalar-subquery-output-oid
  "Analyze a scalar subquery and return its sole PostgreSQL output OID.

   This is the callback seam used by oid-infer: the generic AST walker does
   not know SQL scopes, while this namespace can validate correlated names,
   scalar width and set-operation common types against the active context."
  [ctx expr]
  (let [inner (loop [node expr]
                (if (instance? ParenthesedSelect node)
                  (recur (.getSelect ^ParenthesedSelect node))
                  node))
        values-rows (when (instance? Values inner)
                      (let [raw (vec (.getExpressions ^Values inner))]
                        (if (and (seq raw)
                                 (instance? ParenthesedExpressionList (first raw)))
                          (mapv #(vec ^ParenthesedExpressionList %) raw)
                          [raw])))]
    (if values-rows
      (let [row (first values-rows)]
        (when (not= 1 (count row))
          (throw (errors/pg-error
                  :syntax-error
                  {:message "subquery must return only one column"})))
        (oid-infer/expr-oid (first row) (oid-env ctx)))
      (let [corr-refs (when (and (:db ctx) (:parse-sql ctx))
                        (seq (row-subquery-correlation-refs ctx inner)))
            parsed (analyze-scalar-subquery! ctx inner corr-refs)]
        (first (parsed-output-oids parsed))))))

(defn array-subquery-output-oid
  "Analyze ARRAY's single output column without evaluating its rows."
  [ctx expr]
  (let [inner (loop [node expr]
                (if (instance? ParenthesedSelect node)
                  (recur (.getSelect ^ParenthesedSelect node))
                  node))
        _ (reject-stateful-array-subquery! inner)
        output-oid (scalar-subquery-output-oid ctx inner)
        element-oid (get types/array-oid->element-oid output-oid output-oid)
        array-oid (if (contains? types/array-oid->element-oid output-oid)
                    output-oid
                    (get types/element-oid->array-oid output-oid))]
    (when-not (and array-oid (contains? types/oid->elem-kw element-oid))
      (throw (errors/pg-error :feature-not-supported
                              {:feature "ARRAY subquery element type"})))
    array-oid))

(defn- statement-clock
  "The SQL value functions over the transaction's time, read in the session
   zone `zone` (captured at translation, and part of the plan-cache key):
   current_timestamp is the instant; current_time the wall clock with the
   zone's offset at that instant; localtimestamp and localtime the wall
   clock; current_date its day. `precision` rounds the fraction, as
   `localtime(3)` does.

   These read the clock in UTC, whatever TimeZone said: under
   America/Los_Angeles `localtime` was seven hours ahead, `current_date`
   was TOMORROW every evening, and `now()::time::text = localtime::text`
   -- the regression suite's own check that the two agree -- was false
   once the cast honoured the zone and the value functions did not."
  [kind precision zone]
  (let [^java.util.Date st (params/transaction-time)
        instant (.toInstant st)
        p (long (min 6 (max 0 (or precision 6))))
        factor (long (Math/pow 10 (- 9 p)))
        ;; ROUNDED, half up, as AdjustTimestampForTypmod does --
        ;; `localtimestamp(0)` at 12:00:00.7 is 12:00:01, the same as
        ;; `now()::timestamp(0)`.
        instant (let [i (.plusNanos instant (quot factor 2))]
                  (.with i java.time.temporal.ChronoField/NANO_OF_SECOND
                         (* (quot (.getNano i) factor) factor)))
        zdt (.atZone instant ^java.time.ZoneId (or zone java.time.ZoneOffset/UTC))]
    (case kind
      "current_timestamp" (java.sql.Timestamp/from instant)
      "current_time" (.toOffsetTime (.toOffsetDateTime zdt))
      "localtimestamp" (.toLocalDateTime zdt)
      "localtime" (.toLocalTime zdt)
      "current_date" (.toLocalDate zdt))))

(defn- catalog-def-lookup!
  "Bind `result-var` to the pre-rendered definition the catalog holds for
   `oid` -- pg_get_indexdef / pg_get_constraintdef / pg_get_triggerdef --
   or to NULL when it holds none.

   These were inner joins against the catalog, so a NULL oid or one the
   catalog does not name REMOVED THE ROW, where PostgreSQL answers NULL.
   psql's \\d lists a table's indexes with
   `pg_get_constraintdef(con.oid)` over a LEFT JOIN to pg_constraint, and
   a plain index has no constraint: every index vanished from the
   listing, and `SELECT pg_get_constraintdef(NULL::oid)` returned no row
   at all. The two-armed `or-join` keeps the row either way. The variable
   names are fresh per call, so two lookups in one statement cannot
   capture each other's."
  [ctx oid key-attr def-attr result-var]
  (let [n (swap! (:var-counter ctx) inc)
        a (symbol (str "?def-oid" n))
        e (symbol (str "?def-e" n))
        e2 (symbol (str "?def-e2-" n))]
    (swap! (:where-clauses ctx) conj [(list 'identity oid) a])
    (swap! (:where-clauses ctx) conj
           (list 'or-join [a result-var]
                 (list 'and [e key-attr a] [e def-attr result-var])
                 (list 'and (list 'not-join [a] [e2 key-attr a] [e2 def-attr '_])
                       [(list 'ground :__null__) result-var])))
    result-var))

(defn- assignment-source-type!
  [ctx expression target-oid description]
  (when (and (not (oid-infer/untyped-literal? expression))
             (not (pgs/assignment-cast-exists? (:db ctx) (source-oid ctx expression) target-oid)))
    (throw (ex-info (str description " has an incompatible expression type")
                    {:error :datatype-mismatch :sqlstate "42804"}))))

(defn- translate-assignment-program!
  "Compile an owned assignment expression using the existing lazy SQL forms.
   The cached function owns metadata only; each invocation captures that row's
   actual bindings in a fresh marker resolved after row selection."
  [ctx {:keys [base-expr operations column-oid decode-base
               check-subscripts! assign] :as program}]
  (let [base-form (translate-deferred-form ctx #(translate-expr ctx base-expr))
        compiled
        (mapv (fn [operation]
                (let [expected (assignment-target/value-oid operation column-oid)
                      _ (when-not expected
                          (throw (errors/pg-error :feature-not-supported
                                                  {:feature "assignment to this subscripted type"})))
                      bounds (assignment-target/bound-expressions operation)]
                  (doseq [{:keys [expression]} bounds]
                    (assignment-source-type! ctx expression types/oid-int4 "array subscript"))
                  (assignment-source-type! ctx (:value-expr operation) expected "array assignment")
                  (assoc operation
                         :bound-forms
                         (mapv (fn [{:keys [path expression]}]
                                 {:path path :form (translate-deferred-form
                                                    ctx #(translate-expr ctx expression))})
                               bounds)
                         :value-form (translate-deferred-form
                                      ctx #(translate-expr ctx (:value-expr operation))))))
              operations)
        forms (cons base-form (mapcat (fn [operation]
                                        (cons (:value-form operation)
                                              (map :form (:bound-forms operation))))
                                      compiled))
        variables (vec (ctx/collect-vars forms))
        fn-param (symbol (str "?assignment-program-" (swap! (:var-counter ctx) inc)))
        out-var (ctx/fresh-var! ctx)
        build-marker
        (fn [& values]
          (let [bindings (zipmap variables values)]
            {:fn :assignment
             :assignment-fn
             (fn [resolve-value]
               (let [evaluate #(resolve-value (interpret-form % bindings))
                     initial (decode-base (evaluate base-form))]
                 (reduce
                  (fn [container {:keys [bound-forms value-form coerce-value] :as operation}]
                    (params/check-cancel!)
                    (let [evaluated
                          (reduce (fn [operation {:keys [path form]}]
                                    (params/check-cancel!)
                                    (let [value (evaluate form)
                                          value (when-not (or (nil? value) (= :__null__ value))
                                                  (sql-cast/cast-scalar value "int4" {:explicit? false}))]
                                      (assoc-in operation path value)))
                                  operation bound-forms)
                          path (:dimensions evaluated)]
                      (check-subscripts! path)
                      (let [rhs (evaluate value-form)
                            rhs (when-not (= :__null__ rhs) rhs)
                            coerced (coerce-value rhs)]
                        (assign container (:elem-type program) path coerced))))
                  initial compiled)))}))
        form (apply list fn-param variables)]
    (ctx/make-columns-optional! ctx variables)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj build-marker)
    (if ctx/*defer-expression-materialization*
      form
      (do (ctx/add-clause! ctx [form out-var]) out-var))))

(defn- subquery-array
  "Accumulate one-column rows, retaining nested array dimensions and bounds."
  [output-oid rows]
  (let [nested? (contains? types/array-oid->element-oid output-oid)
        element-oid (get types/array-oid->element-oid output-oid output-oid)
        element-type (or (get types/oid->elem-kw element-oid)
                         (throw (errors/pg-error
                                 :feature-not-supported
                                 {:feature "ARRAY subquery element type"})))
        values (mapv (fn [row] (let [v (first row)] (when-not (= :__null__ v) v))) rows)]
    (when (some params/call-marker? (tree-seq coll? seq values))
      (throw (errors/pg-error :feature-not-supported
                              {:feature "stateful ARRAY subquery projection"})))
    (if (and nested? (seq values))
      (let [arrays (mapv (fn [v]
                           (when (nil? v)
                             (throw (ex-info "cannot accumulate null arrays"
                                             {:sqlstate "22004"})))
                           (let [arr (coerce-pg-array v element-type)]
                             (when (or (nil? arr) (empty? (:elements arr)))
                               (throw (ex-info "cannot accumulate empty arrays"
                                               {:sqlstate "2202E"})))
                             arr))
                         values)
            first-array (first arrays)]
        (when-not (every? #(= (select-keys first-array [:dims :lbounds])
                              (select-keys % [:dims :lbounds])) arrays)
          (throw (ex-info "cannot accumulate arrays of different dimensionality"
                          {:sqlstate "2202E"})))
        (pg-arr/array element-type (mapv :elements arrays)
                      (into [(count arrays)] (:dims first-array))
                      (into [1] (:lbounds first-array))))
      (pg-arr/array element-type values))))

(defn- subquery-key-set [parse-fn inner schema db namespaces]
  (into #{} (remove fns/sql-null?)
        (strict-subquery-values parse-fn inner schema db nil namespaces)))

(defn- uncorrelated-subquery-var!
  "Bind an uncorrelated subquery expression once per statement execution."
  [ctx inner evaluate-subquery]
  (let [parse-fn (:parse-sql ctx)
        schema (:schema ctx)
        fallback-db (:db ctx)
        relation-namespaces ctx/*relation-namespaces*
        fn-param (symbol (str "?scalar-subquery" (swap! (:var-counter ctx) inc)))
        result-var (ctx/fresh-var! ctx)
        cache-key (Object.)
        evaluate (fn []
                   (if-let [cache params/*scalar-subquery-cache*]
                     (if (contains? @cache cache-key)
                       (get @cache cache-key)
                       (let [value (evaluate-subquery
                                    parse-fn inner schema fallback-db relation-namespaces)]
                         (swap! cache assoc cache-key value)
                         value))
                     (evaluate-subquery
                      parse-fn inner schema fallback-db relation-namespaces)))
        form (list fn-param)]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj evaluate)
    (if ctx/*defer-expression-materialization*
      form
      (do
        (ctx/add-clause! ctx [form result-var])
        (swap! (:nullable-vars ctx) conj result-var)
        result-var))))

(defn- correlated-subquery-var!
  "Bind a subquery expression per outer row, with typed outer references.
   The entity token keeps equal values on distinct outer entities separate."
  [ctx inner corr-refs evaluate-subquery]
  (let [parse-fn (:parse-sql ctx)
        schema   (:schema ctx)
        db       (:db ctx)
        inner-sql (str inner)
        corr-refs (vec corr-refs)
        corr-oids (correlation-oids ctx corr-refs)
        ;; Through translate-expr, so the outer column resolves exactly as
        ;; it would anywhere else in the statement -- aliases, ref columns
        ;; and the nullable-var bookkeeping included.
        arg-vars (mapv (fn [[a c]]
                         (translate-expr
                          ctx
                          (net.sf.jsqlparser.schema.Column.
                           (net.sf.jsqlparser.schema.Table. ^String a)
                           ^String c)))
                       corr-refs)
        ;; Datahike may memoize a function binding by its argument tuple.
        ;; PostgreSQL rescans a correlated volatile subplan for every
        ;; physical outer row, even when two rows carry equal correlation
        ;; values. Thread the outer entity id as an ignored identity token.
        row-token (when-let [alias (:default-table ctx)]
                    (ctx/entity-var! ctx alias))
        call-args (cond-> arg-vars row-token (conj row-token))
        out-var  (ctx/fresh-var! ctx)
        fn-param (symbol (str "?corr-scalar" (swap! (:var-counter ctx) inc)))
        f (fn [& all-vals]
            (let [outer-vals (take (count corr-refs) all-vals)
                  fb (reduce (fn [m [[a c] v]] (assoc-in m [a c] v))
                             {} (map vector corr-refs outer-vals))]
              (binding [params/*from-bindings* fb
                        params/*from-binding-oids* corr-oids
                        params/*outer-scope-aliases* (set (map first corr-refs))
                        ;; Without it the inner translator reads `t2.id =
                        ;; ft.id` as an implicit JOIN against the relation
                        ;; `ft` and adds ft to the inner FROM -- the
                        ;; correlation predicate dissolves and every outer
                        ;; row gets the same uncorrelated answer.
                        params/*lateral-outer-aliases* (set (map first corr-refs))]
                (evaluate-subquery parse-fn inner-sql schema db
                                   ctx/*relation-namespaces*))))]
    (reset! (:runtime-subqueries? ctx) true)
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj f)
    (let [form (apply list fn-param call-args)]
      (if ctx/*defer-expression-materialization*
        form
        (do
          (ctx/add-clause! ctx [form out-var])
          ;; It can be NULL, so comparisons against it need the three-valued
          ;; guard every other nullable value gets.
          (swap! (:nullable-vars ctx) conj out-var)
          out-var)))))

(defn tableoid-ref?
  [expr]
  (and (instance? Column expr)
       (nil? (.getArrayConstructor ^Column expr))
       (= "tableoid" (str/lower-case (params/unquote-ident (.getColumnName ^Column expr))))))

(defn- translate-tableoid
  "The `tableoid` system column: the pg_class OID of the relation a row
   comes from. Partition parents read the OID from each projected leaf row.
   Every table has it and no user
   column may take the name, so it never competes with ordinary resolution.
   Unqualified, it needs exactly one relation in scope (42702 otherwise).
   Derived relations, CTEs and views have none (42703)."
  [ctx ^Column expr]
  (let [aliases (:table-aliases ctx)
        tbl (.getTable expr)
        alias (if tbl
                (params/unquote-ident (.getName ^Table tbl))
                (let [occurrences (or (seq (:relation-aliases (meta aliases)))
                                      (seq (distinct (vals aliases)))
                                      (some-> (:default-table ctx) vector))]
                  (when (> (count occurrences) 1)
                    (params/ambiguous-column! "tableoid"))
                  (first occurrences)))
        relation (if tbl (get aliases alias) (get aliases alias alias))
        partition-scan? (contains? (:partition-scan-aliases ctx) alias)
        oid (when (and relation (not (contains? (set (:derived-aliases ctx)) relation)))
              (or (get catalog-objects/catalog-relation-oids relation)
                  (some-> (:db ctx) (pgs/storage-table-oid relation))))
        evar (get @(:entity-vars ctx) alias)]
    (when-not (or oid partition-scan?)
      (throw (errors/pg-error :undefined-column {:column "tableoid"})))
    (cond
      partition-scan? (ctx/col-var! ctx [:aliased alias pgs/partition-scan-tableoid])
      (seq (ctx/inheritance-branches ctx alias)) (ctx/inherited-tableoid! ctx alias)
      (and (contains? @(:left-join-evars ctx) evar)
           (not= alias (:join-condition-right-alias ctx)))
      ;; A null-extended row has no tableoid. The current ON condition
      ;; considers only actual rows of its right relation.
      (let [arg (symbol (str "?tableoid-" (swap! (:var-counter ctx) inc)))
            result (ctx/fresh-var! ctx)]
        (swap! (:in-params ctx) conj arg)
        (swap! (:in-args ctx) conj #(if (fns/sql-null? %) :__null__ oid))
        (swap! (:nullable-vars ctx) conj result)
        (ctx/add-clause! ctx [(list arg evar) result])
        result)
      :else oid)))

(defn column-value!
  "Return a column's SQL value variable. Most Datahike scalar values are
   already their SQL representation. NUMERIC specials use reserved
   BigDecimals at rest, while bit/varbit use canonical digit strings; both
   are decoded at this boundary. Join planning and literal equality can still
   bind the raw datom directly through col-var!."
  [ctx resolved]
  (let [raw (ctx/col-var! ctx resolved)
        attr (ctx/attr-of ctx resolved)
        attr-schema (get (:schema ctx) attr)
        pg-type (or (:pg/type attr-schema)
                    (params/pg-type-of-attr (:db ctx) attr))
        decode-fn (cond
                    (= :db.type/bigdec (:db/valueType attr-schema))
                    types/numeric-storage->value

                    (types/precise-timestamp-column? (:db/valueType attr-schema) pg-type)
                    (partial sql-cast/timestamp-storage->value pg-type)

                    (contains? #{"bit" "varbit"} pg-type)
                    (fn [v]
                      (if (string? v)
                        (pg-bits/parse-bit-literal v (= "varbit" pg-type))
                        v))

                    :else nil)]
    (if decode-fn
      (let [decode-param (symbol (str "?column-decode" (swap! (:var-counter ctx) inc)))
            decoded (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) raw)]
        (swap! (:in-params ctx) conj decode-param)
        (swap! (:in-args ctx) conj decode-fn)
        (ctx/add-clause! ctx [(list decode-param raw) decoded])
        decoded)
      raw)))

(defn- precise-timestamp-column? [ctx expr]
  (and (instance? Column expr)
       (types/precise-timestamp-column? (column-vtype ctx expr) (column-pg-type ctx expr))))

(defn- time-of-day-oid? [oid]
  (contains? #{types/oid-time types/oid-timetz} oid))

(defn- column-storage-value
  "Encode a typed SQL value for direct binding against a stored datom."
  [ctx resolved v]
  (let [attr (ctx/attr-of ctx resolved)
        attr-schema (get (:schema ctx) attr)
        pg-type (or (:pg/type attr-schema) (params/pg-type-of-attr (:db ctx) attr))]
    (cond
      (= :db.type/bigdec (:db/valueType attr-schema)) (types/numeric-value->storage v)
      (types/precise-timestamp-column? (:db/valueType attr-schema) pg-type)
      (sql-cast/timestamp-value->storage pg-type nil v)
      (and (some? v) (not= :__null__ v) (#{"time" "timetz"} pg-type))
      (types/->pg-text (sql-cast/cast-scalar v pg-type {}) (types/pg-name->oid pg-type))
      :else v)))

(defn- session-value-expr!
  "Lower a bare SQL session value to a zero-argument Datalog input fn.
   Capture the session atom now so prepared statements observe later
   changes: a Datalog function runs outside the connection's dynamic
   scope (another thread), so it cannot read the executing session. The
   plan therefore belongs to this session alone -- see
   params/session-dependent!, which keeps it out of the shared cache."
  [ctx prefix value-fn]
  (let [_ (params/session-dependent!)
        result-var (ctx/fresh-var! ctx)
        fn-param (symbol (str "?" prefix (swap! (:var-counter ctx) inc)))
        state params/*session-state*
        impl-fn (fn [] (or (value-fn state) :__null__))]
    (swap! (:in-params ctx) conj fn-param)
    (swap! (:in-args ctx) conj impl-fn)
    (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
    result-var))

(defn- bare-session-value-column? [expr]
  (and (instance? Column expr)
       (nil? (.getTable ^Column expr))
       (contains? #{"current_schema" "current_catalog"
                    "current_user" "session_user" "user" "system_user"
                    "localtime" "localtimestamp"}
                  (str/lower-case (.getColumnName ^Column expr)))))

(defn- resolves-at-this-level?
  "Does an unqualified column name resolve against the CURRENT query
   level's own FROM items?"
  [ctx ^Column col-expr]
  (try
    (let [resolved (ctx/resolve-column
                    col-expr (:table-aliases ctx)
                    (:default-table ctx)
                    (:col-overrides ctx)
                    (:derived-aliases ctx) (:ci-index ctx))
          attr (ctx/attr-of ctx resolved)]
      (boolean (and attr (contains? (:schema ctx) attr))))
    (catch Exception _ false)))

(defn column-binding
  "`[:bound value]` when `col-expr` denotes a value supplied through
   *from-bindings* rather than a column of this level's relations, else
   nil. Raises 42702 for a reference PostgreSQL finds ambiguous.

   PostgreSQL's `colNameToVar` (parse_relation.c) searches the innermost
   level first and stops at the first level with a match; ambiguity is
   only raised WITHIN a level. So:

     - a qualified reference whose qualifier is bound is the binding;
     - an unqualified name exposed by an UPDATE's FROM items
       (*from-source-aliases*) shares the target's level -- matching
       both is ambiguous;
     - an unqualified name exposed by an OUTER row (*outer-scope-aliases*)
       is used only when this level has no such column.

   One resolver for every consumer. The WHERE equality fast paths used to
   bind a qualified outer column as though it named a relation --
   `(SELECT v FROM c WHERE t.id = 1)` compiled to \"some row of t has id
   1\" -- because they ran before this substitution was ever consulted."
  [ctx ^Column col-expr]
  (when params/*from-bindings*
    (let [tbl (.getTable col-expr)
          tbl-name (when tbl (unquote-ident (.getName ^Table tbl)))
          col-name (unquote-ident (.getColumnName col-expr))]
      (if tbl-name
        (when (contains? params/*from-bindings* tbl-name)
          ;; A row scope binds every column it has: a name it lacks is
          ;; no column, not a NULL.
          (when (and (contains? params/*row-scope-aliases* tbl-name)
                     (not (contains? (get params/*from-bindings* tbl-name) col-name)))
            (throw (ex-info (str "column " tbl-name "." col-name " does not exist")
                            {:error :undefined-column :sqlstate "42703" :column col-name})))
          [:bound (get-in params/*from-bindings* [tbl-name col-name])])
        (let [same (when (seq params/*from-source-aliases*)
                     (params/binding-column-owners params/*from-bindings* col-name
                                                   params/*from-source-aliases*))
              ;; Row scopes share one level (ON CONFLICT's target and
              ;; `excluded`): a name both have is ambiguous.
              row-owners (when (seq params/*row-scope-aliases*)
                           (params/binding-column-owners
                            params/*from-bindings* col-name params/*row-scope-aliases*))
              here? (delay (resolves-at-this-level? ctx col-expr))]
          (cond
            ;; A row scope's column: the row's own value at the statement
            ;; the scope belongs to; from a subquery, an outer reference
            ;; used only when the subquery's relations lack the name.
            (and (seq row-owners) (or params/*statement-row-scope-tables* (not @here?)))
            (if (next row-owners)
              (params/ambiguous-column! col-name)
              [:bound (get-in params/*from-bindings* [(first row-owners) col-name])])

            (> (count same) 1) (params/ambiguous-column! col-name)
            (and (= 1 (count same)) @here?) (params/ambiguous-column! col-name)
            (= 1 (count same))
            [:bound (get-in params/*from-bindings* [(first same) col-name])]

            (and (seq params/*outer-scope-aliases*) (not @here?))
            (let [outer (params/binding-column-owners
                         params/*from-bindings* col-name params/*outer-scope-aliases*)]
              (cond
                (> (count outer) 1) (params/ambiguous-column! col-name)
                (= 1 (count outer))
                [:bound (get-in params/*from-bindings* [(first outer) col-name])]
                :else nil))

            :else nil))))))

(defn- param-value
  "The value of parameter `idx`: the bound value when parameters are
   bound at translation, else the parameter's query variable, registered
   once, with a ParamRef in :in-args for Bind (or a row) to fill."
  [ctx idx]
  (if-let [bound params/*bound-params*]
    (nth bound (dec (long idx)))
    (let [holders (:param-placeholders ctx)]
      (if-let [existing (get @holders idx)]
        existing
        (let [v (symbol (str "?p" idx))]
          (swap! holders assoc idx v)
          (swap! (:in-params ctx) conj v)
          (swap! (:in-args ctx) conj (params/->ParamRef idx))
          v)))))

(defn- exists-constant
  "For EXISTS over `inner` as a value: true or false when the answer
   does not depend on the rows (an ungrouped aggregate yields exactly one
   row, LIMIT 0 none), nil when the probe `SELECT true ... LIMIT 1` over
   the same WITH/FROM/WHERE/grouping/OFFSET decides it. Raises 0A000 for
   the shapes the probe cannot stand in for -- FETCH, a LIMIT that is not
   a literal, a set-returning select list, HAVING without GROUP BY --
   rather than answer them wrongly."
  [^PlainSelect inner]
  (let [unsupported #(throw (ex-info (str "EXISTS over a subquery with " % " as a value is not supported")
                                     {:error :feature-not-supported :sqlstate "0A000"}))
        items-fns (into #{} (comp (mapcat #(params/ast-function-names (.getExpression ^SelectItem %)))
                                  (map #(peek (str/split % #"[.]"))))
                        (.getSelectItems inner))
        limit (.getLimit inner)
        row-count (some-> limit .getRowCount)]
    (cond
      (.getFetch inner) (unsupported "FETCH")
      (some #{"generate_series" "unnest"} items-fns) (unsupported "a set-returning select list")
      (and row-count (not (instance? LongValue row-count))
           (not (instance? NullValue row-count)))
      (unsupported "a computed LIMIT")
      (and (instance? LongValue row-count) (zero? (.getValue ^LongValue row-count))) false
      (and (nil? (.getGroupBy inner)) (some fns/aggregate-function? items-fns))
      (if (.getHaving inner) (unsupported "HAVING without GROUP BY") true)
      (and (nil? (.getGroupBy inner)) (.getHaving inner)) (unsupported "HAVING without GROUP BY")
      :else nil)))

(defn translate-expr
  "Translate a JSqlParser Expression to a value, variable, or predicate form.
   Returns a Datalog-compatible value or variable symbol."
  [ctx expr]
  (cond
    (and (instance? Column expr)
         (= "current_schema" (.getColumnName ^Column expr))
         (nil? (.getTable ^Column expr)))
    (session-value-expr! ctx "cur-sch" #(first (session-schema-path ctx %)))

    ;; CURRENT_CATALOG is the bare SQL-value spelling paired with
    ;; current_database(). Generic expressions need both operands; the
    ;; sole-projection classifier still supplies the real connection name.
    (and (instance? Column expr)
         (= "current_catalog" (str/lower-case (.getColumnName ^Column expr)))
         (nil? (.getTable ^Column expr)))
    (session-value-expr! ctx "cur-cat"
                         (fn [state]
                           (or (some-> state deref :db-name) "datahike")))

    ;; current_user / session_user / user / system_user as bare
    ;; identifiers (PG keywords; JSqlParser surfaces them as Column).
    ;; All collapse to the static handler role.
    (and (instance? Column expr)
         (nil? (.getTable ^Column expr))
         (contains? #{"current_user" "session_user" "user" "system_user"}
                    (str/lower-case (.getColumnName ^Column expr))))
    types/pg-role-name

    ;; JSqlParser surfaces bare LOCALTIME / LOCALTIMESTAMP as unqualified
    ;; Columns even though SQL defines them as value functions. This must
    ;; precede the general Column branch below.
    (and (instance? Column expr)
         (nil? (.getTable ^Column expr))
         (contains? #{"localtime" "localtimestamp"}
                    (str/lower-case (.getColumnName ^Column expr))))
    (let [key-str (str/lower-case (.getColumnName ^Column expr))
          result-var (ctx/fresh-var! ctx)
          fn-param (symbol (str "?sql-local-time" (swap! (:var-counter ctx) inc)))
          zone types/*time-zone*
          value-fn (fn [] (statement-clock key-str nil zone))]
      (swap! (:in-params ctx) conj fn-param)
      (swap! (:in-args ctx) conj value-fn)
      (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
      result-var)

    (tableoid-ref? expr)
    (translate-tableoid ctx expr)

    ;; A bare identifier naming a table in scope is a PostgreSQL
    ;; WHOLE-ROW REFERENCE: `SELECT t FROM t` yields the composite
    ;; `(1,a)`, not NULL. `relation-in-scope?` already stopped this from
    ;; raising 42703, but nothing then produced a value, so it bound
    ;; nothing and read as NULL — and `to_json(t)` / `json_agg(t)`
    ;; inherited that silently.
    (whole-row-ref-alias ctx expr)
    (translate-whole-row-ref ctx (whole-row-ref-alias ctx expr))

    (instance? Column expr)
    (let [^Column col-expr expr
          ;; JSqlParser parses `xs[2]` as a Column with a side-channel
          ;; `ArrayConstructor` carrying the indices: `(.getColumnName)`
          ;; returns the bare name `xs`; `(.getArrayConstructor)` is the
          ;; `[2]` part. For deeper chains like `xs[2][3]`, JSqlParser
          ;; emits `ArrayExpression(Column[xs[2]], 3)` — handled by the
          ;; ArrayExpression branch above. We only need to recognise
          ;; the single-bracket Column-with-ArrayConstructor case here
          ;; so users can write `WHERE xs[2] = 20` or `SELECT xs[2]`.
          ac (.getArrayConstructor col-expr)
          tbl (.getTable col-expr)
          bound (column-binding ctx col-expr)]
      (cond
        ;; Inside an inlined `LANGUAGE sql` body a bare name is the
        ;; function's parameter. Nothing else is in scope for a body with
        ;; no FROM, and PostgreSQL resolves the parameter first in any
        ;; case (a name that is also a column of a FROM'd table is its
        ;; own error, "column reference is ambiguous").
        (and params/*sql-fn-args* (nil? ac) (nil? tbl)
             (contains? params/*sql-fn-args*
                        (str/lower-case (unquote-ident (.getColumnName col-expr)))))
        (get params/*sql-fn-args*
             (str/lower-case (unquote-ident (.getColumnName col-expr))))

        ;; A row-scope column (row-eval: RETURNING, CHECK, ON CONFLICT) is
        ;; bound to a placeholder, filled per row: the parameter's var.
        (and bound (nil? ac))
        (let [v (second bound)]
          (if (params/param-ref? v) (param-value ctx (:idx v)) v))

        (some? ac)
        (translate-array-read! ctx col-expr)

        ;; No FROM at all: nothing for a column to belong to. An outer
        ;; row's column was resolved above (`bound`); anything else is
        ;; PostgreSQL's 42703 / 42P01. It used to resolve against the
        ;; whole schema -- `SELECT foo` answered no rows, and `SELECT t.x`
        ;; quietly added t to the query (the long-gone add_missing_from).
        (and (nil? (:default-table ctx)) (empty? (:table-aliases ctx)))
        (let [col (unquote-ident (.getColumnName col-expr))]
          (if tbl
            (throw (ex-info (str (if (some #{(unquote-ident (.getName ^Table tbl))}
                                           (vals params/*statement-row-scope-tables*))
                                   ;; The row's table, visible only under its alias.
                                   "invalid reference to FROM-clause entry for table \""
                                   "missing FROM-clause entry for table \"")
                                 (unquote-ident (.getName ^Table tbl)) "\"")
                            {:error :undefined-table :sqlstate "42P01"
                             :table (unquote-ident (.getName ^Table tbl))}))
            (throw (ex-info (str "column \"" col "\" does not exist")
                            {:error :undefined-column :sqlstate "42703" :column col}))))

        :else
        (let [resolved (ctx/resolve-column expr
                                           (:table-aliases ctx)
                                           (:default-table ctx)
                                           (:col-overrides ctx)
                                           (:derived-aliases ctx) (:ci-index ctx))]
          (column-value! ctx resolved))))

    (instance? AllColumns expr)
    :*

    (instance? LongValue expr)
    (.getValue ^LongValue expr)

    ;; An unadorned decimal literal is `numeric` in PostgreSQL, not
    ;; float8 -- `SELECT 0.1 + 0.2` is 0.3, not 0.30000000000000004, and
    ;; `SELECT 1.10` keeps its trailing zero. `.getValue` has already
    ;; gone through a double and lost both the exactness and the scale,
    ;; so the literal is rebuilt from the ORIGINAL TOKEN, which
    ;; JSqlParser preserves in the node's string form.
    (instance? DoubleValue expr)
    (let [v (types/decimal-literal expr (.getValue ^DoubleValue expr))]
      ;; Clojure's numeric `hasheq` calls BigDecimal.stripTrailingZeros.
      ;; For a valid PostgreSQL value such as 4e131071, that repeatedly
      ;; divides a 131072-digit BigInteger while Datahike hashes the query
      ;; form, turning a constant SELECT into minutes of CPU on JDK 21.
      ;; Keep unusually wide literals out of the query form and pass them
      ;; through Datalog's ordinary scalar-input boundary instead. This does
      ;; not change the BigDecimal value or its display scale, and leaves
      ;; normal literals embedded for the usual small-query fast path.
      (if (and (instance? java.math.BigDecimal v)
               (> (.precision ^java.math.BigDecimal v)
                  max-inline-numeric-precision))
        (let [p (symbol (str "?wide-numeric" (swap! (:var-counter ctx) inc)))]
          (swap! (:in-params ctx) conj p)
          (swap! (:in-args ctx) conj v)
          p)
        v))

    ;; Bit-string literals — MUST precede the plain StringValue branch,
    ;; which JSqlParser also uses for `B'1001000'` (prefix "B").
    ;;
    ;; `B'…'` and `X'…'` are the SQL standard's bit-string literals and
    ;; PG types both as `bit` (1560), not text: `SELECT B'1001000'`
    ;; describes as bit and `pg_typeof` answers `bit` (issue #28).
    ;; Without this they reached the client as a bare String, i.e. text
    ;; (25), losing the width that makes bit comparison and ordering
    ;; correct. Everything downstream — width coercion, ordering,
    ;; `length()`, the 1560/1562 OID — already understands PgBit; only
    ;; the literal was missing.
    (pg-bits/bit-string-literal? expr)
    (pg-bits/bit-string-literal-value expr)

    (instance? StringValue expr)
    (string-value-text ^StringValue expr)

    (instance? NullValue expr)
    nil

    (instance? BooleanValue expr)
    (.getValue ^BooleanValue expr)

    ;; ARRAY[…] as a projection value. Element type inferred from the
    ;; first non-null literal element (LongValue→:int8, DoubleValue→
    ;; :float8, BooleanValue→:bool, StringValue→:text). Mixed/unknown
    ;; → :text (PG would raise; we're lenient). Elements may be vars,
    ;; so we bind via an in-param closure — analogous to the
    ;; jsonb_build_array branch below.
    (instance? ArrayConstructor expr)
    (let [exprs (.getExpressions ^ArrayConstructor expr)
          ;; Detect the leaf element type by walking through nested
          ;; ArrayConstructors. Without this, `ARRAY[ARRAY[1,2],
          ;; ARRAY[3,4]]` gets an outer `:elem-type :text` (no
          ;; LongValue at the top level) — wrong for OID inference
          ;; and for any operator that reads `:elem-type` directly.
          ;; Falls back to :text when no typed literal is found
          ;; (matches PG's empty-array-untyped behaviour).
          detect-elem (fn detect-elem [es]
                        (or (some (fn [e]
                                    (cond
                                      (instance? LongValue e)        :int8
                                      (instance? DoubleValue e)      :float8
                                      (instance? StringValue e)      :text
                                      (instance? BooleanValue e)     :bool
                                      (instance? ArrayConstructor e)
                                      (detect-elem (.getExpressions ^ArrayConstructor e))
                                      (instance? CastExpression e)
                                      (let [t (-> (str (.getColDataType ^CastExpression e))
                                                  clojure.string/lower-case
                                                  clojure.string/trim
                                                  ;; strip (p,s) typmod
                                                  (clojure.string/replace #"\s*\([^)]*\)" ""))]
                                        (get types/sql-name->elem-kw t))
                                      :else nil))
                                  es)
                            ;; No literal decides it: use the elements'
                            ;; static type. `ARRAY[money_col]` defaulted
                            ;; to text and rendered its elements as numeric.
                            (some #(some-> (source-oid ctx %) types/oid->elem-kw) es)
                            :text))
          elem-type (detect-elem exprs)
          args (mapv #(translate-expr ctx %) exprs)
          arg-vars (mapv #(if (seq? %) (ctx/materialize-arg! ctx %) %) args)
          fn-param (symbol (str "?pg-arr-ctor" (swap! (:var-counter ctx) inc)))
          ;; A NULL element is nil inside an array, never the sentinel.
          build-fn (fn [& elements]
                     (pg-arr/array elem-type (mapv #(if (= :__null__ %) nil %) elements)))
          result-var (ctx/fresh-var! ctx)]
      (if (empty? exprs)
        ;; Empty array — bind a constant PgArray value directly.
        (let [ident-param (symbol (str "?pg-arr-empty" (swap! (:var-counter ctx) inc)))
              empty-arr (pg-arr/array elem-type [])]
          (swap! (:in-params ctx) conj ident-param)
          (swap! (:in-args ctx) conj (fn [] empty-arr))
          (swap! (:where-clauses ctx) conj [(list ident-param) result-var])
          result-var)
        (do
          (swap! (:in-params ctx) conj fn-param)
          (swap! (:in-args ctx) conj build-fn)
          (swap! (:where-clauses ctx) conj
                 [(apply list fn-param arg-vars) result-var])
          result-var)))

    ;; arr[N] — PG array subscripting. JSqlParser surfaces both the
    ;; single-element form (getIndexExpression) and the slice form
    ;; (getStartIndexExpression + getStopIndexExpression). Out-of-range
    ;; returns NULL per PG semantics — pg-arr/subscript implements
    ;; that exactly. For slices we emit pg-arr/slice which returns a
    ;; new PgArray.
    (instance? ArrayExpression expr)
    (translate-array-read! ctx expr)

    ;; Prepared-statement parameter placeholder: `?` (index auto-assigned
    ;; by JSqlParser) or `$N` (explicit 1-based index).
    ;;
    ;; Two modes:
    ;; - Parse time (*bound-params* is nil): emit a fresh `?pN` in-param
    ;;   var, record the index in :param-placeholders, and push a
    ;;   ParamRef sentinel into :in-args so Execute can swap in the
    ;;   bound value at the right position. Repeated use of the same
    ;;   index returns the same var so `WHERE a = $1 OR b = $1` unifies.
    ;; - Execute-time re-translation (*bound-params* bound): look up the
    ;;   value and return it directly as a literal. Used for UPDATE/
    ;;   DELETE where-expr that is kept as a JSqlParser AST at Parse.
    ;; `$1` inside an inlined function body is that function's first
    ;; argument, not the caller's first bind parameter.
    (and (instance? JdbcParameter expr)
         params/*sql-fn-args*
         (contains? params/*sql-fn-args* (.getIndex ^JdbcParameter expr)))
    (get params/*sql-fn-args* (.getIndex ^JdbcParameter expr))

    (instance? JdbcParameter expr)
    (param-value ctx (.getIndex ^JdbcParameter expr))

    (instance? Parenthesis expr)
    (translate-expr ctx (.getExpression ^Parenthesis expr))

    ;; `(a, b)` in value position IS `ROW(a, b)` in PostgreSQL. It used to
    ;; translate to a Clojure vector of query variables, which reached the
    ;; client as `["?p1", "?p2"]`. Row comparisons and IN lists read the
    ;; list from the AST before it gets here.
    (instance? ParenthesedExpressionList expr)
    (let [^ParenthesedExpressionList pel expr]
      (if (= 1 (.size pel))
        (translate-expr ctx (.get pel 0))
        (translate-expr ctx (doto (Function.)
                              (.setName "ROW")
                              (.setParameters (ExpressionList. ^java.util.List (vec pel)))))))

    (instance? SignedExpression expr)
    (let [^SignedExpression se expr
          sign (.getSign se)
          source-type (source-oid ctx (.getExpression se))
          inner (translate-expr ctx (.getExpression se))
          inner (if (seq? inner) (ctx/materialize-arg! ctx inner) inner)]
      (case sign
        ;; Width-checked when the operand has a declared integer type:
        ;; negating INT_MIN is out of range in PostgreSQL, while Java's
        ;; `-` wraps it back to itself. `(* -1 x)` could not express that
        ;; because the multiplication carries no width.
        \- (if (= source-type types/oid-interval)
             ;; `interval_um`: negate all three fields. Not `* -1`,
             ;; because multiplication cascades fractional months into
             ;; days and fractional days into seconds.
             (list 'datahike.pg.query-fns/sql-interval-neg inner)
             (let [w (when-not (number? inner)
                       (int-width-of ctx (.getExpression se)))]
               (cond
                 (number? inner) (- inner)
                 w (list 'datahike.pg.query-fns/sql-int-neg w inner)
                 ;; Route through numeric-special-aware multiplication so
                 ;; -Infinity swaps sign and -NaN remains NaN. Bare Clojure
                 ;; multiplication casts the carrier record to Number.
                 :else (list 'datahike.pg.query-fns/sql-* -1 inner))))
        ;; `~` — bitwise NOT, over integers and bit strings alike.
        ;; Previously fell through to the identity branch below, so
        ;; `SELECT ~1` answered 1 instead of -2: a silent wrong answer,
        ;; not an unsupported-feature error.
        \~ (if (or (number? inner) (pg-bits/pg-bit? inner))
             (fns/sql-bit-not inner)
             (list 'datahike.pg.query-fns/sql-bit-not inner))
        inner))

    ;; Arithmetic — materialize sub-expression operands to ensure Datahike
    ;; evaluates flat function bindings (no nested lists like (+ ?a (* ?b ?c)))
    ;;
    ;; A leading `~` is re-associated inside translate-binary-arith —
    ;; PG's prefix `~` binds looser than these operators. See there.
    (instance? GeometryDistance expr)
    (case (.getStringExpression ^GeometryDistance expr)
      "<->" (translate-vector-distance ctx expr pg-vector/l2-distance)
      "<#>" (translate-vector-distance ctx expr pg-vector/negative-inner-product)
      (throw (errors/pg-error :undefined-function
                              {:detail (str "operator does not exist: "
                                            (.getStringExpression ^GeometryDistance expr))})))
    (instance? CosineSimilarity expr)
    (translate-vector-distance ctx expr pg-vector/cosine-distance)

    (instance? Addition expr) (translate-binary-arith ctx expr '+)
    ;; `jsonb - key` / `jsonb - idx` deletes; only `-` on numbers is
    ;; arithmetic. Routing everything to translate-binary-arith made
    ;; `SELECT p - 'b'` throw a raw ClassCastException (String cannot be
    ;; cast to Number). Same reasoning as `||`: the stored value is a
    ;; string, so the column type decides, not the runtime value.
    (and (instance? Subtraction expr)
         (jsonb-column? ctx (.getLeftExpression ^net.sf.jsqlparser.expression.BinaryExpression expr)))
    (let [^net.sf.jsqlparser.expression.BinaryExpression e expr
          l (translate-expr ctx (.getLeftExpression e))
          r (translate-expr ctx (.getRightExpression e))
          l (if (seq? l) (ctx/materialize-arg! ctx l) l)
          r (if (seq? r) (ctx/materialize-arg! ctx r) r)
          fn-param (symbol (str "?jb-del" (swap! (:var-counter ctx) inc)))
          del-fn (fn [a k]
                   (cond
                     (integer? k) (jb/jsonb-delete-idx a k)
                     (record? k)  (jb/jsonb-delete-keys a (or (:elements k) []))
                     (sequential? k) (jb/jsonb-delete-keys a k)
                     :else (jb/jsonb-delete-key a k)))
          result-var (ctx/fresh-var! ctx)]
      (swap! (:in-params ctx) conj fn-param)
      (swap! (:in-args ctx) conj del-fn)
      (swap! (:where-clauses ctx) conj [(list fn-param l r) result-var])
      result-var)

    (instance? Subtraction expr) (translate-binary-arith ctx expr '-)
    (instance? Multiplication expr) (translate-binary-arith ctx expr '*)
    (instance? Division expr) (translate-binary-arith ctx expr '/)
    (instance? Modulo expr) (translate-binary-arith ctx expr 'rem)

    ;; --- Bitwise operators ----------------------------------------------
    ;; `&` `|` `<<` `>>` over integers and bit strings. JSqlParser's
    ;; precedence for these already matches PG's — one shared level,
    ;; left-associative, BELOW `+`/`-` — which is what makes
    ;; `4 | 3 & 1` = 1 and `1 << 2 + 3` = 32 come out right.
    ;;
    ;; `^` is EXPONENTIATION in PG, not xor (PG spells xor `#`), despite
    ;; JSqlParser naming the node BitwiseXor. Its precedence there is
    ;; above `*` and left-associative, which JSqlParser also matches, so
    ;; `2 ^ 3 ^ 3` = 512 and `2 ^ 3 * 2` = 16.
    ;;
    ;; Bare `#` is token-rewritten to JSqlParser's XorExpression. Its AST is
    ;; normalized below because the parser gives XOR lower precedence than
    ;; these operators while PostgreSQL puts them all at one level.
    (instance? BitwiseAnd expr)
    (translate-binary-fn ctx expr 'datahike.pg.query-fns/sql-bit-and fns/sql-bit-and)
    (instance? BitwiseOr expr)
    (translate-binary-fn ctx expr 'datahike.pg.query-fns/sql-bit-or fns/sql-bit-or)
    (instance? BitwiseLeftShift expr)
    (translate-binary-fn ctx expr 'datahike.pg.query-fns/sql-bit-shift-left fns/sql-bit-shift-left)
    (instance? BitwiseRightShift expr)
    (translate-binary-fn ctx expr 'datahike.pg.query-fns/sql-bit-shift-right fns/sql-bit-shift-right)
    (instance? BitwiseXor expr)
    (translate-binary-fn ctx expr 'datahike.pg.query-fns/sql-power-op fns/sql-power-op)
    (instance? XorExpression expr)
    (translate-hash-xor ctx expr)

    ;; PG operators that overload on arrays: @> (contains), <@ (contained
    ;; by), && (overlap). JSqlParser uses JsonOperator for @> and <@,
    ;; DoubleAnd for &&. We dispatch at runtime to either the array
    ;; predicates in datahike.pg.arrays or the jsonb predicates in
    ;; datahike.pg.jsonb based on operand type.
    ;; `&&`, `@>`, `<@` on GEOMETRIC operands. Two geometric values are
    ;; neither an array nor jsonb, so they reached the fall-through
    ;; below and the answer was a bare `false` -- all 21 of
    ;; PostgreSQL's pairs for these three operators, silently wrong.
    (and (or (instance? JsonOperator expr) (instance? DoubleAnd expr))
         (let [^net.sf.jsqlparser.expression.BinaryExpression be expr]
           (or (geo-type-of-oid (source-oid ctx (.getLeftExpression be)))
               (geo-type-of-oid (source-oid ctx (.getRightExpression be))))))
    (let [^net.sf.jsqlparser.expression.BinaryExpression be expr
          op-str (if (instance? JsonOperator expr)
                   (.getStringExpression ^JsonOperator expr)
                   "&&")
          lt (geo-type-of-oid (source-oid ctx (.getLeftExpression be)))
          rt (geo-type-of-oid (source-oid ctx (.getRightExpression be)))
          _ (when-not (and lt rt (geo/spatial-op-known? op-str lt rt))
              (throw (errors/pg-error
                      :undefined-function
                      {:detail (str "operator does not exist: "
                                    (or lt "?") " " op-str " " (or rt "?"))
                       :hint (str "No operator matches the given name and "
                                  "argument types. You might need to add "
                                  "explicit type casts.")})))
          f (geo/spatial-op op-str lt rt)
          _ (when-not f
              ;; PostgreSQL HAS this one; we do not. Say so rather than
              ;; answering `false`, which is what it used to do.
              (throw (errors/pg-error
                      :feature-not-supported
                      {:message (str "operator " op-str " on " lt " and " rt
                                     " is not supported")})))
          l (translate-expr ctx (.getLeftExpression be))
          r (translate-expr ctx (.getRightExpression be))
          l (if (seq? l) (ctx/materialize-arg! ctx l) l)
          r (if (seq? r) (ctx/materialize-arg! ctx r) r)
          fn-param (symbol (str "?geo-spatial" (swap! (:var-counter ctx) inc)))
          result-var (ctx/fresh-var! ctx)]
      (swap! (:in-params ctx) conj fn-param)
      (swap! (:in-args ctx) conj
             (fn [a b]
               (if (or (nil? a) (nil? b) (= :__null__ a) (= :__null__ b))
                 :__null__
                 (f (str a) (str b)))))
      (swap! (:where-clauses ctx) conj [(list fn-param l r) result-var])
      result-var)

    (or (instance? JsonOperator expr)
        (instance? DoubleAnd expr))
    (let [op-str (cond
                   (instance? JsonOperator expr)
                   (.getStringExpression ^JsonOperator expr)
                   (instance? DoubleAnd expr) "&&")
          ^net.sf.jsqlparser.expression.BinaryExpression be expr
          _ (reject-json-operator! ctx op-str
                                   (.getLeftExpression be) (.getRightExpression be))
          l (translate-expr ctx (.getLeftExpression be))
          r (translate-expr ctx (.getRightExpression be))
          l (if (seq? l) (ctx/materialize-arg! ctx l) l)
          r (if (seq? r) (ctx/materialize-arg! ctx r) r)
          fn-param (symbol (str "?pg-arr-op" (swap! (:var-counter ctx) inc)))
          ;; An array COLUMN arrives as canonical PG text ("{1,2,3}"), not as
          ;; a PgArray, so every `(and (array? a) (array? b))` test below
          ;; failed against a stored column and `arr @> ARRAY[1]` silently
          ;; matched nothing. Coerce the text side using the other's element
          ;; type before deciding which family of operator this is.
          as-arrays (fn [a b]
                      (cond
                        (and (pg-arr/array? a) (string? b))
                        [a (coerce-pg-array b (:elem-type a))]
                        (and (pg-arr/array? b) (string? a))
                        [(coerce-pg-array a (:elem-type b)) b]
                        :else [a b]))
          op-fn (case op-str
                  "@>" (fn [a b]
                         (let [[a b] (as-arrays a b)]
                           (cond
                             (and (pg-arr/array? a) (pg-arr/array? b))
                             (pg-arr/contains-arr? a b)
                             :else (jb/jsonb-contains? a b))))
                  "<@" (fn [a b]
                         (let [[a b] (as-arrays a b)]
                           (cond
                             (and (pg-arr/array? a) (pg-arr/array? b))
                             (pg-arr/contains-arr? b a)
                             :else (jb/jsonb-contained? a b))))
                  "&&" (fn [a b]
                         (let [[a b] (as-arrays a b)]
                           (if (and (pg-arr/array? a) (pg-arr/array? b))
                             (pg-arr/overlap? a b)
                             false)))
                  "?"  jb/jsonb-exists?
                  "?|" jb/jsonb-exists-any?
                  "?&" jb/jsonb-exists-all?
                  nil)
          result-var (ctx/fresh-var! ctx)]
      (when op-fn
        (swap! (:in-params ctx) conj fn-param)
        (swap! (:in-args ctx) conj op-fn)
        (swap! (:where-clauses ctx) conj
               [(list fn-param l r) result-var]))
      result-var)

    ;; || — string concat on scalars, array concat on arrays. We dispatch
    ;; at runtime since the operand types aren't known at parse time.
    (instance? Concat expr)
    (let [^Concat e expr
          ;; Use the RowDescription overload here, including its implicit
          ;; jsonb input coercion for an unknown string literal.
          jsonb-concat? (= types/oid-jsonb (source-oid ctx e))
          operand (fn [x]
                    (if (and jsonb-concat? (instance? StringValue x))
                      (sql-cast/cast-scalar (string-value-text x) "jsonb" {})
                      (translate-expr ctx x)))
          l (operand (.getLeftExpression e))
          r (operand (.getRightExpression e))
          l (if (seq? l) (ctx/materialize-arg! ctx l) l)
          r (if (seq? r) (ctx/materialize-arg! ctx r) r)
          fn-param (symbol (str "?pg-concat" (swap! (:var-counter ctx) inc)))
          ;; A temporal operand has to render the PostgreSQL way, and the
          ;; date/timestamp distinction is only visible here — see
          ;; types/temporal->pg-text.
          l-oid (source-oid ctx (.getLeftExpression e))
          r-oid (source-oid ctx (.getRightExpression e))
          null? (fn [x] (or (nil? x) (= :__null__ x)))
          ;; The element type of an array-typed operand.
          ;; An untyped literal or NULL beside an array is resolved as
          ;; that array's type: `a || NULL` and `a || '{4,5}'` are
          ;; array_cat (operator resolution, unknown takes the other
          ;; operand's type).
          l-unknown? (oid-infer/untyped-literal? (.getLeftExpression e))
          r-unknown? (oid-infer/untyped-literal? (.getRightExpression e))
          elem-of #(some-> % types/array-oid->element-oid types/oid->elem-kw)
          l-oid (if (and l-unknown? (elem-of r-oid)) r-oid l-oid)
          r-oid (if (and r-unknown? (elem-of l-oid)) l-oid r-oid)
          l-array (elem-of l-oid)
          r-array (elem-of r-oid)
          ;; An array column's value is its stored text: read it as the
          ;; array its type says, so `a || 3` appends to it.
          as-array (fn [x oid]
                     (if-let [elem (and (string? x)
                                        (some-> oid types/array-oid->element-oid types/oid->elem-kw))]
                       (or (coerce-pg-array x elem) x)
                       x))
          concat-fn (fn [a b]
                      (let [a (if (and l-array (string? a)) (as-array a l-oid) a)
                            b (if (and r-array (string? b)) (as-array b r-oid) b)]
                        (cond
                        ;; `||` is STRICT: NULL on either side makes the
                        ;; whole expression NULL. This is exactly where it
                        ;; differs from concat(), which ignores its NULL
                        ;; arguments -- and the reason PostgreSQL ships
                        ;; both. Falling through to `str` treated a NULL as
                        ;; the empty string, so `'a' || NULL` answered 'a'.
                        ;; Strictness holds for the array and jsonb
                        ;; overloads too, hence the guard ahead of them.
                        ;; The array overloads are not strict: array_cat
                        ;; answers the other side for a NULL array,
                        ;; array_append / array_prepend a one-element
                        ;; array (or append a NULL element).
                          (and l-array r-array (or (null? a) (null? b)))
                          (if (null? a) (if (null? b) :__null__ b) a)
                          (and l-array (not r-array) (null? a))
                          (pg-arr/array l-array [(when-not (null? b) b)])
                          (and r-array (not l-array) (null? b))
                          (pg-arr/array r-array [(when-not (null? a) a)])
                          (and l-array (not r-array) (null? b))
                          (let [arr (as-array a l-oid)]
                            (pg-arr/array (:elem-type arr) (conj (vec (:elements arr)) nil)))
                          (and r-array (not l-array) (null? a))
                          (let [arr (as-array b r-oid)]
                            (pg-arr/array (:elem-type arr) (into [nil] (:elements arr))))
                          (or (null? a) (null? b)) :__null__
                          jsonb-concat? (jb/jsonb-concat a b)
                          (and (pg-arr/array? a) (pg-arr/array? b))
                          (pg-arr/concat-arrs a b)
                        ;; bit || bit is bitcat, not string concat — the
                        ;; generic `(str a b)` below would stringify the
                        ;; PgBit records themselves.
                          (and (pg-bits/pg-bit? a) (pg-bits/pg-bit? b))
                          (pg-bits/concat-bits a b)
                          (and (bytes? a) (bytes? b))
                          (byte-array (concat a b))
                        ;; Append/prepend scalar to array — PG allows
                        ;; `arr || scalar` and `scalar || arr`.
                          (pg-arr/array? a)
                          (pg-arr/array (:elem-type a) (conj (:elements a) b))
                          (pg-arr/array? b)
                          (pg-arr/array (:elem-type b) (into [a] (:elements b)))
                          ;; textanycat / anytextcat convert the
                          ;; non-text side with its CAST to text, so a
                          ;; bool is `true` here -- `'a' || true` is
                          ;; `atrue` -- where concat(), which uses the
                          ;; output function, prints `t`.
                          :else (let [txt (fn [x oid] (if (boolean? x)
                                                        (if x "true" "false")
                                                        (types/->pg-text x oid)))]
                                  (str (txt a l-oid) (txt b r-oid))))))
          result-var (ctx/fresh-var! ctx)]
      (swap! (:in-params ctx) conj fn-param)
      (swap! (:in-args ctx) conj concat-fn)
      (swap! (:where-clauses ctx) conj
             [(list fn-param l r) result-var])
      result-var)

    ;; CASE WHEN ... THEN ... ELSE ... END
    (instance? CaseExpression expr)
    (translate-case-expr ctx ^CaseExpression expr)

    ;; CAST(x AS type)
    (instance? CastExpression expr)
    (translate-cast-expr ctx ^CastExpression expr)

    ;; `agg(x) FILTER (WHERE p)` nested in a larger expression. JSqlParser
    ;; surfaces the FILTER form as an AnalyticExpression, so it did not
    ;; reach the aggregate branch below and the whole expression was
    ;; rejected -- "expression of type AnalyticExpression is not
    ;; supported" -- where PostgreSQL just adds 1 to a filtered sum.
    ;; A windowed aggregate (`OVER …`) is NOT hoisted: the window pass
    ;; computes it after the query from the whole result set.
    (and (instance? net.sf.jsqlparser.expression.AnalyticExpression expr)
         (:hoisted-aggs ctx)
         (let [^net.sf.jsqlparser.expression.AnalyticExpression ae expr]
           (and (= "FILTER_ONLY" (str (.getType ae)))
                (fns/aggregate-function? (str/lower-case (.getName ae))))))
    (let [v (ctx/fresh-var! ctx)]
      (swap! (:hoisted-aggs ctx) conj {:var v :fn-node expr})
      v)

    ;; Functions — aggregate or scalar
    (instance? Function expr)
    (let [^Function f expr
          fname (str/lower-case (.getName f))
          params (when-let [pl (.getParameters f)]
                   (.getExpressions ^ExpressionList pl))]
      (cond
        (contains? params/*assignment-programs* fname)
        (translate-assignment-program! ctx (get params/*assignment-programs* fname))

        ;; ARRAY's one-column subplan shares scalar subquery analysis and
        ;; execution, but collects every row instead of enforcing cardinality.
        (and (= fname "array")
             (= 1 (count params))
             (instance? net.sf.jsqlparser.statement.select.Select (first params)))
        (let [inner (loop [node (first params)]
                      (if (instance? ParenthesedSelect node)
                        (recur (.getSelect ^ParenthesedSelect node))
                        node))
              corr-refs (seq (row-subquery-correlation-refs ctx inner))
              _ (reject-stateful-array-subquery! inner)
              parsed (binding [*defer-stateful-projection?* false]
                       (analyze-scalar-subquery! ctx inner corr-refs))
              output-oid (first (parsed-output-oids parsed))
              evaluate (fn [parse-fn sql schema db relation-namespaces]
                         (binding [*defer-stateful-projection?* false]
                           (subquery-array
                            output-oid
                            (strict-subquery-rows
                             parse-fn sql schema db nil relation-namespaces
                             {:expected-width 1 :unknown-from-left? false}))))]
          (if corr-refs
            (correlated-subquery-var! ctx inner corr-refs evaluate)
            (uncorrelated-subquery-var! ctx inner evaluate)))

        (and (fns/aggregate-function? fname)
             ;; Resolve it before the enclosing expression types it:
             ;; `coalesce(sum(text), 0)` must fail on sum, not on coalesce.
             (do (validate-aggregate-node! ctx f) true))
        ;; An aggregate NESTED inside a larger expression -- `round(avg(x),
        ;; 2)`, `coalesce(sum(x), 0)`, `upper(max(s))`. PostgreSQL hoists
        ;; these: the aggregate is computed by the grouping step and the
        ;; expression around it is a projection over the result. We do the
        ;; same -- allocate a variable, register the aggregate under it,
        ;; and hand the variable back so the enclosing translation
        ;; produces an ordinary form over it.
        ;;
        ;; Without a sink (HAVING, and any caller that has no grouping
        ;; step to hoist INTO) the old marker is returned instead.
        (if-let [sink (:hoisted-aggs ctx)]
          (let [v (ctx/fresh-var! ctx)]
            (swap! sink conj {:var v :fn-node f})
            v)
          {:aggregate true :fn fname :params (.getParameters f)})

        ;; Non-aggregate function → Datalog function binding
        :else
        (let [v (translate-function-call ctx f)]
          (if (contains? common-type-fns fname)
            (coerce-to-common! ctx v
                               (or (some-> (.getParameters f) .getExpressions)
                                   (some-> (.getNamedParameters f) .getExpressions))
                               (str/upper-case fname))
            v))))

    ;; CURRENT_TIMESTAMP, CURRENT_DATE, CURRENT_TIME
    (instance? TimeKeyExpression expr)
    (let [key-str (str/lower-case (str/trim (str expr)))
          result-var (ctx/fresh-var! ctx)
          now-fn (cond
                   (or (= key-str "current_timestamp")
                       (= key-str "now()"))
                   params/transaction-time
                   ;; LocalDate (not a midnight java.util.Date) so the
                   ;; result renders as "yyyy-MM-dd" with OID 1082, like
                   ;; PG's date type.
                   (contains? #{"current_date" "current_time"} key-str)
                   (let [zone types/*time-zone*]
                     (fn [] (statement-clock key-str nil zone)))
                   :else params/transaction-time)
          fn-param (symbol (str "?now-fn" (swap! (:var-counter ctx) inc)))]
      (swap! (:in-params ctx) conj fn-param)
      (swap! (:in-args ctx) conj now-fn)
      (swap! (:where-clauses ctx) conj [(list fn-param) result-var])
      result-var)

    ;; jsonb field/element access: col->'key', col->>'key', col->'a'->>'b'
    (instance? JsonExpression expr)
    (let [{:keys [base chain]} (flatten-json-chain ^JsonExpression expr)
          base-val (translate-expr ctx base)
          ;; `->` and `#>` yield a JSON VALUE; `->>` and `#>>` yield text.
          ;; A json string must therefore render QUOTED (`"x"`, not `x`),
          ;; but the output path sees a Clojure string either way and
          ;; cannot tell it from a SQL text value. Serialising the FINAL
          ;; result of a value-returning chain settles it at the one
          ;; place that knows — intermediate steps stay values, so
          ;; `d->'a'->>'b'` is unaffected.
          value-op? (contains? #{"->" "#>"} (second (last chain)))]
      (cond-> (reduce
               (fn [current [key-expr op-str]]
                 (let [translated-key (translate-expr ctx key-expr)
                       key-val (if (seq? translated-key)
                                 (ctx/materialize-arg! ctx translated-key)
                                 translated-key)
                       op-fn  (jb/op op-str)
                       param  (symbol (str "?json-op" (swap! (:var-counter ctx) inc)))
                       result (ctx/fresh-var! ctx)]
                   (swap! (:in-params ctx) conj param)
                   (swap! (:in-args ctx) conj op-fn)
                   (swap! (:where-clauses ctx) conj [(list param current key-val) result])
                   result))
               base-val
               chain)
        value-op?
        (as-> v (let [param  (symbol (str "?json-render" (swap! (:var-counter ctx) inc)))
                      result (ctx/fresh-var! ctx)]
                  (swap! (:in-params ctx) conj param)
                  (swap! (:in-args ctx) conj
                         (fn [x] (if (or (nil? x) (= :__null__ x))
                                   :__null__
                                   (jb/serialize-jsonb x))))
                  (swap! (:where-clauses ctx) conj [(list param v) result])
                  result))))

    ;; expr AT TIME ZONE 'zone' — e.g. now() AT TIME ZONE 'UTC'
    ;; value AT TIME ZONE zone [AT TIME ZONE zone ...]. This returned its
    ;; left operand unchanged -- a silent wrong answer for any zone but UTC,
    ;; with the input's type where PostgreSQL swaps timestamp and
    ;; timestamptz. JSqlParser nests a chain to the RIGHT (`ts AT ('UTC' AT
    ;; 'EST')`); PostgreSQL is left-associative, so flatten the zones first.
    (instance? TimezoneExpression expr)
    (let [[left zones] (params/timezone-operands expr)
          apply-zone
          (fn [value-var value-oid zone-expr]
            (let [zone-oid (timezone-operand-oid ctx zone-expr)
                  kind (timezone-kind! "pg_catalog.timezone" zone-oid value-oid)
                  zone-var (let [z (translate-expr ctx zone-expr)]
                             (if (seq? z) (ctx/materialize-arg! ctx z) z))
                  value-var (timezone-value! ctx value-var value-oid)]
              [(list 'datahike.pg.query-fns/sql-at-time-zone value-var zone-var kind
                     (timezone-interval-kind zone-oid))
               (case kind :timestamp types/oid-timestamptz
                     :timestamptz types/oid-timestamp
                     :timetz types/oid-timetz)]))
          left-oid (if (and (instance? Function left)
                            (= "now" (str/lower-case (.getName ^Function left))))
                     types/oid-timestamptz
                     (timezone-operand-oid ctx left))]
      (first (reduce (fn [[v oid] z] (apply-zone v oid z))
                     [(translate-expr ctx left) left-oid]
                     zones)))

    ;; INTERVAL '1 day' is the SQL-standard spelling of '1 day'::interval.
    (instance? IntervalExpression expr)
    (let [^IntervalExpression e expr
          raw (str (or (.getParameter e) (.getExpression e)))
          text (str (str/replace raw #"^'|'$" "")
                    (when-let [t (.getIntervalType e)] (str " " (str/lower-case (str t)))))]
      (sql-cast/cast-scalar text "interval" {:explicit? true}))

    ;; (s1, e1) OVERLAPS (s2, e2). An interval end is `start + end`,
    ;; built as the AST it stands for so it gets the operator's own
    ;; arithmetic -- the zone-aware one for a timestamptz.
    (instance? net.sf.jsqlparser.expression.OverlapsCondition expr)
    (let [^net.sf.jsqlparser.expression.OverlapsCondition e expr
          pair (fn [^java.util.List l]
                 (when-not (= 2 (.size l))
                   (throw (errors/pg-error :syntax-error
                                           {:message "wrong number of parameters on left side of OVERLAPS expression"})))
                 (let [s (.get l 0) en (.get l 1)
                       en (if (= types/oid-interval (source-oid ctx en))
                            (doto (net.sf.jsqlparser.expression.operators.arithmetic.Addition.)
                              (.setLeftExpression s)
                              (.setRightExpression en))
                            en)]
                   (mapv #(let [v (translate-expr ctx %)]
                            (if (seq? v) (ctx/materialize-arg! ctx v) v))
                         [s en])))
          [s1 e1] (pair (.getLeft e))
          [s2 e2] (pair (.getRight e))]
      (list 'datahike.pg.query-fns/sql-overlaps s1 e1 s2 e2))

    ;; EXTRACT(field FROM value) is its own AST node, not a Function, so it
    ;; never reached the function table at all.
    (instance? ExtractExpression expr)
    (let [^ExtractExpression e expr
          v (translate-expr ctx (.getExpression e))
          v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
      (cond
        (= types/oid-date (source-oid ctx (.getExpression e)))
        (list 'datahike.pg.query-fns/sql-extract-date (str (.getName e)) v)
        :else
        (if-let [zone (timestamptz-zone ctx (.getExpression e))]
          (list 'datahike.pg.query-fns/sql-extract (str (.getName e)) v zone)
          (list 'datahike.pg.query-fns/sql-extract (str (.getName e)) v))))

    ;; TRIM([LEADING|TRAILING|BOTH] [chars] FROM s) is also its own node.
    ;; With a FROM, `.getExpression` is the CHARACTER SET and
    ;; `.getFromExpression` is the string -- the other way round from the
    ;; bare `trim(s)` form.
    (instance? TrimFunction expr)
    (let [^TrimFunction e expr
          spec (str/lower-case (str (.getTrimSpecification e)))
          from-e (.getFromExpression e)
          str-e (if from-e from-e (.getExpression e))
          chars-e (when from-e (.getExpression e))
          v (translate-expr ctx str-e)
          v (if (seq? v) (ctx/materialize-arg! ctx v) v)
          c (when chars-e
              (let [cv (translate-expr ctx chars-e)]
                (if (seq? cv) (ctx/materialize-arg! ctx cv) cv)))
          f (case spec
              "leading"  'datahike.pg.query-fns/sql-ltrim
              "trailing" 'datahike.pg.query-fns/sql-rtrim
              'datahike.pg.query-fns/sql-btrim)]
      (if c (list f v c) (list f v)))

    ;; Boolean-producing operators as SELECT-list projections.
    ;; PG treats `SELECT col > 5 FROM t` as projecting a BOOL column;
    ;; WHERE and HAVING are the dominant use of these, but they're
    ;; valid anywhere. Delegate to translate-predicate-expr which
    ;; produces a Clojure form; stmt.clj's :else branch materializes
    ;; it via ctx/materialize-arg! to bind the boolean to a fresh var.
    (or (instance? GreaterThan expr)
        (instance? GreaterThanEquals expr)
        (instance? MinorThan expr)
        (instance? MinorThanEquals expr)
        (instance? EqualsTo expr)
        (instance? NotEqualsTo expr)
        (instance? IsNullExpression expr)
        (instance? NotExpression expr)
        (instance? AndExpression expr)
        (instance? OrExpression expr)
        (instance? LikeExpression expr)
        (instance? Matches expr)
        ;; `~ ~* !~ !~*` -- implemented in translate-predicate-expr, but
        ;; missing from this list, so `SELECT s ~ 'a'` raised "expression
        ;; of type RegExpMatchOperator is not supported" while the same
        ;; test in WHERE worked.
        (instance? RegExpMatchOperator expr)
        (instance? Between expr)
        (instance? IsBooleanExpression expr)
        (instance? IsUnknownExpression expr)
        (instance? IsDistinctExpression expr)
        (instance? InExpression expr))
    ;; Flatten: this result becomes a datalog clause, and datahike rejects
    ;; nested forms as function arguments. (CASE / FILTER reach
    ;; translate-predicate-expr directly and interpret the form tree
    ;; instead, so they neither need nor want this.)
    (materialize-nested! ctx (translate-predicate-expr ctx expr))

    ;; Scalar subquery in projection / expression position — `(SELECT
    ;; col FROM t WHERE …)`. PG semantics: returns one value per outer
    ;; row, NULL if the inner produces no rows.
    ;;
    ;; psql's `\d <table>` projects two such subqueries:
    ;;   (SELECT pg_get_expr(d.adbin, d.adrelid, true) FROM pg_attrdef d
    ;;    WHERE d.adrelid = a.attrelid AND d.adnum = a.attnum AND a.atthasdef)
    ;;   (SELECT c.collname FROM pg_collation c, pg_type t WHERE …)
    ;; Both reference catalog tables that are empty in our virtual
    ;; catalog (we don't track column defaults or collations as rows),
    ;; so the inner produces no rows for any outer row → NULL.
    ;;
    ;; Strategy: a CORRELATED inner becomes a per-row function binding;
    ;; an uncorrelated one becomes a zero-argument runtime binding so a
    ;; prepared statement reads its execution snapshot. Both share strict
    ;; scalar width, cardinality and error propagation.
    ;; EXISTS as a value (a projection, RETURNING, a CHECK): the scalar
    ;; subquery `(SELECT true FROM ... LIMIT 1)` over the same FROM, WHERE
    ;; and grouping, which the scalar-subquery path below evaluates --
    ;; correlated or not -- and which is NULL exactly when no row exists.
    ;; The predicate form (WHERE EXISTS) is lowered to patterns instead.
    (and (instance? ExistsExpression expr)
         (instance? PlainSelect (unwrap-parenthesed-select
                                 (.getRightExpression ^ExistsExpression expr))))
    (let [^ExistsExpression e expr
          absent-means (.isNot e)]
      (if-some [exists? (exists-constant (unwrap-parenthesed-select (.getRightExpression e)))]
        (if absent-means (not exists?) exists?)
        (let [^PlainSelect inner (unwrap-parenthesed-select (.getRightExpression e))
              probe (doto (PlainSelect.)
                      (.setWithItemsList (.getWithItemsList inner))
                      (.setSelectItems [(SelectItem. (BooleanValue. true))])
                      (.setFromItem (.getFromItem inner))
                      (.setJoins (.getJoins inner))
                      (.setWhere (.getWhere inner))
                      (.setGroupByElement (.getGroupBy inner))
                      (.setHaving (.getHaving inner))
                      (.setLimit (doto (net.sf.jsqlparser.statement.select.Limit.)
                                   (.setRowCount (LongValue. 1))))
                      (.setOffset (.getOffset inner)))
              found (translate-expr ctx (doto (ParenthesedSelect.) (.setSelect probe)))
              found (if (seq? found) (ctx/materialize-arg! ctx found) found)
              p (symbol (str "?exists-" (swap! (:var-counter ctx) inc)))
              out (ctx/fresh-var! ctx)]
          (swap! (:in-params ctx) conj p)
          (swap! (:in-args ctx) conj (fn [v] (if (fns/sql-null? v) absent-means (not absent-means))))
          (ctx/add-clause! ctx [(list p found) out])
          out)))

    (or (instance? ParenthesedSelect expr) (instance? PlainSelect expr))
    (let [inner (loop [node expr]
                  (if (instance? ParenthesedSelect node)
                    (recur (.getSelect ^ParenthesedSelect node))
                    node))]
      ;; `SELECT (VALUES (1))` is PostgreSQL's scalar-subquery spelling for
      ;; a one-row, one-column VALUES relation. JSqlParser puts Values behind
      ;; ParenthesedSelect, but the ordinary scalar-subquery executor below
      ;; only understands PlainSelect and used to pass a nil query to d/q.
      ;; A scalar VALUES expression needs no nested query: lower its sole
      ;; expression in the current context and enforce scalar cardinality.
      (if (instance? Values inner)
        (let [raw (vec (.getExpressions ^Values inner))
              rows (if (and (seq raw)
                            (instance? ParenthesedExpressionList (first raw)))
                     (mapv #(vec ^ParenthesedExpressionList %) raw)
                     [raw])]
          (when (> (count rows) 1)
            (throw (ex-info "more than one row returned by a subquery used as an expression"
                            {:error :cardinality-violation :sqlstate "21000"})))
          (let [row (first rows)]
            (when (not= 1 (count row))
              (throw (ex-info "subquery must return only one column"
                              {:error :syntax-error :sqlstate "42601"})))
            (translate-expr ctx (first row))))
        (let [db    (:db ctx)
              corr-refs (when (and db (:parse-sql ctx))
                          (seq (row-subquery-correlation-refs ctx inner)))]
          (if (and db (:parse-sql ctx))
            (do
              (analyze-scalar-subquery! ctx inner corr-refs)
              (if corr-refs
                (correlated-subquery-var! ctx inner corr-refs strict-scalar-subquery)
                (uncorrelated-subquery-var! ctx inner strict-scalar-subquery)))
            :__null__))))

    ;; `(expr).field` -- a field of a composite value. PostgreSQL names
    ;; an anonymous ROW's fields f1, f2, …; a record that carries names
    ;; (what a record-returning function builds) is selected by those.
    ;; Nothing translated this at all, so every composite field selection
    ;; was `RowGetExpression is not supported`.
    (instance? net.sf.jsqlparser.expression.RowGetExpression expr)
    (let [^net.sf.jsqlparser.expression.RowGetExpression e expr
          fname (.getColumnName e)
          inner-expr (.getExpression e)
          ;; A record that came through a MATERIALISED relation is stored
          ;; as canonical text (a speculative db's columns hold Datahike
          ;; scalars), with `:pg/record-fields` carrying the field names
          ;; and OIDs the text drops. Resolve that layout HERE, while the
          ;; schema is at hand, and close over it: at runtime the value is
          ;; a bare string and nothing else could say what its fields are.
          ;; `(s.r).f` parses with the ROW in parentheses, so the column
          ;; is one level in.
          inner-col (loop [x inner-expr]
                      (cond
                        (instance? Column x) x
                        (instance? Parenthesis x) (recur (.getExpression ^Parenthesis x))
                        ;; `(s.r)` parses as a one-element parenthesed
                        ;; expression LIST, not a Parenthesis.
                        (and (instance? java.util.List x) (= 1 (count x)))
                        (recur (first x))
                        :else nil))
          lay (when inner-col
                (when-let [resolved (try (ctx/resolve-column
                                          ^Column inner-col
                                          (:table-aliases ctx) (:default-table ctx)
                                          (:col-overrides ctx) (:derived-aliases ctx)
                                          (:ci-index ctx))
                                         (catch Throwable _ nil))]
                  (some-> (ctx/attr-of ctx resolved)
                          (as-> a (get-in (:schema ctx) [a :pg/record-fields]))
                          pg-rec/text->layout)))
          inner (translate-expr ctx inner-expr)
          pick (fn [v]
                 (cond
                   (or (nil? v) (= :__null__ v)) :__null__
                   (and (string? v) (pg-rec/from-pg-text v))
                   (recur (pg-rec/text->record v (or lay []) input/parse))
                   (pg-rec/record? v)
                   (let [fv (pg-rec/field-value v fname)]
                     (if (= ::pg-rec/absent fv)
                       (throw (errors/pg-error
                               :undefined-column
                               {:message (str "could not identify column \"" fname
                                              "\" in record data type")}))
                       (if (nil? fv) :__null__ fv)))
                   :else
                   (throw (errors/pg-error
                           :undefined-column
                           {:message (str "could not identify column \"" fname
                                          "\" in record data type")}))))]
      (if (or (symbol? inner) (seq? inner))
        (let [fn-param (symbol (str "?rowget" (swap! (:var-counter ctx) inc)))
              result-var (ctx/propagate-nullability! ctx (ctx/fresh-var! ctx) inner)]
          (swap! (:in-params ctx) conj fn-param)
          (swap! (:in-args ctx) conj pick)
          (swap! (:where-clauses ctx) conj
                 [(list fn-param (ctx/materialize-arg! ctx inner)) result-var])
          result-var)
        (pick inner)))

    :else
    (throw (ex-info "unsupported SQL expression"
                    {:error :feature-not-supported
                     :feature (str "expression of type " (.getName ^Class (type expr)))
                     :expr (str expr)}))))

;; ============================================================================
;; WHERE clause translation: SQL predicates → Datalog :where clauses
;; ============================================================================

(declare unknown-literal-value)

(defn- quantified-subquery->in
  "`x = ANY (subquery)` IS `x IN (subquery)`, and `x <> ALL (subquery)`
   is `x NOT IN (subquery)` -- the same sublink, spelled with a
   quantifier (transformAExprIn, parse_expr.c). Returns the rewritten
   InExpression, or nil when `expr` is not that shape."
  [expr]
  (when (or (instance? EqualsTo expr) (instance? NotEqualsTo expr))
    (let [^net.sf.jsqlparser.expression.BinaryExpression be expr
          r (.getRightExpression be)]
      (when (instance? net.sf.jsqlparser.expression.AnyComparisonExpression r)
        (let [^net.sf.jsqlparser.expression.AnyComparisonExpression a r
              t (str/upper-case (str (.getAnyType a)))
              eq? (instance? EqualsTo expr)]
          (when (or (and eq? (#{"ANY" "SOME"} t)) (and (not eq?) (= "ALL" t)))
            (doto (InExpression.)
              (.setLeftExpression (.getLeftExpression be))
              (.setRightExpression (.getSelect a))
              (.setNot (not eq?)))))))))

(defn- literal-array-elements
  "If expr is an ArrayConstructor or '{…}' StringValue, return a vector of
   translated elements; else nil. Used to expand `col op ANY/ALL(<literal>)`
   into datalog branches without a runtime array allocation."
  [ctx arr-expr typed]
  (cond
    (instance? ArrayConstructor arr-expr)
    (mapv #(translate-expr ctx %)
          (.getExpressions ^ArrayConstructor arr-expr))
    (instance? StringValue arr-expr)
    ;; `'{1,2}'` is an untyped array literal: PostgreSQL reads it with
    ;; the ELEMENT type's input function, the element type coming from
    ;; the other operand (parse_coerce.c). Splitting the text on commas
    ;; and keeping strings compared an int column against "1" -- `= ANY`
    ;; still matched through string coercion, but `> ANY` matched
    ;; nothing and a numeric element never matched at all.
    (let [s (.getNotExcapedValue ^StringValue arr-expr)]
      (if (or (= s "{}") (str/blank? s))
        []
        (mapv (fn [e]
                (cond
                  (nil? e) nil
                  (string? e) (or (first (unknown-literal-value ctx typed e)) e)
                  :else e))
              (:elements (or (pg-arr/from-pg-text s :text) {:elements []})))))
    :else nil))

(defn- translate-quantified-cmp
  "Translate `col <op> ANY/ALL(arr)` to where-clauses. Handles both
   literal-array and runtime-array cases. Returns a vector of clauses.
   `op` is the Clojure comparison symbol, `kind` is \"any\" or \"all\"."
  [ctx op left arr-expr kind]
  (let [elements (literal-array-elements ctx arr-expr left)
        ;; The literal expansion is an optimisation, and only a sound one
        ;; while no element is NULL. `x > ALL(ARRAY[1,NULL])` expanded to
        ;; `(> ?x nil)` and threw; three-valued ALL is the runtime's job.
        ;; ANY may still drop the NULLs: in WHERE, UNKNOWN is rejected.
        elements (when (or (nil? elements)
                           (= kind "any")
                           (not-any? nil? elements))
                   elements)
        pred (get quantified-literal-ops op)
        col (translate-expr ctx left)]
    (if (and elements pred)
      (cond
        ;; <op> ANY(<literal>) — or-join over per-element comparisons.
        (= kind "any")
        (let [non-null (filterv some? elements)]
          (if (empty? non-null)
            [[(list 'not= col col)]]
            (let [shared-vars (vec (sort-by str (ctx/collect-vars col)))
                  branches (for [v non-null] [(list pred col v)])
                  clause (if (seq shared-vars)
                           (concat ['or-join shared-vars] branches)
                           (concat ['or] branches))]
              [clause])))
        ;; <op> ALL(<literal>) — AND of per-element comparisons.
        :else
        (if (empty? elements)
          []
          (mapv (fn [v] [(list pred col v)]) elements)))
      ;; Runtime array — the one quantified runtime, and `true?` rather
      ;; than `identity`: WHERE keeps only TRUE, and the `:__null__`
      ;; sentinel an UNKNOWN comparison yields is TRUTHY in a datalog
      ;; predicate position.
      (let [result-var (quantified-result-var ctx op left arr-expr kind)]
        [[(list 'true? result-var)]]))))

(defn- column-vtype
  "Return the Datahike `:db/valueType` of the schema attribute that
   `col` resolves to in the current ctx; nil when resolution fails or
   the attr isn't in the schema. Used for PG-style typinput dispatch
   on unknown-string operands of comparisons / IN / BETWEEN."
  [ctx ^Column col]
  (when-let [resolved (try (ctx/resolve-column col
                                               (:table-aliases ctx)
                                               (:default-table ctx)
                                               (:col-overrides ctx)
                                               (:derived-aliases ctx) (:ci-index ctx))
                           (catch Throwable _ nil))]
    (let [attr (cond (keyword? resolved) resolved
                     (and (vector? resolved) (= 3 (count resolved))) (nth resolved 2)
                     :else nil)]
      (when attr (get-in (:schema ctx) [attr :db/valueType])))))

(defn- column-pg-type
  "Return a column's declared PostgreSQL type, retaining distinctions
   which Datahike's carrier cannot express (notably money vs numeric)."
  [ctx ^Column col]
  (when-let [resolved (try (ctx/resolve-column col
                                               (:table-aliases ctx)
                                               (:default-table ctx)
                                               (:col-overrides ctx)
                                               (:derived-aliases ctx) (:ci-index ctx))
                           (catch Throwable _ nil))]
    (when-let [attr (ctx/attr-of ctx resolved)]
      (or (get-in (:schema ctx) [attr :pg/type])
          (params/pg-type-of-attr (:db ctx) attr)))))

(defn jsonb-column?
  "Whether the column, cast or function result is a JSONB operand.

   A stored jsonb value IS a string, so runtime dispatch cannot tell it
   from `text` — `p || '{\"z\":9}'` looks like two strings and fell to
   string concatenation. The type has to come from the schema, and
   `:pg/type` is an ident-entity fact, so the lookup falls back to the
   query exactly as `coerce-insert-value` does."
  [ctx expr]
  (boolean
   (or
    (and (instance? Function expr) (= types/oid-jsonb (source-oid ctx expr)))
    ;; An explicit `::jsonb` cast is a jsonb operand even though it is
    ;; not a column — `'[1,2,3]'::jsonb - 1`.
    (when (instance? CastExpression expr)
      (let [target (.getColDataType ^CastExpression expr)]
        (and (empty? (.getArrayData target))
             (contains? #{"json" "jsonb"} (some-> target .getDataType str/lower-case)))))
    ;; UPDATE ... FROM rows are runtime constant bindings rather than
    ;; relations in ctx.  Type probing must therefore be tolerant of an
    ;; otherwise-unresolvable qualified binding (`v.j`), just as
    ;; column-pg-type is.  A failed probe means "type unknown", not a
    ;; missing-FROM error; translate-expr resolves the bound value below.
    (and (instance? Column expr)
         (= "jsonb" (column-pg-type ctx ^Column expr))))))

(defn- json-column?
  "Whether `expr` is a column of the text-faithful `json` type.

   PostgreSQL gives `json` SIX operators — `->`, `->>`, `#>`, `#>>` and
   their int variants — and nothing else. It has no `=`, no `<`, no
   `@>`, no `?`, and no btree or hash operator class at all, so
   `'1'::json = '1'::json` is 42883 there. We accepted all of them
   silently, comparing the stored text."
  [ctx expr]
  (boolean
   (and (instance? Column expr)
        (= "json" (column-pg-type ctx ^Column expr)))))

(defn- reject-json-operator!
  "PostgreSQL has no such operator on `json`; raise as it does."
  [ctx op-str l r]
  (when (or (json-column? ctx l) (json-column? ctx r))
    (throw (ex-info (str "operator does not exist: json " op-str " json")
                    {:error :undefined-function
                     :sqlstate "42883"
                     :hint (str "No operator matches the given name and argument "
                                "types. You might need to add explicit type casts.")}))))

(defn- unwrap-parentheses-and-casts
  "Return the expression underneath syntax-only parentheses and casts.

   Access-path planning uses this only to recognize a conservative constant
   shape. The ordinary expression translator remains authoritative for type
   checking and evaluation."
  [expr]
  (cond
    (instance? Parenthesis expr)
    (recur (.getExpression ^Parenthesis expr))

    (instance? CastExpression expr)
    (recur (.getLeftExpression ^CastExpression expr))

    :else expr))

(defn- constant-tsquery
  "Return the canonical text of a compile-time constant tsquery expression.

   Scriptum is a candidate accelerator, so this deliberately recognizes only
   forms whose value can be derived without rows, parameters, session state,
   or SQL evaluation. Unknown forms return nil and retain the exact primary
   scan."
  [expr]
  (let [expr (unwrap-parentheses-and-casts expr)]
    (cond
      (instance? StringValue expr)
      (string-value-text expr)

      (instance? Function expr)
      (let [^Function f expr
            name (some-> (.getName f) str/lower-case
                         (str/replace-first #"^(pg_catalog|public)\\." ""))
            params (some-> (.getParameters f) vec)]
        (when (and (= 2 (count params))
                   (every? #(instance? StringValue %) params))
          (let [[config text] (mapv string-value-text params)]
            (case name
              "plainto_tsquery" (tsearch/plainto-tsquery config text)
              "phraseto_tsquery" (tsearch/phraseto-tsquery config text)
              nil))))

      :else nil)))

(defn- jsonb-canonical-operand
  "Canonicalize a literal being compared against a `jsonb` column.

   PostgreSQL's jsonb `=` compares VALUES; ours compares the stored
   CANONICAL TEXT. That works only if both sides are in the same
   canonical form, and until now only the stored side was — so
   `WHERE p = '{ \"b\":1, \"a\":2 }'` answered zero rows against a
   stored `{\"a\": 1, \"b\": 2}`, turning an equality into a test of
   how the literal happened to be spelled.

   `:pg/type` is an ident-entity fact rather than a `:db/*` key, so it
   is absent from the schema map unless enriched; fall back to the
   query, as `coerce-insert-value` does, or a column would silently
   read as not-jsonb here too.

   Residual gap: canonical TEXT equality is still finer than
   PostgreSQL's, which ignores numeric scale (`1.00` = `1`). Closing
   that needs structural comparison; see doc/jsonb-plan.md."
  [ctx resolved v]
  (if-not (string? v)
    v
    (let [attr (ctx/attr-of ctx resolved)]
      (if (and attr
               (= "jsonb" (or (get-in (:schema ctx) [attr :pg/type])
                              (params/pg-type-of-attr (:db ctx) attr))))
        (jb/serialize-jsonb v)
        v))))

(defn- unknown-literal-value
  "`[v]`: the untyped literal text `s` read as a value of `typed`'s type
   with that type's input function, or nil when `typed` has no type the
   literal should take (text, or one we cannot determine). The vector
   keeps a coerced `false` distinct from 'no coercion'.

   Mirrors `parse_coerce.c:coerce_type` -- when an `unknown` literal is
   the operand of an operator whose other side has a determined type, PG
   calls that type's typinput to produce a typed Const, and invalid text
   is an ERROR (22P02 for `int_col = 'abc'`), not a comparison that
   matches nothing."
  [ctx typed ^String s]
  (let [oid (source-oid ctx typed)
        vt (if (instance? Column typed)
             (column-vtype ctx typed)
             (some-> oid types/dh-type-for-oid))]
    (cond
      (contains? #{types/oid-money types/oid-jsonb} oid)
      [(sql-cast/cast-scalar s (types/oid->pg-name oid) {})]
      (= oid types/oid-vector) [(pg-vector/coerce s)]
      ;; A time/timetz EXPRESSION carries LocalTime/OffsetTime; a column of
      ;; those types still stores its canonical text (below: no coercion).
      (and (#{types/oid-time types/oid-timetz} oid)
           (not (instance? Column typed)))
      [(sql-cast/cast-scalar s (types/oid->pg-name oid) {:explicit? true})]
      (and (= :db.type/string vt) (contains? #{types/oid-timestamp types/oid-timestamptz} oid))
      [(sql-cast/cast-scalar s (types/oid->pg-name oid) {:prefer-local-datetime? true})]
      ;; Text needs no input function.
      (= :db.type/string vt) nil
      :else
      (if-let [parse (or (input/parser oid)
                         (some-> vt types/oid-for-dh-type input/parser))]
        [(parse s)]
        ;; Date/time, keyword and symbol storage keep the lenient reading
        ;; until the datetime decoder (consolidation plan, Phase 1.3).
        (when vt
          (let [v (coerce/coerce-unknown s vt parse-timestamp-string)]
            (when-not (identical? v s) [v])))))))

(defn- coerce-unknown-literal
  "`[v]` when `lit` is an untyped literal that takes `typed`'s type (see
   unknown-literal-value), else nil so the caller translates `lit` as it
   is. Without this, `WHERE c.oid = '16384'` compares a long to a string
   and matches nothing -- PG resolves the literal via `oidin('16384')`."
  [ctx typed lit]
  (cond
    ;; A bit-string literal compared against a bit column. Datahike has
    ;; no bit type, so a `bit`/`varbit` column stores PG's text form --
    ;; the digit run -- and the literal has to come down to that form to
    ;; match. Only for a string-typed column: against anything else the
    ;; value keeps its bit type and the normal operator rules apply.
    (and (instance? Column typed)
         (pg-bits/bit-string-literal? lit)
         (= :db.type/string (column-vtype ctx typed)))
    [(pg-bits/to-pg-text (pg-bits/bit-string-literal-value lit))]

    ;; getNotExcapedValue, not the raw body, which would undo E''
    ;; escape decoding.
    (instance? StringValue lit)
    (unknown-literal-value ctx typed (.getNotExcapedValue ^StringValue lit))))

(defn- coerce-comparison-operands
  "Apply PG-style unknown-literal coercion to a `[left right]` pair of
   AST nodes for a binary comparison. Returns `[left' right']` where
   each side is either the original AST node or a pre-resolved typed
   Clojure value (Long/Double/Boolean/UUID/Date/...). The caller's
   translate-expr branch handles both."
  [ctx left right]
  [(if-let [[v] (coerce-unknown-literal ctx right left)] v left)
   (if-let [[v] (coerce-unknown-literal ctx left right)] v right)])

(def ^:private op-sym->sql
  "The SQL spelling of a comparison operator, for PostgreSQL's
   `operator does not exist` message."
  {'= "=" 'not= "<>" '< "<" '> ">" '<= "<=" '>= ">="})

(def ^:private estimated-relation-prefixes
  "Namespaces of relations whose column types WE inferred rather than the
   user declaring them."
  ["__cte" "__sub__" "__lsub__" "__srf"])

(defn- estimated-column-type?
  "True when `e` is a column of a CTE, a derived table or a LATERAL
   relation.

   PostgreSQL knows those columns' types exactly -- it propagates them
   from the subquery's target list. We ESTIMATE them: the materialiser
   samples the rows, and a column that is NULL in every sampled row
   falls back to text. Checking an operator against an estimate raises
   on our own guess, which is what happened to asyncpg's `typeinfo`
   introspection: `ti.oid = tt.range_subtype` compared a catalog oid
   against a recursive-CTE column whose values are all NULL here, so we
   called it text and rejected a query PostgreSQL accepts."
  [ctx e]
  (boolean
   (when (instance? Column e)
     (when-let [attr (try (ctx/attr-of ctx (ctx/resolve-column
                                            ^Column e
                                            (:table-aliases ctx)
                                            (:default-table ctx)
                                            (:col-overrides ctx)
                                            (:derived-aliases ctx)
                                            (:ci-index ctx)))
                          (catch Throwable _ nil))]
       (when-let [ns- (namespace attr)]
         (some #(str/starts-with? ns- %) estimated-relation-prefixes))))))

(defn- operand-type-oid
  "An operand's type for OPERATOR resolution, or nil when PostgreSQL
   would call it UNKNOWN.

   A quoted literal and NULL are untyped constants there -- they take
   the other operand's type, so they can never make a comparison
   ill-typed. `expr-oid` reports text for both because that is the right
   answer for a PROJECTION (`SELECT 'a'` is text); it is the wrong one
   here, and using it would make `flag = 'true'` an error."
  [ctx e]
  (when-not (or (oid-infer/untyped-literal? e) (estimated-column-type? ctx e))
    (source-oid ctx e)))

(defn- check-comparison-types!
  "Raise 42883 when PostgreSQL has no operator for these operand types.

   PostgreSQL resolves an operator by finding a candidate both arguments
   coerce to implicitly; with none, `true = 1` is an ERROR, not FALSE.
   We compared anything against anything and answered, which is a wrong
   answer wearing the right shape -- a driver probing types with
   `WHERE oid = 'x'` got a row count instead of the error it tests for.

   Only fires when BOTH operand types are known: an operand we could not
   type stays lenient, which is the safe direction for a check whose
   whole risk is a false positive."
  [ctx op left right]
  (let [a (operand-type-oid ctx left)
        b (operand-type-oid ctx right)
        ga (geo-type-of-oid a)
        gb (geo-type-of-oid b)]
    ;; The geometric types have NO btree opclass in PostgreSQL, so the
    ;; comparison surface is not "all six operators" -- it is a short,
    ;; per-type list read off pg_operator. `point = point` and
    ;; `box <> box` do not exist and were answered here by comparing the
    ;; canonical TEXT, which is also the wrong order for the ones that
    ;; do exist.
    (when (or ga gb)
      (when-not (and ga gb (= ga gb) (geo/comparison-exists? ga op))
        (throw (errors/pg-error
                :undefined-function
                {:detail (str "operator does not exist: "
                              (get types/oid->pg-name a "?") " "
                              (get op-sym->sql op (str op)) " "
                              (get types/oid->pg-name b "?"))
                 :hint (str "No operator matches the given name and argument "
                            "types. You might need to add explicit type casts.")}))))
    (when-not (types/comparison-compatible? op a b)
      (throw (errors/pg-error
              :undefined-function
              {:detail (str "operator does not exist: "
                            (get types/oid->pg-name a "?") " "
                            (get op-sym->sql op (str op)) " "
                            (get types/oid->pg-name b "?"))
               :hint (str "No operator matches the given name and argument "
                          "types. You might need to add explicit type casts.")})))))

(defn translate-comparison
  "Translate a binary comparison to Datalog predicate clauses.

   Per SQL three-valued logic, `col op V` when either operand is NULL
   yields UNKNOWN, which WHERE treats as FALSE (row filtered). Our
   nullable vars (from ctx/col-var!) may be bound to the `:__null__`
   sentinel when the underlying attribute is absent. We emit an explicit
   `(not= v :__null__)` guard for each nullable operand so rows with
   NULL values are filtered regardless of the operator's own behaviour
   on the sentinel — `=`/`contains?` would already filter them, but
   `not=`/`<`/`>`/`<=`/`>=` would either pass them through (wrong) or
   throw (for numeric comparisons).

   Returns a vector of clause forms; each appearing as its own entry
   in :where is AND-ed implicitly by Datalog.

   Special-cased: `col <op> ANY/ALL(arr)` on the RHS dispatches through
   `translate-quantified-cmp` so we don't try to bind an array against
   a scalar.

   Implicit text-to-int coercion: `<long-col> = '<digits>'` (and the
   reverse) coerces the digit literal to a long. Matches PG's implicit
   `oidin('16384')` resolution that powers psql's `\\d <table>` queries."
  [ctx op left right]
  (check-comparison-types! ctx op left right)
  (if (and (instance? Function right)
           (#{"any" "all"}
            (str/lower-case (.getName ^Function right))))
    (let [^Function fn-expr right
          kind (str/lower-case (.getName fn-expr))
          params (.getParameters fn-expr)
          arr-expr (when params (first params))]
      (translate-quantified-cmp ctx op left arr-expr kind))
    (or
     ;; Implicit-join equality (`FROM a, b WHERE a.x = b.y`) between two
     ;; plain columns in a top-level conjunct: unify on a shared logic
     ;; var (hash join) instead of get-else + predicate (cross product).
     ;; Same machinery as the explicit INNER JOIN ON path.
     ;; NOT for jsonb: unifying on a shared logic var makes the join
     ;; key TEXT equality, which misses `1.00` = `1`. Fall through to
     ;; the predicate below, which uses jsonb-eq?.
     (when (and (= op '=) *conjunctive-where*
                (instance? Column left) (instance? Column right)
                ;; `current_user`, `user`, `session_user`, `current_schema`,
                ;; `localtime` ... are PG keywords that take no parentheses,
                ;; so JSqlParser surfaces them as unqualified Columns. Two
                ;; Columns here looked like an implicit join, and
                ;; `WHERE rolname = current_user` unified rolname with a
                ;; `pg_roles.current_user` attribute that does not exist --
                ;; binding nothing and answering NO ROWS for a query whose
                ;; row is right there. `translate-expr` already knows these
                ;; are values; this branch has to let them reach it.
                (not (bare-session-value-column? left))
                (not (bare-session-value-column? right))
                (not (tableoid-ref? left))
                (not (tableoid-ref? right))
                (nil? (.getArrayConstructor ^Column left))
                (nil? (.getArrayConstructor ^Column right))
                (not (jsonb-column? ctx left))
                (not (jsonb-column? ctx right))
                (not= types/oid-vector (source-oid ctx left))
                (not= types/oid-vector (source-oid ctx right))
                ;; Nor between a timestamptz and a wall clock: unifying
                ;; on the stored value compares the wall clock's UTC
                ;; reading, where PostgreSQL places it in the zone.
                (not (wall-side-against-timestamptz ctx left right))
                ;; UPDATE FROM values are constants for this invocation,
                ;; not a second Datalog relation. This gate is deliberately
                ;; UPDATE-specific; using *from-bindings* alone also catches
                ;; correlated/LATERAL machinery and changes its join plans.
                (not (and (seq params/*from-source-aliases*)
                          (some (fn [^Column c]
                                  (let [t (some-> (.getTable c) .getName unquote-ident)
                                        cn (unquote-ident (.getColumnName c))]
                                    (if t
                                      (and (contains? params/*from-source-aliases* t)
                                           (contains? (get params/*from-bindings* t) cn))
                                      (seq (params/binding-column-owners
                                            params/*from-bindings* cn)))))
                                [left right])))
                ;; NOT when either side names a table bound in
                ;; *from-bindings*. Those columns are CONSTANTS supplied
                ;; per outer row (UPDATE ... FROM (VALUES …), and a
                ;; correlated LATERAL inner), not a relation to join
                ;; against. This branch runs before translate-expr, so
                ;; it would unify `c.tid = t.id` into a join against the
                ;; real table `t` and never substitute the binding —
                ;; which made a LATERAL inner answer no rows.
                ;; ...and neither side names a LATERAL outer alias.
                ;; Inside a correlated LATERAL inner, `c.tid = t.id` is a
                ;; filter against a per-row CONSTANT, not a join against
                ;; the relation `t` — unifying them here would run before
                ;; translate-expr and the binding would never be
                ;; substituted. Gated on the lateral-specific var, not on
                ;; *from-bindings* itself: keying it off the latter
                ;; changed behaviour for every other user of it and cost
                ;; 37 asyncpg tests.
                ;;
                ;; And gated on the COLUMN, not just the alias. The set of
                ;; outer references is collected LEXICALLY by regex
                ;; (correlated-subquery-refs) while the values arrive in a
                ;; runtime map, and the two can disagree. Suppressing on the
                ;; alias alone meant that when the regex missed a reference,
                ;; the join was suppressed AND the outer table still entered
                ;; the inner FROM -- a CROSS PRODUCT. asyncpg's recursive
                ;; {typeinfo} introspection query hung outright on that.
                ;; Requiring the binding to actually supply the column makes
                ;; a miss fall back to the ordinary join: slower, but right.
                (not (some (fn [^Column c]
                             (when-let [t (some-> (.getTable c) .getName unquote-ident)]
                               (and (contains? (or params/*lateral-outer-aliases* #{}) t)
                                    (contains? (get params/*from-bindings* t)
                                               (unquote-ident (.getColumnName c))))))
                           [left right]))
                ;; ...and neither side is an UNQUALIFIED name that the
                ;; outer-level rule resolves to the outer row: that is a
                ;; constant too, and unifying it would join against the
                ;; outer relation instead.
                (not (and (seq params/*outer-scope-aliases*)
                          (some #(column-binding ctx %) [left right]))))
       (let [resolve-col #(try (ctx/resolve-column ^Column %
                                                   (:table-aliases ctx)
                                                   (:default-table ctx)
                                                   (:col-overrides ctx)
                                                   (:derived-aliases ctx) (:ci-index ctx))
                               (catch Throwable _ nil))
             l-res (resolve-col left)
             r-res (resolve-col right)
             ;; Unifying on a shared logic var makes the join key VALUE
             ;; equality, which is type-sensitive -- so two numeric
             ;; columns of different storage types would never unify and
             ;; `WHERE n = f` (numeric vs float8) answered no rows. Raw
             ;; equality also disagrees with PostgreSQL on floating NaN.
             ;; Fall through to sql-eq?, which handles both semantics.
             numeric-vtypes #{:db.type/long :db.type/double
                              :db.type/float :db.type/bigdec}
             vtype-of (fn [res]
                        (when-let [a (ctx/attr-of ctx res)]
                          (get-in (:schema ctx) [a :db/valueType])))
             lv (vtype-of l-res)
             rv (vtype-of r-res)
             cross-numeric? (and lv rv (not= lv rv)
                                 (numeric-vtypes lv) (numeric-vtypes rv))
             floating? (some #{:db.type/float :db.type/double} [lv rv])]
         (when (and l-res r-res (not cross-numeric?) (not floating?)
                    (ctx/unify-inner-equijoin! ctx l-res r-res))
           [])))
     ;; jsonb `=` / `<>` compare VALUES and are numeric-scale
     ;; INSENSITIVE, so they cannot lower to `=` on the canonical text:
     ;; `'1.00'::jsonb = '1'::jsonb` is TRUE in PostgreSQL and the texts
     ;; differ. There was already a jsonb branch, but only on the path
     ;; taken when the right operand is a BARE literal — so `j = '1'`
     ;; was right while `j = '1'::jsonb`, `'1'::jsonb = j` and
     ;; column-to-column comparison all fell through to here and
     ;; answered false. Decide it BEFORE coerce-comparison-operands,
     ;; which replaces the AST nodes this test needs.
     (let [enum-spec (when (contains? #{'< '> '<= '>=} op)
                       (enum-spec-for-exprs ctx [left right]))
           _ (when enum-spec (check-enum-labels! enum-spec [left right]))
           jsonb-cmp? (and (contains? #{'= 'not=} op)
                           (or (jsonb-column? ctx left)
                               (jsonb-column? ctx right)))
           vector-cmp? (or (= types/oid-vector (source-oid ctx left))
                           (= types/oid-vector (source-oid ctx right)))
           time-oid (some #(when (time-of-day-oid? %) %)
                          [(source-oid ctx left) (source-oid ctx right)])
           ;; timestamptz against a timestamp or date: PostgreSQL casts
           ;; the wall clock to timestamptz, i.e. places it in the session
           ;; zone, before comparing. Comparing the wall clock's UTC
           ;; reading made `tstz = ts` false under any other zone.
           shift-side (wall-side-against-timestamptz ctx left right)
           [left right] (coerce-comparison-operands ctx left right)
           ;; Each side is either an AST node (translate-expr-bound) or
           ;; a pre-resolved typed Clojure value from coerce-unknown.
           l (if (instance? net.sf.jsqlparser.expression.Expression left)
               (translate-expr ctx left) left)
           r (if (instance? net.sf.jsqlparser.expression.Expression right)
               (translate-expr ctx right) right)
           l (if (seq? l) (ctx/materialize-arg! ctx l) l)
           r (if (seq? r) (ctx/materialize-arg! ctx r) r)
           in-zone #(ctx/materialize-arg!
                     ctx (list 'datahike.pg.query-fns/sql-wall->tstz
                               (or types/*time-zone* java.time.ZoneOffset/UTC) %))
           l (if (= :left shift-side) (in-zone l) l)
           r (if (= :right shift-side) (in-zone r) r)
           guards (ctx/null-guard-clauses ctx [l r])
           enum-cmp-param
           (when enum-spec
             (let [rank (zipmap (:values enum-spec) (range))
                   cmp (case op < < > > <= <= >= >=)
                   p (symbol (str "?enum-cmp-" (swap! (:var-counter ctx) inc)))]
               (swap! (:in-params ctx) conj p)
               (swap! (:in-args ctx) conj
                      (fn [a b]
                        (cmp (get rank (str a) Long/MAX_VALUE)
                             (get rank (str b) Long/MAX_VALUE))))
               p))
           typed-cmp-param
           (when (or vector-cmp? time-oid)
             (let [cmp (case op = zero? not= (complement zero?)
                             < neg? > pos? <= #(not (pos? %)) >= #(not (neg? %)))
                   p (symbol (str "?typed-cmp-" (swap! (:var-counter ctx) inc)))
                   compare-values (if time-oid
                                    (let [timetz? (= types/oid-timetz time-oid)]
                                      (fn [a b] (compare (sql-cast/time-order-key a timetz?)
                                                         (sql-cast/time-order-key b timetz?))))
                                    pg-vector/compare-values)]
               (swap! (:in-params ctx) conj p)
               (swap! (:in-args ctx) conj
                      (fn [a b] (cmp (compare-values a b))))
               p))]
       (conj guards
             (cond
               enum-cmp-param
               [(list enum-cmp-param l r)]
               typed-cmp-param
               [(list typed-cmp-param l r)]
               (and jsonb-cmp? (= op '=))
               [(list 'datahike.pg.query-fns/jsonb-eq? l r)]
               jsonb-cmp?
               [(list 'datahike.pg.query-fns/jsonb-ne? l r)]
               :else
               ;; `=` / `<>` compare numbers by VALUE across types; see
               ;; fns/sql-eq?. The ordering operators are already
               ;; cross-type in Clojure and pass through unchanged.
               [(list (case op
                        = 'datahike.pg.query-fns/sql-eq?
                        not= 'datahike.pg.query-fns/sql-ne?
                        ;; NaN sorts above everything in PostgreSQL, so
                        ;; the ordering operators need it too -- IEEE-754
                        ;; makes all four false for any NaN operand.
                        < 'datahike.pg.query-fns/sql-lt?
                        > 'datahike.pg.query-fns/sql-gt?
                        <= 'datahike.pg.query-fns/sql-le?
                        >= 'datahike.pg.query-fns/sql-ge?
                        op)
                      l r)]))))))

(declare translate-predicate translate-predicate-false)

(defn- false-sentinel?
  "The canonical \"always false\" clause produced by EXISTS / IN-subquery
   handlers when the inner query evaluates to no rows, or by an OR whose
   every branch is constant-false. `(and false …)` short-circuits, so any
   `and` containing the sentinel is itself constant-false."
  [form]
  (cond
    (and (vector? form) (= 1 (count form)) (= '(not= 1 1) (first form)))
    true
    (and (seq? form) (= 'and (first form)))
    (some false-sentinel? (rest form))
    :else false))

(defn- predicate-clause?
  "A Datalog clause that only FILTERS: `[(f a b …)]`, with no output
   variable to bind."
  [c]
  (and (vector? c) (= 1 (count c)) (seq? (first c))))

(defn- disjunct-form
  "The boolean form a branch of an OR stands for, or nil when the branch
   is not purely a filter.

   A branch that matches data -- a pattern, a `not-join`, a nested
   `or-join` -- has to stay a relation. One that only tests already-bound
   variables is an expression, and can be evaluated as one."
  [b]
  (cond
    (predicate-clause? b) (first b)
    (and (seq? b) (= 'and (first b)))
    (let [parts (mapv disjunct-form (rest b))]
      (when (every? some? parts) (cons 'and parts)))
    :else nil))

(defn- fused-or-predicate
  "One predicate clause for an OR whose every branch only tests
   already-bound variables, in place of an `or-join` over them.

   An `or-join` is a RELATION: each branch is solved on its own and the
   results are unioned and then joined back. When a branch constrains
   only some of the shared variables -- which is the normal shape of
   `WHERE f(a) > x OR g(b) < y`, where each side mentions one of them --
   the branch does not determine the others, and the join back against
   the outer rows is quadratic. BIRD 27 (17k x 17k rows) exhausted the
   heap on exactly that; 2,000 rows already took 130 seconds where
   PostgreSQL is immediate, and the same query without the OR took one.

   Evaluating the disjunction per row instead is what SQL asks for: the
   branches bind nothing, so there is no relation to union. Returns nil
   -- leave the or-join alone -- unless every branch is a pure filter
   and every variable it reads is already bound HERE, at this point in
   the clause order."
  [ctx live-branches]
  (when-not ctx/*defer-expression-materialization*
    (when (and (:in-params ctx) (:in-args ctx) (:var-counter ctx))
      (let [forms (mapv disjunct-form live-branches)]
        (when (every? some? forms)
          (let [branch-vars (apply set/union (map ctx/collect-vars live-branches))
                outer-vars  (ctx/collect-vars @(:where-clauses ctx))]
            ;; Every variable must already be bound: a predicate cannot
            ;; introduce one, so a branch var the outer clauses have not
            ;; produced yet would be unresolvable here.
            (when (and (seq branch-vars)
                       (every? outer-vars branch-vars))
              (let [param-vars (vec (sort-by str branch-vars))
                    fn-param (symbol (str "?or-pred"
                                          (swap! (:var-counter ctx) inc)))
                    f (fn [& vals]
                        (let [bindings (zipmap param-vars vals)]
                          (boolean
                           (some (fn [form]
                                   (let [v (interpret-form form bindings)]
                                     (and (some? v) (not= :__null__ v)
                                          (not (false? v)))))
                                 forms))))]
                (swap! (:in-params ctx) conj fn-param)
                (swap! (:in-args ctx) conj f)
                [(vec (list (apply list fn-param param-vars)))]))))))))

(defn- combine-disjuncts
  "Combine per-branch clause vectors into a single OR clause form.

   Shared by the `OrExpression` branch of `translate-predicate` and the
   `AndExpression` branch of `translate-predicate-false` — De Morgan makes
   `NOT (a AND b)` a disjunction, so both need the same construction."
  [ctx branch-clauses]
  (let [;; translate-predicate returns a *vector of clauses* implicitly
        ;; ANDed; wrap it back into a single form for OR composition.
        ;; Empty vector = "no constraint" = always-true.
        mk-branch    (fn [cs]
                       (cond
                         (empty? cs)      ::always-true
                         (= 1 (count cs)) (first cs)
                         :else            (concat ['and] cs)))
        all-branches (mapv mk-branch branch-clauses)]
    (cond
      ;; Any branch always-true → OR(true, x) = true → no constraint.
      ;; Returning [] means the caller (the surrounding AND) skips it.
      (some #(= ::always-true %) all-branches)
      []

      ;; Drop constant-false branches. OR(false, x) = x.
      :else
      (let [live-branches (vec (remove false-sentinel? all-branches))]
        (cond
          ;; All branches false → OR is false. Emit one canonical
          ;; false-sentinel; the surrounding AND short-circuits and the
          ;; query returns no rows.
          (empty? live-branches)
          [[(list 'not= 1 1)]]

          ;; Single live branch → unwrap to flat clauses so the caller
          ;; keeps its vec-of-clauses shape.
          (= 1 (count live-branches))
          (let [b (first live-branches)]
            (cond
              (and (seq? b) (= 'and (first b))) (vec (rest b))
              (vector? b)                       [b]
              :else                             [b]))

          ;; Several live branches → emit OR. shared-vars =
          ;; (branch-vars ∩ outer-bound-vars). Datomic / legacy-engine
          ;; semantics: shared-vars are the bridge between branches and
          ;; the outer query (limit-context projects each branch's result
          ;; to these). Branch-locals (e.g. the ?c1 introduced inside a
          ;; correlated EXISTS subquery) must stay out of shared-vars or
          ;; the post-projection `limit-rel` mismatches across branches.
          ;; Empty intersection → use plain `or`.
          :else
          (or
           ;; Every branch a pure filter over bound variables -> one
           ;; predicate, evaluated per row, instead of a relation.
           (fused-or-predicate ctx live-branches)
           (let [branch-vars (apply set/union (map ctx/collect-vars live-branches))
                 outer-vars  (ctx/collect-vars @(:where-clauses ctx))
                 shared-vars (vec (sort-by str (set/intersection branch-vars outer-vars)))]
             [(if (seq shared-vars)
                (concat ['or-join shared-vars] live-branches)
                (concat ['or] live-branches))])))))))

(defn- ground-true?
  "Evaluate a variable-free clause form and say whether it is TRUE.

   Truthiness, except that the `:__null__` sentinel is NOT true -- it is
   UNKNOWN, which a qual rejects. `re-find` and friends answer with a
   match rather than `true`, so a bare `true?` would misread them."
  [form]
  (let [v (interpret-form form {})]
    (and (some? v) (not= :__null__ v) (not (false? v)))))

(defn- negated-clauses
  "Emit `(not <clauses>)` -- or, when the clauses mention no variables,
   decide the negation NOW and answer with a constant.

   A datalog `not` is a NOT-JOIN and needs variables to join on, so a
   ground body raises \"Join variables should not be empty\". That is
   reachable from any predicate whose operands are all literals:
   `NOT (1 = 1)`, `'aa' NOT LIKE 'a%'`."
  [clauses]
  (if (empty? (ctx/collect-vars clauses))
    (if (every? (comp ground-true? first) clauses)
      [[(list 'not= 1 1)]]   ; body is TRUE  -> its negation matches nothing
      [])                    ; body is FALSE -> its negation matches every row
    [(concat ['not] clauses)]))

(defn- two-valued-predicate?
  "True when the expression can only be TRUE or FALSE, never UNKNOWN.

   `NOT` over such an expression is a plain set complement, so no null
   guards are owed — and emitting them would be actively wrong:
   `NOT (a IS NOT NULL)` must keep exactly the rows a guard would remove."
  [e]
  (cond
    (nil? e) true
    (instance? Parenthesis e) (two-valued-predicate? (.getExpression ^Parenthesis e))
    (and (instance? ParenthesedExpressionList e)
         (= 1 (count ^ParenthesedExpressionList e)))
    (two-valued-predicate? (first ^ParenthesedExpressionList e))
    (instance? IsNullExpression e) true
    (instance? IsBooleanExpression e) true
    (instance? IsUnknownExpression e) true
    (instance? IsDistinctExpression e) true
    (instance? ExistsExpression e) true
    (instance? NotExpression e) (two-valued-predicate? (.getExpression ^NotExpression e))
    (instance? AndExpression e)
    (let [^AndExpression a e]
      (and (two-valued-predicate? (.getLeftExpression a))
           (two-valued-predicate? (.getRightExpression a))))
    (instance? OrExpression e)
    (let [^OrExpression o e]
      (and (two-valued-predicate? (.getLeftExpression o))
           (two-valued-predicate? (.getRightExpression o))))
    :else false))

(def ^:private op->may-kw
  "Binary comparison predicates that `sql-may?` can express."
  {'datahike.pg.query-fns/sql-eq? :eq
   'datahike.pg.query-fns/sql-ne? :ne
   'datahike.pg.query-fns/sql-lt? :lt
   'datahike.pg.query-fns/sql-gt? :gt
   'datahike.pg.query-fns/sql-le? :le
   'datahike.pg.query-fns/sql-ge? :ge})

(defn- may-clause
  "M(φ) -- \"φ is TRUE or UNKNOWN\" -- as a single clause, or nil when the
   translated φ has no such form.

   Recognises the shape `null-guards + one binary comparison`. The guards
   are DROPPED on purpose: they assert the operands are non-NULL, which is
   exactly the case M is meant to also admit."
  [clauses]
  (let [guard? (fn [c] (and (vector? c) (= 1 (count c)) (seq? (first c))
                            (= 'not= (ffirst c))
                            (contains? #{:__null__ nil} (nth (first c) 2 ::none))))
        body   (remove guard? clauses)]
    (when (= 1 (count body))
      (let [c (first body)]
        (when (and (vector? c) (= 1 (count c)) (seq? (first c)))
          (let [[op l r] (first c)]
            (when (and (= 3 (count (first c))) (op->may-kw op))
              [(list 'datahike.pg.query-fns/sql-may? (op->may-kw op) l r)])))))))

(defn- conjunct-spine
  "Flatten an AND spine (through parentheses) into its conjuncts."
  [e]
  (cond
    (instance? Parenthesis e) (conjunct-spine (.getExpression ^Parenthesis e))
    (and (instance? ParenthesedExpressionList e)
         (= 1 (count ^ParenthesedExpressionList e)))
    (conjunct-spine (first ^ParenthesedExpressionList e))
    (instance? AndExpression e)
    (let [^AndExpression a e]
      (into (conjunct-spine (.getLeftExpression a))
            (conjunct-spine (.getRightExpression a))))
    :else [e]))

(defn- boolean-parameter-predicate? [expr]
  (or (instance? JdbcParameter expr)
      (instance? JdbcNamedParameter expr)
      (and (instance? CastExpression expr)
           (= :boolean (types/cast-category
                        (str (.getColDataType ^CastExpression expr)))))))

(defn- boolean-parameter-value [ctx expr]
  (when (or (instance? JdbcParameter expr) (instance? JdbcNamedParameter expr))
    (when-let [oid (oid-infer/resolution-oid expr (oid-env ctx))]
      (when (not= types/oid-bool oid)
        (throw (ex-info "argument of WHERE must be type boolean"
                        {:sqlstate "42804"})))))
  (let [v (translate-expr ctx expr)]
    (if (seq? v) (ctx/materialize-arg! ctx v) v)))

(defn translate-predicate-false
  "F(φ): the clauses selecting the rows where φ evaluates to **FALSE**.

   SQL's `NOT φ` is TRUE exactly where φ is FALSE — not merely where φ
   \"is not TRUE\". A datalog `(not <goal>)` is set complement, so it keeps
   the FALSE rows *and* the UNKNOWN rows; that UNKNOWN set is precisely
   where we used to diverge from PostgreSQL. So NOT descends into φ and
   builds its false-set directly:

     F(a AND b) = F(a) OR F(b)
     F(a OR b)  = F(a) AND F(b)
     F(NOT a)   = T(a)
     F(atom)    = every operand IS NOT NULL, AND (not atom)

   The leaf rule is where UNKNOWN gets dropped: an atom with a NULL
   operand is UNKNOWN, hence not FALSE, hence not in F. Note this is not
   NNF/De Morgan rewriting — the tree is walked once and a single `not`
   is emitted per leaf, which measured ~3x cheaper than pushing negation
   down to the leaves and re-planning the resulting positive form."
  [ctx expr]
  (cond
    (instance? Parenthesis expr)
    (translate-predicate-false ctx (.getExpression ^Parenthesis expr))

    (and (instance? ParenthesedExpressionList expr)
         (= 1 (count ^ParenthesedExpressionList expr)))
    (translate-predicate-false ctx (first ^ParenthesedExpressionList expr))

    (instance? NullValue expr)
    [[(list 'not= 1 1)]]

    (boolean-parameter-predicate? expr)
    [[(list 'false? (boolean-parameter-value ctx expr))]]

    (instance? AndExpression expr)
    ;; A conjunction is FALSE exactly when it is not (TRUE or UNKNOWN), so
    ;; when every conjunct has an M-form the whole thing collapses to ONE
    ;; negation -- same plan shape, and ~2x cheaper than the De Morgan
    ;; disjunction of per-conjunct negations below. Attempt it against a
    ;; ctx snapshot: translating is side-effecting, so a partial attempt
    ;; has to be rolled back before the general path re-translates.
    (let [snap (ctx/snapshot ctx)
          mays (reduce (fn [acc c]
                         (if-let [m (may-clause (translate-predicate ctx c))]
                           (conj acc m)
                           (reduced nil)))
                       [] (conjunct-spine expr))]
      (if mays
        ;; Ground conjunction (`NOT (0 = -1 AND 1 <= 2.5)`) -- no variables to
        ;; NOT-JOIN on, same problem as the ground atom below.
        (negated-clauses mays)
        (do (ctx/restore! ctx snap)
            (let [^AndExpression e expr]
              (combine-disjuncts ctx [(translate-predicate-false ctx (.getLeftExpression e))
                                      (translate-predicate-false ctx (.getRightExpression e))])))))

    (instance? OrExpression expr)
    (let [^OrExpression e expr]
      (into (translate-predicate-false ctx (.getLeftExpression e))
            (translate-predicate-false ctx (.getRightExpression e))))

    (instance? NotExpression expr)
    (translate-predicate ctx (.getExpression ^NotExpression expr))

    :else
    (let [inner (translate-predicate ctx expr)]
      (cond
        ;; φ is unconstrained (always TRUE) → never FALSE.
        (empty? inner) [[(list 'not= 1 1)]]
        ;; φ is constant-false → F(φ) is every row.
        (every? false-sentinel? inner) []

        ;; No variables anywhere in φ -- `NOT (1 = 1)`, or the constant
        ;; disjunct of `NOT (i = 10 OR 2.5 <> 0)`. See `negated-clauses`.
        (empty? (ctx/collect-vars inner))
        (negated-clauses inner)

        :else
        (let [;; DERIVE the guards from the operand vars rather than
              ;; hoisting whichever ones happen to be present: the
              ;; equality path emits none, because a NULL equals nothing
              ;; and the guard is redundant right up until you negate it.
              guards (when-not (two-valued-predicate? expr)
                       (ctx/null-guard-clauses
                        ctx (into #{} (filter symbol?) (flatten (seq inner)))))]
          (conj (vec guards) (concat ['not] inner)))))))

(defn- keyed-disjunction-column [ctx aliases expr]
  (when (instance? Column expr)
    (let [^Column column expr
          alias (some-> (.getTable column) .getName unquote-ident)]
      (when (and (contains? aliases alias)
                 (not (seq (ctx/inheritance-branches ctx alias)))
                 (nil? (.getArrayConstructor column))
                 (#{types/oid-int2 types/oid-int4 types/oid-int8} (source-oid ctx column)))
        (let [resolved (ctx/resolve-column column (:table-aliases ctx) (:default-table ctx)
                                           (:col-overrides ctx) (:derived-aliases ctx) (:ci-index ctx))
              attr (ctx/attr-of ctx resolved)
              spec (get (:schema ctx) attr)]
          (when (and (= :db.type/long (:db/valueType spec))
                     (= :db.cardinality/one (:db/cardinality spec)))
            [alias attr]))))))

(defn translate-keyed-disjunction
  "Compile a WHERE disjunction between two base relations to keyed joins on
   their entity pairs. All terms must be equality between stored integer
   columns from opposite sides. Missing datoms exclude SQL NULLs. The
   shared entity pair keeps bag multiplicity and prevents a match in more
   than one term from producing the pair twice."
  [ctx aliases expr]
  (when (instance? OrExpression expr)
    (let [or? #(instance? OrExpression %)
          terms (remove or?
                        (tree-seq or?
                                  (fn [^OrExpression node]
                                    [(.getLeftExpression node) (.getRightExpression node)])
                                  expr))
          pairs (mapv (fn [term]
                        (when (instance? EqualsTo term)
                          (let [^EqualsTo equality term
                                [la :as left] (keyed-disjunction-column ctx aliases (.getLeftExpression equality))
                                [ra :as right] (keyed-disjunction-column ctx aliases (.getRightExpression equality))]
                            (when (and left right (not= la ra))
                              [left right]))))
                      terms)]
      (when (every? some? pairs)
        (let [entity (fn [alias] (ctx/entity-var! ctx alias))
              shared (mapv entity (sort aliases))]
          [(apply list 'or-join shared
                  (map (fn [[[left la] [right ra]]]
                         (let [key (ctx/fresh-var! ctx)]
                           (list 'and [(entity left) la key] [(entity right) ra key])))
                       pairs))])))))

(defn translate-predicate
  "Translate a JSqlParser WHERE expression to Datalog :where clauses.
   Returns a vector of clause forms."
  [ctx expr]
  (cond
    ;; `= ANY (subquery)` is IN; `<> ALL (subquery)` is NOT IN.
    (quantified-subquery->in expr)
    (translate-predicate ctx (quantified-subquery->in expr))

    (instance? AndExpression expr)
    (let [^AndExpression e expr]
      (into (translate-predicate ctx (.getLeftExpression e))
            (translate-predicate ctx (.getRightExpression e))))

    (instance? OrExpression expr)
    ;; Inside a disjunct, data-pattern emission is unsound (it would
    ;; constrain rows the other branch should keep) — force the
    ;; predicate paths.
    (let [^OrExpression e expr]
      (combine-disjuncts
       ctx (binding [*conjunctive-where* false]
             [(translate-predicate ctx (.getLeftExpression e))
              (translate-predicate ctx (.getRightExpression e))])))

    (row-comparison-expression? expr)
    (let [result (translate-row-comparison ctx expr)]
      [[(list 'true? result)]])

    (instance? Matches expr)
    (let [^Matches e expr
          left-expr (.getLeftExpression e)
          right-expr (.getRightExpression e)
          l (translate-expr ctx left-expr)
          r (translate-expr ctx right-expr)
          candidate-query (constant-tsquery right-expr)
          column (unwrap-parentheses-and-casts left-expr)]
      ;; Record only a resolved tsvector-column / constant-tsquery shape. A
      ;; parameter or row-dependent query remains an exact primary scan until
      ;; execution-time candidate planning has a stable value to bind.
      (when (and *conjunctive-where* (instance? Column column) candidate-query)
        (let [resolved (ctx/resolve-column
                        column (:table-aliases ctx) (:default-table ctx)
                        (:col-overrides ctx) (:derived-aliases ctx) (:ci-index ctx))
              attr (ctx/attr-of ctx resolved)
              alias (cond
                      (and (vector? resolved) (= :aliased (first resolved)))
                      (second resolved)

                      (keyword? resolved) (namespace resolved)
                      :else nil)]
          (when (and attr alias)
            (swap! (:text-search-candidates ctx) conj
                   {:entity-var (ctx/entity-var! ctx alias)
                    :attribute attr
                    :query candidate-query}))))
      [[(list 'datahike.pg.tsearch/ts-match? l r)]])

    (instance? EqualsTo expr)
    (let [^EqualsTo e expr
          left (.getLeftExpression e)
          right (.getRightExpression e)
          ;; Here as well as in translate-comparison: the index fast
          ;; paths below (bind-col-param! / bind-col-value!) never reach
          ;; it, and they are exactly the shape `col = <literal>` takes.
          _ (check-comparison-types! ctx '= left right)]
      ;; Special case: col = ANY(...) / col = ALL(...)
      ;;  - Literal ARRAY[…] or '{…}' → expand to or-join over literals
      ;;    (no allocation, best-planner hints)
      ;;  - Runtime expr (fn result, column) → bind the array at runtime
      ;;    and call pg-arr/member? (for ANY) or pg-arr/all-match? (ALL)
      ;; `col = ANY/ALL(…)` -- the same lowering every other comparison
      ;; operator goes through. This branch had its OWN literal expansion
      ;; and its OWN runtime (pg-arr/member?, all-match? over `=`), which
      ;; is how the int2vector fix had to be made three times and how the
      ;; `=` form came to disagree with the `>` form about NULL elements.
      (if-let [[kind arr-expr] (quantified-rhs right)]
        (translate-quantified-cmp ctx '= left arr-expr kind)
        ;; Special case: column = value can be a ground filter. Skip
        ;; the fast-path when the Column carries an ArrayConstructor
        ;; (e.g. `xs[2]`) — that needs translate-expr's subscript
        ;; rewrite, which the fast-path bypasses by routing straight
        ;; through resolve-column / col-var!.
        (if (and *conjunctive-where*
                 (instance? Column left)
                 (not (tableoid-ref? left))
                 (not= types/oid-vector (source-oid ctx left))
                 (nil? (.getArrayConstructor ^Column left))
                 (instance? JdbcParameter right)
                 (not (precise-timestamp-column? ctx left))
                 (not (time-of-day-oid? (source-oid ctx left)))
                 ;; A column that is really an OUTER row's value is a
                 ;; constant, not a relation to seek -- see column-binding.
                 (not (column-binding ctx left)))
          ;; col = $N in a top-level conjunct: index-seekable data
          ;; pattern with the :in-bound param var (Parse time), or the
          ;; value-bound pattern when *bound-params* already inlined the
          ;; literal (Execute-time re-translation).
          (let [resolved (ctx/resolve-column left
                                             (:table-aliases ctx)
                                             (:default-table ctx)
                                             (:col-overrides ctx)
                                             (:derived-aliases ctx) (:ci-index ctx))
                pv (->> (translate-expr ctx right)
                        (jsonb-canonical-operand ctx resolved)
                        (column-storage-value ctx resolved))]
            (cond
              (and (symbol? pv) (ctx/bind-col-param! ctx resolved pv)) []
              (and (not (symbol? pv)) (ctx/bind-col-value! ctx resolved pv)) []
              :else
              ;; Fallback: classic get-else + equality (repeated
              ;; translate-expr on the same JdbcParameter returns the
              ;; cached ?pN without duplicating :in-args).
              (let [v (ctx/col-var! ctx resolved)
                    guards (ctx/null-guard-clauses ctx [v])
                    equality-fn (if (jsonb-column? ctx left)
                                  'datahike.pg.query-fns/jsonb-eq?
                                  'datahike.pg.query-fns/sql-eq?)]
                (conj guards [(list equality-fn v pv)]))))
          (if (and (instance? Column left)
                   (not (tableoid-ref? left))
                   (not= types/oid-vector (source-oid ctx left))
                   (nil? (.getArrayConstructor ^Column left))
                   ;; `outer.col = 1` inside a correlated subquery compares
                   ;; two CONSTANTS. Taking this branch compiled it to a data
                   ;; pattern -- \"some row of outer has col 1\" -- which is
                   ;; true for every outer row once any row qualifies.
                   (not (column-binding ctx left))
                   (or (instance? LongValue right)
                       (instance? DoubleValue right)
                       (instance? StringValue right)))
            (let [resolved (ctx/resolve-column left
                                               (:table-aliases ctx)
                                               (:default-table ctx)
                                               (:col-overrides ctx)
                                               (:derived-aliases ctx) (:ci-index ctx))
                ;; PG-style unknown-literal coercion: `<typed-col> = '<lit>'`
                ;; routes the literal through the column's typinput when
                ;; it parses cleanly (oidin/int8in/numericin/boolin/…).
                ;; See coerce/coerce-unknown for the dispatch.
                  coerced (coerce-unknown-literal ctx left right)
                  val (->> (if coerced (first coerced) (translate-expr ctx right))
                           (jsonb-canonical-operand ctx resolved)
                           (column-storage-value ctx resolved))]
              (cond
                (and (vector? resolved) (= :db-id (first resolved)))
              ;; db_id = N → bind entity var
                (let [evar (ctx/entity-var! ctx (second resolved))]
                  [[(list '= evar val)]])
              ;; Top-level conjunct on a plain column with a
              ;; matching-typed constant → value-bound data pattern
              ;; [?e :attr v]: an indexable clause instead of a
              ;; get-else scan + equality predicate over every row.
                ;; jsonb `=` compares VALUES, and PostgreSQL's is
                ;; numeric-scale insensitive, so it cannot be a datom
                ;; pattern or a plain `=` on the canonical text — those
                ;; answer false for `1.00` vs `1`. Emit the structural
                ;; predicate instead; it fast-paths on text equality, and
                ;; nothing is lost by skipping the value-bound pattern
                ;; because jsonb attributes are never `:db/index`ed.
                (jsonb-column? ctx left)
                (let [v (ctx/col-var! ctx resolved)]
                  [[(list 'datahike.pg.query-fns/jsonb-eq? v val)]])

                (and *conjunctive-where* (ctx/bind-col-value! ctx resolved val))
                []
              ;; Regular column = value (including aliased columns)
                :else
                (let [v (ctx/col-var! ctx resolved)]
                  [[(list 'datahike.pg.query-fns/sql-eq? v val)]])))
            (translate-comparison ctx '= (.getLeftExpression e) (.getRightExpression e))))))

    (instance? NotEqualsTo expr)
    (let [^NotEqualsTo e expr
          left (.getLeftExpression e)
          right (.getRightExpression e)
          _ (check-comparison-types! ctx 'not= left right)]
      ;; Special case: col <> ALL(ARRAY[...]) → translate as NOT IN (same
      ;; semantics), which keeps the O(1) set predicate for a literal list.
      ;; A RUNTIME array (a column, a function result) and the `<> ANY` form
      ;; have no literal list to build, and both fell through to a plain
      ;; comparison against the Function node -- `2 <> ALL(arr)` compared the
      ;; number to the call itself and matched the wrong rows.
      (if (and (instance? Function right)
               (= "all" (str/lower-case (.getName ^Function right))))
        (let [^Function fn-expr right
              params (.getParameters fn-expr)
              arr-expr (when params (first params))]
          ;; The same element reader the other ANY/ALL paths use: this
          ;; copy kept `'{1,2}'`'s elements as strings, so `<> ALL` over
          ;; an integer column excluded nothing.
          (let [array-elements (literal-array-elements ctx arr-expr left)]
            (if array-elements
              (let [col (translate-expr ctx left)
                    elements array-elements
                    non-null-vals (filterv some? elements)
                    shared-vars (vec (sort-by str (ctx/collect-vars col)))
                    guards (ctx/null-guard-clauses ctx [col])]
                (cond
                ;; NOT IN with NULL in the list → always empty (SQL standard)
                  (some nil? elements)
                  [[(list 'not= col col)]]
                ;; NOT IN with empty list → all rows match
                  (empty? non-null-vals)
                  []
                  :else
                  (conj guards (list 'not [(list 'contains? (set non-null-vals) col)]))))
            ;; Runtime array expression: no literal list to build, so use the
            ;; value-position translation and collapse it at the qual.
              (let [v (translate-predicate-expr ctx expr)
                    v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
                [[(list 'true? v)]]))))
        (if (and (instance? Function right)
                 (= "any" (str/lower-case (.getName ^Function right))))
          (let [v (translate-predicate-expr ctx expr)
                v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
            [[(list 'true? v)]])
          (translate-comparison ctx 'not= left right))))

    (instance? GreaterThan expr)
    (let [^GreaterThan e expr]
      (translate-comparison ctx '> (.getLeftExpression e) (.getRightExpression e)))

    (instance? GreaterThanEquals expr)
    (let [^GreaterThanEquals e expr]
      (translate-comparison ctx '>= (.getLeftExpression e) (.getRightExpression e)))

    (instance? MinorThan expr)
    (let [^MinorThan e expr]
      (translate-comparison ctx '< (.getLeftExpression e) (.getRightExpression e)))

    (instance? MinorThanEquals expr)
    (let [^MinorThanEquals e expr]
      (translate-comparison ctx '<= (.getLeftExpression e) (.getRightExpression e)))

    (instance? Between expr)
    (let [^Between e expr
          not-between? (.isNot e)
          left-ast (.getLeftExpression e)
          lo-ast (.getBetweenExpressionStart e)
          hi-ast (.getBetweenExpressionEnd e)
          _ (check-comparison-types! ctx '>= left-ast lo-ast)
          _ (check-comparison-types! ctx '<= left-ast hi-ast)
          col (translate-expr ctx left-ast)
          ;; PG-style typinput on each bound when LHS is a typed Column
          ;; — `oid BETWEEN '16000' AND '17000'` and similar.
          coerce-bound (fn [bound-ast]
                         (if-let [[v] (when (instance? Column left-ast)
                                        (coerce-unknown-literal ctx left-ast bound-ast))]
                           v
                           (translate-expr ctx bound-ast)))
          lo (coerce-bound lo-ast)
          hi (coerce-bound hi-ast)]
      ;; One predicate per form, not a disjunction and not a pair of
      ;; comparisons. `(or [(< col lo)] [(> col hi)])` binds different var
      ;; sets in its two branches, which datalog rejects the moment lo and
      ;; hi are different variables (`id NOT BETWEEN 0 AND i`). And the
      ;; comparisons go through sql-le?, which orders NaN as PostgreSQL
      ;; does; clojure.core's `<=` does not.
      ;; NO null-guards: the predicates decide NULL themselves, under the
      ;; Kleene AND. Guarding all three operands non-NULL first would drop
      ;; the rows where `1 NOT BETWEEN 3 AND NULL` is TRUE.
      [[(list (if not-between?
                'datahike.pg.query-fns/sql-not-between?
                'datahike.pg.query-fns/sql-between?)
              col lo hi)]])

    (instance? IsNullExpression expr)
    (let [^IsNullExpression e expr
          not-null? (.isNot e)
          inner (.getLeftExpression e)]
      (if (and (instance? Column inner)
               (not (bare-session-value-column? inner))
               ;; An outer row's column is a value, tested below.
               (not (column-binding ctx inner)))
        (let [^Column col inner
              resolved (ctx/resolve-column col
                                           (:table-aliases ctx)
                                           (:default-table ctx)
                                           (:col-overrides ctx)
                                           (:derived-aliases ctx) (:ci-index ctx))]
          (cond
            ;; db_id IS NULL doesn't make sense
            (and (vector? resolved) (= :db-id (first resolved)))
            []

            ;; For IS NULL / IS NOT NULL: use get-else to detect missing attributes.
            ;; This is consistent with our NULL synthesis approach.
            :else
            (let [;; Determine attr keyword and entity var
                  [alias-key kw]
                  (cond
                    (and (vector? resolved) (= :aliased (first resolved)))
                    [(nth resolved 1) (ctx/attr-of ctx resolved)]
                    :else
                    ;; INHERITS: this branch did no resolution at all, so
                    ;; `WHERE inherited_col IS NULL` was inverted — the
                    ;; child-namespace attr is always absent, making the
                    ;; test true for every row.
                    [(namespace resolved) (ctx/attr-of ctx resolved)])
                  _ (ctx/validate-column! ctx kw)
                  evar (ctx/entity-var! ctx alias-key)
                  ;; Relation membership is established by the enclosing
                  ;; SELECT or DML row matcher, independently of this column.
                  val-var (ctx/fresh-var! ctx)]
              ;; Add get-else pattern: [(get-else $ ?e :attr :__null__) ?v]
              (ctx/add-clause! ctx [(list 'get-else '$ evar kw :__null__) val-var])
              (if not-null?
                ;; IS NOT NULL → value is not the sentinel
                [[(list 'not= val-var :__null__)]]
                ;; IS NULL → value is the sentinel
                [[(list '= val-var :__null__)]]))))
        ;; Non-column IS NULL — e.g. `(p->'k') IS NULL`.
        ;;
        ;; SQL NULL arrives here as the `:__null__` sentinel, not as
        ;; nil: a datalog function binding that yields nil filters the
        ;; row, so every fn that can produce NULL returns the sentinel
        ;; instead. Testing `nil?` therefore answered FALSE for a value
        ;; that IS SQL NULL — `p->'missing' IS NULL` said false where
        ;; PostgreSQL says true. Accept both.
        (let [v (translate-expr ctx inner)
              v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
          (if not-null?
            [[(list 'datahike.pg.query-fns/sql-not-null? v)]]
            [[(list 'datahike.pg.query-fns/sql-null? v)]]))))

    ;; col IS TRUE / col IS FALSE / col IS NOT TRUE / col IS NOT FALSE
    (instance? IsBooleanExpression expr)
    (let [^IsBooleanExpression e expr
          is-true? (.isTrue e)
          is-not? (.isNot e)
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          target (if is-true? true false)]
      (if is-not?
        ;; IS NOT TRUE → (not= col true) or IS NOT FALSE → (not= col false)
        [[(list 'not= col target)]]
        ;; IS TRUE → (= col true) or IS FALSE → (= col false)
        [[(list '= col target)]]))

    ;; col IS [NOT] UNKNOWN — for a boolean, UNKNOWN is exactly NULL.
    (instance? IsUnknownExpression expr)
    (let [^IsUnknownExpression e expr
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)]
      (if (.isNot e)
        [[(list 'datahike.pg.query-fns/sql-not-null? col)]]
        [[(list 'datahike.pg.query-fns/sql-null? col)]]))

    ;; a IS [NOT] DISTINCT FROM b — the NULL-aware `<>`.
    (instance? IsDistinctExpression expr)
    (let [^IsDistinctExpression e expr
          _ (check-comparison-types! ctx '= (.getLeftExpression e) (.getRightExpression e))
          l (translate-expr ctx (.getLeftExpression e))
          l (if (seq? l) (ctx/materialize-arg! ctx l) l)
          r (translate-expr ctx (.getRightExpression e))
          r (if (seq? r) (ctx/materialize-arg! ctx r) r)]
      [[(list (if (.isNot e)
                'datahike.pg.query-fns/sql-not-distinct?
                'datahike.pg.query-fns/sql-distinct?)
              l r)]])

    ;; col ~ 'pattern' / col !~ 'pattern' / col ~* 'pattern' / col !~* 'pattern'
    (instance? RegExpMatchOperator expr)
    (let [^RegExpMatchOperator e expr
          op-type (str (.getOperatorType e))
          _ (check-pattern-match-operands!
             ctx (regex-operator-symbol op-type)
             (.getLeftExpression e) (.getRightExpression e) false)
          negate? (or (= op-type "NOT_MATCH_CASESENSITIVE")
                      (= op-type "NOT_MATCH_CASEINSENSITIVE"))
          case-insensitive? (or (= op-type "MATCH_CASEINSENSITIVE")
                                (= op-type "NOT_MATCH_CASEINSENSITIVE"))
          col (translate-expr ctx (.getLeftExpression e))
          col (if (seq? col) (ctx/materialize-arg! ctx col) col)
          right (.getRightExpression e)
          pattern (translate-expr ctx right)
          ;; Distinguish a parse-time-known regex literal from a
          ;; parameter placeholder. JdbcParameter / JdbcNamedParameter
          ;; turn into ParamRef records that cannot be `re-pattern`-ed
          ;; until Bind. For literals we compile once; for params we
          ;; defer compilation into the matcher closure.
          literal? (or (instance? StringValue right)
                       (string? pattern))
          ;; Two reasons we go through an in-param matcher rather than
          ;; emitting `[(re-find #"…" col)]` directly:
          ;;  (1) Datahike does not resolve nested fn calls inside a
          ;;      single predicate, so `[(not (re-find …))]` silently
          ;;      treats the inner call as opaque-truthy.
          ;;  (2) Datalog `(not […])` clauses don't compose with `or-join`
          ;;      when sibling branches reference different vars
          ;;      (Metabase's getSchemas idiom).
          matcher
          (if literal?
            (let [pat-str (str pattern)
                  re-str  (if case-insensitive? (str "(?i)" pat-str) pat-str)
                  re-obj  (re-pattern re-str)]
              (if negate?
                (fn [s] (and (some? s) (not (.find (.matcher ^java.util.regex.Pattern re-obj (str s))))))
                (fn [s] (and (some? s) (boolean (.find (.matcher ^java.util.regex.Pattern re-obj (str s))))))))
            ;; Parameter pattern: compile per-row (cheap; pgjdbc only
            ;; sends a regex param across a connection a handful of
            ;; times during sync). Cache the most recent (str pat) so
            ;; subsequent rows reuse the compiled Pattern.
            (let [cache (volatile! [nil nil])]
              (fn [pat-arg s]
                (and (some? s)
                     (some? pat-arg)
                     (not= :__null__ pat-arg)
                     (let [pat-str (str pat-arg)
                           re-str  (if case-insensitive? (str "(?i)" pat-str) pat-str)
                           [last-str ^java.util.regex.Pattern last-pat] @cache
                           p (if (= last-str re-str)
                               last-pat
                               (let [np (try (re-pattern re-str)
                                             (catch Throwable _ nil))]
                                 (vreset! cache [re-str np])
                                 np))
                           hit? (and p (.find (.matcher ^java.util.regex.Pattern p (str s))))]
                       (if negate? (not hit?) (boolean hit?)))))))
          fn-param (symbol (str "?re-match" (swap! (:var-counter ctx) inc)))
          _ (swap! (:in-params ctx) conj fn-param)
          _ (swap! (:in-args ctx) conj matcher)
          ;; Null-guard: SQL says NULL col → UNKNOWN → FALSE. Matcher
          ;; tolerates :__null__ via some? check, but the explicit guard
          ;; keeps the predicate consistent with the LIKE / `=` shapes.
          guards (ctx/null-guard-clauses ctx [col])
          pred-form (if literal?
                      (list fn-param col)
                      (list fn-param pattern col))]
      (conj guards [pred-form]))

    (instance? LikeExpression expr)
    (let [^LikeExpression e expr
          not-like? (.isNot e)
          case-insensitive? (.isCaseInsensitive e)
          _ (check-pattern-match-operands!
             ctx (str (when not-like? "!") "~~" (when case-insensitive? "*"))
             (.getLeftExpression e) (.getRightExpression e) true)
          col (translate-expr ctx (.getLeftExpression e))
          right-expr (.getRightExpression e)
          pattern (translate-expr ctx right-expr)
          ;; ESCAPE character (default: backslash per PostgreSQL).
          ^Character escape-char (like-escape-char e)
          ;; Compile the SQL LIKE pattern → Java regex source. Same
          ;; rules whether the pattern is known at parse time or not:
          ;;   %  → .*       _  → .       <esc>X → literal X
          ;;   anything else → Pattern/quote
          like->regex (fn [^String pat-str]
                        (let [sb (StringBuilder. "^")]
                          (loop [i 0]
                            (when (< i (count pat-str))
                              (let [c (.charAt pat-str i)]
                                (if (= c (.charValue escape-char))
                                  (if (< (inc i) (count pat-str))
                                    (do (.append sb (java.util.regex.Pattern/quote
                                                     (str (.charAt pat-str (inc i)))))
                                        (recur (+ i 2)))
                                    (recur (inc i)))
                                  (case c
                                    \% (do (.append sb ".*") (recur (inc i)))
                                    \_ (do (.append sb ".") (recur (inc i)))
                                    (do (.append sb (java.util.regex.Pattern/quote (str c)))
                                        (recur (inc i))))))))
                          (.append sb "$")
                          (str sb)))
          ;; Same gate as RegExpMatchOperator: pre-compile only when the
          ;; right side is an actual literal. With Extended Query, pgjdbc
          ;; rewrites every LIKE-pattern literal to a JdbcParameter so
          ;; the SQL reaches us as `LIKE $1 ESCAPE '\'` — `pattern` is a
          ;; logic-var symbol then, and (str pattern) yields `?p1`,
          ;; which compiled as a regex never matches anything. Defer
          ;; compilation to per-row when the pattern isn't a literal.
          literal? (or (instance? StringValue right-expr)
                       (string? pattern))
          ;; Null-guard: re-find on :__null__ would throw; SQL says
          ;; NULL col → UNKNOWN → FALSE.
          guards (ctx/null-guard-clauses ctx [col])]
      (if literal?
        (let [regex-str (cond-> (like->regex (str pattern))
                          case-insensitive? (->> (str "(?i)")))
              re-obj (re-pattern regex-str)
              pred [(list 're-find re-obj col)]]
          (if not-like?
            (into guards (negated-clauses [pred]))
            (conj guards pred)))
        ;; Parameter pattern → register an in-param matcher fn.
        ;; Cache the last (str pat) so re-Bind/re-Execute on the same
        ;; portal reuses the compiled Pattern.
        (let [cache (volatile! [nil nil])
              matcher (fn [pat-arg s]
                        (and (some? s)
                             (not= :__null__ s)
                             (some? pat-arg)
                             (not= :__null__ pat-arg)
                             (let [pat-str (str pat-arg)
                                   re-str (cond-> (like->regex pat-str)
                                            case-insensitive? (->> (str "(?i)")))
                                   [last-str ^java.util.regex.Pattern last-pat] @cache
                                   p (if (= last-str re-str)
                                       last-pat
                                       (let [np (try (re-pattern re-str)
                                                     (catch Throwable _ nil))]
                                         (vreset! cache [re-str np])
                                         np))]
                               (and p (boolean (.find (.matcher ^java.util.regex.Pattern p
                                                                (str s))))))))
              fn-param (symbol (str "?like" (swap! (:var-counter ctx) inc)))
              result-var (ctx/fresh-var! ctx)
              col' (if (seq? col) (ctx/materialize-arg! ctx col) col)
              pat' (if (seq? pattern) (ctx/materialize-arg! ctx pattern) pattern)]
          (swap! (:in-params ctx) conj fn-param)
          (swap! (:in-args ctx) conj matcher)
          (swap! (:where-clauses ctx) conj
                 [(list fn-param pat' col') result-var])
          (if not-like?
            (conj guards [(list 'not result-var)])
            (conj guards [(list 'identity result-var)])))))

    (instance? NotExpression expr)
    (let [^NotExpression e expr
          inner-expr (.getExpression e)
          ;; JSqlParser wraps NOT (expr) parenthesized groups as ParenthesedExpressionList.
          ;; Unwrap single-element lists to get the actual expression (e.g., OrExpression).
          inner-expr (if (and (instance? ParenthesedExpressionList inner-expr)
                              (= 1 (count ^ParenthesedExpressionList inner-expr)))
                       (first ^ParenthesedExpressionList inner-expr)
                       inner-expr)]
      ;; Special case: NOT EXISTS → handle as EXISTS with negated logic
      (if (instance? ExistsExpression inner-expr)
        (let [^ExistsExpression exists-expr inner-expr]
          ;; Temporarily set isNot and delegate to EXISTS handler
          (translate-predicate ctx (doto (ExistsExpression.) (.setNot true)
                                         (.setRightExpression (.getRightExpression exists-expr)))))
        ;; `NOT φ` selects exactly the rows where φ is FALSE. Under
        ;; negation a data pattern is unsound (it would constrain the
        ;; outer query, not the negated branch) — predicate paths only.
        (binding [*conjunctive-where* false]
          (translate-predicate-false ctx inner-expr))))

    (instance? InExpression expr)
    (let [^InExpression e expr
          not-in? (.isNot e)
          left-ast (.getLeftExpression e)
          left-asts (in-left-asts left-ast)
          row-in? (> (count left-asts) 1)
          left-oids (mapv #(operand-type-oid ctx %) left-asts)
          left-values (mapv #(translate-expr ctx %) left-asts)
          col (first left-values)
          right (.getRightExpression e)
          inner (when (instance? ParenthesedSelect right)
                  (.getSelect ^ParenthesedSelect right))
          corr-refs (when inner
                      (correlated-subquery-refs inner (outer-alias-set ctx) (ctx-level ctx)))
          _ (when inner
              (analyze-in-subquery! ctx left-asts inner corr-refs))
          subquery-values-var (when (and inner (not row-in?) (not (seq corr-refs)))
                                (uncorrelated-in-values-var! ctx inner))
          subquery-rows-var (when (and inner row-in? (not (seq corr-refs)))
                              (uncorrelated-in-rows-var! ctx inner left-oids))
          _ (when (and row-in? (not inner))
              (throw (errors/pg-error
                      :feature-not-supported
                      {:message "row-valued IN with a literal row list is not implemented"})))
          ;; PG-style typinput: when the LHS is a typed Column, route
          ;; each unknown StringValue in the IN-list through the
          ;; column's typinput. Mirrors `c.oid IN ('16384','16385')`
          ;; from pgjdbc's getColumns probe.
          translate-in-elem (fn [el]
                              (check-comparison-types! ctx '= left-ast el)
                              (if-let [[v] (when (instance? Column left-ast)
                                             (coerce-unknown-literal ctx left-ast el))]
                                v
                                (translate-expr ctx el)))
          vals (cond
                 (instance? ParenthesedExpressionList right)
                 (mapv translate-in-elem ^ParenthesedExpressionList right)

                 (instance? ExpressionList right)
                 (mapv translate-in-elem ^ExpressionList right)

                 ;; Subquery: execute it and extract single-column values
                 (instance? ParenthesedSelect right)
                 nil

                 :else
                 (throw (ex-info "unsupported IN expression form"
                                 {:error :feature-not-supported
                                  :feature (str "IN with right-hand of type "
                                                (.getName ^Class (type right)))
                                  :expr (str right)})))
          ;; A NULL in the list is nil from a LITERAL list but the
          ;; `:__null__` sentinel from a SUBQUERY, and only nil was being
          ;; filtered. So the sentinel stayed in the membership set and
          ;; `WHERE i IN (SELECT k …)` matched the rows where i IS NULL
          ;; against the subquery's NULL; and the `NOT IN` NULL rule below
          ;; never fired for a subquery, so `i NOT IN (SELECT k …)`
          ;; returned rows where PostgreSQL returns none.
          null-val?     (fn [v] (or (nil? v) (= :__null__ v)))
          non-null-vals (filterv (complement null-val?) vals)
          has-null-val? (boolean (some null-val? vals))
          ;; Detect parameterised values — JdbcParameter substitution
          ;; emits `?pN` symbols. A `(contains? #{?p1} ?col)` clause
          ;; would compare ?col against the literal var, never matching.
          ;; For these, fall back to per-value equality which Datahike
          ;; resolves param vars correctly. Pure-literal lists keep
          ;; using the O(1) hash-set predicate.
          has-param? (some symbol? non-null-vals)
          guards (ctx/null-guard-clauses ctx [col])]
      (if inner
        (let [result-var (cond
                           (and row-in? (seq corr-refs))
                           (correlated-row-in-var! ctx left-values left-oids
                                                   inner corr-refs not-in?)

                           row-in?
                           (row-in-result-var! ctx subquery-rows-var left-values not-in?)

                           (seq corr-refs)
                           (correlated-in-var! ctx col inner corr-refs not-in?)

                           :else
                           (let [base (list 'datahike.pg.query-fns/sql-in3?
                                            subquery-values-var col)
                                 form (if not-in?
                                        (list 'datahike.pg.query-fns/sql-not3
                                              (ctx/materialize-arg! ctx base))
                                        base)]
                             (ctx/materialize-arg! ctx form)))]
          ;; WHERE admits only TRUE. SQL UNKNOWN is a truthy sentinel in
          ;; Clojure, so an identity predicate would incorrectly keep it.
          [[(list 'true? result-var)]])
        (cond
        ;; NOT IN with NULL in the list → always empty (SQL standard):
        ;; `x NOT IN (…, NULL)` is UNKNOWN for every x that matches
        ;; nothing else, and FALSE for one that does.
          (and not-in? has-null-val?)
          [[(list 'not= col col)]]

        ;; NOT IN with empty list → all rows match (everything is NOT IN {})
          (and not-in? (empty? non-null-vals))
          []

        ;; NOT IN with parameterised values — emit per-value not= guards
        ;; (one parameter per row of the list). Datahike conjoins them:
        ;; col matches NOT IN iff every (not= col p_i) holds.
          (and not-in? has-param?)
          (into guards
                (mapv (fn [v] [(list 'datahike.pg.query-fns/sql-ne? col v)]) non-null-vals))

        ;; NOT IN literal list — set-based predicate wrapped in `not`.
        ;; Using `(or-join ...)` with many branches explodes Datahike's
        ;; planner (OOM on large lists). A single `(contains? #{...} ?col)`
        ;; predicate is O(1) per row. NULL col must be filtered via
        ;; null-guard (SQL: NULL NOT IN (…) → UNKNOWN → FALSE).
          ;; `sql-in?`, as IN uses, not `contains?`: under Clojure's `=`
          ;; a NaN is not in a set holding NaN, so `f NOT IN ('NaN')` was
          ;; TRUE for a NaN row -- and IN beside it said true as well.
          not-in?
          (let [val-set (set non-null-vals)]
            (conj guards (list 'not [(list 'datahike.pg.query-fns/sql-in? val-set col)])))

        ;; IN with empty or NULL-only list → nothing matches
          (empty? non-null-vals)
          [[(list 'not= col col)]]

        ;; IN with parameterised values — or-join across per-value
        ;; equality. Each branch binds the param var to col via `=`.
        ;; `[(= ?col ?p1)]` works because Datahike resolves both vars
        ;; from :in / :where bindings; `(contains? #{?p1} ?col)` does
        ;; NOT (the set member is the var symbol, not its value).
          has-param?
          (let [shared-vars (vec (distinct (concat (ctx/collect-vars col)
                                                   (filter symbol? non-null-vals))))
                branches (mapv (fn [v]
                                 (list 'and [(list 'datahike.pg.query-fns/sql-eq? col v)]))
                               non-null-vals)]
            (conj guards (apply list 'or-join shared-vars branches)))

        ;; IN — set-based predicate (O(1) per row)
        ;; `(contains? #{...} :__null__)` returns false, so positive IN is already null-safe.
          :else
          (let [val-set (set non-null-vals)]
            [[(list 'datahike.pg.query-fns/sql-in? val-set col)]]))))

    ;; EXISTS / NOT EXISTS subquery
    (instance? ExistsExpression expr)
    (let [^ExistsExpression e expr
          not-exists? (.isNot e)
          sub-select (.getRightExpression e)
          ;; Correlated forms lower to Datalog, while uncorrelated forms
          ;; below may execute and fold the inner rows immediately. Use the
          ;; shared producer flag for both so the owning prepared plan never
          ;; retains a translation-time EXISTS result.
          _ (reset! (:runtime-subqueries? ctx) true)
          inner (cond
                  (instance? ParenthesedSelect sub-select)
                  (.getSelect ^ParenthesedSelect sub-select)
                  (instance? PlainSelect sub-select) sub-select
                  :else nil)
          corr-refs (when inner
                      (correlated-subquery-refs inner (outer-alias-set ctx) (ctx-level ctx)))
          nested? (and (seq corr-refs) (nested-subquery-body? inner))
          probes (when (and nested? (empty? params/*from-bindings*)
                            (empty? (params/session-temp-tables)))
                   (let [aliases (or (seq (:relation-aliases (meta (:table-aliases ctx))))
                                     (outer-alias-set ctx))
                         probes (derived/sublink-key-probes
                                 sub-select (set aliases) not-exists?
                                 [(:schema ctx) (:db ctx) (set (keys ctx/*relation-namespaces*))])]
                     (when (and (seq probes)
                                (every? #(contains? #{types/oid-int2 types/oid-int4 types/oid-int8}
                                                    (operand-type-oid ctx (:outer %))) probes))
                       probes)))
          _ (when (and (seq corr-refs) (not probes))
              (analyze-exists-subquery! ctx inner corr-refs))]
      (cond
        nested?
        (if probes
          (mapv (fn [{:keys [keys-select outer negated?]}]
                  (let [keys-var (uncorrelated-subquery-var! ctx keys-select subquery-key-set)
                        outer-var (translate-expr ctx outer)
                        found (ctx/materialize-arg! ctx (list 'contains? keys-var outer-var))]
                    [(list '= found (not negated?))]))
                probes)
          (throw (errors/pg-error
                  :feature-not-supported
                  {:message "correlated EXISTS containing nested subqueries is not implemented"})))

        (:db ctx)
        ;; Try correlated EXISTS first: translate inner query to Datalog patterns
        ;; and use not-join/or-join for correlation with the outer query.
        ;; Uncorrelated forms can fall back to standalone execution; a failed
        ;; correlated lowering is reported explicitly rather than misread.
        (let [db (:db ctx)
              schema (:schema ctx)
              outer-aliases (:table-aliases ctx)
              snapshot (ctx/snapshot ctx)]
          (try
            (let [;; Parse inner SELECT with a fresh context that knows about outer aliases
                  inner-ps (cond
                             (instance? ParenthesedSelect sub-select)
                             (.getSelect ^ParenthesedSelect sub-select)
                             (instance? PlainSelect sub-select) sub-select
                             :else nil)]
              (if (and inner-ps (instance? PlainSelect inner-ps))
                ;; Build inner translation context
                (let [^PlainSelect ips inner-ps
                      ;; Extract inner FROM table
                      inner-from (.getFromItem ips)
                      inner-joins (.getJoins ips)
                      inner-where (.getWhere ips)
                      ;; Build table-aliases for inner + outer tables
                      inner-info (when (instance? Table inner-from)
                                   (ctx/extract-table-info ^Table inner-from))
                      inner-name (:name inner-info)
                      inner-alias (or (:alias inner-info) inner-name)
                      ;; Combine outer + inner aliases so inner WHERE can reference both
                      combined-aliases (merge outer-aliases
                                              {inner-name inner-name}
                                              (when inner-alias {inner-alias inner-name}))
                      ;; Add JOIN tables
                      combined-aliases (reduce
                                        (fn [aliases ^Join j]
                                          (let [jt (.getRightItem j)]
                                            (if (instance? Table jt)
                                              (let [{jn :name ja :alias} (ctx/extract-table-info ^Table jt)]
                                                (cond-> (assoc aliases jn jn)
                                                  ja (assoc ja jn)))
                                              aliases)))
                                        combined-aliases
                                        (or inner-joins []))
                      ;; Create inner ctx with combined aliases
                      inner-ctx (assoc (ctx/make-ctx schema combined-aliases inner-alias
                                                     {:db db :parse-sql (:parse-sql ctx)})
                                       ;; The inner translation is part of the same
                                       ;; prepared statement.  Sharing these slots
                                       ;; makes repeated `$1` references reuse ?p1
                                       ;; and keeps generated function parameters
                                       ;; globally fresh across both scopes.
                                       :var-counter (:var-counter ctx)
                                       :in-params (:in-params ctx)
                                       :in-args (:in-args ctx)
                                       :param-placeholders (:param-placeholders ctx))
                      ;; Copy outer entity vars so correlation references resolve
                      _ (reset! (:entity-vars inner-ctx) @(:entity-vars ctx))
                      _ (reset! (:col->var inner-ctx) @(:col->var ctx))
                      ;; Translate inner FROM patterns
                      _ (when inner-from
                          (let [evar (ctx/entity-var! inner-ctx inner-alias)
                                marker (pgs/row-marker-attr inner-name)]
                            (when (get schema marker)
                              (ctx/add-clause! inner-ctx [evar marker true]))))
                      ;; Translate inner JOIN conditions
                      _ (doseq [^Join j (or inner-joins [])]
                          (let [jt (.getRightItem j)
                                on-expr (when (.getOnExpressions j)
                                          (first (.getOnExpressions j)))]
                            (when (and (instance? Table jt) on-expr)
                              (let [{jn :name ja :alias} (ctx/extract-table-info ^Table jt)
                                    j-alias (or ja jn)
                                    j-evar (ctx/entity-var! inner-ctx j-alias)
                                    j-marker (pgs/row-marker-attr jn)]
                                (when (get schema j-marker)
                                  (ctx/add-clause! inner-ctx [j-evar j-marker true]))
                                ;; Unwrap ParenthesedExpressionList for ON clause
                                ;; JSqlParser wraps ON (expr) as ParenthesedExpressionList
                                (let [actual-expr (if (instance? ParenthesedExpressionList on-expr)
                                                    (first ^ParenthesedExpressionList on-expr)
                                                    on-expr)
                                      preds (translate-predicate inner-ctx actual-expr)]
                                  (swap! (:where-clauses inner-ctx) into preds))))))
                      ;; Translate inner WHERE conditions
                      _ (when inner-where
                          (let [preds (translate-predicate inner-ctx inner-where)]
                            (swap! (:where-clauses inner-ctx) into preds)))
                      ;; Collect inner-only patterns (patterns that reference inner entity vars)
                      inner-evars (set (keep (fn [[k v]]
                                               (when-not (contains? @(:entity-vars ctx) k) v))
                                             @(:entity-vars inner-ctx)))
                      ;; All inner where clauses
                      inner-clauses (vec @(:where-clauses inner-ctx))
                      ;; Filter to only clauses that are NEW (not in outer ctx)
                      outer-clauses-set (set @(:where-clauses ctx))
                      new-clauses (vec (remove outer-clauses-set inner-clauses))
                      ;; === OPTIMIZATION: Value-based correlation for not-join ===
                      ;; Instead of correlating on entity vars (?m_eid), correlate on
                      ;; column values (?m_id). This allows Datahike to use indexed
                      ;; lookups inside not-join instead of full scans.
                      ;;
                      ;; Strategy: find equality predicates [(= ?inner ?outer)] where
                      ;; ?outer comes from an outer entity's attribute binding.
                      ;; Move that binding outside not-join, use the value var as
                      ;; the correlation variable, and rewrite the inner pattern to
                      ;; use the value directly.
                      outer-evars (set (vals @(:entity-vars ctx)))
                      outer-col-vars (set (vals @(:col->var ctx)))
                      ;; Find equality predicates that correlate inner with outer
                      ;; Pattern: [(= ?inner_var ?outer_var)] where ?outer_var is from outer
                      ;; Equality predicates come in two forms:
                      ;; - [(= ?a ?b)] — vector wrapping a list (from wrapped predicates)
                      ;; - (= ?a ?b) — bare list (from where-clauses before wrapping)
                      eq-preds (filter (fn [c]
                                         (or
                                          ;; Bare list form: (= ?a ?b)
                                          (and (seq? c)
                                               (contains? #{'= 'datahike.pg.query-fns/sql-eq?}
                                                          (first c))
                                               (= 3 (count c)))
                                          ;; Wrapped form: [(= ?a ?b)]
                                          (and (vector? c) (= 1 (count c))
                                               (seq? (first c))
                                               (contains? #{'= 'datahike.pg.query-fns/sql-eq?}
                                                          (first (first c)))
                                               (= 3 (count (first c))))))
                                       new-clauses)
                      ;; For each equality predicate, check if one var is bound
                      ;; by a data pattern that uses an outer entity var.
                      ;; E.g. [(= ?d_module_id ?m_id)] where ?m_id comes from
                      ;; [?m_eid :mod/id ?m_id] (outer entity ?m_eid)
                      ;;
                      ;; Build a map: var → {:clauses […] :evar … :attr …}.
                      ;;
                      ;; Two clause shapes bind a var to an entity+attr:
                      ;; - Plain data pattern: `[?e :attr ?v]` (3 elems).
                      ;; - NULL-safe get-else:  `[(get-else $ ?e :attr
                      ;;   :__null__) ?v]` (2 elems: function-call +
                      ;;   result var). Emitted by ctx/col-var! for any
                      ;;   nullable attribute post-B2.
                      ;;
                      ;; Downstream correlation-rewriting needs the evar (to
                      ;; decide if an outer binding drives it) and all source
                      ;; clauses (to relocate them into the outer context).
                      ;; Keep both so get-else and decoded values are handled
                      ;; uniformly.
                      direct-var-sources
                      (into {}
                            (keep (fn [c]
                                    (cond
                                      (and (vector? c) (= 3 (count c))
                                           (symbol? (first c))
                                           (keyword? (second c))
                                           (symbol? (nth c 2)))
                                      [(nth c 2)
                                       {:clauses [c] :evar (first c) :attr (second c)}]

                                      (and (vector? c) (= 2 (count c))
                                           (seq? (first c))
                                           (= 'get-else (ffirst c))
                                           (symbol? (second c)))
                                      (let [[_ _ evar attr _] (first c)
                                            v (second c)]
                                        (when (and (symbol? evar) (keyword? attr))
                                          [v {:clauses [c] :evar evar :attr attr}]))
                                      :else nil)))
                            new-clauses)
                      ;; NUMERIC storage decoding introduces
                      ;; `[(?column-decode ?raw) ?sql-value]`. Carry the
                      ;; raw datom's source through that binding so the
                      ;; correlation planner can compare declared storage
                      ;; types and relocate the complete outer binding.
                      inner-var-sources
                      (reduce (fn [sources c]
                                (if (and (vector? c) (= 2 (count c))
                                         (seq? (first c))
                                         (symbol? (ffirst c))
                                         (str/starts-with? (name (ffirst c)) "?column-decode")
                                         (symbol? (second c)))
                                  (let [raw (second (first c))]
                                    (if-let [source (sources raw)]
                                      (assoc sources (second c)
                                             (update source :clauses conj c))
                                      sources))
                                  sources))
                              direct-var-sources
                              new-clauses)
                      numeric-vtypes #{:db.type/long :db.type/double
                                       :db.type/float :db.type/bigdec}
                      storage-unifiable?
                      (fn [eq-clause left-source right-source]
                        (let [op (first (if (seq? eq-clause)
                                          eq-clause
                                          (first eq-clause)))
                              lv (get-in schema [(:attr left-source) :db/valueType])
                              rv (get-in schema [(:attr right-source) :db/valueType])
                              floating-vtypes #{:db.type/float :db.type/double}]
                          ;; Raw `=` is emitted only where Datalog value
                          ;; unification is already the intended comparison.
                          ;; sql-eq? additionally performs PostgreSQL numeric
                          ;; promotion and NaN equality. It must remain an
                          ;; explicit predicate for cross-storage numerics and
                          ;; floating columns (where NaN = NaN is true in SQL).
                          (or (= '= op)
                              (and (not (floating-vtypes lv))
                                   (not (floating-vtypes rv))
                                   (not (and lv rv (not= lv rv)
                                             (numeric-vtypes lv)
                                             (numeric-vtypes rv)))))))
                      correlations
                      (keep (fn [eq-clause]
                              (let [[_ v1 v2] (if (seq? eq-clause)
                                                eq-clause
                                                (first eq-clause))
                                    outer-bound? (fn [v]
                                                   (when-let [src (inner-var-sources v)]
                                                     (outer-evars (:evar src))))]
                                (cond
                                  (and (symbol? v2) (outer-bound? v2) (symbol? v1))
                                  {:eq-clause eq-clause :outer-var v2 :inner-var v1
                                   :outer-source (inner-var-sources v2)
                                   :inner-source (inner-var-sources v1)
                                   :outer-patterns (:clauses (inner-var-sources v2))}
                                  (and (symbol? v1) (outer-bound? v1) (symbol? v2))
                                  {:eq-clause eq-clause :outer-var v1 :inner-var v2
                                   :outer-source (inner-var-sources v1)
                                   :inner-source (inner-var-sources v2)
                                   :outer-patterns (:clauses (inner-var-sources v1))}
                                  :else nil)))
                            eq-preds)
                      correlation-rewrites
                      (filter (fn [{:keys [eq-clause outer-source inner-source]}]
                                (and inner-source
                                     (storage-unifiable? eq-clause outer-source inner-source)))
                              correlations)
                      ;; Move outer-bound patterns outside the not-join
                      patterns-to-move (set (mapcat :outer-patterns correlations))
                      ;; Move these patterns to the outer ctx
                      _ (doseq [pat patterns-to-move]
                          (swap! (:where-clauses ctx) conj pat))
                      ;; Correlation vars: use the VALUE vars, not entity vars
                      corr-value-vars (set (keep :outer-var correlations))
                      ;; Remove equality predicates that are now handled by correlation
                      eq-clauses-to-remove (set (map :eq-clause correlation-rewrites))
                      ;; Rewrite inner patterns: replace ?inner_var with
                      ;; ?outer_var when the inner pattern (plain data
                      ;; or get-else) binds inner-var via a non-outer
                      ;; entity var. The rename threads the
                      ;; correlation var through every inner clause so
                      ;; not-join's declared shared-vars actually
                      ;; constrain the inner search.
                      var-renames (into {}
                                        (keep (fn [{:keys [inner-var outer-var]}]
                                                (when-let [src (inner-var-sources inner-var)]
                                                  (when-not (outer-evars (:evar src))
                                                    [inner-var outer-var])))
                                              correlation-rewrites))
                      ;; Also unify inner-inner equalities: [(= ?a ?b)] where both
                      ;; come from data patterns → replace ?b with ?a everywhere
                      inner-eq-unifications
                      (keep (fn [eq-clause]
                              (let [[_ v1 v2] (if (seq? eq-clause) eq-clause (first eq-clause))
                                    s1 (inner-var-sources v1)
                                    s2 (inner-var-sources v2)]
                                (when (and (symbol? v1) (symbol? v2)
                                           (not (eq-clauses-to-remove eq-clause))
                                           s1 s2
                                           (not (outer-evars (:evar s1)))
                                           (not (outer-evars (:evar s2)))
                                           (storage-unifiable? eq-clause s1 s2))
                                  ;; Both are inner vars — unify v2 → v1
                                  {:eq-clause eq-clause :keep v1 :replace v2})))
                            eq-preds)
                      ;; Merge inner unifications into var-renames
                      var-renames (merge var-renames
                                         (into {} (map (fn [{:keys [keep replace]}]
                                                         [replace keep])
                                                       inner-eq-unifications)))
                      ;; Also remove these equality clauses
                      all-eq-to-remove (into eq-clauses-to-remove
                                             (map :eq-clause inner-eq-unifications))
                      ;; Build optimized inner clauses. Post-rewrite
                      ;; walks every clause replacing inner vars with
                      ;; their outer correlation partner — covers plain
                      ;; data patterns, get-else function bindings, and
                      ;; nested predicate lists like `(not= ?v
                      ;; :__null__)`. Without the walk, renames leak:
                      ;; a get-else still binds the old inner var and
                      ;; its null-guard keeps referencing the old name,
                      ;; producing two vars where one is expected.
                      rewrite-var  (fn [v] (get var-renames v v))
                      rewrite-form (fn rewrite-form [form]
                                     (cond
                                       (symbol? form) (rewrite-var form)
                                       (map-entry? form) form
                                       (map? form) (into {} (map (fn [[k v]] [k (rewrite-form v)]) form))
                                       (vector? form) (mapv rewrite-form form)
                                       (seq? form) (apply list (map rewrite-form form))
                                       :else form))
                      optimized-clauses (vec (keep (fn [c]
                                                     (cond
                                                       (patterns-to-move c) nil
                                                       (all-eq-to-remove c) nil
                                                       :else (rewrite-form c)))
                                                   new-clauses))
                      ;; Final correlation vars: prefer value vars, fall back to entity vars
                      all-inner-vars (set (mapcat ctx/collect-vars optimized-clauses))
                      entity-corr-vars (set/intersection outer-evars all-inner-vars)
                      ;; A projected/filter-bound outer column is already in
                      ;; col->var, so the fresh inner ctx reuses its var but
                      ;; does not repeat its source pattern. Detect that shared
                      ;; value directly in the optimized clauses as well.
                      existing-value-corr-vars (set/intersection outer-col-vars all-inner-vars)
                      corr-vars (vec (set/union corr-value-vars
                                                existing-value-corr-vars
                                                entity-corr-vars))]
                  (let [eval-uncorrelated
                        (fn []
                          ;; Inner has no reference to outer vars: just run
                          ;; the inner query standalone and collapse to a
                          ;; boolean WHERE contribution. [] means "no extra
                          ;; constraint"; [[(not= 1 1)]] is an always-false
                          ;; predicate that makes the outer row-set empty.
                          (let [inner-sql (str sub-select)
                                inner-parsed ((:parse-sql ctx) inner-sql schema db)
                                _ (throw-subquery-error! inner-parsed)
                                _ (params/require-execution! "WHERE EXISTS row production")
                                inner-query (params/cancellable-query (:query inner-parsed))
                                inner-in-args (:in-args inner-parsed)
                                query-db (or (:enriched-db inner-parsed) db)
                                inner-results (if (seq inner-in-args)
                                                (apply d/q
                                                       inner-query query-db inner-in-args)
                                                (d/q
                                                 inner-query query-db))
                                has-results? (boolean (seq inner-results))]
                            (if (if not-exists? (not has-results?) has-results?)
                              []
                              [[(list 'not= 1 1)]])))]
                    (cond
                      ;; No clauses produced (e.g. SELECT 1 FROM empty) →
                      ;; treat as uncorrelated and evaluate inner standalone.
                      (empty? optimized-clauses)
                      (eval-uncorrelated)
                      ;; Clauses but no correlation vars — the inner scans
                      ;; don't share any var with the outer query. Merging
                      ;; the scans as WHERE would create an accidental
                      ;; Cartesian product (and trips a planner bug for
                      ;; free-var scans). NOT-JOIN with empty var list is
                      ;; also invalid in Datalog. Fall back to uncorrelated
                      ;; evaluation — the inner is existential and boolean.
                      (empty? corr-vars)
                      (eval-uncorrelated)
                      not-exists?
                      ;; NOT EXISTS → not-join with correlation vars
                      (let [wrapped (mapv (fn [c]
                                            (if (and (seq? c) (not (vector? c)))
                                              [c]
                                              c))
                                          optimized-clauses)]
                        [(apply list 'not-join corr-vars wrapped)])
                      :else
                      ;; EXISTS → use inner patterns as additional where clauses
                      optimized-clauses)))
                ;; Not a PlainSelect — fall back to uncorrelated execution
                (do
                  (let [inner-sql (str sub-select)
                        inner-parsed ((:parse-sql ctx) inner-sql schema db)
                        _ (throw-subquery-error! inner-parsed)
                        _ (params/require-execution! "WHERE EXISTS row production")
                        inner-query (params/cancellable-query (:query inner-parsed))
                        inner-in-args (:in-args inner-parsed)
                        query-db (or (:enriched-db inner-parsed) db)
                        inner-results (if (seq inner-in-args)
                                        (apply d/q
                                               inner-query query-db inner-in-args)
                                        (d/q
                                         inner-query query-db))
                        has-results? (boolean (seq inner-results))]
                    (if (if not-exists? (not has-results?) has-results?)
                      []
                      [[(list 'not= 1 1)]])))))
            (catch Exception _ex
                ;; Translation is side-effecting. Roll back every partial
                ;; clause/input before reporting the unsupported shape;
                ;; otherwise leaked inner vars corrupt later translation.
              (ctx/restore! ctx snapshot)
              (if (and (seq corr-refs)
                       (not= "57014" (first (errors/classify-exception _ex))))
                (throw (errors/pg-error
                        :feature-not-supported
                        {:message "this correlated EXISTS shape is not implemented"}))
                (throw _ex)))))
        :else
        (throw (ex-info "EXISTS subquery requires database context"
                        {:error :internal-error
                         :detail "EXISTS subquery requires database context"
                         :expr (str expr)}))))

    ;; Parenthesized predicate
    (instance? Parenthesis expr)
    (translate-predicate ctx (.getExpression ^Parenthesis expr))

    ;; ParenthesedExpressionList — JSqlParser sometimes uses this instead of Parenthesis
    ;; for parenthesized expressions like (a = 1 OR b = 2). Unwrap single-element lists.
    (instance? ParenthesedExpressionList expr)
    (let [^ParenthesedExpressionList pel expr]
      (if (= 1 (count pel))
        (translate-predicate ctx (first pel))
        ;; Multi-element: shouldn't appear in WHERE, but handle gracefully
        (throw (ex-info "multi-element parens in WHERE"
                        {:error :feature-not-supported
                         :feature "multi-element ParenthesedExpressionList in WHERE"
                         :expr (str expr)}))))

    ;; A bare `d->'a'` standing alone as a WHERE predicate.
    ;;
    ;; This branch used to also carry ~110 lines that decomposed a
    ;; comparison folded into the JsonExpression's ident list, on the
    ;; premise recorded in its comment that "JSqlParser folds the
    ;; comparison into the JsonExpression's ident list". jsqlparser 5.2
    ;; does no such thing — `d->>'k' = 'x'` parses as an EqualsTo whose
    ;; LEFT is the JsonExpression, so it reaches translate-expr through
    ;; the comparison branch and never arrives here. Verified for `=`,
    ;; `<>`, `>`, `>=`, `<`, `<=`, LIKE and IS NULL, and for chained
    ;; access: the last ident of a JsonExpression is always a value or a
    ;; nested JsonExpression, never a comparison. The guard could not
    ;; fire, and the code behind it had a latent bug (it reused the LAST
    ;; key for every step of a chain) that no test ever saw.
    (instance? JsonExpression expr)
    (let [v (translate-expr ctx expr)]
      [[(list 'identity v)]])

    ;; Containment / overlap / existence: @>, <@, &&, ?, ?|, ?&
    ;;
    ;; Delegated to the value-position translation rather than re-deciding
    ;; here. That copy knew only the JSONB implementations, so `arr @>
    ;; ARRAY[1]` matched nothing against an array column, and `&&`
    ;; (DoubleAnd, a different AST class) was not handled at all -- it
    ;; reached the catch-all and raised "WHERE expression of type ... is not
    ;; supported".
    ;; OVERLAPS is three-valued for the same reason.
    (or (instance? JsonOperator expr) (instance? DoubleAnd expr)
        (instance? net.sf.jsqlparser.expression.OverlapsCondition expr))
    (let [v (translate-expr ctx expr)
          v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
      ;; `true?`, not `identity`: these are three-valued (NULL operand ->
      ;; NULL), and the `:__null__` sentinel is truthy in a datalog
      ;; predicate, so `identity` would let the NULL rows through.
      [[(list 'true? v)]])

    ;; Bare column as boolean predicate: WHERE col_name means WHERE col_name = TRUE
    (instance? Column expr)
    (let [^Column col expr]
      (if (column-binding ctx col)
        ;; An outer row's column -- a correlated per-row value or a row
        ;; scope's placeholder -- not an inner-relation attribute.
        ;; Resolving it through ctx made the inner query scan a
        ;; nonexistent `:<outer>/col` datom, so psql's `... AND
        ;; a.atthasdef` scalar subquery always returned NULL.
        (let [v (translate-expr ctx col)
              v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
          [[(list 'true? v)]])
        (let [resolved (ctx/resolve-column col
                                           (:table-aliases ctx)
                                           (:default-table ctx)
                                           (:col-overrides ctx)
                                           (:derived-aliases ctx) (:ci-index ctx))
              col-var (ctx/col-var! ctx resolved)]
          [[(list '= col-var true)]])))

    (instance? NullValue expr)
    [[(list 'not= 1 1)]]

    ;; Boolean literals — `WHERE true` adds no constraint, `WHERE false`
    ;; emits the canonical false-sentinel so the surrounding AND
    ;; short-circuits to no rows. psql's `\dC` (list casts) emits
    ;; `WHERE ((true AND fn1(...)) OR (true AND fn2(...)))` with
    ;; literal trues; this branch + the existing OrExpression false-
    ;; sentinel handling collapse it to the live-fn predicates.
    (instance? BooleanValue expr)
    (if (.getValue ^BooleanValue expr)
      []                              ; WHERE true → no constraint
      [[(list 'not= 1 1)]])           ; WHERE false → constant-false sentinel

    ;; Scalar (boolean) subquery in WHERE. psql's `\dT` emits
    ;;   WHERE (t.typrelid = 0 OR
    ;;          (SELECT c.relkind = 'c' FROM pg_class c WHERE c.oid = t.typrelid))
    ;; Try to evaluate the inner SELECT once at translate time; treat
    ;; the result as boolean. Correlated subqueries fail to translate
    ;; against the outer-bare ctx → fall back to constant-false (no
    ;; match) so the surrounding OR/AND short-circuits correctly. The
    ;; catalog tables driving these psql probes are empty in our
    ;; impl, so the correct PG result IS no match.
    (instance? ParenthesedSelect expr)
    (let [v (translate-expr ctx expr)]
      (cond
        (true? v)  []                       ; always-true → no constraint
        (false? v) [[(list 'not= 1 1)]]     ; always-false → drop branch
        (= :__null__ v) [[(list 'not= 1 1)]] ; NULL in bool position → false (PG 3VL)
        :else (let [v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
                [[(list '= v true)]])))

    (boolean-parameter-predicate? expr)
    [[(list 'true? (boolean-parameter-value ctx expr))]]

    ;; Boolean-valued expressions used directly as predicates:
    ;; `WHERE <bool-fn>(...)`, `WHERE CASE WHEN ... END`, etc. PG
    ;; accepts any boolean expression. Route through translate-expr
    ;; which binds the result to a fresh var, then assert `= true`.
    (or (instance? Function expr)
        (instance? CaseExpression expr)
        (instance? Parenthesis expr))
    (let [v (translate-expr ctx expr)
          v (if (seq? v) (ctx/materialize-arg! ctx v) v)]
      [[(list '= v true)]])

    :else
    (throw (ex-info "unsupported WHERE expression"
                    {:error :feature-not-supported
                     :feature (str "WHERE expression of type " (.getName ^Class (type expr)))
                     :expr (str expr)}))))
