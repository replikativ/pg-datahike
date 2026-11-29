(ns datahike.pg.sql.fns
  "SQL → Clojure function wrappers.

   Every named function the translator can emit at query time lives
   here, behind a stable (fully-qualified) symbol that Datahike's
   `resolve-fn` looks up at execute time:

   - Aggregate wrappers (`filter-sum` / `filter-avg` / …) — variants of
     the core Datahike aggregates that skip the `:__null__` sentinel and
     treat nil as SQL NULL. Needed because core's `sum`/`avg` throw on
     keyword arithmetic and `min`/`max` mis-order keyword vs number.

   - `null-safe` — wraps a scalar fn so either-operand-is-NULL returns
     NULL. Used to adapt Clojure string/math fns (upper, length,
     arithmetic) to SQL 3-valued logic.

   - SQL string fns (`sql-lpad`, `sql-position`, …) — thin wrappers
     with standard SQL semantics (1-based positions, padding behavior).

   - PG-catalog-function stubs (`pg-table-is-visible`, `pg-format-type`,
     `pg-get-expr`) — minimum viable to make JDBC drivers and ORMs
     that probe the catalog not trip over missing functions.

   - Lookup tables:
       * `sql-aggregate->datalog` — SQL agg name → fully-qualified
         symbol, `datahike.pg.query-fns/filter-*`, which aliases the
         function defined here.
       * `sql-fn->clj-fn` — SQL fn name → actual IFn value. Used by
         `translate-function-call` at emit time to wrap in `null-safe`.

   Runtime symbols re-exported from `datahike.pg.sql` so the
   translator's emitted forms keep the old qualified path
   (`'datahike.pg.query-fns/filter-count`, `'datahike.pg.query-fns/sql-+`, …)
   for backward compat with already-prepared statements cached on
   clients."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [datahike.db.interface :as dbi]
            [datahike.pg.arrays :as pg-arr]
            [datahike.pg.bits :as pg-bits]
            [datahike.pg.catalog.regoid :as regoid]
            [datahike.pg.datetime.in :as datetime-in]
            [datahike.pg.datetime.lex :as datetime-lex]
            [datahike.pg.datetime.tokens :as datetime-tokens]
            [datahike.pg.datetime.decode :as datetime-decode]
            [datahike.pg.datetime.zone :as datetime-zone]
            [datahike.pg.errors :as errors]
            [datahike.pg.geo :as geo]
            [datahike.pg.mac :as mac]
            [datahike.pg.input :as input]
            [datahike.pg.interval.tokens :as interval-tokens]
            [datahike.pg.jsonb :as jb]
            [datahike.pg.numeric-format :as numfmt]
            [datahike.pg.records :as pg-rec]
            [datahike.pg.sql.cast :as sql-cast]
            [datahike.pg.sql.coerce :as coerce]
            [datahike.pg.tsearch :as tsearch]
            [datahike.pg.types :as types]
            [datahike.pg.vector :as pg-vector]
            [datahike.pg.prng]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; FILTER-aware aggregate functions
;; Non-matching rows produce the :__null__ sentinel; these filter it out.
;; The sql-aggregate->datalog map names them as `datahike.pg.query-fns/filter-*`.

(def ^:dynamic *compensated-float-sum?*
  "Whether `SUM`/`AVG` over float8 accumulate with compensation.

   OFF by default: PostgreSQL sums float8 naively, and
   `differential-fuzz` compares our rows against a real PostgreSQL
   17.7, so a compensated sum would disagree with it in the last digit
   and fail our own release gate.

   What the default does NOT buy is agreement. float8 addition is not
   associative, PostgreSQL adds in ITS scan order and we add in ours,
   so the two already differ on an input that is sensitive to order:

     1e16, 1, 1, 1, 1, -1e16   PostgreSQL 0, here 4 (true sum 4)

   Naive matches PostgreSQL's ALGORITHM, never its ORDER. Compensation
   does not make us agree with PostgreSQL either -- it makes our own
   answer the same whatever the plan does, which is what a benchmark
   graded on exact equality needs: BIRD marks a correct query wrong
   when we answer 2086.0499999999997 and SQLite answers 2086.05.

   `SET pg_datahike.float_sum = 'compensated'` turns it on per session."
  false)

(defn- neumaier-sum
  "Kahan-Babuska-Neumaier summation: the running compensation covers the
   case the plain Kahan form loses, where the next term is LARGER in
   magnitude than the accumulator.

   Returns the same double for any permutation of `vs`, which is the
   whole point -- our join order is not PostgreSQL's."
  ^double [vs]
  (loop [vs (seq vs) sum 0.0 c 0.0]
    (if-not vs
      (+ sum c)
      (let [v (double (first vs))
            t (+ sum v)
            c (+ c (if (>= (Math/abs sum) (Math/abs v))
                     ;; the low-order bits of v are what get lost
                     (+ (- sum t) v)
                     ;; ...and here it is sum's that do
                     (+ (- v t) sum)))]
        (recur (next vs) t c)))))

(defn- sum-doubles
  "Total of `vs` as a double, compensated or not per the session."
  [vs]
  (if *compensated-float-sum?*
    (neumaier-sum vs)
    (reduce + 0 vs)))

(defn filter-sum
  "SUM that ignores :__null__ sentinel values. Returns :__null__ if all filtered.
   Uses Clojure's auto-promoting `+` so int8 inputs that overflow
   silently become BigInt — `filter-sum-numeric` is the variant the
   translator picks for SUM(int8) / SUM(numeric) where the result OID
   is NUMERIC; this one stays for SUM(int4) / SUM(float*)."
  [coll]
  (let [vs (remove #(= :__null__ %) coll)]
    (cond
      (empty? vs) :__null__
      ;; Only float8 compensates. An integer sum is exact already, and
      ;; running it through a double would LOSE precision past 2^53.
      (and *compensated-float-sum?* (some double? vs)) (sum-doubles vs)
      :else (reduce + 0 vs))))

(defn filter-sum-float4
  "SUM over a `real` column, accumulated AT float4 precision.

   PostgreSQL's sum(float4) uses float4pl, so the running total is a
   float4 throughout and the result is a float4. Reducing with Clojure's
   `+` promotes to double on the first step, which is why `sum(r)` on a
   single 1.1::real answered 1.100000023841858 -- the widened float --
   rather than 1.1."
  [coll]
  (let [vs (remove #(or (nil? %) (= :__null__ %)) coll)]
    (if (empty? vs)
      :__null__
      ;; Clojure has no float primitive, so the narrowing is explicit at
      ;; each step -- which is exactly what float4pl does.
      (reduce (fn [acc v] (float (+ (float acc) (float v)))) (float 0) vs))))

(defn ->bigdec
  "Coerce one aggregate input to BigDecimal. The numeric SUM/AVG
   runtimes share it so they widen identically."
  ^java.math.BigDecimal [v]
  (cond
    (instance? java.math.BigDecimal v) v
    (instance? java.math.BigInteger v) (java.math.BigDecimal. ^java.math.BigInteger v)
    (integer? v) (java.math.BigDecimal/valueOf (long v))
    (float? v)   (java.math.BigDecimal/valueOf (double v))
    :else        (java.math.BigDecimal. (str v))))

(defn- sum-numeric-values
  "Accumulate finite and special NUMERIC values with PostgreSQL semantics."
  [vs]
  (let [special-kinds (into #{}
                            (comp (filter types/numeric-special?)
                                  (map :kind))
                            vs)]
    (cond
      (or (contains? special-kinds :nan)
          (and (contains? special-kinds :inf)
               (contains? special-kinds :-inf)))
      types/nan-numeric

      (contains? special-kinds :inf)
      types/inf-numeric

      (contains? special-kinds :-inf)
      types/-inf-numeric

      :else
      (reduce (fn [^java.math.BigDecimal acc v] (.add acc (->bigdec v)))
              java.math.BigDecimal/ZERO
              vs))))

(defn filter-sum-numeric
  "SUM with explicit BigDecimal accumulation. PG returns NUMERIC for
   SUM(int8) and SUM(numeric) to avoid overflow; this variant matches
   that. Coerces inputs to BigDecimal once at the boundary so
   `+` stays primitive across the reduce. Skips nil and `:__null__`
   sentinels."
  [coll]
  (let [vs (remove #(or (nil? %) (= :__null__ %)) coll)]
    (if (empty? vs)
      :__null__
      (sum-numeric-values vs))))

(defn filter-avg
  "AVG that ignores :__null__ sentinel values. Returns :__null__ if all filtered.
   Returns Double — used for AVG(float4) / AVG(float8). For AVG(int*)
   / AVG(numeric) the translator picks `filter-avg-numeric` which
   preserves precision via BigDecimal."
  [coll]
  (let [vs (remove #(= :__null__ %) coll)]
    (if (empty? vs)
      :__null__
      (/ (double (sum-doubles vs)) (count vs)))))

(def ^:private ^:const numeric-min-sig-digits
  "Mirrors PG's `NUMERIC_MIN_SIG_DIGITS` (16). AVG / division aim for
   at least this many significant digits so numeric is no less
   accurate than float8."
  16)

(def ^:private ^:const numeric-max-display-scale
  "PG's NUMERIC_MAX_DISPLAY_SCALE upper bound. PG itself defaults to a
   high cap; 1000 is enough headroom for any realistic AVG and well
   below BigDecimal's intrinsic limits."
  1000)

(def ^:private ^:const numeric-dscale-max 16383)
(def ^:private ^:const numeric-max-integer-digits 131072)

(def ^:private ^:const dec-digits 4)                ;; DEC_DIGITS
(def ^:private ^:const nbase 10000)                 ;; NBASE = 10^DEC_DIGITS

(defn- nbase-weight+first
  "PostgreSQL stores a numeric as base-10000 digit groups. Return
   `[weight firstdigit]` -- the exponent of the leading group and its
   value -- which is the form select_div_scale is defined in, so the
   division result scale cannot be derived without reconstructing them."
  [^java.math.BigDecimal v]
  (if (zero? (.signum v))
    [0 0]
    (let [digits (.toString (.abs (.unscaledValue v)))
          p (count digits)
          ;; decimal exponent of the leading significant digit
          e (- p (.scale v) 1)
          weight (Math/floorDiv (long e) (long dec-digits))
          ;; how many of the leading decimal digits fall in that group
          k (int (inc (- e (* dec-digits weight))))
          grp (if (<= k p)
                (subs digits 0 k)
                (apply str digits (repeat (- k p) \0)))]
      [weight (Long/parseLong grp)])))

(defn- div-result-scale
  "PostgreSQL's select_div_scale (numeric.c): pick a result scale giving
   at least NUMERIC_MIN_SIG_DIGITS significant digits -- so numeric
   division is no less accurate than float8 -- but never fewer decimals
   than either input already displays.

   This is why `10.0 / 3` is 3.3333333333333333 and `1.0 / 3.0` is
   0.33333333333333333333: the quotient's estimated weight, not the
   inputs' scales, sets the digit count."
  ^long [^java.math.BigDecimal a ^java.math.BigDecimal b]
  (let [[w1 f1] (nbase-weight+first a)
        [w2 f2] (nbase-weight+first b)
        ;; Estimated weight of the quotient. When the leading groups are
        ;; equal PostgreSQL cannot tell and assumes a < b.
        qweight (cond-> (- (long w1) (long w2)) (<= (long f1) (long f2)) dec)]
    (-> (- numeric-min-sig-digits (* qweight dec-digits))
        (max (.scale a))
        (max (.scale b))
        (max 0)
        (min numeric-max-display-scale)
        long)))

(defn avg-numeric-of
  "AVG over a group already reduced to its SUM and its non-null COUNT.

   The numeric AVG depends on nothing else, which is what lets the
   window engine keep a RUNNING sum over an expanding frame and still
   get the byte-identical answer `filter-avg-numeric` gives for the
   whole frame -- rather than recomputing the aggregate from scratch at
   every row, or (as it did) inventing a second, double-precision AVG
   of its own."
  [^java.math.BigDecimal sum ^long n]
  (if (zero? n)
    :__null__
    (let [n-bd (java.math.BigDecimal/valueOf n)
          ;; The same select_div_scale port the `/` operator uses.
          ;; This site used to carry its own AVG-specialised copy,
          ;; with its own weight/leading-digit helpers and its own
          ;; duplicate of the two PG constants -- two ports of one
          ;; rule, free to drift.
          rscale (int (div-result-scale sum n-bd))]
      (.divide sum n-bd rscale java.math.RoundingMode/HALF_UP))))

(defn filter-avg-numeric
  "AVG with BigDecimal precision. Matches PG's AVG(int*)→numeric and
   AVG(numeric)→numeric. Scale tracks PG's `select_div_scale`: at
   least 16 significant digits, no less than the input column's
   scale, and adjusted down for sums whose magnitude already takes
   most of the available digits.

   Concretely: AVG(int) on small values → 16 fractional digits (same
   as PG); AVG(NUMERIC(p, 2)) → max(16, 2) = 16 digits; AVG of a sum
   with weight 4+ digits in the integer part → fewer fractional
   digits, mirroring PG's precision-economy rule.

   Skips nil and `:__null__` sentinels."
  [coll]
  (let [vs (remove #(or (nil? %) (= :__null__ %)) coll)]
    (if (empty? vs)
      :__null__
      (let [sum (sum-numeric-values vs)]
        ;; Dividing either infinity by a finite count leaves the same
        ;; infinity; NaN remains NaN. BigDecimal handles the finite path.
        (if (types/numeric-special? sum)
          sum
          (avg-numeric-of sum (count vs)))))))

(defn sql-null?
  "SQL NULL, however it is carried. NULL travels as the `:__null__`
   sentinel rather than nil, because a datalog function binding that
   yields nil FILTERS THE ROW — so every NULL-producing fn returns the
   sentinel instead. Both spellings must count.

   A single predicate rather than `(not (contains? …))`: datahike reads
   a nested `(not <seq>)` inside a function-binding clause as
   negation-as-failure, which filters instead of binding."
  [v]
  (or (nil? v) (= :__null__ v)))

(defn sql-not-null?
  "Complement of `sql-null?`, as one predicate — see the note there."
  [v]
  (not (or (nil? v) (= :__null__ v))))

(defn- no-order-agg!
  "PostgreSQL has no min/max aggregate for these types — not an oversight
   on our side, and still absent on master (pg_aggregate.dat lists text,
   bpchar, the numerics, date/time/timestamp(tz), interval, inet, money,
   oid, record, anyarray and anyenum, but never bool, uuid or jsonb).
   Raise 42883 as PostgreSQL does rather than a ClassCastException."
  [fname tname]
  (throw (errors/pg-error
          :undefined-function
          {:function (str fname "(" tname ")")
           :hint (str "No function matches the given name and argument types. "
                      "You might need to add explicit type casts.")})))

(defn- order-agg-type-name
  "The PG type name to report when a value has no min/max aggregate, or
   nil when the value is orderable. Only `bool` and `uuid` qualify: they
   have no min/max aggregate in pg_aggregate.dat on any release,
   including master. `bytea` DOES have one upstream — we track upstream
   rather than pinning to the version we advertise, since PostgreSQL
   stays backwards compatible with clients, so implementing the newer
   behaviour costs nothing while a client gating on server_version never
   asks for it.

   A jsonb value is a String at this point and so is indistinguishable
   from text; `max(jsonb)` therefore answers instead of raising. Closing
   that needs the declared column type down here, which this layer does
   not carry."
  [v]
  (cond
    (instance? Boolean v)      "boolean"
    (instance? java.util.UUID v) "uuid"
    :else nil))

(defn- numspecial? [x] (types/numeric-special? x))

(defn- ->num-double
  "A numeric operand as a double, for the special-value paths."
  ^double [x]
  (if (numspecial? x) (types/numeric-special->double x) (double x)))

(defn- special-arith
  "Arithmetic where at least one operand is a numeric NaN or +-Infinity.

   Every such result is either another special or a value the double
   computation gets exactly right -- `Inf - Inf` is NaN, `Inf * 0` is
   NaN, `x / Inf` is 0 -- so routing through double loses nothing, and
   PostgreSQL's numeric special rules are IEEE's."
  [f a b]
  (let [r (double (f (->num-double a) (->num-double b)))]
    (or (types/double->numeric-special r)
        (java.math.BigDecimal/valueOf r))))

(defn- numeric-special-cmp
  "PostgreSQL's numeric ordering, which is total: NaN above everything
   and equal to itself, then +Infinity, then the finite values, then
   -Infinity (numeric.c cmp_numerics)."
  ^long [a b]
  (let [kind (fn [x]
               (cond
                 (numspecial? x) (:kind x)
                 (and (number? x) (Double/isNaN (double x))) :nan
                 (and (number? x) (= Double/POSITIVE_INFINITY (double x))) :inf
                 (and (number? x) (= Double/NEGATIVE_INFINITY (double x))) :-inf
                 :else nil))
        rank (fn [k] (case k :nan 2 :inf 1 :-inf -1))
        ka (kind a)
        kb (kind b)]
    (cond
      (and ka kb) (long (compare (rank ka) (rank kb)))
      ka (long (if (= :-inf ka) -1 1))
      kb (long (if (= :-inf kb) 1 -1))
      :else 0)))

(defn nan-num? [x]
  (and (number? x) (Double/isNaN (double x))))

(defn- unbound-param?
  "A `$N` placeholder that Bind has not filled in yet.

   `datahike.pg.sql.params` requires this namespace, so the record type
   cannot be imported here; the name is the stable thing to test."
  [v]
  (= "datahike.pg.sql.params.ParamRef" (.getName (class v))))

(defn- runtime-type-name
  "PostgreSQL's name for a value's type, for an error raised where only
   the VALUE is left: a comparison function sees two bound values and
   has no expression to read a declared type from."
  [v]
  (get types/oid->pg-name (types/infer-oid-from-value v) "unknown"))

(defn- temporal-instant
  "A temporal carrier as a `java.time.Instant`, or nil for anything that
   is not one. `java.util.Date`, `Instant`, `LocalDateTime` and
   `LocalDate` all denote a UTC instant in this codebase; LocalDateTime
   is simply the carrier that keeps microseconds, and LocalDate the one
   a `date` column uses.

   There were TWO functions of this name in this namespace, the second
   shadowing the first from its definition on: a narrow one that handled
   only Date and LocalDateTime and THREW on anything else, and this one.
   `order-cmp` got the narrow one and the `<` family got this one, so
   `WHERE d < '2030-01-01'` on a `date` column worked through the
   operator and threw through ORDER BY -- and when the two comparators
   were merged, the surviving arm was the narrow one and a CHECK
   constraint comparing a LocalDate against a java.util.Date started
   answering 42883 instead of 23514. Hence one definition, placed before
   its first user."
  ^java.time.Instant [v]
  (cond
    (instance? java.util.Date v) (.toInstant ^java.util.Date v)
    (instance? java.time.Instant v) v
    (instance? java.time.LocalDateTime v)
    (.toInstant ^java.time.LocalDateTime v java.time.ZoneOffset/UTC)
    (instance? java.time.LocalDate v)
    (.toInstant (.atStartOfDay ^java.time.LocalDate v) java.time.ZoneOffset/UTC)
    ;; A timestamptz LITERAL folds to an OffsetDateTime; without this arm
    ;; it compared against nothing, so `'…+00'::timestamptz > ts` raised
    ;; 42883 and `=` answered false.
    (instance? java.time.OffsetDateTime v) (.toInstant ^java.time.OffsetDateTime v)
    :else nil))

(defn- mixed-temporal?
  "Two DIFFERENT temporal carriers, which are not mutually Comparable --
   a `java.util.Date` against a `LocalDateTime`, or either against the
   `LocalDate` a `date` column carries.

   The class check comes first and settles the common case: two values
   of one carrier fall through to `compare`, which is already right for
   each, so the ordinary path stays allocation-free."
  [a b]
  (and (not (identical? (class a) (class b)))
       (some? (temporal-instant a))
       (some? (temporal-instant b))))

(declare record-order-cmp order-cmp)

(defn- array-order-cmp
  "`array_cmp` (arrayfuncs.c): elements in storage order, a NULL larger
   than any non-NULL; on a tie, fewer elements sort first, then fewer
   dimensions, then the dimensions and lower bounds themselves. Without
   it `ARRAY[1,2] < ARRAY[1,3]` was 42883 -- a PgArray is not
   Comparable -- and so was any ORDER BY or max() over arrays."
  [a b]
  (let [null? #(or (nil? %) (= :__null__ %))
        ea (:elements a) eb (:elements b)
        by-element (loop [i 0]
                     (if (or (>= i (count ea)) (>= i (count eb)))
                       0
                       (let [x (nth ea i) y (nth eb i)
                             c (cond (and (null? x) (null? y)) 0
                                     (null? x) 1
                                     (null? y) -1
                                     :else (order-cmp x y))]
                         (if (zero? c) (recur (inc i)) c))))]
    (if-not (zero? by-element)
      by-element
      (let [c (compare (count ea) (count eb))]
        (if-not (zero? c)
          c
          (let [c (compare (count (:dims a)) (count (:dims b)))]
            (if-not (zero? c)
              c
              (let [c (compare (vec (:dims a)) (vec (:dims b)))]
                (if-not (zero? c) c
                        (compare (vec (:lbounds a)) (vec (:lbounds b))))))))))))

(defn timetz-sort-key
  "PostgreSQL compares UTC-equivalent microseconds, then seconds west."
  [value]
  (if (sql-null? value)
    :__null__
    (let [[usec west]
          (if (instance? java.time.OffsetTime value)
            (let [^java.time.OffsetTime time value]
              [(quot (.toNanoOfDay (.toLocalTime time)) 1000)
               (- (.getTotalSeconds (.getOffset time)))])
            (let [{:keys [usec west]}
                  (datetime-in/timetz-in value {:date-order :mdy :session-zone types/utc-zone})]
              [usec west]))]
      [(+ usec (* west 1000000)) west])))

(defn order-cmp
  "`compare`, with two corrections.

   A `byte[]` is not Comparable — PostgreSQL orders bytea by unsigned
   byte value (`byteacmp`, varlena.c), which is what compareUnsigned
   does.

   And NaN. PostgreSQL sorts NaN GREATER than every non-NaN and equal to
   itself (float.c float8_cmp_internal), giving a total order. Clojure's
   `compare` routes numbers through an `lt`-based comparison, so NaN
   compares EQUAL to everything:

     (compare ##NaN 1.0)          => 0
     (compare 1.0 ##NaN)          => 0
     (sort [1.0 ##NaN 0.5 2.0])   => (1.0 ##NaN 0.5 2.0)

   -- not merely mis-ordered but silently unsorted, and a comparator
   that is not transitive can also make a TimSort raise \"Comparison
   method violates its general contract\". So this has to be right
   BEFORE a NaN can reach a sort, which is why it lands with the change
   that lets NaN into the system at all."
  ^long [a b]
  (cond
    (and (bytes? a) (bytes? b))
    (java.util.Arrays/compareUnsigned ^bytes a ^bytes b)
    ;; UUID is ordered as 16 UNSIGNED bytes (`uuid_cmp`, uuid.c), and
    ;; `java.util.UUID.compareTo` compares its two longs SIGNED -- so
    ;; any uuid with the high bit set sorts on the wrong side. This arm
    ;; lived only in `sql-order-cmp`, the comparator the `<` family
    ;; uses, so `WHERE a < b` and `ORDER BY a` disagreed on exactly
    ;; those values. One comparator, one answer.
    (and (instance? java.util.UUID a) (instance? java.util.UUID b))
    (let [^java.util.UUID ua a
          ^java.util.UUID ub b
          high (Long/compareUnsigned (.getMostSignificantBits ua)
                                     (.getMostSignificantBits ub))]
      (if (zero? high)
        (Long/compareUnsigned (.getLeastSignificantBits ua)
                              (.getLeastSignificantBits ub))
        high))
    (and (instance? java.time.OffsetTime a) (instance? java.time.OffsetTime b))
    (compare (timetz-sort-key a) (timetz-sort-key b))
    (and (pg-rec/record? a) (pg-rec/record? b)) (record-order-cmp a b)
    (and (pg-arr/array? a) (pg-arr/array? b)) (array-order-cmp a b)
    ;; PostgreSQL has no operator between a composite and a scalar.
    (or (pg-rec/record? a) (pg-rec/record? b))
    (throw (ex-info "cannot compare record and non-record values"
                    {:error :datatype-mismatch :sqlstate "42804"}))
    (and (pg-vector/vector-value? a) (pg-vector/vector-value? b))
    (pg-vector/compare-values a b)
    (or (types/numeric-special? a) (types/numeric-special? b))
    (numeric-special-cmp a b)
    (nan-num? a) (if (nan-num? b) 0 1)
    (nan-num? b) -1
    ;; A timestamp can arrive as either carrier and the two are not
    ;; mutually Comparable. `LocalDateTime` is used where microseconds
    ;; must survive; the two INFINITIES have no LocalDateTime
    ;; representation and are always the extreme `java.util.Date`. So
    ;; `greatest('infinity'::timestamp, '2000-01-01'::timestamp)`
    ;; compares one of each and threw
    ;; "class java.util.Date cannot be cast to class
    ;; java.time.chrono.ChronoLocalDateTime".
    ;;
    ;; Normalising to the instant is correct rather than merely
    ;; type-matching: both carriers denote a UTC instant here, and the
    ;; infinity sentinels are the extreme Dates precisely so that they
    ;; order as infinities under instant comparison.
    (mixed-temporal? a b) (compare (temporal-instant a) (temporal-instant b))
    :else (compare a b)))

(defn array-sort
  "Sort numeric and boolean arrays along the first dimension, keeping bounds.
   Multidimensional slices compare lexicographically in storage order."
  [a descending? nulls-first?]
  (let [elements (:elements a)]
    (if (< (count elements) 2)
      a
      (let [elem-type (:elem-type a)
            null-order (if nulls-first? -1 1)
            cmp (fn [x y]
                  (cond
                    (sql-null? x) (if (sql-null? y) 0 null-order)
                    (sql-null? y) (- null-order)
                    descending? (order-cmp y x)
                    :else (order-cmp x y)))]
        (when-not (#{:int2 :int4 :int8 :numeric :float4 :float8 :bool} elem-type)
          (throw (ex-info (str "array_sort cannot order " (name elem-type) " elements")
                          {:error :feature-not-supported :sqlstate "0A000"})))
        (assoc a :elements
               (if (pg-arr/multidim? a)
                 (let [slabs (mapv (fn [slab]
                                     [slab (pg-arr/array
                                            elem-type
                                            (vec (pg-arr/flat-elements (assoc a :elements slab))))])
                                   elements)]
                   (mapv first (sort (fn [[_ x] [_ y]] (cmp x y)) slabs)))
                 (vec (sort cmp elements))))))))

(defn order-key-cmp
  "Compare two ORDER BY key values. `dir` is :asc or :desc; `nulls` is
   :first, :last, or nil for PostgreSQL's default -- NULLS LAST for ASC
   and NULLS FIRST for DESC, i.e. NULL sorts as the largest value.

   The null half of an ORDER BY comparator, in one place. Both the
   server's ORDER BY fallback and the window engine's within-partition
   sort need it, and the window copy had drifted: it pinned nulls LAST
   in both directions and compared with `compare` rather than
   `order-cmp`, so a DESC window ordered its NULLs the wrong end and a
   NaN sort key left the partition silently unsorted."
  ^long [va vb dir nulls]
  (let [a-null? (or (nil? va) (= :__null__ va))
        b-null? (or (nil? vb) (= :__null__ vb))
        nulls-first? (if nulls (= nulls :first) (= dir :desc))]
    (cond
      (and a-null? b-null?) 0
      a-null? (if nulls-first? -1 1)
      b-null? (if nulls-first? 1 -1)
      (= dir :desc) (order-cmp vb va)
      :else (order-cmp va vb))))

(defn- order-agg
  "Reduce with `order-cmp` rather than `clojure.core/min`/`max`, which are
   NUMERIC-ONLY — they cast to Number, so MIN/MAX over any other type
   died with a raw `class java.lang.String cannot be cast to class
   java.lang.Number`. SQL orders every scalar type, and `max(name)` is
   ordinary SQL.

   This only ever fired when two or more values were actually compared:
   `apply max` on a one-element seq returns it untouched, so single-row
   groups and `WHERE`-narrowed aggregates looked fine.

   String comparison is Java's UTF-16 code-unit order, i.e. C collation
   — the same choice already made and documented for jsonb ordering."
  [fname pick coll]
  (let [vs (remove #(= :__null__ %) coll)]
    (if (empty? vs)
      :__null__
      (do
        (when-let [tname (order-agg-type-name (first vs))]
          (no-order-agg! fname tname))
        (reduce (fn [a b] (if (pick (order-cmp b a)) b a)) vs)))))

(defn filter-min
  "MIN that ignores :__null__ sentinel values. Returns :__null__ if all filtered."
  [coll]
  (order-agg "min" neg? coll))

(defn filter-max
  "MAX that ignores :__null__ sentinel values. Returns :__null__ if all filtered."
  [coll]
  (order-agg "max" pos? coll))

(defn- filter-enum-extreme [pick coll]
  (let [pairs (remove (fn [[_rank value]] (sql-null? value)) coll)]
    (if (empty? pairs)
      :__null__
      (second (reduce (fn [a b] (if (pick (compare (first b) (first a))) b a))
                      pairs)))))

(defn filter-enum-min
  "MIN over `[declaration-rank label]` pairs, returning the label."
  [coll]
  (filter-enum-extreme neg? coll))

(defn filter-enum-max
  "MAX over `[declaration-rank label]` pairs, returning the label."
  [coll]
  (filter-enum-extreme pos? coll))

(defn filter-count
  "SQL COUNT(col) — counts non-NULL values. Unlike COUNT(*), which counts
   all rows, COUNT(col) skips rows where col IS NULL. Returns a long
   (never NULL — COUNT of empty is 0)."
  [coll]
  (count (remove #(or (nil? %) (= :__null__ %)) coll)))

(defn filter-bool-and
  "BOOL_AND/EVERY over non-NULL inputs; an empty/all-NULL group is NULL."
  [coll]
  (let [vs (remove #(or (nil? %) (= :__null__ %)) coll)
        ;; Argument resolution admits only booleans and untyped literals,
        ;; so a string here is a literal (`bool_and('t')`): boolean input.
        bool (fn [v] (if (string? v) (input/parse-bool v) v))]
    (if (empty? vs) :__null__ (every? #(true? (bool %)) vs))))

(defn filter-bool-or
  "BOOL_OR over non-NULL inputs; an empty/all-NULL group is NULL.

   There was no `bool_or` at all -- `bool_and`/`every` were mapped and
   its counterpart was not -- so `bool_or(x)` answered
   `function bool_or(boolean) does not exist`."
  [coll]
  (let [vs (remove #(or (nil? %) (= :__null__ %)) coll)
        bool (fn [v] (if (string? v) (input/parse-bool v) v))]
    (if (empty? vs) :__null__ (boolean (some #(true? (bool %)) vs)))))

(def filtered-out
  "Marker for a row an aggregate FILTER excluded.

   Distinct from `:__null__` because the two mean different things to the
   aggregates that PRESERVE nulls: `array_agg(x) FILTER (WHERE p)` keeps a
   NULL x on a row that passes p, and drops the row entirely on one that
   does not. Every other aggregate skips nulls anyway, so it only has to
   be told apart here."
  ::filtered-out)

(defn- box-array-agg
  "Box an ordered seq of array_agg element values (`:__null__` → nil) into a
   PgArray, inferring the element type from the first non-nil value."
  [ordered-vals]
  (let [vs (into [] (comp (remove #(= filtered-out %))
                          (map #(if (= :__null__ %) nil %)))
                 ordered-vals)
        arr-fn pg-arr/array
        pick-type (fn [v]
                    (cond
                      (instance? Long v)    :int8
                      (instance? Integer v) :int4
                      (integer? v)          :int8
                      (instance? Double v)  :float8
                      (float? v)            :float8
                      (boolean? v)          :bool
                      (inst? v)             :timestamptz
                      :else                 :text))
        first-v (some identity vs)
        elem-type (if (some? first-v) (pick-type first-v) :text)]
    ;; PostgreSQL's array_agg over NO rows is NULL, not an empty array --
    ;; which the docstring already claimed and the code did not do. Only
    ;; visible once an aggregate could see an empty group at all: a window
    ;; frame that excludes every row (`ROWS BETWEEN 2 PRECEDING AND 1
    ;; PRECEDING` on the first row) or a FILTER that admits none.
    (if (empty? vs) :__null__ (arr-fn elem-type vs))))

(defn filter-array-agg
  "SQL array_agg(col) — collect all non-NULL values into a PgArray.
   Element-type inferred from the first non-nil element; falls back
   to :text when the input is empty (PG would return NULL; we follow
   that by returning `:__null__`)."
  [coll]
  (box-array-agg coll))

(defn filter-jsonb-agg
  "SQL `jsonb_agg(expr)` — ONE jsonb array over the whole group.

   Was a per-row fn wrapping each value in its own array, so
   `SELECT jsonb_agg(id) FROM t` returned one row per input row instead
   of one row holding them all. Registering it in
   `sql-aggregate->datalog` is what makes datalog fold it over the
   group; `array_agg` next door is the same shape.

   NULLs are kept — PostgreSQL's jsonb_agg emits JSON null for them,
   unlike array_agg — and an empty group is SQL NULL."
  [coll]
  (let [vs (into [] (comp (remove #(= filtered-out %))
                          (map (fn [v] (if (= :__null__ v) :datahike.pg.jsonb/json-null v))))
                 coll)]
    (if (empty? vs) :__null__ vs)))

(defn filter-json-agg
  "SQL `json_agg(expr)` -- jsonb_agg's text-faithful sibling, so it is
   TEXT here rather than a value: the json family keeps the order a
   composite was built in, which a normalized value would lose.

   PostgreSQL separates elements with \", \" and precedes a composite or
   array element with a newline and a space (json_agg_transfn, json.c)."
  [coll]
  (let [vs (into [] (remove #(= filtered-out %)) coll)
        json (requiring-resolve 'datahike.pg.jsonb/serialize-json)
        structured? (fn [v] (or (sequential? v)
                                ((requiring-resolve 'datahike.pg.records/record?) v)
                                ((requiring-resolve 'datahike.pg.arrays/array?) v)))]
    (if (empty? vs)
      :__null__
      (str "["
           (->> vs
                (map-indexed (fn [i v]
                               (str (when (pos? i) (if (structured? v) ", \n " ", "))
                                    (if (= :__null__ v) "null" (json v)))))
                (apply str))
           "]"))))

(defrecord AggSortKey [v desc? nulls-first?])

(defn agg-sort-key
  "One key of an aggregate's ORDER BY carrying its own direction and
   NULL placement, so `akey-compare` can honour them per key. One flag
   for the whole list used to be all there was: `string_agg(t, ',' ORDER
   BY f, t DESC)` sorted both keys ascending, and NULLS FIRST was ignored
   -- NULLs always came last."
  [v desc? nulls-first?]
  (->AggSortKey v desc? nulls-first?))

(defn- akey-compare
  "Null-safe comparator for in-aggregate `ORDER BY` keys. A key is a
   scalar or a vector (multiple ORDER BY columns, compared
   lexicographically). NULLs sort last (PG's default NULLS LAST for
   ASC).

   `:__null__` counts as NULL, not just `nil`. SQL NULL is carried as
   that sentinel everywhere else in this namespace, and it is what a
   nullable ORDER BY column actually binds to — so ordering by one threw
   `class clojure.lang.Keyword cannot be cast to class java.lang.String`
   rather than sorting it last.

   The scalar comparison is `order-cmp`, not `compare`. This function
   had its own `:else (compare a b)`, which made an aggregate's ORDER BY
   the one sort in the system that disagreed with every other:
   `string_agg(v::text, ',' ORDER BY v)` over uuids sorted them SIGNED,
   so a uuid with the high bit set came out first, and ordering by a
   `bytea` key threw `class [B cannot be cast to class
   java.lang.Comparable` because a byte array is not Comparable at all.
   `order-cmp` answers both, along with intervals, composites and NaN.

   The general `(= a b) 0` shortcut is gone with it: `=` is false for
   two NaNs and identity for two byte arrays, so it answered those two
   cases WORSE than the comparator it was short-circuiting."
  [a b]
  (let [null? (fn [x] (or (nil? x) (= :__null__ x)))]
    (cond
      (and (instance? AggSortKey a) (instance? AggSortKey b))
      (let [x (:v a) y (:v b) nf? (:nulls-first? a)]
        (cond (and (null? x) (null? y)) 0
              (null? x) (if nf? -1 1)
              (null? y) (if nf? 1 -1)
              :else (let [c (order-cmp x y)] (if (:desc? a) (- c) c))))

      (and (vector? a) (vector? b))
      (loop [a a b b]
        (cond (and (empty? a) (empty? b)) 0
              (empty? a) -1
              (empty? b) 1
              :else (let [c (akey-compare (first a) (first b))]
                      (if (zero? c) (recur (subvec a 1) (subvec b 1)) c))))
      (and (null? a) (null? b)) 0
      (null? a) 1
      (null? b) -1
      :else (order-cmp a b))))

(defn- agg-ordered-values
  "The values of a collection of [sort-key value] pairs, in sort-key
   order. The shape every in-aggregate ORDER BY uses: the translator
   pairs each value with its key, and the aggregate sorts before folding.

   PostgreSQL applies an aggregate's own ORDER BY to the input rows
   (nodeAgg.c), so it is observable in any aggregate whose result depends
   on element order -- array_agg, string_agg, and the whole json family."
  [coll desc?]
  (map second (sort-by first
                       (if desc?
                         (fn [a b] (akey-compare b a))
                         akey-compare)
                       coll)))

(def ^:private interval-value-eq
  (delay @(requiring-resolve 'datahike.pg.interval.core/value-eq?)))

(def ^:private interval-pred
  (delay @(requiring-resolve 'datahike.pg.interval.core/interval?)))

(defn- interval-value? [v] (@interval-pred v))

(def ^:private interval-value-key
  (delay @(requiring-resolve 'datahike.pg.interval.core/value-key)))

(defn value-key
  "A value as its SQL-EQUALITY key, for the `clojure.core` operations
   that take no comparator -- `distinct`, `set`, `clojure.set/*`,
   `contains?` -- and for any grouping key we build ourselves.

   PostgreSQL decides GROUP BY, DISTINCT and the set operations with
   the type's own equality and hash from the opclass
   (`execTuplesHashPrepare`, executor/execGrouping.c). Clojure's `=`
   disagrees with it for FOUR families, each a silent wrong answer
   where it bites -- all four verified against the oracle:

     NaN          `=` is false, PostgreSQL groups NaNs together
                  (float8_cmp_internal orders NaN above everything and
                  equal to itself), so `GROUP BY` split every NaN into
                  its own group.
     byte[]       `=` is IDENTITY, so two equal bytea values never
                  grouped. PostgreSQL compares the bytes.
     BigDecimal   `(= 1.0M 1.00M)` is false because the scales differ,
                  while `1.0::numeric = 1.00::numeric` is TRUE. Note
                  this is the same shape as interval: equal values that
                  PRINT differently (`1.00::numeric::text` is `1.00`),
                  so the equality is COARSER than the text and cannot
                  be `.equals`.
     PgInterval   `.equals` is representational on purpose -- see
                  `interval/core.clj` -- so the opclass equality has to
                  be supplied here.

   A float array (pgvector) is left alone: PostgreSQL has no equality
   operator for it at all, and `stmt.clj` refuses GROUP BY over one
   rather than guessing.

   The key is only ever compared with other keys, never rendered -- the
   surviving ROW is the original value, because PostgreSQL keeps the
   first-seen spelling of a tie."
  [v]
  (cond
    (@interval-pred v) (@interval-value-key v)
    ;; One canonical NaN, so every NaN keys alike. `Double/NaN` itself
    ;; cannot be the key: `(= Double/NaN Double/NaN)` is false.
    (nan-num? v) ::nan
    (bytes? v) (vec ^bytes v)
    ;; `stripTrailingZeros` makes 1.0M and 1.00M the same key. It also
    ;; normalises 1E+1 and 10, which `numeric_eq` likewise calls equal.
    (instance? java.math.BigDecimal v) (.stripTrailingZeros ^java.math.BigDecimal v)
    ;; The other numeric carriers key as numeric when they hold an
    ;; integral value: `SELECT 1 UNION SELECT 1.0` is ONE row in
    ;; PostgreSQL (the branches resolve to numeric), and a Long and a
    ;; BigDecimal are never `=`. The zero arm also folds -0.0 into 0.0,
    ;; which float8_eq calls equal and DISTINCT kept apart.
    (and (or (instance? Double v) (instance? Float v))
         (not (Double/isInfinite (double v)))
         (== (double v) (Math/rint (double v)))
         (< (Math/abs (double v)) 1.0E15))
    (.stripTrailingZeros (java.math.BigDecimal/valueOf (long (double v))))
    (or (instance? Long v) (instance? Integer v) (instance? Short v))
    (.stripTrailingZeros (java.math.BigDecimal/valueOf (long v)))
    (instance? java.math.BigInteger v)
    (.stripTrailingZeros (java.math.BigDecimal. ^java.math.BigInteger v))
    :else v))

(defn row-value-key
  "`value-key` over a result ROW, for the set operations."
  [row]
  (if (sequential? row) (mapv value-key row) (value-key row)))

(defn distinct-by-value
  "`distinct`, under SQL equality rather than `.equals`."
  [coll]
  (->> coll (reduce (fn [[seen out] v]
                      (let [k (row-value-key v)]
                        (if (contains? seen k) [seen out]
                            [(conj seen k) (conj out v)])))
                    [#{} []])
       second))

(defn distinct-input
  "An aggregate's DISTINCT input. PostgreSQL implements DISTINCT by
   SORTING the input rows and dropping adjacent equals (nodeAgg.c), so
   the duplicates go AND the survivors come out ascending -- which is
   observable in every aggregate whose result depends on element order:
   `array_agg(DISTINCT v)` over 2,1,5,2 is `{1,2,5}`, not `{2,1,5}`.

   `:__null__` is dropped here the way the filter-* aggregates drop it,
   and the sort is `akey-compare`, so a NULL among the values cannot
   throw."
  [coll]
  (let [ds (distinct-by-value (remove #(or (nil? %) (= :__null__ %)) coll))]
    (try (sort akey-compare ds) (catch Throwable _ ds))))

(defn distinct-agg
  "`f` applied to its DISTINCT input. One wrapper per aggregate rather
   than deduplicating the Datalog find set, because the find set is one
   per QUERY: with `sum(DISTINCT v), sum(v)` in the same SELECT, one
   aggregate needs the duplicates and the other must not see them, and
   PostgreSQL computes each independently."
  [f]
  (fn [coll] (f (distinct-input coll))))

(defn filter-array-agg-ordered
  "SQL array_agg(expr ORDER BY … ASC) — `coll` is a collection of
   [sort-key value] pairs; sort ascending by sort-key, then box the values."
  [coll]
  (box-array-agg (agg-ordered-values coll false)))

(defn filter-array-agg-ordered-desc
  "SQL array_agg(expr ORDER BY … DESC) — descending counterpart of
   filter-array-agg-ordered."
  [coll]
  (box-array-agg (agg-ordered-values coll true)))

;; The json family had no ordered form at all, so `json_agg(x ORDER BY x)`
;; silently returned the rows in whatever order the scan produced. It
;; agreed with PostgreSQL only when that order already matched -- which is
;; how a test asserting `[1, 6]` passed while the ORDER BY did nothing.

(defn filter-json-agg-ordered [coll] (filter-json-agg (agg-ordered-values coll false)))
(defn filter-json-agg-ordered-desc [coll] (filter-json-agg (agg-ordered-values coll true)))
(defn filter-jsonb-agg-ordered [coll] (filter-jsonb-agg (agg-ordered-values coll false)))
(defn filter-jsonb-agg-ordered-desc [coll] (filter-jsonb-agg (agg-ordered-values coll true)))

(defn pg-many-ref-array
  "Per-row Datalog fn for `:db.cardinality/many :db.type/ref` SQL
   projection: given the source entity-id, fetch all values of
   `ref-attr` (each is a target entity-id), look up `target-pk-attr`
   on each, and return a PgArray of the resulting PK values.

   Empty for source entities with no ref values — matches what a
   real PG `int[]` column would render for a row that has no
   elements. Avoids the Datalog `array_agg` + or-join dance because
   it runs per-row in pure Clojure: the source entity is already
   bound, so we just do two lookups and box.

   Used as `[(?pg-many-ref-array $ ?source-eid :order/tags :tag/id) ?out]`
   in the translator-emitted Datalog query."
  [db source-eid ref-attr target-pk-attr]
  (let [arr-ns (some-> 'datahike.pg.arrays find-ns)
        _ (when-not arr-ns (require 'datahike.pg.arrays))
        arr-fn (resolve 'datahike.pg.arrays/array)
        ;; eavt scan: all `[source-eid ref-attr v]` datoms.
        datoms-fn d/datoms
        target-eids (mapv :v (datoms-fn db {:index :eavt
                                            :components [source-eid ref-attr]}))
        ;; Per-target lookup of the PK value. Nil targets (deleted
        ;; or schema-attr eids) drop out; real-target-with-no-PK
        ;; passes through nil, matching PG's NULL element.
        pks (vec
             (for [eid target-eids
                   :let [pk-datoms (datoms-fn db {:index :eavt
                                                  :components [eid target-pk-attr]})
                         v (some-> ^datahike.datom.Datom (first pk-datoms) .-v)]
                   :when (some? v)]
               v))
        ;; Element type from the target PK attr's :db/valueType, NOT
        ;; from the first sample value (which would mistype an empty
        ;; array as :text). Defaults to :int8 — most FK PKs are bigint.
        schema (dbi/-schema db)
        target-vtype (get-in schema [target-pk-attr :db/valueType])
        elem-type (case target-vtype
                    :db.type/long    :int8
                    :db.type/string  :text
                    :db.type/uuid    :uuid
                    :db.type/bigdec  :numeric
                    :db.type/instant :timestamptz
                    :int8)]
    (arr-fn elem-type pks)))

(defn filter-count-distinct
  "SQL COUNT(DISTINCT col) — counts distinct non-NULL values."
  [coll]
  (count (distinct (remove #(or (nil? %) (= :__null__ %)) coll))))

(defn- drop-nulls [coll]
  (remove #(or (nil? %) (= :__null__ %)) coll))

(defn- drop-pair-nulls
  "For pair-aggregate inputs `[[p v] …]`, drop pairs whose value is
   nil/sentinel. Used by percentile / mode aggregates that receive the
   ordered-set parameter alongside the per-row value."
  [coll]
  (remove (fn [[_ v]] (or (nil? v) (= :__null__ v))) coll))

(defn filter-percentile-cont
  "PG `PERCENTILE_CONT(p) WITHIN GROUP (ORDER BY x)` — linearly-
   interpolated continuous percentile. Receives a coll of `[p x]` pairs
   (every `p` is the same constant, threaded per-row by the translator
   so the aggregate fn can stay single-arg per Datahike's aggregate
   contract). Returns the interpolated p-th percentile of the x values,
   `:__null__` for an empty input."
  [coll]
  (let [pairs (drop-pair-nulls coll)
        vs    (sort (map second pairs))
        n     (count vs)]
    (cond
      (zero? n) :__null__
      (== 1 n)  (first vs)
      :else
      (let [p (double (first (first pairs)))
            idx (* p (dec n))
            lo (long (Math/floor idx))
            hi (long (Math/ceil idx))
            frac (- idx lo)]
        (+ (* (nth vs lo) (- 1.0 frac))
           (* (nth vs hi) frac))))))

(defn filter-percentile-disc
  "PG `PERCENTILE_DISC(p) WITHIN GROUP (ORDER BY x)` — discrete
   percentile, no interpolation. Returns the value at position
   `ceil(p * n)` (1-based) in the sorted non-null x values."
  [coll]
  (let [pairs (drop-pair-nulls coll)
        vs    (sort (map second pairs))
        n     (count vs)]
    (if (zero? n)
      :__null__
      (let [p (double (first (first pairs)))
            idx (max 0 (min (dec n) (dec (long (Math/ceil (* p n))))))]
        (nth vs idx)))))

(defn filter-mode
  "PG `MODE() WITHIN GROUP (ORDER BY x)` — most frequent value.
   Receives raw x values (no percentile parameter). Tie-broken by
   ORDER BY ascending, matching PG's stable-sort tiebreak."
  [coll]
  (let [vs (drop-nulls coll)]
    (if (empty? vs)
      :__null__
      (let [freq (frequencies vs)
            max-cnt (apply max (vals freq))
            winners (filter #(= max-cnt (val %)) freq)]
        (first (sort (map key winners)))))))

(defn- bd-sqrt
  "Square root of a non-negative BigDecimal, rounded HALF_UP to `rscale`
   decimals -- PostgreSQL's `sqrt_var`, which computes to at least one
   guard digit and then `round_var`s to the requested scale."
  ^java.math.BigDecimal [^java.math.BigDecimal x ^long rscale]
  (if (zero? (.signum x))
    (.setScale java.math.BigDecimal/ZERO (int rscale))
    (let [mc (java.math.MathContext. (int (+ (.precision x) rscale 4))
                                     java.math.RoundingMode/HALF_UP)]
      (.setScale (.sqrt x mc) (int rscale) java.math.RoundingMode/HALF_UP))))

(defn- numeric-stddev-internal
  "PostgreSQL's `numeric_stddev_internal` (numeric.c), exactly.

   VAR_SAMP / VAR_POP / STDDEV_SAMP / STDDEV_POP over int2, int4, int8 or
   numeric return NUMERIC in PostgreSQL -- only the float4 / float8
   overloads return float8. Computing them in double instead was wrong
   twice over: the last digits differed (PG 26754.55172957, ours
   26754.55172956557, because the numeric result carries
   select_div_scale's digit count rather than a double's), and
   `stddev(bigint)` OVERFLOWED -- `(reduce + 0 …)` over int8 values near
   Long/MAX_VALUE threw where PostgreSQL simply widens.

   The formula avoids a mean entirely, which is what keeps it exact:

     numerator = N * sum(x^2) - sum(x)^2
     denom     = N * (N-1)   (sample)   or   N * N   (population)
     variance  = numerator / denom       at select_div_scale
     stddev    = sqrt(variance)          at the same scale

   A negative numerator can only be roundoff, and PostgreSQL answers 0."
  [coll sample? variance?]
  (let [vs (drop-nulls coll)
        n  (count vs)]
    (cond
      (zero? n) :__null__
      (and sample? (<= n 1)) :__null__
      ;; "By analogy to the behavior of the float8 functions, any infinity
      ;; input produces NaN output" -- numeric.c.
      (some types/numeric-special? vs) Double/NaN
      :else
      (let [bds   (mapv ->bigdec vs)
            ^java.math.BigDecimal sum-x
            (reduce (fn [^java.math.BigDecimal a ^java.math.BigDecimal b] (.add a b))
                    java.math.BigDecimal/ZERO bds)
            ^java.math.BigDecimal sum-x2
            (reduce (fn [^java.math.BigDecimal a ^java.math.BigDecimal b]
                      (.add a (.multiply b b)))
                    java.math.BigDecimal/ZERO bds)
            ^java.math.BigDecimal n-bd (java.math.BigDecimal/valueOf (long n))
            ;; rscale for the two products, from sumX's scale BEFORE
            ;; squaring -- both products are exact at it.
            rs0   (int (* 2 (.scale sum-x)))
            vx    (.setScale (.multiply sum-x sum-x) rs0 java.math.RoundingMode/HALF_UP)
            vx2   (.setScale (.multiply n-bd sum-x2) rs0 java.math.RoundingMode/HALF_UP)
            numer (.subtract vx2 vx)]
        (if (<= (.signum numer) 0)
          java.math.BigDecimal/ZERO
          (let [denom (if sample?
                        (.multiply n-bd (java.math.BigDecimal/valueOf (long (dec n))))
                        (.multiply n-bd n-bd))
                rscale (int (div-result-scale numer denom))
                var-v (.divide numer denom rscale java.math.RoundingMode/HALF_UP)]
            (if variance? var-v (bd-sqrt var-v rscale))))))))

(defn filter-variance-samp-numeric
  "VAR_SAMP over int2/int4/int8/numeric -- NUMERIC, per PostgreSQL."
  [coll] (numeric-stddev-internal coll true true))

(defn filter-variance-pop-numeric
  "VAR_POP over int2/int4/int8/numeric -- NUMERIC, per PostgreSQL."
  [coll] (numeric-stddev-internal coll false true))

(defn filter-stddev-samp-numeric
  "STDDEV_SAMP over int2/int4/int8/numeric -- NUMERIC, per PostgreSQL."
  [coll] (numeric-stddev-internal coll true false))

(defn filter-stddev-pop-numeric
  "STDDEV_POP over int2/int4/int8/numeric -- NUMERIC, per PostgreSQL."
  [coll] (numeric-stddev-internal coll false false))

(defn- youngs-cramer
  "PostgreSQL's float8 variance accumulator (`float8_accum`, float.c):
   the Youngs-Cramer one-pass update, returning [N Sx Sxx].

     N += 1;  Sx += x
     Sxx += (x*N - Sx)^2 / (N * N_prev)      -- after the first value

   Not the textbook two-pass mean formula, which is what this file used
   and which rounds differently in the last place: PostgreSQL's answer is
   this sequence of double operations, so reproducing the answer means
   reproducing the sequence."
  [vs]
  (reduce (fn [[^long n ^double sx ^double sxx] v]
            (let [x  (double v)
                  n' (inc n)
                  sx' (+ sx x)]
              (if (pos? n)
                (let [tmp (- (* x n') sx')]
                  [n' sx' (+ sxx (/ (* tmp tmp) (* (double n') (double n))))])
                [n' sx' (if (or (Double/isNaN x) (Double/isInfinite x))
                          Double/NaN
                          sxx)])))
          [0 0.0 0.0] vs))

(defn filter-variance-samp
  "SQL VAR_SAMP(x) over float4/float8 — float8, ignores :__null__/nil.
   :__null__ when fewer than 2 non-null values remain (matches PG).
   int2/int4/int8/numeric take `filter-variance-samp-numeric`."
  [coll]
  (let [[n _ sxx] (youngs-cramer (drop-nulls coll))]
    (if (< (long n) 2) :__null__ (/ (double sxx) (dec (long n))))))

(defn filter-variance-pop
  "SQL VAR_POP(x) over float4/float8 — float8. :__null__ for an empty
   group; 0 for a single value, as PostgreSQL gives."
  [coll]
  (let [[n _ sxx] (youngs-cramer (drop-nulls coll))]
    (if (< (long n) 1) :__null__ (/ (double sxx) (double (long n))))))

(defn filter-stddev-samp
  "SQL STDDEV_SAMP(x) over float4/float8. See filter-variance-samp."
  [coll]
  (let [v (filter-variance-samp coll)]
    (if (= :__null__ v) :__null__ (Math/sqrt (double v)))))

(defn filter-stddev-pop
  "SQL STDDEV_POP(x) over float4/float8. See filter-variance-pop."
  [coll]
  (let [v (filter-variance-pop coll)]
    (if (= :__null__ v) :__null__ (Math/sqrt (double v)))))

(defn filter-jsonb-object-agg
  "SQL `jsonb_object_agg(k, v)` — one object over the whole group.
   Input is a collection of `[k v]` pairs, the shape the two-argument
   aggregate path already produces for CORR.

   jsonb semantics: keys are canonicalised and a duplicate key takes the
   LAST value, which `into {}` gives directly. A NULL key is an error in
   PostgreSQL; we drop the pair rather than produce a null key."
  [pairs]
  (let [ps (remove (fn [p] (let [k (first p)] (or (nil? k) (= :__null__ k)))) pairs)]
    (if (empty? ps)
      :__null__
      (into {}
            (map (fn [p]
                   [(str (first p))
                    (let [v (second p)]
                      (if (or (nil? v) (= :__null__ v))
                        :datahike.pg.jsonb/json-null
                        v))]))
            ps))))

(declare pg-str)

(defn filter-string-agg
  "SQL `string_agg(expr, delimiter)` — ONE string over the whole group.

   Was a per-row function that stringified its value and DISCARDED the
   delimiter, so `string_agg(nm, ',')` returned one row per input row
   instead of the single joined string. Registering it in
   `sql-aggregate->datalog` is what makes datalog fold it over the
   group; `jsonb_agg` next door had the same defect and the same fix.

   Input is a collection of `[value delimiter]` pairs — the shape the
   two-argument aggregate path already produces for CORR and the object
   aggregates. The delimiter is per-row only because that is how it
   reaches the aggregate; every row carries the same one, so the first
   is taken.

   PostgreSQL SKIPS null inputs and answers NULL for an all-null or
   empty group."
  [pairs]
  (let [ps (remove (fn [p] (let [v (first p)] (or (nil? v) (= :__null__ v)))) pairs)]
    (if (empty? ps)
      :__null__
      (let [d (second (first ps))]
        (str/join (if (or (nil? d) (= :__null__ d)) "" (pg-str d))
                  ;; `pg-str`, not `str`: a bytea value is a byte[], and
                  ;; `str` rendered it as its Java identity --
                  ;; `string_agg(b, ',')` over one bytea answered
                  ;; `[B@2e349857`, a different string on every run.
                  (map (comp pg-str first) ps))))))

(defn filter-string-agg-ordered
  "SQL `string_agg(expr, delim ORDER BY … ASC)` — `coll` is a collection
   of `[sort-key value delimiter]` triples; sort ascending by sort-key,
   then join. Separate from the array_agg pair shape because the
   delimiter has to ride along too."
  [coll]
  (filter-string-agg (map (fn [t] [(nth t 1) (nth t 2)])
                          (sort-by first akey-compare coll))))

(defn filter-string-agg-ordered-desc
  "Descending counterpart of `filter-string-agg-ordered`."
  [coll]
  (filter-string-agg (map (fn [t] [(nth t 1) (nth t 2)])
                          (sort-by first (fn [a b] (akey-compare b a)) coll))))

(defn filter-json-object-agg
  "SQL `json_object_agg(k, v)` — the text-faithful sibling.

   `json` keeps insertion order and DUPLICATE keys, so this builds text
   directly rather than a map. PostgreSQL pads this one:
   `{ \"b\" : 1, \"a\" : 2 }` — braces spaced, colons spaced."
  [pairs]
  (let [ps (remove (fn [p] (let [k (first p)] (or (nil? k) (= :__null__ k)))) pairs)]
    (if (empty? ps)
      :__null__
      (str "{ "
           (clojure.string/join
            ", " (map (fn [p]
                        ;; A key is always a JSON STRING; serialising it
                        ;; re-read `"1"` as the number 1 and printed
                        ;; `{ 1 : ... }`.
                        (str ((requiring-resolve 'datahike.pg.jsonb/json-string-literal)
                              (first p))
                             " : "
                             ((requiring-resolve 'datahike.pg.jsonb/serialize-jsonb)
                              (second p))))
                      ps))
           " }"))))

(defn filter-corr
  "SQL CORR(y, x) — Pearson correlation. Input is a collection of [x y]
   pairs (as produced by translate-select for two-arg CORR). Pairs where
   either element is :__null__/nil are dropped. Returns :__null__ when
   fewer than 2 pairs remain or the denominator is zero (one side is a
   constant)."
  [pairs]
  (let [valid (remove (fn [p]
                        (let [a (first p) b (second p)]
                          (or (nil? a) (= :__null__ a)
                              (nil? b) (= :__null__ b))))
                      pairs)
        n (count valid)
        xs (map #(double (first %)) valid)
        ys (map #(double (second %)) valid)
        ;; PostgreSQL treats an all-NaN input column as *not* constant,
        ;; while an ordinary all-equal column still makes correlation
        ;; undefined. This ordering matters for corr(0.1, 'NaN'): the
        ;; finite side decides NULL before NaN contaminates the sums.
        finite-constant? (fn [values]
                           (and (seq values)
                                (not (Double/isNaN (double (first values))))
                                (apply = values)))]
    (if (< n 2)
      :__null__
      (if (or (finite-constant? xs) (finite-constant? ys))
        :__null__
        (let [sx  (reduce + 0.0 xs)
              sy  (reduce + 0.0 ys)
              sxx (reduce + 0.0 (map #(* % %) xs))
              syy (reduce + 0.0 (map #(* % %) ys))
              sxy (reduce + 0.0 (map * xs ys))
              denom (* (Math/sqrt (- (* n sxx) (* sx sx)))
                       (Math/sqrt (- (* n syy) (* sy sy))))]
          (if (zero? denom)
            :__null__
            (/ (- (* n sxy) (* sx sy)) denom)))))))

;; ---------------------------------------------------------------------------
;; null-safe wrapper + SQL null-safe arithmetic
;; Resolved by Datahike's `resolve-fn` at query time from fully-qualified
;; symbols emitted by translate-binary-arith.

(defn- deferred-call-marker? [v]
  (and (map? v)
       (contains? #{:nextval :now :eval :random-uuid :uuid-v7 :raise :projection :assignment}
                  (some (fn [[k value]] (when (= :fn k) value)) v))))

(defn null-safe
  "Wrap a scalar function `f` to propagate SQL NULL: if any argument is the
   `:__null__` sentinel (or Clojure nil), return `:__null__` without calling
   `f`. Otherwise apply `f` to the arguments.

   Used to make scalar SQL functions (upper, lower, substring, length, abs,
   arithmetic, ...) match SQL semantics: `UPPER(NULL) = NULL`, `LENGTH(NULL)
   = NULL`, `1 + NULL = NULL`. Without this guard, Clojure string/numeric
   functions throw on `:__null__` (a Keyword, not a String/Number)."
  [f]
  (letfn [(concrete [args]
            (if (some #(or (nil? %) (= :__null__ %)) args)
              :__null__
              (apply f args)))
          (deferred [args]
            {:fn :projection
             :projection-fn (fn [& resolved] (concrete resolved))
             :args (vec args)})]
    (fn null-safe-call
      ([] (f))
      ([a]
       (if (deferred-call-marker? a)
         (deferred [a])
         (if (or (nil? a) (= :__null__ a)) :__null__ (f a))))
      ([a b]
       (if (or (deferred-call-marker? a) (deferred-call-marker? b))
         (deferred [a b])
         (if (or (nil? a) (= :__null__ a) (nil? b) (= :__null__ b))
           :__null__
           (f a b))))
      ([a b c]
       (if (or (deferred-call-marker? a)
               (deferred-call-marker? b)
               (deferred-call-marker? c))
         (deferred [a b c])
         (if (or (nil? a) (= :__null__ a)
                 (nil? b) (= :__null__ b)
                 (nil? c) (= :__null__ c))
           :__null__
           (f a b c))))
      ([a b c & more]
       (let [args (into [a b c] more)]
         (if (some deferred-call-marker? args)
           (deferred args)
           (concrete args)))))))

(def seek-no-match
  "Sentinel for a comparison constant that cannot equal ANY value of the
   attribute's stored type -- `intcol = 2.5`. Used as the seek key so the
   index lookup correctly finds nothing."
  ::seek-no-match)

(defn seek-no-match-key
  "Return a seek key whose JVM type cannot inhabit `value-type`.

   A single sentinel is not safe for every Datahike scalar type: keywords
   are valid stored values too.  NULL equality must never find a user value,
   so keyword columns use a String and ref columns avoid a Keyword that
   Datahike could resolve as an ident.  The remaining SQL-visible storage
   types cannot contain this private keyword."
  [value-type]
  (if (contains? #{:db.type/keyword :db.type/ref} value-type)
    "\u0000pg-datahike/no-seek-match"
    seek-no-match))

(defn- exact-long-seek-key
  "Return the exactly equal int64 representation of `v`, or
   `seek-no-match` when none exists.

   Never decide integrality through `double`: that loses integer bits above
   2^53, rounds high-scale decimals, and represents Long/MAX_VALUE as 2^63.
   PostgreSQL's bigint = numeric comparison is exact, so reverse-coercing the
   comparison constant for an index seek must be exact and range checked too."
  [v]
  (try
    (cond
      (instance? java.math.BigDecimal v)
      (.longValueExact ^java.math.BigDecimal v)

      (instance? java.math.BigInteger v)
      (.longValueExact ^java.math.BigInteger v)

      (ratio? v)
      (let [n (numerator v)
            d (denominator v)]
        (if (zero? (mod n d))
          (exact-long-seek-key (quot n d))
          seek-no-match))

      (integer? v)
      (.longValueExact ^java.math.BigInteger (biginteger v))

      (or (instance? Double v) (instance? Float v))
      (let [d (double v)]
        (if (Double/isFinite d)
          (.longValueExact (java.math.BigDecimal/valueOf d))
          seek-no-match))

      :else seek-no-match)
    (catch ArithmeticException _
      seek-no-match)))

(defn seek-key
  "Narrow a comparison constant to an attribute's stored type so that
   `col = <const>` can stay an INDEX SEEK rather than a scan.

   A datom pattern matches by value equality, which is type-sensitive,
   so the seek key has to be the type the column actually stores.
   PostgreSQL gets there by resolving the operator and casting the
   constant; this is the same step. It matters because a decimal literal
   is `numeric`: `WHERE f = 1.5` on a float8 column now arrives as a
   BigDecimal and would match nothing.

   Returns `seek-no-match` when the constant is not exactly
   representable in the stored type -- `intcol = 2.5` is false for every
   row, and a seek on a key nothing equals says precisely that.
   Non-numeric types pass through untouched."
  [v vtype]
  (cond
    (or (nil? v) (= :__null__ v)) v

    (= vtype :db.type/keyword)
    (cond
      (keyword? v) v
      (symbol? v) (keyword v)
      (and (string? v) (not (str/blank? v))) (keyword v)
      :else (seek-no-match-key vtype))

    (= vtype :db.type/symbol)
    (cond
      (symbol? v) v
      (keyword? v) (symbol (namespace v) (name v))
      (and (string? v) (not (str/blank? v))) (symbol v)
      :else (seek-no-match-key vtype))

    (= vtype :db.type/bigdec)
    (cond
      (types/numeric-special? v) (types/numeric-value->storage v)
      (number? v) (bigdec v)
      :else (seek-no-match-key vtype))

    (not (number? v)) v
    :else
    (case vtype
      :db.type/long   (exact-long-seek-key v)
      :db.type/double (double v)
      :db.type/float  (float v)
      v)))

(declare sql-eq?)

(def ^:private record-no-equality-oids
  "Types PostgreSQL cannot compare for record equality."
  #{types/oid-json types/oid-point})

(def ^:private record-no-order-oids
  "Types without a PostgreSQL btree comparison function."
  #{types/oid-json types/oid-point})

(defn- record-null? [v]
  (or (nil? v) (= :__null__ v)))

(defn- record-field-type-name [oid]
  (get types/oid->pg-name oid (str "oid " oid)))

(defn- check-record-field-types! [left right column]
  (when-not (= (:oid left) (:oid right))
    (throw (ex-info
            (str "cannot compare dissimilar column types "
                 (record-field-type-name (:oid left)) " and "
                 (record-field-type-name (:oid right))
                 " at record column " column)
            {:error :datatype-mismatch
             :sqlstate "42804"}))))

(defn- record-width-error! []
  (throw (ex-info "cannot compare record types with different numbers of columns"
                  {:error :datatype-mismatch
                   :sqlstate "42804"})))

(defn- record-eq?
  "PostgreSQL record_eq: compare fields in order, with two NULL fields equal.
   Type and width mismatches are errors, not unequal records."
  [left right]
  (loop [lfs (:fields left), rfs (:fields right), column 1]
    (let [lf (first lfs), rf (first rfs)]
      (cond
        (and (nil? lf) (nil? rf)) true
        (or (nil? lf) (nil? rf)) (record-width-error!)
        :else
        (do
          (check-record-field-types! lf rf column)
          (when (contains? record-no-equality-oids (:oid lf))
            (throw (ex-info
                    (str "could not identify an equality operator for type "
                         (record-field-type-name (:oid lf)))
                    {:error :undefined-function
                     :sqlstate "42883"})))
          (let [lv (:value lf), rv (:value rf)]
            (cond
              (and (record-null? lv) (record-null? rv))
              (recur (next lfs) (next rfs) (inc column))

              (or (record-null? lv) (record-null? rv)) false

              (sql-eq? lv rv)
              (recur (next lfs) (next rfs) (inc column))

              :else false)))))))

(declare sql-order-cmp)

(defn- record-order-cmp
  "PostgreSQL record_cmp: lexicographic fields, with NULL greater than a
   non-NULL field. Width is checked only if the shared prefix is equal."
  [left right]
  (loop [lfs (:fields left), rfs (:fields right), column 1]
    (let [lf (first lfs), rf (first rfs)]
      (cond
        (and (nil? lf) (nil? rf)) 0
        (or (nil? lf) (nil? rf)) (record-width-error!)
        :else
        (do
          (check-record-field-types! lf rf column)
          (when (contains? record-no-order-oids (:oid lf))
            (throw (ex-info
                    (str "could not identify a comparison function for type "
                         (record-field-type-name (:oid lf)))
                    {:error :undefined-function
                     :sqlstate "42883"})))
          (let [lv (:value lf), rv (:value rf)
                cmp (cond
                      (and (record-null? lv) (record-null? rv)) 0
                      (record-null? lv) 1
                      (record-null? rv) -1
                      :else
                      (try
                        (sql-order-cmp lv rv)
                        (catch ClassCastException _
                          (throw (errors/pg-error
                                  :feature-not-supported
                                  {:message
                                   (str "record comparison for type "
                                        (record-field-type-name (:oid lf))
                                        " is not supported")})))))]
            (if (zero? cmp)
              (recur (next lfs) (next rfs) (inc column))
              cmp)))))))

(defn sql-eq?
  "SQL `=`. Numbers compare BY VALUE across types.

   PostgreSQL resolves a cross-type numeric comparison by promoting to
   the wider type, so `1.5::numeric = 1.5::float8` and `2 = 2.0` are both
   true. Clojure's `=` is type-sensitive for numbers -- `(= 1.5M 1.5)` is
   FALSE -- so every such comparison answered no rows:

     WHERE n = 1.5   (n numeric)  -> no rows
     WHERE i = 2.0   (i integer)  -> no rows
     WHERE n = f     (numeric vs float8) -> no rows

   `==` is the value comparison, and it promotes the same way PostgreSQL
   does (`(== 0.1M 0.1)` is true, matching `0.1::numeric = 0.1::float8`).
   Anything that is not a pair of numbers keeps `=`, including the
   `:__null__` sentinel -- three-valued logic is decided by the null
   guards around the predicate, not here.

   The ordering comparisons never had this problem: Clojure's `<` `>`
   `<=` `>=` are already cross-type."
  [a b]
  (cond
    (and (pg-rec/record? a) (pg-rec/record? b)) (record-eq? a b)
    (or (pg-rec/record? a) (pg-rec/record? b)) false
    ;; An ARRAY column comes back as canonical PG text ("{1,2,3}") while an
    ;; ARRAY[...] literal is a PgArray record, so `arr = ARRAY[1,2,3]`
    ;; compared a String to a record and answered false for every row.
    ;; Parse the text side with the record's element type and compare.
    (and (pg-arr/array? a) (string? b)) (sql-eq? a (pg-arr/from-pg-text b (:elem-type a)))
    (and (pg-arr/array? b) (string? a)) (sql-eq? (pg-arr/from-pg-text a (:elem-type b)) b)
    (and (pg-arr/array? a) (pg-arr/array? b))
    (let [elem-eq? (case (:elem-type a)
                     :jsonb jb/jsonb-eq?
                     :bpchar (fn [x y] (= (some-> x (str/replace #" +\z" ""))
                                          (some-> y (str/replace #" +\z" ""))))
                     sql-eq?)]
      (and (= (:elem-type a) (:elem-type b))
           (= (:dims a) (:dims b))
           (= (:lbounds a) (:lbounds b))
           (every? true? (map elem-eq? (pg-arr/flat-elements a) (pg-arr/flat-elements b)))))
    (and (bytes? a) (bytes? b)) (java.util.Arrays/equals ^bytes a ^bytes b)
    ;; INTERVAL uses the OPCLASS equality, not `.equals`. The carrier's
    ;; `.equals` is representational -- PostgreSQL's `datumIsEqual`, the
    ;; one `_equalConst` uses to compare plan constants -- so `1 mon` and
    ;; `30 days` are different VALUES there and must not be here:
    ;; `'1 mon'::interval = '30 days'::interval` is TRUE in PostgreSQL,
    ;; because the `=` operator is `interval_eq`.
    ;;
    ;; This is the same split PostgreSQL maintains: node comparison is
    ;; `datumIsEqual` (bytes), and GROUP BY / `=` / hash joins go through
    ;; the opclass's eq and hash functions (`execTuplesHashPrepare`).
    (and (interval-value? a) (interval-value? b)) (@interval-value-eq a b)
    ;; DATE and TIMESTAMP use different JVM carriers across literal, cast,
    ;; stored-column and set-operation paths. PostgreSQL resolves the
    ;; cross-type operator before execution; compare their canonical temporal
    ;; values here instead of leaking Java class identity into SQL equality.
    (and (temporal-instant a) (temporal-instant b))
    (= (temporal-instant a) (temporal-instant b))
    ;; A numeric special compares by PostgreSQL's total order, and equals
    ;; only its own kind.
    (or (numspecial? a) (numspecial? b))
    (zero? (numeric-special-cmp a b))
    ;; PostgreSQL's float and numeric comparisons treat NaN as EQUAL to
    ;; itself (float.c float8_cmp_internal, numeric.c cmp_numerics) --
    ;; unlike IEEE-754, and unlike Clojure's `==`, which answers false.
    (and (number? a) (number? b)
         (Double/isNaN (double a)) (Double/isNaN (double b)))
    true
    (and (number? a) (number? b)) (== a b)
    :else (= a b)))

(def ^:private ^:dynamic *cmp-op*
  "The SQL operator whose implementation is comparing, so the error
   raised for two incomparable values can name it. `sql-order-cmp` is
   also the ORDER BY key comparator, which has no operator to name --
   hence a default rather than a required argument."
  "<")

(defn- sql-order-cmp
  "The comparator the `<` family uses. `order-cmp` IS the comparator
   now -- records, temporal carriers, unsigned bytea and uuid, vectors,
   NaN and the numeric specials all live there -- and this adds the one
   thing only an OPERATOR needs: when two values have no ordering at
   all, PostgreSQL names the two types and says it has no such
   operator, where `compare` leaks the JVM's own
   `class java.lang.Long cannot be cast to class java.lang.String`
   under XX000.

   Keeping two comparators is what let `ORDER BY a` and `WHERE a < b`
   disagree on uuids: the unsigned arm was only in this one. The split
   is now error-reporting only."
  [a b]
  (try (order-cmp a b)
       (catch ClassCastException e
         ;; An UNBOUND PARAMETER is a different failure -- a derived
         ;; table can reach here before Bind -- and must not be
         ;; reported as a missing operator.
         (when (or (unbound-param? a) (unbound-param? b))
           (throw e))
         (throw (errors/pg-error
                 :undefined-function
                 {:message (str "operator does not exist: "
                                (runtime-type-name a) " " *cmp-op* " "
                                (runtime-type-name b))
                  :hint (str "No operator matches the given name and "
                             "argument types. You might need to add "
                             "explicit type casts.")})))))

(defn- nan-cmp-op
  "PostgreSQL orders NaN ABOVE every non-NaN for float and numeric
   comparison (float.c float8_cmp_internal), so `'NaN' > 'Infinity'` is
   TRUE. IEEE-754 -- and so Clojure's `<` `>` `<=` `>=` -- answers false
   for every comparison involving NaN, which made all four wrong the
   moment a NaN could exist."
  [pred op]
  (fn [a b]
    (cond
      ;; NOT null-safe: these are PREDICATES, and `null-safe` yields the
      ;; :__null__ sentinel, which is TRUTHY in a datalog predicate
      ;; position -- so a NULL operand let the row through instead of
      ;; filtering it. SQL says UNKNOWN, and WHERE treats UNKNOWN as
      ;; FALSE (PostgreSQL collapses it at the qual boundary, EEOP_QUAL).
      ;; sql-eq? already answers false the same way, via `=`.
      (or (nil? a) (= :__null__ a) (nil? b) (= :__null__ b)) false
      :else (binding [*cmp-op* op] (pred (sql-order-cmp a b) 0)))))

(def sql-lt? (nan-cmp-op < "<"))
(def sql-gt? (nan-cmp-op > ">"))
(def sql-le? (nan-cmp-op <= "<="))
(def sql-ge? (nan-cmp-op >= ">="))

(defn sql-ne?
  "SQL `<>`. The complement of `sql-eq?` on non-NULL operands.

   NOT simply `(not (sql-eq? a b))`: `sql-eq?` answers false for a NULL
   operand (correct in predicate position, where UNKNOWN collapses to
   FALSE), and negating that turns UNKNOWN into TRUE. `a <> 109` then
   kept the rows where a IS NULL, which PostgreSQL excludes. The other
   ordering comparisons reject NULL explicitly for the same reason -- see
   `nan-cmp-op`."
  [a b]
  (if (or (nil? a) (= :__null__ a) (nil? b) (= :__null__ b))
    false
    (not (sql-eq? a b))))

(def ^:private may-ops
  {:eq sql-eq? :ne sql-ne? :lt sql-lt? :gt sql-gt? :le sql-le? :ge sql-ge?})

(defn sql-may?
  "\"`a op b` is TRUE **or UNKNOWN**\" -- the complement of \"is FALSE\".

   Used to translate `NOT (x AND y)` with a SINGLE datalog negation:
   a conjunction is FALSE exactly when it is not (true-or-unknown), so
   `NOT (x AND y)` becomes `(not (and (sql-may? …x) (sql-may? …y)))`
   instead of a disjunction of two separate negations. Measured ~2x
   cheaper on a 20k-row scan, and it keeps the plan shape that the
   pre-3VL translation had.

   `op` is a keyword rather than the predicate itself because a datalog
   clause can only name a var or a literal, not a function value."
  [op a b]
  (or (sql-null? a) (sql-null? b) (boolean ((may-ops op) a b))))

(defn- three-valued
  "Lift a 2-valued comparison to SQL's three-valued VALUE semantics.

   The predicate-position comparisons (`sql-eq?`, `sql-lt?`, …) answer
   FALSE for a NULL operand, which is right in a WHERE clause -- that is
   where PostgreSQL collapses UNKNOWN to \"reject\" (execExprInterp.c,
   EEOP_QUAL). But in VALUE position the same comparison must yield NULL:

     SELECT a = 10 FROM t   -- a IS NULL  ->  NULL, not false

   These are deliberately SEPARATE symbols rather than a change to the
   existing ones. The `:__null__` sentinel is TRUTHY in a datalog
   predicate position, so making the WHERE comparisons return it would
   let NULL rows through -- a bug this codebase has already shipped once."
  [pred]
  (fn [a b]
    (if (or (sql-null? a) (sql-null? b)) :__null__ (boolean (pred a b)))))

(def sql-eq3? (three-valued sql-eq?))
(def sql-ne3? (three-valued sql-ne?))
(def sql-lt3? (three-valued sql-lt?))
(def sql-gt3? (three-valued sql-gt?))
(def sql-le3? (three-valued sql-le?))
(def sql-ge3? (three-valued sql-ge?))

(defn sql-and3
  "Kleene AND. FALSE dominates: `false AND NULL` is FALSE, because the
   conjunction is false whatever the unknown operand turns out to be.
   Only when nothing is FALSE and something is UNKNOWN is the result
   UNKNOWN."
  [a b]
  (cond
    (or (false? a) (false? b))     false
    (or (sql-null? a) (sql-null? b)) :__null__
    :else                          (and (boolean a) (boolean b))))

(defn sql-or3
  "Kleene OR. TRUE dominates: `true OR NULL` is TRUE."
  [a b]
  (cond
    (or (true? a) (true? b))       true
    (or (sql-null? a) (sql-null? b)) :__null__
    :else                          (or (boolean a) (boolean b))))

(defn sql-not3
  "Kleene NOT. `NOT NULL` is NULL -- negation cannot resolve an unknown."
  [a]
  (if (sql-null? a) :__null__ (not a)))

(defn sql-distinct?
  "`a IS DISTINCT FROM b`. Never UNKNOWN -- that is the whole point of it:
   it is the NULL-aware `<>`, where two NULLs are NOT distinct and a NULL
   IS distinct from any value."
  [a b]
  (let [an (sql-null? a) bn (sql-null? b)]
    (cond
      (and an bn) false
      (or an bn)  true
      :else       (not (sql-eq? a b)))))

(def non-strict-fns
  "Functions in `sql-fn->clj-fn` that must NOT be wrapped in `null-safe`.

   Almost every SQL function is strict -- NULL in, NULL out -- so the
   caller wraps the whole table. GREATEST and LEAST are the exceptions:
   PostgreSQL compiles them to a MinMaxExpr, which SKIPS null inputs and
   is NULL only when every input is. Wrapping them short-circuited to
   NULL before their own implementation ever ran, so `greatest(NULL, 5)`
   answered NULL instead of 5."
  #{"greatest" "least"
    ;; quote_nullable's whole purpose is to render a NULL as the text
    ;; "NULL"; wrapping it in null-safe short-circuited it to NULL.
    "quote_nullable"})

(defn- min-max-skipping-nulls
  "GREATEST / LEAST. See the note at their entries in the function table:
   PostgreSQL's MinMaxExpr ignores NULL inputs rather than propagating
   them, and answers NULL only when every input is NULL."
  [args better?]
  (let [vals (remove sql-null? args)]
    (if (empty? vals)
      :__null__
      (reduce (fn [a b] (if (better? b a) b a)) vals))))

(defn sql-between?
  "`v BETWEEN lo AND hi` in PREDICATE position: `lo <= v AND v <= hi`,
   Through the Kleene AND, so a NULL bound does NOT simply make it false:
   `1 BETWEEN 3 AND NULL` is FALSE (the first conjunct settles it), while
   `1 BETWEEN 0 AND NULL` is UNKNOWN. WHERE keeps only TRUE either way.

   A single predicate rather than a pair of clauses so that NOT BETWEEN
   can be its complement without a disjunction -- see `sql-not-between?`
   -- and through sql-le? rather than clojure.core's `<=`, which is not
   NaN-aware."
  [v lo hi]
  (true? (sql-and3 (sql-le3? lo v) (sql-le3? v hi))))

(defn sql-not-between?
  "`v NOT BETWEEN lo AND hi`, i.e. the Kleene NOT of `sql-between?`.

   Rejecting any NULL operand outright would be wrong: `1 NOT BETWEEN 3
   AND NULL` is TRUE, because `1 >= 3` is already FALSE and FALSE AND
   UNKNOWN is FALSE, whose negation is TRUE.

   Emitted as one predicate because the obvious `(or [(< v lo)]
   [(> v hi)])` is invalid datalog whenever lo and hi are different
   variables -- the two branches then bind different var sets, and
   `id NOT BETWEEN 0 AND i` raised \"Join variable not declared inside
   clauses\"."
  [v lo hi]
  (true? (sql-not3 (sql-and3 (sql-le3? lo v) (sql-le3? v hi)))))

(defn sql-not-distinct?
  "`a IS NOT DISTINCT FROM b`. A named function rather than
   `(not (sql-distinct? …))`, because datahike rejects a nested form as a
   clause argument -- it would be passed through as a literal list."
  [a b]
  (not (sql-distinct? a b)))

(defn sql-like3?
  "LIKE / regex match in VALUE position: NULL input yields NULL, not false.
   `re-find` cannot be used directly there -- it throws on the `:__null__`
   sentinel and returns nil (which drops the row) on no-match."
  [v re]
  (if (sql-null? v) :__null__ (boolean (re-find re v))))

(defn sql-in3?
  "`x IN (…)` in VALUE position, three-valued.

   FALSE for an empty RHS, including when x is NULL. Otherwise NULL if x
   is NULL, TRUE on a hit, and on a miss UNKNOWN when the list contains a
   NULL (x might have equalled it)."
  [vals v]
  (cond
    ;; ANY over an empty set is FALSE even for a NULL left operand.
    (empty? vals)                 false
    (sql-null? v)               :__null__
    (some #(sql-eq? % v) vals)  true
    (some sql-null? vals)       :__null__
    :else                       false))

(defn sql-row-eq3?
  "SQL row `=` under three-valued logic.

   FALSE dominates UNKNOWN within a row, so `(1, 2) = (2, NULL)` is
   FALSE. The result is UNKNOWN only when no field is false and at least
   one is NULL."
  [left right]
  (reduce sql-and3 true (map sql-eq3? left right)))

(defn sql-row-compare3
  "Compare two SQL rows under PostgreSQL's three-valued rules.

   Equality examines every field, so a later FALSE dominates an earlier
   UNKNOWN. Ordering is lexicographic: it stops at the first unequal pair,
   and a NULL in any pair reached before that makes the result UNKNOWN."
  [op left right]
  (when-not (= (count left) (count right))
    (throw (ex-info "unequal number of entries in row expressions"
                    {:error :syntax-error :sqlstate "42601"})))
  (case op
    := (sql-row-eq3? left right)
    :<> (sql-not3 (sql-row-eq3? left right))
    (let [strict-op (case op
                      :< sql-lt3?
                      :<= sql-lt3?
                      :> sql-gt3?
                      :>= sql-gt3?)
          equal-result (contains? #{:<= :>=} op)]
      (loop [left (seq left), right (seq right)]
        (if-not left
          equal-result
          (let [a (first left), b (first right)]
            (cond
              (or (sql-null? a) (sql-null? b)) :__null__
              (sql-eq? a b) (recur (next left) (next right))
              :else (strict-op a b))))))))

(defn sql-row-in3?
  "SQL row-valued `IN` under three-valued logic.

   TRUE from any RHS row dominates UNKNOWN. An empty RHS is FALSE even
   for a NULL-bearing left row. Width and type compatibility are checked
   by the analyzer before this runtime fold."
  [rows left]
  (reduce sql-or3 false (map #(sql-row-eq3? left %) rows)))

(defn sql-between3?
  "`x BETWEEN lo AND hi` in VALUE position: `lo <= x AND x <= hi` under
   Kleene AND, so any NULL operand makes it UNKNOWN rather than false."
  [v lo hi]
  (sql-and3 (sql-le3? lo v) (sql-le3? v hi)))

(def ^:private value-key-sets
  ;; The literal list is ONE set object, embedded in the query and handed
  ;; to every row, and a persistent set caches its hash -- so a weak map
  ;; keyed on it finds the keyed copy in O(1). Rebuilding it per call made
  ;; NOT IN, where every non-member row misses, O(rows x list).
  (java.util.Collections/synchronizedMap (java.util.WeakHashMap.)))

(defn- value-key-set [vals]
  (or (.get ^java.util.Map value-key-sets vals)
      (let [ks (into #{} (map value-key) vals)]
        (.put ^java.util.Map value-key-sets vals ks)
        ks)))

(defn sql-in?
  "SQL `IN` over a literal list. `contains?` on a set is `=`-based and so
   inherits the cross-type numeric blindness described in `sql-eq?`;
   `WHERE n IN (1.5)` missed a numeric 1.5 for the same reason
   `WHERE n = 1.5` did. Falls back to a linear scan with `sql-eq?` only
   when the O(1) hit misses, so the common same-type case stays O(1)."
  [vals v]
  (or (contains? vals v)
      ;; The set membership is `=`-based, which misses NaN, bytea, a
      ;; numeric of a different scale and an interval -- so try the
      ;; SQL-equality keys before falling back to the linear scan.
      (contains? (value-key-set vals) (value-key v))
      (boolean (some #(sql-eq? % v) vals))))

(defn- int-width-error [tname]
  (throw (errors/pg-error :numeric-value-out-of-range
                          {:message (str tname " out of range")})))

(defn- long-overflow->pg
  "Clojure's `+`/`-`/`*` raise a bare ArithmeticException \"long
   overflow\" at the int8 boundary; PostgreSQL raises 22003 \"bigint out
   of range\". A client trapping SQLSTATE 22003 never saw ours."
  [f]
  (fn [& args]
    (try (apply f args)
         (catch ArithmeticException e
           (if (= "long overflow" (.getMessage e))
             (int-width-error "bigint")
             (throw e))))))

(defn- float-inf? [x]
  (and (number? x) (Double/isInfinite (double x))))

(defn- checked-float
  "PostgreSQL's float overflow / underflow checks (float.h float8_pl,
   float8_mul, ...): a result that came out infinite from finite inputs
   is 22003 `value out of range: overflow`, and for multiply and divide
   a result that came out zero from non-zero inputs is 22003
   `value out of range: underflow`.

   IEEE-754 -- and so Java -- returns the infinity or the zero instead,
   which then propagated through the rest of the query as a value.
   PostgreSQL aborts the statement.

   The `!isinf(operand)` exemption matters: `Infinity * 2` is Infinity in
   PostgreSQL too, not an error. It is unreachable until infinities can
   be constructed, and correct in advance."
  [r a b underflow?]
  (cond
    (not (and (number? r) (Double/isInfinite (double r)) (not (float-inf? a)) (not (float-inf? b))))
    (if (and underflow?
             (number? r) (zero? (double r))
             (number? a) (not (zero? (double a)))
             (number? b) (not (zero? (double b)))
             ;; only a FLOAT result can underflow; exact types cannot
             (or (instance? Double r) (instance? Float r)))
      (throw (errors/pg-error :numeric-value-out-of-range
                              {:message "value out of range: underflow"}))
      r)
    :else
    (throw (errors/pg-error :numeric-value-out-of-range
                            {:message "value out of range: overflow"}))))

(defn- float-checked
  "Wrap a binary arithmetic op with PostgreSQL's float range checks."
  [f underflow?]
  (fn [a b] (checked-float (f a b) a b underflow?)))

(defn- ensure-numeric-range
  "Reject a finite BigDecimal whose integer part exceeds PostgreSQL
   numeric's 131072 decimal-digit limit.  Zero has no numeric weight,
   regardless of the scale carried by BigDecimal."
  ^java.math.BigDecimal [^java.math.BigDecimal v]
  (when (and (not (zero? (.signum v)))
             (> (- (.precision v) (.scale v)) numeric-max-integer-digits))
    (throw (errors/pg-error :numeric-value-out-of-range
                            {:message "value overflows numeric format"})))
  v)

(defn- numeric-mul
  "PostgreSQL numeric_mul: exact product, rounded only when the sum of
   operand scales exceeds NUMERIC_DSCALE_MAX."
  ^java.math.BigDecimal [a b]
  (let [product (.multiply (bigdec a) (bigdec b))
        rounded (if (> (.scale product) numeric-dscale-max)
                  (.setScale product numeric-dscale-max java.math.RoundingMode/HALF_UP)
                  product)]
    (ensure-numeric-range rounded)))

(defn- generic-mul [a b]
  (cond
    (and (decimal? a) (or (decimal? b) (integer? b))) (numeric-mul a b)
    (and (decimal? b) (integer? a)) (numeric-mul a b)
    :else (* a b)))

(defn- special-aware
  "Route an operation through the special-value path when either operand
   is a numeric NaN or +-Infinity, which no BigDecimal operator accepts."
  [f g]
  (fn [a b]
    (if (or (types/numeric-special? a) (types/numeric-special? b))
      (special-arith g a b)
      (f a b))))

(def sql-+ (null-safe (special-aware (long-overflow->pg (float-checked + false)) +)))
(def sql-- (null-safe (special-aware (long-overflow->pg (float-checked - false)) -)))
(def sql-* (null-safe (special-aware (long-overflow->pg (float-checked generic-mul true)) *)))

(declare throw-division-by-zero)

;; PostgreSQL money is an int64 count of cents. Datahike carries the SQL
;; value as a scale-2 BigDecimal, so arithmetic must explicitly return to
;; cents or the carrier silently becomes unbounded numeric.
(defn- money-out-of-range []
  (throw (errors/pg-error :numeric-value-out-of-range
                          {:message "money out of range"})))

(defn- money->cents ^long [v]
  (try
    (.longValueExact (.movePointRight ^java.math.BigDecimal (bigdec v) 2))
    (catch ArithmeticException _ (money-out-of-range))))

(defn- cents->money ^java.math.BigDecimal [^long cents]
  (java.math.BigDecimal/valueOf cents 2))

(def sql-money+
  (null-safe
   (fn [a b]
     (try (cents->money (Math/addExact (money->cents a) (money->cents b)))
          (catch ArithmeticException _ (money-out-of-range))))))

(def sql-money-
  (null-safe
   (fn [a b]
     (try (cents->money (Math/subtractExact (money->cents a) (money->cents b)))
          (catch ArithmeticException _ (money-out-of-range))))))

(defn- checked-money-float-cents ^long [^double result]
  ;; FLOAT8_FITS_IN_INT64 uses an exclusive 2^63 upper bound. Long/MAX_VALUE
  ;; itself rounds to 2^63 as a double, so comparing against (double MAX)
  ;; would incorrectly accept it and Java's narrowing conversion would clamp.
  (let [two63 (Math/scalb 1.0 (int 63))]
    (if (or (Double/isNaN result) (Double/isInfinite result)
            (>= result two63) (< result (- two63)))
      (money-out-of-range)
      (long result))))

(def sql-money*
  (null-safe
   (fn [a b]
     (let [[money factor] (if (decimal? a) [a b] [b a])
           cents (money->cents money)]
       (if (integer? factor)
         (try (cents->money (Math/multiplyExact cents (long factor)))
              (catch ArithmeticException _ (money-out-of-range)))
         (cents->money
          (checked-money-float-cents
           (Math/rint (* (double cents) (double factor))))))))))

(def sql-money-div
  (null-safe
   (fn [money divisor]
     (let [cents (money->cents money)]
       (cond
         (and (number? divisor) (zero? divisor)) (throw-division-by-zero)
         (integer? divisor) (cents->money (quot cents (long divisor)))
         :else (cents->money
                (checked-money-float-cents
                 (Math/rint (/ (double cents) (double divisor))))))))))

(def sql-money-div-money
  (null-safe
   (fn [a b]
     (let [divisor (money->cents b)]
       (when (zero? divisor) (throw-division-by-zero))
       (/ (double (money->cents a)) (double divisor))))))

;; ---------------------------------------------------------------------------
;; date arithmetic
;;
;; `date + integer`, `date - integer` and `date - date` are their own
;; operators in PostgreSQL (date_pli / date_mii / date_mi), not the
;; numeric ones. Routing them through sql-+ / sql-- threw a raw
;; ClassCastException ("java.util.Date cannot be cast to
;; java.lang.Number"), so `d + 1` was an error rather than a date.
;;
;; Which operand is a date is decided by the TRANSLATOR from the
;; declared column type, not here: Datahike stores a `date` and a
;; `timestamp` column alike as java.util.Date, so a runtime type test
;; cannot tell them apart, and PostgreSQL gives the two different
;; answers (`timestamp - timestamp` is an interval, `date - date` is a
;; count of days). Only expressions the translator has already typed as
;; date reach these.

(defn- ->local-date
  "Narrow a date-typed value to a LocalDate. A `date` COLUMN arrives as
   a java.util.Date at UTC midnight; a `::date` CAST already produces a
   LocalDate."
  ^java.time.LocalDate [v]
  (cond
    (instance? java.time.LocalDate v) v
    (instance? java.time.LocalDateTime v) (.toLocalDate ^java.time.LocalDateTime v)
    (instance? java.util.Date v) (-> ^java.util.Date v .toInstant
                                     (.atZone java.time.ZoneOffset/UTC)
                                     .toLocalDate)
    (instance? java.time.Instant v) (-> ^java.time.Instant v
                                        (.atZone java.time.ZoneOffset/UTC)
                                        .toLocalDate)
    (string? v) (java.time.LocalDate/parse ^String v)
    :else (throw (errors/pg-error :invalid-text-representation
                                  {:type "date" :value (str v)}))))

;; Returning a LocalDate rather than a java.util.Date is deliberate: the
;; wire renderer emits a LocalDate as `2020-01-02` on its own, without
;; needing the declared OID to tell it this column is a date.
(def sql-date+
  (null-safe
   (fn date-plus [a b]
     (cond
       ;; `infinity` absorbs the arithmetic: there is no day after it.
       ;; `->local-date` read the sentinel's instant instead, so
       ;; `'infinity'::date + 1` answered `292278994-08-18`.
       (types/infinite-datetime a) a
       (types/infinite-datetime b) b
       (number? b) (.plusDays (->local-date a) (long b))
       (number? a) (.plusDays (->local-date b) (long a))
       :else (throw (errors/pg-error :undefined-function
                                     {:name "date + date"}))))))

(def sql-date-
  (null-safe
   (fn date-minus [a b]
     (let [ia (types/infinite-datetime a)
           ib (types/infinite-datetime b)]
       (cond
         ;; `date - date` where both are the SAME infinity is 22008, as
         ;; for timestamps; otherwise infinity absorbs.
         (and ia ib (= ia ib))
         (throw (errors/pg-error :datetime-field-overflow
                                 {:message "interval out of range"}))
         ia a
         ib (if (= :neg ib) types/pos-infinity types/neg-infinity)
         (number? b) (.plusDays (->local-date a) (- (long b)))
         ;; date - date is a plain integer count of days, not an interval.
         :else
         (- (.toEpochDay (->local-date a)) (.toEpochDay (->local-date b))))))))

(defn- ->instant
  ^java.time.Instant [v]
  (cond
    (instance? java.time.Instant v) v
    (instance? java.util.Date v) (.toInstant ^java.util.Date v)
    (instance? java.time.LocalDateTime v)
    (.toInstant ^java.time.LocalDateTime v java.time.ZoneOffset/UTC)
    (instance? java.time.OffsetDateTime v) (.toInstant ^java.time.OffsetDateTime v)
    (instance? java.time.ZonedDateTime v) (.toInstant ^java.time.ZonedDateTime v)
    :else (throw (errors/pg-error
                  :feature-not-supported
                  {:feature "timestamp arithmetic outside the supported Java time range"}))))

(def ^:private interval-of
  (delay @(requiring-resolve 'datahike.pg.interval.core/interval)))

(def ^:private interval-justify-hours*
  (delay @(requiring-resolve 'datahike.pg.interval.core/justify-hours)))

(defn- micros-between->interval
  "`timestamp_mi` / `time_mi_time`: the microsecond difference as an
   interval, then `justify_hours` -- which is what the C does as its
   last step (timestamp.c:2861) and is the whole reason
   `'2001-01-02' - '2001-01-01'` prints as `1 day` rather than
   `24:00:00`.

   This replaces `duration->pg-interval`, which produced interval TEXT.
   That was the only interval PRODUCER in the codebase, and once an
   interval LITERAL became a carrier the two no longer compared:
   `(ts2 - ts1) < interval '1 minute'` failed with
   `operator does not exist: text < text`. It was also wrong on its own
   terms -- it always printed the clock part, so
   `'2001-01-02'::ts - '2001-01-01'::ts` was `1 day 00:00:00` where
   PostgreSQL gives `1 day`."
  [^long micros]
  (@interval-justify-hours* (@interval-of 0 0 micros)))

(def sql-timestamp-
  (null-safe
   (fn timestamp-minus [a b]
     ;; `infinity - anything` is `infinity`, and PostgreSQL raises
     ;; 22008 only for `infinity - infinity` of the SAME sign. Reading
     ;; the sentinel's instant gave `213503982334 days 14:25:51.615` --
     ;; the span to Long/MAX_VALUE, a plausible interval and a wrong
     ;; one.
     ;;
     ;; The infinite results are the SENTINELS, not the strings
     ;; "infinity"/"-infinity" this returned before intervals had a
     ;; carrier. `->pg-text` renders either the same way, but only the
     ;; sentinel composes with interval comparison -- and
     ;; `interval_in('infinity')` already returns it, so the two
     ;; producers now agree on what an infinite interval IS.
     (let [ia (types/infinite-datetime a)
           ib (types/infinite-datetime b)]
       (cond
         (and ia ib (= ia ib))
         (throw (errors/pg-error
                 :datetime-field-overflow
                 {:message "interval out of range"}))
         ia (if (= :neg ia) types/neg-infinity types/pos-infinity)
         ib (if (= :neg ib) types/pos-infinity types/neg-infinity)
         :else
         (let [d (java.time.Duration/between (->instant b) (->instant a))]
           (micros-between->interval
            (+ (*' (.getSeconds d) 1000000) (quot (.getNano d) 1000)))))))))

(defn- ->local-time
  ^java.time.LocalTime [v]
  (cond
    (instance? java.time.LocalTime v) v
    (string? v) (java.time.LocalTime/parse ^String v)
    :else (throw (errors/pg-error :invalid-text-representation
                                  {:type "time" :value (str v)}))))

(def sql-time-
  (null-safe
   (fn time-minus [a b]
     (let [d (java.time.Duration/between (->local-time b) (->local-time a))]
       (micros-between->interval
        (+ (*' (.getSeconds d) 1000000) (quot (.getNano d) 1000)))))))

(def ^:private interval-coerce
  "An argument to a justify_* function as a carrier. A STORED interval
   arrives as its canonical text, because a `deftype` has no datahike
   value type yet -- so it is re-parsed here. That is the cost the
   consolidation plan's Phase 2 step 6 removes; until then it is one
   `interval_in` per call rather than a wrong answer."
  (delay
    (let [in @(requiring-resolve 'datahike.pg.interval.core/interval-in)
          iv? @(requiring-resolve 'datahike.pg.interval.core/interval?)]
      (fn [v] (cond (iv? v) v
                    ;; `INTERVAL_NOT_FINITE` short-circuits every
                    ;; justify_* in the C, so an infinity passes
                    ;; through unchanged rather than being re-parsed.
                    (types/infinite-datetime v) v
                    (string? v) (in v)
                    :else (throw (errors/pg-error
                                  :invalid-datetime-format
                                  {:type "interval" :value (str v)})))))))

(def ^:private iv-arith
  "The interval arithmetic namespace, by `requiring-resolve` for the
   same reason as the rest of the interval delegation here: it sits
   above this namespace."
  (delay (let [r (fn [sym] @(requiring-resolve sym))]
           {:add (r 'datahike.pg.interval.arith/add)
            :subtract (r 'datahike.pg.interval.arith/subtract)
            :negate (r 'datahike.pg.interval.arith/negate)
            :multiply (r 'datahike.pg.interval.arith/multiply)
            :divide (r 'datahike.pg.interval.arith/divide)
            :timestamp-plus (r 'datahike.pg.interval.arith/timestamp-plus)
            :timestamp-minus (r 'datahike.pg.interval.arith/timestamp-minus)
            :time-plus (r 'datahike.pg.interval.arith/time-plus)
            :time-minus (r 'datahike.pg.interval.arith/time-minus)})))

(def ^:private ts-conv
  "How `timestamp-plus` takes a timestamp apart and puts it back.

   The carrier varies by call site -- `java.util.Date`,
   `LocalDateTime`, `OffsetDateTime` -- so the conversion is injected
   rather than assumed, and the OUTPUT carrier matches the input's.
   A `java.util.Date` in, a `java.util.Date` out: changing the carrier
   mid-expression is how a `+00` or a microsecond goes missing."
  (delay
    {:ts->fields
     (fn [ts]
       (let [ldt (cond
                   (instance? java.time.LocalDateTime ts) ts
                   (instance? java.time.OffsetDateTime ts)
                   (.toLocalDateTime ^java.time.OffsetDateTime ts)
                   (instance? java.time.LocalDate ts)
                   (.atStartOfDay ^java.time.LocalDate ts)
                   :else (java.time.LocalDateTime/ofInstant
                          (->instant ts) java.time.ZoneOffset/UTC))]
         {:year (.getYear ^java.time.LocalDateTime ldt)
          :mon (.getMonthValue ^java.time.LocalDateTime ldt)
          :mday (.getDayOfMonth ^java.time.LocalDateTime ldt)
          :usec-of-day (quot (.toNanoOfDay (.toLocalTime ^java.time.LocalDateTime ldt))
                             1000)}))}))

(defn- rebuild-timestamp
  "Fields plus the interval's microseconds back to `proto`'s carrier."
  [proto {:keys [year mon mday usec-of-day]} ^long extra-micros]
  (let [total (+ (long usec-of-day) extra-micros)
        days (long (Math/floorDiv total 86400000000))
        rem (long (Math/floorMod total 86400000000))
        ldt (-> (java.time.LocalDate/of (int year) (int mon) (int mday))
                (.plusDays days)
                (.atStartOfDay)
                (.plusNanos (* rem 1000)))]
    (cond
      ;; `date + interval` is a TIMESTAMP in PostgreSQL (pg_operator's
      ;; date_pl_interval), so a date comes back as a wall clock -- the
      ;; one carrier that is not kept. As a LocalDate it rendered as
      ;; `2026-01-02` where PostgreSQL prints `2026-01-02 00:00:00`.
      (instance? java.time.LocalDate proto) ldt
      (instance? java.time.LocalDateTime proto) ldt
      (instance? java.time.OffsetDateTime proto)
      (.atOffset ldt java.time.ZoneOffset/UTC)
      :else (java.util.Date/from (.toInstant ldt java.time.ZoneOffset/UTC)))))

(defn- ts-interval-op
  "`op-key` names the arith function rather than holding it, so the
   delay is forced on first CALL and not while this namespace loads --
   `iv-arith` resolves through `interval.arith`, which sits above here."
  [op-key]
  (null-safe
   (fn [a b]
     (let [f (get @iv-arith op-key)
           ;; `interval + timestamp` commutes, so either operand may be
           ;; the interval.
           [ts iv] (if (interval-value? a) [b a] [a b])
           conv {:ts->fields (:ts->fields @ts-conv)
                 :fields->ts (fn [tm m] (rebuild-timestamp ts tm m))}]
       (if (types/infinite-datetime iv)
         (f ts iv conv)
         (f ts (@interval-coerce iv) conv))))))

(defn- tz-interval-op
  "`timestamptz_pl_interval` / `_mi_`: the interval's months and days
   are taken on the wall clock IN `zone` -- the session TimeZone -- and
   its microseconds as elapsed time. So across a DST change `+ '1 day'`
   keeps the clock (12:00 -05 + 1 day = 12:00 -04) where `+ '24 hours'`
   keeps the duration (13:00 -04). Taking both in UTC answered 13:00 for
   the first.

   A shift of microseconds only never visits the wall clock: an instant
   in the repeated hour of a DST overlap would not survive the round
   trip."
  [op-key]
  (null-safe
   (fn [^java.time.ZoneId zone a b]
     (let [f (get @iv-arith op-key)
           [ts iv] (if (interval-value? a) [b a] [a b])
           ^java.time.Instant inst (if (instance? java.time.OffsetDateTime ts)
                                     (.toInstant ^java.time.OffsetDateTime ts)
                                     (->instant ts))
           wall (java.time.LocalDateTime/ofInstant inst zone)
           fields-of (fn [^java.time.LocalDateTime ldt]
                       {:year (.getYear ldt) :mon (.getMonthValue ldt)
                        :mday (.getDayOfMonth ldt)
                        :usec-of-day (quot (.toNanoOfDay (.toLocalTime ldt)) 1000)})
           orig (fields-of wall)
           conv {:ts->fields (fn [_] orig)
                 :fields->ts
                 (fn [{:keys [year mon mday usec-of-day] :as tm} ^long micros]
                   (let [^java.time.Instant base
                         (if (= tm orig)
                           inst
                           ;; A wall clock the zone skips (spring forward)
                           ;; moves forward by the gap; one it repeats
                           ;; (fall back) takes the LATER offset -- both
                           ;; as PostgreSQL's DetermineTimeZoneOffset.
                           (.toInstant
                            (.withLaterOffsetAtOverlap
                             (java.time.ZonedDateTime/of
                              (.plusNanos (.atStartOfDay (java.time.LocalDate/of
                                                          (int year) (int mon) (int mday)))
                                          (* 1000 (long usec-of-day)))
                              zone))))
                         out (.plusNanos base (* 1000 micros))]
                     (if (instance? java.time.OffsetDateTime ts)
                       (.atOffset out java.time.ZoneOffset/UTC)
                       (java.util.Date/from out))))}]
       (if (types/infinite-datetime ts)
         ts
         (if (types/infinite-datetime iv)
           (f ts iv conv)
           (f ts (@interval-coerce iv) conv)))))))

(def sql-timestamptz+interval (tz-interval-op :timestamp-plus))
(def sql-timestamptz-interval (tz-interval-op :timestamp-minus))

(def sql-timestamp+interval (ts-interval-op :timestamp-plus))
(def sql-timestamp-interval (ts-interval-op :timestamp-minus))
(def sql-interval+timestamp sql-timestamp+interval)

(def sql-interval-neg
  "`interval_um`. Unary negation, which is NOT `* -1`: multiplication
   cascades fractional months into days and fractional days into
   seconds, so `'1 mon' * -1` and `-'1 mon'` would agree only by
   accident."
  (null-safe (fn [a] ((:negate @iv-arith) (@interval-coerce a)))))

(def sql-interval+
  (null-safe (fn [a b] ((:add @iv-arith) (@interval-coerce a) (@interval-coerce b)))))
(def sql-interval-
  (null-safe (fn [a b] ((:subtract @iv-arith) (@interval-coerce a) (@interval-coerce b)))))
(def sql-interval*
  (null-safe (fn [a b] ((:multiply @iv-arith) (@interval-coerce a) (double b)))))
(def sql-number*interval
  (null-safe (fn [a b] ((:multiply @iv-arith) (@interval-coerce b) (double a)))))
(def sql-interval-div
  (null-safe (fn [a b] ((:divide @iv-arith) (@interval-coerce a) (double b)))))

(defn- average-intervals [values]
  (let [{:keys [add divide]} @iv-arith
        [n total infinity]
        (reduce (fn [[n total infinity] v]
                  (if (types/infinite-datetime v)
                    [n total (if infinity (add infinity v) v)]
                    [(inc n)
                     (try (if total (add total v) v)
                          (catch ArithmeticException _
                            (throw (errors/pg-error :datetime-field-overflow
                                                    {:message "interval out of range"}))))
                     infinity]))
                [0 nil nil]
                values)]
    (cond
      infinity infinity
      total (divide total (double n))
      :else :__null__)))

(defn avg-interval [coll]
  (average-intervals (map @interval-coerce (remove sql-null? coll))))

(defn avg-interval-distinct [coll]
  (average-intervals (distinct-input (map @interval-coerce (remove sql-null? coll)))))

(def sql-time+interval
  (null-safe
   (fn [a b]
     (let [t (->local-time a)]
       (java.time.LocalTime/ofNanoOfDay
        (* 1000 ((:time-plus @iv-arith) (quot (.toNanoOfDay t) 1000)
                                        (@interval-coerce b))))))))
(def sql-time-interval
  (null-safe
   (fn [a b]
     (let [t (->local-time a)]
       (java.time.LocalTime/ofNanoOfDay
        (* 1000 ((:time-minus @iv-arith) (quot (.toNanoOfDay t) 1000)
                                         (@interval-coerce b))))))))

(def sql-unsupported-temporal-arithmetic
  (null-safe
   (fn [& _]
     (throw (errors/pg-error
             :undefined-function
             {:function "operator for the supplied temporal argument types"})))))

(defn- throw-division-by-zero []
  (throw (errors/pg-error :division-by-zero {})))

(defn- numeric-div
  "PostgreSQL numeric division. BigDecimal's own `divide` raises
   \"Non-terminating decimal expansion\" without an explicit scale, so
   this is not optional once decimal literals are numeric -- `10.0 / 3`
   would throw. Rounds half-up, as round_var does."
  [^java.math.BigDecimal a ^java.math.BigDecimal b]
  (.divide a b (int (div-result-scale a b)) java.math.RoundingMode/HALF_UP))

(defn- checked-int-arith
  "Apply `f` at PostgreSQL's declared integer width, raising 22003 when
   the result does not fit.

   int2 and int4 do not exist at runtime -- Datahike stores every
   integer as a Java long -- so the width has to come from the
   TRANSLATOR, which knows the declared column type. Without it
   `int4col + 1` on 2147483647 answered 2147483648: a value the column's
   own type cannot hold and a binary client cannot read.

   When the operands are NOT both integral the declared width no longer
   governs -- PostgreSQL has promoted to numeric or float8 by then -- so
   this falls through to the generic operator."
  [width f generic a b]
  (if (and (integer? a) (integer? b))
    (let [[lo hi tname] (get types/integer-width-limits width)
          r (try (f (long a) (long b))
                 ;; long arithmetic itself overflowed: that is the int8
                 ;; boundary, and Clojure raises a bare "long overflow"
                 ;; where PostgreSQL raises 22003.
                 (catch ArithmeticException _ (int-width-error tname)))]
      (if (or (< r (long lo)) (> r (long hi)))
        (int-width-error tname)
        r))
    (generic a b)))

(def sql-int+
  (null-safe (fn [width a b] (checked-int-arith width #(Math/addExact ^long %1 ^long %2) + a b))))
(def sql-int-
  (null-safe (fn [width a b] (checked-int-arith width #(Math/subtractExact ^long %1 ^long %2) - a b))))
(def sql-int*
  (null-safe (fn [width a b] (checked-int-arith width #(Math/multiplyExact ^long %1 ^long %2) * a b))))

(def sql-int-neg
  "Unary minus at a declared integer width. `-(-2147483648)` is out of
   range for int4 in PostgreSQL; Java's `-` wraps back to itself."
  (null-safe
   (fn [width a]
     (if (integer? a)
       (let [[lo hi tname] (get types/integer-width-limits width)
             r (try (Math/negateExact (long a))
                    (catch ArithmeticException _ (int-width-error tname)))]
         (if (or (< r (long lo)) (> r (long hi))) (int-width-error tname) r))
       (- a)))))

(def sql-int-abs
  "abs at a declared integer width. `abs(-9223372036854775808)` returned
   ITSELF -- a negative absolute value -- because Java's abs wraps."
  (null-safe
   (fn [width a]
     (if (integer? a)
       (let [[lo hi tname] (get types/integer-width-limits width)
             r (try (Math/absExact (long a))
                    (catch ArithmeticException _ (int-width-error tname)))]
         (if (or (< r (long lo)) (> r (long hi))) (int-width-error tname) r))
       (abs a)))))

(defn- int-div
  "PostgreSQL's int2div / int4div / int8div: integer over integer is
   integer, TRUNCATED TOWARD ZERO (-7 / 2 is -3, not -4). Clojure's `/`
   instead produces an exact Ratio, so `7 / 2` answered 3.5 and
   `2147483647 / 2` answered \"1.0737418235E9\" — a Ratio rendered
   through double, which is neither the right value nor a syntax any
   client can read back.

   `quot` is the truncating one; `//` and `Math/floorDiv` round toward
   negative infinity and would disagree with PostgreSQL on every
   negative operand."
  [a b]
  (quot a b))

(defn- checked-div
  "Division that raises SQLSTATE 22012 (\"division by zero\") on a zero
   divisor. PG errors for integer, float, AND numeric division alike
   (int4div / float8div / numeric_div in postgres utils/adt), whereas
   Clojure `(/ 1.0 0.0)` silently returns ##Inf — so the zero check must
   run BEFORE dividing. NULL propagation is handled by the `null-safe`
   wrapper around this fn, so NULL / 0 stays NULL as in PG.

   The operand types pick the operator, exactly as PostgreSQL's function
   resolution does: two integers divide as integers, anything else
   divides as it did."
  ([a b]
   (cond
     ;; numeric NaN absorbs even a zero divisor; PostgreSQL returns NaN
     ;; for NaN/0 while every non-NaN numeric divided by zero errors.
     (or (and (numspecial? a) (= :nan (:kind a)))
         (and (numspecial? b) (= :nan (:kind b))))
     types/nan-numeric
     (and (number? b) (zero? b)) (throw-division-by-zero)
     (or (numspecial? a) (numspecial? b))
     (let [q (special-arith / a b)]
       ;; The only finite result in this branch is finite / infinity.
       ;; numeric_div returns a scale-zero zero for it, not the 0.0 that
       ;; BigDecimal/valueOf receives from the IEEE bridge.
       (if (numspecial? q) q (.setScale ^java.math.BigDecimal q 0)))
     (and (integer? a) (integer? b)) (int-div a b)
     ;; numeric / numeric -- and numeric / integer, which PostgreSQL
     ;; also resolves as numeric. A float on either side outranks
     ;; numeric and falls through to Clojure's `/`, which yields a
     ;; double, exactly as float8 division should.
     (and (decimal? a) (or (decimal? b) (integer? b)))
     (numeric-div a (bigdec b))
     (and (decimal? b) (integer? a)) (numeric-div (bigdec a) b)
     :else (/ a b)))
  ([a b & more]
   (when (some #(and (number? %) (zero? %)) (cons b more))
     (throw-division-by-zero))
   (reduce (fn [acc x] (if (and (integer? acc) (integer? x)) (int-div acc x) (/ acc x)))
           a (cons b more))))

(defn- checked-mod
  "Modulo that raises SQLSTATE 22012 on a zero modulus — PG's int4mod /
   float8mod / numeric_mod all raise \"division by zero\" there.

   A numeric operand makes the result numeric, at `max(s1,s2)` like
   PostgreSQL's mod_var. Clojure's `rem` does not promote the other
   operand, so `mod(1, 3.0)` answered `1` where PostgreSQL answers
   `1.0`."
  [a b]
  (cond
    (or (and (numspecial? a) (= :nan (:kind a)))
        (and (numspecial? b) (= :nan (:kind b))))
    types/nan-numeric
    (and (number? b) (zero? b)) (throw-division-by-zero)
    ;; numeric_mod does not use the host language's floating remainder.
    ;; An infinite dividend has no finite remainder, while a finite value
    ;; modulo infinity is the finite value unchanged. Clojure's `rem` on
    ;; a Double infinity throws "Infinite or NaN", aborting PostgreSQL's
    ;; complete special-value arithmetic matrix.
    (numspecial? a) types/nan-numeric
    (numspecial? b) (bigdec a)
    (and (or (decimal? a) (decimal? b)) (number? a) (number? b))
    (let [^java.math.BigDecimal x (bigdec a)
          ^java.math.BigDecimal y (bigdec b)]
      (.setScale (.remainder x y) (max (.scale x) (.scale y))
                 java.math.RoundingMode/UNNECESSARY))
    :else (rem a b)))

(def sql-div (null-safe checked-div))

(defn- f4
  "Narrow to float4 after computing. PostgreSQL's float4 operators
   compute AT float4 precision (float.h float4_pl et al), so `r + r` on
   1.1::real is 2.2 and not the 2.200000047683716 you get by widening
   both operands to double first."
  [x]
  (let [v (float x)]
    (if (and (Float/isInfinite v) (not (Double/isInfinite (double x))))
      (throw (errors/pg-error :numeric-value-out-of-range
                              {:message "value out of range: overflow"}))
      v)))

(def sql-f4+ (null-safe (fn [a b] (f4 (+ (float a) (float b))))))
(def sql-f4- (null-safe (fn [a b] (f4 (- (float a) (float b))))))
(def sql-f4* (null-safe (fn [a b] (f4 (* (float a) (float b))))))
(def sql-f4div
  (null-safe (fn [a b]
               (when (and (number? b) (zero? b)) (throw-division-by-zero))
               (f4 (/ (float a) (float b))))))

(def sql-int-div
  "Integer division at a declared width. Only one case can overflow --
   `INT_MIN / -1`, whose quotient is one past the maximum -- and Java
   wraps it back to INT_MIN rather than raising."
  (null-safe
   (fn [width a b]
     (when (and (number? b) (zero? b)) (throw-division-by-zero))
     (if (and (integer? a) (integer? b))
       (let [[lo hi tname] (get types/integer-width-limits width)
             ;; divideExact, not quot: the ONE overflow case is
             ;; INT_MIN / -1, whose quotient is one past the maximum,
             ;; and Java's quot wraps it back to INT_MIN. At int8 the
             ;; range check below cannot catch that -- INT_MIN is inside
             ;; the int8 range.
             r (try (Math/divideExact (long a) (long b))
                    (catch ArithmeticException _ (int-width-error tname)))]
         (if (or (< r (long lo)) (> r (long hi))) (int-width-error tname) r))
       (checked-div a b)))))

(def sql-mod (null-safe checked-mod))

;; ---------------------------------------------------------------------------
;; Math function implementations — PostgreSQL semantics, not IEEE-754
;;
;; The temptation is to map a SQL math function straight onto its
;; `java.lang.Math` namesake. That is wrong in three separate ways, and
;; every one of them used to be live here:
;;
;;   1. DOMAIN ERRORS. Java returns NaN/Infinity where PG raises. PG's
;;      float.c and numeric.c check the argument first:
;;        sqrt(-x)            → 2201F cannot take square root of a negative number
;;        ln(0) / log(0)      → 2201E cannot take logarithm of zero
;;        ln(-x)              → 2201E cannot take logarithm of a negative number
;;        power(0, -x)        → 2201F zero raised to a negative power is undefined
;;        power(-x, 0.5)      → 2201F a negative number raised to a
;;                                    non-integer power yields a complex result
;;        asin/acos(|x| > 1)  → 22003 input is out of range
;;        exp / power overflow→ 22003 value out of range: overflow
;;      Returning NaN instead was issue #22.
;;
;;   2. DIFFERENT FUNCTIONS UNDER THE SAME NAME. SQL `log(x)` is base-10;
;;      `Math/log` is natural log. That mapping silently returned
;;      4.605… for `log(100)` where PG returns 2 — a wrong answer, not
;;      an error. Natural log is `ln`.
;;
;;   3. DIFFERENT ROUNDING. `Math/round` breaks ties toward positive
;;      infinity (round(-2.5) = -2); PG rounds half away from zero
;;      (round(-2.5) = -3).
;;
;; NaN inputs are exempt from the domain checks: PG propagates NaN
;; through sqrt/ln/asin/power without raising (verified against 17.10).
;; Every check below therefore tests the input, and lets NaN through.

(defn- nan?* [x]
  (and (number? x) (Double/isNaN (double x))))

(defn- throw-power-domain [detail]
  (throw (errors/pg-error :invalid-argument-for-power-function {:message detail})))

(defn- throw-log-domain [detail]
  (throw (errors/pg-error :invalid-argument-for-logarithm {:message detail})))

(defn- throw-out-of-range [detail]
  (throw (errors/pg-error :numeric-value-out-of-range {:message detail})))

(defn- finite-range
  "PG's float.c overflow/underflow guard idiom, applied verbatim:

     if (isinf(result) && !isinf(arg1)) float_overflow_error();
     if (result == 0.0 && isfinite(arg1) && arg1 != 0.0)
       float_underflow_error();

   An infinite *input* may legitimately produce either an infinite or a
   zero result, and a zero input a zero result — only the finite→infinite
   and finite-nonzero→zero transitions are errors. The UNDERFLOW half is the one
   that gets forgotten: `exp(-1000.0::float8)` is an error in PG."
  ^double [^double result ^double input]
  (cond
    (and (Double/isInfinite result) (not (Double/isInfinite input)))
    (throw-out-of-range "value out of range: overflow")
    (and (zero? result) (not (Double/isInfinite input)) (not (zero? input)))
    (throw-out-of-range "value out of range: underflow")
    :else result))

(defn- finite-input
  "sin/cos/tan/cot reject an infinite argument with 22003 'input is out
   of range' (float.c:1895) instead of returning NaN as Java does. NaN
   passes through — only Infinity is rejected."
  ^double [x]
  (let [d (double x)]
    (if (Double/isInfinite d)
      (throw-out-of-range "input is out of range")
      d)))

(defn- sql-sqrt [x]
  (let [d (double x)]
    (cond
      (Double/isNaN d) d
      (neg? d) (throw-power-domain "cannot take square root of a negative number")
      :else (Math/sqrt d))))

(defn- sql-ln [x]
  (let [d (double x)]
    (cond
      (Double/isNaN d) d
      (zero? d) (throw-log-domain "cannot take logarithm of zero")
      (neg? d)  (throw-log-domain "cannot take logarithm of a negative number")
      :else (Math/log d))))

(defn- sql-log10 [x]
  (let [d (double x)]
    (cond
      (Double/isNaN d) d
      (zero? d) (throw-log-domain "cannot take logarithm of zero")
      (neg? d)  (throw-log-domain "cannot take logarithm of a negative number")
      :else (Math/log10 d))))

(defn- sql-log
  "SQL LOG. One argument → base 10 (NOT natural log — that is `ln`).
   Two arguments → LOG(base, x) = ln(x) / ln(base).

   `log(1, x)` divides by ln(1) = 0, which PG reports as 22012 division
   by zero (numeric.c reaches div_var_fast with a zero divisor) rather
   than as a logarithm-domain error — so route it through checked-div."
  ([x] (sql-log10 x))
  ([base x]
   (let [lb (sql-ln base)
         lx (sql-ln x)]
     (if (or (nan?* lb) (nan?* lx))
       Double/NaN
       (checked-div lx lb)))))

(defn- sql-exp [x]
  (let [d (double x)]
    (if (Double/isNaN d) d (finite-range (Math/exp d) d))))

(defn sql-power
  "PG's `dpow` — the implementation behind both `power(a,b)`/`pow(a,b)`
   and the `^` OPERATOR (which is exponentiation in PG, not xor; PG
   spells xor `#`). Public because the translator emits it for `^`.

   Carries PG's domain errors rather than IEEE results: 0 to a negative
   power and a negative base to a fractional power are 2201F, and an
   overflow to infinity from finite inputs is 22003."
  [base exponent]
  (let [b (double base)
        e (double exponent)]
    (cond
      (or (Double/isNaN b) (Double/isNaN e)) Double/NaN
      (and (zero? b) (neg? e))
      (throw-power-domain "zero raised to a negative power is undefined")
      (and (neg? b) (not (Double/isInfinite e)) (not= e (Math/rint e)))
      (throw-power-domain
       "a negative number raised to a non-integer power yields a complex result")
      :else
      (let [r (Math/pow b e)]
        (if (and (Double/isInfinite r)
                 (not (Double/isInfinite b))
                 (not (Double/isInfinite e)))
          (throw-out-of-range "value out of range: overflow")
          r)))))

(defn- unit-domain
  "asin/acos are defined on [-1, 1]; outside it PG raises 22003 'input
   is out of range' (float.c dasin/dacos) rather than returning NaN."
  ^double [x]
  (let [d (double x)]
    (cond
      (Double/isNaN d) d
      (> (Math/abs d) 1.0) (throw-out-of-range "input is out of range")
      :else d)))

(defn- sql-asin [x] (let [d (unit-domain x)] (if (Double/isNaN d) d (Math/asin d))))
(defn- sql-acos [x] (let [d (unit-domain x)] (if (Double/isNaN d) d (Math/acos d))))

(defn- sql-acosh
  "acosh is defined on [1, ∞). NaN passes the `< 1.0` guard (every
   NaN comparison is false) and comes back NaN, as in PG."
  [x]
  (let [d (double x)]
    (if (< d 1.0)
      (throw-out-of-range "input is out of range")
      (Math/log (+ d (Math/sqrt (- (* d d) 1.0)))))))

(defn- sql-atanh
  "atanh is defined on [-1, 1]; atanh(±1) is ±Infinity and NOT an error
   in PG, but an infinite argument is (float.c:2724)."
  [x]
  (let [d (double x)]
    (if (or (< d -1.0) (> d 1.0))
      (throw-out-of-range "input is out of range")
      (* 0.5 (Math/log (/ (+ 1.0 d) (- 1.0 d)))))))

(defn- sql-asinh [x]
  ;; PG's dasinh has no guards at all — mirror that exactly.
  (let [d (double x)]
    (Math/log (+ d (Math/sqrt (+ (* d d) 1.0))))))

(defn- sql-cbrt [x] (Math/cbrt (double x)))

(defn- sql-sign
  "float8 sign(NaN) is 0 in PG — dsign has no NaN guard, so both
   `arg1 > 0` and `arg1 < 0` are false and the result stays 0
   (float.c:1410). Java's Math/signum returns NaN instead. (The
   *numeric* sign(NaN) is NaN, but we have one representation.)"
  [x]
  (let [d (double x)]
    (cond (Double/isNaN d) 0.0
          (pos? d) 1.0
          (neg? d) -1.0
          :else 0.0)))

(defn- sql-floor [x]
  (if (decimal? x)
    (.setScale ^java.math.BigDecimal x 0 java.math.RoundingMode/FLOOR)
    (Math/floor (double x))))

(defn- sql-ceil [x]
  (if (decimal? x)
    (.setScale ^java.math.BigDecimal x 0 java.math.RoundingMode/CEILING)
    (Math/ceil (double x))))

(defn- sql-round
  "SQL ROUND — half away from zero, i.e. PG's NUMERIC rounding
   (numeric.c:11657 round_var). `Math/round` breaks ties toward
   positive infinity and returns a long, so round(-2.5) would be -2
   instead of -3.  Preserve BigDecimal for numeric inputs: PostgreSQL's
   result is still numeric and can be far wider than int8.

   Untyped decimal literals can still arrive as Double through older
   expression paths. Treat those as numeric here (HALF_UP) until overload
   resolution carries the declared float8 type into function dispatch.

   Two-arg ROUND(x, n) rounds to n decimal places; PG defines it for
   numeric only and returns numeric, so compute in BigDecimal rather
   than reintroducing binary-float error."
  ([x]
   (cond
     (integer? x) x
     (decimal? x) (let [rounded (.setScale ^java.math.BigDecimal x 0
                                           java.math.RoundingMode/HALF_UP)]
                    (ensure-numeric-range rounded))
     :else (-> (bigdec x)
               (.setScale 0 java.math.RoundingMode/HALF_UP)
               (.longValueExact))))
  ([x n]
   (let [scale (int (min numeric-dscale-max (max -131073 (long n))))
         rounded (.setScale (bigdec x) scale java.math.RoundingMode/HALF_UP)]
     (ensure-numeric-range rounded)
     ;; PostgreSQL does not expose a negative display scale here.
     (if (neg? scale) (.setScale rounded 0) rounded))))

(def ^:private canonical-mac-re
  "A MAC address in the only form one can be STORED in: canonical
   colon-separated lower-case hex, six groups or eight. Used to tell a
   `trunc(macaddr)` from a numeric `trunc` by value, because a numeric
   string can never contain a colon -- a looser test would catch a
   12-digit decimal, which is also valid hex."
  #"(?i)^([0-9a-f]{2}:){5}[0-9a-f]{2}$|^([0-9a-f]{2}:){7}[0-9a-f]{2}$")

(defn- sql-trunc
  "SQL TRUNC — round toward zero. TRUNC(x, n) truncates to n decimals.

   `trunc(macaddr)` and `trunc(macaddr8)` are a different function
   sharing the name: they zero everything after the 24-bit OUI.
   PostgreSQL tells them apart by type and we have only the value, so
   the discriminator is the canonical form."
  ([x]
   (cond
     (and (string? x) (re-matches canonical-mac-re x)) (mac/mac-trunc x)
     (integer? x) x
     (decimal? x) (.setScale ^java.math.BigDecimal x 0 java.math.RoundingMode/DOWN)
     :else (-> (bigdec x) (.setScale 0 java.math.RoundingMode/DOWN) (.longValueExact))))
  ([x n]
   (let [scale (int (min numeric-dscale-max (max -131072 (long n))))
         truncated (.setScale (bigdec x) scale java.math.RoundingMode/DOWN)]
     (if (neg? scale) (.setScale truncated 0) truncated))))

(defn- aligned-numeric-integers [a b]
  (let [^java.math.BigDecimal x (bigdec a)
        ^java.math.BigDecimal y (bigdec b)
        scale (max (.scale x) (.scale y))]
    [(.unscaledValue (.setScale x scale))
     (.unscaledValue (.setScale y scale))
     scale]))

(defn- sql-gcd [a b]
  (cond
    (or (numspecial? a) (numspecial? b)) types/nan-numeric
    (or (decimal? a) (decimal? b))
    (let [[^java.math.BigInteger x ^java.math.BigInteger y scale]
          (aligned-numeric-integers a b)]
      (java.math.BigDecimal. (.gcd x y) (int scale)))
    :else (.gcd (biginteger a) (biginteger b))))

(defn- sql-lcm
  "SQL LCM. lcm(0, x) = 0 (PG defines it so, no error)."
  [a b]
  (cond
    (or (numspecial? a) (numspecial? b)) types/nan-numeric
    (or (decimal? a) (decimal? b))
    (let [[^java.math.BigInteger x ^java.math.BigInteger y scale]
          (aligned-numeric-integers a b)
          value (if (or (zero? (.signum x)) (zero? (.signum y)))
                  java.math.BigInteger/ZERO
                  (.abs (.divide (.multiply x y) (.gcd x y))))]
      (ensure-numeric-range (java.math.BigDecimal. value (int scale))))
    :else
    (let [x (biginteger a) y (biginteger b)]
      (if (or (zero? a) (zero? b))
        (biginteger 0)
        (.abs (.divide (.multiply x y) (.gcd x y)))))))

(defn- throw-width-bucket [detail]
  (throw (errors/pg-error :invalid-argument-for-width-bucket {:message detail})))

(defn- sql-width-bucket
  "SQL WIDTH_BUCKET(operand, low, high, count) — 1-based histogram
   bucket, 0 below `low`, count+1 at or above `high`.

   `low > high` is LEGAL and mirror-reverses the histogram; only
   `low == high` is an error. A NaN operand is allowed (PG treats NaN
   as larger than everything); NaN or infinite BOUNDS are not. All four
   argument failures are 2201G, not the 22003 used elsewhere in
  float.c — see float.c:4190-4203."
  [operand low high cnt]
  (let [o (->num-double operand)
        l (->num-double low)
        h (->num-double high)
        n (long cnt)]
    (when (<= n 0) (throw-width-bucket "count must be greater than zero"))
    (when (> n Integer/MAX_VALUE) (throw-out-of-range "integer out of range"))
    (when (or (Double/isNaN l) (Double/isNaN h))
      (throw-width-bucket "lower and upper bounds cannot be NaN"))
    (when (or (Double/isInfinite l) (Double/isInfinite h))
      (throw-width-bucket "lower and upper bounds must be finite"))
    (when (= l h) (throw-width-bucket "lower bound cannot equal upper bound"))
    (let [overflow-bucket (fn []
                            (if (= n Integer/MAX_VALUE)
                              (throw-out-of-range "integer out of range")
                              (inc n)))
          asc? (< l h)
          below? (if asc? (< o l) (> o l))
          above? (if asc? (>= o h) (<= o h))]
      (cond
        (Double/isNaN o) (overflow-bucket)
        below? 0
        above? (overflow-bucket)
        :else
        ;; Computing `(o-l)/(h-l)` as a double rounds to exactly 1 for
        ;; ranges such as [-1e100, 1] with operand 0, incorrectly placing
        ;; an interior value in the overflow bucket. Work from the nearer
        ;; endpoint using decimal arithmetic: the complementary form keeps
        ;; even a 1e-100 distance visible.
        (let [bd-o (java.math.BigDecimal/valueOf o)
              bd-l (java.math.BigDecimal/valueOf l)
              bd-h (java.math.BigDecimal/valueOf h)
              from-low (.abs (.subtract bd-o bd-l))
              from-high (.abs (.subtract bd-h bd-o))
              span (.add from-low from-high)
              buckets (java.math.BigDecimal/valueOf n)
              near-low? (<= (.compareTo from-low from-high) 0)
              distance (if near-low? from-low from-high)
              scaled (.divide (.multiply buckets distance)
                              span java.math.MathContext/DECIMAL128)
              offset (.longValue (.setScale scaled 0
                                            (if near-low?
                                              java.math.RoundingMode/FLOOR
                                              java.math.RoundingMode/CEILING)))]
          (if near-low?
            (inc offset)
            (inc (- n offset))))))))

;; ---------------------------------------------------------------------------
;; SQL string function implementations

(defn pg-str
  "A value as the TEXT PostgreSQL would render for it.

   `str` is not that for a temporal: `java.util.Date`'s toString is
   `Mon Sep 28 17:24:49 CEST 2026`, so `SUBSTR(CURRENT_TIMESTAMP, 1, 2)`
   answered \"Mo\" where PostgreSQL answers \"20\" -- an implicit
   coercion to text rendering a JVM debug string. An EXPLICIT
   `::text` already went through the output function and was right,
   which is how the two disagreed.

   Anything that is already a string, or that has no PG output function
   of its own, falls back to `str`."
  ^String [v]
  (if (string? v)
    v
    (or (when-let [oid (try (types/infer-oid-from-value v) (catch Exception _ nil))]
          (try (types/->pg-text v oid) (catch Exception _ nil)))
        (str v))))

(defn sql-length
  "SQL LENGTH / CHAR_LENGTH. Text measures Unicode code points and bit
   strings measure bits."
  [v]
  (cond
    (pg-bits/pg-bit? v) (pg-bits/width v)
    (string? v) (.codePointCount ^String v 0 (.length ^String v))
    (bytes? v) (alength ^bytes v)
    :else
    (throw (errors/pg-error
            :undefined-function
            {:function (str "length("
                            (get types/oid->pg-name
                                 (types/infer-oid-from-value v)
                                 "unknown")
                            ")")
             :hint (str "No function matches the given name and argument types. "
                        "You might need to add explicit type casts.")}))))

(defn sql-octet-length
  "SQL OCTET_LENGTH. For a bit string PG reports ceil(bits / 8)."
  [v]
  (cond
    (pg-bits/pg-bit? v) (pg-bits/octet-length v)
    (string? v) (alength (.getBytes ^String v java.nio.charset.StandardCharsets/UTF_8))
    (bytes? v) (alength ^bytes v)
    :else
    (throw (errors/pg-error
            :undefined-function
            {:function (str "octet_length("
                            (get types/oid->pg-name
                                 (types/infer-oid-from-value v)
                                 "unknown")
                            ")")}))))

;; ---------------------------------------------------------------------------
;; Bitwise operators — `&` `|` `~` `<<` `>>`, over integers and bit strings.
;;
;; PG has no cross-type integer forms (`int8 << int8` is actually an error
;; there, because the shift RHS is always int4 and int8→int4 is
;; assignment-only); we store every integer as int8 and compute on longs,
;; which is the int8 row of PG's operator table.
;;
;; Shift semantics follow PG's, which are just C's: `>>` is arithmetic
;; (sign-propagating), and the shift distance is masked to the word width
;; rather than saturating. Clojure's bit-shift-* on longs already do both.
;; ---------------------------------------------------------------------------

(defn- mac-operand?
  "A MAC address reaching an operator is always in canonical form, and a
   number never contains a colon -- so the colon is what tells
   `macaddr & macaddr` from `int & int`. PostgreSQL tells them apart by
   type; we have only the value."
  [v]
  (and (string? v) (re-matches canonical-mac-re v)))

(defn- bit-dispatch
  "Apply `bitf` for bit-string operands, `macf` for MAC addresses,
   `intf` for integers."
  [bitf macf intf a b]
  (cond
    (or (sql-null? a) (sql-null? b)) :__null__
    (and (pg-bits/pg-bit? a) (pg-bits/pg-bit? b)) (bitf a b)
    (and (mac-operand? a) (mac-operand? b)) (macf a b)
    :else (intf (long a) (long b))))

(defn sql-bit-and [a b] (bit-dispatch pg-bits/and-bits mac/mac-and bit-and a b))
(defn sql-bit-or  [a b] (bit-dispatch pg-bits/or-bits  mac/mac-or  bit-or  a b))
;; There is no `#` for MAC addresses in PostgreSQL, so XOR keeps the
;; integer behaviour for a value that merely looks like one.
(defn sql-bit-xor [a b] (bit-dispatch pg-bits/xor-bits bit-xor bit-xor a b))

(defn sql-bit-not
  "`~` — bitwise NOT."
  [a]
  (cond
    (sql-null? a) :__null__
    (pg-bits/pg-bit? a) (pg-bits/not-bits a)
    (mac-operand? a) (mac/mac-not a)
    :else (bit-not (long a))))

(defn sql-bit-shift-left
  "`<<`. On a bit string the width is preserved and vacated positions are
   zero-filled; on an integer it is a plain shift."
  [a n]
  (cond
    (or (sql-null? a) (sql-null? n)) :__null__
    (pg-bits/pg-bit? a) (pg-bits/shift-bits a (long n))
    :else (bit-shift-left (long a) (long n))))

(defn sql-bit-shift-right
  "`>>`. Arithmetic (sign-propagating) on integers, matching PG's bare C
   `>>` on a signed operand; width-preserving and zero-filled on a bit
   string."
  [a n]
  (cond
    (or (sql-null? a) (sql-null? n)) :__null__
    (pg-bits/pg-bit? a) (pg-bits/shift-bits a (- (long n)))
    :else (bit-shift-right (long a) (long n))))

(defn sql-bit-length
  "SQL BIT_LENGTH — the length in BITS.

   For a bit string that is its width; for text it is 8 × the byte
   length, which is why this can't just delegate to sql-length."
  [v]
  (if (pg-bits/pg-bit? v)
    (pg-bits/width v)
    (* 8 (count (.getBytes (str v) java.nio.charset.StandardCharsets/UTF_8)))))

(defn sql-lpad
  "Left-pad string s to length n with fill character/string."
  ([s n] (sql-lpad s n " "))
  ([s n fill]
   (let [s (str s) fill (str fill) n (long n)]
     (if (>= (count s) n) (subs s 0 n)
         (let [pad-len (- n (count s))
               full-fill (apply str (repeat (inc (quot pad-len (count fill))) fill))]
           (str (subs full-fill 0 pad-len) s))))))

(defn sql-rpad
  "Right-pad string s to length n with fill character/string."
  ([s n] (sql-rpad s n " "))
  ([s n fill]
   (let [s (str s) fill (str fill) n (long n)]
     (if (>= (count s) n) (subs s 0 n)
         (let [pad-len (- n (count s))
               full-fill (apply str (repeat (inc (quot pad-len (count fill))) fill))]
           (str s (subs full-fill 0 pad-len)))))))

(defn sql-repeat
  "Repeat string s n times."
  [s n] (apply str (repeat (long n) (str s))))

(defn sql-initcap
  "Capitalize first letter of each word."
  [s] (str/replace (str s) #"\b\w" str/upper-case))

(defn sql-left
  "Return first n characters of string. A negative n removes |n| trailing
   characters, matching PostgreSQL's text_left."
  [s n]
  (let [s (pg-str s)
        n (long n)
        end (if (neg? n) (+ (count s) n) n)]
    (subs s 0 (max 0 (min end (count s))))))

(defn sql-right
  "Return last n characters of string. A negative n removes |n| leading
   characters, matching PostgreSQL's text_right."
  [s n]
  (let [s (pg-str s)
        n (long n)
        start (if (neg? n) (- n) (- (count s) n))]
    (subs s (max 0 (min start (count s))))))

(defn- ->s
  "The text coercion every lifted string function shares. `pg-str`, not
   `str`: a `java.util.Date`'s toString is `Mon Sep 28 17:24:49 CEST
   2026`, so `UPPER(CURRENT_TIMESTAMP)` answered `MON SEP 28 …` and
   `LEFT(CURRENT_TIMESTAMP, 4)` answered `Mon `. A LocalDate escaped
   only because its toString happens to be ISO."
  ^String [v] (pg-str v))

(defn- nullable-str
  "Lift a 1-string-argument function to SQL strictness.

   The table-dispatched functions get this from `null-safe` at the call
   site, but the ones reached from a dedicated AST node -- TRIM, EXTRACT,
   SUBSTRING -- are emitted as a direct datalog clause and bypass it, so
   the `:__null__` sentinel reached `str` and `trim(s)` returned the
   literal text \":__null__\"."
  [f]
  (fn [& args] (if (some sql-null? args) :__null__ (apply f args))))

(defn sql-ascii
  "First character's code point, 0 for the empty string (varlena.c ascii)."
  [s]
  (let [^String t (->s s)] (if (zero? (.length t)) 0 (long (.codePointAt t 0)))))

(defn sql-isfinite
  "`isfinite(date|timestamp|timestamptz)` -- false only for the two
   infinities. PostgreSQL has no isfinite for time, which cannot hold
   one."
  [v]
  (nil? (types/infinite-datetime v)))

(defn sql-isfinite-interval [v]
  (if (sql-null? v)
    :__null__
    (sql-isfinite (@interval-coerce v))))

(defn sql-chr
  "Character with the given code point. PostgreSQL rejects 0 outright
   (chr(0) is not a valid text character)."
  [n]
  (let [n (long n)]
    (when (zero? n)
      (throw (ex-info "null character not permitted"
                      {:error :program-limit-exceeded
                       :message "null character not permitted"})))
    (String. (Character/toChars (int n)))))

(defn- trim-set
  "Trim any leading/trailing character that appears in `chars`. PostgreSQL's
   btrim/ltrim/rtrim take a SET of characters, not a prefix to strip."
  [^String t ^String chars left? right?]
  (let [cs (set chars)
        n (.length t)
        lo (if left?
             (loop [i 0] (if (and (< i n) (cs (.charAt t i))) (recur (inc i)) i))
             0)
        hi (if right?
             (loop [i n] (if (and (> i lo) (cs (.charAt t (dec i)))) (recur (dec i)) i))
             n)]
    (subs t lo hi)))

(def sql-btrim
  (nullable-str (fn ([s] (str/trim (->s s)))
                  ([s chars] (trim-set (->s s) (->s chars) true true)))))

(def sql-ltrim
  (nullable-str (fn ([s] (str/triml (->s s)))
                  ([s chars] (trim-set (->s s) (->s chars) true false)))))

(def sql-rtrim
  (nullable-str (fn ([s] (str/trimr (->s s)))
                  ([s chars] (trim-set (->s s) (->s chars) false true)))))

(declare ->bytes)

(defn sql-md5
  "MD5 as a lowercase hex string, as PostgreSQL's md5() returns.

   `md5(bytea)` is a real overload, and this stringified its argument
   first -- so a byte[] was hashed as `[B@1f2a3b`, a different digest on
   every run. `->bytes` is the same coercion the other digests use, and
   it agrees with `md5(text)` for text: PostgreSQL hashes the UTF-8
   bytes either way."
  [s]
  (let [d (.digest (java.security.MessageDigest/getInstance "MD5")
                   (->bytes s))]
    (apply str (map #(format "%02x" %) d))))

(defn- ->bytes
  "The bytea coercion. A bytea value is a `byte[]`; text reaching a
   bytea argument is its UTF-8 bytes, which is what an unknown literal
   like `encode('abc', 'hex')` means."
  ^bytes [v]
  (cond
    (nil? v) nil
    (bytes? v) v
    :else (.getBytes (->s v) java.nio.charset.StandardCharsets/UTF_8)))

(def ^:private base64-line-length
  "PostgreSQL's base64 encoder breaks the output with a newline every 76
   characters (`pg_base64_encode`, encode.c). Nothing else does this, and
   omitting it makes every long value disagree."
  76)

(defn- esc-encode
  "`esc_encode` (encode.c). Only a NUL and a high-bit byte become octal;
   a backslash doubles; EVERY other byte is written as itself --
   including the ASCII control characters and DEL, which is not what
   the name suggests."
  ^String [^bytes b]
  (let [sb (StringBuilder.)]
    (dotimes [i (alength b)]
      (let [v (bit-and (aget b i) 0xff)]
        (cond
          (or (zero? v) (>= v 0x80)) (.append sb (format "\\%03o" v))
          (= v 0x5c)                 (.append sb "\\\\")
          :else                      (.append sb (char v)))))
    (.toString sb)))

(defn- esc-decode
  "`esc_decode` (encode.c): `\\` is one backslash, `\nnn` is that octal
   byte, and anything else is itself."
  ^bytes [^String s]
  (let [out (java.io.ByteArrayOutputStream.)
        n (.length s)]
    (loop [i 0]
      (when (< i n)
        (let [c (.charAt s i)]
          (cond
            (and (= c \\) (< (inc i) n) (= (.charAt s (inc i)) \\))
            (do (.write out 0x5c) (recur (+ i 2)))

            (and (= c \\) (< (+ i 3) n))
            (let [oct (subs s (inc i) (+ i 4))]
              (if (re-matches #"[0-7]{3}" oct)
                (do (.write out (int (Integer/parseInt oct 8))) (recur (+ i 4)))
                (throw (errors/pg-error
                        :invalid-text-representation
                        {:type "bytea" :value s}))))

            (= c \\)
            (throw (errors/pg-error :invalid-text-representation
                                    {:type "bytea" :value s}))

            :else (do (.write out (int c)) (recur (inc i)))))))
    (.toByteArray out)))

(defn sql-encode
  "`encode(bytea, text)`. PostgreSQL knows three formats and rejects any
   other by name."
  [v fmt]
  (when-not (nil? v)
    (let [^bytes b (->bytes v)
          f (str/lower-case (->s fmt))]
      (case f
        "hex"    (apply str (map #(format "%02x" (bit-and % 0xff)) b))
        "base64" (let [enc (.encodeToString (java.util.Base64/getEncoder) b)]
                   (->> (partition-all base64-line-length enc)
                        (map #(apply str %))
                        (str/join "\n")))
        "escape" (esc-encode b)
        (throw (errors/pg-error :invalid-parameter-value
                                {:message (str "unrecognized encoding: \"" f "\"")}))))))

(defn sql-decode
  "`decode(text, text)`, the inverse of `encode`."
  [v fmt]
  (when-not (nil? v)
    (let [^String s (->s v)
          f (str/lower-case (->s fmt))]
      (case f
        ;; The two hex errors are `get_hex` and its caller in encode.c,
        ;; and both are 22023 -- NOT the 22P02 a bad bytea literal
        ;; gets. `decode` names the digit it choked on, which is the
        ;; difference between a usable message and a shrug.
        "hex" (let [t (str/replace s #"\s" "")]
                (when (odd? (count t))
                  (throw (errors/pg-error
                          :invalid-parameter-value
                          {:message "invalid hexadecimal data: odd number of digits"})))
                (let [out (byte-array (quot (count t) 2))]
                  (dotimes [i (alength out)]
                    (let [pair (subs t (* 2 i) (+ 2 (* 2 i)))]
                      (doseq [c pair]
                        (when-not (re-matches #"[0-9a-fA-F]" (str c))
                          (throw (errors/pg-error
                                  :invalid-parameter-value
                                  {:message (str "invalid hexadecimal digit: \"" c "\"")}))))
                      (aset-byte out i (unchecked-byte (Integer/parseInt pair 16)))))
                  out))
        ;; The encoder's line breaks have to be tolerated by the decoder
        ;; that reads its output, which is what the MIME decoder does --
        ;; but it also SKIPS anything else it does not recognise, where
        ;; PostgreSQL names the symbol and stops.
        "base64" (do (when-let [bad (first (remove #(or (Character/isLetterOrDigit ^char %)
                                                        (contains? #{\+ \/ \= \newline \return} %))
                                                   s))]
                       (throw (errors/pg-error
                               :invalid-parameter-value
                               {:message (str "invalid symbol \"" bad
                                              "\" found while decoding base64 sequence")})))
                     (.decode (java.util.Base64/getMimeDecoder) s))
        "escape" (esc-decode s)
        (throw (errors/pg-error :invalid-parameter-value
                                {:message (str "unrecognized encoding: \"" f "\"")}))))))

(defn- sha-digest
  "The SHA-2 family (`sha224`/`sha256`/`sha384`/`sha512`), bytea to
   bytea."
  [^String alg v]
  (when-not (nil? v)
    (.digest (java.security.MessageDigest/getInstance alg) (->bytes v))))

(defn sql-sha224 [v] (sha-digest "SHA-224" v))
(defn sql-sha256 [v] (sha-digest "SHA-256" v))
(defn sql-sha384 [v] (sha-digest "SHA-384" v))
(defn sql-sha512 [v] (sha-digest "SHA-512" v))

(defn sql-starts-with [s prefix] (.startsWith (->s s) (->s prefix)))

(defn sql-split-part
  "`split_part(string, delimiter, n)`. n is 1-based; a NEGATIVE n counts
   from the END. Out of range yields the empty string, not NULL."
  [s delim n]
  (let [parts (str/split (->s s) (java.util.regex.Pattern/compile
                                  (java.util.regex.Pattern/quote (->s delim)))
                         -1)
        cnt (count parts)
        n (long n)]
    (when (zero? n)
      (throw (ex-info "field position must not be zero"
                      {:error :invalid-parameter-value
                       :message "field position must not be zero"})))
    (let [idx (if (pos? n) (dec n) (+ cnt n))]
      (if (or (neg? idx) (>= idx cnt)) "" (nth parts idx)))))

(defn sql-translate
  "Replace each character of `from` with the character at the same
   position in `to`; characters of `from` with no counterpart are DELETED."
  [s from to]
  (let [^String t (->s s) ^String f (->s from) ^String r (->s to)
        sb (StringBuilder.)]
    (dotimes [i (.length t)]
      (let [c (.charAt t i)
            j (.indexOf f (int c))]
        (cond
          (neg? j)          (.append sb c)
          (< j (.length r)) (.append sb (.charAt r j))
          :else             nil)))          ; no counterpart -> dropped
    (.toString sb)))

(defn sql-overlay
  "`overlay(string placing new from start [for count])`. `count` defaults
   to the LENGTH OF THE REPLACEMENT, not to the rest of the string."
  ([s new start]
   (if (pg-bits/pg-bit? s)
     (let [replacement (if (pg-bits/pg-bit? new)
                         new
                         (pg-bits/parse-bit-literal (str new)))]
       (pg-bits/overlay-bits s replacement start))
     (sql-overlay s new start (count (->s new)))))
  ([s new start cnt]
   (if (pg-bits/pg-bit? s)
     (let [replacement (if (pg-bits/pg-bit? new)
                         new
                         (pg-bits/parse-bit-literal (str new)))]
       (pg-bits/overlay-bits s replacement start cnt))
     (let [^String t (->s s)
           n (.length t)
           start (long start)
           cnt (long cnt)
           lo (max 0 (dec start))
           hi (min n (max lo (+ lo (max 0 cnt))))]
       (str (subs t 0 (min lo n)) (->s new) (subs t hi))))))

(def ^:private quoted-keywords
  ;; Every keyword that is not UNRESERVED: quote_identifier quotes those,
  ;; so a column named `int` or `select` is written `"int"`. A dozen words
  ;; were listed here by hand.
  (delay (into #{}
               (keep (fn [[w c]] (when (not= "U" c) w)))
               @(requiring-resolve 'datahike.pg.keywords/keyword-rows))))

(defn quote-identifier
  "ruleutils.c `quote_identifier`: bare when the name is a lowercase
   letter or underscore followed by lowercase letters, digits and
   underscores, and is not a keyword that needs quoting; else
   double-quoted with `\"` doubled. `$` is NOT safe, though an
   identifier may contain one."
  ^String [^String t]
  (if (and (seq t)
           (re-matches #"[a-z_][a-z_0-9]*" t)
           (not (contains? @quoted-keywords t)))
    t
    (str \" (str/replace t "\"" "\"\"") \")))

(defn sql-quote-ident
  "`quote_ident(text)`."
  [s]
  (quote-identifier (->s s)))

(defn sql-quote-literal
  "`quote_literal` (quote.c `quote_literal_internal`). A single quote
   doubles, and -- the part that was missing -- so does a BACKSLASH,
   with the whole literal then written in the `E'…'` escape-string
   form. Without it `quote_literal('a\\b')` answered `'a\\b'`, which
   re-reads as `ab` under standard_conforming_strings=off and is simply
   a different string: the function exists to produce text that reads
   back as its input.

   `pg-str`, not `->s`: a bytea argument is a byte[], and the two
   together are why `quote_literal('\\x61'::bytea)` answered
   `'[B@2e349857'`."
  [v]
  (if (sql-null? v)
    :__null__
    (let [t (pg-str v)
          escape? (str/includes? t "\\")
          body (-> t
                   (str/replace "'" "''")
                   (cond-> escape? (str/replace "\\" "\\\\")))]
      (str (when escape? "E") \' body \'))))

(defn sql-format
  "`format(formatstr, args…)`: varlena.c `text_format`, ported. `oids`
   are the arguments' SQL types, which the translator knows -- each value
   renders through its type's OUTPUT function (so a bool is `t`), and a
   width argument is read as an integer.

   `%[argpos$][flags][width]type`, the type being s, I or L: an explicit
   `n$` position resets where the implicit ones continue from (`%s %1$s
   %s` is a a b); `-` aligns left; `*` or `*n$` takes the width from an
   argument, a negative one meaning left-aligned; padding counts
   characters. A NULL is '' for %s, NULL for %L and an error for %I.

   What this replaced read only %s, %I, %L and %%: positions and widths
   were printed literally, too few arguments was silently '', an unknown
   specifier was echoed, and %I quoted everything."
  [oids fmt & args]
  (if (or (nil? fmt) (= :__null__ fmt))
    :__null__
    (let [^String f (->s fmt)
          end (count f)
          nargs (inc (count args))
          arg-at (fn [^long k] (nth args (dec k)))
          oid-at (fn [^long k] (nth oids (dec k) nil))
          null? #(or (nil? %) (= :__null__ %))
          err (fn [msg & [hint]]
                (throw (errors/pg-error :invalid-parameter-value
                                        (cond-> {:message msg} hint (assoc :hint hint)))))
          advance (fn [^long i]
                    (let [i (inc i)]
                      (when (>= i end)
                        (err "unterminated format() type specifier"
                             "For a single \"%\" use \"%%\"."))
                      i))
          digits (fn [^long i]
                   (loop [j i n 0 found false]
                     (if (and (< j end) (Character/isDigit (.charAt f j)))
                       (let [n (+ (* 10 n) (- (int (.charAt f j)) 48))]
                         (when (> n Integer/MAX_VALUE)
                           (throw (errors/pg-error :numeric-value-out-of-range
                                                   {:message "number is out of range"})))
                         (recur (long (advance j)) n true))
                       [j n found])))
          sb (StringBuilder.)
          append (fn [^String s ^long width left?]
                   (let [len (.codePointCount s 0 (.length s))
                         [left? w] (if (neg? width) [true (- width)] [left? width])]
                     (if (or (zero? w) (>= len w))
                       (.append sb s)
                       (if left?
                         (do (.append sb s) (.append sb (apply str (repeat (- w len) \space))))
                         (do (.append sb (apply str (repeat (- w len) \space))) (.append sb s))))))]
      (loop [i 0 arg 1]
        (if (>= i end)
          (.toString sb)
          (let [c (.charAt f i)]
            (if (not= c \%)
              (do (.append sb c) (recur (inc i) arg))
              (let [i (long (advance i))]
                (if (= \% (.charAt f i))
                  (do (.append sb \%) (recur (inc i) arg))
                  ;; text_format_parse_format
                  (let [[i n found] (digits i)
                        [i argpos width done?]
                        (if found
                          (if (not= \$ (.charAt f i))
                            [i -1 n true]
                            (do (when (zero? n)
                                  (err "format specifies argument 0, but arguments are numbered from 1"))
                                [(advance i) n 0 false]))
                          [i -1 0 false])
                        [i left?] (if done?
                                    [i false]
                                    (loop [i i l false]
                                      (if (= \- (.charAt f i)) (recur (advance i) true) [i l])))
                        [i widthpos width]
                        (cond
                          done? [i -1 width]
                          (= \* (.charAt f i))
                          (let [[i n found] (digits (advance i))]
                            (if found
                              (do (when (not= \$ (.charAt f i))
                                    (err "width argument position must be ended by \"$\""))
                                  (when (zero? n)
                                    (err "format specifies argument 0, but arguments are numbered from 1"))
                                  [(advance i) n 0])
                              [i 0 0]))
                          :else (let [[i n found] (digits i)] [i -1 (if found n 0)]))
                        spec (.charAt f i)
                        _ (when-not (#{\s \I \L} spec)
                            (err (str "unrecognized format() type specifier \"" spec "\"")
                                 "For a single \"%\" use \"%%\"."))
                        ;; the width argument, if any
                        [arg width]
                        (if (>= widthpos 0)
                          (let [a (if (pos? widthpos) widthpos arg)]
                            (when (>= a nargs) (err "too few arguments for format()"))
                            (let [v (arg-at a)]
                              [(inc a) (cond (null? v) 0
                                             (number? v) (long v)
                                             :else (Long/parseLong (str/trim (types/->pg-text v (oid-at a)))))]))
                          [arg width])
                        a (if (pos? argpos) argpos arg)
                        _ (when (>= a nargs) (err "too few arguments for format()"))
                        v (arg-at a)
                        text (when-not (null? v) (types/->pg-text v (oid-at a)))]
                    (case spec
                      \s (append (or text "") width left?)
                      \L (append (if text (sql-quote-literal text) "NULL") width left?)
                      \I (if text
                           (append (quote-identifier text) width left?)
                           (throw (ex-info "null values cannot be formatted as an SQL identifier"
                                           {:sqlstate "22004"}))))
                    (recur (inc (long i)) (inc (long a)))))))))))))
(defn sql-quote-nullable
  "Like quote_literal, but a NULL becomes the unquoted string NULL."
  [v]
  (if (sql-null? v) "NULL" (sql-quote-literal v)))

(defn sql-to-hex [n] (Long/toHexString (long n)))

(defn- re-flags->int
  "PostgreSQL's single-letter regex flags -> java.util.regex bit flags.
   `g` (global) is not a compile flag; the callers that honour it read it
   from the string themselves."
  [flags]
  (let [f (str (when (sql-null? flags) "") (when-not (sql-null? flags) flags))]
    (cond-> 0
      (str/includes? f "i") (bit-or java.util.regex.Pattern/CASE_INSENSITIVE)
      (str/includes? f "m") (bit-or java.util.regex.Pattern/MULTILINE)
      (str/includes? f "n") (bit-or java.util.regex.Pattern/MULTILINE)
      (str/includes? f "x") (bit-or java.util.regex.Pattern/COMMENTS))))

(defn- re-compile ^java.util.regex.Pattern [pattern flags]
  (java.util.regex.Pattern/compile (str pattern) (re-flags->int flags)))

(defn- pg-replacement->java
  "PostgreSQL writes capture references as `\\1`..`\\9` and the whole match
   as `\\&`; java.util.regex wants `$1` and `$0`. A literal `\\\\` stays one
   backslash, and `$` in the replacement must be escaped so Java does not
   read it as a group reference."
  [^String r]
  (let [sb (StringBuilder.)
        n (.length r)]
    (loop [i 0]
      (if (>= i n)
        (.toString sb)
        (let [c (.charAt r i)]
          (cond
            (and (= c \\) (< (inc i) n))
            (let [d (.charAt r (inc i))]
              (cond
                (Character/isDigit d) (do (.append sb "$") (.append sb d) (recur (+ i 2)))
                (= d \&)              (do (.append sb "$0") (recur (+ i 2)))
                (= d \\)              (do (.append sb "\\\\") (recur (+ i 2)))
                :else                 (do (.append sb d) (recur (+ i 2)))))
            (= c \$) (do (.append sb "\\$") (recur (inc i)))
            :else    (do (.append sb c) (recur (inc i)))))))))

(defn sql-regexp-replace
  "`regexp_replace(string, pattern, replacement [, flags])`. Replaces only
   the FIRST match unless the `g` flag is given -- the opposite of most
   languages' default, and the usual source of surprise."
  ([s pattern repl] (sql-regexp-replace s pattern repl nil))
  ([s pattern repl flags]
   (if (or (sql-null? s) (sql-null? pattern) (sql-null? repl))
     :__null__
     (let [^java.util.regex.Matcher m (.matcher (re-compile pattern flags) (str s))
           ^String r (pg-replacement->java (str repl))]
       (if (str/includes? (str (when-not (sql-null? flags) flags)) "g")
         (.replaceAll m r)
         (.replaceFirst m r))))))

(defn sql-regexp-like
  "`regexp_like(string, pattern [, flags])` -- a partial match, as `~` is."
  ([s pattern] (sql-regexp-like s pattern nil))
  ([s pattern flags]
   (if (or (sql-null? s) (sql-null? pattern))
     :__null__
     (.find (.matcher (re-compile pattern flags) (str s))))))

(defn sql-regexp-count
  "`regexp_count(string, pattern [, start [, flags]])` -- non-overlapping
   matches at or after the 1-based `start`."
  ([s pattern] (sql-regexp-count s pattern 1 nil))
  ([s pattern start] (sql-regexp-count s pattern start nil))
  ([s pattern start flags]
   (if (or (sql-null? s) (sql-null? pattern))
     :__null__
     (let [^String t (str s)
           from (max 0 (dec (long (if (sql-null? start) 1 start))))]
       (if (> from (.length t))
         0
         (let [m (.matcher (re-compile pattern flags) t)]
           (.region m from (.length t))
           (loop [c 0] (if (.find m) (recur (inc c)) c))))))))

(defn- nth-match
  "The java Matcher positioned on the Nth match at or after `start`, or nil."
  ^java.util.regex.Matcher [s pattern start n flags]
  (let [^String t (str s)
        from (max 0 (dec (long (if (sql-null? start) 1 start))))
        n (long (if (sql-null? n) 1 n))]
    (when (<= from (.length t))
      (let [m (.matcher (re-compile pattern flags) t)]
        (.region m from (.length t))
        (loop [i 1]
          (when (.find m)
            (if (= i n) m (recur (inc i)))))))))

(defn sql-regexp-substr
  "`regexp_substr(string, pattern [, start [, N [, flags]]])` -- the Nth
   match's text, NULL when there is no Nth match."
  ([s pattern] (sql-regexp-substr s pattern 1 1 nil))
  ([s pattern start] (sql-regexp-substr s pattern start 1 nil))
  ([s pattern start n] (sql-regexp-substr s pattern start n nil))
  ([s pattern start n flags]
   (if (or (sql-null? s) (sql-null? pattern))
     :__null__
     (if-let [^java.util.regex.Matcher m (nth-match s pattern start n flags)]
       (.group m)
       :__null__))))

(defn sql-regexp-instr
  "`regexp_instr(string, pattern [, start [, N [, endoption [, flags]]]])`
   -- the 1-based position of the Nth match, 0 when there is none.
   `endoption` 1 asks for the position AFTER the match."
  ([s pattern] (sql-regexp-instr s pattern 1 1 0 nil))
  ([s pattern start] (sql-regexp-instr s pattern start 1 0 nil))
  ([s pattern start n] (sql-regexp-instr s pattern start n 0 nil))
  ([s pattern start n endoption] (sql-regexp-instr s pattern start n endoption nil))
  ([s pattern start n endoption flags]
   (if (or (sql-null? s) (sql-null? pattern))
     :__null__
     (if-let [^java.util.regex.Matcher m (nth-match s pattern start n flags)]
       (if (and (not (sql-null? endoption)) (= 1 (long endoption)))
         (inc (.end m))
         (inc (.start m)))
       0))))

(defn- ->zdt ^java.time.ZonedDateTime [v]
  (cond
    (instance? java.util.Date v)          (.atZone (.toInstant ^java.util.Date v) java.time.ZoneOffset/UTC)
    ;; A timestamptz LITERAL is folded to an OffsetDateTime. Without this
    ;; arm `extract(hour from '…+00'::timestamptz)` was NULL in any zone.
    (instance? java.time.OffsetDateTime v)
    (.atZoneSameInstant ^java.time.OffsetDateTime v java.time.ZoneOffset/UTC)
    (instance? java.time.Instant v)       (.atZone ^java.time.Instant v java.time.ZoneOffset/UTC)
    (instance? java.time.LocalDate v)     (.atStartOfDay ^java.time.LocalDate v java.time.ZoneOffset/UTC)
    (instance? java.time.LocalDateTime v) (.atZone ^java.time.LocalDateTime v java.time.ZoneOffset/UTC)
    :else nil))

(defn- east-at-wall [wall {:keys [east zone abbrev]}]
  (or east (.getTotalSeconds (datetime-zone/offset-at-local-time wall zone abbrev))))

(defn- east-at-instant [instant {:keys [east zone abbrev]}]
  (or east (.getTotalSeconds (datetime-zone/offset-at-instant instant zone abbrev))))

(defn- transaction-instant ^java.time.Instant []
  (if-let [^java.util.Date time datetime-in/*transaction-time*]
    (.toInstant time)
    (java.time.Instant/now)))

(defn- local-date-time
  "A timestamp value as its wall-clock LocalDateTime. Timestamps are held
   as instants whose UTC reading IS the wall-clock time."
  ^java.time.LocalDateTime [v]
  (cond
    (instance? java.time.LocalDateTime v) v
    (instance? java.time.LocalDate v) (.atStartOfDay ^java.time.LocalDate v)
    (instance? java.time.OffsetDateTime v)
    (.toLocalDateTime (.withOffsetSameInstant ^java.time.OffsetDateTime v java.time.ZoneOffset/UTC))
    (inst? v) (java.time.LocalDateTime/ofInstant
               (if (instance? java.time.Instant v) v (.toInstant ^java.util.Date v))
               java.time.ZoneOffset/UTC)
    ;; An untyped literal -- `'19970210 173201' AT TIME ZONE …` -- is
    ;; still its own text here, so it has to go through the timestamp
    ;; input function like any other. Returning nil instead meant the
    ;; caller dereferenced it and the client got
    ;; `Cannot invoke "java.time.LocalDateTime.atZone(…)" because the
    ;; return value of "clojure.lang.IFn.invoke(Object)" is null` --
    ;; an internal failure where PostgreSQL raises 22007.
    ;; Parsed ONCE, not by recurring: the cast returns its input
    ;; unchanged when nothing parses, so recurring on a string that is
    ;; not a timestamp would never terminate.
    (string? v)
    (let [parsed (try (sql-cast/cast-scalar v "timestamp" {:explicit? true})
                      (catch Exception _ nil))]
      (if (or (nil? parsed) (string? parsed))
        (throw (errors/pg-error
                :invalid-datetime-format
                {:message (str "invalid input syntax for type timestamp"
                               " with time zone: \"" v "\"")}))
        (local-date-time parsed)))
    :else
    (throw (errors/pg-error
            :invalid-datetime-format
            {:message (str "invalid input syntax for type timestamp with time zone: \""
                           v "\"")}))))

(def ^:private interval-fields
  (delay (let [r #(deref (requiring-resolve %))]
           [(r 'datahike.pg.interval.core/months)
            (r 'datahike.pg.interval.core/days)
            (r 'datahike.pg.interval.core/micros)])))

(def ^:private ^:const usecs-per-sec 1000000)
(def ^:private ^:const usecs-per-day 86400000000)

(defn- interval-zone-offset [interval]
  (let [zone (@interval-coerce interval)
        [months days micros] @interval-fields
        error (cond
                (types/infinite-datetime zone) "must be finite"
                (or (not (zero? (months zone))) (not (zero? (days zone))))
                "must not include months or days")]
    (when error
      (throw (errors/pg-error :invalid-parameter-value
                              {:message (str "interval time zone \"" (types/->pg-text zone types/oid-interval)
                                             "\" " error)})))
    (unchecked-int (quot (micros zone) usecs-per-sec))))

(defn- timetz-source [v]
  (cond
    (instance? java.time.OffsetTime v)
    [(.toLocalTime ^java.time.OffsetTime v) (.getTotalSeconds (.getOffset ^java.time.OffsetTime v))]
    (instance? java.time.LocalTime v) [v 0]
    (string? v)
    ;; Stored times are canonical text. An interval conversion can also
    ;; produce a wider offset than java.time can represent.
    (if-let [[_ time sign hour minute second]
             (re-matches #"^(\d{2}:\d{2}:\d{2}(?:\.\d{1,6})?)([+-])(\d{2,})(?::(\d{2})(?::(\d{2}))?)?$" v)]
      (let [t (sql-cast/cast-scalar time "time" {})
            secs (+ (* 3600 (parse-long hour)) (* 60 (parse-long (or minute "0")))
                    (parse-long (or second "0")))]
        [(if (= "24:00:00" t) java.time.LocalTime/MIDNIGHT t)
         (if (= "-" sign) (- secs) secs)])
      (let [{:keys [usec west]} (datetime-in/timetz-in v (sql-cast/datetime-ctx))]
        [(java.time.LocalTime/ofNanoOfDay (* 1000 (mod usec usecs-per-day))) (- west)]))
    :else
    (throw (errors/pg-error :invalid-parameter-value
                            {:message "AT TIME ZONE expects a time value"}))))

(defn- shift-timetz
  ([v east]
   (let [[t original-east] (timetz-source v)]
     (shift-timetz t original-east east)))
  ([^java.time.LocalTime t original-east east]
   (let [local (.plusSeconds t (- east original-east))]
     (if (<= -64800 east 64800)
       (java.time.OffsetTime/of local (java.time.ZoneOffset/ofTotalSeconds (int east)))
       (str (types/->pg-text local types/oid-time) (types/offset-seconds-text east))))))

(def ^:private ^java.time.Instant pg-epoch (java.time.Instant/parse "2000-01-01T00:00:00Z"))
(def ^:private pg-min-timestamp
  (.plusSeconds pg-epoch (quot datetime-in/min-timestamp usecs-per-sec)))
(def ^:private pg-end-timestamp
  (.plusSeconds pg-epoch (quot datetime-in/end-timestamp usecs-per-sec)))

(defn- shift-timestamp ^java.time.Instant [^java.time.Instant t seconds]
  (let [shifted (.plusSeconds t (long seconds))]
    (when (or (.isBefore shifted pg-min-timestamp)
              (not (.isBefore shifted pg-end-timestamp)))
      (throw (errors/pg-error :datetime-field-overflow {:message "timestamp out of range"})))
    shifted))

(defn sql-at-time-zone
  "Convert a timestamp or time using a named zone or an interval offset.
   The input's SQL type determines the direction of timestamp conversion."
  ([v zone kind] (sql-at-time-zone v zone kind false))
  ([v zone kind interval?]
   (cond
     (or (sql-null? v) (sql-null? zone)) :__null__
     (types/infinite-datetime v) v
     :else
     (let [east (cond
                  (= interval? :time)
                  (let [time (sql-cast/cast-scalar zone "time" {})]
                    (if (= time "24:00:00")
                      86400
                      (.toSecondOfDay ^java.time.LocalTime time)))

                  (or interval? (interval-value? zone))
                  (interval-zone-offset zone))
           zone (if east {:east east} (types/resolve-expression-time-zone zone))]
       (case kind
         :timestamp
         (let [ldt (local-date-time v)]
           (shift-timestamp (.toInstant ldt java.time.ZoneOffset/UTC) (- (east-at-wall ldt zone))))

         :timestamptz
         (let [inst (.toInstant (local-date-time v) java.time.ZoneOffset/UTC)]
           (shift-timestamp inst (east-at-instant inst zone)))

         :timetz
         (shift-timetz v (east-at-instant (transaction-instant) zone)))))))

(defn sql-timezone-local
  "The one-argument timezone overloads use the current session's zone."
  [value input-oid {:keys [^java.time.ZoneId time-zone date-style]}]
  (cond
    (or (sql-null? value) (types/infinite-datetime value))
    (if (sql-null? value) :__null__ value)

    (= input-oid types/oid-timestamp)
    (sql-at-time-zone value time-zone :timestamp)

    (= input-oid types/oid-timestamptz)
    (sql-at-time-zone value time-zone :timestamptz)

    (= input-oid types/oid-timetz)
    (sql-at-time-zone value time-zone :timetz)

    (= input-oid types/oid-time)
    (let [t (if (string? value) (sql-cast/cast-scalar value "time" {}) value)
          end-of-day? (= "24:00:00" t)
          ^java.time.LocalTime time (if end-of-day? java.time.LocalTime/MIDNIGHT t)
          now (transaction-instant)
          date (.toLocalDate (java.time.LocalDateTime/ofInstant now time-zone))
          date (if end-of-day? (.plusDays date 1) date)
          source-offset (datetime-zone/offset-at-local-time (.atTime date time) time-zone)
          target-offset (.getOffset (.getRules time-zone) now)]
      (shift-timetz time (.getTotalSeconds source-offset) (.getTotalSeconds target-offset)))

    (= input-oid types/oid-date)
    (sql-at-time-zone (sql-at-time-zone value time-zone :timestamp) time-zone :timestamptz)

    :else
    (let [instant (binding [types/*time-zone* time-zone
                            types/*date-style* date-style]
                    (sql-cast/cast-scalar value "timestamptz"
                                          {:explicit? true :prefer-local-datetime? true}))]
      (sql-at-time-zone instant time-zone :timestamptz))))

;; ---------------------------------------------------------------------------
;; Datetime constructors, age and date_bin -- ported from PostgreSQL 17's
;; date.c and timestamp.c (make_date, make_time, make_timestamp_internal,
;; make_timestamptz[_at_timezone], make_interval, float8_timestamptz,
;; timestamp[tz]_age, timestamp[tz]_bin). The messages and SQLSTATEs are
;; the C's, including its `%02g` rendering of the seconds.

(def ^:private interval-make
  (delay @(requiring-resolve 'datahike.pg.interval.core/interval)))

(defn- int-arg ^long [v]
  (if (number? v) (long v) (Long/parseLong (str/trim (str v)))))

(defn- float-arg ^double [v]
  (if (number? v) (double v) (Double/parseDouble (str/trim (str v)))))

(defn- c-g
  "C's `%02g`: six significant digits, trailing zeros dropped, padded
   with zeros to two characters."
  [^double x]
  (let [s (String/format java.util.Locale/ROOT "%.6g" (object-array [x]))
        [mant ex] (str/split s #"e" 2)
        mant (if (str/includes? mant ".")
               (-> mant (str/replace #"0+$" "") (str/replace #"\.$" ""))
               mant)
        s (if ex (str mant "e" ex) mant)]
    (if (< (count s) 2) (str (apply str (repeat (- 2 (count s)) "0")) s) s)))

(defn- datetime-error [sqlstate msg]
  (throw (ex-info msg {:sqlstate sqlstate})))

(defn- valid-ymd
  "ValidateDate for a Y-M-D whose negative year means BC, as the
   proleptic ISO date java.time uses (1 BC is year 0). Raises 22008
   naming `message-year`: make_date reports the year without its sign,
   make_timestamp with it."
  ^java.time.LocalDate [^long year ^long month ^long day ^long message-year]
  (let [bc? (neg? year)
        y (Math/abs year)
        fail #(datetime-error "22008" (format "date field value out of range: %d-%02d-%02d"
                                              message-year month day))]
    (when (or (<= y 0) (< month 1) (> month 12) (< day 1) (> day 31)) (fail))
    (let [iso-year (if bc? (- 1 y) y)]
      (when (> day (.lengthOfMonth (java.time.YearMonth/of (int iso-year) (int month)))) (fail))
      (java.time.LocalDate/of (int iso-year) (int month) (int day)))))

(defn- time-overflows?
  "float_time_overflows (date.c). 24:00:00 and a leap second are in range."
  [^long hour ^long minute ^double sec]
  (or (< hour 0) (> hour 24) (< minute 0) (>= minute 60)
      (Double/isNaN sec)
      (let [usec (Math/rint (* sec usecs-per-sec))]
        (or (< usec 0) (> usec (* 60.0 usecs-per-sec))
            (> (+ (* (+ (* hour 60) minute) 60 usecs-per-sec) (long usec)) usecs-per-day)))))

(defn- time-usecs ^long [^long hour ^long minute ^double sec]
  (+ (* (+ (* hour 60) minute) 60 usecs-per-sec) (long (Math/rint (* sec usecs-per-sec)))))

(defn- time-field-error [h mi sec]
  (datetime-error "22008" (format "time field value out of range: %d:%02d:%s" h mi (c-g sec))))

(defn sql-make-date [y m d]
  (if (some sql-null? [y m d])
    :__null__
    (let [y (int-arg y)]
      (valid-ymd y (int-arg m) (int-arg d) (Math/abs y)))))

(defn sql-make-time [h mi sec]
  (if (some sql-null? [h mi sec])
    :__null__
    (let [h (int-arg h) mi (int-arg mi) sec (float-arg sec)]
      (when (time-overflows? h mi sec) (time-field-error h mi sec))
      (let [u (time-usecs h mi sec)]
        ;; 24:00:00 is a valid `time` but not a LocalTime; the input
        ;; function holds it however this server holds it.
        (if (= u usecs-per-day)
          ((requiring-resolve 'datahike.pg.sql.cast/cast-scalar) "24:00:00" "time" {})
          (java.time.LocalTime/ofNanoOfDay (* 1000 u)))))))

(defn- make-local-timestamp
  "make_timestamp_internal, as a wall clock."
  ^java.time.LocalDateTime [y mo d h mi sec]
  (let [y (int-arg y) mo (int-arg mo) d (int-arg d)
        h (int-arg h) mi (int-arg mi) sec (float-arg sec)
        ^java.time.LocalDate date (valid-ymd y mo d y)]
    (when (time-overflows? h mi sec) (time-field-error h mi sec))
    (.plusNanos (.atStartOfDay date) (* 1000 (time-usecs h mi sec)))))

(defn sql-make-timestamp [y mo d h mi sec]
  (if (some sql-null? [y mo d h mi sec])
    :__null__
    (make-local-timestamp y mo d h mi sec)))

(defn- make-timestamptz-zone [zone]
  ;; parse_sane_timezone tries DecodeTimezone before names. Its signed
  ;; numeric fields count east and accept compact hhmm.
  (if (instance? java.time.ZoneId zone)
    (types/resolve-expression-time-zone zone)
    (let [name (str zone)]
      (cond
        (re-find #"^[0-9]" name)
        (throw (errors/pg-error
                :invalid-parameter-value
                {:message (str "invalid input syntax for type numeric time zone: \"" name "\"")
                 :hint "Numeric time zones must have \"-\" or \"+\" as first character."}))

        (#{\+ \-} (first name))
        (try
          {:east (- (datetime-decode/decode-timezone name))}
          (catch clojure.lang.ExceptionInfo e
            (case (::datetime-lex/dterr (ex-data e))
              :bad-format (types/resolve-expression-time-zone name)
              :tzdisp-overflow
              (throw (errors/pg-error :invalid-parameter-value
                                      {:message (str "numeric time zone \"" name "\" out of range")}))
              (throw e))))

        :else (types/resolve-expression-time-zone name)))))

(defn sql-make-timestamptz
  "`make_timestamptz(y, m, d, h, mi, s [, zone])`: the wall clock placed
   in `zone`, else in `session-zone`, which the translator passes."
  [session-zone y mo d h mi sec & [zone]]
  (if (or (some sql-null? [y mo d h mi sec]) (and zone (sql-null? zone)))
    :__null__
    (let [ldt (make-local-timestamp y mo d h mi sec)
          zone (make-timestamptz-zone (or zone session-zone java.time.ZoneOffset/UTC))
          instant (shift-timestamp (.toInstant ldt java.time.ZoneOffset/UTC) (- (east-at-wall ldt zone)))]
      (java.time.OffsetDateTime/ofInstant instant java.time.ZoneOffset/UTC))))

(defn sql-make-interval
  "`make_interval(years, months, weeks, days, hours, mins, secs)`, each
   defaulting to 0."
  [& args]
  (let [[years months weeks days hours mins secs] (concat args (repeat 0))]
    (if (some sql-null? [years months weeks days hours mins secs])
      :__null__
      (let [secs (float-arg secs)
            _ (when (or (Double/isNaN secs) (Double/isInfinite secs))
                (datetime-error "22008" "interval out of range"))
            m (+ (* 12 (int-arg years)) (int-arg months))
            dd (+ (* 7 (int-arg weeks)) (int-arg days))
            us (+ (* (+ (* 3600 (int-arg hours)) (* 60 (int-arg mins))) usecs-per-sec)
                  (long (Math/rint (* secs usecs-per-sec))))]
        (when (or (> (Math/abs m) Integer/MAX_VALUE) (> (Math/abs dd) Integer/MAX_VALUE))
          (datetime-error "22008" "interval out of range"))
        (@interval-make (int m) (int dd) us)))))

(defn sql-to-timestamp-fmt
  "`to_timestamp(text, text)` -- formatting.c's do_to_timestamp, ported in
   datahike.pg.datetime.format. `zone` is the session TimeZone, which
   places a wall clock the input gives no zone for."
  [zone v fmt]
  (if (or (sql-null? v) (sql-null? fmt))
    :__null__
    ((requiring-resolve 'datahike.pg.datetime.format/to-timestamp)
     (->s v) (->s fmt) (or zone java.time.ZoneOffset/UTC))))

(defn sql-to-date
  "`to_date(text, text)`."
  [v fmt]
  (if (or (sql-null? v) (sql-null? fmt))
    :__null__
    ((requiring-resolve 'datahike.pg.datetime.format/to-date) (->s v) (->s fmt))))

(defn sql-to-timestamp
  "`to_timestamp(double precision)`: Unix epoch seconds as a timestamptz."
  [v]
  (if (sql-null? v)
    :__null__
    (let [secs (float-arg v)]
      (cond
        (Double/isNaN secs) (datetime-error "22008" "timestamp cannot be NaN")
        (Double/isInfinite secs) (if (neg? secs) types/neg-infinity types/pos-infinity)
        ;; DATETIME_MIN_JULIAN .. TIMESTAMP_END_JULIAN, in Unix seconds.
        (or (< secs -210866803200.0) (>= secs 9224318016000.0))
        (datetime-error "22008" (format "timestamp out of range: \"%s\"" (c-g secs)))
        :else
        (let [us (long (Math/rint (* secs usecs-per-sec)))]
          (.atOffset (java.time.Instant/ofEpochSecond (Math/floorDiv us (long usecs-per-sec))
                                                      (* 1000 (Math/floorMod us (long usecs-per-sec))))
                     java.time.ZoneOffset/UTC))))))

(defn- ts-instant
  "A timestamp(tz) value as an Instant -- for a wall clock, the instant
   whose UTC reading it is."
  ^java.time.Instant [v]
  (cond
    (instance? java.time.OffsetDateTime v) (.toInstant ^java.time.OffsetDateTime v)
    (instance? java.time.LocalDateTime v) (.toInstant ^java.time.LocalDateTime v java.time.ZoneOffset/UTC)
    (instance? java.time.LocalDate v) (.toInstant (.atStartOfDay ^java.time.LocalDate v) java.time.ZoneOffset/UTC)
    :else (->instant v)))

(defn- epoch-usecs ^long [v]
  (let [i (ts-instant v)]
    (+ (* (.getEpochSecond i) usecs-per-sec) (quot (.getNano i) 1000))))

(defn- usecs->like
  "Microseconds since the epoch, in the carrier `proto` came in."
  [proto ^long us]
  (let [i (java.time.Instant/ofEpochSecond (Math/floorDiv us (long usecs-per-sec))
                                           (* 1000 (Math/floorMod us (long usecs-per-sec))))]
    (cond
      (instance? java.time.LocalDateTime proto) (java.time.LocalDateTime/ofInstant i java.time.ZoneOffset/UTC)
      (instance? java.time.OffsetDateTime proto) (.atOffset i java.time.ZoneOffset/UTC)
      :else (java.util.Date/from i))))

(defn sql-date-bin
  "`date_bin(stride, source, origin)`: timestamp_bin / timestamptz_bin.
   A day of the stride is 24 hours even for a timestamptz -- the C bins
   elapsed microseconds and never consults the zone."
  [stride source origin]
  (if (some sql-null? [stride source origin])
    :__null__
    ;; An untyped literal takes the type of the other operand, as
    ;; PostgreSQL's resolution of the two timestamp arguments does.
    (let [cast (requiring-resolve 'datahike.pg.sql.cast/cast-scalar)
          as-other (fn [v other]
                     (if (string? v)
                       (cast v (if (instance? java.time.LocalDateTime other) "timestamp" "timestamptz")
                             {:prefer-local-datetime? true})
                       v))
          source (as-other source origin)
          origin (as-other origin source)
          stride (@interval-coerce stride)]
      (cond
        (types/infinite-datetime source) source
        (types/infinite-datetime origin) (datetime-error "22008" "origin out of range")
        (types/infinite-datetime stride)
        (datetime-error "22008" "timestamps cannot be binned into infinite intervals")
        :else
        (let [[months days micros] @interval-fields]
          (when-not (zero? (long (months stride)))
            (datetime-error "0A000" "timestamps cannot be binned into intervals containing months or years"))
          (let [stride-us (+ (* (long (days stride)) usecs-per-day) (long (micros stride)))]
            (when (<= stride-us 0) (datetime-error "22008" "stride must be greater than zero"))
            (let [o (epoch-usecs origin)
                  diff (- (epoch-usecs source) o)
                  modulo (rem diff stride-us)
                  result (+ o (- diff modulo))
                  result (if (neg? modulo) (- result stride-us) result)]
              (usecs->like source result))))))))

(def ^:private month-days
  [[31 28 31 30 31 30 31 31 30 31 30 31] [31 29 31 30 31 30 31 31 30 31 30 31]])

(defn- leap? [^long y] (and (zero? (mod y 4)) (or (pos? (mod y 100)) (zero? (mod y 400)))))

(defn sql-age
  "`age(a, b)`: timestamp_age / timestamptz_age -- the SYMBOLIC
   difference: fields subtracted, then borrowed downward, so years and
   months survive. `zone` is the session TimeZone for timestamptz
   arguments, whose fields are their wall clocks there, and nil for a
   timestamp."
  [zone a b]
  (if (or (sql-null? a) (sql-null? b))
    :__null__
    (let [ia (types/infinite-datetime a) ib (types/infinite-datetime b)]
      (cond
        (and ia (= ia ib)) (datetime-error "22008" "interval out of range")
        (= :neg ia) types/neg-infinity
        (= :pos ia) types/pos-infinity
        (= :neg ib) types/pos-infinity
        (= :pos ib) types/neg-infinity
        :else
        (let [^java.time.ZoneId z (or zone java.time.ZoneOffset/UTC)
              ;; A date is midnight of the session's own wall clock,
              ;; not of UTC's: routed through an instant, both dates
              ;; landed on the evening before under America/New_York
              ;; and borrowed from the wrong month.
              wall (fn [v] (if (instance? java.time.LocalDate v)
                             (.atStartOfDay ^java.time.LocalDate v)
                             (java.time.LocalDateTime/ofInstant (ts-instant v) z)))
              t1 (wall a) t2 (wall b)
              flip? (< (epoch-usecs a) (epoch-usecs b))
              f (fn [^java.time.LocalDateTime t]
                  [(quot (.getNano t) 1000) (.getSecond t) (.getMinute t) (.getHour t)
                   (.getDayOfMonth t) (.getMonthValue t) (.getYear t)])
              diff (mapv - (f t1) (f t2))
              [usec sec mn hr mday mon yr] (if flip? (mapv - diff) diff)
              ;; Each `while (field < 0)` of the C: borrow from the next
              ;; field up.
              borrow (fn [lo hi base]
                       (if (neg? lo)
                         (let [k (long (Math/ceil (/ (- lo) (double base))))]
                           [(+ lo (* k base)) (- hi k)])
                         [lo hi]))
              [usec sec] (borrow usec sec usecs-per-sec)
              [sec mn] (borrow sec mn 60)
              [mn hr] (borrow mn hr 60)
              [hr mday] (borrow hr mday 24)
              ;; The days of the month borrowed from are the EARLIER
              ;; argument's month, whichever side it is on.
              ^java.time.LocalDateTime ref (if flip? t1 t2)
              ref-days (get-in month-days [(if (leap? (.getYear ref)) 1 0)
                                           (dec (.getMonthValue ref))])
              [mday mon] (loop [mday mday mon mon]
                           (if (neg? mday) (recur (+ mday ref-days) (dec mon)) [mday mon]))
              [mon yr] (borrow mon yr 12)
              s (if flip? -1 1)]
          (@interval-make (int (* s (+ (* 12 yr) mon)))
                          (int (* s mday))
                          (* s (+ (* (+ (* (+ (* hr 60) mn) 60) sec) usecs-per-sec) usec))))))))

(defn sql-age-current
  "One-argument `age(b)`: `age(current_date, b)`, current_date being
   midnight of the statement's day in the session zone -- as a wall clock
   for a timestamp, placed in the zone for a timestamptz (`tz?`)."
  [session-zone tz? b]
  (let [^java.time.ZoneId z (or session-zone java.time.ZoneOffset/UTC)
        ^java.util.Date statement-time (or (some-> (resolve 'datahike.pg.sql.params/*statement-time*) deref)
                                           (java.util.Date.))
        now (.toInstant statement-time)
        midnight (.atStartOfDay (java.time.LocalDate/ofInstant now z))]
    (if tz?
      (sql-age z (.toOffsetDateTime (.atZone midnight z)) b)
      (sql-age nil midnight b))))

(defn sql-date+time
  "`date + time` (datetime_pl) is a timestamp, and `date + timetz`
   (datetimetz_pl) a timestamptz. Either operand may come first."
  [a b]
  (if (or (sql-null? a) (sql-null? b))
    :__null__
    (let [cast (requiring-resolve 'datahike.pg.sql.cast/cast-scalar)
          [d t] (if (instance? java.time.LocalDate a) [a b] [b a])
          d (if (instance? java.time.LocalDate d) d (cast d "date" {}))
          t (if (string? t)
              (cast t (if (re-find #"[+-]\d{1,2}(:\d{2})?$" t) "timetz" "time") {})
              t)]
      (if (instance? java.time.OffsetTime t)
        (.atDate ^java.time.OffsetTime t ^java.time.LocalDate d)
        (.atTime ^java.time.LocalDate d ^java.time.LocalTime t)))))

(defn sql-wall->tstz
  "A timestamp or date -- a wall clock -- as the timestamptz PostgreSQL
   casts it to for a mixed comparison: placed in `zone`, the session
   TimeZone, a repeated hour taking the later offset. A Date is read as
   the wall clock its UTC reading is, the storage convention."
  [^java.time.ZoneId zone v]
  (cond
    (sql-null? v) :__null__
    (types/infinite-datetime v) v
    :else
    (let [^java.time.LocalDateTime w
          (cond (instance? java.time.LocalDateTime v) v
                (instance? java.time.LocalDate v) (.atStartOfDay ^java.time.LocalDate v)
                (instance? java.util.Date v)
                (java.time.LocalDateTime/ofInstant (.toInstant ^java.util.Date v) java.time.ZoneOffset/UTC)
                :else nil)]
      (if w
        (java.util.Date/from (.toInstant (.withLaterOffsetAtOverlap (java.time.ZonedDateTime/of w zone))))
        v))))

(defn sql-overlaps
  "`(s1, e1) OVERLAPS (s2, e2)`: overlaps_timestamp (timestamp.c), with
   its NULL rules. A NULL endpoint is not 'unbounded' -- it makes the
   answer NULL exactly where it could have decided it -- and each
   period is first put in order. The `(start, interval)` forms reach
   here with the end already computed, as the SQL-language overloads in
   pg_proc compute it."
  [s1 e1 s2 e2]
  (let [nul? sql-null?
        gt? #(pos? (order-cmp %1 %2))
        lt? #(neg? (order-cmp %1 %2))
        period (fn [s e]
                 (cond
                   (and (nul? s) (nul? e)) nil
                   (nul? s) [e nil]
                   (nul? e) [s nil]
                   (gt? s e) [e s]
                   :else [s e]))
        p1 (period s1 e1)
        p2 (period s2 e2)]
    (if (or (nil? p1) (nil? p2))
      :__null__
      (let [[ts1 te1] p1 [ts2 te2] p2]
        (cond
          (gt? ts1 ts2) (cond (nil? te2) :__null__
                              (lt? ts1 te2) true
                              (nil? te1) :__null__
                              :else false)
          (lt? ts1 ts2) (cond (nil? te1) :__null__
                              (lt? ts2 te1) true
                              (nil? te2) :__null__
                              :else false)
          :else (if (or (nil? te1) (nil? te2)) :__null__ true))))))

(defn sql-to-char-datetime
  "`to_char` over a timestamp, timestamptz, date, time or interval:
   timestamp_to_char / timestamptz_to_char / interval_to_char. `oid` is
   the argument's type and picks the overload, as PostgreSQL's resolution
   does: a date resolves to the timestamptz form (its fields read in
   `zone`), a time to the interval form. An infinite value, or an empty
   format, is NULL."
  [oid zone v fmt]
  (if (or (sql-null? v) (sql-null? fmt) (= "" (str fmt)) (types/infinite-datetime v))
    :__null__
    (let [fmt (str fmt)
          tc @(requiring-resolve 'datahike.pg.datetime.format/to-char)
          ^java.time.ZoneId zone (or zone java.time.ZoneOffset/UTC)]
      (condp contains? oid
        #{types/oid-timestamp}
        (tc ((requiring-resolve 'datahike.pg.datetime.format/timestamp-fields)
             (local-date-time v))
            false fmt)

        #{types/oid-timestamptz types/oid-date}
        (let [i (if (instance? java.time.LocalDate v)
                  (.toInstant (.atStartOfDay ^java.time.LocalDate v zone))
                  (ts-instant v))]
          (tc ((requiring-resolve 'datahike.pg.datetime.format/timestamptz-fields) i zone)
              false fmt))

        #{types/oid-interval types/oid-time}
        (let [[mo d us] (if (= oid types/oid-time)
                          (let [t (if (string? v)
                                    ((requiring-resolve 'datahike.pg.sql.cast/cast-scalar) v "time" {})
                                    v)]
                            [0 0 (if (instance? java.time.LocalTime t)
                                   (quot (.toNanoOfDay ^java.time.LocalTime t) 1000)
                                   86400000000)])
                          (let [iv (@interval-coerce v)
                                [months days micros] @interval-fields]
                            [(months iv) (days iv) (micros iv)]))]
          (tc ((requiring-resolve 'datahike.pg.datetime.format/interval-fields) mo d us)
              true fmt))))))

(declare sql-extract* sql-extract-in)

(defn sql-extract
  "`EXTRACT(field FROM value)` / `date_part(field, value)`. PostgreSQL
   returns NUMERIC, so the result is a BigDecimal -- `extract(epoch …)`
   carries sub-second digits, and an integer-typed result would drop them.

   `zone` is the session TimeZone, passed by the translator when `v` is a
   timestamptz and only then: a timestamptz's fields are its wall clock
   IN THAT ZONE, while a timestamp's are its own."
  ([field v] (sql-extract field v nil))
  ([field v zone]
   (sql-extract-in field v zone)))

(def ^:private extract-units
  (into {"dow" :dow "doy" :doy "isodow" :isodow "isoyear" :isoyear "julian" :julian
         "epoch" :epoch}
        (keep (fn [[token [kind unit]]] (when (= kind :units) [token unit])))
        interval-tokens/deltatktbl))

(defn- time-part
  "time_part_common / timetz_part_common (date.c), the numeric form
   `extract` returns: the microsecond, millisecond, second, minute and
   hour fields, the epoch, and for a timetz its zone (`offset-east`, in
   seconds east). Every other unit PostgreSQL knows is 0A000 for these
   types, and one it does not know 22023 -- both naming the unit as
   written, lowercased.

   A time or timetz used to extract as NULL whatever the unit, so
   `extract(hour from '10:00'::time)` was empty and
   `extract(day from '10:00'::time)` raised nothing."
  [^String units ^java.time.LocalTime t offset-east]
  (let [tname (if offset-east "time with time zone" "time without time zone")
        unit (get extract-units (subs units 0 (min 10 (count units))))
        us (quot (.toNanoOfDay t) 1000)
        sec-us (+ (* 1000000 (.getSecond t)) (quot (.getNano t) 1000))
        scaled (fn [^long n scale] (java.math.BigDecimal/valueOf n (int scale)))]
    (case unit
      :microsec (bigdec sec-us)
      :millisec (scaled sec-us 3)
      :second (scaled sec-us 6)
      :minute (bigdec (.getMinute t))
      :hour (bigdec (.getHour t))
      :epoch (scaled (- us (* 1000000 (long (or offset-east 0)))) 6)
      (:tz :tz-hour :tz-minute)
      (if offset-east
        (let [o (long offset-east)]
          (bigdec (case unit :tz o :tz-hour (quot o 3600) :tz-minute (rem (quot o 60) 60))))
        (throw (errors/pg-error :feature-not-supported
                                {:message (str "unit \"" units "\" not supported for type " tname)})))
      nil (throw (errors/pg-error :invalid-parameter-value
                                  {:message (str "unit \"" units "\" not recognized for type " tname)}))
      (throw (errors/pg-error :feature-not-supported
                              {:message (str "unit \"" units "\" not supported for type " tname)})))))

(defn- sql-extract-in
  [field v zone]
  (if (or (sql-null? field) (sql-null? v))
    :__null__
    (let [f (str/lower-case (str/replace (str field) #"^'|'$" ""))
          inf (types/infinite-datetime v)]
      (if inf
        ;; Every field of an infinite timestamp is +/-Infinity, except
        ;; the ones that do not depend on the instant. Reading the
        ;; sentinel's calendar fields answered 292278994 for the year
        ;; and 9223372036854776 for the epoch -- plausible numbers,
        ;; both wrong. PostgreSQL returns the float infinity
        ;; (`timestamp_part`, timestamp.c).
        (if (contains? #{"epoch" "year" "years" "y" "month" "months" "mon"
                         "day" "days" "d" "hour" "hours" "h"
                         "minute" "minutes" "min" "second" "seconds" "sec"
                         "milliseconds" "microseconds" "quarter" "decade"
                         "century" "millennium" "julian" "isoyear"}
                       f)
          (if (= :neg inf) Double/NEGATIVE_INFINITY Double/POSITIVE_INFINITY)
          ;; `isfinite`-style fields that are not a magnitude -- dow,
          ;; doy, timezone -- are 0 rather than infinite.
          0)
        (cond
          (instance? java.time.LocalTime v) (time-part f v nil)
          (instance? java.time.OffsetTime v)
          (time-part f (.toLocalTime ^java.time.OffsetTime v)
                     (.getTotalSeconds (.getOffset ^java.time.OffsetTime v)))
          :else (sql-extract* f v zone))))))

(defn date-trunc-resolution
  "Resolve the four pg_proc signatures for date_trunc. Nil arguments
   represent UNKNOWN. Returns a result OID, :none or :ambiguous."
  [[field source zone :as arguments]]
  (let [text-arg? #(or (nil? %) (types/implicit-coercible? % types/oid-text))]
    (cond
      (not (text-arg? field)) :none
      (= 3 (count arguments))
      (if (and (text-arg? zone)
               (or (nil? source)
                   (types/implicit-coercible? source types/oid-timestamptz)))
        types/oid-timestamptz
        :none)
      (not= 2 (count arguments)) :none
      (nil? source) :ambiguous
      (#{types/oid-timestamp types/oid-timestamptz types/oid-interval} source) source
      (= source types/oid-date) types/oid-timestamptz
      (= source types/oid-time) types/oid-interval
      :else :none)))

(def ^:private calendar-trunc-units
  #{:millennium :century :decade :year :quarter :month :week :day})

(def ^:private clock-trunc-units
  {:hour java.time.temporal.ChronoUnit/HOURS
   :minute java.time.temporal.ChronoUnit/MINUTES
   :second java.time.temporal.ChronoUnit/SECONDS
   :millisec java.time.temporal.ChronoUnit/MILLIS
   :microsec java.time.temporal.ChronoUnit/MICROS})

(defn- trunc-unit! [field result-oid]
  (let [name (datetime-tokens/ascii-lower (str field))
        [kind unit] (interval-tokens/decode-units name)
        interval-week? (and (= result-oid types/oid-interval) (= unit :week))]
    (if (and (= kind :units)
             (or (clock-trunc-units unit) (and (calendar-trunc-units unit) (not interval-week?))))
      unit
      (let [known? (= kind :units)
            type-name (types/format-type result-oid -1)]
        (throw (errors/pg-error
                (if known? :feature-not-supported :invalid-parameter-value)
                (cond-> {:message (str "unit \"" name "\" not "
                                       (if known? "supported" "recognized") " for type " type-name)}
                  interval-week? (assoc :detail "Months usually have fractional weeks."))))))))

(defn- interval-trunc [unit interval]
  (let [{:keys [year mon mday hour min sec usec]} ((requiring-resolve 'datahike.pg.interval.core/fields) interval)
        year (case unit
               :millennium (* 1000 (quot year 1000))
               :century (* 100 (quot year 100))
               :decade (* 10 (quot year 10))
               year)
        mon (case unit
              (:millennium :century :decade :year) 0
              :quarter (* 3 (quot mon 3))
              mon)
        mday (if (and (calendar-trunc-units unit) (not= unit :day)) 0 mday)
        hour (if (calendar-trunc-units unit) 0 hour)
        min (if (or (calendar-trunc-units unit) (= unit :hour)) 0 min)
        sec (if (#{:second :millisec :microsec} unit) sec 0)
        usec (case unit
               :millisec (* 1000 (quot usec 1000))
               :microsec usec
               0)]
    (@interval-make (+ (* 12 year) mon) mday
                    (+ (* usecs-per-sec (+ (* 3600 hour) (* 60 min) sec)) usec))))

(defn- trunc-wall-clock ^java.time.LocalDateTime [^java.time.LocalDateTime value unit]
  (if-let [precision (clock-trunc-units unit)]
    (.truncatedTo value precision)
    (let [date (.toLocalDate value)
          year (.getYear date)
          month (.getMonthValue date)
          first-day (case unit
                      :day date
                      :week (.minusDays date (dec (.getValue (.getDayOfWeek date))))
                      :month (.withDayOfMonth date 1)
                      :quarter (java.time.LocalDate/of year (inc (* 3 (quot (dec month) 3))) 1)
                      :year (.withDayOfYear date 1)
                      :decade (java.time.LocalDate/of (* 10 (Math/floorDiv (int year) (int 10))) 1 1)
                      ;; PostgreSQL calendar years have no year zero.
                      (:century :millennium)
                      (let [period (if (= unit :century) 100 1000)]
                        (java.time.LocalDate/of (inc (* period (Math/floorDiv (int (dec year)) (int period))))
                                                1 1)))]
      (.atStartOfDay ^java.time.LocalDate first-day))))

(defn sql-date-trunc
  "Truncate on a wall clock. For timestamptz, keep the source offset
   below a day and resolve the new local offset for calendar units."
  ([source-oid result-oid session field value]
   (sql-date-trunc source-oid result-oid session field value (:time-zone session)))
  ([source-oid result-oid {:keys [time-zone date-style]} field value zone]
   (if (or (sql-null? field) (sql-null? value)
           (and (= result-oid types/oid-timestamptz) (sql-null? zone)))
     :__null__
     (let [value (if (and (nil? source-oid) (string? value))
                   (binding [types/*time-zone* time-zone
                             types/*date-style* date-style]
                     (sql-cast/cast-scalar value "timestamptz" {:explicit? true :prefer-local-datetime? true}))
                   value)
           ;; DecodeTimezoneNameToTz uses the underlying zone of a
           ;; dynamic abbreviation for date_trunc.
           zone (when (= result-oid types/oid-timestamptz)
                  (dissoc (types/resolve-expression-time-zone zone) :abbrev))
           unit (trunc-unit! field result-oid)]
       (cond
         (types/infinite-datetime value) value

         (= result-oid types/oid-interval)
         (interval-trunc unit
                         (if (= source-oid types/oid-time)
                           (@interval-make 0 0 (if (instance? java.time.LocalTime value)
                                                 (quot (.toNanoOfDay ^java.time.LocalTime value) 1000)
                                                 (:usec (datetime-in/time-in value {}))))
                           (@interval-coerce value)))

         (= result-oid types/oid-timestamp)
         (let [wall (trunc-wall-clock (local-date-time value) unit)]
           (shift-timestamp (.toInstant wall java.time.ZoneOffset/UTC) 0)
           wall)

         :else
         (let [instant (if (#{types/oid-timestamp types/oid-date} source-oid)
                         (sql-at-time-zone value time-zone :timestamp)
                         (ts-instant value))
               east (east-at-instant instant zone)
               source-wall (java.time.LocalDateTime/ofInstant
                            (.plusSeconds ^java.time.Instant instant east) java.time.ZoneOffset/UTC)
               wall (trunc-wall-clock source-wall unit)
               target-east (if (calendar-trunc-units unit) (east-at-wall wall zone) east)]
           (.atOffset (shift-timestamp (.toInstant wall java.time.ZoneOffset/UTC) (- target-east))
                      java.time.ZoneOffset/UTC)))))))

(defn sql-extract-date
  "`EXTRACT(field FROM date)` -- extract_date (date.c), which, unlike
   date_part, does not go through timestamp: the time-of-day and zone
   units are 0A000 for a date. date_part('hour', d) still answers 0,
   because date_part has no date variant and casts to timestamp.
   Raised per row, as the C does, so an empty input raises nothing."
  [field v]
  (if (or (sql-null? field) (sql-null? v))
    :__null__
    (let [f (str/lower-case (str/replace (str field) #"^'|'$" ""))
          unit (get extract-units (subs f 0 (min 10 (count f))))]
      (if (contains? #{:hour :minute :second :millisec :microsec :tz :tz-hour :tz-minute} unit)
        (throw (errors/pg-error :feature-not-supported
                                {:message (str "unit \"" f "\" not supported for type date")}))
        (sql-extract field v)))))

(defn- sql-extract*
  [f v zone]
  (let [zdt (cond-> (->zdt v)
              (and zone (->zdt v)) (.withZoneSameInstant ^java.time.ZoneId zone))]
    (if (nil? zdt)
      :__null__
      (let [offset (.getTotalSeconds (.getOffset ^java.time.ZonedDateTime zdt))
            n (case f
                ;; The zone's offset, in seconds east -- for a timestamptz
                ;; only, where the zone is the session's.
                "timezone"                offset
                "timezone_hour"           (quot offset 3600)
                "timezone_minute"         (quot (rem offset 3600) 60)
                ("year" "years" "y")      (.getYear zdt)
                ("month" "months" "mon")  (.getMonthValue zdt)
                ("day" "days" "d")        (.getDayOfMonth zdt)
                ("hour" "hours" "h")      (.getHour zdt)
                ("minute" "minutes" "min") (.getMinute zdt)
                "second"                  (+ (.getSecond zdt)
                                             (/ (double (.getNano zdt)) 1e9))
                "milliseconds"            (+ (* 1000.0 (.getSecond zdt))
                                             (/ (double (.getNano zdt)) 1e6))
                "microseconds"            (+ (* 1000000.0 (.getSecond zdt))
                                             (/ (double (.getNano zdt)) 1e3))
                "quarter"                 (inc (quot (dec (.getMonthValue zdt)) 3))
                  ;; PostgreSQL's dow is 0=Sunday; java.time is 1=Monday..7=Sunday.
                "dow"                     (mod (.getValue (.getDayOfWeek zdt)) 7)
                "isodow"                  (.getValue (.getDayOfWeek zdt))
                "doy"                     (.getDayOfYear zdt)
                "epoch"                   (+ (double (.toEpochSecond zdt))
                                             (/ (double (.getNano zdt)) 1e9))
                "week"                    (.get zdt (.weekOfWeekBasedYear
                                                     java.time.temporal.WeekFields/ISO))
                "isoyear"                 (.get zdt (.weekBasedYear
                                                     java.time.temporal.WeekFields/ISO))
                "decade"                  (quot (.getYear zdt) 10)
                "century"                 (quot (+ (.getYear zdt) 99) 100)
                "millennium"              (quot (+ (.getYear zdt) 999) 1000)
                (throw (ex-info (str "unit \"" f "\" not recognized")
                                {:error :invalid-parameter-value
                                 :message (str "unit \"" f "\" not recognized")})))
          ;; PostgreSQL's scale per field, not the double's own: the
          ;; sub-second fields go through `int64_div_fast_to_numeric`
          ;; with a FIXED scale (timestamp.c) -- 6 for `second` and
          ;; `epoch`, 3 for `milliseconds` -- and `microseconds` is an
          ;; integer. `BigDecimal/valueOf` on a double gave the
          ;; shortest representation instead: `946684800.5` where
          ;; PostgreSQL writes `946684800.500000`, and `500000.0` for a
          ;; whole number of microseconds.
            scale (case f
                    ("second" "seconds" "sec" "epoch") 6
                    "milliseconds" 3
                    0)]
        (-> (if (integer? n)
              (java.math.BigDecimal/valueOf (long n))
              (java.math.BigDecimal/valueOf (double n)))
            (.setScale (int scale) java.math.RoundingMode/HALF_UP))))))

(defn sql-substring
  "PostgreSQL's `substring(str, start [, len])` (text_substring in
   varlena.c). Positions are 1-based, and a range reaching outside the
   string is CLAMPED rather than an error: `substring('abc', 0, 2)` is
   'a', because the window covers positions 0 and 1 and only position 1
   exists. A negative length IS an error.

   NULL in, NULL out -- the `:__null__` sentinel would otherwise reach
   `subs` and raise a raw ClassCastException on the Keyword."
  ([s start] (sql-substring s start ::to-end))
  ([s start length]
   (let [to-end? (= length ::to-end)
         len (when-not to-end? length)]
     (if (or (sql-null? s) (sql-null? start) (and (not to-end?) (sql-null? len)))
       :__null__
     ;; `substring(string FROM pattern)` is the SQL-standard REGEX form
     ;; and shares its spelling with the numeric one -- the second
     ;; argument decides which. It reached `(long start)` on the pattern
     ;; and raised a raw ClassCastException at the client, which is both
     ;; a missing function and an internal error escaping as one.
       (if (and (string? start) (nil? len))
         (let [^java.util.regex.Matcher m (.matcher (re-compile start nil) (str s))]
           (if-not (.find m)
             :__null__
           ;; PostgreSQL returns the first parenthesised subexpression
           ;; when the pattern has one, and the whole match otherwise.
           ;; A pattern that HAS a group whose text did not participate
           ;; in the match -- `substring('foo' from 'foo(bar)?')` --
           ;; is NULL, not the whole match: the presence of the
           ;; parentheses decides what is returned, and whether they
           ;; matched decides whether there is anything to return.
           ;; PostgreSQL's own `strings` test covers exactly this.
             (if (pos? (.groupCount m))
               (or (.group m 1) :__null__)
               (.group m))))
         (if (pg-bits/pg-bit? s)
           (if (some? len)
             (pg-bits/substring-bits s start len)
             (pg-bits/substring-bits s start))
           (let [^String st (pg-str s)
                 n (.length st)
                 start (long start)
                 _ (when (and len (neg? (long len)))
                     (throw (ex-info "negative substring length not allowed"
                                     {:sqlstate "22011"})))
             ;; Half-open window [start, start+len) in 1-based positions.
                 to (if len (+ start (long len)) (inc n))
                 lo (max 1 start)
                 hi (min (inc n) to)]
             (if (<= hi lo) "" (subs st (dec lo) (dec hi))))))))))

(defn null-safe-order-cmp
  "Row comparator for the server-side ORDER BY fallback. `sql-order-by`
   is a flat [col-idx dir nulls col-idx dir nulls …] spec; nil and the
   :__null__ sentinel both mean SQL NULL.

   `nulls` is :first, :last, or nil for PostgreSQL's default — which is
   NULLS LAST for ASC and NULLS FIRST for DESC, i.e. NULL sorts as the
   largest value."
  [sql-order-by]
  (fn [a b]
    (let [av (if (sequential? a) a [a])
          bv (if (sequential? b) b [b])]
      (loop [specs (partition 3 sql-order-by)]
        (if-let [[idx dir nulls] (first specs)]
          (let [va (nth av idx nil)
                vb (nth bv idx nil)
                a-null? (or (nil? va) (= :__null__ va))
                b-null? (or (nil? vb) (= :__null__ vb))
                ;; Explicit NULLS FIRST/LAST wins; otherwise the PG default.
                nulls-first? (if nulls (= nulls :first) (= dir :desc))
                c (cond
                    (and a-null? b-null?) 0
                    a-null? (if nulls-first? -1 1)
                    b-null? (if nulls-first? 1 -1)
                    ;; fns/order-cmp, not `compare`: Clojure's compares
                    ;; NaN EQUAL to everything, so a NaN in the sort key
                    ;; left the result silently unsorted -- and a
                    ;; non-transitive comparator can make TimSort raise
                    ;; outright. PostgreSQL sorts NaN above every
                    ;; non-NaN.
                    :else (if (= dir :desc)
                            (order-cmp vb va)
                            (order-cmp va vb)))]
            (if (zero? c)
              (recur (rest specs))
              c))
          0)))))

(defn sql-position
  "1-based position of `substring` in `string`, 0 if not found.

   Argument order is PostgreSQL's textpos(str, search_str) -- the STRING
   first. The `position(sub IN str)` syntax reads the other way round, but
   gram.y swaps the operands before they reach the function, so the SQL
   form is handled at the call site (see translate-function-call)."
  [string substring]
  (if (and (pg-bits/pg-bit? string) (pg-bits/pg-bit? substring))
    (pg-bits/position-bits string substring)
    (let [idx (.indexOf (str string) (str substring))]
      (if (neg? idx) 0 (inc idx)))))

;; ---------------------------------------------------------------------------
;; PostgreSQL catalog function stubs
;; Minimal implementations for ORM/driver/tool compatibility.

(defn pg-table-is-visible
  "Stub: always returns true (all tables are visible in the default schema)."
  [_oid] true)

;; The other `pg_*_is_visible` predicates: psql's `\df`, `\da`, `\dT`,
;; `\dF`, `\dD` all gate their list queries on these. We don't model
;; per-namespace visibility (everything lives in `public`), so they
;; mirror pg_table_is_visible's stub.
(defn pg-is-in-recovery
  "PostgreSQL `pg_is_in_recovery()` — true on a standby still replaying
   WAL. We are never a standby, so this is always false.

   Worth having for one specific reason: it is the FIRST query real
   `pg_dump` sends, so without it pg_dump aborts before doing anything
   at all. Our own dump command is unaffected — this is about the
   standard client tool being able to talk to us."
  [] false)

(defn acldefault
  "PostgreSQL `acldefault(type, ownerId)` — the built-in default access
   privileges for an object kind. We have no privilege system, so this
   answers SQL NULL, which pg_dump reads as \"ACLs are default\" and so
   emits no GRANT/REVOKE statements.

   Returning NULL rather than a synthesised aclitem[] is deliberate: a
   fabricated ACL would have to be kept in step with a privilege model
   we do not have, and pg_dump compares it against the object's own
   (also absent) acl column."
  [& _] :__null__)

(def pg-function-is-visible (constantly true))
(def pg-type-is-visible (constantly true))
(def pg-namespace-is-visible (constantly true))
(def pg-ts-config-is-visible (constantly true))
(def pg-operator-is-visible (constantly true))
(def pg-conversion-is-visible (constantly true))

;; Function-introspection stubs. psql `\df` / `\sf` / `\df+` issue
;; these against pg_proc. We don't surface user-defined fns yet, so
;; they return empty strings — psql renders an empty cell rather than
;; failing.
(def pg-get-function-arguments (constantly ""))
(def pg-get-function-result    (constantly ""))
(def pg-get-functiondef        (constantly ""))
(def pg-get-function-identity-arguments (constantly ""))

;; Size functions. psql `\d+` / `\dt+` show "Size" via
;; `pg_size_pretty(pg_table_size(c.oid))`. We don't track on-disk
;; size for Datahike-backed tables; report 0 with a human-formatted
;; pretty-print so the cell isn't blank.
(def pg-table-size      (constantly 0))
(def pg-relation-size   (constantly 0))
(def pg-indexes-size    (constantly 0))
(def pg-database-size   (constantly 0))
(def pg-total-relation-size (constantly 0))

(defn pg-size-pretty
  "Format a byte count as PG's pretty string ('1024 bytes', '12 kB',
   '5 MB'). Mirrors `pg_size_pretty` in src/backend/utils/adt/dbsize.c."
  [bytes]
  (let [n (long (or bytes 0))]
    (cond
      (< n 10240)              (str n " bytes")
      (< n (* 10240 1024))     (str (long (/ (+ n 512) 1024)) " kB")
      (< n (* 10240 1024 1024)) (str (long (/ (+ n (* 512 1024)) (* 1024 1024))) " MB")
      :else                    (str (long (/ (+ n (* 512 1024 1024)) (* 1024 1024 1024))) " GB"))))

;; Encoding/locale stubs. psql `\l` shows server encoding via
;; `pg_encoding_to_char(d.encoding)`. We're always UTF8 — no other
;; encoding is meaningful for in-memory Datahike.
(def pg-encoding-to-char (constantly "UTF8"))

;; Object-definition reconstructors. psql `\d <table>`, `\d+`, `\dY`
;; query these against pg_statistic_ext, pg_partitioned_table,
;; pg_view, pg_trigger, pg_rewrite. We don't track any of these
;; entities, so reconstruct returns nil — psql renders no row /
;; "(none)" / blank.
(def pg-get-statisticsobjdef        (constantly :__null__))
(def pg-get-statisticsobjdef-columns (constantly :__null__))
(def pg-get-statisticsobjdef-expressions (constantly :__null__))
(def pg-get-viewdef                 (constantly :__null__))
(def pg-get-triggerdef              (constantly :__null__))
(def pg-get-ruledef                 (constantly :__null__))
(def pg-get-publication-tables      (constantly :__null__))
(def pg-tablespace-location         (constantly :__null__))

;; Publication / replication stubs. psql `\d <table>` (12+) probes
;; pg_relation_is_publishable to render the "Publications" footer.
;; We don't model logical replication; everything is publishable but
;; nothing is published.
(def pg-relation-is-publishable     (constantly true))
(def pg-get-replica-identity-index  (constantly :__null__))
(def pg-get-replica-identity        (constantly "d"))

(defn pg-format-type
  "Convert a type OID + type modifier to a type name string.
   Delegates to the centralized type registry."
  [type-oid _typmod]
  (types/format-type type-oid _typmod))

(defn pg-get-expr
  "Return the expression text as-is (CockroachDB's approach)."
  ([expr-text _relation-oid] (str expr-text))
  ([expr-text _relation-oid _pretty?] (str expr-text)))

;; ---------------------------------------------------------------------------
;; Lookup tables used by translate-*.
;; Aggregate symbols name `datahike.pg.query-fns/filter-*`, aliases of the
;; functions above: that namespace is the allow-list a query may call.

(def sql-aggregate->datalog
  "Map SQL aggregate function names (lowercased) to Datalog aggregate
   symbols. SUM/AVG/MIN/MAX route to our `filter-*` variants so they
   skip the `:__null__` sentinel that col-var! emits for missing
   attribute values — Datahike's raw `sum`/`avg` would throw trying
   `(+ :__null__ 0)`, and raw `min`/`max` would mis-order a keyword
   against a number.

   COUNT(*) is handled specially in translate-select (counts entities,
   always produces a long). COUNT(col) / COUNT(DISTINCT col) route to
   `filter-count` / `filter-count-distinct` which skip NULLs per SQL
   spec (PG: 'count(expression) returns the number of non-null input
   rows')."
  {"count"          'datahike.pg.query-fns/filter-count
   "bool_and"       'datahike.pg.query-fns/filter-bool-and
   "every"          'datahike.pg.query-fns/filter-bool-and
   "bool_or"        'datahike.pg.query-fns/filter-bool-or
   "sum"            'datahike.pg.query-fns/filter-sum
   "avg"            'datahike.pg.query-fns/filter-avg
   "min"            'datahike.pg.query-fns/filter-min
   "max"            'datahike.pg.query-fns/filter-max
   "count_distinct" 'datahike.pg.query-fns/filter-count-distinct
   "stddev"         'datahike.pg.query-fns/filter-stddev-samp
   "stddev_samp"    'datahike.pg.query-fns/filter-stddev-samp
   ;; NOT Datalog's raw `stddev`/`variance`: those cast every element to
   ;; Number, so a group containing a NULL -- which arrives as the
   ;; `:__null__` sentinel -- died with "class clojure.lang.Keyword cannot
   ;; be cast to class java.lang.Number".
   "stddev_pop"     'datahike.pg.query-fns/filter-stddev-pop
   "variance"       'datahike.pg.query-fns/filter-variance-samp
   "var_samp"       'datahike.pg.query-fns/filter-variance-samp
   "var_pop"        'datahike.pg.query-fns/filter-variance-pop
   "median"         'median
   "corr"           'datahike.pg.query-fns/filter-corr
   "string_agg"     'datahike.pg.query-fns/filter-string-agg
   "jsonb_object_agg" 'datahike.pg.query-fns/filter-jsonb-object-agg
   "json_object_agg"  'datahike.pg.query-fns/filter-json-object-agg
   "array_agg"      'datahike.pg.query-fns/filter-array-agg
   "jsonb_agg"      'datahike.pg.query-fns/filter-jsonb-agg
   ;; json_agg is NOT jsonb_agg: an aggregated composite keeps its field
   ;; order, and a structured element is preceded by a line feed.
   "json_agg"       'datahike.pg.query-fns/filter-json-agg
   ;; Ordered-set aggregates — `WITHIN GROUP (ORDER BY x)` syntax.
   ;; Translator routes them through the pair-aggregate path (like
   ;; corr) since the percentile fraction is a constant alongside
   ;; the per-row value, and Datalog aggregates take a single coll.
   "percentile_cont" 'datahike.pg.query-fns/filter-percentile-cont
   "percentile_disc" 'datahike.pg.query-fns/filter-percentile-disc
   "mode"            'datahike.pg.query-fns/filter-mode})

(defn aggregate-function? [^String fname]
  (contains? sql-aggregate->datalog (str/lower-case fname)))

;; ---------------------------------------------------------------------------
;; numeric transcendentals
;;
;; PostgreSQL has BOTH a float8 and a numeric overload of sqrt / exp / ln
;; / log / log10 / power, and resolution picks the numeric one whenever
;; an argument is numeric. We answered float8 for all six, wrong in two
;; ways at once: the reported type, and the precision -- `2.0 ^ 10` is
;; 1024.0000000000000 in PostgreSQL, a scale that says how many digits
;; are meaningful, and we answered 1024.
;;
;; The scale is not the operands'. Each function has its own rule in
;; numeric.c, all of the shape "enough digits for NUMERIC_MIN_SIG_DIGITS
;; significant figures, but never fewer than the input already shows".
;; Those rules are ported. The VALUES are computed with BigDecimal at a
;; guard margin and rounded to the rule's scale, rather than porting
;; PostgreSQL's own exp_var/ln_var: agreement is then exact wherever the
;; fuzz reached, and any drift would be in the last digit.

(def ^:private ^:const numeric-max-result-scale 2000)
(defn- clamp-rscale ^long [^long rscale ^long dscale]
  (long (min (max rscale dscale 0) numeric-max-display-scale)))

(defn- sqrt-rscale
  "numeric_sqrt: sqrt roughly halves the weight, so half the digits of
   the integer part are already known."
  ^long [^java.math.BigDecimal a]
  (let [w (long (first (nbase-weight+first a)))
        sweight (if (>= w 0)
                  (+ (quot (* w dec-digits) 2) 1)
                  (- 1 (quot (- 1 (* w dec-digits)) 2)))]
    (clamp-rscale (- numeric-min-sig-digits sweight) (.scale a))))

(defn- exp-rscale
  "numeric_exp: exp(x) has about x*log10(e) integer digits."
  ^long [^java.math.BigDecimal a]
  (let [val (-> (* (.doubleValue a) 0.434294481903252)
                (max (double (- numeric-max-result-scale)))
                (min (double numeric-max-result-scale)))]
    (clamp-rscale (- numeric-min-sig-digits (long val)) (.scale a))))

(defn- result-working-precision
  "Turn PostgreSQL's display scale and an estimated decimal weight into
   BigDecimal significant-digit precision, with `guard` working digits."
  ^long [^long rscale ^double result-weight ^long guard]
  (let [integer-digits (if (and (Double/isFinite result-weight)
                                (pos? result-weight)
                                (<= result-weight numeric-max-integer-digits))
                         (inc (long (Math/floor result-weight)))
                         0)]
    (+ integer-digits rscale guard)))

(defn- nbase-digits+dweight
  "`[digits dweight]` in the form estimate_ln_dweight's far-from-one
   branch is written in: `digits` is the leading base-10000 group, or the
   leading TWO groups combined when the value has a second, and `dweight`
   the decimal exponent that goes with them, so that
   `v ~= digits * 10^dweight`.

   This exists so the estimate never touches `.doubleValue`. `digits` is
   at most 8 decimal digits and `dweight` is an exponent, so
   `log(digits) + dweight*ln(10)` is finite for ANY numeric -- which is
   the whole point (see estimate-ln-dweight).

   Group `idx` covers the decimal exponents 4*idx+3 down to 4*idx, so
   the digit at exponent `x` sits at string index `e - x`. Deriving the
   index from the group's exponent rather than from `idx` directly is
   the part that is easy to get wrong: an earlier version read index
   `e - 4*idx`, which for 1.0e100 ran off the end of \"10\" and gave
   `digits` = 0 -- and `Math/log 0` is -Infinity, which is the very
   thing this function exists to avoid."
  [^java.math.BigDecimal v]
  (let [ds (.toString (.abs (.unscaledValue v)))
        p (count ds)
        e (- p (.scale v) 1)                       ; exponent of the leading digit
        weight (Math/floorDiv (long e) (long dec-digits))
        group (fn [^long idx]
                (let [top (+ (* dec-digits idx) (dec dec-digits)) ; top exponent
                      from (- e top)
                      grab (fn [^long i]
                             (if (and (>= i 0) (< i p)) (.charAt ds (int i)) \0))]
                  (Long/parseLong (apply str (map grab (range from (+ from dec-digits)))))))
        limb0 (group weight)
        ;; PostgreSQL strips trailing zero groups, so a second group
        ;; exists only when some digit falls BELOW the first group.
        lowest (- e (* dec-digits weight))         ; index of limb0's last digit
        second? (some (fn [^long i] (not= \0 (.charAt ds (int i))))
                      (range (inc lowest) p))]
    (if second?
      [(+ (* limb0 nbase) (group (dec weight)))
       (- (* weight dec-digits) dec-digits)]
      [limb0 (* weight dec-digits)])))

(defn- estimate-ln-dweight
  "numeric.c estimate_ln_dweight — the decimal weight of ln(x), which is
   what decides how many digits ln has to produce. Near 1 it uses
   ln(1+x) ~= x, because ln there is small and its weight very negative.

   The far-from-one branch is built from base-10000 GROUPS, as numeric.c
   builds it, and not from `(.doubleValue v)`. That shortcut is what made
   `ln('1.0e400'::numeric)` answer `ERROR:  Value out of range for long:
   Infinity`: 1e400 has no double, so `Math/log` of it was Infinity and
   the `long` cast of `Math/log10` of THAT threw a raw Clojure coercion
   message at the client -- taking every row of the statement with it,
   including the rows whose own logarithms were perfectly representable."
  ^long [^java.math.BigDecimal v]
  (cond
    (not (pos? (.signum v))) 0
    (and (>= (.compareTo v (java.math.BigDecimal. "0.9")) 0)
         (<= (.compareTo v (java.math.BigDecimal. "1.1")) 0))
    (let [x (.subtract v java.math.BigDecimal/ONE)]
      (if (zero? (.signum x))
        0
        (let [[w f] (nbase-weight+first x)]
          (+ (* (long w) dec-digits) (long (Math/log10 (double f)))))))
    :else
    (let [[digits dweight] (nbase-digits+dweight v)
          ln-var (+ (Math/log (double digits)) (* (double dweight) 2.302585092994046))]
      (if (zero? ln-var) 0 (long (Math/log10 (Math/abs ln-var)))))))

(defn- ln-rscale ^long [^java.math.BigDecimal a]
  (clamp-rscale (- numeric-min-sig-digits (estimate-ln-dweight a)) (.scale a)))

(defn- bd-ln
  "ln to `prec` significant digits -- numeric.c's `ln_var`. Reduce x into
   (0.9, 1.1) by repeated sqrt, doubling a factor each time, then sum the
   Taylor series for 0.5*ln((1+z)/(1-z)) = atanh(z) with
   z = (x-1)/(x+1), and multiply back by 2^(nsqrt+1).

   The reduction used to be x = m*10^k with m in [1,10), finished with
   `k * ln(10)` where ln(10) was a HARD-CODED 160-digit string. Two
   ceilings came from that, and both showed up in `numeric_big.sql`:

   - no answer could be accurate past the constant's length. Our
     800-decimal `LN(ABS(val))` and PostgreSQL's agreed for about 160
     significant digits and then parted company -- not a rounding
     difference, the constant simply ran out.
   - with m in [1,10), z reaches 0.818, so z^2 ~ 0.67 and each term buys
     only ~0.17 decimal digits: around 4700 terms for 800 digits, which
     the loop's `n > 2000` guard silently truncated.

   The sqrt reduction needs no constant at all, and leaves |z| < 0.053,
   where a term buys ~2.5 digits -- a few hundred for 800 decimals."
  ^java.math.BigDecimal [^java.math.BigDecimal x ^long prec]
  (let [mc (java.math.MathContext. (int (+ prec 15)))
        p09 (java.math.BigDecimal. "0.9")
        p11 (java.math.BigDecimal. "1.1")
        ^java.math.BigDecimal two (java.math.BigDecimal/valueOf 2)
        ;; Each sqrt moves x toward 1 from whichever side it is on, so
        ;; this terminates for any positive x.
        [^java.math.BigDecimal xr nsqrt]
        (loop [^java.math.BigDecimal v x, n 0]
          (if (or (<= (.compareTo v p09) 0) (>= (.compareTo v p11) 0))
            (recur (.sqrt v mc) (inc n))
            [v n]))
        y (.divide (.subtract xr java.math.BigDecimal/ONE)
                   (.add xr java.math.BigDecimal/ONE) mc)
        y2 (.multiply y y mc)
        eps (.movePointLeft java.math.BigDecimal/ONE (int (+ prec 12)))
        ^java.math.BigDecimal series
        (loop [^java.math.BigDecimal acc y
               ^java.math.BigDecimal pow (.multiply y y2 mc)
               k 1]
          (if (< (.compareTo (.abs pow) eps) 0)
            acc
            (recur (.add acc (.divide pow (java.math.BigDecimal/valueOf
                                           (inc (* 2 k)))
                                      mc)
                         mc)
                   (.multiply pow y2 mc)
                   (inc k))))]
    ;; 2 for the atanh identity, and one doubling per sqrt taken.
    (.multiply series (.pow two (int (inc nsqrt))) mc)))

(defn- bd-exp
  "exp to `prec` significant digits. Halve the argument until the
   Maclaurin series converges quickly, then square back."
  ^java.math.BigDecimal [^java.math.BigDecimal x ^long prec]
  (let [mc (java.math.MathContext. (int (+ prec 15)))
        mag (Math/abs (.doubleValue x))
        halvings (long (max 0 (+ 4 (if (< mag 1.0) 0 (Math/ceil (/ (Math/log mag) (Math/log 2.0)))))))
        xr (.divide x (.pow (java.math.BigDecimal/valueOf 2) (int halvings)) mc)
        eps (.movePointLeft java.math.BigDecimal/ONE (int (+ prec 12)))
        s (loop [n 1 term java.math.BigDecimal/ONE acc java.math.BigDecimal/ONE]
            (if (or (> n 2000) (< (.compareTo (.abs term) eps) 0))
              acc
              (let [t (.divide (.multiply term xr mc) (java.math.BigDecimal/valueOf n) mc)]
                (recur (inc n) t (.add acc t mc)))))]
    (loop [i 0 ^java.math.BigDecimal v s]
      (if (>= i halvings) v (recur (inc i) (.multiply v v mc))))))

;; The numeric overloads. Dispatch is on the ARGUMENT's runtime class,
;; which mirrors PostgreSQL's function resolution: a numeric argument
;; selects the numeric candidate, anything else stays float8. Decimal
;; literals already arrive as BigDecimal, so `sqrt(2.0)` reaches here as
;; one and `sqrt(2)` does not.

(def ^:private session-prng
  "Per-process PRNG cell. PostgreSQL keeps one per SESSION; a single
   server process here shares one, which is the same thing for the
   single-connection case the differential exercises and is noted as a
   limitation for concurrent sessions."
  (delay (datahike.pg.prng/make-session-state)))

(defn sql-random
  "random() -- pg_prng_double over the session PRNG."
  []
  (datahike.pg.prng/draw-double! @session-prng))

(defn sql-setseed
  "setseed(x). PostgreSQL restricts the argument to [-1,1] and rejects
   NaN, then seeds via pg_prng_fseed."
  [x]
  (let [d (double x)]
    (when (or (Double/isNaN d) (< d -1.0) (> d 1.0))
      (throw (errors/pg-error
              :invalid-parameter-value
              {:message (str "setseed parameter " (types/float->pg-text d false)
                             " is out of allowed range [-1,1]")})))
    (datahike.pg.prng/set-seed! @session-prng d)
    ;; "" and not nil: a datalog function binding that yields nil FILTERS
    ;; the row, so `SELECT setseed(0.5)` came back with no rows at all.
    ;; PostgreSQL's void renders as one empty row.
    ""))

(defn sql-random-normal
  "random_normal(mean, stddev) -- Box-Muller over the same stream, as
   pg_prng_double_normal does."
  ([] (sql-random-normal 0.0 1.0))
  ([mean] (sql-random-normal mean 1.0))
  ([mean stddev]
   (let [u1 (max 1.0e-300 (sql-random))
         u2 (sql-random)
         z (* (Math/sqrt (* -2.0 (Math/log u1))) (Math/cos (* 2.0 Math/PI u2)))]
     (+ (double mean) (* (double stddev) z)))))

(defn sql-random-range
  "random(lo, hi) -- uniform over the CLOSED integer range."
  [lo hi]
  (let [l (long lo) h (long hi)]
    (when (> l h)
      (throw (errors/pg-error :invalid-parameter-value
                              {:message "lower bound must be less than or equal to upper bound"})))
    (+ l (long (Math/floor (* (sql-random) (double (inc (- h l)))))))))

(defn- throw-logarithm-error [msg]
  (throw (errors/pg-error :invalid-argument-for-logarithm {:message msg})))

(defn- num-arg? [x]
  (or (decimal? x) (numspecial? x)))

(defn- numeric-double-result
  "Carry a double computation back through NUMERIC's runtime type."
  [^double d]
  (or (types/double->numeric-special d)
      (.stripTrailingZeros (java.math.BigDecimal/valueOf d))))

(defn- numeric-special-unary [f x]
  (numeric-double-result (double (f (->num-double x)))))

(declare numeric-power numeric-log)

(defn- numeric-integral?
  "PostgreSQL's numeric_is_integral for the finite values represented here.
   Infinity is treated as integral by numeric_power's special-value rules;
   NaN is handled before this predicate is reached."
  [x]
  (or (and (numspecial? x) (not= :nan (:kind x)))
      (and (number? x)
           (<= (.scale (.stripTrailingZeros (bigdec x))) 0))))

(defn- numeric-sign ^long [x]
  (if (numspecial? x)
    (case (:kind x) :inf 1 :-inf -1 :nan 0)
    (long (.signum (bigdec x)))))

(defn- numeric-special-power
  "numeric_power's POSIX special-value table from PostgreSQL numeric.c.

   Java's Math/pow is close, but differs at the identities PostgreSQL
   deliberately handles before invoking its finite power algorithm:
   NaN^0, 1^NaN, and (-1)^+/-Infinity are all 1."
  [base exponent]
  (cond
    (and (numspecial? base) (= :nan (:kind base)))
    (if (and (not (numspecial? exponent)) (zero? (numeric-sign exponent)))
      java.math.BigDecimal/ONE
      types/nan-numeric)

    (and (numspecial? exponent) (= :nan (:kind exponent)))
    (if (and (not (numspecial? base)) (zero? (.compareTo (bigdec base) java.math.BigDecimal/ONE)))
      java.math.BigDecimal/ONE
      types/nan-numeric)

    :else
    (let [sign-base (numeric-sign base)
          sign-exp (numeric-sign exponent)]
      (cond
        (and (zero? sign-base) (neg? sign-exp))
        (throw-power-domain "zero raised to a negative power is undefined")

        (and (neg? sign-base) (not (numeric-integral? exponent)))
        (throw-power-domain
         "a negative number raised to a non-integer power yields a complex result")

        (and (not (numspecial? base))
             (zero? (.compareTo (bigdec base) java.math.BigDecimal/ONE)))
        java.math.BigDecimal/ONE

        (zero? sign-exp) java.math.BigDecimal/ONE
        (and (zero? sign-base) (pos? sign-exp)) java.math.BigDecimal/ZERO

        (numspecial? exponent)
        (let [abs-base-compare
              (if (numspecial? base)
                1
                (.compareTo (.abs (bigdec base)) java.math.BigDecimal/ONE))]
          (cond
            (zero? abs-base-compare) java.math.BigDecimal/ONE
            (= (pos? abs-base-compare) (pos? sign-exp)) types/inf-numeric
            :else java.math.BigDecimal/ZERO))

        (= :inf (:kind base))
        (if (pos? sign-exp) types/inf-numeric java.math.BigDecimal/ZERO)

        ;; Only -Infinity with a finite, non-zero integral exponent remains.
        (neg? sign-exp) java.math.BigDecimal/ZERO
        (.testBit (.toBigIntegerExact (bigdec exponent)) 0) types/-inf-numeric
        :else types/inf-numeric))))

(defn sql-power-op
  "The `^` operator. PostgreSQL resolves it to numeric_power whenever an
   operand is numeric, exactly as the power() function does -- so
   `2.0 ^ 10` is 1024.0000000000000, not 1024."
  [b e]
  (cond
    (or (numspecial? b) (numspecial? e))
    (numeric-special-power b e)
    (or (decimal? b) (decimal? e)) (numeric-power (bigdec b) (bigdec e))
    :else (sql-power b e)))

(defn sql-log2
  "log(base, x). PostgreSQL has only a NUMERIC two-argument log -- there
   is no float8 overload -- so both arguments coerce and the result is
   numeric even for `log(2,64)`."
  [b x]
  (if (or (numspecial? b) (numspecial? x))
    (numeric-double-result (sql-log (->num-double b) (->num-double x)))
    (numeric-log (bigdec b) (bigdec x))))

(defn- numeric-sqrt ^java.math.BigDecimal [^java.math.BigDecimal a]
  (when (neg? (.signum a))
    (throw (errors/pg-error :invalid-argument-for-power-function
                            {:message "cannot take square root of a negative number"})))
  ;; Result scale is independent of working precision. Using rs+20 as a
  ;; MathContext precision loses guard digits when the result has a large
  ;; integer part; bd-sqrt accounts for the input precision before applying
  ;; PostgreSQL's final HALF_UP rounding at rs.
  (bd-sqrt a (sqrt-rscale a)))

(defn- numeric-exp ^java.math.BigDecimal [^java.math.BigDecimal a]
  ;; exp_var's range guard, which we did not have: an argument at or
  ;; past NUMERIC_MAX_RESULT_SCALE * 3 overflows if positive and
  ;; underflows to zero if negative. `exp(6000::numeric)` answered a
  ;; 2609-digit number where PostgreSQL raises 22003 -- a number no
  ;; `numeric` can hold, handed to the client as if it could.
  (let [val (.doubleValue a)
        rs (exp-rscale a)]
    (if (>= (Math/abs val) (* numeric-max-result-scale 3))
      (if (pos? val)
        (throw (errors/pg-error :numeric-value-out-of-range
                                {:message "value overflows numeric format"}))
        (.setScale java.math.BigDecimal/ZERO (int rs)))
      (let [result-weight (* val 0.434294481903252)
            p (result-working-precision rs result-weight 20)
            ^java.math.BigDecimal result (bd-exp a p)]
        (.setScale result (int rs) java.math.RoundingMode/HALF_UP)))))

(defn- numeric-ln ^java.math.BigDecimal [^java.math.BigDecimal a]
  (cond
    (zero? (.signum a)) (throw-logarithm-error "cannot take logarithm of zero")
    (neg? (.signum a)) (throw-logarithm-error "cannot take logarithm of a negative number"))
  (let [rs (ln-rscale a)
        ^java.math.BigDecimal result (bd-ln a (+ rs 20))]
    (.setScale result (int rs) java.math.RoundingMode/HALF_UP)))

(defn- numeric-log
  "log(base, x) — numeric_log. Computed as ln(x)/ln(base) at a guard
   margin; the result scale follows the same MIN_SIG_DIGITS rule."
  ^java.math.BigDecimal [^java.math.BigDecimal base ^java.math.BigDecimal x]
  ;; 2201E, not the generic 22003 -- and the message names whichever
  ;; operand is at fault, which is the BASE for log(0, 10).
  (let [bad (cond (not (pos? (.signum base))) base
                  (not (pos? (.signum x)))    x
                  :else nil)]
    (when bad
      (throw-logarithm-error (if (zero? (.signum bad))
                               "cannot take logarithm of zero"
                               "cannot take logarithm of a negative number"))))
  (let [base-weight (estimate-ln-dweight base)
        num-weight (estimate-ln-dweight x)
        result-weight (- num-weight base-weight)
        ;; numeric.c log_var: unlike ln(), the result's scale depends on
        ;; BOTH inputs and on the estimated weight of the quotient.
        rs (clamp-rscale (- numeric-min-sig-digits result-weight)
                         (max (.scale base) (.scale x)))
        base-rscale (max 0 (+ rs result-weight (- base-weight) 8))
        num-rscale (max 0 (+ rs result-weight (- num-weight) 8))
        precision-for-rscale (fn [rscale dweight]
                               (max 1 (+ rscale (max 0 (inc dweight)))))
        base-precision (precision-for-rscale base-rscale base-weight)
        num-precision (precision-for-rscale num-rscale num-weight)
        result-precision (+ (precision-for-rscale rs result-weight) 8)
        mc (java.math.MathContext. (int result-precision))
        ^java.math.BigDecimal lb (bd-ln base base-precision)
        ^java.math.BigDecimal lx (bd-ln x num-precision)]
    (when (zero? (.signum lb)) (throw-division-by-zero))
    (.setScale (.divide lx lb mc)
               (int rs) java.math.RoundingMode/HALF_UP)))

(defn- power-rscale
  "numeric.c power_var_int: the result's decimal weight is about
   exp * log10(base), and MIN_SIG_DIGITS beyond that is what matters."
  ^long [^java.math.BigDecimal base ^java.math.BigDecimal e]
  (let [bd (Math/abs (.doubleValue base))
        f (if (zero? bd) 0.0 (* (.doubleValue e) (Math/log10 bd)))
        f (-> f (max (double (- numeric-max-result-scale)))
              (min (double numeric-max-result-scale)))]
    (clamp-rscale (- numeric-min-sig-digits (long f))
                  (max (.scale base) (.scale e)))))

(defn- power-result-weight
  "Approximate log10(abs(base)^exponent) without narrowing BASE to double.
   The near-one case is why this uses the BigDecimal ln implementation:
   PostgreSQL's regression suite raises (1 - 1.5e-1000) to a huge power,
  which becomes exactly 1.0 as a double even though its logarithm matters."
  ^double [^java.math.BigDecimal base ^java.math.BigDecimal exponent]
  (let [abs-base (.abs base)
        base-double (.doubleValue abs-base)
        exponent-double (.doubleValue exponent)]
    (if (and (= 1.0 base-double)
             (not (zero? (.compareTo abs-base java.math.BigDecimal/ONE))))
      (let [mc (java.math.MathContext. 32)
            ln-product (.multiply exponent (bd-ln abs-base 32) mc)]
        (* (.doubleValue ln-product) 0.434294481903252))
      (* exponent-double (Math/log10 base-double)))))

(defn- numeric-power ^java.math.BigDecimal [^java.math.BigDecimal base ^java.math.BigDecimal e]
  (cond
    (and (zero? (.signum base)) (neg? (.signum e)))
    (throw (errors/pg-error :invalid-argument-for-power-function
                            {:message "zero raised to a negative power is undefined"}))
    (and (neg? (.signum base))
         (not (zero? (.compareTo (.stripTrailingZeros e)
                                 (.setScale (.stripTrailingZeros e) 0 java.math.RoundingMode/DOWN)))))
    (throw (errors/pg-error
            :invalid-argument-for-power-function
            {:message "a negative number raised to a non-integer power yields a complex result"})))
  (let [abs-base (.abs base)
        base-is-one? (zero? (.compareTo abs-base java.math.BigDecimal/ONE))
        result-weight (when-not (or (zero? (.signum base)) base-is-one?)
                        (power-result-weight base e))
        rs (if base-is-one?
             (clamp-rscale numeric-min-sig-digits (max (.scale base) (.scale e)))
             (power-rscale base e))
        ;; MathContext precision counts all significant digits, not just
        ;; digits after the decimal point.  PostgreSQL's rscale tells us the
        ;; latter, so retain the estimated integer part as well.  Omitting it
        ;; rounded 1.2^345 after 26 significant digits and filled the rest
        ;; with zeroes.
        p (result-working-precision rs (double (or result-weight 0.0)) 25)
        mc (java.math.MathContext. (int p))]
    (cond
      (zero? (.signum base))
      (.setScale (if (zero? (.signum e)) java.math.BigDecimal/ONE java.math.BigDecimal/ZERO)
                 (int rs) java.math.RoundingMode/HALF_UP)
      base-is-one?
      (.setScale (if (and (neg? (.signum base))
                          (.testBit (.toBigIntegerExact e) 0))
                   (.negate java.math.BigDecimal/ONE)
                   java.math.BigDecimal/ONE)
                 (int rs) java.math.RoundingMode/UNNECESSARY)
      (> result-weight numeric-max-integer-digits)
      (throw-out-of-range "value overflows numeric format")
      (< (inc result-weight) (- numeric-max-display-scale))
      (.setScale java.math.BigDecimal/ZERO (int numeric-max-display-scale))
      ;; integer exponent within int range: exact repeated multiplication,
      ;; which also handles a negative base
      (and (zero? (.scale (.stripTrailingZeros e)))
           (< (Math/abs (.doubleValue e)) 1.0e9))
      (let [n (.intValueExact (.toBigIntegerExact (.stripTrailingZeros e)))
            ^java.math.BigDecimal v
            (if (neg? n)
              (.divide java.math.BigDecimal/ONE (.pow base (- n) mc) mc)
              (.pow base n mc))]
        (.setScale v (int rs) java.math.RoundingMode/HALF_UP))
      ;; Through exp(e * ln|base|). A negative base got here only with
      ;; an integral exponent (the complex case raised above), so its
      ;; sign is the exponent's parity -- as numeric.c's power_var takes
      ;; the absolute value and negates for an odd exponent. ln of the
      ;; negative base itself raised an ArithmeticException.
      :else
      (let [^java.math.BigDecimal ln-base (bd-ln abs-base p)
            ^java.math.BigDecimal exponent (.multiply e ln-base mc)
            ^java.math.BigDecimal result (bd-exp exponent p)
            ^java.math.BigDecimal result (if (and (neg? (.signum base))
                                                  (.testBit (.toBigIntegerExact (.stripTrailingZeros e)) 0))
                                           (.negate result)
                                           result)]
        (.setScale result (int rs) java.math.RoundingMode/HALF_UP)))))

;; ---------------------------------------------------------------------------
;; Degree trigonometry — ported from PostgreSQL's float.c, NOT derived
;;
;; These are NOT `sin(x * pi/180)`. PostgreSQL divides through by the
;; function's own value at a reference angle, and that division CANCELS
;; the libm error at the endpoints: `sind(30)` is exactly 0.5, `tand(45)`
;; exactly 1, `asind(0.5)` exactly 30 — on any platform, whatever libm
;; returns. A naive implementation misses every one of those, and they
;; are precisely the values anyone checks.

(def ^:private ^:const radians-per-degree 0.0174532925199432957692)

(def ^:private sin-30 (Math/sin (* 30.0 radians-per-degree)))
(def ^:private one-minus-cos-60 (- 1.0 (Math/cos (* 60.0 radians-per-degree))))
(def ^:private asin-0-5 (Math/asin 0.5))
(def ^:private acos-0-5 (Math/acos 0.5))
(def ^:private atan-1-0 (Math/atan 1.0))

(defn- sind-0-to-30 ^double [^double x]
  (/ (/ (Math/sin (* x radians-per-degree)) sin-30) 2.0))

(defn- cosd-0-to-60 ^double [^double x]
  (- 1.0 (/ (/ (- 1.0 (Math/cos (* x radians-per-degree))) one-minus-cos-60) 2.0)))

(defn- sind-q1 ^double [^double x]
  (if (<= x 30.0) (sind-0-to-30 x) (cosd-0-to-60 (- 90.0 x))))

(defn- cosd-q1 ^double [^double x]
  (if (<= x 60.0) (cosd-0-to-60 x) (sind-0-to-30 (- 90.0 x))))

(def ^:private tan-45 (/ (sind-q1 45.0) (cosd-q1 45.0)))
(def ^:private cot-45 (/ (cosd-q1 45.0) (sind-q1 45.0)))

(defn- asind-q1 ^double [^double x]
  (if (<= x 0.5)
    (* (/ (Math/asin x) asin-0-5) 30.0)
    (- 90.0 (* (/ (Math/acos x) acos-0-5) 60.0))))

(defn- acosd-q1 ^double [^double x]
  (if (<= x 0.5)
    (- 90.0 (* (/ (Math/asin x) asin-0-5) 30.0))
    (* (/ (Math/acos x) acos-0-5) 60.0)))

(defn- degree-reduce
  "PostgreSQL's range reduction to [0,90]: fmod by 360, then reflect.
   `sin-sign?` and `flip-at-90?` select the parity each function needs."
  [^double x sin-sign? flip-at-90?]
  (let [x (rem x 360.0)
        [x sign] (if (< x 0.0) [(- x) (if sin-sign? -1.0 1.0)] [x 1.0])
        [x sign] (if (> x 180.0) [(- 360.0 x) (if sin-sign? (- sign) sign)] [x sign])
        [x sign] (if (> x 90.0)
                   [(- 180.0 x) (if flip-at-90? (- sign) sign)]
                   [x sign])]
    [x sign]))

(defn- deg-guard
  "NaN in, NaN out; an infinite input is 22003 (POSIX, per float.c)."
  [^double x]
  (when (Double/isInfinite x) (throw-out-of-range "input is out of range"))
  x)

(def sql-sind
  (null-safe (fn [x] (let [d (double x)]
                       (if (Double/isNaN d) d
                           (let [[a sign] (degree-reduce (deg-guard d) true false)]
                             (* sign (sind-q1 a))))))))

(def sql-cosd
  (null-safe (fn [x] (let [d (double x)]
                       (if (Double/isNaN d) d
                           (let [[a sign] (degree-reduce (deg-guard d) false true)]
                             (* sign (cosd-q1 a))))))))

(def sql-tand
  (null-safe (fn [x] (let [d (double x)]
                       (if (Double/isNaN d) d
                           (let [[a sign] (degree-reduce (deg-guard d) true true)
                                 r (* sign (/ (/ (sind-q1 a) (cosd-q1 a)) tan-45))]
                             ;; force -0.0 to 0.0, as dtand does
                             (if (zero? r) 0.0 r)))))))

(def sql-cotd
  (null-safe (fn [x] (let [d (double x)]
                       (if (Double/isNaN d) d
                           (let [[a sign] (degree-reduce (deg-guard d) true true)
                                 r (* sign (/ (/ (cosd-q1 a) (sind-q1 a)) cot-45))]
                             (if (zero? r) 0.0 r)))))))

(def sql-asind
  (null-safe (fn [x] (let [d (double x)]
                       (cond (Double/isNaN d) d
                             (or (< d -1.0) (> d 1.0))
                             (throw-out-of-range "input is out of range")
                             (>= d 0.0) (asind-q1 d)
                             :else (- (asind-q1 (- d))))))))

(def sql-acosd
  (null-safe (fn [x] (let [d (double x)]
                       (cond (Double/isNaN d) d
                             (or (< d -1.0) (> d 1.0))
                             (throw-out-of-range "input is out of range")
                             (>= d 0.0) (acosd-q1 d)
                             :else (+ 90.0 (asind-q1 (- d))))))))

(def sql-atand
  (null-safe (fn [x] (let [d (double x)]
                       (if (Double/isNaN d) d
                           (* (/ (Math/atan d) atan-1-0) 45.0))))))

(def sql-atan2d
  (null-safe (fn [y x] (let [dy (double y) dx (double x)]
                         (if (or (Double/isNaN dy) (Double/isNaN dx)) Double/NaN
                             (* (/ (Math/atan2 dy dx) atan-1-0) 45.0))))))

;; ---------------------------------------------------------------------------
;; erf / erfc — PostgreSQL calls libm; the JDK has no equivalent.
;;
;; Abramowitz & Stegun 7.1.26 is only 1e-7; this is the higher-precision
;; incomplete-gamma style expansion, good to ~1e-15 relative, which is
;; what the differential asserts (15 significant digits, not bit
;; equality — we are matching glibc, not a specification).

(def ^:private ^:const log-sqrt-pi 0.5723649429247001)   ;; ln(Gamma(1/2))

(defn- gamma-p-series
  "Regularized lower incomplete gamma P(a,x) by its series expansion
   (Numerical Recipes gser), iterated to double precision."
  ^double [^double a ^double x]
  (loop [n 1 ap a del (/ 1.0 a) sum (/ 1.0 a)]
    (if (or (> n 300) (< (Math/abs del) (* (Math/abs sum) 1.0e-17)))
      (* sum (Math/exp (+ (- x) (* a (Math/log x)) (- log-sqrt-pi))))
      (let [ap' (+ ap 1.0)
            del' (* del (/ x ap'))]
        (recur (inc n) ap' del' (+ sum del'))))))

(defn- gamma-q-cf
  "Regularized upper incomplete gamma Q(a,x) by continued fraction
   (Numerical Recipes gcf, modified Lentz)."
  ^double [^double a ^double x]
  (let [fpmin 1.0e-300]
    (loop [i 1
           b (+ x 1.0 (- a))
           c (/ 1.0 fpmin)
           d (/ 1.0 (+ x 1.0 (- a)))
           h (/ 1.0 (+ x 1.0 (- a)))]
      (if (> i 300)
        (* h (Math/exp (+ (- x) (* a (Math/log x)) (- log-sqrt-pi))))
        (let [an (* (- i) (- i a))
              b' (+ b 2.0)
              d' (let [v (+ (* an d) b')] (if (< (Math/abs v) fpmin) fpmin v))
              c' (let [v (+ b' (/ an c))] (if (< (Math/abs v) fpmin) fpmin v))
              d'' (/ 1.0 d')
              del (* d'' c')
              h' (* h del)]
          (if (< (Math/abs (- del 1.0)) 1.0e-17)
            (* h' (Math/exp (+ (- x) (* a (Math/log x)) (- log-sqrt-pi))))
            (recur (inc i) b' c' d'' h')))))))

(defn- erf-series
  "erf(x) via the regularized incomplete gamma: erf(x) = P(1/2, x^2) for
   x >= 0. PostgreSQL just calls libm's erf, so this is matching glibc
   rather than a specification -- the differential asserts 15 significant
   digits, not bit equality."
  ^double [^double x]
  (cond
    (zero? x) 0.0
    :else
    (let [ax (Math/abs x)
          x2 (* ax ax)
          e (if (< x2 1.5)
              (gamma-p-series 0.5 x2)
              (- 1.0 (gamma-q-cf 0.5 x2)))]
      (if (neg? x) (- e) e))))

(def sql-erf
  (null-safe (fn [x] (let [d (double x)]
                       (cond (Double/isNaN d) d
                             (Double/isInfinite d) (if (pos? d) 1.0 -1.0)
                             :else (erf-series d))))))

(defn- erfc-series
  "erfc(x) = Q(1/2, x^2) for x >= 0, taken from the upper incomplete
   gamma directly rather than as `1 - erf(x)` -- the subtraction loses
   most of the significant digits once erf(x) approaches 1."
  ^double [^double x]
  (let [ax (Math/abs x)
        x2 (* ax ax)
        q (if (< x2 1.5)
            (- 1.0 (gamma-p-series 0.5 x2))
            (gamma-q-cf 0.5 x2))]
    (if (neg? x) (- 2.0 q) q)))

(def sql-erfc
  (null-safe (fn [x] (let [d (double x)]
                       (cond (Double/isNaN d) d
                             (Double/isInfinite d) (if (pos? d) 0.0 2.0)
                             :else (erfc-series d))))))

;; ---------------------------------------------------------------------------
;; numeric helpers

(def sql-div-trunc
  "div(y, x) — numeric_div_trunc: the quotient truncated toward zero, at
   scale 0. Distinct from `/` (sql-div), which carries
   select_div_scale's scale -- and named apart from it deliberately: the
   two differ by exactly the thing the name would hide."
  (null-safe
   (fn [a b]
     (if (or (numspecial? a) (numspecial? b))
       (let [q (checked-div a b)]
         (if (numspecial? q) q (.setScale ^java.math.BigDecimal q 0)))
       (do
         (when (and (number? b) (zero? b)) (throw-division-by-zero))
         (let [x (bigdec a) y (bigdec b)]
           (.setScale (.divideToIntegralValue ^java.math.BigDecimal x ^java.math.BigDecimal y)
                      0 java.math.RoundingMode/DOWN)))))))

(def sql-factorial
  (null-safe
   (fn [n]
     (let [v (long n)]
       (cond
         (neg? v) (throw-out-of-range "factorial of a negative number is undefined")
         ;; numeric.c rejects this before multiplication: 32177! is the
         ;; largest factorial that fits NUMERIC's 131072 integer digits.
         ;; The former 100000 guard let factorial(100000) allocate and emit
         ;; a 456574-digit value before the regression runner could object.
         (> v 32177) (throw-out-of-range "value overflows numeric format")
         :else (loop [i 2 acc java.math.BigInteger/ONE]
                 (if (> i v)
                   (java.math.BigDecimal. acc)
                   (recur (inc i) (.multiply acc (java.math.BigInteger/valueOf i))))))))))

(def ^:private max-pg-lsn
  (java.math.BigInteger. "18446744073709551615"))

(defn sql-pg-lsn
  "Convert NUMERIC to PostgreSQL's unsigned 64-bit WAL address type."
  [x]
  (when (types/numeric-special? x)
    (throw (errors/pg-error
            :feature-not-supported
            {:message (if (= :nan (:kind x))
                        "cannot convert NaN to pg_lsn"
                        "cannot convert infinity to pg_lsn")})))
  (let [^java.math.BigDecimal n (coerce/coerce-numeric x :bigdec)
        value (.toBigInteger (.setScale n 0 java.math.RoundingMode/HALF_UP))]
    (when (or (neg? (.signum value))
              (pos? (.compareTo value max-pg-lsn)))
      (throw (errors/pg-error :invalid-parameter-value
                              {:message "pg_lsn out of range"})))
    (types/pg-lsn value)))

(def ^:private pg-lsn-text #"^\s*([0-9A-Fa-f]{1,8})/([0-9A-Fa-f]{1,8})\s*$")

(defn- lsn-value
  "The unsigned 64-bit value behind a pg_lsn, whatever carrier it
   arrived in, or nil when the operand is not one.

   A pg_lsn reaches an operator as its `X/Y` TEXT -- the cast tags the
   OID and keeps the spelling -- so the two halves are recombined here:
   the high word is the segment and the low word the byte offset within
   it, which is what `%X/%08X` prints back."
  ^java.math.BigInteger [x]
  (cond
    (types/pg-lsn? x) (:value x)
    (string? x) (when-let [[_ hi lo] (re-matches pg-lsn-text x)]
                  (.add (.shiftLeft (java.math.BigInteger. ^String hi 16) 32)
                        (java.math.BigInteger. ^String lo 16)))
    :else nil))

(defn- lsn-in-range
  ^java.math.BigInteger [^java.math.BigInteger v]
  (if (or (neg? (.signum v)) (pos? (.compareTo v max-pg-lsn)))
    (throw (errors/pg-error :invalid-parameter-value
                            {:message "pg_lsn out of range"}))
    v))

(defn- lsn-offset
  "The NUMERIC operand of `pg_lsn ± numeric`, as an integer. PostgreSQL
   names the operator in its NaN message -- `cannot add NaN to pg_lsn`
   and `cannot subtract NaN from pg_lsn` -- so the verb is passed in."
  ^java.math.BigInteger [x verb]
  (when (types/numeric-special? x)
    (throw (errors/pg-error
            :invalid-parameter-value
            {:message (if (= :nan (:kind x))
                        (case verb
                          :add "cannot add NaN to pg_lsn"
                          :sub "cannot subtract NaN from pg_lsn")
                        "cannot convert infinity to pg_lsn")})))
  (-> ^java.math.BigDecimal (coerce/coerce-numeric x :bigdec)
      (.setScale 0 java.math.RoundingMode/HALF_UP)
      .toBigInteger))

(defn sql-pg-lsn+
  "`pg_lsn + numeric` -- a WAL address advanced by a byte count. The
   operator is commutative in PostgreSQL (`numeric + pg_lsn` too), so
   either operand may be the address."
  [a b]
  (if (or (sql-null? a) (sql-null? b))
    :__null__
    (let [[lsn off] (if (lsn-value a) [a b] [b a])]
      (types/pg-lsn
       (lsn-in-range (.add (lsn-value lsn) (lsn-offset off :add)))))))

(defn sql-pg-lsn-
  "`pg_lsn - pg_lsn` is the NUMERIC distance between two WAL addresses;
   `pg_lsn - numeric` is the address moved back. Which one it is
   depends on the right operand, and only the first is commutative-free
   -- `numeric - pg_lsn` is not an operator PostgreSQL has."
  [a b]
  (if (or (sql-null? a) (sql-null? b))
    :__null__
    (let [l (lsn-value a)
          r (lsn-value b)]
      (if r
        (java.math.BigDecimal. (.subtract l r))
        (types/pg-lsn
         (lsn-in-range (.subtract l (lsn-offset b :sub))))))))

(def sql-scale
  "scale(numeric) — the declared display scale."
  (null-safe (fn [v] (long (.scale (bigdec v))))))

(def sql-min-scale
  "min_scale(numeric) — the scale still needed after dropping trailing
   zeros, floored at 0."
  (null-safe (fn [v] (max 0 (long (.scale (.stripTrailingZeros (bigdec v))))))))

(def sql-trim-scale
  "trim_scale(numeric) — the value with trailing zeros removed."
  (null-safe (fn [v] (let [b (.stripTrailingZeros (bigdec v))]
                       (if (neg? (.scale b)) (.setScale b 0) b)))))

(defn- special-passthrough
  "Wrap a one-argument numeric function so a NaN / +-Infinity operand
   passes through unchanged, which is what PostgreSQL does for rounding
   and absolute value: round(Infinity) is Infinity, abs(NaN) is NaN.
   BigDecimal has no representation for any of them, so without this
   they reached the JVM as a record and raised."
  [f]
  ;; variadic: round and trunc take an optional scale, and a 1-arity
  ;; wrapper silently broke `round(1.005, 2)`.
  (fn [x & more]
    (if (types/numeric-special? x) x (apply f x more))))

(defn- special-abs [f]
  (fn [x & more]
    (if (types/numeric-special? x)
      (if (= :-inf (:kind x)) types/inf-numeric x)
      (apply f x more))))

(defn- special-sign [f]
  (fn [x & more]
    (if (types/numeric-special? x)
      (case (:kind x) :nan x :inf 1 :-inf -1)
      (apply f x more))))

(defn- special-null
  "scale() and min_scale() answer NULL for a special -- there is no
   scale to report."
  [f]
  (fn [x & more]
    (if (types/numeric-special? x) :__null__ (apply f x more))))

(defn- validate-numeric-input! [value type-name]
  (let [parsed (coerce/coerce-numeric (str value) :bigdec)]
    (if-let [[precision scale] (sql-cast/numeric-typmod type-name)]
      (sql-cast/apply-numeric-typmod parsed precision scale)
      parsed)))

(defn- validate-json-input! [value type-name]
  (let [s (str value)
        jsonb? (= "jsonb" (str/lower-case (str/trim (str type-name))))]
    (jb/validate-json! s)
    ;; json stores the validated source text. jsonb additionally converts
    ;; every number to PostgreSQL numeric, whose finite range is narrower
    ;; than Jackson's BigDecimal parser (jsonb.sql:93).
    (when jsonb? (jb/serialize-jsonb s))
    true))

(defn- scalar-input-oid
  "The OID of a scalar type whose input function lives in
   datahike.pg.input, by the spellings pg_input_is_valid accepts."
  [base]
  (case base
    ("bool" "boolean") types/oid-bool
    ("int2" "smallint") types/oid-int2
    ("int4" "int" "integer") types/oid-int4
    ("int8" "bigint") types/oid-int8
    "oid" types/oid-oid
    ("float4" "real") types/oid-float4
    ("float8" "double precision") types/oid-float8
    "uuid" types/oid-uuid
    nil))

(def ^:private vector-element-type
  "int2vector and oidvector have no input function of their own: PG parses
   each element with the ELEMENT type's one, so a failure names that type
   and that element -- `pg_input_error_info('1 asdf', 'int2vector')` says
   `invalid input syntax for type smallint: \"asdf\"`, not int2vector and
   not the whole string."
  {"int2vector" "int2" "oidvector" "oid"})

(defn- vector-elements
  "The whitespace-separated elements of a vector literal. PG accepts
   leading, trailing and repeated separators -- `' 1 3  5 '` is valid."
  [s]
  (remove str/blank? (str/split (str/trim (str s)) #"\s+")))

(defn- type-input
  "Any other type's input function: the cast from text, which for a
   string IS the input function, with assignment (not explicit-cast)
   semantics. Answers false-y for a name that is no type at all. Every
   type outside the short table above -- date, timestamp, time, money,
   interval, the geometric and network types, bytea, arrays -- answered
   FALSE for valid input before, because the table was all there was."
  [^String s type-name]
  (binding [regoid/*soft-input?* true]
    (let [t (types/normalize-sql-type-name (str/trim (str type-name)))]
      (cond
      ;; array_in, strictly: the cast is lenient, and text that is not
      ;; brace-delimited is no array literal at all.
        (str/ends-with? t "[]")
        (let [elem (types/cast-array-elem-kw t)]
          (when-not (str/starts-with? (str/triml s) "{")
            (throw (errors/pg-error :invalid-text-representation
                                    {:message (str "malformed array literal: \"" s "\"")})))
          (pg-arr/from-pg-text s (or elem :text)))

        (or (types/cast-category t) (contains? types/pg-name->oid t))
        (sql-cast/cast-scalar s t {})

        :else nil))))

(defn- known-input-type?
  "Whether pg_input_is_valid's second argument names a type at all. One
   that does not is 42704 in PostgreSQL, not FALSE."
  [type-name]
  (let [[_ base] (re-matches #"(?is)^\s*(.+?)(?:\(([^)]*)\))?\s*$" (str type-name))
        t (types/normalize-sql-type-name (str/trim (str base)))
        t (if (str/ends-with? t "[]") (subs t 0 (- (count t) 2)) t)]
    (or (types/cast-category t) (contains? types/pg-name->oid t)
        (scalar-input-oid t)
        (contains? #{"numeric" "decimal" "json" "jsonb" "bit" "bit varying" "varbit"
                     "char" "character" "varchar" "character varying" "text" "name"
                     "int2vector" "oidvector"} t))))

(defn pg-input-valid?
  "Pure subset of pg_input_is_valid(text, regtype) for application-facing
   scalar types. The function deliberately invokes the same input helpers as
   casts; validation must not become a second, more permissive parser."
  [value type-name]
  (when-not (known-input-type? type-name)
    (throw (errors/pg-error :undefined-object
                            {:kind "type" :name (str/trim (str type-name))})))
  (try
    (let [s (str value)
          [_ base modifier] (re-matches #"(?is)^\s*(.+?)(?:\(([^)]*)\))?\s*$"
                                        (str type-name))
          base (some-> base str/lower-case str/trim)
          modifier (some-> modifier str/trim)
          valid? (fn [oid] (some? (input/parse oid s)))
          char-value (fn []
                       (if modifier
                         (let [limit (Long/parseLong modifier)
                               unpadded (str/replace s #"\s+$" "")]
                           (<= (count unpadded) limit))
                         true))]
      (boolean
       (if-let [oid (scalar-input-oid base)]
         (valid? oid)
         (case base
           ("numeric" "decimal") (do (validate-numeric-input! s type-name) true)
           ("json" "jsonb") (validate-json-input! s base)
           ("bit" "bit varying" "varbit")
           (do (sql-cast/cast-to-bit s (str type-name) false) true)
           ("char" "character" "varchar" "character varying" "text" "name")
           (char-value)
           ("int2vector" "oidvector")
           (let [elem (vector-element-type base)]
             (every? #(pg-input-valid? % elem) (vector-elements s)))
           (some? (type-input s type-name))))))
    (catch Throwable e
      (if (:regoid-hard-error? (ex-data e)) (throw e) false))))

(defn pg-input-error-info
  "The four-column record returned by pg_input_error_info. This is kept
   beside pg-input-valid? so both APIs share the same accepted scalar input
   surface. SQL NULL is represented by the query engine's sentinel."
  [value type-name]
  (let [[_ raw-base modifier] (re-matches #"(?is)^\s*(.+?)(?:\(([^)]*)\))?\s*$"
                                          (str type-name))
        base (some-> raw-base str/lower-case str/trim)
        display-type (case base
                       ("bool" "boolean") "boolean"
                       ("int2" "smallint") "smallint"
                       ("int4" "int" "integer") "integer"
                       ("int8" "bigint") "bigint"
                       ("varchar" "character varying") "character varying"
                       ("char" "character") "character"
                       base)
        display-type (if modifier
                       (str display-type "(" (str/trim modifier) ")")
                       display-type)
        too-long? (and modifier
                       (contains? #{"char" "character" "varchar" "character varying"} base))
        message (if too-long?
                  (str "value too long for type " display-type)
                  (str "invalid input syntax for type " display-type ": " (pr-str (str value))))
        sqlstate (if too-long? "22001" "22P02")]
    (if (or (scalar-input-oid base)
            (contains? #{"bit" "bit varying" "varbit" "numeric" "decimal"
                         "json" "jsonb"} base))
      ;; Preserve the typinput function's own diagnostic. In particular,
      ;; fixed-width mismatches are 22026, while bad binary/hex digits are
      ;; 22P02 with the offending digit named. A boolean-only validation
      ;; pass loses both distinctions.
      (try
        (cond
          (scalar-input-oid base)
          (input/parse (scalar-input-oid base) (str value))

          (contains? #{"numeric" "decimal"} base)
          (validate-numeric-input! value type-name)

          (contains? #{"json" "jsonb"} base)
          (validate-json-input! value base)

          :else
          (sql-cast/cast-to-bit (str value) (str type-name) false))
        [nil nil nil nil]
        (catch Throwable e
          (let [[code msg fields] (errors/classify-exception e)
                detail (when fields (.get ^java.util.Map fields "D"))]
            ;; Several typinput categories carry their primary diagnostic in
            ;; :detail so the category formatter can use it as the ERROR.
            ;; pg_input_error_info must not repeat that identical string in
            ;; its separate DETAIL column.
            [msg (when (not= msg detail) detail) nil code])))
      (if-let [elem (vector-element-type base)]
        ;; Report the FIRST failing element through the element type's own
        ;; diagnostic, which is what PG does -- including that type's own
        ;; convention for which substring it names.
        (or (first (keep (fn [e]
                           (let [r (pg-input-error-info e elem)]
                             (when (first r) r)))
                         (vector-elements value)))
            [nil nil nil nil])
        (if (or too-long? (contains? #{"char" "character" "varchar"
                                       "character varying" "text" "name"} base))
          (if (pg-input-valid? value type-name)
            [nil nil nil nil]
            [message nil nil sqlstate])
          ;; Any other type: its input function's OWN diagnostic, as for
          ;; the scalars above -- `'2026-02-30'::date` is 22008 "date/time
          ;; field value out of range", not a generic 22P02.
          (try
            (if (some? (type-input (str value) type-name))
              [nil nil nil nil]
              [message nil nil sqlstate])
            (catch Throwable e
              (when (:regoid-hard-error? (ex-data e)) (throw e))
              (let [[code msg fields] (errors/classify-exception e)
                    detail (when fields (.get ^java.util.Map fields "D"))]
                [msg (when (not= msg detail) detail) nil code]))))))))

(defn sql-array-fill
  "PostgreSQL array_fill(value, dimensions [, lower_bounds])."
  ([value dimensions]
   (sql-array-fill value dimensions ::no-lower-bounds))
  ([value dimensions lower-bounds]
   (let [lower-bounds? (not= ::no-lower-bounds lower-bounds)
         _ (when (or (sql-null? dimensions)
                     (and lower-bounds? (sql-null? lower-bounds)))
             (throw (errors/pg-error
                     :array-element-error
                     {:message "dimension array or low bound array cannot be null"})))
         array-values (fn [v]
                        (cond
                          (pg-arr/array? v) (pg-arr/flat-elements v)
                          (sequential? v) v
                          :else nil))
         _ (when (and (pg-arr/array? dimensions)
                      (> (count (:dims dimensions)) 1))
             (throw (errors/pg-error
                     :array-element-error
                     {:message "wrong number of array subscripts"
                      :detail "Dimension array must be one dimensional."})))
         raw-dims (vec (or (array-values dimensions) []))
         _ (when (some sql-null? raw-dims)
             (throw (errors/pg-error
                     :array-element-error
                     {:message "dimension values cannot be null"})))
         raw-lbounds (when lower-bounds?
                       (vec (or (array-values lower-bounds) [])))
         _ (when (some sql-null? raw-lbounds)
             (throw (errors/pg-error
                     :array-element-error
                     {:message "dimension values cannot be null"})))
         dims (mapv long raw-dims)
         lbounds (when lower-bounds? (mapv long raw-lbounds))
         _ (when (some neg? dims)
             (throw (errors/pg-error
                     :array-element-error
                     {:message "array dimensions must be non-negative"})))
         _ (when (and lbounds (not= (count dims) (count lbounds)))
             (throw (errors/pg-error
                     :array-element-error
                     {:message "wrong number of array subscripts"
                      :detail "Low bound array has different size than dimensions array."})))
         value (when-not (sql-null? value) value)
         filled (reduce (fn [inner n]
                          (vec (repeat n inner)))
                        value
                        (reverse (if (empty? dims) [0] dims)))
         elements (if (<= (count dims) 1) filled (vec filled))
         elem-type (cond
                     (instance? Integer value) :int4
                     (integer? value) :int8
                     (instance? Float value) :float4
                     (instance? Double value) :float8
                     (instance? java.math.BigDecimal value) :numeric
                     (boolean? value) :bool
                     (instance? java.time.LocalDate value) :date
                     (instance? java.time.LocalTime value) :time
                     (instance? java.time.LocalDateTime value) :timestamp
                     (inst? value) :timestamptz
                     :else :text)]
     (pg-arr/array elem-type elements (if (empty? dims) [0] dims) lbounds))))

(def sql-function-specs
  "Function metadata shared by lowering, UPDATE evaluation, arity checking,
   and result-OID inference.

   New functions should start here. The older execution/arity/OID tables are
   incrementally derived from this registry as their entries migrate, avoiding
   another bespoke lowering branch for each PostgreSQL function family."
  {;; PostgreSQL resolves an unknown literal in these homogeneous numeric
   ;; calls from another, already-typed argument.  Lowering consumes this
   ;; metadata before translating the argument expressions.
   "to_regproc"       {:impl #(or (regoid/input-or-nil "regproc" %) :__null__)
                       :arities #{1} :arg-oids [types/oid-text]
                       :return-oid types/oid-regproc}
   "to_regprocedure"  {:impl #(or (regoid/input-or-nil "regprocedure" %) :__null__)
                       :arities #{1} :arg-oids [types/oid-text]
                       :return-oid types/oid-regprocedure}
   "regproc"          {:impl #(regoid/input "regproc" %)
                       :arities #{1} :return-oid types/oid-regproc}
   "regprocedure"     {:impl #(regoid/input "regprocedure" %)
                       :arities #{1} :return-oid types/oid-regprocedure}
   "regtype"          {:impl #(regoid/input "regtype" %)
                       :arities #{1} :return-oid types/oid-regtype}
   "to_regtype"       {:impl #(or (regoid/input-or-nil "regtype" %) :__null__)
                       :arities #{1} :arg-oids [types/oid-text] :return-oid types/oid-regtype}
   "regclass"         {:impl #(regoid/input "regclass" %)
                       :arities #{1} :return-oid types/oid-regclass}
   "regnamespace"     {:impl #(regoid/input "regnamespace" %)
                       :arities #{1} :return-oid types/oid-regnamespace}
   "to_regclass"      {:impl #(or (regoid/input-or-nil "regclass" %) :__null__)
                       :arities #{1} :arg-oids [types/oid-text] :return-oid types/oid-regclass}
   "to_regnamespace"  {:impl #(or (regoid/input-or-nil "regnamespace" %) :__null__)
                       :arities #{1} :arg-oids [types/oid-text] :return-oid types/oid-regnamespace}
   "div"              {:unknown-args :homogeneous}
   "log"              {:unknown-args :homogeneous}
   "mod"              {:unknown-args :homogeneous}
   "power"            {:unknown-args :homogeneous}
   "pow"              {:unknown-args :homogeneous}
   "gcd"              {:unknown-args :homogeneous}
   "lcm"              {:unknown-args :homogeneous}
   ;; The first three arguments share a numeric overload; count is int4.
   "width_bucket"     {:unknown-args {:homogeneous-prefix 3}}
   "array_fill"       {:impl sql-array-fill :arities #{2 3} :strict? false}
   "vector_dims"      {:impl (comp pg-vector/vector-dims pg-vector/coerce)
                       :arities #{1} :arg-oids [types/oid-vector]
                       :strict? true :return-oid types/oid-int4}
   "vector_norm"      {:impl (comp pg-vector/vector-norm pg-vector/coerce)
                       :arities #{1} :arg-oids [types/oid-vector]
                       :strict? true :return-oid types/oid-float8}
   "l2_distance"      {:impl (fn [a b]
                               (pg-vector/l2-distance (pg-vector/coerce a)
                                                      (pg-vector/coerce b)))
                       :arities #{2} :arg-oids [types/oid-vector types/oid-vector]
                       :strict? true :return-oid types/oid-float8}
   "vector_l2_squared_distance"
   {:impl (fn [a b]
            (pg-vector/l2-squared-distance (pg-vector/coerce a)
                                           (pg-vector/coerce b)))
    :arities #{2} :arg-oids [types/oid-vector types/oid-vector]
    :strict? true :return-oid types/oid-float8}
   "l1_distance"      {:impl (fn [a b]
                               (pg-vector/l1-distance (pg-vector/coerce a)
                                                      (pg-vector/coerce b)))
                       :arities #{2} :arg-oids [types/oid-vector types/oid-vector]
                       :strict? true :return-oid types/oid-float8}
   "inner_product"    {:impl (fn [a b]
                               (pg-vector/inner-product (pg-vector/coerce a)
                                                        (pg-vector/coerce b)))
                       :arities #{2} :arg-oids [types/oid-vector types/oid-vector]
                       :strict? true :return-oid types/oid-float8}
   "cosine_distance" {:impl (fn [a b]
                              (pg-vector/cosine-distance (pg-vector/coerce a)
                                                         (pg-vector/coerce b)))
                      :arities #{2} :arg-oids [types/oid-vector types/oid-vector]
                      :strict? true :return-oid types/oid-float8}
   "booleq"           {:impl = :arities #{2}
                       :strict? true :return-oid types/oid-bool}
   "boolne"           {:impl not= :arities #{2}
                       :strict? true :return-oid types/oid-bool}
   "pg_input_is_valid" {:impl pg-input-valid? :arities #{2}
                        :strict? true :return-oid types/oid-bool}
   "get_bit"          {:impl pg-bits/get-bit :arities #{2}
                       :strict? true :return-oid types/oid-int4}
   "set_bit"          {:impl pg-bits/set-bit :arities #{3}
                       :strict? true :return-oid types/oid-bit}
   "bit_count"        {:impl pg-bits/bit-count :arities #{1}
                       :strict? true :return-oid types/oid-int8}
   "pg_lsn"           {:impl sql-pg-lsn :arities #{1}
                       :strict? true :return-oid types/oid-pg-lsn}
   "ts_lexize"        {:impl tsearch/ts-lexize :arities #{2}
                       :strict? true :return-oid types/oid-text-array}
   "to_tsvector"      {:impl tsearch/to-tsvector :arities #{1 2}
                       :strict? true :return-oid types/oid-tsvector}
   "plainto_tsquery"  {:impl tsearch/plainto-tsquery :arities #{2}
                       :strict? true :return-oid types/oid-tsquery}
   "phraseto_tsquery" {:impl tsearch/phraseto-tsquery :arities #{2}
                       :strict? true :return-oid types/oid-tsquery}
   "jsonb_path_query_first" {:impl jb/jsonb-path-query-first :arities #{2 3 4}
                             :arg-oids [types/oid-jsonb types/oid-jsonpath types/oid-jsonb types/oid-bool]
                             :unknown-args :declared
                             :return-oid types/oid-jsonb}
   "jsonb_contains"   {:impl jb/jsonb-contains?   :arities #{2}
                       :strict? true :return-oid types/oid-bool}
   "jsonb_contained"  {:impl jb/jsonb-contained?  :arities #{2}
                       :strict? true :return-oid types/oid-bool}
   "jsonb_exists"     {:impl jb/jsonb-exists?     :arities #{2}
                       :strict? true :return-oid types/oid-bool}
   "jsonb_exists_any" {:impl jb/jsonb-exists-any? :arities #{2}
                       :strict? true :return-oid types/oid-bool}
   "jsonb_exists_all" {:impl jb/jsonb-exists-all? :arities #{2}
                       :strict? true :return-oid types/oid-bool}})

(defn sql-uuid-v7
  "Generate an RFC 9562 UUIDv7 using the current Unix millisecond and random
   payload bits. The one-argument PostgreSQL form offsets the timestamp by an
  interval; it stays explicit until intervals have a structural carrier."
  ([]
   (coerce/generate-uuid-v7))
  ([_offset]
   (throw (errors/pg-error :feature-not-supported
                           {:feature "uuidv7 with an interval offset"}))))

(defn sql-uuid-extract-version [value]
  (let [uuid (if (instance? java.util.UUID value)
               value
               (input/parse-uuid (str value)))
        version (.version ^java.util.UUID uuid)]
    ;; RFC 9562 UUIDs use the RFC variant. PostgreSQL returns NULL for a
    ;; bit-pattern that spells a version nibble but has another variant.
    (if (and (= 2 (.variant ^java.util.UUID uuid)) (<= 1 version 8))
      version
      :__null__)))

(defn sql-uuid-extract-timestamp [value]
  (let [uuid (if (instance? java.util.UUID value)
               value
               (input/parse-uuid (str value)))
        version (.version ^java.util.UUID uuid)]
    (if-not (= 2 (.variant ^java.util.UUID uuid))
      :__null__
      (case version
        ;; UUIDv1 stores 100ns ticks since the Gregorian UUID epoch,
        ;; 1582-10-15. java.util.UUID reconstructs that 60-bit field.
        1 (let [unix-100ns (- (.timestamp ^java.util.UUID uuid)
                              122192928000000000)]
            (java.util.Date. (Math/floorDiv unix-100ns 10000)))
        ;; UUIDv7 stores unsigned Unix milliseconds in its top 48 bits.
        7 (let [millis (bit-and
                        (unsigned-bit-shift-right
                         (.getMostSignificantBits ^java.util.UUID uuid) 16)
                        0xFFFFFFFFFFFF)]
            (java.util.Date. millis))
        :__null__))))

;; `requiring-resolve` because interval/core.clj requires types.clj,
;; which this namespace is below. Same shape as the geo and mac
;; delegations in input.clj.
(def ^:private interval-justify-hours
  (delay @(requiring-resolve 'datahike.pg.interval.core/justify-hours)))
(def ^:private interval-justify-days
  (delay @(requiring-resolve 'datahike.pg.interval.core/justify-days)))
(def ^:private interval-justify-interval
  (delay @(requiring-resolve 'datahike.pg.interval.core/justify-interval)))

(defn- justify-fn
  "One justify_* wrapper: coerce the argument to a carrier, unless it
   is an infinity, which passes straight through."
  [impl-delay]
  (fn [v]
    (if (types/infinite-datetime v) v (@impl-delay (@interval-coerce v)))))

(def ^:private legacy-sql-fn->clj-fn
  {"upper"    (fn [v] (str/upper-case (pg-str v)))
   "lower"    (fn [v] (str/lower-case (pg-str v)))
   ;; NOT bare `count`: a PgBit is a defrecord, so `count` returns its
   ;; number of MAP ENTRIES (2), not its bit width. PG's length() on a
   ;; bit string is the bit count; octet_length is ceil(bits/8).
   "length"   sql-length
   ;; The three justify_* functions. `justify_interval` is also the
   ;; canonical form for the interval_cmp equivalence class, which is
   ;; what the differential corpus projects values through -- `::text`
   ;; is spelling, and PostgreSQL prints `1 mon` and `30 days`
   ;; differently while comparing them equal.
   ;; `INTERVAL_NOT_FINITE` short-circuits each of these in the C, so
   ;; an infinity is returned unchanged -- it is not a carrier and
   ;; cannot be justified.
   "make_date" sql-make-date
   "make_time" sql-make-time
   "make_timestamp" sql-make-timestamp
   "make_interval" sql-make-interval
   "to_timestamp" sql-to-timestamp
   "to_date" sql-to-date
   "date_bin" sql-date-bin
   "justify_hours" (justify-fn interval-justify-hours)
   "justify_days" (justify-fn interval-justify-days)
   "justify_interval" (justify-fn interval-justify-interval)
   "abs"      (special-abs clojure.core/abs)
   "floor"    (special-passthrough sql-floor)
   "ceil"     (special-passthrough sql-ceil)
   "ceiling"  (special-passthrough sql-ceil)
   ;; The 2-argument forms take a SET OF CHARACTERS to strip, not a
   ;; prefix -- and str/triml takes only one argument, so `ltrim(s, 'ab')`
   ;; raised a raw ArityException.
   "trim"     sql-btrim
   "ltrim"    sql-ltrim
   "rtrim"    sql-rtrim
   "replace"  str/replace
   ;; Not clojure.core/max|min: those are numeric-only and threw a raw
   ;; ClassCastException on `greatest('a','b')` or two dates. Unlike
   ;; MIN/MAX these are not aggregates and PostgreSQL defines them over
   ;; any type with an ordering, so there is nothing to reject here.
   ;; NOT strict, unlike almost every other SQL function: PostgreSQL's
   ;; MinMaxExpr SKIPS null inputs, so `greatest(NULL, 5)` is 5, and the
   ;; result is NULL only when EVERY input is. Folding the sentinel
   ;; through order-cmp instead made one NULL argument poison the answer.
   "greatest" (fn [& args] (min-max-skipping-nulls args #(pos? (order-cmp %1 %2))))
   "least"    (fn [& args] (min-max-skipping-nulls args #(neg? (order-cmp %1 %2))))
   ;; sql-mod, not bare `rem`: `rem` neither raises PostgreSQL's
   ;; "division by zero" on a zero modulus (it threw a raw Java
   ;; "Divide by zero") nor promotes an integer operand against a
   ;; numeric one, so `mod(1, 3.0)` answered 1 rather than 1.0.
   "mod"      sql-mod

   ;; --- Math: PG semantics, see the "Math function implementations"
   ;; section above. Do NOT swap these back for bare Math/* methods —
   ;; each one differs from its Java namesake in domain checking,
   ;; base, or tie-breaking.
   ;; Each of these has a numeric overload in PostgreSQL, selected
   ;; whenever an argument is numeric -- see the numeric-* fns above.
   "sqrt"     (fn [x] (cond (numspecial? x) (numeric-special-unary sql-sqrt x)
                            (num-arg? x) (numeric-sqrt x)
                            :else (sql-sqrt x)))
   "cbrt"     sql-cbrt
   "exp"      (fn [x] (cond (numspecial? x) (numeric-special-unary sql-exp x)
                            (num-arg? x) (numeric-exp x)
                            :else (sql-exp x)))
   "ln"       (fn [x] (cond (numspecial? x) (numeric-special-unary sql-ln x)
                            (num-arg? x) (numeric-ln x)
                            :else (sql-ln x)))
   "log"      (fn ([x] (cond (numspecial? x) (numeric-special-unary sql-log x)
                             (num-arg? x) (numeric-log (java.math.BigDecimal. "10") x)
                             :else (sql-log x)))
                ([b x] (sql-log2 b x)))
   "log10"    (fn [x] (cond (numspecial? x) (numeric-special-unary sql-log10 x)
                            (num-arg? x) (numeric-log (java.math.BigDecimal. "10") x)
                            :else (sql-log10 x)))
   "power"    sql-power-op
   "pow"      sql-power-op
   "round"    (special-passthrough sql-round)
   "trunc"    (special-passthrough sql-trunc)
   "sign"     (special-sign sql-sign)
   "gcd"      sql-gcd
   ;; Degree trigonometry, div/factorial and the scale inspectors --
   ;; ported rather than derived; see their definitions.
   "sind"     sql-sind
   "cosd"     sql-cosd
   "tand"     sql-tand
   "cotd"     sql-cotd
   "asind"    sql-asind
   "acosd"    sql-acosd
   "atand"    sql-atand
   "atan2d"   sql-atan2d
   "erf"      sql-erf
   "erfc"     sql-erfc
   "random"   (fn [] (sql-random))
   "gen_random_uuid" (fn [] (java.util.UUID/randomUUID))
   "uuidv4"   (fn [] (java.util.UUID/randomUUID))
   "uuidv7"   sql-uuid-v7
   "uuid_extract_version" sql-uuid-extract-version
   "uuid_extract_timestamp" sql-uuid-extract-timestamp
   "setseed"  sql-setseed
   "random_normal" (fn ([] (sql-random-normal))
                     ([m] (sql-random-normal m))
                     ([m sd] (sql-random-normal m sd)))
   "div"      sql-div-trunc
   "factorial" sql-factorial
   "scale"    (special-null sql-scale)
   "min_scale" (special-null sql-min-scale)
   "trim_scale" (special-passthrough sql-trim-scale)
   ;; PostgreSQL exposes numeric_inc in pg_proc and exercises it directly in
   ;; numeric.sql. Reuse the numeric operator so range and special values
   ;; follow the same path as `x + 1`.
   "numeric_inc" (fn [x] (sql-+ x java.math.BigDecimal/ONE))
   "to_char" numfmt/to-char
   "to_number" numfmt/to-number
   "lcm"      sql-lcm
   "width_bucket" sql-width-bucket
   "pi"       (fn [] Math/PI)
   ;; The database's encoding, and the connection's. This server speaks
   ;; UTF-8 and nothing else, so both are UTF8 and neither depends on
   ;; the session. PostgreSQL's own `collate.*` and `copyencoding`
   ;; tests open by asking, and skip themselves when the answer is not
   ;; UTF8 -- so being unable to answer blocked the whole file.
   ;; `point(x, y)` -- the constructor. A point VALUE is already its
   ;; canonical text here, `(x,y)`, so this only has to write it: the
   ;; literal `'(1,2)'::point` worked while `point(1,2)` said the
   ;; function does not exist.
   ;; float8, so a whole number prints without its fraction: PostgreSQL
   ;; answers `(1,2)` for both `point(1,2)` and `point(1.0,2.0)`.
   "point" (fn [x y]
             (letfn [(f [v] (let [d (double v)]
                              (if (== d (Math/rint d))
                                (str (long d))
                                (str d))))]
               (str "(" (f x) "," (f y) ")")))
   ;; lseg(point, point). PG's geometric types are stored here in their
   ;; canonical TEXT form, so the constructor is a reformat -- but it
   ;; routes each argument through `point-in` rather than concatenating,
   ;; so a malformed point raises 22P02 where it would otherwise be
   ;; smuggled into an lseg literal. Strict, like PG's own: NULL in,
   ;; NULL out.
   ;;
   ;; lseg.sql's only remaining divergence was this function missing:
   ;; `INSERT INTO LSEG_TBL VALUES (lseg(point(11, 22), point(33,44)))`
   ;; failed, the row was absent, and the later `select *` counted 7
   ;; rows where PostgreSQL counts 8.
   "lseg" (fn [p1 p2]
            (when-not (or (sql-null? p1) (sql-null? p2))
              (str "[" (geo/point-in (str p1) "point")
                   "," (geo/point-in (str p2) "point") "]")))
   "getdatabaseencoding"  (fn [] "UTF8")
   "pg_client_encoding"   (fn [] "UTF8")
   ;; degrees/radians route through PG's checked multiply/divide, so
   ;; they can raise 22003 where Math/toDegrees silently returns Inf.
   "degrees"  #(let [d (double %)] (finite-range (Math/toDegrees d) d))
   "radians"  #(let [d (double %)] (finite-range (Math/toRadians d) d))
   ;; sin/cos/tan/cot reject an infinite argument (22003); tan and cot
   ;; deliberately do NOT check their result — PG documents cot(0) as
   ;; Infinity rather than an error.
   "sin"      #(let [d (finite-input %)] (finite-range (Math/sin d) d))
   "cos"      #(let [d (finite-input %)] (finite-range (Math/cos d) d))
   "tan"      #(Math/tan (finite-input %))
   "cot"      #(/ 1.0 (Math/tan (finite-input %)))
   "asin"     sql-asin
   "acos"     sql-acos
   "atan"     #(Math/atan (double %))
   "atan2"    #(Math/atan2 (double %1) (double %2))
   ;; sinh/cosh overflow to ±Infinity WITHOUT an error in PG (float.c
   ;; :2611) — unlike exp. cosh does raise on underflow. asinh has no
   ;; guards at all. Mirrored exactly, inconsistency included.
   "sinh"     #(Math/sinh (double %))
   "cosh"     #(let [d (double %) r (Math/cosh d)]
                 (if (and (zero? r) (not (zero? d)))
                   (throw-out-of-range "value out of range: underflow")
                   r))
   "tanh"     #(Math/tanh (double %))
   "asinh"    sql-asinh
   "acosh"    sql-acosh
   "atanh"    sql-atanh
   "lpad"     sql-lpad
   "rpad"     sql-rpad
   "repeat"   sql-repeat
   "initcap"  sql-initcap
   "reverse"  str/reverse
   "left"     sql-left
   "right"    sql-right
   "char_length"  sql-length
   "octet_length" sql-octet-length
   "bit_length"   sql-bit-length
   ;; `position(sub IN str)` swaps its operands at the PARSER (gram.y), so
   ;; the FUNCTION takes (string, substring) -- same as strpos, which shares
   ;; textpos with it in varlena.c. We had both pointing at a
   ;; (substring, string) implementation, so `strpos('abc','b')` answered 0.
   "position"     sql-position
   "strpos"       sql-position
   "ascii"        sql-ascii
   "isfinite"     sql-isfinite
   "date_part"    sql-extract
   "regexp_replace" sql-regexp-replace
   "regexp_like"    sql-regexp-like
   "regexp_count"   sql-regexp-count
   "regexp_substr"  sql-regexp-substr
   "regexp_instr"   sql-regexp-instr
   "chr"          sql-chr
   "btrim"        sql-btrim
   "md5"          sql-md5
   "encode"       sql-encode
   "decode"       sql-decode
   "sha224"       sql-sha224
   "sha256"       sql-sha256
   "sha384"       sql-sha384
   "sha512"       sql-sha512
   "macaddr8_set7bit" mac/mac8-set7bit
   "starts_with"  sql-starts-with
   "split_part"   sql-split-part
   "translate"    sql-translate
   "overlay"      sql-overlay
   "quote_ident"  sql-quote-ident
   "quote_literal" sql-quote-literal
   "quote_nullable" sql-quote-nullable
   "to_hex"       sql-to-hex
   "pg_is_in_recovery"        pg-is-in-recovery
   "acldefault"               acldefault
   "pg_table_is_visible"      pg-table-is-visible
   "pg_function_is_visible"   pg-function-is-visible
   "pg_type_is_visible"       pg-type-is-visible
   "pg_namespace_is_visible"  pg-namespace-is-visible
   "pg_ts_config_is_visible"  pg-ts-config-is-visible
   "pg_operator_is_visible"   pg-operator-is-visible
   "pg_conversion_is_visible" pg-conversion-is-visible
   "pg_get_function_arguments" pg-get-function-arguments
   "pg_get_function_result"    pg-get-function-result
   "pg_get_functiondef"        pg-get-functiondef
   "pg_get_function_identity_arguments" pg-get-function-identity-arguments
   "pg_table_size"          pg-table-size
   "pg_relation_size"       pg-relation-size
   "pg_indexes_size"        pg-indexes-size
   "pg_database_size"       pg-database-size
   "pg_total_relation_size" pg-total-relation-size
   "pg_size_pretty"         pg-size-pretty
   "pg_encoding_to_char"    pg-encoding-to-char
   "pg_get_statisticsobjdef"            pg-get-statisticsobjdef
   "pg_get_statisticsobjdef_columns"    pg-get-statisticsobjdef-columns
   "pg_get_statisticsobjdef_expressions" pg-get-statisticsobjdef-expressions
   "pg_get_viewdef"         pg-get-viewdef
   "pg_get_triggerdef"      pg-get-triggerdef
   "pg_get_ruledef"         pg-get-ruledef
   "pg_get_publication_tables" pg-get-publication-tables
   "pg_tablespace_location" pg-tablespace-location
   "pg_relation_is_publishable"   pg-relation-is-publishable
   "pg_get_replica_identity_index" pg-get-replica-identity-index
   "pg_get_replica_identity"       pg-get-replica-identity
   "format_type"          pg-format-type
   "pg_get_expr"          pg-get-expr

   ;; --- SQL:2011 Allen interval predicates ------------------------------
   ;;
   ;; 4-arg pure functions on half-open intervals `[from, to)`. Two
   ;; intervals are compared by their endpoints (longs or longs-encoded
   ;; instants). The 10 verbs cover the full Allen relation set plus
   ;; the SQL:2011-style boundary distinctions (`STRICTLY_*` excludes
   ;; touching boundaries; `IMMEDIATELY_*` requires exact touch).
   ;;
   ;; Signature: `(fn [a-from a-to b-from b-to] boolean)`
   ;; All endpoints must be the same orderable type; the planner does
   ;; not coerce. Usage:
   ;;   SELECT * FROM events
   ;;     WHERE OVERLAPS(a_start, a_end, b_start, b_end);
   "overlaps"               (fn [af at bf bt] (and (< af bt) (< bf at)))
   "equals_period"          (fn [af at bf bt] (and (= af bf) (= at bt)))
   "contains_period"        (fn [af at bf bt] (and (<= af bf) (>= at bt)))
   "strictly_contains_period" (fn [af at bf bt] (and (< af bf) (> at bt)))
   "precedes"               (fn [_af at bf _bt] (<= at bf))
   "strictly_precedes"      (fn [_af at bf _bt] (< at bf))
   "immediately_precedes"   (fn [_af at bf _bt] (= at bf))
   "succeeds"               (fn [af _at _bf bt] (>= af bt))
   "strictly_succeeds"      (fn [af _at _bf bt] (> af bt))
   "immediately_succeeds"   (fn [af _at _bf bt] (= af bt))
   ;; MEETS is the standard alias for IMMEDIATELY_PRECEDES (A.end == B.start)
   "meets"                  (fn [_af at bf _bt] (= at bf))})

(def sql-fn->clj-fn
  "Map of SQL function names (lowercased) to Clojure fn values.

   Values are actual `IFn` objects (not symbols) so we can wrap them in
   `null-safe` at emit time. Java static methods are wrapped in thin fns
   so they're callable through the same path."
  (merge legacy-sql-fn->clj-fn
         (into {} (keep (fn [[fname spec]]
                          (when (contains? spec :impl)
                            [fname (:impl spec)])))
               sql-function-specs)))

;; ---------------------------------------------------------------------------
;; Declared arities
;;
;; PG resolves a function call against pg_proc at PARSE time, so a wrong
;; argument count is a 42883 ("function sqrt(integer, integer) does not
;; exist") before anything runs. Our functions are plain IFns, so a bad
;; count used to surface at execute time as Clojure's own ArityException,
;; which reached the client as XX000 ("Wrong number of args (2) passed
;; to: fns/fn--72143") — an internal error string for what is really a
;; user-facing name-resolution failure.
;;
;; Entries map a lowercased SQL function name to the SET of argument
;; counts it accepts. A name ABSENT from this map is unchecked (the
;; catalog stubs and the variadic string helpers), so this can be filled
;; in incrementally without breaking anything.

(def ^:private legacy-sql-fn-arities
  {"pi"       #{0}
   "point" #{2}
   "lseg" #{2}
   "getdatabaseencoding" #{0}
   "pg_client_encoding"  #{0}
   "justify_hours" #{1} "justify_days" #{1} "justify_interval" #{1}
   "make_date" #{3} "make_time" #{3} "make_timestamp" #{6}
   "make_timestamptz" #{6 7} "make_interval" #{0 1 2 3 4 5 6 7}
   "to_timestamp" #{1 2} "to_date" #{2} "date_bin" #{3} "age" #{1 2} "timezone" #{1 2}
   "abs"      #{1} "sign"    #{1} "sqrt"  #{1} "cbrt"  #{1}
   "exp"      #{1} "ln"      #{1} "log10" #{1}
   "floor"    #{1} "ceil"    #{1} "ceiling" #{1}
   "degrees"  #{1} "radians" #{1}
   "sin"      #{1} "cos"     #{1} "tan"   #{1} "cot"  #{1}
   "asin"     #{1} "acos"    #{1} "atan"  #{1}
   "sinh"     #{1} "cosh"    #{1} "tanh"  #{1}
   "asinh"    #{1} "acosh"   #{1} "atanh" #{1}
   "log"      #{1 2}     ; log(x) = base 10; log(base, x)
   "round"    #{1 2}     ; round(x); round(x, decimals)
   "trunc"    #{1 2}
   "power"    #{2} "pow" #{2} "atan2" #{2} "mod" #{2} "gcd" #{2} "lcm" #{2}
   "to_char" #{2} "to_number" #{2}
   "sind" #{1} "cosd" #{1} "tand" #{1} "cotd" #{1}
   "asind" #{1} "acosd" #{1} "atand" #{1} "atan2d" #{2}
   "erf" #{1} "erfc" #{1}
   "random" #{0} "setseed" #{1} "random_normal" #{0 1 2}
   "nextval" #{1}
   "gen_random_uuid" #{0} "uuidv4" #{0} "uuidv7" #{0 1}
   "uuid_extract_version" #{1} "uuid_extract_timestamp" #{1}
   "div" #{2} "factorial" #{1}
   "scale" #{1} "min_scale" #{1} "trim_scale" #{1} "numeric_inc" #{1}
   "width_bucket" #{4}
   "upper"    #{1} "lower" #{1} "initcap" #{1} "reverse" #{1}
   "length"   #{1} "char_length" #{1} "octet_length" #{1} "bit_length" #{1}
   "left"     #{2} "right" #{2} "position" #{2} "strpos" #{2}
   "ascii"    #{1} "chr" #{1} "md5" #{1} "to_hex" #{1} "isfinite" #{1}
   "encode"   #{2} "decode" #{2}
   "sha224"   #{1} "sha256" #{1} "sha384" #{1} "sha512" #{1}
   "macaddr8_set7bit" #{1}
   "btrim"    #{1 2} "starts_with" #{2} "split_part" #{3} "translate" #{3}
   "ltrim"    #{1 2} "rtrim" #{1 2} "trim" #{1 2}
   "date_part" #{2}
   "regexp_replace" #{3 4} "regexp_like" #{2 3} "regexp_count" #{2 3 4}
   "regexp_substr"  #{2 3 4 5} "regexp_instr" #{2 3 4 5 6}
   "overlay"  #{3 4}
   "quote_ident" #{1} "quote_literal" #{1} "quote_nullable" #{1}
   "repeat"   #{2}
   "lpad"     #{2 3} "rpad" #{2 3}})

(def sql-fn-arities
  "SQL function name → set of accepted argument counts. Absent = unchecked."
  (merge legacy-sql-fn-arities
         (into {} (keep (fn [[fname spec]]
                          (when (contains? spec :arities)
                            [fname (:arities spec)])))
               sql-function-specs)))

(defn check-arity!
  "Raise 42883 when `argc` is not an accepted arity for `fname`. No-op
   for unchecked names. Called at translate time so the error lands
   where PG's does — during parse/analyze, not execution."
  [^String fname argc]
  (let [lname (str/lower-case fname)]
    (when-let [ok (get sql-fn-arities lname)]
      (when-not (contains? ok argc)
        ;; PG renders the signature with the argument types it resolved,
        ;; and "unknown" for untyped literals — `sqrt('a','b')` reports
        ;; `function sqrt(unknown, unknown) does not exist`. We don't
        ;; carry inferred arg types this far down, so report the arity
        ;; with `unknown` placeholders, which is what PG itself prints
        ;; for the untyped-literal case. The HINT is PG's verbatim.
        (throw (errors/pg-error
                :undefined-function
                {:function (str lname "(" (str/join ", " (repeat argc "unknown")) ")")
                 :hint (str "No function matches the given name and argument types. "
                            "You might need to add explicit type casts.")}))))))
