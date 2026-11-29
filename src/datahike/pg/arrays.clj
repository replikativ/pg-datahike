(ns datahike.pg.arrays
  "First-class array values for pgwire-datahike.

   Mirrors PostgreSQL's `ArrayType` (src/include/utils/array.h): a
   value carrying element-type, the element vector (possibly nested
   for multi-dim), per-dimension sizes, and per-dimension lower
   bounds. Subscripting, slicing, membership, containment, concat,
   PG text-format codec.

   Design notes:
   - `elem-type` is a keyword matching our types/oid-* naming
     (`:int8`, `:text`, `:name`, `:bool`, `:float8`, …) — not an OID.
     Resolution to OID happens at the oid-infer / describeResult layer.
   - `elements` is a Clojure vector. For 1-D arrays it's a flat
     vector of element values (`nil` represents SQL NULL). For
     multi-dim it's a nested vector — outermost level is the first
     dimension, innermost is the last. Always a uniform shape; PG
     rejects ragged arrays and so do we (the parser raises on a
     dimension mismatch).
   - `dims` is the vector of per-dimension sizes. `nil` is shorthand
     for `[(count elements)]` — a 1-D array. For multi-dim,
     `(count dims) = ndim`, `(reduce * dims) = total leaf count`.
   - `lbounds` is the vector of per-dimension lower bounds. `nil` is
     shorthand for `[1, 1, …]`. PG defaults to 1; non-1 lbounds come
     from `ARRAY[lo:hi]=…` literals (rare). Preserved through
     to-pg-text/from-pg-text round-trip when non-default.
   - We deliberately do NOT use the `:__null__` sentinel inside
     arrays. Arrays are values we own end-to-end, so element NULLs
     are Clojure `nil`.
   - Subscript semantics follow PG exactly: 1-indexed (offset by
     lbound), out-of-range returns `nil` (SQL NULL), NOT an error.
     `arr[0]` and `arr[-1]` return nil for the default lbound=1.
   - `defrecord` gives us structural equality/hash — important for
     datahike/datalog round-trip (arrays flow through query results,
     bind params, and DISTINCT/GROUP BY without special handling).

   Text codec follows PG (`src/backend/utils/adt/arrayfuncs.c`:
   `array_out` / `array_in`):
   - `{}` for empty
   - Elements joined by `,`; nested dimensions emit nested `{…}`
   - Quote `\"…\"` when element contains `,`, `\"`, `\\`, `{`, `}`, or
     whitespace, or is empty, or is the literal `NULL` (case-insensitive)
   - Inside quotes: escape `\\` and `\"` with backslash
   - NULL elements emit unquoted `NULL` token
   - Booleans as `t`/`f` (PG text format for BOOL)
   - Non-default lbounds emit a `[lo1:hi1][lo2:hi2]…=` prefix"
  (:require [clojure.string :as str]
            [datahike.pg.input :as input]
            [datahike.pg.types :as types]))

(defrecord PgArray [elem-type elements dims lbounds])

(defn- inner-seq
  "Treat both Clojure sequentials and nested `PgArray` records as
   sub-arrays. PgArrays that arrive as elements of a parent vector
   (from expr.clj's ArrayConstructor build-fn at runtime, where each
   inner ArrayConstructor binds its result-var to a PgArray) need to
   be unwrapped so dim/leaf walking sees the underlying nested
   structure rather than treating the whole record as an opaque
   leaf."
  [v]
  (cond
    (instance? PgArray v) (:elements v)
    (sequential? v)       v
    :else                 nil))

(defn- compute-dims
  "Walk `elements` to derive per-dimension sizes. Returns nil for an
   empty top-level (PG treats `{}` as zero-element 1-D). Raises on
   ragged shape — PG rejects them and so do we."
  [elements]
  (letfn [(walk [v]
            (let [vs (inner-seq v)]
              (cond
                ;; All children are themselves sub-arrays — recurse.
                (and vs (seq vs) (every? #(some? (inner-seq %)) vs))
                (let [child-shapes (mapv walk vs)]
                  (when (seq (rest child-shapes))
                    (when-not (apply = child-shapes)
                      ;; PostgreSQL calls this a malformed array LITERAL
                      ;; (22P02), the same code it gives `{1,abc}` and
                      ;; `{1,2`; 2202E is its array-SUBSCRIPT error, which
                      ;; this is not.
                      (throw (ex-info "malformed array literal"
                                      {:error :invalid-text-representation
                                       :sqlstate "22P02"
                                       :detail (str "Multidimensional arrays must have"
                                                    " sub-arrays with matching dimensions.")
                                       :input elements}))))
                  (into [(count vs)] (or (first child-shapes) [])))
                ;; Leaf-level vector / PgArray
                vs
                [(count vs)]
                :else
                [])))]
    (walk elements)))

(defn array
  "Construct a PgArray. Element-type is a keyword (`:int8`, `:text`,
   `:bool`, …). Optional dims (vector of per-dim sizes) and lbounds
   (vector of per-dim lower bounds, defaulting to 1 for each).

   For 1-D arrays you can omit dims/lbounds — they're derived from
   `(count elements)` and `1` respectively. For multi-dim, pass a
   nested-vector `elements` and dims is computed automatically; or
   pass dims explicitly when the elements form is something exotic."
  ([elem-type elements]
   (array elem-type elements nil nil))
  ([elem-type elements dims-or-lbound]
   ;; back-compat with the 3-arity (elem-type elements lbound)
   ;; that called sites still use. Vector → dims, scalar → lbound.
   (if (or (nil? dims-or-lbound) (vector? dims-or-lbound))
     (array elem-type elements dims-or-lbound nil)
     (array elem-type elements nil [dims-or-lbound])))
  ([elem-type elements dims lbounds]
   (let [elements (vec elements)
         dims     (or dims (compute-dims elements))
         ndim     (count dims)
         lbounds  (or lbounds (vec (repeat (max 1 ndim) 1)))]
     (->PgArray elem-type elements dims lbounds))))

(defn array?
  "True iff v is a PgArray instance."
  [v]
  (instance? PgArray v))

(defn ndim
  "Number of dimensions. 1 for the 1-D default; more for nested arrays."
  [^PgArray a]
  (max 1 (count (:dims a))))

(defn length
  "Element count along the outermost (first) dimension. For 1-D arrays
   that's the total leaf count. For multi-dim it's the size of dim 1.
   Differs from PG's `array_length` — this returns 0 for an empty
   array; call-sites that need PG's NULL-for-empty check explicitly."
  [^PgArray a]
  (if (seq (:dims a))
    (first (:dims a))
    (count (:elements a))))

(defn length-d
  "Length along dimension `d` (1-indexed). PG's `array_length(arr, d)`
   returns NULL when d is out of range — call-sites should check
   `(<= d (ndim a))` before relying on the result."
  [^PgArray a d]
  (let [d (long d)]
    (when (and (pos? d) (<= d (ndim a)))
      (nth (:dims a) (dec d) (count (:elements a))))))

(defn lbound
  "Lower bound for dimension `d` (1-indexed, default 1). PG: arrays
   default to 1; explicit `[lo:hi]=` literals can shift this."
  ([^PgArray a] (lbound a 1))
  ([^PgArray a d]
   (or (get (:lbounds a) (dec (long d))) 1)))

(defn ubound
  "Upper bound for dimension `d` (1-indexed). `(lbound a d) + (length-d
   a d) - 1`, or nil if d out of range."
  [^PgArray a d]
  (when-let [n (length-d a d)]
    (+ (lbound a d) (long n) -1)))

(defn element-type
  "Element-type keyword (:text, :int8, etc.)."
  [^PgArray a]
  (:elem-type a))

;; ---------------------------------------------------------------------------
;; Subscripting / slicing
;; ---------------------------------------------------------------------------

(defn subscript
  "Take one structural dimension from `a`. This remains useful to array
   internals, but is not PostgreSQL's complete SQL element-read operation:
   SQL `a[i]` returns NULL when `a` has more than one dimension. Use
   `element-at-indices` at the SQL boundary."
  [^PgArray a n]
  (when (and a n (integer? n))
    (let [n (long n)
          lo (lbound a 1)
          off (- n lo)]
      (when (and (not (neg? off)) (< off (length a)))
        (let [child (nth (:elements a) off)]
          (if (and (sequential? child) (> (ndim a) 1))
            (let [child-elements (vec child)
                  child-dims     (vec (rest (:dims a)))
                  child-lbounds  (vec (rest (:lbounds a)))]
              (->PgArray (:elem-type a) child-elements child-dims child-lbounds))
            child))))))

(defn element-at-indices
  "PostgreSQL array element fetch for one complete subscript chain.

   PostgreSQL does not expose a lower-rank row array through element syntax:
   the number of supplied indices must equal the stored rank. A NULL index,
   rank mismatch, empty array, or out-of-range index returns SQL NULL (`nil`)."
  [^PgArray a indices]
  (let [indices (vec indices)
        dims (:dims a)
        rank (if (and (seq dims) (every? pos? dims)) (count dims) 0)]
    (when (and a (pos? rank) (= rank (count indices))
               (every? #(and (some? %) (integer? %)) indices))
      (loop [value (:elements a), dimension 0]
        (if (= dimension rank)
          value
          (let [children (some-> (inner-seq value) vec)
                lo (long (or (get (:lbounds a) dimension) 1))
                offset (- (long (nth indices dimension)) lo)]
            (when (and children (<= 0 offset) (< offset (count children)))
              (recur (nth children offset) (inc dimension)))))))))

(defn slice-at
  "PostgreSQL array slice fetch over a normalized dimension vector.

   Each spec has `:lower`/`:upper` plus `:lower-provided?` and
   `:upper-provided?`. Missing dimensions select their complete range. Bounds
   clamp to the stored array, and every nonempty slice resets result lower
   bounds to 1. A supplied SQL NULL bound returns nil; no overlap, an empty
   source, or too many dimensions returns PostgreSQL's zero-dimensional `{}`."
  [^PgArray a specs]
  (when a
    (let [specs (vec specs)
          dims (:dims a)
          rank (if (and (seq dims) (every? pos? dims)) (count dims) 0)
          null-bound? (some (fn [{:keys [lower upper lower-provided? upper-provided?]}]
                              (or (and lower-provided? (nil? lower))
                                  (and upper-provided? (nil? upper))))
                            specs)]
      (cond
        null-bound? nil
        (or (zero? rank) (> (count specs) rank))
        (array (:elem-type a) [])
        :else
        (let [ranges
              (mapv (fn [dimension]
                      (let [spec (get specs dimension {})
                            old-lo (long (or (get (:lbounds a) dimension) 1))
                            old-hi (+ old-lo (long (nth dims dimension)) -1)
                            lo (if (:lower-provided? spec)
                                 (long (:lower spec)) old-lo)
                            hi (if (:upper-provided? spec)
                                 (long (:upper spec)) old-hi)]
                        [(max old-lo lo) (min old-hi hi) old-lo]))
                    (range rank))]
          (if (some (fn [[lo hi _]] (> lo hi)) ranges)
            (array (:elem-type a) [])
            (letfn [(select [value dimension]
                      (if (= dimension rank)
                        value
                        (let [[lo hi old-lo] (nth ranges dimension)
                              children (vec (inner-seq value))
                              from (- lo old-lo)
                              to (inc (- hi old-lo))]
                          (mapv #(select % (inc dimension))
                                (subvec children from to)))))]
              (let [elements (select (:elements a) 0)
                    out-dims (mapv (fn [[lo hi _]] (inc (- hi lo))) ranges)]
                (->PgArray (:elem-type a) elements out-dims
                           (vec (repeat rank 1)))))))))))

(defn slice
  "PG array slice: `arr[lo:hi]`. 1-indexed, inclusive bounds, clamped
   to `[lbound, lbound+length-1]`. Returns a PgArray (possibly empty)
   preserving elem-type. nil bounds → PG default (lbound / lbound+len-1).

   Slicing operates on the outermost dimension; remaining dimensions select
   their full range. Result lower bounds reset to 1, as PostgreSQL does."
  [^PgArray a lo hi]
  (slice-at a [{:lower lo :upper hi
                :lower-provided? (some? lo)
                :upper-provided? (some? hi)}]))

(defn flat-elements
  "Walk a (possibly nested) elements vector to a flat seq of leaves —
   used by member? / contains-arr? / overlap? and the binary codec
   which encode element-by-element regardless of shape. Preserves nil
   leaves so 3-valued logic works through them. Descends into nested
   PgArray records as well as Clojure sequentials so an outer
   PgArray whose `:elements` happen to hold inner PgArrays (the
   common shape produced by expr.clj's ArrayConstructor build-fn for
   `ARRAY[ARRAY[…],…]`) is walked correctly."
  [^PgArray a]
  (let [walk (fn walk [v]
               (if-let [vs (inner-seq v)]
                 (mapcat walk vs)
                 [v]))]
    (walk (:elements a))))

(defn multidim?
  "True if the array has more than one dimension. Several PG functions
   (array_append, array_prepend, array_position, array_remove)
   explicitly reject multi-dim arrays; callers raise the matching
   feature_not_supported error in that case."
  [^PgArray a]
  (> (ndim a) 1))

(defn replace-leaves
  "Walk every leaf of `a`'s nested elements, applying `f` to each
   leaf value. Returns a new PgArray with the same shape, dims, and
   lbounds. Used by `array_replace`, which PG applies to all leaves
   regardless of dimensionality (`arrayfuncs.c:6662`). Descends into
   nested PgArrays as well as Clojure sequentials."
  [^PgArray a f]
  (let [walk (fn walk [v]
               (if-let [vs (inner-seq v)]
                 (mapv walk vs)
                 (f v)))]
    (->PgArray (:elem-type a)
               (mapv walk (:elements a))
               (:dims a)
               (:lbounds a))))

(defn match-shape
  "Predicate: does `b` have a shape that's compatible with being a
   sub-element of `a`? PG accepts this when `(rest dims-a)` matches
   `dims-b` exactly. Used by array_cat for the asymmetric N-D || (N-1)-D
   and (N-1)-D || N-D cases (`array_userfuncs.c:471–479`)."
  [^PgArray a ^PgArray b]
  (= (vec (rest (:dims a))) (:dims b)))

(defn cat-rejecting-mismatch
  "PG `||` with full multi-dim semantics. Three cases:
     1. ndim-a == ndim-b: concat along outer dim. Inner dims must
        match (line 442–453).
     2. ndim-a == ndim-b + 1: append b as a new sub-element of a.
        b's dims must match a's `(rest dims)` (line 471–479).
     3. ndim-b == ndim-a + 1: prepend a as a new sub-element of b.
        a's dims must match b's `(rest dims)` (line 499–507).
   Result lbound comes from the first arg. NULL handling at the wire
   layer above this — pass non-NULL PgArrays."
  [^PgArray a ^PgArray b]
  (let [na (ndim a) nb (ndim b)
        aelts (:elements a) belts (:elements b)
        adims (:dims a)     bdims (:dims b)
        albs  (:lbounds a)]
    (cond
      ;; Case 1: same ndim, concat along outer
      (= na nb)
      (do
        (when (and (> na 1) (not= (vec (rest adims)) (vec (rest bdims))))
          (throw (ex-info "cannot concatenate incompatible arrays — inner dims must match"
                          {:error :array-element-error
                           :detail "cannot concatenate incompatible arrays — inner dims must match"
                           :a-dims adims :b-dims bdims})))
        (->PgArray (:elem-type a)
                   (into aelts belts)
                   (into [(+ (long (first adims)) (long (first bdims)))]
                         (rest adims))
                   albs))

      ;; Case 2: a is N-D, b is (N-1)-D — append b as outer-dim element
      (= na (inc nb))
      (do
        (when (not (match-shape a b))
          (throw (ex-info "cannot concatenate incompatible arrays — sub-array shape mismatch"
                          {:error :array-element-error
                           :detail "cannot concatenate incompatible arrays — sub-array shape mismatch"
                           :a-dims adims :b-dims bdims})))
        (->PgArray (:elem-type a)
                   (conj aelts belts)
                   (into [(inc (long (first adims)))] (rest adims))
                   albs))

      ;; Case 3: b is N-D, a is (N-1)-D — prepend a as outer-dim element
      (= nb (inc na))
      (do
        (when (not (match-shape b a))
          (throw (ex-info "cannot concatenate incompatible arrays — sub-array shape mismatch"
                          {:error :array-element-error
                           :detail "cannot concatenate incompatible arrays — sub-array shape mismatch"
                           :a-dims adims :b-dims bdims})))
        (->PgArray (:elem-type b)
                   (into [aelts] belts)
                   (into [(inc (long (first bdims)))] (rest bdims))
                   (:lbounds b)))

      :else
      (throw (ex-info "cannot concatenate arrays of different dimensionality"
                      {:error :array-element-error
                       :detail "cannot concatenate arrays of different dimensionality"
                       :a-ndim na :b-ndim nb})))))

;; ---------------------------------------------------------------------------
;; Operators (predicates + value-producing)
;; ---------------------------------------------------------------------------

(defn member?
  "PG `x = ANY(arr)` semantics with 3-valued logic. Operates on
   flattened leaves so multi-dim arrays match anywhere:
     ARRAY[[1,2],[3,4]] = ANY(…) is true if any leaf equals x.
   - returns true if any leaf = x
   - returns false if no leaf = x AND no NULL leaves
   - returns nil (UNKNOWN) if x isn't matched but NULL leaves exist
     (a NULL leaf could match any x)"
  [^PgArray a x]
  (let [leaves (flat-elements a)]
    (cond
      (some #(= % x) leaves) true
      (some nil? leaves)     nil
      :else                  false)))

(defn any-match?
  "Predicate form: returns true if (pred leaf) returns truthy for some
   leaf. Walks all dimensions."
  [^PgArray a pred]
  (boolean (some pred (flat-elements a))))

(defn all-match?
  "Predicate form: returns true if (pred leaf) returns truthy for
   every leaf. Vacuously true for an empty array (PG semantics for
   `x = ALL(<empty>)`)."
  [^PgArray a pred]
  (every? pred (flat-elements a)))

(defn contains-arr?
  "PG `a @> b`: every leaf of b is present somewhere in a.

   A NULL leaf of b makes the answer FALSE -- it is not \"trivially
   contained\", and it does not even match a NULL in a:
   `ARRAY[4,NULL] <@ ARRAY[1,2,3,4,NULL]` is false. Treating nil as
   satisfied made `arr <@ ARRAY[…]` match rows PostgreSQL excludes.
   Operates on flattened leaves -- PG ignores shape for `@>`."
  [^PgArray a ^PgArray b]
  (let [as (set (flat-elements a))]
    (every? #(and (some? %) (contains? as %)) (flat-elements b))))

(defn overlap?
  "PG `a && b`: any leaf of a is a leaf of b (NULLs ignored).
   Operates on flattened leaves."
  [^PgArray a ^PgArray b]
  (let [bs (set (remove nil? (flat-elements b)))]
    (boolean (some #(contains? bs %) (flat-elements a)))))

(declare cat-rejecting-mismatch)

(defn concat-arrs
  "PG `a || b` — full multi-dim semantics via `cat-rejecting-mismatch`.
   Element-types must match; we leave compatibility checks to the
   call-site (PG coerces via least common supertype)."
  [^PgArray a ^PgArray b]
  (cat-rejecting-mismatch a b))

;; ---------------------------------------------------------------------------
;; Text codec
;; ---------------------------------------------------------------------------

(def ^:private elem-delim
  "Element-type keyword -> pg_type.typdelim. `box` is the only type in
   all of PostgreSQL whose delimiter is not a comma, and it has to be:
   a box prints as `(3,4),(1,2)`, which contains two commas, so with a
   comma delimiter `{(3,4),(1,2)}` would read as FOUR elements -- which
   is exactly what it did here, so neither could PostgreSQL's own
   `box[]` output be read back nor ours be read by PostgreSQL."
  {:box \;})

(defn- delim-for
  "The delimiter character for an array of `elem-type` (default `,`)."
  [elem-type]
  (get elem-delim elem-type \,))

(def ^:private text-specials
  "Chars that force double-quoting on output per PG array_out, other
   than the element delimiter -- which is type-dependent, so
   `needs-quote?` takes it separately."
  #{\" \\ \{ \} \space \tab \newline \return})

(defn- needs-quote?
  [^String s delim]
  (or (.isEmpty s)
      (.equalsIgnoreCase s "NULL")
      (some text-specials s)
      (some #(= delim %) s)))

(defn- escape-for-array-text
  [^String s]
  (str/replace s #"[\\\"]" "\\\\$0"))

(declare to-pg-text)

(defn- element->text
  "Format a single element for array text output. Booleans → t/f,
   numbers → Java toString, strings → quoted+escaped as needed, nil →
   unquoted NULL. Nested PgArrays and sequential collections recurse
   into PG's `{…}` format so multi-dim ARRAY[[1,0],[0,1]] renders
   as `{{1,0},{0,1}}` (matching PG's `array_out`).

   `array_out` calls the ELEMENT type's output function, so temporal and
   money elements go through types/->pg-text with the element OID; `str`
   printed a timestamp element as java.util.Date.toString, in the JVM's
   local time zone."
  ([v] (element->text v nil \,))
  ([v elem-oid] (element->text v elem-oid \,))
  ([v elem-oid delim]
   (cond
     (or (nil? v) (= :__null__ v)) "NULL"
     (boolean? v)    (if v "t" "f")
    ;; PostgreSQL's float text form inside an array too -- `array_out`
    ;; calls the element type's own output function, so `{1.0E7}` was
    ;; wrong for the same reason a bare float8 was.
     (or (instance? Float v) (instance? Double v))
     ((requiring-resolve 'datahike.pg.types/float->pg-text) v (instance? Float v))
     (and (instance? java.math.BigDecimal v) (not= types/oid-money elem-oid))
     (.toPlainString ^java.math.BigDecimal v)
     (and (number? v)
          (not (contains? #{types/oid-money types/oid-regproc types/oid-regprocedure types/oid-regclass types/oid-regtype types/oid-regnamespace} elem-oid)))
     (str v)
     (array? v)      (to-pg-text v)
     (sequential? v) (if (empty? v)
                       "{}"
                       (str "{" (str/join (str delim)
                                          (map #(element->text % elem-oid delim) v)) "}"))
     :else           (let [s ((requiring-resolve 'datahike.pg.types/->pg-text) v elem-oid)]
                       (if (needs-quote? s delim)
                         (str "\"" (escape-for-array-text s) "\"")
                         s)))))

(defn- lbound-prefix
  "PG emits a `[lo:hi]…=` prefix only when any lbound != 1. Format
   per dim: `[lbound:lbound+length-1]`. We emit the prefix only for
   non-default lbounds so 1-D arrays with the conventional
   `lbound=1` round-trip through `{…}` exactly."
  [^PgArray a]
  (let [lbs (:lbounds a)
        dims (:dims a)]
    (when (and (seq lbs) (some (fn [lb] (not= 1 lb)) lbs))
      (str/join ""
                (map-indexed
                 (fn [i lb]
                   (let [n (nth dims i (count (:elements a)))]
                     (str "[" lb ":" (+ (long lb) (long n) -1) "]")))
                 lbs)))))

(defn to-pg-text
  "Render a PgArray to PG's canonical text format: `{e1,e2,...}` for
   1-D, nested `{{…},{…}}` for multi-dim. Emits `[lo1:hi1][lo2:hi2]…=`
   prefix when any lower bound != 1.

   Used by the wire layer's value->string for any PgArray value."
  ([a] (to-pg-text a nil))
  ([^PgArray a array-oid]
   (let [elts (:elements a)
         elem-oid (or (types/array-oid->element-oid array-oid)
                      (types/elem-kw->oid (:elem-type a)))
         delim (delim-for (:elem-type a))
         body (if (empty? elts)
                "{}"
                (str "{" (str/join (str delim)
                                   (map #(element->text % elem-oid delim) elts)) "}"))]
     (if-let [pfx (lbound-prefix a)]
       (str pfx "=" body)
       body))))

;; --- parsing ----

;; `->pg-text` is the one output function every text conversion goes
;; through -- concat(), ||, format(), array elements, record fields -- and
;; without this it fell to `str` and printed the Java identity
;; (`datahike.pg...@bb1ab8bc`).
(types/register-typed-output-function! array? to-pg-text)

(defn coerce-oid-elements
  "Resolve every OID-alias array leaf to its numeric identity. A cast from a
   text ARRAY must run typinput just as an array text literal does."
  [a]
  (if (contains? #{:regproc :regprocedure :regclass :regtype :regnamespace} (:elem-type a))
    (let [parse (input/parser (types/elem-kw->oid (:elem-type a)))
          convert (fn convert [v]
                    (cond
                      (or (nil? v) (= :__null__ v)) nil
                      (array? v) (mapv convert (:elements v))
                      (sequential? v) (mapv convert v)
                      :else (parse v)))]
      (update a :elements #(mapv convert %)))
    a))

(defn to-storage-text
  "Persist array text independently of the session's date style, time zone,
   and search path. Store OID references by numeric identity."
  [a]
  (let [a (coerce-oid-elements a)]
    (binding [types/*date-style* [:iso :ymd] types/*time-zone* types/utc-zone]
      (to-pg-text (if (contains? #{:regproc :regprocedure :regclass :regtype :regnamespace} (:elem-type a))
                    (assoc a :elem-type :oid) a)))))

(defn- coerce-token
  "Coerce a raw token to the target element-type. Unquoted NULL token
   → nil. Element-type drives the destination type."
  [raw quoted? elem-type]
  (let [raw (if (and (string? raw) (not quoted?)) (str/trim raw) raw)]
    (cond
      (and (not quoted?) (some-> raw str/lower-case (= "null")))
      nil
      (nil? raw) nil
      :else
      ;; An element is read by its type's input function, as array_in
      ;; calls the element typinput: range-checked, and an error on
      ;; invalid text rather than a string element.
      (if-let [parse (some-> (types/elem-kw->oid elem-type) input/array-element-parser)]
        (parse raw)
        raw))))

(defn- parse-lbound-prefix
  "If the input starts with `[lo:hi][lo:hi]…=`, consume it and return
   `[remaining-string [lo1 lo2 …]]`. Otherwise return `[s nil]`."
  [^String s]
  (if-not (str/starts-with? s "[")
    [s nil]
    (loop [s   s
           lbs []]
      (if (str/starts-with? s "[")
        ;; PG array bounds may be negative (e.g. `[-1:0]`), so allow a sign.
        (if-let [m (re-find #"^\[(-?\d+):(-?\d+)\](.*)$" s)]
          (let [lo (Long/parseLong (nth m 1))
                rest-s (nth m 3)]
            (recur rest-s (conj lbs lo)))
          (throw (ex-info "Invalid array lbound prefix"
                          {:error :invalid-text-representation :type "array"
                           :detail "invalid array lbound prefix"
                           :input s})))
        (do
          (when-not (str/starts-with? s "=")
            (throw (ex-info "Expected `=` after array lbound prefix"
                            {:error :invalid-text-representation :type "array"
                             :detail "expected `=` after array lbound prefix"
                             :input s})))
          [(subs s 1) lbs])))))

(defn- parse-tree
  "Walk a PG text array body, building the nested element tree.
   Recognises nested `{…}` as sub-arrays and emits per-token raw
   strings + quoted flags to feed `coerce-token`. Returns a map
   `{:tree <nested-vec> :consumed <int>}` for the parsed prefix,
   with `consumed` = number of chars eaten (including the outer
   `{` and `}`).

   `s` is the full string and `start` is the index of the leading
   `{`. The returned `:tree` is a vector. Each element is either
   another tree-vector (nested) or a `[raw quoted?]` token pair
   (leaf). Coercion to typed values happens later in `coerce-tree`,
   once we know the elem-type.

   `pending?` tracks whether the current builder represents an
   in-progress scalar token (so the delimiter or a close-brace knows whether
   to emit it). It's `true` after any character (or quote) has been
   consumed for the current slot, and `false` at the very start of a
   slot (right after `{` or the delimiter) and after a nested `{…}` is
   absorbed."
  [^String s start delimiter]
  (let [n (.length s)
        delim (char delimiter)]
    (when-not (and (< start n) (= \{ (.charAt s start)))
      (throw (ex-info "Expected `{`"
                      {:error :invalid-text-representation :type "array"
                       :detail "malformed array literal — expected `{`"
                       :input s :at start})))
    (loop [i        (inc start)
           items    []
           current  (StringBuilder.)
           quoted?  false
           in-quote? false
           escape?   false
           pending?  false]
      (when (>= i n)
        (throw (ex-info "Unterminated array literal"
                        {:error :invalid-text-representation :type "array"
                         :detail "unterminated array literal"
                         :input s})))
      (let [c (.charAt s i)]
        (cond
          escape?
          (do (.append current c)
              (recur (inc i) items current quoted? in-quote? false true))

          (and in-quote? (= c \\))
          (recur (inc i) items current quoted? in-quote? true true)

          (and in-quote? (= c \"))
          (recur (inc i) items current quoted? false false true)

          (and (not in-quote?) (= c \"))
          (let [current (if (str/blank? (.toString current))
                          (StringBuilder.)
                          current)]
            (recur (inc i) items current true true false true))

          ;; PostgreSQL ignores whitespace surrounding an array item.
          ;; Once a quoted item closes, only such whitespace may precede
          ;; its delimiter; it is not part of the quoted value.
          (and (not in-quote?) quoted? (Character/isWhitespace c))
          (recur (inc i) items current quoted? false false true)

          (and (not in-quote?) quoted? (not (or (= delim c) (= \} c))))
          (throw (ex-info "Unexpected character after quoted array element"
                          {:error :invalid-text-representation :type "array"
                           :detail "unexpected character after quoted array element"
                           :input s :at i}))

          ;; Leading whitespace belongs to array syntax, not to an
          ;; unquoted token. Trailing whitespace is removed by coerce-token.
          (and (not in-quote?) (not pending?) (Character/isWhitespace c))
          (recur (inc i) items current quoted? false false false)

          ;; Nested array — recurse, then continue from after `}`. The
          ;; slot is closed by the sub-array, so reset pending? to
          ;; false: a following `,` must not emit a phantom empty
          ;; token, and a following `}` closes the outer array
          ;; cleanly. Only valid at the start of a slot; mid-token
          ;; `{` would only come from a malformed string.
          (and (not in-quote?) (not pending?) (= c \{))
          (let [sub (parse-tree s i delim)]
            (recur (+ i (long (:consumed sub)))
                   (conj items (:tree sub))
                   (StringBuilder.)
                   false false false false))

          (and (not in-quote?) pending? (= c \{))
          (throw (ex-info "Unexpected `{` mid-token"
                          {:error :invalid-text-representation :type "array"
                           :detail "unexpected `{` mid-token in array literal"
                           :input s :at i}))

          (and (not in-quote?) (= c delim))
          ;; Close the current slot. If pending? is false, the slot
          ;; was a nested array already added to items — nothing to
          ;; close. Otherwise emit the scalar token (quoted or not).
          (recur (inc i)
                 (if pending?
                   (conj items [(.toString current) quoted?])
                   items)
                 (StringBuilder.)
                 false false false false)

          (and (not in-quote?) (= c \}))
          {:tree (if pending?
                   (conj items [(.toString current) quoted?])
                   items)
           :consumed (- (inc i) start)}

          :else
          (do (.append current c)
              (recur (inc i) items current quoted? in-quote? false true)))))))

(defn- token?
  "A `[raw quoted?]` leaf pair from `parse-tree`."
  [node]
  (and (vector? node) (= 2 (count node))
       (string? (first node)) (boolean? (second node))))

(defn- coerce-tree
  "Walk the raw token tree from `parse-tree`, coercing leaf tokens to
   the target element-type. Returns `[coerced-elements dims]` —
   `coerced-elements` is the (possibly nested) vector of typed
   values, `dims` is the per-level size vector. Validates uniform
   shape (rejects ragged arrays the same way PG does)."
  [tree elem-type]
  (letfn [(walk [node]
            (cond
              ;; Leaf pair → scalar value, dims contributes 0 levels.
              (token? node)
              [(coerce-token (first node) (second node) elem-type) []]

              ;; Sub-array → recurse on each element, validate shape.
              (vector? node)
              (let [children   (mapv walk node)
                    child-dims (mapv second children)]
                (when (seq (rest child-dims))
                  (when-not (apply = child-dims)
                    ;; 22P02, as PostgreSQL gives for every malformed
                    ;; array LITERAL; 2202E is its array-subscript error.
                    ;; PostgreSQL also quotes the literal in the
                    ;; message; it is not in scope in this walker, and
                    ;; the SQLSTATE and DETAIL -- which is what a client
                    ;; branches on -- already match.
                    (throw (ex-info "malformed array literal"
                                    {:error :invalid-text-representation
                                     :sqlstate "22P02"
                                     :detail (str "Multidimensional arrays must have"
                                                  " sub-arrays with matching dimensions.")
                                     :dims child-dims}))))
                [(mapv first children)
                 (into [(count node)] (or (first child-dims) []))])

              :else
              (throw (ex-info "Unexpected parse-tree shape"
                              {:error :internal-error
                               :node node}))))]
    (walk tree)))

(defn from-pg-text
  "Parse PG array text format into a PgArray of the given element-type.
   Inverse of `to-pg-text`. Handles:
   - `{}` — empty array
   - `{1,2,3}` — flat 1-D
   - `{{1,2},{3,4}}` — multi-dim (nested braces)
   - `[2:4]={a,b,c}` — non-default lbound
   - `[1:2][1:2]={{1,0},{0,1}}` — non-default multi-dim lbound
   - quoted strings with `,`, `\"`, `\\` escape sequences
   - unquoted `NULL` token → element nil
   Raises on malformed input or ragged shape."
  [^String s elem-type]
  (let [s (str/trim s)
        [body lbounds] (parse-lbound-prefix s)
        body (str/trim body)]
    (when-not (and (str/starts-with? body "{") (str/ends-with? body "}"))
      (throw (ex-info "Invalid array text literal"
                      {:error :invalid-text-representation :type "array"
                       :detail "malformed array literal — must start with `{` and end with `}`"
                       :input s})))
    (let [{:keys [tree]} (parse-tree body 0 (delim-for elem-type))]
      (if (empty? tree)
        (array elem-type [] [0] (or lbounds [1]))
        (let [[coerced dims] (coerce-tree tree elem-type)]
          (array elem-type coerced dims (or lbounds (vec (repeat (max 1 (count dims)) 1)))))))))

(defn render-stored-array
  "Render canonical storage in the reader's session. Older non-ISO temporal
   text has no writer DateStyle metadata, so preserve its wire spelling."
  [value oid]
  (let [elem-oid (types/array-oid->element-oid oid)
        temporal? (#{types/oid-date types/oid-timestamp types/oid-timestamptz} elem-oid)
        canonical? (or (not temporal?)
                       (every? #(or (nil? %)
                                    (#{"infinity" "-infinity"} %)
                                    (re-find #"^\d{4,7}-\d{2}-\d{2}(?:[ T]|$)" %))
                               (flat-elements (from-pg-text value :text))))]
    (if canonical?
      (let [array (binding [types/*date-style* [:iso :ymd]]
                    (from-pg-text value (types/oid->elem-kw elem-oid)))]
        (to-pg-text array oid))
      value)))
