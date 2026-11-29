(ns datahike.pg.sql.database
  "CREATE DATABASE / DROP DATABASE token-driven parser plus the
   `db-from-template` helper used to wire a server-level config
   template to a per-database config.

   JSqlParser 5.x has no AST class for either statement (returns
   `UnsupportedStatement`), so we hand-parse before JSqlParser sees
   the SQL. The grammar accepted is:

     CREATE DATABASE name [WITH] [(] [k [=] v [,]]* [)]
     DROP DATABASE [IF EXISTS] name [WITH (FORCE)]

   `name` is either a bare identifier or a quoted identifier
   (\"...\"). Option values are 'string', \"ident\", number,
   true|false, or a bare identifier.

   Datahike-aware option keys are translated into datahike config:

     BACKEND               -> [:store :backend] keyword
     STORE_ID              -> [:store :id]      string
     PATH                  -> [:store :path]    string (file backend)
     HOST / PORT / USER /  -> [:store :*]       string|long
     PASSWORD / DBNAME       (pg backend)
     SCHEMA_FLEXIBILITY    -> :schema-flexibility keyword
     KEEP_HISTORY          -> :keep-history?    boolean
     INDEX                 -> :index            :datahike.index/<value>

   PostgreSQL-only option keys (OWNER, TEMPLATE, ENCODING, LC_COLLATE,
   LC_CTYPE, LOCALE, LOCALE_PROVIDER, ICU_LOCALE, ICU_RULES,
   COLLATION_VERSION, TABLESPACE, ALLOW_CONNECTIONS, CONNECTION_LIMIT,
   IS_TEMPLATE, OID, STRATEGY, REFRESH_COLLATION_VERSION) are silently
   accepted with a NOTICE so pg_dump output round-trips.

   Unknown option names raise `:syntax-error`."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [datahike.api :as d]))

;; ----------------------------------------------------------------------------
;; Tokenizer
;; ----------------------------------------------------------------------------

(defn- skip-ws ^long [^String sql ^long i ^long n]
  (loop [i i]
    (cond
      (>= i n) i
      (Character/isWhitespace (.charAt sql i)) (recur (unchecked-inc i))
      :else i)))

(defn- skip-line-comment ^long [^String sql ^long i ^long n]
  (loop [i i]
    (cond
      (>= i n) i
      (= \newline (.charAt sql i)) (unchecked-inc i)
      :else (recur (unchecked-inc i)))))

(defn- skip-block-comment ^long [^String sql ^long i ^long n]
  (loop [i (+ i 2) depth 1]
    (cond
      (>= i n) i
      (and (< (+ i 1) n) (= \/ (.charAt sql i)) (= \* (.charAt sql (inc i))))
      (recur (+ i 2) (inc depth))
      (and (< (+ i 1) n) (= \* (.charAt sql i)) (= \/ (.charAt sql (inc i))))
      (let [d (dec depth)]
        (if (zero? d) (+ i 2) (recur (+ i 2) d)))
      :else (recur (unchecked-inc i) depth))))

(defn tokenize
  "Tokenize a SQL string into a vector of [kind text-or-value] pairs.
   Tokens: :ident :string :num :bool :eq :comma :lparen :rparen :semicolon."
  [^String sql]
  (let [n (.length sql)]
    (loop [i 0 toks []]
      (let [i (skip-ws sql i n)]
        (cond
          (>= i n) toks

          ;; -- line comment
          (and (< (+ i 1) n) (= \- (.charAt sql i)) (= \- (.charAt sql (inc i))))
          (recur (skip-line-comment sql (+ i 2) n) toks)

          ;; /* block comment */
          (and (< (+ i 1) n) (= \/ (.charAt sql i)) (= \* (.charAt sql (inc i))))
          (recur (skip-block-comment sql i n) toks)

          (= \, (.charAt sql i)) (recur (unchecked-inc i) (conj toks [:comma ","]))
          (= \( (.charAt sql i)) (recur (unchecked-inc i) (conj toks [:lparen "("]))
          (= \) (.charAt sql i)) (recur (unchecked-inc i) (conj toks [:rparen ")"]))
          (= \= (.charAt sql i)) (recur (unchecked-inc i) (conj toks [:eq "="]))
          (= \; (.charAt sql i)) (recur (unchecked-inc i) (conj toks [:semicolon ";"]))

          ;; E'string' — PostgreSQL's escape-string literal, where a
          ;; backslash introduces a C-style escape. COPY's own options
          ;; are written this way in the wild (`DELIMITER E'\t'`,
          ;; `ESCAPE E'\\'`), and without this the `E` lexed as an
          ;; identifier and the option parser reported a syntax error
          ;; against a perfectly ordinary statement.
          (and (or (= \E (.charAt sql i)) (= \e (.charAt sql i)))
               (< (inc i) n)
               (= \' (.charAt sql (inc i))))
          (let [sb (StringBuilder.)
                end (loop [j (+ i 2)]
                      (cond
                        (>= j n) j

                        (= \' (.charAt sql j))
                        ;; '' is still a quote, as in an ordinary literal.
                        (if (and (< (unchecked-inc j) n)
                                 (= \' (.charAt sql (unchecked-inc j))))
                          (do (.append sb \') (recur (+ j 2)))
                          j)

                        (and (= \\ (.charAt sql j)) (< (unchecked-inc j) n))
                        (let [c (.charAt sql (unchecked-inc j))]
                          (case c
                            \b (do (.append sb \backspace) (recur (+ j 2)))
                            \f (do (.append sb \formfeed) (recur (+ j 2)))
                            \n (do (.append sb \newline) (recur (+ j 2)))
                            \r (do (.append sb \return) (recur (+ j 2)))
                            \t (do (.append sb \tab) (recur (+ j 2)))
                            ;; Anything else after a backslash is itself:
                            ;; that is what makes E'\\' one backslash and
                            ;; E'\'' one quote.
                            (do (.append sb c) (recur (+ j 2)))))

                        :else (do (.append sb (.charAt sql j))
                                  (recur (unchecked-inc j)))))]
            (recur (unchecked-inc (long end)) (conj toks [:string (.toString sb)])))

          ;; 'string'  — ANSI-style: '' inside is an escaped quote
          (= \' (.charAt sql i))
          (let [sb (StringBuilder.)
                end (loop [j (unchecked-inc i)]
                      (cond
                        (>= j n) j
                        (= \' (.charAt sql j))
                        (if (and (< (unchecked-inc j) n)
                                 (= \' (.charAt sql (unchecked-inc j))))
                          (do (.append sb \') (recur (+ j 2)))
                          j)
                        :else (do (.append sb (.charAt sql j)) (recur (unchecked-inc j)))))]
            (recur (unchecked-inc (long end)) (conj toks [:string (.toString sb)])))

          ;; "ident"   — quoted identifier; preserves case
          (= \" (.charAt sql i))
          (let [end (loop [j (unchecked-inc i)]
                      (cond
                        (>= j n) j
                        (= \" (.charAt sql j)) j
                        :else (recur (unchecked-inc j))))]
            (recur (unchecked-inc (long end)) (conj toks (with-meta [:ident (subs sql (unchecked-inc i) end)] {:quoted? true}))))

          ;; Single-char operators / wildcards. We don't need a real
          ;; expression parser at this layer — just need to surface
          ;; these characters as their own tokens so downstream
          ;; consumers (notably the COPY parser's FORCE_NULL * /
          ;; FORCE_NOT_NULL * forms and types/parse-create-domain's
          ;; CHECK-expr round-tripping) can recognise them. Without
          ;; this the unrecognised-char branch silently drops them.
          ;; Multi-char operators (>=, <=, <>, !=) are emitted as one
          ;; token by recognising the second char and combining.
          (#{\* \+ \/ \% \< \> \! \~ \^ \|} (.charAt sql i))
          (let [c1 (.charAt sql i)
                c2 (when (< (unchecked-inc i) n) (.charAt sql (unchecked-inc i)))
                two-char? (or (and (or (= c1 \<) (= c1 \>) (= c1 \!)) (= c2 \=))
                              (and (= c1 \<) (= c2 \>))
                              (and (= c1 \|) (= c2 \|)))]
            (if two-char?
              (recur (+ i 2)
                     (conj toks [:ident (str c1 c2)]))
              (recur (unchecked-inc i)
                     (conj toks [:ident (str c1)]))))

          :else
          (let [end (loop [j i]
                      (cond
                        (>= j n) j
                        (let [c (.charAt sql j)]
                          (or (Character/isLetterOrDigit c) (= \_ c) (= \. c) (= \- c)))
                        (recur (unchecked-inc j))
                        :else j))
                t (subs sql i end)]
            (if (= end i)
              ;; an unrecognised char — just skip it, treats it as a separator
              (recur (unchecked-inc i) toks)
              (recur (long end) (conj toks
                                      [(cond
                                         (re-matches #"[+-]?\d+" t) :num
                                         (#{"true" "TRUE"} t) :bool
                                         (#{"false" "FALSE"} t) :bool
                                         :else :ident)
                                       t])))))))))

;; ----------------------------------------------------------------------------
;; CREATE DATABASE / DROP DATABASE parsers
;; ----------------------------------------------------------------------------

(defn- ident-eq? [tok lower]
  (and (= :ident (first tok))
       (= lower (str/lower-case (second tok)))))

(defn parse-create-database
  "Parse a tokenised CREATE DATABASE statement. Returns:
     {:db-name str
      :if-not-exists? bool
      :options [[lower-case-key value] ...]}

   The grammar is intentionally lenient — `WITH` is optional, `(...)`
   is optional, `=` between key and value is optional, `,` between
   pairs is optional. Each option value is decoded as the right
   Clojure type (string for 'literal', long for digits, boolean for
   true/false, raw string otherwise)."
  [toks]
  (let [[c d & rest1] toks]
    (when-not (and (ident-eq? c "create") (ident-eq? d "database"))
      (throw (ex-info "not a CREATE DATABASE statement"
                      {:error :syntax-error :got [c d]})))
    (let [[if-ne? rest2] (if (and (ident-eq? (first rest1) "if")
                                  (ident-eq? (second rest1) "not")
                                  (ident-eq? (nth rest1 2 nil) "exists"))
                           [true (drop 3 rest1)]
                           [false rest1])
          name-tok (first rest2)
          db-name (when name-tok (second name-tok))
          rest3 (rest rest2)
          rest4 (if (ident-eq? (first rest3) "with") (rest rest3) rest3)
          [rest5 paren?] (if (= :lparen (ffirst rest4))
                           [(rest rest4) true]
                           [rest4 false])]
      (loop [t rest5 opts []]
        (let [t (if (= :comma (ffirst t)) (rest t) t)
              t (if (= :semicolon (ffirst t)) (rest t) t)]
          (cond
            (empty? t)
            {:db-name db-name :if-not-exists? if-ne? :options opts}

            (and paren? (= :rparen (ffirst t)))
            {:db-name db-name :if-not-exists? if-ne? :options opts}

            (= :ident (ffirst t))
            (let [k (str/lower-case (second (first t)))
                  t1 (rest t)
                  t2 (if (= :eq (ffirst t1)) (rest t1) t1)
                  [vt vv] (first t2)
                  v (case vt
                      :string vv
                      :num (Long/parseLong vv)
                      :bool (Boolean/parseBoolean vv)
                      :ident (cond
                               (#{"true" "TRUE"} vv) true
                               (#{"false" "FALSE"} vv) false
                               :else vv)
                      vv)]
              (recur (rest t2) (conj opts [k v])))

            :else
            {:db-name db-name :if-not-exists? if-ne? :options opts}))))))

(defn parse-drop-database
  "Parse a tokenised DROP DATABASE statement. Returns:
     {:db-name str :if-exists? bool}

   `WITH (FORCE)` is silently accepted but ignored — Datahike
   connections are released as part of the drop regardless."
  [toks]
  (let [[d1 d2 & rest1] toks]
    (when-not (and (ident-eq? d1 "drop") (ident-eq? d2 "database"))
      (throw (ex-info "not a DROP DATABASE statement"
                      {:error :syntax-error :got [d1 d2]})))
    (let [[if-exists? rest2] (if (and (ident-eq? (first rest1) "if")
                                      (ident-eq? (second rest1) "exists"))
                               [true (drop 2 rest1)]
                               [false rest1])
          db-name (some-> (first rest2) second)]
      {:db-name db-name :if-exists? if-exists?})))

;; ----------------------------------------------------------------------------
;; Option → datahike config translator
;; ----------------------------------------------------------------------------

(def ^:private pg-only-options
  "PostgreSQL-only options that we silently accept (with NOTICE) so
   pg_dump output and ORM-emitted CREATE DATABASE statements round-trip."
  #{"owner" "template" "encoding" "lc_collate" "lc_ctype" "locale"
    "locale_provider" "icu_locale" "icu_rules" "collation_version"
    "tablespace" "allow_connections" "connection_limit" "is_template"
    "oid" "strategy" "refresh_collation_version"})

(def ^:private datahike-options
  "Map of option-name (lowercase) → fn [config value] → config."
  {"backend"            (fn [c v] (assoc-in c [:store :backend] (keyword v)))
   "store_id"           (fn [c v] (assoc-in c [:store :id] v))
   "path"               (fn [c v] (assoc-in c [:store :path] v))
   "host"               (fn [c v] (assoc-in c [:store :host] v))
   "port"               (fn [c v] (assoc-in c [:store :port]
                                            (if (number? v) v (Long/parseLong (str v)))))
   "user"               (fn [c v] (assoc-in c [:store :user] v))
   "password"           (fn [c v] (assoc-in c [:store :password] v))
   "dbname"             (fn [c v] (assoc-in c [:store :dbname] v))
   "schema_flexibility" (fn [c v] (assoc c :schema-flexibility (keyword v)))
   "keep_history"       (fn [c v] (assoc c :keep-history? (boolean v)))
   "index"              (fn [c v] (assoc c :index (keyword "datahike.index" v)))})

(defn options->config
  "Apply parsed options on top of `server-template`. Returns
     {:config datahike-config :notices [str ...]}.
   Throws `:syntax-error` on an unknown non-pg option."
  [server-template options]
  (let [notices (volatile! [])
        cfg (reduce
             (fn [c [k v]]
               (cond
                 (contains? datahike-options k)
                 ((get datahike-options k) c v)

                 (contains? pg-only-options k)
                 (do (vswap! notices conj
                             (str "option \"" k "\" accepted for PostgreSQL "
                                  "compatibility but ignored"))
                     c)

                 :else
                 (throw (ex-info (str "unknown option \"" k
                                      "\" in CREATE DATABASE")
                                 {:error :syntax-error :option k}))))
             server-template
             options)]
    {:config cfg :notices (vec @notices)}))

;; ----------------------------------------------------------------------------
;; Template → hook helper
;; ----------------------------------------------------------------------------

(defn- interpolate-name
  "Replace `{{name}}` in any string value within `tmpl` with `db-name`."
  [tmpl db-name]
  (walk/postwalk
   (fn [x]
     (if (and (string? x) (.contains ^String x "{{name}}"))
       (str/replace x "{{name}}" db-name)
       x))
   tmpl))

(defn- ensure-store-id
  "All konserve backends require a UUID `:id` in `:store`. If the
   merged config lacks one, generate a fresh UUID. (Operators who
   explicitly want a deterministic id can set `STORE_ID` in the
   CREATE DATABASE WITH clause or supply `:id` in the template.)"
  [cfg]
  (if (get-in cfg [:store :id])
    cfg
    (assoc-in cfg [:store :id] (java.util.UUID/randomUUID))))

(def ^:private value-cap-keys
  "Datahike's value-size config keys. Any one of them (including a `0`,
   which disables that cap) counts as a deliberate choice."
  #{:value-caps :max-string-length :max-bytes-length
    :max-float-array-length :max-double-array-length
    :max-tuple-string-length})

(defn ensure-value-caps
  "Default a server-created database to UNBOUNDED value sizes unless the
   operator's template says otherwise.

   Datahike leaves value-size caps opt-in and warns once per
   `create-database` that they are unset. The nudge is aimed at Datalog
   applications; for a PostgreSQL surrogate the answer is not the
   `:value-caps :default` preset, because that is Datomic parity — 4096
   characters for a string — and PostgreSQL's `text` is bounded only by
   the 1GB varlena limit. Adopting the preset would reject values a real
   PostgreSQL accepts, so we record the unbounded choice explicitly
   (`:max-string-length 0` disables the cap) rather than inherit a
   silent 4096.

   An operator who wants caps sets them in the template and keeps them."
  [cfg]
  (if (some #(contains? cfg %) value-cap-keys)
    cfg
    (assoc cfg :max-string-length 0)))

(defn db-from-template
  "Build an `:on-create-database` hook from a server-level config
   template. The returned fn receives `[db-name parsed-options]`,
   merges options over the template, interpolates `{{name}}`,
   ensures a UUID `:id`, then runs `d/create-database` and
   `d/connect` and returns the connection.

   Example template:
     {:store {:backend :memory}
      :schema-flexibility :write
      :keep-history? false}

   With `{{name}}` interpolation:
     {:store {:backend :file :path \"/var/lib/dh/{{name}}\"}
      :schema-flexibility :write}"
  [server-template]
  (fn db-create-hook [db-name parsed-options]
    (let [{:keys [config]} (options->config server-template parsed-options)
          resolved (-> config
                       (interpolate-name db-name)
                       ensure-store-id
                       ensure-value-caps)]
      (d/create-database resolved)
      (d/connect resolved))))

(defn db-delete-from-template
  "Build an `:on-delete-database` hook that mirrors `db-from-template`:
   release the conn and delete ITS backing store.

   The store is the one the conn was opened on, read from the conn.
   Rebuilding it from the template, as this did, gave an in-memory store
   a FRESH random `:id` (`ensure-store-id`), so `delete-database`
   deleted a store that never existed -- silently, under the catch --
   and the dropped database stayed in the memory backend's registry,
   reachable for the life of the process. pg_regress creates and drops a
   fixture database per file; a run kept every one of them, about 400k
   datoms each, and that is why its harness restarted the server every
   30 files."
  [_server-template]
  (fn db-delete-hook [_db-name conn _parsed-options]
    (let [config (:config (d/db conn))]
      (try (d/release conn) (catch Throwable _))
      (d/delete-database config))))
