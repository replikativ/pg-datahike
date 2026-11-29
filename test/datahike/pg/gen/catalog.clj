(ns datahike.pg.gen.catalog
  "Generates src/datahike/pg/pg_catalog.edn from a PostgreSQL source
   checkout's catalog data files (src/include/catalog/*.dat), the same
   files genbki.pl builds the bootstrap catalogs from.

   The catalog tables pg-datahike resolves against -- types, casts,
   functions, operators -- come from here and only from here, so they
   cannot drift from the PostgreSQL release we claim to be. Regenerate
   with `bb gen-catalog [path-to-postgres-source]` after moving to a new
   release; `pg-catalog-generated-test` fails when the committed file
   was edited by hand, or when it disagrees with a checkout present at
   the default path.

   Only the columns resolution needs are kept, and type references are
   resolved to OIDs the way genbki's BKI_LOOKUP does."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]))

(def default-source ".internal/postgres-REL_18_6")

(def output-path "src/datahike/pg/pg_catalog.edn")

;; ---------------------------------------------------------------------------
;; .dat reader
;;
;; A .dat file is a Perl array of hashes: `{ key => 'value', ... },`.
;; Values are single-quoted with backslash escapes; `#` starts a comment
;; outside a quoted string.

(defn- parse-dat [^String text]
  (let [n (count text)]
    (loop [i 0, row nil, rows (transient [])]
      (if (>= i n)
        (persistent! rows)
        (let [c (.charAt text i)]
          (cond
            (= c \#) (let [e (str/index-of text "\n" i)]
                       (recur (long (if e (inc e) n)) row rows))
            (= c \{) (recur (inc i) {} rows)
            (= c \}) (recur (inc i) nil (conj! rows row))
            (and row (Character/isLetter c))
            (let [m (re-matcher #"\G([a-z_0-9]+)\s*=>\s*'" text)]
              (.region m i n)
              (when-not (.lookingAt m)
                (throw (ex-info "unparseable .dat entry" {:at i})))
              (let [k (keyword (.group m 1))
                    sb (StringBuilder.)
                    end (loop [j (.end m)]
                          (let [ch (.charAt text j)]
                            (cond
                              (= ch \\) (do (.append sb (.charAt text (inc j))) (recur (+ j 2)))
                              (= ch \') (inc j)
                              :else (do (.append sb ch) (recur (inc j))))))]
                (recur (long end) (assoc row k (str sb)) rows)))
            :else (recur (inc i) row rows)))))))

(defn- read-dat [src table]
  (parse-dat (slurp (io/file src "src/include/catalog" (str table ".dat")))))

;; ---------------------------------------------------------------------------
;; Tables

(def ^:private collation-oids
  "pg_collation.dat: the collations pg_type.dat refers to by name."
  {"default" 100 "C" 950 "POSIX" 951})

(defn- ->bool [s] (= "t" s))

(def ^:private build-constants
  "The symbols pg_type.dat writes for a length, with the values of a
   default 64-bit build (pg_config_manual.h, configure)."
  {"NAMEDATALEN" 64 "SIZEOF_POINTER" 8})

(defn- types
  "pg_type rows, with the array types genbki generates from
   `array_type_oid` (Catalog.pm GenerateArrayTypes: `_name`, category A,
   varlena, element's collation and delimiter)."
  [src]
  (let [rows (read-dat src "pg_type")
        base (for [r rows]
               {:oid (parse-long (:oid r))
                :typname (:typname r)
                :typlen (or (build-constants (:typlen r)) (parse-long (:typlen r)))
                :typtype (or (:typtype r) "b")
                :typcategory (:typcategory r)
                :typispreferred (->bool (:typispreferred r "f"))
                :typdelim (:typdelim r ",")
                :typelem (:typelem r)
                :typcollation (get collation-oids (:typcollation r) 0)
                :array-oid (some-> (:array_type_oid r) parse-long)
                :typarray (:typarray r)
                ;; The I/O and support functions, as regproc names ("-"
                ;; for none, pg_type.h's BKI_DEFAULT(-)).
                :typinput (:typinput r)
                :typoutput (:typoutput r)
                :typreceive (:typreceive r "-")
                :typsend (:typsend r "-")
                :typmodin (:typmodin r "-")
                :typmodout (:typmodout r "-")
                :typanalyze (:typanalyze r "-")
                :typsubscript (:typsubscript r "-")
                ;; ALIGNOF_POINTER is 'd' on the 64-bit builds this mirrors
                :typalign (if (= "ALIGNOF_POINTER" (:typalign r)) "d" (:typalign r))
                ;; FLOAT8PASSBYVAL is true on the 64-bit builds this mirrors
                :typbyval (contains? #{"t" "FLOAT8PASSBYVAL"} (:typbyval r))
                :typstorage (:typstorage r "p")})
        arrays (for [t base :when (:array-oid t)]
                 {:oid (:array-oid t)
                  :typname (str "_" (:typname t))
                  :typlen -1
                  :typtype "b"
                  :typcategory "A"
                  :typispreferred false
                  :typdelim (:typdelim t)
                  :typelem (:typname t)
                  :typcollation (:typcollation t)
                  ;; Catalog.pm GenerateArrayTypes: BKI_ARRAY_DEFAULT where
                  ;; pg_type.h gives one, the element's value otherwise, and
                  ;; INT alignment unless the element needs DOUBLE.
                  :typinput "array_in"
                  :typoutput "array_out"
                  :typreceive "array_recv"
                  :typsend "array_send"
                  :typmodin (:typmodin t)
                  :typmodout (:typmodout t)
                  :typanalyze "array_typanalyze"
                  :typsubscript "array_subscript_handler"
                  :typalign (if (= "d" (:typalign t)) "d" "i")
                  :typbyval false
                  :typstorage "x"})
        all (concat base arrays)
        name->oid (into {} (map (juxt :typname :oid)) all)]
    (->> all
         (map (fn [t]
                (-> t
                    (dissoc :array-oid)
                    (update :typelem #(if % (name->oid %) 0))
                    ;; array_type_oid, or an explicit typarray (record)
                    (assoc :typarray (or (:array-oid t)
                                         (some-> (:typarray t) name->oid)
                                         0)))))
         (sort-by :oid)
         vec)))

(defn- type-lookup
  "genbki's BKI_LOOKUP(pg_type): a type name to its OID; `-`/`0` is none."
  [types]
  (let [m (into {} (map (juxt :typname :oid)) types)]
    (fn [s]
      (cond (or (nil? s) (= "0" s) (= "-" s)) 0
            (re-matches #"\d+" s) (parse-long s)
            :else (or (get m s) (throw (ex-info "unknown type name" {:name s})))))))

(defn- casts [src type-oid]
  (->> (read-dat src "pg_cast")
       (map (fn [r] {:source (type-oid (:castsource r))
                     :target (type-oid (:casttarget r))
                     :context (:castcontext r)
                     :method (:castmethod r)
                     :func (:castfunc r)}))
       (sort-by (juxt :source :target))
       vec))

(defn- procs [src type-oid]
  (->> (read-dat src "pg_proc")
       (map (fn [r]
              (let [args (if (str/blank? (:proargtypes r))
                           []
                           (mapv type-oid (str/split (str/trim (:proargtypes r)) #"\s+")))]
                {:oid (parse-long (:oid r))
                 :proname (:proname r)
                 :language (:prolang r)
                 :args args
                 :ret (type-oid (:prorettype r))
                 :kind (:prokind r "f")
                 :strict (->bool (:proisstrict r "t"))
                 :volatile (:provolatile r "i")
                 :retset (->bool (:proretset r "f"))
                 :variadic (type-oid (:provariadic r "0"))})))
       (sort-by :oid)
       vec))

(defn- operators [src type-oid]
  (let [rows (read-dat src "pg_operator")
        key-of (fn [r] [(:oprname r) (type-oid (:oprleft r "0")) (type-oid (:oprright r))])
        by-key (into {} (map (juxt key-of #(parse-long (:oid %)))) rows)
        ;; BKI_LOOKUP_OPT(pg_operator): `name(left,right)`, NONE for a
        ;; missing side; absent is 0.
        op-oid (fn [s]
                 (if (or (nil? s) (= "0" s))
                   0
                   (let [[_ nm l r] (re-matches #"(.+)\((\w+),(\w+)\)" s)
                         side #(if (= "NONE" %) 0 (type-oid %))]
                     (or (get by-key [nm (side l) (side r)])
                         (throw (ex-info "unknown operator" {:ref s}))))))]
    (->> rows
         (map (fn [r] {:oid (parse-long (:oid r))
                       :oprname (:oprname r)
                       :kind (:oprkind r "b")
                       :left (type-oid (:oprleft r "0"))
                       :right (type-oid (:oprright r))
                       :result (type-oid (:oprresult r))
                       :code (:oprcode r)
                       :com (op-oid (:oprcom r))
                       :negate (op-oid (:oprnegate r))
                       :rest (:oprrest r "-")
                       :join (:oprjoin r "-")}))
         (sort-by :oid)
         vec)))

(defn- source-version [src]
  (let [configure (slurp (io/file src "configure.ac"))]
    (second (re-find #"AC_INIT\(\[PostgreSQL\], \[([^\]]+)\]" configure))))

(def ^:private bootstrap-catalog-specs
  [[:opclasses "pg_opclass" [:oid :opcmethod :opcname :opcnamespace :opcowner :opcfamily
                             :opcintype :opcdefault :opckeytype]]
   [:opfamilies "pg_opfamily" [:oid :opfmethod :opfname :opfnamespace :opfowner]]
   [:amops "pg_amop" [:oid :amopfamily :amoplefttype :amoprighttype :amopstrategy
                      :amoppurpose :amopopr :amopmethod :amopsortfamily]]
   [:amprocs "pg_amproc" [:oid :amprocfamily :amproclefttype :amprocrighttype :amprocnum :amproc]]
   [:conversions "pg_conversion" [:oid :conname :connamespace :conowner :conforencoding
                                  :contoencoding :conproc :condefault]]
   [:ts-parsers "pg_ts_parser" [:oid :prsname :prsnamespace :prsstart :prstoken :prsend
                                :prsheadline :prslextype]]
   [:ts-templates "pg_ts_template" [:oid :tmplname :tmplnamespace :tmplinit :tmpllexize]]
   [:ts-dicts "pg_ts_dict" [:oid :dictname :dictnamespace :dictowner :dicttemplate :dictinitoption]]
   [:ts-configs "pg_ts_config" [:oid :cfgname :cfgnamespace :cfgowner :cfgparser]]])

(defn- bki-value [column value]
  (case column
    (:opcname :opfname :amoppurpose :conname :prsname :tmplname :dictname :cfgname) value
    :dictinitoption (when-not (= "_null_" value) value)
    (:opcdefault :condefault) (->bool value)
    (or (parse-long value)
        (throw (ex-info "Invalid numeric catalog value" {:column column :value value})))))

(defn- bootstrap-catalog-rows [bki table columns]
  (let [begin (str "open " table)
        end (str "close " table)
        rows (->> (str/split-lines bki)
                  (drop-while #(not= begin %))
                  rest
                  (take-while #(not= end %)))]
    (when (empty? rows)
      (throw (ex-info "Missing bootstrap catalog rows" {:table table})))
    (mapv (fn [line]
            (let [[_ row] (re-matches #"insert \( (.*) \)" line)
                  values (when row (str/split row #" "))]
              (when-not (= (count columns) (count values))
                (throw (ex-info "Invalid bootstrap catalog row" {:table table :line line})))
              (zipmap columns (map bki-value columns values))))
          rows)))

(defn- bootstrap-catalogs
  "Use PostgreSQL's own BKI generation for catalog-assigned object OIDs."
  [src version]
  (let [include (.getCanonicalFile (io/file src "src/include"))
        catalog-dir (io/file include "catalog")
        makefile (slurp (io/file catalog-dir "Makefile"))
        [_ header-list] (re-find #"(?s)CATALOG_HEADERS :=(.*?)\nGENERATED_HEADERS" makefile)
        headers (mapv #(str (io/file catalog-dir %)) (re-seq #"\w+\.h" header-list))
        tmp (.toFile (java.nio.file.Files/createTempDirectory
                      "pgdh-bki-" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (let [cmd (into ["perl" (.getCanonicalPath (io/file src "src/backend/catalog/genbki.pl"))
                       (str "--include-path=" include "/")
                       (str "--set-version=" (first (str/split version #"\.")))]
                      headers)
            {:keys [exit out err]} (apply shell/sh (into cmd [:dir tmp]))]
        (when-not (zero? exit)
          (throw (ex-info "PostgreSQL catalog generation failed" {:exit exit :out out :err err})))
        (let [bki (slurp (io/file tmp "postgres.bki"))]
          (into {}
                (map (fn [[key table cols]] [key (bootstrap-catalog-rows bki table cols)]))
                bootstrap-catalog-specs)))
      (finally
        (doseq [file (reverse (file-seq tmp))]
          (io/delete-file file))))))

(defn generate
  "The catalog map for the PostgreSQL checkout at `src`."
  [src]
  (let [ts (types src)
        type-oid (type-lookup ts)
        procedures (procs src type-oid)
        language-oids (into {} (map (fn [row] [(:lanname row) (parse-long (:oid row))]))
                            (read-dat src "pg_language"))
        version (source-version src)]
    (merge (bootstrap-catalogs src version)
           {:pg-version version
            :types ts
            :casts (casts src type-oid)
            :procs procedures
     ;; pg_proc.h defaults prolang to internal. Keep explicit overrides
     ;; separate so the main routine registry stays compact.
            :proc-languages (into []
                                  (keep (fn [{:keys [oid language]}]
                                          (when language
                                            {:oid oid
                                             :language (or (get language-oids language)
                                                           (throw (ex-info "Unknown routine language"
                                                                           {:language language :oid oid})))})))
                                  procedures)
            :operators (operators src type-oid)})))

(def columns
  "Column order of each table's rows in the generated file."
  (concat
   {:types [:oid :typname :typlen :typtype :typcategory :typispreferred
            :typdelim :typelem :typarray :typcollation
            :typinput :typoutput :typreceive :typsend :typmodin :typmodout
            :typanalyze :typsubscript :typalign :typbyval :typstorage]
    :casts [:source :target :context :method :func]
    :procs [:oid :proname :args :ret :kind :strict :volatile :retset :variadic]
    :proc-languages [:oid :language]
    :operators [:oid :oprname :kind :left :right :result :code :com :negate :rest :join]}
   (map (fn [[key _ cols]] [key cols]) bootstrap-catalog-specs)))

(defn sha256 [^String s]
  (let [md (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" %) (.digest md (.getBytes s "UTF-8"))))))

(defn render-body
  "Everything after the checksum line: one row per line, as a vector in
   `columns` order, so the file stays small and release diffs readable."
  [catalog]
  (str (str/join
        "\n"
        (for [[k cols] columns]
          (str " " k "\n {:columns " (pr-str cols) "\n  :rows\n  ["
               (str/join "\n   " (for [row (get catalog k)]
                                   (pr-str (mapv row cols))))
               "]}")))
       "}\n"))

(defn render
  "The file text. The checksum covers the body, so an edit by hand shows
   without the PostgreSQL source at hand."
  [catalog]
  (let [body (render-body catalog)]
    (str ";; Generated by datahike.pg.gen.catalog from PostgreSQL "
         (:pg-version catalog) " src/include/catalog/*.dat.\n"
         ";; Do not edit: run `bb gen-catalog`.\n"
         "{:pg-version " (pr-str (:pg-version catalog)) "\n"
         " :body-sha256 " (pr-str (sha256 body)) "\n"
         body)))

(defn split-file
  "[checksum body] of a generated file's text."
  [^String text]
  (let [[_ sha body] (re-find #"(?s)\n :body-sha256 \"([0-9a-f]+)\"\n(.*)\z" text)]
    [sha body]))

(defn -main [& [src]]
  (let [src (or src default-source)
        catalog (generate src)]
    (spit output-path (render catalog))
    (println "wrote" output-path "from PostgreSQL" (:pg-version catalog) "--"
             (count (:types catalog)) "types," (count (:casts catalog)) "casts,"
             (count (:procs catalog)) "functions," (count (:operators catalog)) "operators")))
