;; Run via bb compiler-warnings. Loading namespaces exercises interop in code
;; that the ordinary unit tests may never execute.
(require '[clojure.java.io :as io]
         '[clojure.string :as str])

(let [paths (for [root ["src" "test"]
                  file (file-seq (io/file root "datahike"))
                  :when (str/ends-with? (.getName file) ".clj")]
              (str/replace (str (.relativize (.toPath (io/file root)) (.toPath file)))
                           java.io.File/separator "/"))
      source-paths (set paths)
      ;; Clojure gives reflection and case warnings a resource path, but
      ;; prints only the source basename for a primitive recur mismatch.
      basenames (set (map #(.getName (io/file %)) paths))
      diagnostics (java.io.StringWriter.)]
  (binding [*warn-on-reflection* true
            *err* (java.io.PrintWriter. diagnostics)]
    (doseq [path (sort paths)]
      (require (-> path (str/replace #"\.clj$" "") (str/replace "/" ".")
                   (str/replace "_" "-") symbol))))
  (let [warnings (filter (fn [line]
                           (or (some->> (re-find #"^(?:Reflection|Performance) warning, ([^:]+):" line)
                                        second source-paths)
                               (some->> (re-find #"^([^:]+):\d+ recur arg for primitive" line)
                                        second basenames)))
                         (str/split-lines (str diagnostics)))]
    (doseq [warning warnings] (println warning))
    (when (seq warnings)
      (throw (ex-info "Project compiler warnings" {:warnings (count warnings)}))))
  (println "Checked" (count paths) "project namespaces for compiler warnings."))
(shutdown-agents)
