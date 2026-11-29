(ns datahike.test.pg-catalog-cache-basis-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [datahike.db.interface :as dbi]
            [datahike.pg.schema :as schema]
            [datahike.pg.server :as pg]
            [datahike.pg.sql :as sql]
            [datahike.pg.sql.catalog :as catalog]
            [datahike.pg.sql.catalog-read :as catalog-read]
            [datahike.pg.sql.catalog-relation-read :as relation-read]
            [datahike.pg.sql.stmt :as stmt])
  (:import [datahike.pg PgWireServer$QueryHandler PgWireServer$QueryResult]))

(defn- with-db [f]
  (let [config {:store {:backend :memory :id (random-uuid)}
                :schema-flexibility :write}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (try
        (d/transact conn [{:db/ident :cache_test/value
                           :db/valueType :db.type/string
                           :db/cardinality :db.cardinality/one}
                          {:db/ident :pg/typmod
                           :db/valueType :db.type/long
                           :db/cardinality :db.cardinality/one}
                          {:db/ident :pg/type
                           :db/valueType :db.type/string
                           :db/cardinality :db.cardinality/one}])
        (f conn)
        (finally (d/release conn) (d/delete-database config))))))

(defn- values [db]
  (set (d/q '[:find [?v ...] :where [_ :cache_test/value ?v]] db)))

(deftest prepared-relation-probes-follow-the-visible-schema
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [execute (fn [sql]
                        (let [^PgWireServer$QueryResult result (.execute h sql)]
                          (is (nil? (.-error result)) sql)
                          (set (map vec (.-rows result)))))
              query (str "SELECT c.relname, c.relkind FROM pg_class c "
                         "WHERE c.relname IN ('probe', 'later', 'cache_test') "
                         "AND c.relkind IN ('r','v','m') "
                         "AND c.relnamespace = current_schema::regnamespace")]
          (execute "CREATE TABLE probe (id int)")
          (execute "CREATE VIEW probe_view AS SELECT id FROM probe")
          (execute "CREATE MATERIALIZED VIEW probe_mat AS SELECT id FROM probe")
          (let [kinds (str "SELECT relname, relkind FROM pg_class "
                           "WHERE relname IN ('probe','probe_view','probe_mat','pg_class') "
                           "AND relkind IN ('r','v','m')")]
            (is (= #{["probe" "r"] ["probe_view" "v"] ["probe_mat" "m"] ["pg_class" "r"]}
                   (execute kinds))))
          ;; A CTE with the catalog name has its own rows and column types.
          (is (= #{["local" "r"]}
                 (execute (str "WITH pg_class AS (SELECT 'local' AS relname, 'r' AS relkind) "
                               "SELECT c.relname, c.relkind FROM pg_class c "
                               "WHERE c.relname IN ('local') AND c.relkind IN ('r')"))))
          (execute "CREATE SCHEMA audit")
          (execute "CREATE TABLE audit.later (id int)")
          (let [prepared (.parse h query (int-array 0))
                run (fn []
                      (let [^PgWireServer$QueryResult r (.executePrepared h prepared (object-array [nil]))]
                        (is (nil? (.-error r)))
                        (set (map vec (.-rows r)))))
                reads (atom 0)
                original relation-read/rows]
            (with-redefs [relation-read/rows (fn [db plan] (swap! reads inc) (original db plan))]
              (is (= #{["probe" "r"] ["cache_test" "r"]} (run)))
              (execute "SET search_path TO audit, public")
              (is (= #{["later" "r"]} (run)))
              (execute "BEGIN")
              (execute "SAVEPOINT ddl")
              (execute "CREATE TABLE audit.probe (id int)")
              (is (= #{["later" "r"] ["probe" "r"]} (run)))
              (execute "ROLLBACK TO SAVEPOINT ddl")
              (is (= #{["later" "r"]} (run)))
              (execute "COMMIT")
              (is (pos? @reads)))))))))

(deftest enriched-catalogs-preserve-the-current-user-snapshot
  (binding [sql/*catalog-cache* (java.util.HashMap.)]
    (with-db
      (fn [conn]
        (d/transact conn [{:db/id 10000 :cache_test/value "first"}])
        (let [before @conn
              enriched (sql/enrich-db-with-catalogs before (dbi/-schema before) ["pg_class"])]
          (is (= #{"first"} (values enriched)))
          (d/transact conn [[:db/add 10000 :cache_test/value "second"]])
          (let [after @conn]
            (is (= #{"second"}
                   (values (sql/enrich-db-with-catalogs after (dbi/-schema after) ["pg_class"])))))
          (is (= #{"first"} (values enriched))))))
    (with-db
      (fn [conn]
        (d/transact conn [{:cache_test/value "other database"}])
        (is (= #{"other database"}
               (values (sql/enrich-db-with-catalogs @conn (dbi/-schema @conn) ["pg_class"]))))))))

(deftest native-typmod-change-invalidates-enrichment-without-global-clear
  (with-db
    (fn [conn]
      (d/transact conn [[:db/add [:db/ident :cache_test/value] :pg/typmod 12]])
      (let [before @conn
            schema (dbi/-schema before)]
        (is (= 12 (get-in (stmt/enrich-schema-with-pg-array-meta schema before)
                          [:cache_test/value :pg/typmod])))
        (d/transact conn [[:db/add [:db/ident :cache_test/value] :pg/typmod 24]])
        (is (= schema (dbi/-schema @conn)))
        (is (= 24 (get-in (stmt/enrich-schema-with-pg-array-meta schema @conn)
                          [:cache_test/value :pg/typmod])))))))

(deftest translation-cache-tracks-catalog-but-not-ordinary-row-changes
  (binding [sql/*parse-cache* (java.util.HashMap.)]
    (with-db
      (fn [conn]
        (let [text "SELECT value FROM cache_test"
              before (sql/parse-sql text (dbi/-schema @conn) @conn)]
          (is (= :select (:type before)))
          (d/transact conn [{:cache_test/value "new row"}])
          (is (identical? before (sql/parse-sql text (dbi/-schema @conn) @conn)))
          (d/transact conn [[:db/add [:db/ident :cache_test/value] :pg/typmod 16]])
          (is (not (identical? before (sql/parse-sql text (dbi/-schema @conn) @conn)))))
        (is (= :select (:type (sql/parse-sql "SELECT value FROM cache_test"
                                             (dbi/-schema @conn)))))))))

(deftest extension-catalog-rows-are-not-assumed-to-be-metadata-only
  (let [name "pg_cache_basis_extension"]
    (catalog/register-catalog-table!
     name {:schema [{:db/ident :pg_cache_basis_extension/value
                     :db/valueType :db.type/string
                     :db/cardinality :db.cardinality/one}]
           :data-fn (fn [_ db]
                      (mapv #(hash-map :pg_cache_basis_extension/value %) (values db)))})
    (try
      (binding [sql/*catalog-cache* (java.util.HashMap.)]
        (with-db
          (fn [conn]
            (doseq [value ["before" "after"]]
              (d/transact conn [[:db/add 10000 :cache_test/value value]])
              (let [enriched (sql/enrich-db-with-catalogs @conn (dbi/-schema @conn) [name])]
                (is (= #{value}
                       (set (d/q '[:find [?v ...] :where [_ :pg_cache_basis_extension/value ?v]]
                                 enriched)))))))))
      (finally (catalog/unregister-catalog-table! name)))))

(deftest built-in-catalog-reuse-is-local-to-the-simple-statement
  (with-db
    (fn [conn]
      (let [^PgWireServer$QueryHandler handler (pg/make-query-handler conn)
            query (str "SELECT c.relname FROM pg_class c JOIN pg_attribute a "
                       "ON a.attrelid = c.oid WHERE a.attname = 'new_column' "
                       "AND c.relname = 'new_relation'")
            enrich sql/enrich-db-with-catalogs
            calls (atom 0)]
        (with-redefs [sql/enrich-db-with-catalogs (fn [db schema catalogs]
                                                    (swap! calls inc)
                                                    (enrich db schema catalogs))]
          (let [^PgWireServer$QueryResult before (.execute handler query)]
            (is (nil? (.-error before)))
            (is (empty? (.-rows before)))
            (is (= 1 @calls)))
          (let [prepared (.parse handler query (int-array 0))
                ^PgWireServer$QueryResult created (.execute handler "CREATE TABLE new_relation(new_column int)")
                ^PgWireServer$QueryResult after (.executePrepared handler prepared (object-array [nil]))]
            (is (nil? (.-error created)))
            (is (nil? (.-error after)))
            (is (= [["new_relation"]] (mapv vec (.-rows after))))))))))

(deftest scoped-foreign-key-catalog-reads-use-the-execution-snapshot
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [execute (fn [sql]
                        (let [^PgWireServer$QueryResult result (.execute h sql)]
                          (is (nil? (.-error result)) sql)
                          (mapv vec (.-rows result))))
              query (str "SELECT f.conname, p.relname, a.attname FROM pg_constraint f "
                         "JOIN pg_class c ON c.oid = f.conrelid "
                         "JOIN pg_class p ON p.oid = f.confrelid "
                         "JOIN pg_attribute a ON a.attrelid = c.oid AND a.attnum = f.conkey[1] "
                         "WHERE f.contype = 'f' AND c.relname IN ('child','also_absent') "
                         "AND c.relnamespace = current_schema::regnamespace")]
          (doseq [ddl ["CREATE TABLE parent (id int PRIMARY KEY)"
                       "CREATE TABLE child (p int CONSTRAINT public_fk REFERENCES parent)"
                       "CREATE SCHEMA audit"
                       "CREATE TABLE audit.child (p int CONSTRAINT audit_fk REFERENCES public.parent)"]]
            (execute ddl))
          (is (= #{"child" "also_absent"}
                 (get-in (sql/parse-sql query (:schema @conn) @conn true) [:catalog-plan :foreign-key-children])))
          (is (nil? (:catalog-read? (sql/parse-sql query (:schema @conn) @conn))))
          (is (every? #(get-in (:schema @conn) [% :db/index]) [:pg/fk-child-table :pg/fk-parent-table]))
          (let [two-relations (str "SELECT k.conname FROM pg_class t JOIN pg_constraint k "
                                   "ON k.conrelid = t.oid WHERE t.relname = 'child' AND k.contype = 'f'")]
            (is (= #{"child"} (get-in (sql/parse-sql two-relations (:schema @conn) @conn true) [:catalog-plan :foreign-key-children])))
            (is (= #{["public_fk"] ["audit_fk"]} (set (execute two-relations)))))
          (let [plan (.parse h query (int-array 0))
                read-plan (fn []
                            (let [^PgWireServer$QueryResult result
                                  (.executePrepared h plan (object-array [nil]))]
                              (is (nil? (.-error result)))
                              (is (= [19 19 19] (vec (.-columnOids result))))
                              (set (map vec (.-rows result)))))]
            (is (= #{["public_fk" "parent" "p"]} (read-plan)))
            (execute "SET search_path TO audit, public")
            (is (= #{["audit_fk" "parent" "p"]} (read-plan)))
            (execute "BEGIN")
            (execute "SAVEPOINT before_fk")
            (execute "ALTER TABLE audit.child ADD CONSTRAINT new_fk FOREIGN KEY (p) REFERENCES public.parent")
            (is (= #{["audit_fk" "parent" "p"] ["new_fk" "parent" "p"]} (read-plan)))
            (execute "ROLLBACK TO SAVEPOINT before_fk")
            (is (= #{["audit_fk" "parent" "p"]} (read-plan)))
            (execute "COMMIT"))
          (let [scan "SELECT conname FROM pg_constraint WHERE contype = 'f'"]
            (is (= #{["public_fk"] ["audit_fk"]} (set (execute scan)))))
          (let [independent (str "SELECT a.attname FROM pg_class c "
                                 "JOIN pg_constraint f ON c.oid = f.conrelid "
                                 "CROSS JOIN pg_attribute a WHERE c.relname = 'child' AND f.contype = 'f'")]
            (is (nil? (get-in (sql/parse-sql independent (:schema @conn) @conn true) [:catalog-plan :foreign-key-children])))
            (is (some #{["id"]} (execute independent))))
          (execute "SET search_path TO public")
          (is (some? (catalog-read/query-db @conn #{"child"})))
          (schema/set-hint! conn :child/p {:hidden true})
          (is (nil? (catalog-read/query-db @conn #{"child"})))
          (is (empty? (execute query))))))))

(deftest foreign-key-attnums-use-live-names
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (doseq [sql ["CREATE TABLE p (id int PRIMARY KEY)"
                     "CREATE TABLE c (\"........pg.dropped.2........\" int REFERENCES p, spare int)"
                     "ALTER TABLE c DROP COLUMN spare"]]
          (is (nil? (.-error ^PgWireServer$QueryResult (.execute h sql)))))
        (let [sql (str "SELECT f.conkey, a.attnum FROM pg_constraint f "
                       "JOIN pg_class c ON c.oid=f.conrelid "
                       "JOIN pg_attribute a ON a.attrelid=c.oid AND a.attnum=f.conkey[1] "
                       "WHERE f.contype='f' AND c.relname='c'")
              ^PgWireServer$QueryResult result (.execute h sql)]
          (is (nil? (.-error result)))
          (is (= [["{1}" "1"]] (mapv vec (.-rows result)))))
        (is (nil? (.-error ^PgWireServer$QueryResult
                   (.execute h "CREATE TABLE pg (p int REFERENCES p)"))))
        (is (nil? (catalog-read/query-db @conn #{"pg"})))))))

(deftest postgres-abort-restores-table-and-relation-catalog
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [execute (fn [text]
                        (let [^PgWireServer$QueryResult r (.execute h text)]
                          (is (nil? (.-error r)) text)
                          (mapv vec (.-rows r))))
              relation "SELECT oid FROM pg_class WHERE relname = 'disappear'"]
          (execute "CREATE TABLE xacttest (a smallint, b real)")
          (execute "INSERT INTO xacttest VALUES (42, 324.78)")
          (let [original (execute "SELECT * FROM xacttest")]
            (execute "BEGIN")
            (execute "CREATE TABLE disappear (a int4)")
            (is (= 1 (count (execute relation))))
            (execute "DELETE FROM xacttest")
            (is (empty? (execute "SELECT * FROM xacttest")))
            (execute "ABORT")
            (is (empty? (execute relation)))
            (is (= original (execute "SELECT * FROM xacttest")))))))))

(deftest named-information-schema-columns-follow-statement-snapshot
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [run (fn [text]
                    (let [^PgWireServer$QueryResult r (.execute h text)]
                      (is (nil? (.-error r)) (str text " " (.-error r)))
                      r))
              metadata (fn [^PgWireServer$QueryResult r]
                         (mapv vec [(.-columnNames r) (.-columnOids r)
                                    (.-columnTableOids r) (.-columnAttnums r)
                                    (.-columnTypmods r)]))
              rows (fn [^PgWireServer$QueryResult r] (set (map vec (.-rows r))))
              projection (str "SELECT column_name, udt_name, character_maximum_length, is_nullable "
                              "FROM information_schema.columns WHERE ")
              compare-scan (fn [^PgWireServer$QueryResult result pattern]
                             (let [scan (run (str projection "table_name LIKE '" pattern
                                                  "' AND table_schema=current_schema"))]
                               (is (= (metadata scan) (metadata result)))
                               (is (= (rows scan) (rows result)))
                               (rows result)))]
          (run "CREATE TABLE widgets (label varchar(12) NOT NULL, enabled boolean)")
          (run "CREATE TABLE child_widget (weight int) INHERITS (widgets)")
          (let [db @conn
                full (catalog/catalog-data-for "information_schema_columns" (:schema db) db)
                child (catalog/information-schema-column-rows (:schema db) db #{"child_widget"})]
            (is (= (set (filter #(= "child_widget" (:information_schema_columns/table_name %)) full))
                   (set child)))
            (is (contains? (set (map :information_schema_columns/column_name child)) "label")))
          (run "CREATE SCHEMA warehouse")
          (run "CREATE TABLE warehouse.widgets (sku int)")
          (let [query (str projection "table_name='widgets' AND table_schema=current_schema")
                prepared (.parse h query (int-array 0))
                parameterized (.parse h (str projection "table_name=$1 AND table_schema=current_schema")
                                      (int-array [25]))
                read-table (fn []
                             (let [^PgWireServer$QueryResult r
                                   (.executePrepared h prepared (object-array [nil]))]
                               (is (nil? (.-error r)) (.-error r))
                               (compare-scan r "widgets")))
                public-rows #{["db_id" "int8" nil "NO"]
                              ["label" "varchar" "12" "NO"]
                              ["enabled" "bool" nil "YES"]}]
            (is (= {:column-relation "widgets"}
                   (:catalog-plan (sql/parse-sql query (:schema @conn) @conn true))))
            (is (= public-rows (read-table)))
            (is (empty? (compare-scan (run (str projection "table_name='absent' AND table_schema=current_schema"))
                                      "absent")))
            (doseq [name ["widgets" "absent"]]
              (let [^PgWireServer$QueryResult r (.executePrepared h parameterized (object-array [nil name]))]
                (is (nil? (.-error r)))
                (compare-scan r name)))
            (run "SET search_path TO warehouse, public")
            (is (= #{["db_id" "int8" nil "NO"] ["sku" "int4" nil "YES"]}
                   (read-table)))
            (run "SET search_path TO public")
            (run "BEGIN")
            (run "SAVEPOINT before_alter")
            (run "ALTER TABLE widgets ADD COLUMN price numeric(6, 2)")
            (is (contains? (read-table) ["price" "numeric" nil "YES"]))
            (run "ROLLBACK TO SAVEPOINT before_alter")
            (is (= public-rows (read-table)))
            (run "COMMIT")
            (schema/set-hint! conn :widgets/enabled {:hidden true})
            (let [r (run (str projection "table_name='widgets' AND table_schema=current_schema"))]
              (is (= (disj public-rows ["enabled" "bool" nil "YES"])
                     (compare-scan r "widgets"))))))))))

(deftest named-attribute-reads-follow-nullability-and-dropped-columns
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [run (fn [text]
                    (let [^PgWireServer$QueryResult r (.execute h text)]
                      (is (nil? (.-error r)) (str text " " (.-error r)))
                      (mapv vec (.-rows r))))
              query (str "SELECT a.attname, a.attnotnull FROM pg_class c, pg_attribute a "
                         "WHERE c.relname='notnull_tbl1' AND c.relnamespace=current_schema::regnamespace "
                         "AND c.oid=a.attrelid AND a.attisdropped=false "
                         "AND pg_catalog.format_type(a.atttypid,a.atttypmod) NOT IN ('cid','tid','oid','xid') "
                         "AND a.attname NOT IN ('db_id')")
              constraints "select conname, contype, conkey from pg_constraint where conrelid = 'notnull_tbl1'::regclass"]
          (run "CREATE TABLE notnull_tbl1 (a integer NOT NULL, b text)")
          (let [prepared (.parse h query (int-array 0))
                read-cols (fn []
                            (let [^PgWireServer$QueryResult r (.executePrepared h prepared (object-array [nil]))]
                              (is (nil? (.-error r)) (.-error r))
                              (set (map vec (.-rows r)))))]
            (is (= {:attribute-relation "notnull_tbl1"}
                   (:catalog-plan (sql/parse-sql query (:schema @conn) @conn true))))
            (with-redefs [sql/enrich-db-with-catalogs
                          (fn [& _] (throw (AssertionError. "unexpected full catalog scan")))]
              (is (= #{["a" "t"] ["b" "f"]} (read-cols))))
            (let [inner (-> query
                            (str/replace "pg_class c, pg_attribute a"
                                         "pg_class c JOIN pg_attribute a ON c.oid=a.attrelid")
                            (str/replace " AND c.oid=a.attrelid AND" " AND"))
                  outer (str/replace inner " JOIN " " LEFT JOIN ")]
              (is (= {:attribute-relation "notnull_tbl1"}
                     (:catalog-plan (sql/parse-sql inner (:schema @conn) @conn true))))
              (is (= (read-cols) (set (run inner))))
              (is (nil? (:catalog-plan (sql/parse-sql outer (:schema @conn) @conn true)))))
            (run "ALTER TABLE notnull_tbl1 ALTER a DROP NOT NULL")
            (is (= #{["a" "f"] ["b" "f"]} (read-cols)))
            (is (not-any? #(= "notnull_tbl1_a_not_null" (first %)) (run constraints)))
            (run "ALTER TABLE notnull_tbl1 ALTER a SET NOT NULL")
            (run "ALTER TABLE notnull_tbl1 ALTER a SET NOT NULL")
            (is (= [["notnull_tbl1_a_not_null" "n" "{1}"]] (run constraints)))
            (run "BEGIN")
            (run "SAVEPOINT before_drop")
            (run "ALTER TABLE notnull_tbl1 DROP COLUMN b")
            (is (= #{["a" "t"]} (read-cols)))
            (run "ROLLBACK TO SAVEPOINT before_drop")
            (is (= #{["a" "t"] ["b" "f"]} (read-cols)))
            (run "COMMIT")
            (run "CREATE SCHEMA archive")
            (run "CREATE TABLE archive.notnull_tbl1 (label text)")
            (run "SET search_path TO archive, public")
            (is (= #{["label" "f"]} (read-cols)))))))))

(deftest upsert-input-types-follow-the-visible-column-declaration
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [run (fn [sql]
                    (let [r (.execute h sql)]
                      (is (nil? (.error r)) (.error r))
                      (mapv vec (.rows r))))
              upsert (str "INSERT INTO prices VALUES(1,1.239),(2,2.349) "
                          "ON CONFLICT(id) DO UPDATE SET n=excluded.n RETURNING n")]
          (run "CREATE TABLE prices(id int PRIMARY KEY, n numeric(6,2))")
          (let [before @conn
                column #(get-in (#'pg/row-constraint-plan % "prices") [:input-types :prices/n])
                typmod (:pg/typmod (column before))]
            (is (= [["1.24"] ["2.35"]] (run upsert)))
            ;; Change only ident metadata, without triggering SQL DDL invalidation.
            (d/transact conn [[:db/add [:db/ident :prices/n] :pg/typmod (dec typmod)]])
            (is (= [["1.2"] ["2.3"]] (run upsert)))
            (is (= (dec typmod) (:pg/typmod (column @conn))))
            (is (= typmod (:pg/typmod (column before))))
            (is (= 1.24M (stmt/coerce-insert-value 1.239M :prices/n
                                                   (dbi/-schema before) before (column before))))))))))

(deftest drop-table-resolves-the-session-namespace-before-removing-data
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler owner (pg/make-query-handler conn)
                  ^PgWireServer$QueryHandler peer (pg/make-query-handler conn)]
        (let [run (fn [^PgWireServer$QueryHandler h sql]
                    (let [r (.execute h sql)]
                      (is (nil? (.error r)) (.error r))
                      (mapv vec (.rows r))))]
          (run peer "CREATE TABLE prices(n int)")
          (run peer "INSERT INTO prices VALUES(7)")
          (run owner "CREATE TEMP TABLE prices(n int)")
          (run owner "DROP TABLE PRICES")
          (is (= [["7"]] (run peer "SELECT n FROM prices")))
          (is (= [["7"]] (run owner "SELECT n FROM prices")))
          (run owner "CREATE TEMP TABLE prices(n int)")
          (run owner "INSERT INTO prices VALUES(9)")
          (run owner "ALTER TABLE public.prices ADD COLUMN permanent_col int")
          (run owner "ALTER TABLE pg_temp.prices ADD COLUMN local_col int")
          (is (= [[nil]] (run peer "SELECT permanent_col FROM prices")))
          (is (= [[nil]] (run owner "SELECT local_col FROM prices")))
          (is (= "42703" (.-sqlstate (.execute owner "SELECT permanent_col FROM prices"))))
          (run owner "DROP TABLE public.prices")
          (is (= [["9"]] (run owner "SELECT n FROM prices")))
          (is (= "42P01" (.-sqlstate (.execute peer "SELECT n FROM prices"))))
          (run owner "DROP TABLE pg_temp.prices")
          (run peer "CREATE TABLE prices(n int)")
          (run owner "CREATE TEMP TABLE prices(n int)")
          (run owner "SET search_path TO public, pg_temp")
          (run owner "DROP TABLE prices")
          (is (= "42P01" (.-sqlstate (.execute peer "SELECT n FROM prices"))))
          (run owner "DROP TABLE pg_temp.prices"))))))

(deftest qualified-reads-and-writes-keep-their-resolved-relation
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler owner (pg/make-query-handler conn)
                  ^PgWireServer$QueryHandler peer (pg/make-query-handler conn)]
        (let [run (fn [^PgWireServer$QueryHandler h sql]
                    (let [r (.execute h sql)]
                      (is (nil? (.error r)) (.error r))
                      (mapv vec (.rows r))))
              read-sql "SELECT n FROM prices ORDER BY n"]
          (run peer "CREATE TABLE prices(n numeric(6,1))")
          (run peer "INSERT INTO prices VALUES(1.234)")
          (run owner "CREATE TEMP TABLE prices(n numeric(6,2))")
          (run owner "INSERT INTO prices VALUES(2.345)")
          (run owner "INSERT INTO public.prices VALUES(3.456)")
          (is (= [["1.2"] ["3.5"]] (run peer read-sql)))
          (is (= [["2.35"]] (run owner read-sql)))
          (is (= [["1.2" "2.35"] ["3.5" "2.35"]]
                 (run owner (str "SELECT p.n,t.n FROM public.prices p "
                                 "CROSS JOIN pg_temp.prices t ORDER BY p.n"))))
          (run owner "WITH prices AS (SELECT 1 AS v) UPDATE prices SET n=2.45")
          (is (= [["2.45"]] (run owner read-sql)))
          (is (= [["1.2"] ["3.5"]] (run peer read-sql)))
          (run owner "SET search_path TO public, pg_temp")
          (is (= [["1.2"] ["3.5"]] (run owner read-sql)))
          (run owner "UPDATE pg_temp.prices SET n=4.567")
          (is (= [["4.57"]] (run owner "SELECT n FROM pg_temp.prices")))
          (run owner "DELETE FROM public.prices WHERE n=3.5")
          (run owner "RESET search_path")
          (run owner "DELETE FROM prices")
          (is (= [] (run owner read-sql)))
          (is (= [["1.2"]] (run peer read-sql))))))))

(deftest qualified-upsert-can-read-a-temporary-namesake
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [run (fn [sql]
                    (let [r (.execute h sql)]
                      (is (nil? (.error r)) (.error r))
                      (mapv vec (.rows r))))]
          (run "CREATE TABLE items(id int PRIMARY KEY, n int)")
          (run "INSERT INTO items VALUES(1,10)")
          (run "CREATE TEMP TABLE items(id int PRIMARY KEY, n int)")
          (run "INSERT INTO items VALUES(1,20),(2,30)")
          (run (str "INSERT INTO public.items SELECT id,n FROM pg_temp.items "
                    "ON CONFLICT(id) DO UPDATE SET n=excluded.n + 1"))
          (is (= [["1" "21"] ["2" "30"]]
                 (run "SELECT id,n FROM public.items ORDER BY id")))
          (is (= [["1" "20"] ["2" "30"]]
                 (run "SELECT id,n FROM items ORDER BY id"))))))))

(deftest temporary-input-types-invalidate-cached-values
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [run (fn [sql]
                    (let [r (.execute h sql)]
                      (is (nil? (.error r)) (.error r))
                      (mapv vec (.rows r))))
              insert "INSERT INTO prices VALUES(1.239) RETURNING n::text"]
          (run "CREATE TEMP TABLE prices(n numeric(6,1))")
          (is (= [["1.2"]] (run insert)))
          (let [attr (first (filter #(and (qualified-keyword? %)
                                          (str/starts-with? (namespace %) "__dh_pg_temp_")
                                          (= "n" (name %)))
                                    (keys (dbi/-schema @conn))))
                token (.planCacheToken h)]
            (d/transact conn [[:db/add [:db/ident attr] :pg/typmod
                               (inc (:pg/typmod (d/entity @conn attr)))]])
            (is (not= token (.planCacheToken h)))
            (is (= [["1.24"]] (run insert)))))))))

(deftest index-discovery-reuses-its-overlay-and-refreshes-at-execute
  (with-db
    (fn [conn]
      (with-open [^PgWireServer$QueryHandler h (pg/make-query-handler conn)]
        (let [query "SELECT 1 FROM pg_indexes WHERE indexname='probe_idx' AND schemaname=current_schema"
              enrich sql/enrich-db-with-catalogs
              calls (atom 0)
              execute (fn [sql]
                        (let [^PgWireServer$QueryResult r (.execute h sql)]
                          (is (nil? (.error r)) sql)
                          (mapv vec (.rows r))))]
          (execute "CREATE TABLE probe (id int)")
          (with-redefs [sql/enrich-db-with-catalogs (fn [db schema catalogs]
                                                      (swap! calls inc)
                                                      (enrich db schema catalogs))]
            (is (= [] (execute query)))
            (is (= 1 @calls)))
          (let [p (.parse h query (int-array 0))]
            (execute "CREATE INDEX probe_idx ON probe(id)")
            (let [^PgWireServer$QueryResult r (.executePrepared h p (object-array [nil]))]
              (is (nil? (.error r)))
              (is (= [["1"]] (mapv vec (.rows r)))))))))))
