(ns datahike.test.pg-geometric-test
  "PostgreSQL's geometric types (geo_ops.c).

   They were accepted as whatever text was written: `'garbage'::point`
   answered `garbage` -- a value that is not a point, in a point column,
   reported as success -- and no spelling was canonicalised, so
   `'(1,2),(3,4)'::box` and `'(3,4),(1,2)'::box` were different text for
   the same box.

   `path` could not be spelled at all: JSqlParser reserves the word, so
   `CREATE TABLE t (p path)` was a syntax error and the file that
   declared one lost every statement after it.

   Only `point` had an OID here, so `format_type` reported `text` for
   the other six and every catalog join that asks a column's type got
   the wrong answer.

   This covers input, output and identity. The operators (`&&`, `<->`,
   `~=`, `@>`) are a separate matter.

   Expectations are a PostgreSQL 17 oracle's."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [datahike.pg.server :as pg])
  (:import [java.sql Connection DriverManager SQLException]))

(def ^:dynamic *port* nil)

(defn- fixture [f]
  (pg/reset-lock-registry!)
  (Class/forName "org.postgresql.Driver")
  (let [cfg {:store {:backend :memory :id (java.util.UUID/randomUUID)}
             :max-string-length 0 :schema-flexibility :write :keep-history? false}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          {:keys [^datahike.pg.PgWireServer server]} (pg/start-server {"geo" conn} {:port 0})]
      (try (binding [*port* (.getPort server)] (f))
           (finally (.stop server) (d/release conn) (d/delete-database cfg))))))

(use-fixtures :each fixture)

(defn- jdbc ^Connection []
  (DriverManager/getConnection
   (str "jdbc:postgresql://127.0.0.1:" *port* "/geo?user=x&password=x&sslmode=disable")))

(defn- one [^Connection c sql]
  (with-open [st (.createStatement c) rs (.executeQuery st sql)]
    (when (.next rs) (.getString rs 1))))

(defn- exec! [^Connection c sql]
  (with-open [st (.createStatement c)] (.execute st sql)))

(defn- state-of [^Connection c sql]
  (try (one c sql) nil (catch SQLException e (.getSQLState e))))

(defn- message-of [^Connection c sql]
  (try (one c sql) nil (catch SQLException e (.getMessage e))))

(deftest every-spelling-canonicalises
  (with-open [c (jdbc)]
    (testing "point takes parens or not, and prints the shortest number"
      (is (= "(1,2)" (one c "SELECT '1,2'::point::text")))
      (is (= "(1,2)" (one c "SELECT ' ( 1 , 2 ) '::point::text")))
      (is (= "(1.5,2)" (one c "SELECT '(1.50,2)'::point::text")))
      (is (= "(100,2)" (one c "SELECT '(1e2,2)'::point::text"))))
    (testing "box sorts its corners, so one box is one value"
      ;; box_in prints the upper-right first. Without that the same box
      ;; written two ways compared and grouped as two.
      (is (= "(3,4),(1,2)" (one c "SELECT '(1,2),(3,4)'::box::text")))
      (is (= "(3,4),(1,2)" (one c "SELECT '(3,4),(1,2)'::box::text")))
      (is (= "(3,4),(1,2)" (one c "SELECT '1,2,3,4'::box::text"))))
    (testing "lseg and circle have one output form each"
      (is (= "[(1,2),(3,4)]" (one c "SELECT '(1,2),(3,4)'::lseg::text")))
      (is (= "[(1,2),(3,4)]" (one c "SELECT '((1,2),(3,4))'::lseg::text")))
      (is (= "<(1,2),3>" (one c "SELECT '1,2,3'::circle::text")))
      (is (= "<(1,2),3>" (one c "SELECT '((1,2),3)'::circle::text"))))
    (testing "a path keeps whether it is open or closed"
      (is (= "((1,2))" (one c "SELECT '(1,2)'::path::text")))
      (is (= "[(0,0),(1,1)]" (one c "SELECT '[(0,0),(1,1)]'::path::text")))
      (is (= "((0,0),(1,1))" (one c "SELECT '((0,0),(1,1))'::path::text"))))
    (testing "a line from two points becomes its equation"
      (is (= "{1,2,3}" (one c "SELECT '{1,2,3}'::line::text")))
      (is (= "{1,-1,1}" (one c "SELECT '(1,2),(3,4)'::line::text"))))))

(deftest text-that-is-not-a-shape-is-refused
  (with-open [c (jdbc)]
    ;; Each of these answered with its own input before.
    (is (= "22P02" (state-of c "SELECT 'garbage'::point")))
    (is (= "22P02" (state-of c "SELECT '(1,2'::point")))
    (is (= "22P02" (state-of c "SELECT '(1,2,3)'::point")))
    (is (= "22P02" (state-of c "SELECT 'nonsense'::box")))
    (is (= "22P02" (state-of c "SELECT '(1,2)'::lseg"))
        "an lseg needs two points")))

(deftest path-is-spellable
  ;; JSqlParser reserves the word, so every position it can appear in
  ;; was a syntax error: a column type, a `::` cast and a CAST target.
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE t (id int, p path)")
    (exec! c "INSERT INTO t VALUES (1, '((1,2),(3,4))')")
    (is (= "((1,2),(3,4))" (one c "SELECT p::text FROM t")))
    (is (= "[(1,2),(3,4)]" (one c "SELECT '[(1,2),(3,4)]'::path::text")))
    (is (= "((1,2))" (one c "SELECT CAST('(1,2)' AS path)::text")))
    (testing "and `path` is still an ordinary column name"
      (exec! c "CREATE TABLE u (path text)")
      (exec! c "INSERT INTO u VALUES ('/tmp')")
      (is (= "/tmp" (one c "SELECT path FROM u"))))))

(deftest the-catalog-reports-the-column-type
  ;; Only `point` was mapped to its OID, so `format_type` answered
  ;; `text` for the other six -- and pg_attribute.atttypid, which is
  ;; what a driver reads for ResultSetMetaData, said 25.
  (with-open [c (jdbc)]
    (exec! c (str "CREATE TABLE g (p point, l line, s lseg, b box,"
                  " h path, y polygon, c circle)"))
    (is (= "point,line,lseg,box,path,polygon,circle"
           (one c (str "SELECT string_agg(format_type(atttypid, atttypmod), ','"
                       " ORDER BY attnum) FROM pg_attribute"
                       " WHERE attrelid = 'g'::regclass AND attnum > 0"))))))

(deftest a-written-shape-reads-back-canonical
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE g (id int, p point, b box, h path)")
    (exec! c "INSERT INTO g VALUES (1, '1,2', '(1,2),(3,4)', '[(0,0),(1,1)]')")
    (is (= "(1,2)|(3,4),(1,2)|[(0,0),(1,1)]"
           (one c "SELECT p::text || '|' || b::text || '|' || h::text FROM g")))
    (testing "and a bad one does not get written at all"
      (is (= "22P02" (state-of c "INSERT INTO g VALUES (2, 'garbage', NULL, NULL)")))
      (is (= "1" (one c "SELECT count(*)::text FROM g"))))))

;; ============================================================================
;; Coordinates are float8, and nothing less
;; ============================================================================

(deftest coordinates_are_float8_in_and_out
  ;; `pair_decode` is `float8in` and `pair_encode` is `float8out`. This
  ;; had a private renderer instead, and being private is what made it
  ;; wrong: an integral double went through `(long d)`, so `1e+300`
  ;; printed as 9223372036854775807, and there was no scientific
  ;; notation at all. `point_tbl` -- which `test_setup` builds and seven
  ;; other regression files read -- has both `(1e+300,Inf)` and
  ;; `(1e-300,-1e-300)`, so the file lost every statement after it.
  (with-open [c (jdbc)]
    (testing "the fixed-vs-scientific threshold is float8out's"
      (is (= "(1e+300,1)" (one c "select '(1e+300,1)'::point")))
      (is (= "(1e+15,100000000000000)" (one c "select '(1e15,1e14)'::point")))
      (is (= "(1e-300,1e-05)" (one c "select '(1e-300,0.00001)'::point")))
      (is (= "(1.2345678901234567e+19,-0)"
             (one c "select '(12345678901234567890,-0.0)'::point"))))
    (testing "the non-finite spellings float8in accepts"
      ;; `Inf` is the one Java's parseDouble does NOT know, and it is
      ;; how PostgreSQL's own fixture writes it.
      (is (= "(1e+300,Infinity)" (one c "select '(1e+300,Inf)'::point")))
      (is (= "(-Infinity,NaN)" (one c "select '(-inf,nan)'::point")))
      (is (= "(Infinity,-Infinity)" (one c "select '(infinity,-infinity)'::point"))))
    (testing "strtod reads hex, and float8in is strtod"
      (is (= "(16,2)" (one c "select '(0x10,2)'::point"))))
    (testing "what float8in refuses"
      ;; Java's parseDouble takes a `d`/`f` suffix; PostgreSQL does not.
      (is (= "22P02" (state-of c "select '(1d,2)'::point")))
      (is (= "22P02" (state-of c "select '(1f,2)'::point")))
      (is (= "22P02" (state-of c "select '(1e,2)'::point"))))
    (testing "it is float8out everywhere a coordinate is printed"
      (is (= "(1e+300,2),(0,0)" (one c "select '((0,0),(1e300,2))'::box")))
      (is (= "[(1e+300,Infinity),(0,0)]"
             (one c "select '[(1e+300,Inf),(0,0)]'::lseg")))
      (is (= "<(1e+16,2),300000>" (one c "select '<(1e16,2),3e5>'::circle"))))))

(deftest the-scanner-requires-what-postgresql-requires
  ;; The parsing was `replace every delimiter with a space, split on
  ;; whitespace, check the delimiter shape separately`, which cannot see
  ;; WHERE a character sits. `pair_decode` requires the comma between a
  ;; point's two coordinates, and `path_decode` requires the brackets to
  ;; balance.
  (with-open [c (jdbc)]
    (is (= "22P02" (state-of c "SELECT '(1 2)'::point")))
    (is (= "22P02" (state-of c "SELECT '[(1,2)(3,4)]'::path")))
    (is (= "22P02" (state-of c "SELECT '((1,2)'::polygon")))
    (is (= "22P02" (state-of c "SELECT '(1,2)'::lseg")))
    (testing "but the legal spacings stay legal -- float8in_internal
              skips trailing whitespace before reporting where it
              stopped, so the structural comma is found after the spaces"
      (is (= "(1,2)" (one c "SELECT '( 1 , 2 )'::point")))
      (is (= "(1,2)" (one c "SELECT '  (1,2)  '::point")))
      (is (= "(1,2)" (one c "SELECT '1,2'::point"))))))

(deftest line-through-two-points-uses-line-construct
  ;; Not `divide through by the leading non-zero coefficient` -- that
  ;; stored a different value from PostgreSQL for every slope but +/-1,
  ;; and `[(1,2),(3,4)]` (slope 1) is why a sweep missed it.
  (with-open [c (jdbc)]
    (is (= "{2,-1,-1}" (one c "SELECT '(1,1),(3,5)'::line")))
    (is (= "{2,-1,-1}" (one c "SELECT '(3,5),(1,1)'::line")))
    (testing "vertical is x = C and horizontal is y = C"
      (is (= "{-1,0,0}" (one c "SELECT '(0,0),(0,5)'::line")))
      (is (= "{0,-1,0}" (one c "SELECT '(0,0),(5,0)'::line"))))
    (testing "line_in's two specific messages, which were generic"
      (is (= "ERROR: invalid line specification: A and B cannot both be zero"
             (message-of c "SELECT '{0,0,1}'::line")))
      (is (= "ERROR: invalid line specification: must be two distinct points"
             (message-of c "SELECT '(1,2),(1,2)'::line"))))))

(deftest box-reorders-with-float8-lt-not-with-max
  ;; `float8_lt` is `!isnan(a) && (isnan(b) || a < b)` -- NaN is LARGER
  ;; than everything, and each coordinate is reordered independently.
  ;; max/min propagate NaN into both corners instead.
  (with-open [c (jdbc)]
    (is (= "(NaN,1),(1,0)" (one c "SELECT '(NaN,0),(1,1)'::box")))
    (is (= "(NaN,1),(1,0)" (one c "SELECT '(1,1),(NaN,0)'::box")))
    (testing "the documented four-number form, which was refused"
      (is (= "(3,4),(1,2)" (one c "SELECT '(1,2,3,4)'::box"))))))

(deftest coordinates_are_range_checked_everywhere
  ;; `Double/parseDouble` saturates; strtod reports ERANGE. And the
  ;; character class gating path and polygon excluded the letters of
  ;; Inf, NaN and 0x, so the non-finite and hex work reached five of the
  ;; seven types.
  (with-open [c (jdbc)]
    (is (= "22003" (state-of c "SELECT '(1e400,2)'::point")))
    (is (= "22003" (state-of c "SELECT '(1e-400,2)'::point")))
    (is (= "[(1,Infinity)]" (one c "SELECT '[(1,Inf)]'::path")))
    (is (= "[(1,2),(16,4)]" (one c "SELECT '[(1,2),(0x10,4)]'::path")))
    (is (= "((1,NaN),(2,3))" (one c "SELECT '((1,NaN),(2,3))'::polygon")))
    (is (= "((1,2),(16,4))" (one c "SELECT '((1,2),(0x10,4))'::polygon")))
    (testing "circle_in rejects a negative radius and must accept NaN"
      (is (= "22P02" (state-of c "SELECT '<(0,0),-1>'::circle")))
      (is (= "<(0,0),NaN>" (one c "SELECT '<(0,0),NaN>'::circle"))))))

(deftest the-comparison-surface-is-pg_operator-s
  ;; There is no btree opclass for ANY geometric type in PostgreSQL --
  ;; `select count(*) from pg_opclass where opcintype::regtype::text in
  ;; (...) and opcmethod = 403` is 0 -- so "canonical text, therefore
  ;; text order is the type's order" was false for all seven. The
  ;; operators that exist compare AREA, LENGTH or POINT COUNT, and
  ;; several spellings have no operator at all.
  (with-open [c (jdbc)]
    (testing "box and circle compare by AREA, not by text"
      (is (= "t" (one c "SELECT '(0,0),(1,4)'::box = '(0,0),(2,2)'::box")))
      (is (= "f" (one c "SELECT '(0,0),(10,1)'::box < '(0,0),(2,2)'::box")))
      (is (= "t" (one c "SELECT '<(0,0),2>'::circle = '<(99,99),2>'::circle")))
      (is (= "t" (one c "SELECT '<(0,0),3>'::circle < '<(0,0),10>'::circle"))))
    (testing "path by POINT COUNT, lseg by LENGTH, line after scaling"
      (is (= "t" (one c "SELECT '[(0,0),(1,1)]'::path = '[(9,9),(8,8)]'::path")))
      (is (= "t" (one c "SELECT '[(0,0),(1,1),(2,2)]'::path > '[(9,9),(8,8)]'::path")))
      (is (= "t" (one c "SELECT '[(0,0),(3,4)]'::lseg < '[(0,0),(0,6)]'::lseg")))
      (is (= "t" (one c "SELECT '{1,2,3}'::line = '{2,4,6}'::line"))))
    (testing "and the spellings PostgreSQL does not have are 42883 --
              point has no =, box has no <>, line has no <>, polygon has
              none of the six"
      (is (= "42883" (state-of c "SELECT '(1,2)'::point = '(1,2)'::point")))
      (is (= "42883" (state-of c "SELECT '(1,2)'::point < '(1,3)'::point")))
      (is (= "42883" (state-of c "SELECT '(0,0),(1,4)'::box <> '(0,0),(2,2)'::box")))
      (is (= "42883" (state-of c "SELECT '{1,2,3}'::line <> '{2,4,6}'::line")))
      (is (= "42883" (state-of c (str "SELECT '((0,0),(1,1),(2,0))'::polygon "
                                      "= '((0,0),(1,1),(2,0))'::polygon"))))
      (testing "point does have <>"
        (is (= "t" (one c "SELECT '(1,2)'::point <> '(1,3)'::point")))))))

(deftest sorting-grouping-and-dedup-have-no-operator-either
  ;; With no btree opclass there is nothing to sort or group by. These
  ;; silently succeeded on the canonical text, in an order that is not
  ;; PostgreSQL's for any of the seven.
  (with-open [c (jdbc)]
    (exec! c "CREATE TABLE zg (id int, p point, b box)")
    (exec! c (str "INSERT INTO zg VALUES (1,'(1,2)','(0,0),(10,1)'), "
                  "(2,'(1,2)','(0,0),(2,2)')"))
    (is (= "42883" (state-of c "SELECT b FROM zg ORDER BY b")))
    (is (= "42883" (state-of c "SELECT id FROM zg ORDER BY p")))
    (is (= "42883" (state-of c "SELECT DISTINCT p FROM zg")))
    (is (= "42883" (state-of c "SELECT p, count(*) FROM zg GROUP BY p")))
    (is (= (str "ERROR: could not identify an ordering operator for type box"
                "\n  Hint: Use an explicit ordering operator or modify the query.")
           (message-of c "SELECT b FROM zg ORDER BY b")))
    (is (= "ERROR: could not identify an equality operator for type point"
           (message-of c "SELECT DISTINCT p FROM zg")))
    (testing "but a comparison that DOES exist still filters"
      (is (= "1" (one c "SELECT id FROM zg WHERE b = '(0,0),(10,1)'::box"))))))

(deftest length-is-geometric-for-lseg-and-path
  ;; `length` answered with the CHARACTER COUNT of the canonical text --
  ;; 13 for `[(0,0),(3,4)]`, where PostgreSQL says 5. A plausible number
  ;; and no error. The value cannot say which it is, because a geometric
  ;; value IS text; only the static type can.
  (with-open [c (jdbc)]
    (is (= "5" (one c "SELECT length('[(0,0),(3,4)]'::lseg)")))
    (testing "a closed path includes the segment back to the first point"
      (is (= "12" (one c "SELECT length('((0,0),(3,4),(3,0))'::path)")))
      (is (= "9" (one c "SELECT length('[(0,0),(3,4),(3,0)]'::path)"))))
    (testing "and length() on text is untouched"
      (is (= "3" (one c "SELECT length('abc')"))))))

(deftest containment-and-overlap-are-not-false
  ;; `&&`, `@>` and `<@` on two geometric values reached the
  ;; array/jsonb fall-through, where neither operand is an array or
  ;; jsonb, so the answer was a bare `false` -- all 21 of PostgreSQL's
  ;; pairs for these three operators, silently wrong.
  (with-open [c (jdbc)]
    (testing "box: overlap and containment, both directions"
      (is (= "t" (one c "SELECT '(0,0),(1,1)'::box && '(0,0),(2,2)'::box")))
      (is (= "f" (one c "SELECT '(0,0),(1,1)'::box && '(5,5),(6,6)'::box")))
      (is (= "t" (one c "SELECT '(0,0),(5,5)'::box @> '(1,1),(2,2)'::box")))
      (is (= "t" (one c "SELECT '(1,1),(2,2)'::box <@ '(0,0),(5,5)'::box")))
      (is (= "t" (one c "SELECT '(0,0),(5,5)'::box @> '(1,1)'::point")))
      (is (= "f" (one c "SELECT '(6,6)'::point <@ '(0,0),(5,5)'::box"))))
    (testing "circle, by centre distance against the radii"
      (is (= "t" (one c "SELECT '<(0,0),3>'::circle && '<(4,0),2>'::circle")))
      (is (= "f" (one c "SELECT '<(0,0),3>'::circle && '<(9,0),2>'::circle")))
      (is (= "t" (one c "SELECT '<(1,0),2>'::circle <@ '<(0,0),5>'::circle")))
      (is (= "t" (one c "SELECT '(1,1)'::point <@ '<(0,0),5>'::circle"))))
    (testing "a point on a line or a segment"
      (is (= "t" (one c "SELECT '(1,1)'::point <@ '{1,-1,0}'::line")))
      (is (= "f" (one c "SELECT '(1,2)'::point <@ '{1,-1,0}'::line")))
      (is (= "t" (one c "SELECT '(1,1)'::point <@ '[(0,0),(2,2)]'::lseg")))
      (is (= "f" (one c "SELECT '(5,5)'::point <@ '[(0,0),(2,2)]'::lseg")))
      (is (= "t" (one c "SELECT '[(0,0),(2,2)]'::lseg <@ '{1,-1,0}'::line")))
      (is (= "t" (one c "SELECT '[(1,1),(2,2)]'::lseg <@ '(0,0),(5,5)'::box")))
      (is (= "f" (one c "SELECT '[(1,9),(2,9)]'::lseg <@ '(0,0),(5,5)'::box"))))
    (testing "point in polygon -- point_inside's crossing-number walk,
              which counts a point ON the boundary as inside"
      (let [sq "'((0,0),(5,0),(5,5),(0,5))'::polygon"]
        (is (= "t" (one c (str "SELECT '(1,1)'::point <@ " sq))))
        (is (= "f" (one c (str "SELECT '(9,9)'::point <@ " sq))))
        (is (= "f" (one c (str "SELECT '(-1,-1)'::point <@ " sq))))
        (is (= "t" (one c (str "SELECT '(0,0)'::point <@ " sq))))
        (is (= "t" (one c (str "SELECT '(5,2)'::point <@ " sq))))
        (is (= "t" (one c (str "SELECT " sq " @> '(1,1)'::point")))))
      (is (= "t" (one c "SELECT '(2.5,2.5)'::point <@ '((0,0),(5,0),(0,5))'::polygon")))
      (is (= "f" (one c "SELECT '(4,4)'::point <@ '((0,0),(5,0),(0,5))'::polygon"))))
    (testing "the three polygon-to-polygon pairs refuse rather than
              answering false -- PostgreSQL HAS them and this does not"
      (is (= "0A000" (state-of c (str "SELECT '((0,0),(1,1),(2,0))'::polygon && "
                                      "'((0,0),(1,1),(2,0))'::polygon")))))
    (testing "and a pair PostgreSQL does not have is 42883, not false"
      (is (= "42883" (state-of c "SELECT '(1,2)'::point && '(1,2)'::point"))))
    (testing "arrays and jsonb are untouched"
      (is (= "t" (one c "SELECT '{1,2}'::int[] && '{2,3}'::int[]")))
      (is (= "t" (one c "SELECT '{1,2}'::int[] @> '{2}'::int[]")))
      (is (= "t" (one c "SELECT '{\"a\":1}'::jsonb @> '{\"a\":1}'::jsonb"))))))

(deftest lseg-constructs-from-two-points
  ;; `lseg(point, point)`. lseg.sql's only remaining divergence was this
  ;; function missing: `INSERT INTO LSEG_TBL VALUES (lseg(point(11, 22),
  ;; point(33,44)))` failed with `function lseg(point, point) does not
  ;; exist`, the row was absent, and the later `select *` counted 7 rows
  ;; where PostgreSQL counts 8.
  ;;
  ;; Expectations are PostgreSQL 17's, from lseg.out.
  (with-open [c (jdbc)]
    (is (= "[(11,22),(33,44)]" (one c "SELECT lseg(point(11, 22), point(33,44))"))
        "PG's canonical lseg form, brackets and no spaces")
    (testing "the arguments may be any point spelling, including text"
      (is (= "[(1,2),(3,4)]" (one c "SELECT lseg('(1,2)', '(3,4)')"))))
    (testing "strict, as PG's own is"
      (is (nil? (one c "SELECT lseg(point(11,22), NULL)")))
      (is (nil? (one c "SELECT lseg(NULL, NULL)"))))
    (testing "a malformed point RAISES rather than being smuggled into an lseg"
      ;; The reason this routes each argument through point input instead
      ;; of concatenating two strings.
      (is (= "22P02" (state-of c "SELECT lseg('garbage', point(1,2))")))
      (is (= "22P02" (state-of c "SELECT lseg(point(1,2), '(1,')"))))
    (testing "the result is an lseg, usable where one is expected"
      (exec! c "CREATE TABLE lseg_ctor (s lseg)")
      (exec! c "INSERT INTO lseg_ctor VALUES (lseg(point(11, 22), point(33,44)))")
      (is (= "[(11,22),(33,44)]" (one c "SELECT s FROM lseg_ctor")))
      (is (= "1" (one c "SELECT count(*) FROM lseg_ctor"))
          "the row PostgreSQL's row count was missing"))))
