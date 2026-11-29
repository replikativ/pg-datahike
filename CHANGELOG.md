# Changelog

All notable changes to pg-datahike.

## [Unreleased]

### Repeated ORM statements

Literal VALUES upserts can share a target and conflict plan across different
values and batch sizes. Each execution gets its own result counters and
sequence reservations. Recursive UNION queries over a supported integer
anchor list can likewise reuse their plan when the IDs change.

### Recursive reads and upserts

Ordered recursive UNION queries such as Odoo view inheritance can follow
child rows from the current working set. Each statement reads its own
snapshot. Composite upserts reuse the candidate’s column and constraint
metadata. BEFORE INSERT statement triggers run before candidate processing,
and each proposed upsert row runs its BEFORE INSERT row triggers once.

### Temporary tables and permanent namesakes

Queries, row writes and DROP TABLE resolve temporary and permanent namesakes
by schema and search path. This fixes unqualified uppercase DROP removing a
permanent table and schema-qualified INSERT writing into a temporary table.
COPY FROM and TO, TRUNCATE and ALTER TABLE ADD COLUMN also honour the
qualified target. The PostgreSQL 18.6 varchar regression now runs as a
strict whole-file gate.

### Bulk upserts

Multi-row inserts and upserts reuse the target columns’ PostgreSQL type
metadata. Large embedded upserts can commit after reserving sequence values
when those reservations are the only intervening writes.

### PostgreSQL transaction completion

A simple query sends its final command tag after its implicit commit succeeds.
If an explicit COMMIT fails and ends the transaction, ReadyForQuery reports
the connection as idle. Extended Execute sends row data with metadata supplied
by Describe. Extended COPY FROM keeps its rows private until Sync commits the
group. A later command error in the same group rolls the COPY back.

### Transactional index creation and sequence reservations

Rows inserted before an index is created on a new table remain searchable
by that index after commit. Unique indexes enforce those earlier values,
including during subsequent upserts. The fix applies to new transactions.
An existing database written with an incomplete index needs separate assessment.

A migration can create a private serial sequence and reserve IDs from an
existing sequence in the same transaction. Concurrent writes to the same
row or sequence still participate in conflict detection.

Correlated EXISTS predicates now support local integer membership filters
with an independent, single-table IN or NOT IN subquery, including the
group-access query used by Odoo 19.

### Foreign-key catalog lookups

ORM queries that join foreign keys to named tables and their columns can
read metadata for the matching relations from the statement snapshot.
Prepared queries see intervening DDL and savepoint rollback. Explicitly
named column-level foreign keys retain their names in `pg_constraint`.

### Ordinary B-tree expression keys

CREATE INDEX preserves parenthesized scalar expression keys on
non-unique B-tree indexes, including partial indexes. Supported keys
include null and boolean tests, comparisons, numeric addition,
subtraction and multiplication, and text concatenation. Catalogs
expose the expression, its result type, and its position in mixed
keys. pg_dump preserves keys and predicates. Column renames and drops
update their dependent declarations.
Query execution uses Datahike's general access paths.

### Ordinary partial B-tree index declarations

CREATE INDEX accepts predicates on ordinary non-unique B-tree column
keys, including null and boolean tests, simple comparisons, and boolean
combinations. PostgreSQL catalogs and pg_dump preserve the predicate.
Predicates follow column renames and index removal rolls back with a
column drop. Query execution uses Datahike's general access paths.

### Composite unique constraints added by ALTER TABLE

ALTER TABLE ADD UNIQUE enforces a composite key on existing and future
rows. Named constraints and their backing indexes appear in PostgreSQL
catalogs and are available as ON CONFLICT arbiters. Constraint creation
and removal roll back with the surrounding transaction.

### Migration SQL for Odoo

ALTER TABLE widens a bounded varchar column in place, including a
value-preserving USING cast. Keys, indexes, existing rows, and historical
column widths are retained. CREATE VIEW accepts a parenthesized SELECT,
including the correlated query Odoo uses for active devices.

### Foreign-key actions and client metadata

ON DELETE SET NULL clears child keys in the same transaction as the
parent DELETE, including composite keys and actions reached through
CASCADE. Child UPDATE triggers, generated columns, and constraints apply.
PostgreSQL catalogs expose foreign-key action codes and
information_schema.constraint_column_usage. Cached-plan invalidation
errors include the routine field used by asyncpg.

### Migration SQL and JDBC metadata

ALTER TABLE RENAME accepts a sequence target and preserves its counter
and dependencies. ALTER SEQUENCE AS adjusts bounds that match the old
type's limits and validates the current counter. The substring form used
by Odoo’s tax-tag update is supported, and pg_type exposes domain typmods for
clients such as pgJDBC and Metabase.

### Identity restores and updates

INSERT accepts OVERRIDING SYSTEM VALUE, including the statements emitted
by pg_dump --inserts. UPDATE SET identity_column = DEFAULT uses the owned
sequence. GENERATED ALWAYS still rejects explicit values on an UPDATE.

### Session-local time conversion

AT LOCAL uses the session time zone for timestamp and time conversions.
Views and prepared statements use the zone in effect when they execute.

### Identity sequence options and renames

CREATE TABLE accepts sequence options on identity columns and exposes their
values through information_schema.columns. ALTER SEQUENCE RENAME TO keeps
the sequence's counter, catalog identity, and bound defaults.

### Scalar domain defaults apply to omitted values

Omitted columns use their declared default or the default inherited from
their domain. INSERT, UPDATE DEFAULT, COPY, and column backfill share
that lookup. An explicit NULL value stays NULL, and a column declared
DEFAULT NULL can mask a domain default. Sequence expressions keep their
catalog binding, and dumps create the referenced sequences before domains.

### The mirror dates history by the publisher, and its first snapshot no longer has to fit in memory

Four changes to the PostgreSQL logical-replication mirror ([guide](doc/postgres-mirroring.md)).

**History uses the publisher's commit time.** A mirrored transaction was recorded at the moment the mirror applied it, so `SET datahike.as_of` selected by the mirror's clock and every answer was off by the replication lag. Each transaction is now recorded at its PostgreSQL commit timestamp, and the initial snapshot at the publisher's clock just after the snapshot was taken. The mirror's own bookkeeping transactions and a resnapshot after slot loss are still dated by the mirror's clock. A commit whose timestamp is earlier than its predecessor's takes the predecessor's instant, so a point in time selects a prefix of the publisher's commits. A table under schema or table refresh is the exception: its changes are held back until the cutover. Transactions a store already holds keep the instant they were recorded at.

**The initial snapshot is committed in batches.** It was one transaction built in memory, limited to 128 MiB by default, and a larger database needed both a higher `:max-snapshot-bytes` and a larger heap. The copy is now committed about 16 MiB at a time and has no limit unless `:max-snapshot-bytes` is set. A snapshot that stops part-way is discarded and redone on the next attempt, and its slot is dropped on the publisher when the worker can still reach it and had not begun the snapshot's last transaction. Before that transaction the worker checks that the slot is still usable, so a slot invalidated during a long copy no longer leaves a store that cannot resume. Tables with a composite primary key are still checked for uniqueness in memory. The mirror's store lock is also read through the locked descriptor now: reading the marker through a second one released the lock on Linux, and a second worker could have opened a store in use. A second start for the same store in one JVM is refused before it touches the lock file, for the same reason. Refresh and resnapshot staging are unchanged: in memory, bounded by `:max-snapshot-bytes`.

**A slow catch-up no longer pauses the mirror for good.** The initial catch-up, and the cutover of a table or schema refresh, had to finish within ten minutes; otherwise the worker paused until restarted. The limit now measures a stall. While commits are applied there is none, and after ten minutes without one, and without data arriving, the worker reconnects and continues from its checkpoint, reporting `:reason :replication-stalled`.

**A worker ended by a JVM error reports it.** After an `Error` such as an exhausted heap the status kept its last value, for example `:following` with a port, and the CLI never exited. The status is now `:failed` and the CLI exits with status 1.

Status also reports `:queued-replay` as `:enabled` or `:suppressed` when `:max-in-flight-commits` is above one, and `PG_MIRROR_PROBE_QUEUE_DEPTH` runs the PostgreSQL 18 probes with queued replay.

### The server can send a notice

PostgreSQL tells a client about things that are not errors, and the wire layer had no way to say any of them — 1352 `NOTICE` / `WARNING` / `INFO` lines across 73 of PostgreSQL's own regression files went silently missing, and `advisory_lock` sat at 268 of 276 output lines with *every* remaining difference a `WARNING` we could not send.

On the wire a `NoticeResponse` is an `ErrorResponse` with a different type byte, so it shares the same encoder. What it is not is an error: it does not abort the statement and it does not put an open transaction into the failed state. pgjdbc surfaces one as a `SQLWarning`.

A statement collects its notices through `params/notice!` and the handler hangs them on the result, so a notice raised deep in translation or execution reaches the client without the site knowing how. Both protocols carry them, and in the extended one they go into the response buffer rather than straight to the socket — a held statement's `CommandComplete` is drained at Sync, and a notice written directly would jump ahead of an earlier statement's response.

The first things to use it are the `IF EXISTS` / `IF NOT EXISTS` statements that previously passed in silence:

```
DROP TABLE IF EXISTS nope;        NOTICE:  table "nope" does not exist, skipping
DROP FUNCTION IF EXISTS f(int);   NOTICE:  function f(pg_catalog.int4) does not exist, skipping
CREATE TABLE IF NOT EXISTS t (…); NOTICE:  relation "t" already exists, skipping
```

One notice per missing name, as PostgreSQL emits. The function wording is not a slip: PostgreSQL's *notice* goes through `format_procedure` and prints schema-qualified `pg_type` names, while its *error* for the same function says `f(integer)`. Both are reproduced.

`drop_if_exists` goes from 65% to 69% of PostgreSQL's expected output.

### `ONLY t` was accepted and ignored

`SELECT … FROM ONLY t` reads t **without** the tables that inherit from it. JSqlParser accepts the word in a SELECT and silently discards it — the Table it hands back is just `t` — and rejects it outright in a DELETE. So the statement was answered as though `ONLY` had not been written, which is a wrong answer rather than a missing feature: `DELETE FROM ONLY parent` deleted the children's rows too.

It is read from the SQL before the parser, stripped so the parser accepts the statement, and honoured in SELECT, UPDATE and DELETE. A child's row carries every ancestor's row marker as well as its own — that is how the parent sees it at all — so excluding the descendants' markers is exactly what `ONLY` means.

`ONLY` is also part of the row-matching plan cache's key now. It is stripped before parsing, so two statements that differ only by it produce the same parse and would otherwise have shared a plan.

### `t*` parses

`FROM parent*` means "and every table that inherits from it", which is already what a bare `parent` means — PostgreSQL has defaulted to including descendants since 7.1 and keeps the marker for compatibility. It is dropped before parsing, and only after a word that introduces a relation, so `a * b` and `count(*)` are untouched.

`select` goes 72.2% → 82.7%, `create_misc` 38.2% → 50.5%, `select_distinct` 71.1% → 74.4%. With the role and `GRANT` work, `rowsecurity` goes 0% → 55.9% and `stats_ext` 0% → 37.3%.

### Roles, the encoding functions, and GRANT

Four things the regression residual named as the first thing blocking a file.

**`getdatabaseencoding()` and `pg_client_encoding()`.** PostgreSQL's `collate.*` and `copyencoding` tests open by asking the encoding and skip themselves when it is not UTF8; being unable to answer failed the very first statement.

**A role is a real object.** `CREATE`/`DROP ROLE | USER | GROUP`, with `IF EXISTS`, several names at once, `42710` for a duplicate and `42704` for a missing one, the notice for a skipped drop, and a row in `pg_roles`. PostgreSQL's command tags are echoed as it echoes them — `CREATE USER` answers `CREATE ROLE`, but `DROP USER` answers `DROP USER`. Role *options* are read and discarded rather than recorded: this server has one login identity and enforces no privileges, so storing `SUPERUSER` or `NOLOGIN` would be a claim nothing honours.

**`GRANT` is accepted; `REVOKE` is not.** Everything is already permitted here — `has_table_privilege` and its relatives answer `true` unconditionally — so granting more permits nothing new and the statement is honestly a no-op. `REVOKE` is different in kind: it claims to take access away, and a caller told it succeeded has been told something false about who can read their data. Refusing is loud and safe. PostgreSQL's own `privileges` test prints 192 `permission denied` lines this server cannot produce, which is the measure of what a silent `REVOKE` would hide. `privileges` goes from 0% to 67% on the strength of `GRANT` alone.

**`point(x, y)`.** A point *literal* already worked; only the constructor was missing. float8, so `point(1.0,2.0)` prints `(1,2)`.

### The four `collate.*` files were never in scope

`scope.edn` has listed them under `:platform-collation-matrix` all along — their expected output is a property of the server build, not of SQL. The gate's scope parser did not allow a **dot** in a test name, so the exclusion silently matched nothing and all four were being measured.

It surfaced as an apparent catastrophe: `collate.icu.utf8` fell from 63.6% to 0.2% precisely *because* `getdatabaseencoding()` started working — the file now runs its own skip test, finds no ICU collations and quits, against an expected output recorded on a server that did not skip. Fixing the parser leaves 176 application-facing files.

The gate also recycles the server every 30 files: the harness bootstraps a database per file and the server keeps them, so a full run had grown it to 7GB and starved the machine.

### An impossible date is rejected, not rolled

`'1997-13-01'::date` answered the string `1997-13-01` — a date with a thirteenth month — and `'1997-04-31'` quietly became the 30th, `'1997-02-29'` the 28th. Both are now `22008 date/time field value out of range`, as in PostgreSQL, and text that is not a date at all is `22007`.

Two causes, both silent. `DateTimeFormatter` resolves SMART by default, which rolls an out-of-range field into the next month rather than refusing it; the cast now parses with `ResolverStyle/STRICT`. And when nothing could parse the text, the cast returned it unchanged — the passthrough `doc/consolidation-plan.md` lists for Phase 4 — so a date column ended up holding a string that is not a date.

A `BC` date also keeps its era now, in and out: `LocalDate` counts proleptically, where 1 BC is year 0 and 2 BC is −1, while PostgreSQL writes the year of the era with a `BC` suffix.

Found by re-measuring the regression corpus, which is what that measurement is for: `date` had dropped fifteen points.

### A ratchet for the regression baseline

`bb pg-regress-gate` measures every application-facing regression file and fails when one loses ground against `test/integration/postgres-regress/agreement.edn`; `bb pg-regress-measure` rewrites the manifest after a genuine gain.

Agreement is the share of PostgreSQL's expected lines that appear, in order, in ours — `pg_regress` fails a file on any difference, so a pass rate would read zero and say nothing.

The gate has a 3-point tolerance, and that is not slack for regressions: a file whose output is mostly cascade realigns by a point or two whenever anything ahead of its first divergence changes, in either direction. A real regression is several points, or a file dropping off 100%. It also fails when a file stops being measurable at all.

It is deliberately **not** in per-PR CI — all 179 files take about ninety minutes, which would cost more than it catches given that the fuzzer and the unit suite already run there in minutes.

### Triggers, on the BEFORE ROW INSERT path

`CREATE TRIGGER` was a silent no-op. Triggers are stored, fired and dropped now.

```sql
CREATE FUNCTION stamp() RETURNS trigger AS $$
BEGIN NEW.s := 'stamped'; RETURN NEW; END $$ LANGUAGE plpgsql;

CREATE TRIGGER tr BEFORE INSERT ON t FOR EACH ROW EXECUTE PROCEDURE stamp();
```

A trigger is not a function call in a query — it is fired by the **write path**, per row. The hook is the per-row sequence in `constraints/row.clj`, and the placement follows PostgreSQL's: `ExecBRInsertTriggers` runs *ahead of* `ExecConstraints` (`nodeModifyTable.c` 935 / 1118), so a BEFORE trigger may fix up a row that would otherwise fail a constraint.

What a BEFORE ROW trigger **returns is the row that gets written**. `RETURN NEW` writes it with whatever the body assigned to its fields, and `RETURN NULL` suppresses it — and a suppressed row is not counted by the CommandComplete tag either, so `INSERT 0 2` for four offered rows of which two were dropped. Several triggers on one table run in name order, as PostgreSQL runs them.

`NEW` and `OLD` are readable bare or qualified (`NEW.i` and `i`), and `TG_NAME`, `TG_WHEN`, `TG_LEVEL`, `TG_OP`, `TG_TABLE_NAME`, `TG_NARGS` and `TG_ARGV` are in scope. A body's own statements run through the handler that reached it, so a trigger can read the database — and the values it assigns are coerced to their columns' types, since plpgsql computes in text.

The DDL errors match PostgreSQL word for word, all five checked against the oracle: `trigger "a" for relation "t" already exists`, `relation "nosuch" does not exist`, `function nofn() does not exist`, `trigger "a" for table "t" does not exist`, and the `… does not exist, skipping` notice for `IF EXISTS`.

**283 of the 371 `CREATE TRIGGER` statements** in PostgreSQL's own regression corpus parse. The 88 that do not are `REFERENCING … TABLE` (transition tables) and `CONSTRAINT TRIGGER`, both deferrable or statement-scoped in ways the firing path does not model; they keep their `0A000`.

All of the firing matrix except `INSTEAD OF`: `BEFORE` and `AFTER`, `FOR EACH ROW` and `FOR EACH STATEMENT`, over `INSERT`, `UPDATE` and `DELETE`.

- A **BEFORE ROW UPDATE** trigger sees `OLD` and `NEW`, may change `NEW`, and cancels the update for that row by returning NULL. `OLD` and `NEW` are reconstructed from the statement's own operations, the way the constraint pass already reconstructs the post-update row.
- A **BEFORE ROW DELETE** trigger sees `OLD` and vetoes the delete by returning NULL.
- A **statement-level** trigger sees no row and fires once — including when the statement matched nothing, which is most of what they are for.
- An **AFTER ROW** trigger's return value is ignored, as in PostgreSQL: `RETURN NULL` there suppresses nothing.
- **`WHEN (…)`** is evaluated with `NEW` and `OLD` in scope, and a trigger whose condition is false is not fired at all — so a side effect in its body does not happen.
- **`UPDATE OF a, b`** only fires when one of those columns is in the statement's target list.

Row counts follow what was written: an `UPDATE` whose trigger cancelled the only matching row reports `UPDATE 0`.

Every one of the eighteen behaviours above was checked statement-by-statement against a PostgreSQL 17 oracle.

### A plpgsql body plans once, not once per call

A statement inside a function body resolved its variables to their VALUES while it was translated, which made the plan specific to those values, so it could not be cached and every execution re-translated. Measured over 200 rows: a body reading one variable cost **11ms a call**, one reading none **0.3ms** — a 35x gap with nothing else different.

A variable now reaches an embedded statement as a **parameter**: its references are rewritten to `$n` and the values are bound per call, which is how PostgreSQL does it. Variables no longer reach the translator at all, so `*plpgsql-vars*`, both of its arms in the expression translator and the `session-dependent!` marking are gone — this is net less code, and it removes the collision class with the literal→`$N` rewrite that caused `SELECT 0` inside a body to answer the function's first argument.

Two caches on top: the parsed plan, per outer statement (handing `executePrepared` a fresh parse costs 1.5ms against 0.55ms for a reused one), and the rewrite itself, which depends only on the variable NAMES and so is shared by every call and every loop iteration.

| | before | after |
|---|---|---|
| a one-statement body, 200 calls | 2180 ms | **367 ms** |
| a 500-iteration loop (1000 nested statements) | — | **525 ms** (0.53 ms each) |

That is 5.9x, and the loop now runs at the measured floor for executing a prepared statement at all.

A plan is only reused while the snapshot it was translated against still describes the database, so the cache is dropped after any statement that is not a `SELECT`.

### An error inside the compiled fast lane no longer runs the statement twice

`fast-select-prepared` returned nil on **any** exception, which sends the statement down the full path — running it again. For a plpgsql body that raises, the rerun repeats the body's side effects on the way to reporting the same error, and in a recursive call it cost exactly **2^depth** body executions: a runaway recursion took 83 seconds to reach depth 15 and never reached the depth limit at all.

An error that escaped a routine body is now rethrown rather than retried. Only that case: the two lanes do word some PostgreSQL errors differently, and the fallback is load-bearing there — six correlated-subquery expectations and the `unsafe use of new value` enum message all depend on the full path's wording, which is how the narrower rule was found.

Runaway recursion now reports `stack depth limit exceeded` in 0.6 seconds.

### plpgsql

`CREATE FUNCTION … LANGUAGE plpgsql` was a silent no-op. Bodies are parsed and run now.

`pl_gram.y` is the specification for the syntax. What that grammar does — and what `datahike.pg.plpgsql.parse` does — is parse the statement STRUCTURE and hand every embedded expression and query to the SQL layer as source; plpgsql has no expression grammar of its own. **All 258 plpgsql bodies in PostgreSQL's own `src/test/regress` parse.**

The evaluator has two primitives and everything else is control flow: evaluate an expression, and run a statement. Both go through the handler that reached them, so a nested statement shares the transaction, the temporary tables and the session — PostgreSQL's SPI, with the connection it already has. That is why `pl_exec.c` is 9,226 lines and this is not: most of it is memory contexts, plan caching and TupleDesc conversion.

Unlike a `LANGUAGE sql` function, a plpgsql one cannot be inlined — it is imperative, so there is no expression to substitute. It is called once per row, exactly as in PostgreSQL.

Implemented: blocks and nested blocks, `DECLARE` with defaults and types, assignment, `IF`/`ELSIF`/`ELSE`, the `CASE` statement, `LOOP`, `WHILE`, integer `FOR` (with `REVERSE` and `BY`), `FOR … IN <query>`, `FOREACH`, `EXIT`/`CONTINUE` with labels and `WHEN`, `RETURN`, `RETURN NEXT`, `RETURN QUERY`, `PERFORM`, `SELECT … INTO [STRICT]`, `NULL`, and `RAISE` in all four of its forms with `%` formatting, condition names and `USING`.

**A construct the evaluator cannot run is refused at `CREATE FUNCTION`, by name** — `EXECUTE`, exception handlers, cursors and `GET DIAGNOSTICS` — so a gap is a `0A000` against the definition rather than a wrong answer at the call. PostgreSQL validates bodies at definition time too; that is what `check_function_bodies` controls.

`plpgsql` goes from unsupported to **76.8%** of PostgreSQL's expected output, `domain` from 62% to 63.7%.

Five things that had to be got right, each found by running the corpus:

- **A parameter written `$n` is renamed** to `__plpgsql_arg_n` at parse time. It cannot stay `$n`: the translator rewrites *literals* to `$n` placeholders so a plan can be cached across values, so a body's own `$1` is indistinguishable from a `0` the rewriter lifted — `SELECT 0` inside a body came back as the function's first argument.
- **A nested statement clears the caller's prepared-statement bindings.** `*cached-parsed*` is dynamic and was still in scope, so every statement of a body re-ran the *outer* plan, called the function again, and overflowed the stack.
- **Variables are coerced to their declared type on assignment.** A statement gives its result back as text, so `t int := 0` held the string `"0"` and `t + 1` was `'0' + 1`.
- **A loop counter advances before the body runs.** `CONTINUE` leaves the body by throwing, so advancing afterwards meant `CONTINUE WHEN …` never moved the loop on.
- **`INSERT INTO t` is not `SELECT INTO`.** Lifting the `INTO` clause out of every statement turned it into `INSERT  VALUES (…)`.

### A function's result and arguments are typed

Two fixes that apply to any user function used in an expression: the value coming back from a body is cast to the function's declared return type (`2 * f(1)` was a `ClassCastException`), and an argument that translates to a nested form is materialised into its own variable first (`f(1+1)` said "Nested expression forms are not supported").

### A SQL function can be a relation

`SELECT * FROM f(args)` now works for a function this database defines, which is what `inline_set_returning_function` (optimizer/util/clauses.c) does in PostgreSQL: the body is pulled into the range table as a subquery. Here it is rewritten into the derived table it means and materialised the way `FROM (SELECT …) alias` already was, so it joins by value like any other relation.

```sql
CREATE FUNCTION above(m int) RETURNS SETOF int AS $$ SELECT i FROM t WHERE i > m $$ LANGUAGE sql;
SELECT * FROM above(1);                              -- column "above"
SELECT * FROM above(1) AS z;                         -- column "z"
SELECT x.i FROM t x JOIN pairs(2) z ON z.a = x.i;    -- and in a join
```

The columns take the names the **declared return type** gives them, not the ones the body happens to use: `RETURNS TABLE (a int, b text)` is `a`/`b`, `RETURNS SETOF <scalar>` is one column named after the call site, and `RETURNS SETOF <table>` keeps the table's own names.

Not only set-returning functions. PostgreSQL puts *any* function in FROM, and a scalar one is a relation of a single row — `SELECT * FROM getrngfunc1(1) AS t1` is one row in PostgreSQL's own `rangefuncs`, and we both refused it and called it set-returning while doing so.

The arguments are substituted into the body's **source** rather than bound as values: a FROM-clause function's arguments are evaluated once, before its rows exist, and the body is materialised by a separate query that no dynamic binding reaches. Substitution is token-driven, so a parameter's name inside a string literal, a comment or a quoted identifier is left alone, and `t.n` stays a qualified reference. An argument used more than once in the body is refused unless it is a literal or a bare column, since writing it twice would evaluate it twice — the hazard `inline_function` declines over.

### SQL functions run

`CREATE FUNCTION … LANGUAGE sql` was accepted as a silent no-op and every call to one then said the function does not exist. Definitions are stored now, and a call is **inlined** -- which is what PostgreSQL does too: `inline_function` (optimizer/util/clauses.c) substitutes the arguments into the body and never reaches the SQL-function executor for the common case.

```sql
CREATE FUNCTION iadd(a int, b int) RETURNS int AS $$ SELECT a + b $$ LANGUAGE sql;
SELECT i, iadd(i, 10) FROM t;      -- one query, not one call per row
SELECT i FROM t WHERE iadd(i, 0) > 1;
```

Inlining is not an optimisation here, it is the only option: a statement is lowered to one Datalog query, so a per-row callout to a nested executor has nowhere to live. A scalar function over a million rows therefore stays one query.

Two places this deliberately differs from `inline_function`, both in our favour:

- It substitutes the argument's **AST**; we bind its **translated value**. An argument used twice in the body is evaluated once, so `vdiff(random())` with a body of `$1 - $1` is zero. PostgreSQL has to refuse to inline exactly that case (a repeated parameter whose argument is volatile or expensive) and fall back to calling the function.
- It refuses to inline a STRICT function unless the body uses every parameter *and* contains only strict constructs. We inline and guard the result, so the bodies it gives up on still work:

```sql
CREATE FUNCTION f(x int) RETURNS text AS $$ SELECT 'const' $$ LANGUAGE sql STRICT;
SELECT f(NULL);                    -- NULL, not 'const'
```

Overloading is on the declared argument types, as in PostgreSQL. Keying the registry on name and arity alone was not merely a missing feature: `dfunc(int,int)` and `dfunc(text,text)` collided, a call inlined whichever body was stored, and `dfunc('Hi','City')` ran `$1 + $2` over two strings and surfaced a raw `ClassCastException`. PostgreSQL's own `polymorphism` regression test found it. Resolution now filters the overloads of that arity by whether they can take the given arguments, and when every argument is an untyped literal the all-`text` overload wins -- PostgreSQL's unknown-prefers-text rule.

`DROP FUNCTION` works, with the `42883` PostgreSQL words for a missing one (`function iadd(integer, integer) does not exist`, naming the *resolved* types), `42723` for a duplicate signature, and `42725` when a bare name matches several overloads.

A body this server cannot inline is a `0A000` naming the function, never a wrong answer. That covers a body with a FROM clause *and* arguments, a multi-statement `BEGIN ATOMIC` body, `RETURN <expr>`, and a recursive function. A body with a FROM and no arguments splices whole, as a scalar subquery.

A set-returning function used as a relation (`SELECT * FROM f()`) is also `0A000` -- and it used to claim the function did not exist, which was a lie: it is in the registry and `DROP FUNCTION` finds it.

### `sql-type-name->oid`

`cast-oid` resolved a SQL type name to an OID inline. It is now `oid-infer/sql-type-name->oid`, which is what a CAST target, a function's declared argument and its declared return type all go through -- one seam for the single name/OID resolver of Phase 4 to replace, rather than three.


### `SELECT … INTO`, and what `CREATE TABLE … AS` reports

PostgreSQL has two spellings for the same statement, and we answered only one:

```sql
CREATE TABLE t AS SELECT …
SELECT … INTO t                 -- also INTO TABLE t, INTO TEMP t
```

The second never parsed. It does now, and both report the row count they stored — `SELECT 3`, exactly as the SELECT that produced the rows would have. We reported `CREATE TABLE` for every CTAS, so every client saw a row count of zero; `CREATE TABLE IF NOT EXISTS … AS` on an existing table says `CREATE TABLE AS`, as PostgreSQL does when it skips the work.

### `DROP TABLE` of a table that is not there is an error

Without `IF EXISTS`, a name that resolves to nothing is `42P01`, the code `DROP VIEW` and `DROP SEQUENCE` already raised. Silently succeeding hid a typo'd or already-dropped name. Every name is resolved before anything is retracted, so `DROP TABLE good, missing` leaves `good` in place — PostgreSQL's behaviour, and it is why the check cannot simply be made per name as the drop proceeds.

`DROP INDEX` of a missing index now says `index "x" does not exist` rather than the generic `unrecognized index "x"`.

### Three more shapes the parser accepts

Found by replaying PostgreSQL's own regression files statement by statement; each was the first divergence of at least one file.

- **`ORDER BY x USING <`** names the ordering *operator* rather than a direction. For the btree ordering operators that is exactly a direction, so `USING <` / `<=` is `ASC` and `USING >` / `>=` is `DESC`. Any other operator is still refused: we cannot order by an arbitrary operator, and saying so is the truthful answer.
- **Adjacent string literals separated by a newline** are one string: `'first line'` then `' - next line'` is `'first line - next line'`. A run of any length folds.
- **`constraint`, `distinct`, `minus`, `semi`, `unbounded` and `unique` as column labels.** PostgreSQL accepts all six after `AS`; the parser reserved them.

### Query functions resolve per statement, and the process keeps its own resolver

A started server used to install Datahike's `safe-symbol-resolver` for the whole process and register `datahike.pg.sql`, `datahike.pg.secondary` and `datahike.pg.tsearch` with Datahike's function registry. Both were wrong:

- **The embedding application lost its own queries.** The install replaced `datahike.query.resolve/*symbol-resolver*` for good, so after one `start-server` the host's Datalog could no longer call its own functions, most of `clojure.core` or a method by reflection. Datahike's own test suite failed as soon as a pg test started a server in the same JVM.
- **Datahike's clients could call pg-datahike's internals.** That registry is what Datahike's server lets its clients call. Registering whole namespaces registered every public function in them: a read-only client of Datahike's HTTP or Kabel server in the same process could clear the translation and catalog caches, register or remove a catalog table every pg client then sees, and write entries into the translation cache.
- **A handler made without `start-server` had no lock at all.** `make-query-handler` and `make-query-handler-factory` are public, and a server built on them resolved with whatever the process had.

Now `make-query-handler` binds `datahike.pg.resolve/symbol-resolver` around every call into the handler, and nothing is installed or registered. The resolver knows the functions the translator emits, which now live in `datahike.pg.query-fns`, a namespace holding nothing else, plus the two secondary-index and two text-search clauses. After those it falls back to Datahike's `safe-symbol-resolver`, so functions an application registered still resolve. A binding reaches everything a statement does: a connection's calls run on its thread, results are realized before a call returns, and the local writer carries the binding to the writer thread where CHECK and foreign keys are enforced.

The projection interpreter, the one-row CHECK/RETURNING fast path and window aggregates resolve through the same table. They used to read the process's resolver or call `requiring-resolve`. A constant projection head nothing resolves is now an error instead of a silent NULL, and `median(x) OVER ()` works: its unqualified symbol could not be `requiring-resolve`d.

`datahike.pg.sql` no longer re-exports the translator's functions or the `params`, `ctx`, `catalog`, `expr` and `stmt` helpers it used to. Use those namespaces directly. `datahike.pg/register-catalog-table!` and `unregister-catalog-table!` are unchanged.

### DateStyle chooses the output format

`SET DateStyle` was accepted and then ignored: every date and timestamp rendered ISO whatever the session asked for. It is a display style plus a field order, and both halves move independently, so:

```sql
SET DateStyle = 'Postgres, MDY';  SELECT '2000-04-01'::date   -- 04-01-2000
SET DateStyle = 'Postgres, DMY';  SELECT '2000-04-01'::date   -- 01-04-2000
SET DateStyle = 'SQL, MDY';       SELECT '2000-04-01'::date   -- 04/01/2000
SET DateStyle = 'German';         SELECT '2000-04-01'::date   -- 01.04.2000
SET DateStyle = 'Postgres, MDY';  SELECT '2016-09-01 12:00'::timestamp
                                     -- Thu Sep 01 12:00:00 2016
```

`SHOW DateStyle` reports the session's own setting, and `SET datestyle = 'DMY'` changes only the order (`ISO, DMY`).

It is also read from the **startup packet**, which is how libpq passes `PGDATESTYLE` — and how PostgreSQL's own regression suite asks for `Postgres, MDY`. It never sends a `SET`, so honouring only the SET would have left that whole suite rendering in the wrong style.

Both wire protocols render through the session's setting; the extended one has its own row-rendering path, which the first version of this missed.

### Shared advisory locks, the locks we hold, and a database's oid

Measured against PostgreSQL's own `advisory_lock` regression file, three things were missing, and the file sat at 39% of PostgreSQL's output:

- **The shared half of the advisory-lock family** — `pg_advisory_lock_shared` and its four relatives. Two shared holders coexist; an exclusive holder excludes every other session. A session can hold the same object at session *and* transaction level at once, which PostgreSQL keeps as separate holds, so the registry keys a holder by session, level and mode.
- **`pg_locks` never reported anything.** The advisory locks this server holds are now rows there, in PostgreSQL's representation: a one-argument key is `(classid 0, objid, objsubid 1)`, a two-argument key is `(classid, objid, objsubid 2)`, and the mode is `ExclusiveLock` or `ShareLock`.
- **`pg_advisory_unlock_all()` released transaction-level locks too.** It releases the session-level ones; a transaction-level lock is held until the transaction ends.

Also `pg_database.oid`, with the columns a client reads beside it (`encoding`, `datcollate`, `datctype`, `datistemplate`, `datallowconn`, `datconnlimit`, `dattablespace`). PostgreSQL's regression files open with `SELECT oid AS datoid FROM pg_database WHERE datname = current_database() \gset` and then interpolate `:datoid` into every later query — so an absent oid does not cost one row, it leaves the variable unset and psql sends the literal `:datoid` to the server for the rest of the file.

`advisory_lock` now reproduces 268 of PostgreSQL's 276 lines, and every remaining difference is a `WARNING` we have no way to send (the wire layer has no `NoticeResponse`).

### A new table no longer aborts another session's transaction

A statement is lowered against a catalog snapshot, and the write it produces is guarded: if the catalog changed underneath, the write raises 40001 rather than landing against a catalog it was not planned for. The comparison was **equality of the whole catalog**, so any DDL anywhere invalidated every open transaction — another session running `CREATE TABLE other` made a transaction that had touched neither that table nor anything near it fail at COMMIT with *catalog changed while statement was being executed*. PostgreSQL does not.

The difference is examined now, and admitted in exactly one shape: the catalog merely **gained relations**. Nothing the capture held may be missing or changed — in the frozen schema or in the catalog rows — and every added row must belong to an entity the capture did not have, naming relations it did not know.

`ALTER TABLE … ADD COLUMN` therefore does **not** qualify, even on an unrelated table: it changes an existing relation, and a lowered statement may have to see that change (a default, a constraint). A DROP, a RENAME and a type change do not qualify either. The remaining conservatism — an unrelated `ALTER` still aborting where PostgreSQL would not — needs per-statement dependency scoping, which the admission certificate already models for literal INSERT and targeted DELETE.

### The last shape probe is gone, and shape.clj with it

`DatabaseMetaData.getPrimaryKeys` was answered by a **probe**: a handler that recognised pgjdbc's SQL by its shape, regexed `ct.relname = '…'` out of it, read the Datahike schema, and returned a column (`IS_NOT_NULL`) the driver never asked for. Whatever the query said — a different table, a join, a WHERE — the probe answered the same way. Three things were missing before the catalog could answer it itself, and all three are here:

- **`information_schema._pg_expandarray(anyarray)`** — one row per element, as the record `(x, n)`: the element and its 1-based subscript. Two OUT parameters, so PostgreSQL expands it to two *columns* in FROM and yields the *composite* in a SELECT list; `(…).n` selects a field out of it through the same ProjectSet node. Only the schema-qualified spelling resolves, as in PostgreSQL. An `int2vector` argument — `pg_index.indkey`, which is what pgjdbc passes — is read as the vector it is.
- **`pg_index.indnatts` / `indnkeyatts`** — the column counts newer pgjdbc and Metabase bound their primary-key walk with.
- **A `pg_class` row for an implicit index.** `JOIN pg_class ci ON (ci.oid = i.indexrelid)` matched nothing, because only `CREATE INDEX` indexes had one. A primary key's and a unique column's index are relations in PostgreSQL too.

The three catalogs that describe an implicit index — `pg_index`, `pg_indexes`, `pg_class` — each built the list separately and disagreed: `pg_indexes` called a primary key's index `t_id_key` where `pg_index` called it `t_id_pkey`, and PostgreSQL calls it **`t_pkey`**, naming it after the table. They now come from one descriptor list, and `pg_constraint` names a primary key the same way. Two tests that had copied the old spelling are corrected.

With the probe deleted, `shape.clj` has no callers and is deleted: **no SQL statement is answered by recognising its shape any more.**

### The last server shortcuts are translated: advisory locks, pg_sleep, pg_notify

Eight functions were answerable only as a **whole statement** — the classifier matched the sole projection and a handler answered it — so the same call written anywhere else was 42883 on a server where the bare form works:

```sql
SELECT pg_sleep(0), 2                                       -- was 42883
SELECT CASE WHEN pg_try_advisory_lock(1) THEN 'got' END     -- was 42883
```

That second one is how a migration tool (Flyway, Alembic, Ecto, Rails) guards a step, so the shortcut turned the guard into an error.

All eight are ordinary translated functions now, and the shortcuts are deleted — the classifier hands the whole family to the SQL path. `pg_sleep` and `pg_notify` need no session and stay cacheable; the advisory locks read the session id the registry is keyed by from the session-state atom, which is what a Datalog function running off the connection's thread can reach, and their plans are marked session-dependent so they are never shared. The lock registry moved to `datahike.pg.locks`, which the SQL layer can require.

Fixing the quoted form that psycopg2 emits (`SELECT "pg_notify"(…)` — it quotes every identifier it composes) meant fixing function-name folding generally: a quoted name kept its quotes and resolved to nothing, so `SELECT "upper"('a')` was 42883 too. Quoting only prevents case folding, so a quoted name now loses its quotes and keeps its case — and `SELECT "UPPER"('a')` is 42883, as in PostgreSQL, because `pg_proc` holds `upper`.

One asyncpg conformance test comes off the expected-failure list with this: `test_prepare_06_interrupted_close` prepares `SELECT pg_sleep(10)` over the **extended** protocol, which a whole-statement shortcut cannot serve at all.

The semantics are unchanged and checked through the new path: exclusion across sessions, re-entrancy (two locks need two unlocks), the distinct two-key namespace, release at COMMIT for `pg_advisory_xact_lock` and on connection close, and 25P01 for a transaction-level lock outside a transaction. A `void` function renders as the empty string, as in PostgreSQL.

### INSERT then UPDATE in one transaction survives a concurrent commit

A transaction that inserts a row and then updates it — the shape every ORM writes — aborted with 40001 the moment **any** other session committed, in any table, on any row. When another commit lands while a transaction is open, the buffered statements are replayed onto the new base; that replay refused outright whenever the buffer held an insert, because replaying gives the inserted rows fresh speculative entity ids and the map the later statements resolve through still named the old ones. It is rebuilt from the replay report instead.

Measured on the reproduction: four sessions × 25 such transactions, each on its **own** table, aborted 52 of 100 times before and 0 of 100 after, with every row inserted and updated. A read-modify-write (`UPDATE … SET v = v + 1`) under the same concurrency loses nothing: the replay re-evaluates against the fresh base, which is what the rebase is for. A genuine overlap — another session retracting the row this one updates — still aborts with 40001.

### ANY and ALL have one implementation

`x <op> ANY(arr)` / `ALL(arr)` had **four** runtimes: the WHERE path built a two-valued predicate out of `clojure.core`'s operators, the value path carried two copies that recognised only `=` and `<>`, and the equality WHERE branch had a fourth of its own over `pg-arr/member?`. Each had its own idea of how to read an int2vector — which is why one array fix had to be made in three places — and they disagreed with PostgreSQL:

| | was | now |
|---|---|---|
| `SELECT v > ANY(arr)` | 42883, *function any(integer[]) does not exist* | the comparison |
| `WHERE v > ANY(arr)` with a NULL element | XX000 ClassCastException | three-valued |
| `WHERE v > ALL(ARRAY[1,NULL])` | XX000 NullPointerException | three-valued |
| `v <> ANY(i.indkey)` | matched nothing (int2vector unread) | reads the vector |
| `NULL > ANY(ARRAY[]::int[])` | NULL | `f` — an empty array settles it |
| `12 = ANY('12')` | NULL, silently | 22P02 *malformed array literal: "12"*, as PostgreSQL raises |

One Kleene runtime now serves every comparison operator in both positions, with one array reader and one literal expansion; the literal fast path is used only where it is sound (no NULL element) and expands to the **SQL** comparisons rather than `clojure.core`'s, so `v = ANY(…)` over a numeric column no longer misses `1.5` against `1.5M`.

The fuzzer drew only `2 = ANY(arr)` and `2 <> ALL(arr)`, both in WHERE, which is how three runtimes for one construct stayed hidden. Its grammar now draws every operator, in both positions, over a column array, an empty array, a NULL array and literals holding a NULL — and that grammar found the empty-array rule above on the first run.

### The fuzzer checks both protocols on every SELECT

The simple-query path rewrites numeric literals into `$N` before parsing, so that one plan serves a whole statement family; the extended path never re-templates. Those are two different translations of the same statement, and nothing compared them. The select surface now runs each sample over both and compares the pair against PostgreSQL — the templated-vs-untemplated identity check (plan item 0.8).

Result over the 854-sample corpus: **no divergence**. The one disagreement is the known `to_char` refusal, already in the manifest.

### A derived table's column-alias list renames its columns

`FROM (SELECT …) AS s(a,b)` renames the relation's columns, left to right — `SELECT a FROM (SELECT 1 AS x) AS s(a)` reads the renamed column, and `x` is gone. Only the `FROM (VALUES …) AS v(a,b)` path passed those aliases to the materialiser, so every other derived table answered 42703 for the name the query itself declared.

Naming **more** columns than the relation has is now 42P10 (`table "s" has 1 columns available but 2 columns specified`), as in PostgreSQL; naming fewer leaves the rest under their own names.

### A record survives a materialised relation

A derived table, a CTE and a set operation are **materialised**: their rows are run and stored in a speculative db, whose columns hold Datahike scalars. A composite value went in as a Java object and came back out as `datahike.pg.records.PgRecord@6f2b958e` — rendered, compared and read as that string — and `(s.r).f1` raised 42703, *could not identify column "f1" in record data type*:

```sql
SELECT r FROM (SELECT row(7,8) AS r) s          -- datahike.pg.records.PgRecord@…
SELECT (s.r).f1 FROM (SELECT row(7,8) AS r) s   -- 42703
```

It is now stored the way an array column already was: canonical PG text (`(7,8)`, quoting and NULL cells included), plus the field names and OIDs that text drops — `:pg/record-fields`, the record twin of `:pg/array-elem`. So it renders as PostgreSQL renders it, and a field read back out of it keeps its type: `(s.r).f2 + 1` is arithmetic, not a cast error, and a whole-row reference through a derived table still answers `(s.r).s` by name.

This is the outer half of pgjdbc's primary-key query — `(result.keys).x` out of a derived table — one of the three things 0.7's last shape probe needs.

Found while doing it, recorded and not fixed here: **a derived table's column-alias list is ignored** — `SELECT a FROM (SELECT 1 AS x) AS s(a)` is 42703 where PostgreSQL answers 1. Only the `FROM (VALUES …) AS v(a,b)` path passes those aliases through.

### An outer join whose ON clause has no equality

`LEFT JOIN lb b ON true`, `ON (b.y > a.y)`, `ON (b.x <> a.x)`, `ON (b.v = 'p')`, `ON false`, `ON (b.v IS NULL)` — every ON clause that does not relate the two rows by equality was refused with 0A000, `non-equality outer join conditions are not supported`. PostgreSQL answers all of them: it considers every right row for every left row and lets the conditions filter. Most of the ON-clause space looks like that, so the refusal turned away a large part of the language.

The lowering is the equi-join's with the **row-existence marker** in place of the key pattern: the matched branch enumerates the right relation rather than seeking into it, and the unmatched branch null-extends the left rows no right row satisfies, as before. INNER JOIN with the same condition was always supported and is unchanged; RIGHT and FULL reach this path through the rewrite to LEFT.

The two shapes where *no* right row qualifies (`ON false`, `ON (b.v IS NULL)`) answered nothing at all until [replikativ/datahike#1092](https://github.com/replikativ/datahike/pull/1092): the unmatched branch is a negation whose body mentions the left row only through the join variable — a cross product by construction — and the query planner decided such a body's satisfiability *after* projecting to the join variables, where the empty relation that makes it unsolvable has already been dropped. It read as satisfiable and excluded every row. **This release therefore requires the Datahike version carrying that fix.**

### A golden may not record an empty answer

A golden file records what the implementation *did*, so a wrong answer nobody had checked against PostgreSQL became the expectation and then defended itself. Three turned up in one day — `pgjdbc-getColumns-person`, `is-columns-person` and `pgjdbc-getPrimaryKeys-person` — and every one held `:rows []`: a query that a catalog probe, or a type the array reader could not parse, had been answering with nothing.

The goldens test now fails on a probe that answers no rows, since every probe reads a fixture that has tables, columns and a primary key. A probe whose empty answer is genuinely right goes in `may-be-empty`, with the reason.

### An int2vector reads as the vector it is

`a.attnum = ANY(i.indkey)` matched nothing. An int2vector — `pg_index.indkey`, `pg_proc.proargtypes` — is written **space-separated** (`1`, `1 2`) rather than in braces, so the array reader saw a scalar. That is how pgjdbc and Metabase ask which columns an index covers, and both got nothing back.

The ANY/ALL paths that take their array from a **column** now read that form; a literal may not, so `12 = ANY('12')` stays the malformed-array case rather than answering true. `pg_index.indkey` declares its type, and `int2vector` joins the name→OID table.

The fix had to be made in three places, because ANY has three runtime implementations — value position, the WHERE predicate, and the shared `any-all-op-fn`. Recorded as its own item: they should be one.

A third golden turns out to have recorded this bug too: `pgjdbc-getPrimaryKeys-person` held `{:rows []}`, and now holds the `id` PostgreSQL answers.

### A field of a composite value

`(expr).field` was not translated at all — every spelling raised `expression of type RowGetExpression is not supported`, including the whole-row form `(t).col` and the `(f(x)).n` a record-returning function is read with:

```
SELECT (row(1,2)).f1      →  1        SELECT (rc).a FROM rc   →  5
SELECT (row(1,2)).f3      →  42703 could not identify column "f3" in record data type
```

An anonymous ROW's fields are named `f1`, `f2`, … as PostgreSQL names them; a record that carries field names is selected by those, which is what `information_schema._pg_expandarray(…)` will need. A record still does not survive being projected through a derived table (it renders as its Java object), so `(result.KEYS).x` — the outer half of pgjdbc's primary-key query — is not reachable yet; that is recorded on plan item 0.7.

### A parameter inside a derived table or a CTE

```
SELECT * FROM (SELECT id FROM t WHERE id = ?) x          0 rows, for every binding
WITH x AS (SELECT id FROM t WHERE id = ?) SELECT * FROM x      same
```

A relation the translator has to **materialise** — a derived table, a CTE, a set operation — is produced by running its body and storing the rows in a speculative db. That happens while the statement is *parsed*, which under the extended protocol is before Bind: the body saw placeholders rather than values, matched nothing, and the relation came out empty. No error, just no rows.

Literals were fine, which is why it survived: it takes a bound parameter *and* a materialised relation together, and most tests use one or the other. Metabase's column introspection uses both, and got nothing back.

Such a statement is now marked while parsing and re-parsed at Execute with `params/*bound-params*` in scope, where the translator resolves the placeholders inline — the mechanism runtime subqueries already use. The parse-time plan is not cached, since the relation in it is empty.

### NOT NULL reaches the catalog

`name TEXT NOT NULL` came back as `pg_attribute.attnotnull` **false** and `information_schema.columns.is_nullable` **YES**: the catalog derived not-nullness from the primary key alone. Those two columns are what a client reads to decide whether a column may be omitted from an INSERT, and what Hibernate and SQLAlchemy reflect a schema through.

DDL records the constraint as `:pg/not-null` on the column's schema entity, and `(:schema db)` surfaces only the `:db/*` keys — the same blind spot `:pg/type` has, with the same fix: collect it in `schema-hints` and carry it on the column map. `information_schema` also counts a unique-identity column as NOT NULL, which it always was.

Found by a golden file that recorded the wrong answer: `pgjdbc-getColumns-person` had `[]` in it — the empty result the deleted field-metadata probe produced — and regenerating it against the real SQL path showed `name` nullable where PostgreSQL says it is not.

### The column-metadata probe is gone; the catalog answers it

pgjdbc's `ResultSetMetaData` query — the five-way join over `pg_class`, `pg_namespace`, `pg_attribute`, `pg_type` and a LEFT JOIN onto `pg_attrdef` — was recognised by shape and answered by a handler that regexed the `(oid, attnum)` pairs out of the inline `UNION ALL` and resolved them against the Datahike schema. It ran as SQL for the first time today and answers **exactly** what PostgreSQL answers, including `attidentity != '' OR pg_get_expr(d.adbin, d.adrelid) LIKE '%nextval(%'` finding a serial column's default and yielding NULL, not false, where the column has none.

What was keeping it a probe was the LEFT JOIN with a two-column ON, which multiplied one row per column into twenty — fixed in the outer-join work. Second of the three probes (plan item 0.7).

pgjdbc's suite, which drives this query through `ResultSetMetaData`, is unchanged at 275 passed / 0 failed.

### The session functions work in an expression

`pg_backend_pid()` and `txid_current()` were answerable only as a **whole statement** — `classify` matched the sole projection and a handler answered it — so `SELECT pg_backend_pid(), 1` and `WHERE pid = pg_backend_pid()` raised 42883 on a server where `SELECT pg_backend_pid()` works. The same shape the value functions had before they were translated.

Both now translate like any other call and read the session-state atom, which is what a Datalog function running off the connection's thread can still reach: the session carries its backend pid, and a thunk for the transaction id so a prepared statement re-executed later reports the transaction it *runs* in rather than the one it was planned in. The plan is session-dependent, so it never serves another session.

`pg_sleep`, `pg_notify` and the advisory locks stay whole-statement handlers: they need the connection itself at execution, not a value read from it. (Plan item 0.6.)

### A window column keeps its place in a derived table

`SELECT * FROM (SELECT a, row_number() OVER (…) AS rn, b FROM t) x` answered the columns **a, b, rn** — the window value last, shifting every column after it. The window executor appends its values to each row, and the derived-table path read them back in that order; each spec carries the position it had in the SELECT list, and the top-level path has always restored them by it.

Metabase's column introspection is exactly this shape (`row_number() OVER (PARTITION BY a.attrelid ORDER BY a.attnum) AS attnum` in the middle of sixteen columns), so every column after it was one place out.

`window-projection-indices` moves to `datahike.pg.window`, where both paths read it.

### A LIKE pattern that is not a literal, and ESCAPE

In value position the pattern was compiled to a regex at **translate** time, whatever it was. A column, a parameter or NULL arrives there as a logic variable or the null sentinel, and `(str …)` of those compiles to a regex that matches their printed form and nothing else:

```
SELECT s LIKE p FROM t     false for every row, whatever p held
SELECT 'a' LIKE NULL       false, where PostgreSQL answers NULL
```

The WHERE path has always deferred a non-literal pattern to a per-row matcher — pgjdbc rewrites every pattern literal into a parameter under the extended protocol, so it had to. Value position now does the same, three-valued: NULL on either side is NULL, not false.

**`ESCAPE` escaped the wrong character.** JSqlParser hands the clause over as a `StringValue` whose `toString` keeps the quotes, so taking its first character gave `'` — every `ESCAPE x` escaped the quote rather than `x`. `'a%c' LIKE 'a$%c' ESCAPE '$'` answered false, and the same predicate in WHERE answered no rows. Both paths read it through one helper now.

### A LEFT JOIN onto a ref target keeps every left row

`SELECT p.name, c.name FROM person p LEFT JOIN company c ON p.company = c.db_id` answered **no rows at all** when `person/company` is a `:db.type/ref` — an INNER join over the same columns was right, so the relation was there.

The lowering was written for the other direction, the ref's owner on the joined side (`FROM transaction LEFT JOIN posting ON posting.transaction = t.db_id`), and took the joined alias for the ref's owner either way. In this direction that emitted `[?c_eid :person/company ?c_eid]` — entity and value the same variable — and left the right side's own patterns outside the join, where they filtered.

The ON clause now records which side owns the ref, and this direction has its own lowering: one pattern, `[?p_eid :person/company ?c_eid]`, says the whole join; the right side is read through the joined entity variable; and the left row's own ref column stays bound outside, so a row whose ref exists but fails a further ON condition is null-extended rather than dropped.

Reachable only from a Datahike-native schema, which is why no SQL-created fixture and no fuzzer corpus covered it.

### FULL JOIN answers both sides, every time

Three defects, one query:

- **The rewrite mutated a cached AST.** A FULL JOIN is lowered by rewriting it into a LEFT JOIN in place (`setFull false`), and the AST cache hands out the same parsed object for the same SQL — so the FIRST execution answered a FULL JOIN and every later one a plain LEFT JOIN, silently dropping the right-only rows. Which answer you got depended on whether anything had run the statement before. Such a statement now gets its own AST.
- **The halves were combined by subtraction.** The second half ran as a full LEFT JOIN over the swapped tables, and rows equal to one from the first half were removed — which loses a right-only row that happens to equal a left row's projection, and loses duplicates outright. The second half now contributes exactly the rows with no match, so the halves are disjoint by construction.
- **The extended protocol got no RowDescription.** `describeResult` knew `:select` and `:set-operation` but not `:full-join`, so a client that Describes before Execute met DataRows with no description — `Received resultset tuples, but no field structure for them` — and **every later statement on that connection failed too**. It now describes from the left half, as set operations do.

An **aggregate, `DISTINCT`, `LIMIT` or `OFFSET` over a FULL JOIN is now refused with 0A000** rather than answered per half: `count(*)` returned two rows, `5` and `4`, where PostgreSQL returns `7`. Lifting that needs the combination to happen before aggregation — one query with two branches rather than two queries.

With these, the fuzzer's join surface goes from 47 disagreements to 10 — all of them that refusal, registered as expected — so **`:join` is now part of `bb fuzz all`**: INNER, LEFT, RIGHT and FULL, over both wire protocols, gate every change from here.

### A condition over an outer join's nullable side

`SELECT na.id, nb.w FROM na LEFT JOIN nb ON (na.id = nb.id) WHERE nb.w IS NOT NULL` raised **`Bad format for entity-id in pattern`** as XX000, and the same condition inside the ON raised `Cannot resolve any more clauses`. The column read was emitted as a `get-else` on the right *entity* variable, outside the or-join — the variable the unmatched branch grounds to `:__null__`.

The read now happens inside the join, where the matched branch binds it and the unmatched branch nulls it; the predicate stays outside, filtering the null-extended rows, which is how PostgreSQL reduces an outer join to an inner one. The join surface of the differential fuzzer drops from 47 disagreements to 27 — every one that remains is a FULL JOIN, which has its own items.

### The differential fuzzer joins

A new `join` surface generates a join type (`JOIN`, `LEFT`, `RIGHT`, `FULL`), an ON clause of one to three conjuncts around an equality — another equality, a comparison between the relations, a test over one side only — and a projection that may read the nullable side, then runs each sample over **both** wire protocols and compares the rows with a real PostgreSQL 17. `bb fuzz join [n] [seed]`.

Its join classes were one single-condition equi-join over `JOIN`/`LEFT JOIN`, which is why a LEFT JOIN that answered rows matching neither side of a two-condition ON lived here for as long as it did. On its first run the new surface found that FULL JOIN loses every right-only row, and that a condition over the nullable side leaks a datalog error as XX000 — both recorded in the plan. INNER joins are clean.

It is not in the `bb fuzz all` gate yet: it reports 47 known disagreements, and listing them as expected divergences would be a manifest larger than the manifest. It joins the gate when those are fixed (plan item 0.11).

### An outer join applies every condition of its ON clause

The lowering kept one. Each condition `reset!` a single `ref-info` map, so `LEFT JOIN b ON (b.x = a.x AND b.y = a.y)` joined on `y` alone — and **answered rows that satisfy neither pair**, with no error. Two more holes sat in the same construction:

- `ON (b.x = a.x AND b.y = 1)` **dropped** the unmatched left row instead of null-extending it: the unmatched branch negated the key pattern alone, so a left row whose key matched but whose predicate did not fell out of both branches.
- `ON (b.x = a.x AND b.y > a.y)` **answered nothing at all**: `a.y` was not in the or-join's head, so inside the branch it was a fresh unbound variable. Any ON condition reading a left column that is not a join key did this.
- A ref-based outer join read `ref-var`/`ref-attr` and nothing else, so a second condition was discarded silently.

Now every condition becomes part of the matched branch, the or-join's head carries each left variable a condition reads, and the unmatched branch negates the whole condition rather than the key. RIGHT and FULL are rewritten into this path and follow. One condition, and INNER JOIN with the same ON, are unchanged.

This is the join under pgjdbc's column-metadata query (`LEFT JOIN pg_attrdef d ON (d.adrelid = a.attrelid AND d.adnum = a.attnum)`), which multiplied one row per column into twenty — and which the field-metadata catalog probe has been hiding.

### A constraint-name query is answered from pg_constraint

`SELECT fk.conname AS name FROM pg_constraint fk WHERE …` was recognised by shape and answered `fk_<hash of the SQL>` — a name no catalog has, and the same answer for a table with no foreign key at all. The constraints are in `pg_constraint` under their real names, so the query now runs like any other: `child_pid_fkey`, or no row.

First of the three catalog probes (plan item 0.7). The other two are blocked: the field-metadata probe covers a LEFT JOIN whose multi-condition ON returns wrong rows, and the primary-key probe needs `information_schema._pg_expandarray`, composite field selection (`(x).n`) and `pg_index.indkey` as an array.

### A function name resolves against what this server implements

The scalar-function translator ended in a fallback: a name `clojure.core/resolve` could resolve was emitted as a Datalog clause, "so a caller reaches a Clojure fn we did not enumerate". Every public of `clojure.core` was therefore a function of this server, for anyone who can connect — `slurp('/etc/passwd')` read the file, `spit('/tmp/x','y')` wrote it, `inc(1)` answered 2, and `deref(1)` leaked a ClassCastException as XX000. A name is now resolved against what we implement and is **42883** otherwise, worded as `ParseFuncOrColumn` words it, argument types and hint included: `function nosuchfn(unknown, integer) does not exist`.

The decorated call forms resolved no better:

- **`f(x) OVER (…)`** built a window spec for any name at all, so an unknown one failed at execution with 0A000 "not supported" and a scalar one with datalog's own "Cannot parse :find" under XX000. Now 42883 for an unknown name, and **42809** — `OVER specified, but upper is not a window function nor an aggregate function` — for a function of the wrong kind, which `pg_proc` decides, as PostgreSQL does.
- **`f(x) FILTER (WHERE …)`** fell through to a default aggregate, so `SELECT nosuchfn(a) FILTER (WHERE true) FROM t` **answered a COUNT** where PostgreSQL raises. Now 42883, and 42809 for a scalar function.
- **A FROM-clause function** took the last dot-separated segment as its name, so `nosuchschema.unnest(ARRAY[1,2])` returned rows.

**One qualifier rule, for every path**: a qualifier is dropped only when it names the schema the function is in — `pg_catalog` for the builtins, `public` for the pgvector ones — so `public.upper('a')` is 42883 here as it is in PostgreSQL. The aggregate and window paths read the name for themselves and did not follow it: `pg_catalog.count(*)` reported that `count` does not exist on a server where `count(*)` answers, and `pg_catalog.max(a)` fell through to a per-row max — a silently wrong column.

Behind that one, the symbols the translator does emit resolve through pg-datahike's own table, never the runtime: see "Query functions resolve per statement" above.

One name goes the other way: `name('x')` used to answer `x`, by accident, through `clojure.core/name`. It is a real PostgreSQL function — one of the type-name cast functions (`text(…)`, `int4(…)`, `bool(…)`), none of which this server implements — so it is now 42883 with the rest of that family.

### ANY / ALL read their elements with the other side's type

`'{1,2}'` on the right of `= ANY` is an untyped array literal: PostgreSQL reads its elements with the input function of the type the comparison resolves to (`parse_coerce.c`). Three separate copies of the reader split the text on commas and kept the pieces as STRINGS, so an integer column was compared against `"1"`:

- `id = ANY('{1,2}')` matched nothing (it only ever matched through string coercion), `id > ANY('{1,2}')` matched nothing, `id <> ALL('{1,2}')` excluded nothing, and a numeric element never matched at all.
- The quoted form now answers like `ARRAY[1,2]` and `'{1,2}'::int[]`, in WHERE and in value position, and the literal is parsed as an array (quoting, `NULL` elements, nested braces) rather than by splitting on commas.

**A subquery on the right is now accepted**: `x = ANY (SELECT …)` is `x IN (SELECT …)` and `x <> ALL (SELECT …)` is `x NOT IN (SELECT …)` — the same sublink spelled with a quantifier (`transformAExprIn`). Both raised before; they are rewritten once, ahead of both predicate translators, so the existing IN path handles them.

### JOIN … USING and NATURAL JOIN are joins

Both were **cross products**: the columns they name were never turned into a join condition, so `a JOIN b USING (id)` returned every pair of rows (4 where PostgreSQL returns 2), and the merged name was reported ambiguous rather than answered. PostgreSQL synthesises the equality before planning and merges each pair into one output column (`parse_clause.c`).

- `USING (…)` and NATURAL now produce the equality, against the relations to the left of the join.
- The merged column is one column: an unqualified reference resolves to it, and `SELECT *` emits it once and first, followed by each relation's remaining columns — PostgreSQL's order. A qualified reference still names its own side.
- An OUTER join's merged column is `COALESCE` of the two sides, which this does not build yet, so it stays ambiguous rather than answering the left side's NULL.

### Names resolve level by level

PostgreSQL searches the innermost query level first and stops at the first level that has the name; ambiguity is only possible *within* a level (`colNameToVar`). Only QUALIFIED outer references were collected here, and the rest was patched per case:

- **An unqualified outer column in a subquery that has its own FROM** was 42703. `SELECT (SELECT count(*) FROM y WHERE b IS NULL) FROM z` now reads `z.b`, and two outer relations exposing the name raise 42702 rather than picking one.
- **A LATERAL item could not reference the relation beside it by ALIAS** — `FROM t x, LATERAL (SELECT x.c)` raised 42P01 where the same query by table name worked, because the alias was treated as a namespace. The reference now resolves like any other column, so renamed and inherited columns work too. An unqualified outer name inside a LATERAL resolves as well.
- **Two FROM items visible under one name** raise **42712** ("table name … specified more than once") when the namespace is built, as PostgreSQL reports it, instead of 42702 later at the column. A quoted name stays distinct from a folded one.

### The value functions are the translator's, not statement shortcuts

A SELECT whose projection was a single system call was answered by a hand-written handler instead of being translated. `version()`, `now()`, `current_schema`, `current_database()` and `pg_get_keywords()` no longer take that path:

- **`SELECT version(), 1` did not work**: it raised 42883, because only the whole-statement shortcut knew the name.
- **`SELECT (now() AT TIME ZONE 'UTC')`** answered a `timestamptz` column called `now`; PostgreSQL gives a `timestamp`. The shortcut matched the call and ignored what surrounded it.
- **`SELECT pg_get_keywords()`** answered one empty row called `string_agg`. It now raises, and the real set-returning function in FROM position — the form pgjdbc uses — is unaffected.

Column names and types are unchanged for the forms that already worked (`version` text, `now` timestamptz, `current_schema` and `current_database` name). `set_config`, `setval` and the `datahike.*` functions keep their handlers: they write session, sequence or branch state rather than returning a value.

### Assigning to an enum or domain column is type-checked

DDL lowers an enum column to text and a domain column to its base type, so the column's OID could not tell one enum from another: every enum column accepted any text, and the complaint came later from the enum's input function (22P02) — or not at all, for a label that happened to be valid. The assignment itself is now checked, as `transformAssignedExpr` does it, by the declared type's NAME.

- `SET enumcol = 'x'::text`, `= text_col`, `= 42` raise **42804**; `= 'ok'`, `= 'ok'::the_enum`, `= another_column_of_that_enum` are accepted.
- The message names the user type on either side: `column "m" is of type mood but expression is of type text`, and `column "i" is of type integer but expression is of type mood`.
- A domain is named rather than its base type (`column "di" is of type dint …`), and still takes whatever its base type takes.
- A source this layer cannot name — a subquery over an enum column reads as text here — is left to the base check rather than rejected, which is what PostgreSQL accepts too.

### One evaluator for DML

`eval-update-expr` and `eval-update-cond` are deleted, with the machinery that served them — about 1,200 lines. Every UPDATE (plain, with FROM, with a WITH clause) and every ON CONFLICT DO UPDATE now computes its values through the SELECT translator, so an expression means the same thing in a SET list as in a SELECT list.

Two fixes fell out of it:
- **A joined relation that does not exist** is `relation "x" does not exist` (42P01), PostgreSQL's message, rather than "missing FROM-clause entry" for whichever column first named it. Only the first FROM item was checked.
- **A schema-qualified name never resolves to a CTE**, as in PostgreSQL, where a CTE lives in no schema. This is what lets `WITH t AS (…) UPDATE t SET …` reach the table while the subqueries see the CTE.

### Multi-column SET from a subquery

`SET (a, b) = (SELECT x, y …)` was refused with 0A000. It now assigns both columns: a correlated row subquery reads the row being updated, no row gives every column NULL, more than one row is an error, and each column takes its own assignment cast. PostgreSQL evaluates the subquery once per row and this evaluates it once per column, which differs only for a volatile subquery; a set-operation subquery is still refused.

### ON CONFLICT DO UPDATE and CTE-backed UPDATE use the SELECT translator

- **ON CONFLICT DO UPDATE SET** is one projection over the conflicting row and `excluded`, as PostgreSQL's ExecOnConflictUpdate binds both tuples, instead of an expression at a time through the second evaluator. An unqualified column on the right of SET, or in the WHERE, is **42702** — PostgreSQL's answer, since `excluded` has every column of the target; it used to resolve to the target and answer. Aggregates are 42803 and window functions 42P20.
- **An UPDATE with a WITH clause** carries it into the query that computes the SET values, so the CTE is a relation like any other. `WITH d AS (…) UPDATE t SET n = d.n FROM d WHERE d.id = t.id` matched nothing and reported `UPDATE 0`; a CTE read by a subquery in SET raised "relation does not exist". WITH RECURSIVE UPDATE goes through the same path as every other UPDATE now.

### UPDATE ... FROM is one joined query

The source relation is joined into the query that computes the SET values, as PostgreSQL plans it, instead of running the target matcher once per source row.

- The SET list is evaluated for **every** joined pair, so `SET x = 100 / s.v` raises 22012 from a pair that loses, and a target row several pairs match is updated once.
- Sources that were refused with 0A000 now work: several relations, an explicit JOIN, a subquery, and a source that is the target itself. `FROM (VALUES …)` no longer requires literal cells.
- A FROM relation visible under the target's own name raises **42712**, as PostgreSQL does; the target's name is free once the target is aliased (`UPDATE t q SET … FROM t WHERE t.id = q.id`).
- A derived, VALUES or function source is materialised per execution rather than kept in the statement's plan, so a second execution reads the current rows.

RETURNING that references a source column still raises 42P01, and an unqualified column both relations have resolves to the target where PostgreSQL raises 42702. The per-source-row evaluator now runs only for a CTE-backed UPDATE.

### Type resolution: all-unknown is text, and the json family keeps column order

- **A construct whose inputs are all untyped literals resolves to TEXT**, as `select_common_type` does: `CASE WHEN … THEN NULL END`, `COALESCE(NULL,NULL)`, `NULLIF('a','b')`, `GREATEST`/`LEAST(NULL,NULL)`. Text is then a real type for what follows, so `SET int_col = CASE WHEN … THEN NULL END` raises 42804 instead of storing NULL, and `1 = (CASE WHEN true THEN NULL END)` raises 42883. One typed input still decides, and an expression we merely fail to type is unaffected.
- **`row_to_json` / `to_json` emit the table's column order**; they sorted keys like `jsonb`, which only agrees with PostgreSQL when the names happen to sort the same. `to_jsonb` keeps its sorted output, which was already right.
- **`json_agg` is no longer `jsonb_agg`.** It kept the jsonb family's key sorting and object punctuation, and dropped the line feed PostgreSQL writes before each composite element.

### A statement is checked against the catalog it was lowered against

- **`ERROR: catalog changed while statement was being executed` no longer fires without a reason.** The check a write makes before it commits compared the whole global catalog, so two things aborted unrelated statements: the OID allocator's counter, which every `CREATE` anywhere bumps, and other sessions' temp tables, which are global rows here and are dropped when a connection closes. Neither is visible to a statement in PostgreSQL, and both are now out of the comparison. A churn reproduction went from 303 errors and no successes to none; concurrent DDL on unrelated *permanent* tables still aborts.
- **A session value no longer leaks between sessions.** `current_schema` and `current_database()` are read through the session that translated the statement, and translated plans are shared server-wide, so one session could answer another's `search_path` — or one database's name to a session connected to another. Statements that read a session value are no longer cached across sessions.

### UPDATE computes its SET list in a query over the target

Plain UPDATE (no FROM) is planned as PostgreSQL plans it: a query over the target whose target list computes the new values, `SELECT db_id, (e1), … FROM target WHERE …`, run by the SELECT executor. The hand-written per-row evaluator remains only for UPDATE … FROM and CTE-backed UPDATE until they move too.

- The values follow PostgreSQL:
  - subqueries read the pre-statement rows;
  - WHERE filters before SET is evaluated (`SET x = 100 / y WHERE y <> 0`);
  - `now()` is one value per statement, and volatile functions (`random()`, `gen_random_uuid()`, `clock_timestamp()`) are evaluated per row, in SELECT too, where only `random` was;
  - `SET col = DEFAULT` advances a sequence default per row (it raised 0A000).
- The assignment cast is chosen from the expression's static type, so `SET int_col = '1.6'::text` or `SET bool_col = 1` raises 42804 even when no row matches. Aggregates (42803) and window functions (42P20) are rejected in SET. An unknown target column reads `column "c" of relation "t" does not exist`.
- Fixed along the way:
  - arrays written by INSERT … SELECT or UPDATE were stored as the text `[7, 8]`;
  - `||` on an array column concatenated text, and now follows array_cat/array_append's NULL rules, with an untyped operand taking the array's type;
  - a boolean JSON or array operator (`@>`, `?`, `&&`) is accepted as a CASE condition;
  - `num_col + $1` types the parameter as the column's type, so pgbench `-M prepared` no longer aborts;
  - SQL nested in a statement never takes the protocol-level system-call shortcut, so `(SELECT nextval('s'))` is not answered as a top-level `SELECT nextval` (it raises until sequence calls in subqueries are supported).

### Row-level expressions share the SELECT translator's scoping

The translator can now treat a single written row as a relation in scope, a "row scope". Its columns are bound to placeholders typed by their declared OIDs, it takes column metadata from its table, and subqueries correlate against it with the translator's own name resolution. CHECK, domain CHECK, ON CONFLICT … WHERE and RETURNING are evaluated through it. This follows how PostgreSQL projects over a tuple (ExecCheck, ExecQual, ExecProcessReturning).

- **RETURNING no longer uses the hand-written UPDATE evaluator.** Fixed:
  - `s || '[1]'` merged JSON whenever an operand parsed as JSON;
  - a templated literal (`RETURNING i + 1`) evaluated to NULL;
  - values rendered without their type: timestamptz lost `+00`, a date printed as a timestamp;
  - inherited columns are read from the table that declares them.

  Describe and Execute report the same OIDs, those of the compiled projection. Subqueries read the pre-statement snapshot, as in PostgreSQL. The row is in scope under its visible name only: `RETURNING t` is the row itself, a name outside it is 42P01, aggregates are 42803 and window functions 42P20, and `RETURNING *` handles names that need quoting. `RETURNING now()` is an expression over the row rather than the sole-call shortcut. `nextval()` in RETURNING raises 0A000 until the projection resolves sequence markers.
- **CHECK and ON CONFLICT evaluation drop the text substitution of 0.2.** Column references are no longer rewritten to `CAST($n AS type)`. ON CONFLICT … WHERE sees `excluded` as a scope of its own, on the target's level: an unqualified column both have is 42702, and `excluded.nosuch` is 42703 instead of NULL.
- **EXISTS in value position** (a projection, RETURNING, a CHECK) is evaluated as a correlated scalar subquery over the same WITH, FROM, WHERE, grouping and OFFSET. An ungrouped aggregate always yields a row and LIMIT 0 none. FETCH and a computed LIMIT raise 0A000. It raised "not supported" before.
- **An outer column in `IS NULL` or as a bare boolean** inside a subquery reads the outer value. It scanned the subquery's relation for an attribute of the outer table.
- **The fuzzer compares RETURNING rows,** and gains a RETURNING class.

### Constraint names are per table, and dropped with the table

- CHECK and FOREIGN KEY constraints are identified by table and name (`:pg/constraint-key`), not by name alone. Two tables may each declare a constraint called `pos`.
- DROP TABLE drops the table's own CHECK and FOREIGN KEY constraints. Left behind, they were enforced against a later table of the same name, which rejected rows its own definition allowed.
- Dropping a table that other tables' foreign keys reference is refused (2BP01, naming each dependent constraint). With CASCADE, those foreign keys are dropped. Before, they were left pointing at nothing and attached to a later table of the same name.
- Constraints are named as PostgreSQL names them:
  - An explicit inline `CONSTRAINT <name> CHECK` keeps its name.
  - An unnamed CHECK is `<table>_<column>_check` when it references one column, else `<table>_check`.
  - A generated name is numbered past any CHECK or FOREIGN KEY name the table already has (`<table>_check1`, `<table>_a_fkey2`) and shortened to 63 bytes as `makeObjectName` does.
  - Two explicit constraints of one table with the same name raise 42710.
  - One remaining difference: column-level CHECKs are named before table-level ones, where PostgreSQL follows the text order.
- Databases written before this change are migrated when the server starts. Their name-keyed constraint entities are re-keyed by table and name, and those of tables that no longer exist are removed.

### Datahike 0.8.1895

- Retracting an attribute no longer leaves an empty schema entry behind
  (datahike #1089). Every DROP TABLE left one per column: after 400
  CREATE/DROP cycles the schema map held 2527 entries, 2400 of them
  empty, against 127 now.

### CHECK constraints are evaluated like SELECT

CHECK constraints, domain checks and ON CONFLICT ... WHERE are evaluated by the SELECT translator (`datahike.pg.sql.row-eval`). The expression's columns become typed parameters of a one-row SELECT, which is translated once per expression. The interpreter it replaces is deleted. That interpreter treated every shape it did not know as satisfied, and compared only numbers with `<`/`>`. As a result:

- `CHECK (name > 'm')`, `CHECK (d < '2030-01-01')`, `CHECK (s LIKE 'a%')`, regex, `IS DISTINCT FROM`, jsonb operators and array subscripts accepted every row.
- Errors inside a CHECK (`x / 0`) were swallowed.
- `ON CONFLICT DO UPDATE ... WHERE s LIKE 'a%'` never updated.

Violations report PostgreSQL's messages: `new row for relation "t" violates check constraint "..."` and `value for domain d violates check constraint "..."`.

Other fixes in this change:

- Columns are typed exactly as declared: modifiers (`bit(3)`, `char(3)`), enum types and quoted identifiers such as Django's `"age"` are respected. A subscript's index may itself be a column. Shapes that can't be evaluated per row raise 0A000 instead of being evaluated wrongly.
- CREATE TABLE refuses a subquery in a CHECK (`cannot use subquery in check constraint`), as PostgreSQL does.
- UPDATE validates CHECK, domain and enum constraints through the same plan INSERT uses. The server's second copy of that code is removed.
- Enums compare in declaration order in value position (`SELECT 'happy'::mood > 'sad'`, CHECKs), not by their labels' text.
- An enum label outside the enum (`m > 'xyz'`) raises 22P02 when the statement is read, as PostgreSQL's parser does, in WHERE and in value position alike. `COLLATE` inside a CHECK, `timestamptz(3)`/`time(2)` columns and quoted mixed-case enum names evaluate correctly. CREATE DOMAIN refuses a subquery in its CHECK.
- Writes keep a coerced `false`, and SQL NULL from `INSERT ... SELECT`. Six write paths wrapped the column coercion in `(or (coerce v) v)`: a coerced `false` fell back to its input text, and a NULL fell back to the query engine's internal sentinel, which Datahike then rejected.
- A plan that is only a chain of function calls (a FROM-less one-row SELECT) runs without `d/q`, so per-row CHECKs cost about what the rest of the insert does.
- A cast of a bound temporal value (`CAST($1 AS date)` over a `java.util.Date`) became NULL, because the fold read `Date.toString`. It now converts the value.
- An untyped literal compared with a `time`/`timetz` expression is read as that type.
- DEFAULT:
  - A numeric literal keeps its text, so `numeric DEFAULT 1.50` keeps its scale.
  - The server's second `eval-default`, which used the wall clock for `now()`, is removed.
  - `now() AT TIME ZONE` is folded into `now()` only for UTC. Other zones are refused (0A000) instead of silently storing the wrong time.

### Text is read by PostgreSQL's input functions

`datahike.pg.input` ports the input functions of bool, int2/int4/int8, oid, float4/float8 and uuid (boolin, pg_strtoint*, uint32in_subr, float4in/float8in, uuid_in). numeric keeps `coerce-numeric`, which already matched `numeric_in`. Every path from text to these types now goes through them, with PostgreSQL's SQLSTATEs and messages:

- An untyped literal compared with a typed operand. `WHERE b = 'false'` found nothing, because a successfully read `false` was mistaken for "no coercion". `WHERE i = 'abc'` answered no rows instead of 22P02.
- Casts from text. `'1.5'::int` rounded to 2 instead of raising 22P02, and the error named `numeric`.
- INSERT/UPDATE, COPY and `pg_input_is_valid`/`pg_input_error_info`, which reports 22003 for out-of-range values.
- Array elements. Integer arrays keep their declared width (`int2[]` was read as int8) and are range-checked.
- Text-format Bind parameters. The Java decoder read every bool except t/true/1 as false. Invalid numbers were XX000.

The accepted syntax is PostgreSQL 16+'s:
- `0x`/`0o`/`0b` integers and `_` separators;
- `-1` as an oid (4294967295);
- `inf`, hex floats, and float underflow as 22003.

The duplicated bool and uuid parsers in `coerce`, `copy` and `PgParamCodec` are gone. Two new fuzzer classes, `litcmp` and `scalarin`, exercise these paths.
### PostgreSQL's catalog is generated, not transcribed

- `src/datahike/pg/pg_catalog.edn` holds the pg_type, pg_cast, pg_proc and
  pg_operator rows of PostgreSQL 17.7, generated from the release's
  `src/include/catalog/*.dat` by `bb gen-catalog`. Type lengths,
  categories, preferred types, collations, array types, implicit and
  explicit casts, and aggregate signatures are now derived from it instead
  of hand-written tables. A test fails when the file is edited by hand or
  disagrees with the pinned source.
- Two hand-copied facts were wrong: `"char"` is category Z, not S. And
  `time -> timetz` is an implicit cast; it stays excluded from resolution,
  in a named set, until comparisons convert the time operand (with it,
  `time = timetz` would answer false instead of raising 42883).

### Aggregates resolve their argument types

- Aggregate and window-function calls are resolved against every
  `pg_proc.dat` aggregate/window signature (generated from the pinned
  catalog). A call with no matching overload raises 42883, and an untyped
  literal that fits several candidates raises 42725, as in PostgreSQL.
  `sum(text)` used to fail with an internal ClassCastException, `sum(text)
  OVER ()` with 0A000, and `bool_and(int)` answered false.

### Values render and parse by their SQL type

- One output function (`types/->pg-text`) serves the wire, `::text`, `||`,
  `concat`, array elements and record fields, and dispatches on the value's
  TYPE before its JVM class. money prints `$1,234.50`; time keeps its seconds
  (`10:00:00`); fractional seconds print PostgreSQL's way (`.12`, not
  `.120`); timestamp array elements no longer use java.util.Date.toString in
  the JVM's zone; ARRAY and ROW take element/field types from the
  expressions.
- `AT TIME ZONE` converts (it returned its operand unchanged) and swaps
  timestamp/timestamptz as PostgreSQL does; numeric zones are POSIX-style.
- time/timetz and money input validate (22007/22008/22P02) instead of
  passing text through, on casts and on writes; stored time values are
  canonical.
- A bare `(a, b)` is a row (it leaked query variable names); `f((a, b))`
  passes one row argument.
- `timetz` columns are typed as such (CREATE TABLE had its own copy of the
  type-hint table, which lacked the short name).
- SQL NULL never renders as the internal `:__null__` sentinel.
- Tests that asserted the old rendering are corrected to PostgreSQL's
  expected output, including four admitted money.sql strict slices.
- The differential fuzzer gains type-directed classes over a second table.

### Differential fuzzing is a per-commit gate

- `datahike.fuzz.differential` (`bb fuzz`) generates SELECT, prepared and
  DML samples, runs them on PostgreSQL 17.7 and pg-datahike, and compares
  rows, or SQLSTATEs when both fail. The `differential-fuzz` CI job runs a
  fixed seed against a 17.7 sidecar and gates deployment. Known divergences
  are listed with reasons in `test/integration/fuzz/expected-divergences.edn`.
- `bb fncov` measures function breadth by calling every buildable
  `pg_catalog` overload on both servers.
- `doc/integration-testing.md` maps each behaviour area to the harnesses
  that cover it, and records the PostgreSQL regression-suite status.

### Silent wrong answers found by SQLSTATE-exact fuzzing

- `INSERT ... VALUES` evaluates non-literal expressions as PostgreSQL does.
  It used to store the SQL text of anything it could not evaluate (`'a' ||
  NULL`, `CASE`, a bare identifier), the internal `:__null__` sentinel for
  NULL results, and `now()` for any `AT TIME ZONE`. Expressions over
  prepared-statement parameters are evaluated at Bind (they reached the
  column as text such as `$3 + 1`).
- A `SELECT` without `FROM` raises 42703 / 42P01 for column references
  instead of answering no rows or implicitly adding the table. asyncpg's
  `test_prepare_02` now passes.
- Casts with no pathway in PostgreSQL (`date::int`, `bool::numeric`, ...)
  raise 42846 at parse instead of 22P02 at run time, using the pinned
  `pg_cast.dat`.

### PostgreSQL identity and loud refusals

- The server reports PostgreSQL 17.7 (`server_version` 17.7,
  `server_version_num` 170007, `version()`), the release the semantics and
  the regression campaign are pinned to. It reported 15.0. All four
  reporting paths read one constant in `PgWireServer`.
- `CREATE TABLE … PARTITION BY` is refused with 0A000 instead of silently
  creating an unpartitioned table. The `:pg-dump` preset keeps loading the
  parent as a plain empty table (new reject-kind `:partitioned-table`).
- The pagila `pg_dump` round-trip now also compares the partition tables
  (21 tables, previously 14): the partition filter had excluded them.

### Beta-exit verification

- Added an executable 0.2.0 beta-exit ledger covering per-commit, manual-release,
  and planned gates, with evidence paths and explicit non-goals. CI validates
  that every required job exists and blocks deployment.
- The PostgreSQL regression inventory now has a non-destructive setup command
  for its pinned `REL_17_7` source. CI verifies all 222 scheduled tests remain
  classified and all strict source slices still point to executable tests.
- The default-format Pagila `pg_dump` round-trip now blocks deployment rather
  than running as a non-release check.
- Fixed the lint task's false-green exit behavior. It now fails when clj-kondo
  reports errors; three pre-existing static-field invocation errors were
  corrected so the stricter gate starts green.
- Recorded the first local beta-exit baseline, including the environment-dependent
  asyncpg divergence and four distinct pgjdbc `BatchExecuteTest` failure classes.
- Deleting a row inserted earlier in the same transaction now cancels its buffered
  insert and update writes instead of asking Datahike to retract a tempid. All four
  pgjdbc `testMixedBatch` variants now pass.
- Text-format Bind parameters now reject embedded NUL and malformed UTF-8 instead
  of accepting Java replacement characters. The error uses PostgreSQL's `22021`
  `character_not_in_repertoire` SQLSTATE, and all four pgjdbc embedded-NUL batch
  variants now pass.
- Explicit casts around prepared INSERT parameters are now deferred until Bind
  supplies a value instead of trying to cast the `ParamRef` placeholder during
  Parse. All four pgjdbc alternating-parameter-type batch variants now pass.

### Password authentication and TLS

- The pgwire server can now request and verify PostgreSQL cleartext-password
  authentication through a deployment-owned callback or a small fixed `:users`
  map. Authentication failures use PostgreSQL's `28P01` response without
  revealing whether a user exists.
- PostgreSQL `SSLRequest` can now upgrade the existing connection to native
  TLS through an injected `SSLContext` or a PKCS#12 keystore. The pre-upgrade
  reader does not buffer or consume bytes past `SSLRequest`, matching
  PostgreSQL's protection against TLS buffer-stuffing attacks.
- Non-loopback `start-server` binds now require both password authentication
  and TLS, and reject plaintext startup before requesting a password. Existing
  loopback development listeners remain compatible and unauthenticated by
  default.
- JDBC coverage exercises accepted and rejected passwords,
  `sslmode=require`, hostname/certificate verification with
  `sslmode=verify-full`, and plaintext rejection. SCRAM and PostgreSQL MD5
  authentication are not part of this change.

### Licensing

- **pg-datahike is now under the PostgreSQL License**, replacing the Eclipse
  Public License 2.0. A PostgreSQL-compatible server should not be harder to
  build on than PostgreSQL: the new terms let anyone embed, fork, or ship it
  commercially and closed-source. Contributions are accepted under a DCO
  sign-off rather than a CLA, so contributed code arrives already licensed for
  commercial use — see `CONTRIBUTING.md`. Every line in the repository is the
  work of a single copyright holder, so no consent had to be collected.

  This governs pg-datahike's own code. Distributed artifacts — notably the
  standalone uberjar — still bundle datahike and the replikativ storage stack
  under EPL-1.0, which is file-level copyleft: proprietary work on top is
  fine, and only modifications to those libraries' own files must be
  published. The new `NOTICE` file records the full third-party breakdown and
  is now packaged into both jars at `META-INF/`.

### PostgreSQL conformance (issues #18–#22)

- **An empty query now answers `EmptyQueryResponse` instead of a parse
  error (#18).** A query string holding no statement — `""`, `";"`,
  `"  ;  ;  "`, a comment-only string — is an *empty query* in PostgreSQL:
  one `I` message and nothing else, per `exec_simple_query`'s
  `if (!parsetree_list) NullCommand(dest)`. `splitStatements` correctly
  discarded every blank fragment and then handed the *raw* string back, so
  `";"` reached JSqlParser and came back `42601`. It now reports zero
  statements, which routes to the `parsed == null` path that already
  existed. Two neighbours went with it: the statement loop's blank test
  missed comment-only fragments (comment stripping yields `" "`, not
  `""`), and `Parse(";")` errored in the extended protocol where PG
  accepts it. Verified message-for-message against PostgreSQL 17.10 on
  both protocols.

- **Math functions follow PostgreSQL semantics rather than
  `java.lang.Math`'s (#22).** `sqrt(-42)` returned `NaN`; PG raises
  `2201F`. The cause was structural — SQL functions were mapped straight
  onto their Java namesakes, which differ three separate ways:
  *domain errors* (Java returns NaN/Infinity where PG raises: `sqrt` of a
  negative `2201F`, `ln(0)`/`ln(-x)` `2201E`, `power(0,-x)` and
  `power(-x, 0.5)` `2201F`, `asin`/`acos` outside `[-1,1]` `22003`,
  overflow **and underflow** `22003`); *a different function under the
  same name* — SQL `log(x)` is base-10 while `Math/log` is natural, so
  `log(100)` silently returned `4.605` instead of `2`, a wrong answer
  rather than an error; and *different tie-breaking* — `Math/round`
  rounds halves toward positive infinity, so `round(-2.5)` gave `-2`
  where PG gives `-3`. Argument counts now resolve at translate time as
  `42883` instead of leaking Clojure's `ArityException` as `XX000`.
  Adds `ln`, `log10`, `log(b, x)`, `cbrt`, `asin`, `acos`, `atan2`,
  `sinh`/`cosh`/`tanh`, `asinh`/`acosh`/`atanh`, `degrees`, `radians`,
  `cot`, `trunc`, `gcd`, `lcm`, `width_bucket`, `pi`. PG's own
  inconsistencies are mirrored deliberately: `sinh`/`cosh` overflow to
  Infinity without error while `exp` raises, `cot(0)` is Infinity,
  `atanh(±1)` is Infinity, float8 `sign(NaN)` is `0`, and
  `width_bucket`'s argument failures are `2201G`, not the `22003` the
  surrounding float code uses.

- **`CREATE`/`ALTER SEQUENCE` are parsed in full (#21).**
  `CREATE SEQUENCE … INCREMENT 20 START WITH 400` failed to parse. The
  reported token was one hole in a grammar that is a strict subset of
  PG's: `START 400` (no `WITH`), `INCREMENT -1` (signed), `AS bigint`,
  `IF NOT EXISTS`, `NO MINVALUE` and every form of `ALTER SEQUENCE` also
  failed. Two pre-parse rewrite rules existed to delete the offending
  tokens, and that only moved the problem — the option *values* were then
  recovered by regex over the re-rendered SQL
  (`increment\s+by\s+(\d+)`), which cannot see a negative increment and
  silently dropped `MINVALUE`/`MAXVALUE`/`CACHE`/`CYCLE`, so
  `CREATE SEQUENCE s MAXVALUE 10 CYCLE` reported success and produced an
  unbounded non-cycling sequence. Sequence DDL is now token-classified in
  full and never reaches JSqlParser; both rewrite rules are deleted rather
  than extended. Defaults and validation mirror `init_params` including
  its *order*, so a statement with several problems reports the one PG
  reports — covering the direction-dependent defaults (`INCREMENT -1`
  gives min type-min, max `-1`, start `-1`), the `AS`-type bounds, and
  `NO MINVALUE` meaning "recompute the default" rather than "unbounded".
  The options are now honoured at runtime: `CYCLE` wraps to `MINVALUE`
  ascending and `MAXVALUE` descending (not to `START`), and exhaustion
  without `CYCLE` raises `2200H`. `ALTER SEQUENCE` revalidates against the
  sequence's current parameters; `RESTART` moves the counter without
  changing `START`.

- **`bit` / `bit varying` are real types (#19).** `SELECT 0::bit`
  returned a text column and `pg_typeof(0::bit)` answered `text`. The
  digits were already right — the value was a bare string, so both type
  paths fell through to text. Bit values are now a wrapper carrying the
  two things a string cannot: the **width**, which is part of the value
  (PG compares bit strings by content then length, so `B'101'` is *not*
  equal to `B'10100000'` and `B'0' < B'00' < B'000'`), and the
  `bit`/`bit varying` distinction (OIDs 1560/1562, with different width
  coercion — `bit(n)` zero-pads on the right, `bit varying(n)` truncates
  but never pads). Also fixes cases where treating a bit as its text gave
  a *wrong answer*: hex input expands to four bits per digit including
  leading zeros (`X'1F'` is the 8-bit `00011111`, not 5 bits, which
  changes `length`, `octet_length` and sort position); `int → bit(n)`
  keeps the rightmost `n` bits and sign-extends on the left, so
  `(-44)::bit(12)` is `111111010100`; and `bit → int` reinterprets the
  bits rather than reading the digits as decimal, so `'101'::bit(3)::int`
  is `5`, not `101`. `pg_typeof` also now reports its own return type as
  `regtype` (2206) rather than `text` — that is the OID quoted in the
  issue as the expected bit type.

- **`TRUNCATE TABLE` (#20)** was fixed earlier on this branch and simply
  had not shipped; v0.1.58 predates it.

### CAST consolidation

- **One implementation of `CAST`.** Cast semantics were written out four
  times — the table-free literal fast path, `translate-cast` (both its
  compile-time fold and its runtime binding), `apply-sql-cast`, and the
  INSERT coercion path — each a dispatch over the same type categories
  that had drifted from the others. Which copy ran depended on the
  *shape* of the expression rather than its meaning, so one cast could
  behave three ways: `29::bit(4)` was correct, `(-44)::bit(12)` passed
  the value through untouched, and `'101'::bit(3)::int` read the digits
  as decimal. Issue #12 hit this for `'1'::boolean` and was fixed by
  patching four call sites; #19 hit it again. The value-level semantics
  now live in one namespace and the scalar paths delegate to it; callers
  keep only their own surrounding logic. Unifying exposed differences the
  copies had accumulated, resolved toward the more complete behaviour:
  `apply-sql-cast` had no `:date`, `:time` or `:numeric` branch at all
  and returned such casts unchanged. Also fixes `length()` /
  `char_length()` / `octet_length()` on a bit string, which were bare
  `count` and so reported the wrapper's field count rather than the bit
  width.

### jsonb fidelity

- **jsonb is now canonicalized on ingest, so it behaves like PostgreSQL
  `jsonb` rather than `json`.** Previously a jsonb value was stored as its
  raw input text, so `'{"a":1,"b":2}'::jsonb = '{"b":2,"a":1}'::jsonb` was
  `false` (two different strings) where Postgres returns `true`, and
  duplicate keys survived. jsonb writes now recursively sort object keys,
  strip insignificant whitespace, and collapse duplicate keys to the last —
  so `=`, `DISTINCT` and `GROUP BY` compare by structure, and the value a
  client reads back is canonical. Array element order is preserved (only
  object keys sort); the text-faithful `json` type is left untouched. The
  jsonb-ness of a column (`:pg/type`, which lives as an ident-entity fact,
  not in datahike's `:db/*` schema) is now surfaced into the INSERT coercion
  path. Numeric normalization is Jackson's, not Postgres's, so a few numeric
  edge cases (`1.00`, `1e3`) may not match PG's exact jsonb numeric form —
  structural canonicalization is exact. This is the correctness prerequisite
  for indexing jsonb; index acceleration (a GIN-like secondary index) is
  tracked separately.

### Bulk-insert performance

- **Pagila replay: 274s → 12s (23×).** Cumulative across five
  changes layered on the wire path:
  - **Deferred-CC INSERT batching** in both Simple Query (`Q`) and
    Extended Query (`Bind/Execute … Sync`) so multiple INSERTs in
    one sync group commit through a single `d/transact`. dc/with at
    append time keeps constraint errors synchronous (matches PG
    IMMEDIATE semantics); only system-level / cross-connection
    failures land deferred.
  - **Parse-sql LRU cache** + **JSqlParser AST cache** keyed on the
    SQL string so repeated SQL (pgjdbc unnamed prepared statements,
    ORM-generated select-by-id, repeated INSERT shapes) skips re-
    parsing.
  - **Lexical INSERT-VALUES templater** (`datahike.pg.sql.template`)
    rewrites `INSERT INTO t (cols) VALUES (lit, …)` to
    `(? , …)` and captures literals. The templated SQL hits the
    cache; per-row work is a typed-substitute walk (~10 µs vs
    ~1 ms full parse). Bails on ON CONFLICT, INSERT … SELECT,
    SQL with existing `?` placeholders, and any non-templatable
    token shape — slow path stays correct.
  - **`now()` / `current_timestamp` family marker-ised** like the
    existing `nextval` marker so the cached parsed map doesn't
    bake a parse-time `Date`. Resolved per-execute; identity-
    tracked so the same marker appearing in multiple parts of
    tx-data resolves once per logical use.
  - **`describeParams` infers OIDs for column-less INSERTs** by
    falling back to `pgs/column-info`'s declared column order. Fixes
    pgjdbc's `executeBatch` with positional `INSERT INTO t VALUES
    (?, ?, ?)` (was raising `Can't change resolved type for param`).
- **Throughput at 1000 rows/connection:**
  - JDBC `PreparedStatement.executeBatch`: ~5 k r/s
  - Simple-Query multi-stmt (`psql -f`, `pg_dump` replay): ~4 k r/s
  - Explicit `BEGIN; INSERT*; COMMIT`: ~1.4 k r/s
  - Single-stmt-per-call (default JDBC): ~370 r/s (bound by
    per-call commit cost in Datahike).

### Migration & pg_dump interop

- **`dump` tool + CLI** — `datahike.pg.dump/dump` walks any Datahike
  database (SQL- or Datalog-created) and emits pg_dump-shaped SQL.
  Output replays into either pg-datahike or real PostgreSQL via
  `psql`. CLI: `java -jar pg-datahike.jar dump --data-dir DIR --db
  NAME [--out FILE] [--inserts|--copy] [--schema-only|--data-only]
  [--exclude-table NAME] [--config CONFIG.edn]`. The `--config`
  escape hatch reads a full Datahike config EDN, so any konserve
  backend (file, jdbc, s3, redis, lmdb, …) is reachable; store-id
  is auto-discovered from the persisted `:db` branch.
- **Native Datahike databases dump cleanly** — without any setup, a
  database created via `d/transact` exports as valid PG SQL:
  `:db.unique/identity` → `PRIMARY KEY`, `:db.unique/value` → `UNIQUE`,
  `:db.cardinality/many T` → `T[]` with PG array literals,
  `:db.type/ref` → `bigint` (entity-id). FK constraints opt-in via
  `set-hint!` `:datahike.pg/references`.
- **pg_dump-import via psql** — `pg_dump` output replays into pg-
  datahike with the new `:compat :pg-dump` preset. Coverage:
  `CREATE TABLE` with `DEFAULT nextval('s'::regclass)` (incl. schema-
  qualified seq names), `CREATE SEQUENCE … NO MINVALUE/MAXVALUE/
  CYCLE`, multi-row `INSERT`, `COPY … FROM stdin` (text + CSV),
  `CREATE TYPE … AS ENUM`, `CREATE DOMAIN`, partitioned tables
  (parent + children), `\restrict`/`\unrestrict` psql metacommands,
  `pg_catalog.set_config(...)`. Triggers, functions, materialized
  views, ALTER OWNER, ATTACH PARTITION are silently accepted under
  `:pg-dump`.
- **`:compat :pg-dump` preset** — superset of `:permissive` that
  bundles the per-feature reject-kinds pg_dump emits and we don't
  model: `:trigger :function :procedure :aggregate :rule :operator
  :cast :language :materialized-view :attach-partition :alter-type
  :alter-domain :type` (non-ENUM CREATE TYPE forms).
- **Validated round-trip** against real PostgreSQL: Chinook (15.6 k
  rows / 11 tables / FKs / NUMERIC / TIMESTAMP) byte-identical
  per-row equality at every leg; Pagila (50 k rows / 22 tables / ENUM
  / DOMAIN / partitioning / triggers / functions) schema and data
  load end-to-end.

### First-class type system additions

- **ENUM** — `CREATE TYPE … AS ENUM (…)` bypasses JSqlParser via a
  custom parser (`datahike.pg.sql.types`) and lands as a registry
  entity (`:datahike.pg.enum/{name,values,values-ordered}`). Columns
  declared with the enum lower to `:db.type/string` + a
  `:datahike.pg/enum-of` tag so the dump re-emits the column with
  the original enum type, not `text`.
- **DOMAIN** — `CREATE DOMAIN [name] AS [base] [CHECK (…)]`. Same
  registry-entity architecture (`:datahike.pg.domain/{name,base-type,
  check-expr,not-null,…}`). Column resolution lowers to the base
  type with `:datahike.pg/domain-of` for re-emission.
- **DOMAIN / ENUM runtime enforcement** — INSERTs into a DOMAIN- or
  ENUM-typed column are validated against the registry at txdb time:
  - DOMAIN CHECK violations raise `23514` ("value for domain X violates
    check constraint Y"). PG 3VL: NULL → unknown → satisfied.
  - DOMAIN NOT NULL raises `23502` ("domain X does not allow null
    values").
  - ENUM non-members raise `22P02` ("invalid input syntax for type
    {enum}"). NULL is allowed unless the column is also NOT NULL.
  Implementation reuses the existing `:db.fn/call` wrapper layered on
  INSERT tx-data — `apply-column-constraints` already runs at txdb-
  time for NOT NULL / CHECK / FK; we add a sibling pass for domain/
  enum. CHECK ASTs are pre-parsed at cache-build time, ENUM value-
  sets frozen, both memoised per (schema, table). Tables without
  domain- or enum-typed columns pay zero overhead. Pagila replay
  (which has both `year` DOMAIN with CHECK and `mpaa_rating` ENUM)
  stays at ~4 k rows/s.
- **`consume-name` parses quoted-identifier domain names** including
  `public."bıgınt"` (Turkish dotless-i in Pagila's schema), and the
  symmetric `"schema"."name"` form. The existing rule only matched
  bare-alphanumeric `schema.name`.

### `nextval` / sequence handling

- **`DEFAULT nextval('seq')` parses** — token-driven rewrite wraps
  `DEFAULT <fn>(…)` in extra parens for `nextval`/`currval`/`lastval`
  so JSqlParser accepts the form. Identical AST to the parenthesised
  form. Fixes `pg_dump`'s SERIAL/IDENTITY emit.
- **`nextval()` in INSERT VALUES resolved** — sibling-pass
  architecture in `params.clj`: tx-data flows through
  `substitute-params` (Bind-time) and then `resolve-nextvals!`
  (Execute-time, against the live conn). PG-correct non-transactional
  semantics: nextval advances stick across rollback, concurrent
  callers get distinct values via CAS-retry. `nextval!` core
  extracted from `handle-nextval` and shared by both call sites.
- **Schema-qualified sequence names** (`public.foo_id_seq`) accepted
  by `nextval`/`currval`/`setval` and by `DEFAULT nextval`.
- **`<table>_seq` no longer false-matches** as the IDENTITY sequence
  for table `<table>`. The matcher requires a non-empty `<col>`
  between prefix and suffix.

### Other server fixes

- `splitStatements` filters whitespace-only chunks (after stripComments
  turns trailing comments into spaces); `handleParse` (extended-query
  path) applies `stripComments` before JSqlParser — both fix trailing-
  comment handling.
- `translate-create-sequence` unquotes the sequence name (was storing
  literal quotes for `CREATE SEQUENCE "x"`, breaking subsequent
  `setval`).
- `:set-config` added to `system-result-metadata` — fixes "Received
  resultset tuples, but no field structure for them" error pgjdbc
  raised on `SELECT pg_catalog.set_config(...)` from pg_dump preludes.
- `database/tokenize` recognises multi-char operators (`>=`, `<=`,
  `<>`, `!=`, `||`) and single chars `<`/`>`/`!`/`~`/`^`/`|` (was
  silently dropping them in `:else`). DOMAIN CHECK round-trips
  correctly as a result.
- `parse-timestamp-string` accepts PG's `Y/M/d` slash-date format
  (used by Chinook's employee hire-dates).
- `string-value-text` helper reproduces PG's `N'...'` (national-
  character) trailing-space trimming for Chinook fidelity.
- Token rewrite rule `partition-by-rule` strips `PARTITION BY
  <strategy> (<col>)` from CREATE TABLE so partitioned tables parse.
- Token rewrite rule `create-sequence-no-clause-rule` strips
  `NO MINVALUE/MAXVALUE/CYCLE` two-token groups.
- Dump output preserves source column declaration order via
  `pgs/column-order-from-db`; composite-PK tuple attrs no longer
  emitted as phantom columns.

### Earlier in this branch (pre-Pagila work)

- Renamed from `pgwire-datahike` to `pg-datahike` — the project is a
  PostgreSQL adapter for Datahike, not just a wire-protocol server.
  Namespaces (`datahike.pg.*`) and the `PgWireServer` Java class are
  unchanged. Clojars coord: `org.replikativ/pg-datahike`.
- Extended Query RowDescription for system queries — pgjdbc's default
  `preferQueryMode=extended` now works for `current_database()`,
  `now()`, `version()`, advisory locks, `nextval`, etc.
- FK-via-ref JOIN rewrite: `JOIN c ON p.fk = c.pk` resolves correctly
  on native Datahike schemas where refs store target entity-ids.
- `:datahike.pg/*` schema hints (column rename, hidden attr, FK target,
  table rename) — let users customize the SQL view of a native
  Datahike database without DDL.
- Multi-DB registry: `start-server` accepts `{name → conn}`; clients
  route via the JDBC URL's database name, virtual `pg_database`
  catalog enumerates the registry, unknown names get 3D000.
- Initial extraction from datahike's `pg-server/` subtree.
- Public API facade `datahike.pg` (start-server, stop-server,
  make-query-handler, register-catalog-table!, unregister-catalog-table!,
  reset-lock-registry!, reset-advisory-locks!).
- Token-driven SQL classification (`datahike.pg.sql.classify`) — routes
  statements to the right handler before JSqlParser sees them.
- Structural SELECT shape matcher (`datahike.pg.sql.shape`) — identifies
  pgjdbc/Odoo catalog probes without substring matching.
- Token-driven source rewriter (`datahike.pg.sql.rewrite`) — inline
  REFERENCES stripping, CREATE INDEX anonymous-name injection,
  SELECT-FROM empty-projection injection.
- Constraint enforcement (NOT NULL, DEFAULT, CHECK, FK child-side +
  parent-side RESTRICT on DELETE and key-UPDATE).
- Extension seam for virtual catalog tables (`register-catalog-table!`).
- `:compat :permissive` / `:silently-accept` handler options for
  tolerating ORM-emitted no-op DDL (GRANT, REVOKE, POLICY, RLS,
  CREATE EXTENSION).
- Advisory-lock support (pg_advisory_lock, pg_try_advisory_lock,
  pg_advisory_xact_lock, pg_advisory_unlock, pg_advisory_unlock_all)
  with proper per-session / per-tx lifecycles — needed for every
  serious migration tool (Flyway, Alembic, Ecto, Rails, Liquibase).
- Session introspection (pg_backend_pid, txid_current, pg_sleep).
- SAVEPOINT / RELEASE / ROLLBACK TO with correct PG error codes
  (25P01 outside-tx, 3B001 missing-savepoint).
- Maintenance no-ops (VACUUM, REINDEX, CLUSTER, CREATE SCHEMA).
- `pg_extension` as an always-empty virtual table for framework feature
  probes.

### Integration

- pgjdbc ResultSetTest: 80/80 passing.
- Unit test suite: 703 tests / 1952 assertions.
- Real-PG round-trip: Chinook end-to-end with byte-identical per-row
  equality; Pagila schema + data load.
