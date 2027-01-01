# Changelog

pgmalli follows [semantic versioning](https://semver.org). Before 1.0, a minor release may
break what [Stability](README.md#stability) lists; its entry says what to do.

## 0.4.8

* `pgmalli.checks/drift` tells what an undeclared CHECK refuses. Each of `:undeclared` that is of
  columns alone has `:refuses`, the values tried of each column that it refuses whatever its other
  columns hold, and `:unknown`, the columns the values tried do not tell of, and why. So a list of
  choices inside a CHECK of several columns is found without reading its SQL, and told from a CHECK
  that only relates its columns, `starts < ends` ([CHECKs](README.md#checks)).
* A declared column whose schema takes a value such a CHECK always refused when tried is
  `:unverified` (`:multi-column`, with the `:values`), also where a CHECK of its own agrees with the
  schema. A test that `:unverified` is empty may fail for a CHECK a migration forgot.

The generated file needs no regenerating.

## 0.4.7

* `pgmalli.checks` works from the jar: that of 0.4.6 lacked the SQL files `drift` and
  `constraints` run. Nothing else changed.

## 0.4.6

New:

* `pgmalli.checks`: a test that your malli schemas and the database's CHECKs have not drifted
  apart. `drift` has PostgreSQL judge values your schemas and the CHECKs may take differently, and
  lists the CHECKs you declare no schema for; `constraints` gives every CHECK as data. pgmalli
  still derives no type from a CHECK, and the generated file is the same
  ([CHECKs](README.md#checks)).

A column you gave a [shape](README.md#column-shapes):

* What is compared with it or computed from it is of the type the database declares. `sum` or
  `coalesce` of a column of `[:enum ...]` or `[:maybe ...]` was `:any`, or typed as the shape,
  whose `:row` refused what PostgreSQL returns, and `[:coalesce :status "none"]` a false
  `:enum-literal`.
* What is written to it is held to its type's range and to the shape both, in whatever form the
  shape is: `[:enum 1 2]`, which took neither 1 nor 2, `[:>= 0]`, `[:or ...]` and a reference to
  an enum, which took any value, and `[:int {:min 0}]` on an `integer`, which took 3000000000.
* Reported now: a literal written to the column, or equal to it, outside a shape of any form, a
  reference or integers too, where only an `[:enum ...]` of strings given in place was. An
  `:enum-literal`, or a `:literal-type` with `:shape`. Cast a literal meant to be outside it,
  `[:= :status [:cast "old" :text]]`.
* A `[:maybe ...]` shape of a NOT NULL column takes no nil.
* `mg/generate` of a row generates a date or a `real` within the bounds of its shape.

The generated file needs no regenerating.

## 0.4.5

Refused now, as PostgreSQL refuses it or stores something else:

* A vector of values written into a string column (`{:set {:nick ["a" "b"]}}`), which PostgreSQL
  stores as the row's text, `(a,b)`: `:unlifted-value`. Write one value, or `[:lift v]`.
* nil or a keyword as the argument of a call of a type's name that no one function takes it for
  (`[:bool :?x]`; `[:uuid :?x]` before PostgreSQL 19): write `[:cast :?x :bool]`.
* A number to `lower(?)` and `upper(?)`, which are typed now, and a number past `real`'s range in a
  `real[]`.
* NULL written into a column of PostgreSQL 18's `NOT NULL ... NOT VALID`.
* `[:insert-into [target {:values rows}]]` is checked as `:values` beside `:insert-into` is.

Taken now:

* An array of more dimensions than one in the document of `jsonb_populate_record` and its like.
* `{:with-columns [[:a [:numeric 10 2]]]}`, which was a false `:literal-type`.

And:

* The generated file marks a `NOT NULL ... NOT VALID` column (`:pg/not-null-not-valid`) and a
  foreign key of a `PERIOD` (`:period`), both PostgreSQL 18's: regenerate it if you have them. It is
  otherwise the same.
* An array argument is checked with about a fifth of the time and allocation, of 1000 elements.
* pgmalli depends on malli 0.20.4 and jsonista 1.1.1.
* What pgmalli does not check is listed whole in [Not checked](docs/queries.md#not-checked).

## 0.4.4

* The oldest pgjdbc supported is 42.7.15, from 42.7.8: it fixes security vulnerabilities of every
  version before it. pgjdbc is your dependency, which raising pgmalli does not raise: raise it to
  42.7.15. Its [release notes](https://github.com/pgjdbc/pgjdbc/releases/tag/REL42.7.15) say what
  it changes (an `ssl` value but `true`, `false` or empty, without `sslmode`, now fails to connect).
* pgmalli itself is as in 0.4.3, whose `builder` reads rows through pgjdbc 42.7.15 alike; the
  generated file needs no regenerating.

## 0.4.3

* `builder` reads an array of `integer`, `bigint`, `real`, `double precision`, `boolean`, `text`,
  `varchar`, `char` or `uuid` through pgjdbc's `getArray`, without building a result set for
  each array: reading rows of such arrays allocates about half as much. The values read are the
  same.
* The oldest pgjdbc supported is 42.7.8, from 42.7.7, which throws reading a three-dimensional
  array as binary (a statement run past `prepareThreshold`).

## 0.4.2

* PostgreSQL 19: its `pg_catalog` (functions, operators, casts, tables and views), and its types
  `oid8` and `regdatabase`.
* A call resolves with the implicit casts of the version the registry was generated on. A cast
  that not every version has was read as no implicit cast at all, so a value it converts
  (a `regdatabase` compared with an integer, on 19) was refused.
* An argument cast to a type takes what the cast takes in the version the registry was generated
  on: a registry of 17 took a `byte[]` cast to `integer`, which 18 alone casts. Fixes #34.
* A file generated on a PostgreSQL version newer than pgmalli knows holds a `:newer-version`
  diagnostic, besides the warning `generate!` and `check` print, and its queries'
  `pg_catalog` is typed as the newest version pgmalli knows has it, as the warning says: it was
  any version's.

## 0.4.1

* A column of no table in `:row` (an expression, a scalar subquery, a set operation's column,
  a recursive CTE's, the column `FULL JOIN ... USING` merges) has no `:pg/identity`,
  `:pg/generated`, `:pg/default` or `:default` of the column it comes from, as PostgreSQL names
  no table of it. A `UNION` of an identity column and another of its type was an `:or` of the
  two.
* A set operation's column is typed where a member is, or reads, a set operation whose column is
  of two schemas of one type: it was `:any`. Read through a CTE or a subquery, such a column
  (bit(1) beside bit(4)) is each value as its member reads it, as read directly: it was the first
  member's.
* A cast of a column to its own type and type modifiers, which PostgreSQL leaves out, is the
  column, its `:pg/identity` and default kept (not a timestamp's or an interval's, whose
  modifiers the generated file does not hold).
* A shape with a property of an empty map (`{:default {}}`) is read: analyze threw.
* A value compared with a set operation's column of one type takes what one compared with a
  column of the type takes (a `Double` beside `numeric` and `numeric(6,2)`).

## 0.4.0

* A rewrite: [README](README.md) and [docs](docs/) describe it as it is. Most of 0.3's API is
  gone or changed.
* `pgmalli.jdbc`: `builder`, the `:builder-fn` that reads rows as the registry types them;
  `sent`, a sqlvec's parameters as pgmalli sends them; `jsonb`; `stored`.
* `pgmalli.honeysql/analyze` gives a query's `:args`, `:row`, `:rows`, `:problems` and
  `:tables` in one map, in place of `check`, `arg-types`, `row-schema`, `params-schema`,
  `tables` and `explain`; `humanize` writes its problems; `values-schema` and `set-schema` type
  a write's rows.
* `pgmalli.main`, `pgmalli.data` and `pgmalli.core`'s `columns`, `portable`, `read-options` and
  `transformer` are gone.
* What to do: generate through `clojure -X` with `pgmalli.generate/generate!`
  ([Quickstart](README.md#quickstart)); a `pgmalli.edn` of 0.3's settings in the working
  directory is no longer read, and the generated file is one, `resources/pgmalli.edn`, in place
  of `resources/pgmalli/<schema>.edn`. Read rows through `pgmalli.jdbc/builder` and send
  parameters through `sent`; replace each removed `pgmalli.honeysql` call with the key of
  `analyze` it gave.

## 0.3.3 (2026-11-03)

* More arguments and select expressions typed; a write with no RETURNING returns its update
  count; `:return-keys`.

## 0.3.2 (2026-10-30)

* NULL into a NOT NULL column reported however HoneySQL spells it; a CHECK's list narrows only
  where a value outside it fails; a comparison under `NOT` read as its negation.

## 0.3.1 (2026-10-30)

* Reading a schema runs none of its functions (CVE-2018-1058); validation does not stall on a
  huge numeric or a long LIKE value; unsafe schema names are a config error.

## 0.3.0 (2026-10-30)

* The first release meant for use: PostgreSQL schemas as malli, generated rows, rows typed as
  next.jdbc builds them, HoneySQL queries checked with no database, files kept current in CI.
