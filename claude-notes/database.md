# Database

The schema of the SQLite database and the queries on it.

## Schema

- A column added to V5 reaches no database of an earlier build: the tables
  are made in a file without any only (`createDatabase` in
  `Database/Migration.hs`). The memory `database-version` has the decisions on
  versions.
- A column that is missing raises no failure of SQLite when persistent reads
  it (`P.get`, `selectList`): SQLite takes the quoted name for a text. A
  number column then fails to read, which `otherColumns` of `Database.hs`
  answers as a database of another build. A text column reads as its own name,
  and so does a column of bytes (`raw_tx`).
- A row written with a column the table lacks fails with "table T has no
  column named C", not "no such column": `databaseFailure` takes both for a
  database of another build. Test a new column in `otherBuildSpec`.

## Queries

- A join inside an `exists` with no constant on its second table: SQLite may
  read it the other way round, the whole second table for each row. Pin the
  plan in `DatabaseSpec` (`queryPlanOf`), and nest a second `exists` in place
  of the join to settle the order, as `txKept` in `Database/Tag.hs` does.

## A database file of someone else

- A view, a virtual table or a generated column runs the SQL of the file as
  a table is read. Check `sqlOnReadOf` (`Database.hs`) before any read, as
  `databaseRead` (`Database/File.hs`) does. List tables from `pragma_table_list`
  (`tablesOf`): `sqlite_master` gives a virtual table the type `table`.
- `pragma_table_list` prepares every view, which expands it: a chain of views
  costs minutes. Look in `sqlite_schema` first (a virtual table is a `table`
  with `rootpage` 0, in the bundled SQLite too), as `sqlOnReadOf` does.
- A name or the words of SQLite in a message: `quotedText`, or `visibleText`
  (`sqliteWords`): a name of the file may hold a line break.
