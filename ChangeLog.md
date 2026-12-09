# Changelog for HDBC-mssql

## 0.2.0.0

- `optAutoCommit`: autocommit mode, as SQL Server is by default (and
  mssql-simple): no `SET IMPLICIT_TRANSACTIONS ON`, so a `SELECT` alone
  leaves no transaction open (e.g. on a pooled connection). Off by default.
- `beginTransaction` (with `optAutoCommit`, start a transaction unless one
  is open; nothing otherwise) and `inTransaction` (`beginTransaction`, then
  `withTransaction`): several statements in one transaction with
  `optAutoCommit`.
- Breaking: the constructor of `Options` is no longer exported (so that
  options can be added without a major version): set the fields of
  `defaultOptions`, e.g. `defaultOptions { optLastInsertId = True }`.

## 0.1.1.0

- `lastInsertId`: the value generated for the `IDENTITY` column by the last
  `INSERT` (`SCOPE_IDENTITY()`), e.g. after an `INSERT` made by HRR. On
  when the connection is made with `connectMSSQLWith defaultOptions
  { optLastInsertId = True }`: an `INSERT` statement is then sent with
  `SET @hdbc_mssql_identity = SCOPE_IDENTITY()` after it, read as an output
  parameter of `sp_executesql`. Off by default.
- Requires mssql-simple >= 0.7.4 (`resultsOutputs`).

## 0.1.0.0

First release: a Microsoft SQL Server driver for HDBC, built on
mssql-simple (>= 0.7.2) and ms-tds, without ODBC.

- Connection: `connectMSSQL` with the settings of mssql-simple (TLS with
  certificate validation, TDS 8.0 strict encryption, Microsoft Entra ID
  tokens, command timeout), or `connectMSSQLString` with a connection
  string of ADO.NET / ODBC (`parseConnectionString`).
- Transactions as HDBC requires: `SET IMPLICIT_TRANSACTIONS ON`, `commit`,
  `rollback`; disconnecting rolls back what is not committed.
- Statements with `?` placeholders, sent with `sp_executesql` (a SQL batch
  without parameters); `execute`, `executeMany`, `run`, `runRaw`.
- Results: the rows of the first result set are streamed as they are
  fetched (bounded memory); another statement on the connection meanwhile
  reads the rest into memory first; `finish` discards it (the rest of a
  batch still runs). `describeResult` / `getColumnNames`.
- Values: every TDS type to `SqlValue`; `varchar` / `char` / `text` are
  decoded from the code page of their collation (SQL collations by sort
  order, Windows collations by locale, the `_UTF8` collations as UTF-8).
- Errors are `SqlError`s: the error number of SQL Server in
  `seNativeError`, -1 for the errors of the driver, -2 for the command
  timeout (`seState` HYT00), which cancels the request.
- Metadata: `getTables` (the schema name outside the default schema),
  `describeTable` (the name resolved by the server, also `#temp`).
- `rawConnection` / `withRawConnection`: the mssql-simple connection, for
  its API (stored procedures with output parameters, table-valued
  parameters) in the same session.
- Tests: unit tests; integration tests with a SQL Server (values and their
  limits, every collation of the server, streaming with threads, timeouts
  and cancellation); the HDBC tests of HDBC-postgresql; relational-query-HDBC
  with this driver (flag `hrr`).
