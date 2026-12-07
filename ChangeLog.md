# Changelog for HDBC-mssql

## Unreleased changes

- Project skeleton: cabal package, CI (GHC 9.2 - 9.12, SQL Server 2017 / 2019 / 2022).
- HDBC driver: `connectMSSQL`, `IConnection` (transactions with
  `SET IMPLICIT_TRANSACTIONS ON`, `getTables`, `describeTable`), statements
  with `?` placeholders (sent with `sp_executesql`), conversion of every
  TDS type to `SqlValue`, `describeResult`, server errors as `SqlError`.
- `getTables` with the schema name outside the default schema;
  `describeTable` resolves the name on the server (`OBJECT_ID`,
  `QUOTENAME`), also for temporary tables.
- Tests: the HDBC tests of HDBC-postgresql (test-common/), and
  relational-query-HDBC with this driver (flag `hrr`).
- `varchar` / `char` / `text` are decoded from the code page of their
  collation into `SqlString` (SQL collations by sort order, Windows
  collations by locale, the `_UTF8` collations as UTF-8).
- With mssql-simple 0.7.2 or later, the rows of a result set are streamed
  as they are fetched; `withRawConnection`.
- Connection strings of ADO.NET / ODBC: `connectMSSQLString`,
  `parseConnectionString`.
