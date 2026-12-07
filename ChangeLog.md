# Changelog for HDBC-mssql

## Unreleased changes

- Project skeleton: cabal package, CI (GHC 9.2 - 9.12, SQL Server 2017 / 2019 / 2022).
- HDBC driver: `connectMSSQL`, `IConnection` (transactions with
  `SET IMPLICIT_TRANSACTIONS ON`, `getTables`, `describeTable`), statements
  with `?` placeholders (sent with `sp_executesql`), conversion of every
  TDS type to `SqlValue`, `describeResult`, server errors as `SqlError`.
