# HDBC-mssql

Microsoft SQL Server driver for [HDBC](https://hackage.haskell.org/package/HDBC),
written in Haskell: no ODBC driver or C library is needed.

It is built on [mssql-simple](https://github.com/mitsuji/mssql-simple) and
[ms-tds](https://github.com/mitsuji/ms-tds), so it supports what they support:
SQL Server 2008 - 2022 and Azure SQL Database (TDS 7.4), TLS with certificate
validation, TDS 8.0 strict encryption and Microsoft Entra ID tokens.

**Documentation:** <https://mitsuji.github.io/mssql-simple/hdbc-mssql.html>
([日本語](https://mitsuji.github.io/mssql-simple/ja/hdbc-mssql.html)):
connecting, queries, insert / update / delete, transactions, errors and
using it from HRR (relational-record),
with examples that are built and run in CI.

```haskell
import Database.HDBC
import Database.HDBC.MSSQL

main :: IO ()
main = do
  conn <- connectMSSQL defaultConnectSettings
            { csHost = "localhost"
            , csDatabase = "mydb"
            , csAuthentication = SqlPassword "sa" "password"
            }
  _ <- run conn "INSERT INTO customers (name) VALUES (?)" [toSql "Alice"]
  commit conn
  rows <- quickQuery' conn "SELECT id, name FROM customers WHERE id > ?" [toSql (0 :: Int)]
  print rows
  disconnect conn
```

Notes:

- The connection is not in autocommit mode (`SET IMPLICIT_TRANSACTIONS ON`):
  call `commit`, also after a `SELECT` of a table alone (the transaction stays open
  until then). Disconnecting rolls back what is not committed. With
  `connectMSSQLWith defaultOptions { optAutoCommit = True }`, each statement
  is committed when it ends, and `inTransaction` / `beginTransaction` run
  several in one transaction.
- Statements with parameters run in `sp_executesql` (`?` becomes `@P1`,
  `@P2`, ...); a temporary table created there is dropped at its end, so
  create temporary tables without parameters.
- Only the first result set of a statement is returned. Its rows are
  streamed (read as they are fetched, in bounded memory); the errors of the
  statement are thrown after the last row, or by `finish`. When another
  statement runs on the connection meanwhile, the rest of the rows is read
  into memory first.
- `varchar` / `char` / `text` columns are decoded from the code page of
  their collation (CP932 for `Japanese_CI_AS`, UTF-8 for the `_UTF8`
  collations, ...) into `SqlString`; they are `SqlByteString` when the code
  page is not available on the system (GHC uses iconv on POSIX systems).
- `SqlNull` is a NULL `nvarchar`: the server converts it to any column type
  except `binary` / `varbinary`; write `CONVERT(varbinary(max), ?)` there.
- SQL Server has no SQLSTATE: `seState` is empty, `seNativeError` is the
  error number. The command timeout (`csCommandTimeout`) cancels the
  request and is a `SqlError` with `seNativeError` -2 (`seState` `HYT00`);
  the connection stays usable.
- `getTables` lists the user tables: the name alone in the default schema,
  `schema.name` in the others; `describeTable` takes such a name (or
  `#temp`), resolved by the server rather than put in a statement.
- `rawConnection` / `withRawConnection` give the mssql-simple connection,
  to use its API (stored procedures with output parameters, table-valued
  parameters) in the same session; `withRawConnection` first reads the rows
  still being streamed.
- `connectMSSQLString` takes a connection string of ADO.NET or ODBC
  (`Server=tcp:host,1433;Database=mydb;User Id=sa;Password=...;Encrypt=True`).
  Integrated security, named instances and MARS are not supported.
- `lastInsertId` gives the value generated for the `IDENTITY` column by the
  last `INSERT` (e.g. one made by HRR), when the connection is made with
  `connectMSSQLWith defaultOptions { optLastInsertId = True }`. It is
  `SCOPE_IDENTITY()`, read in the same request: a separate
  `SELECT SCOPE_IDENTITY()` sees nothing, as `sp_executesql` is another
  scope.

## Build and test

```
cabal build
cabal test HDBC-mssql-test
```

The integration tests need a SQL Server, e.g. in docker:

```
docker run -d --name mssql -e ACCEPT_EULA=Y -e 'MSSQL_SA_PASSWORD=Passw0rd!x' -p 1433:1433 mcr.microsoft.com/mssql/server:2022-latest
MSSQL_HOST=localhost MSSQL_PASSWORD='Passw0rd!x' cabal test HDBC-mssql-integration
```

The same server runs the tests ported from HDBC-postgresql
([test-common/](test-common/README.md)) and, with the flag `hrr`, the tests
with relational-query-HDBC (HRR: its SQL Server schema driver and generated
queries):

```
MSSQL_HOST=localhost MSSQL_PASSWORD='Passw0rd!x' cabal test HDBC-mssql-common
MSSQL_HOST=localhost MSSQL_PASSWORD='Passw0rd!x' cabal test -f hrr HDBC-mssql-hrr
```

Set `MSSQL_CA_FILE` to validate the server certificate
(`scripts/mssql-test-cert.sh` installs one from a throw-away CA); otherwise the
certificate is trusted. To build against local checkouts of mssql-simple /
ms-tds, put them next to this repository (`../mssql-simple`, `../ms-tds`).

## License

BSD-3-Clause
