# HDBC-mssql

Microsoft SQL Server driver for [HDBC](https://hackage.haskell.org/package/HDBC),
written in Haskell: no ODBC driver or C library is needed.

It is built on [mssql-simple](https://github.com/mitsuji/mssql-simple) and
[ms-tds](https://github.com/mitsuji/ms-tds), so it supports what they support:
SQL Server 2008 - 2022 and Azure SQL Database (TDS 7.4), TLS with certificate
validation, TDS 8.0 strict encryption and Microsoft Entra ID tokens.

**Status: work in progress.** The HDBC connection is not implemented yet; see
[docs/plan.md](docs/plan.md) (in Japanese).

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

Set `MSSQL_CA_FILE` to validate the server certificate
(`scripts/mssql-test-cert.sh` installs one from a throw-away CA); otherwise the
certificate is trusted. To build against local checkouts of mssql-simple /
ms-tds, put them next to this repository (`../mssql-simple`, `../ms-tds`).

## License

BSD-3-Clause
