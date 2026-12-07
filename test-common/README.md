# Common HDBC tests

Ported from the test suite of HDBC-postgresql 2.5.0.2 (testsrc/; Copyright
(c) 2005-2011 John Goerzen, BSD-3-Clause: see LICENSE.HDBC-postgresql).
They run against the server of the integration tests (MSSQL_HOST ...).

Changes for SQL Server:

- SpecificDB.hs, SpecificDBTests.hs and runtests.hs are rewritten: the
  connection, the column types of TestTime, the placeholder tests (no
  backslash escape in T-SQL) and the exit code.
- TestSbasics: the expected message of the syntax error, and firstCentury
  (CAST(? AS datetimeoffset) instead of PostgreSQL's ::timestamptz).
- TestTime: the TimeDiff value is compared in whole seconds (SQL Server has
  no interval type; the value is read as a SqlRational, which HDBC converts
  to TimeDiff without the fraction).
- TestMisc: teststring is NVARCHAR(MAX), as TEXT of SQL Server is not
  Unicode (the nulls / unicode tests); its type is accepted as
  SqlWLongVarCharT.
