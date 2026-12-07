# HDBC-mssql 計画

mssql-simple / ms-tds の上に HDBC ドライバを作る。ODBC ドライバや C ライブラリは不要。

## HDBC とは

- Haskell の古典的な DB 抽象化ライブラリ(Perl DBI / Python DB-API 風)。
- `IConnection` クラス(`run`, `prepare`, `commit`, `rollback`, `getTables`, `describeTable` など)と
  `Statement` レコード(`execute`, `fetchRow`, `getColumnNames`, `describeResult` など)を
  ドライバが実装し、値は `SqlValue` でやり取りする。
- 主なドライバ: HDBC-postgresql, HDBC-sqlite3, HDBC-odbc。
  SQL Server からは現状 HDBC-odbc 経由(unixODBC + Microsoft ODBC Driver が必要)。
- HDBC の上に relational-query-HDBC (HRR) があり、`Database.HDBC.Schema.SQLServer` を持つ。
- Hackage のダウンロード数(目安): HDBC 44k, HDBC-odbc 26.8k, relational-query-HDBC 25.8k。
- 名前 HDBC-mssql は Hackage で未使用。

## mssql-simple を変えずに作れるか

MVP は mssql-simple 0.7.1 のままで作れる。

| 必要なもの | 使うもの |
|---|---|
| パラメータ付き実行 | `executeSqlRequest :: Text -> [Param] -> RpcRequest`, `Param` / `ParamValue (..)` / `ToParam` |
| 送信 | `rpc` に `RpcQuerySet` インスタンス(`toRpcRequest`)を持つ newtype を渡す |
| 結果の受け取り | 公開されている TokenStreamParser(`Parser (..)`, `item`, `satisfy`)で `RpcResponseSet` / `ResultSet` を自作 |
| 値の変換 | ms-tds の `Data` / `dataField` から `SqlValue` へ |
| トランザクション | 接続時に `SET IMPLICIT_TRANSACTIONS ON`、commit は `IF @@TRANCOUNT > 0 COMMIT` |

制約: 応答全体をバッファしてから `fetchRow` で返す(ストリーミングではない)。

mssql-simple 0.7.2 で raw な結果 API(`nextResultSet`、生の行、rowsAffected)を足せば
ストリーミングにできる(フェーズ 3)。

## リスク

- `?` → `@P1, @P2, ...` の書き換え。文字列リテラル、`[識別子]`、コメント(`--`, `/* */`)内は飛ばす。
- `SqlNull` を送るときの宣言型(`nvarchar(1)` などで足りるか)。
- `SqlByteString` は varbinary として送る。
- ms-tds は varchar を Text にしない(nvarchar のみ)。CP932 などの照合順序に注意。
  まず `SqlByteString` で返し、コードページ対応はフェーズ 3。
- TDS には SQLSTATE がない。`seState` は空、`seNativeError` はエラー番号、`seErrorMsg` はメッセージ。

## フェーズ 1 の実装メモ

- mssql-simple は変更していない。`sql`(パラメータなし: SQL バッチ)と `rpc`(パラメータあり:
  `executeSqlRequest` による `sp_executesql`)に、トークン列をそのまま受け取る独自の
  `ResultSet` / `RpcResponseSet` インスタンス(`many item`)を渡し、結果の組み立て
  (最初の結果セット、DONE の行数の合計、ERROR)は HDBC-mssql 側で行う。
- `execute` の戻り値: 結果セットがあれば 0、なければ DONE / DONEINPROC の行数の合計。
- `SqlNull` は NULL の `nvarchar(4000)`。サーバーで確認したところ、暗黙変換できないのは
  binary / varbinary 列だけだった(`varbinary(1)` や `sql_variant` の NULL ではもっと多くの型で失敗する)。
- `SqlRational` は有限小数で表せて 38 桁に収まれば `decimal(38, s)`、それ以外は `float`。
- `getTables` は全スキーマの BASE TABLE の名前(スキーマ名なし)、`describeTable` は
  `SELECT * FROM <名前> WHERE 1 = 0` の列メタデータ。フェーズ 2 で見直す。

## フェーズ

- **フェーズ 0**(済): プロジェクトの骨組み(cabal パッケージ、テスト、CI: GHC 9.2 - 9.12、SQL Server 2017 / 2019 / 2022)。
- **フェーズ 1**(済): MVP。`connectMSSQL`、`IConnection` / `Statement`、`?` の書き換え、`SqlValue` 変換、
  バッファした fetch、トランザクション、`SqlError` への変換。
- **フェーズ 2**: `getTables` / `describeTable` / `describeResult`、HDBC 共通テスト(HDBC-postgresql などの testsuite)の移植、HRR での動作確認。
- **フェーズ 3**: varchar のコードページ対応、mssql-simple 0.7.2 によるストリーミング、接続文字列。
