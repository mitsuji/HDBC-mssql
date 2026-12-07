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

制約(フェーズ 1-2): 応答全体をバッファしてから `fetchRow` で返す(ストリーミングではない)。
フェーズ 3 で mssql-simple 0.7.2 の raw な結果 API(`nextResultSet`、`nextRow`、`rowsAffected`)を使って
ストリーミングにした。0.7.2.0 のリリース後、mssql-simple の下限を 0.7.2 に上げてバッファの経路は削除した。

## リスク

- `?` → `@P1, @P2, ...` の書き換え。文字列リテラル、`[識別子]`、コメント(`--`, `/* */`)内は飛ばす。
- `SqlNull` を送るときの宣言型(`nvarchar(1)` などで足りるか)。
- `SqlByteString` は varbinary として送る。
- ms-tds は varchar を Text にしない(nvarchar のみ)。CP932 などの照合順序に注意。
  まず `SqlByteString` で返し、フェーズ 3 で照合順序のコードページから `SqlString` にした。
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
- `getTables` / `describeTable` はフェーズ 2 で見直した(下記)。

## フェーズ 2 の実装メモ

- `getTables`: `sys.tables` のユーザーテーブル。既定スキーマ(`SCHEMA_NAME()`)は名前だけ、
  他のスキーマは `schema.name`(同名テーブルの区別と、そのまま `describeTable` や SQL に使えるように)。
- `describeTable`: 名前をパラメータでサーバーに渡して `OBJECT_ID` と `QUOTENAME` で
  `[schema].[name]` に解決してから(`#temp` は `tempdb..` で確認して `[#temp]`)、
  `SELECT * FROM ... WHERE 1 = 0` の列メタデータを返す。名前を文に直接埋め込まないので、
  存在しない名前や `;` を含む名前は driver のエラー(`seNativeError = -1`)になる。
- HDBC 共通テスト: HDBC-postgresql 2.5.0.2 の testsrc(HUnit、69 ケース)を test-common/ に移植。
  変更点は test-common/README.md。SQL Server に interval 型がないので、TimeDiff は秒単位で比較
  (`SqlRational` から TimeDiff への HDBC の変換が小数を切り捨てるため)。
- HRR: relational-query-HDBC 0.7.2.1 / relational-query 0.12.3 で確認(`cabal test -f hrr HDBC-mssql-hrr`)。
  `Database.HDBC.Schema.SQLServer` のスキーマドライバ(列と型、NOT NULL、主キーをカタログから読む:
  `defineTableFromDB` がコンパイル時に使う処理)、`defineTableDefault` で定義した表への
  INSERT、プレースホルダー付き SELECT、主キーでの UPDATE。依存が大きいのでフラグで分けた。

## フェーズ 3 の実装メモ

- コードページ(`Internal/CodePage.hs`): 照合順序の 4 バイト(リトルエンディアン。ms-tds はビッグエンディアンで
  読むので入れ替える)の下位 16 ビットが LCID、ビット 26 が UTF-8。SQL 照合順序(SortId ≠ 0)は
  ソート順のコードページ、`_UTF8` は 65001、Windows 照合順序は LCID の ANSI コードページ
  (Microsoft の資料から独自に表を作った。FreeTDS は LGPL なので参照していない)。
  デコードは GHC の `mkTextEncoding "CPnnn//TRANSLIT"`(POSIX では iconv)。CP1255 / CP1258 で
  iconv が最後の文字を保留するので NUL を足して落とす。GHC 9.4 で作れない CP1258 は表を内蔵
  (結合文字の合成はしない)。コードページが使えなければ `SqlByteString`。17 の照合順序で確認。
- ストリーミング(`Internal/Stream.hs`、mssql-simple 0.7.2 以上):
  - スレッドが `queryMultiple` の中で `nextRow` を読み、行を先読みする(1 MiB まで)。
    `fetchRow` は溜まった行をまとめて受け取る。1 行ずつスレッドを切り替えると、呼び出し側が
    bound thread(main など)のとき OS スレッドの切り替えで 1 行 30µs かかった(300 万行で 100 秒 → 13 秒)。
  - 接続は「ストリーム中の文」を持ち、ほかの要求(別の文、commit など)の前に残りの行をメモリに
    読む(遅延の `fetchAllRows` もそのまま動く)。`finish` は残りを読み捨てる(バッチの後の文も実行される)。
    `disconnect` は ATTENTION で取り消す。
  - サーバーのエラーは最後の行の後(または `finish`)で投げる。
  - `withRawConnection` はストリーム中の行を読んでから mssql-simple の接続を渡す。
  - mssql-simple 0.7.x の `readResponse` で ATTENTION 応答の判定が遅延評価になっていて、応答全体の
    トークンが最後まで保持されていた(300 万行で 935 MB)。0.7.1.1 / 0.7.2.0 で修正。
- 接続文字列(`Internal/ConnectionString.hs`): ADO.NET / ODBC のキー(大文字小文字・空白を無視)。
  `{}` と `'` `"` の引用。統合認証、名前付きインスタンス、MARS、未知のキーはエラー。

## フェーズ

- **フェーズ 0**(済): プロジェクトの骨組み(cabal パッケージ、テスト、CI: GHC 9.2 - 9.12、SQL Server 2017 / 2019 / 2022)。
- **フェーズ 1**(済): MVP。`connectMSSQL`、`IConnection` / `Statement`、`?` の書き換え、`SqlValue` 変換、
  バッファした fetch、トランザクション、`SqlError` への変換。
- **フェーズ 2**(済): `getTables` / `describeTable` / `describeResult`、HDBC 共通テスト(HDBC-postgresql などの testsuite)の移植、HRR での動作確認。
- **フェーズ 3**(済): varchar のコードページ対応、mssql-simple 0.7.2 によるストリーミング、接続文字列。
