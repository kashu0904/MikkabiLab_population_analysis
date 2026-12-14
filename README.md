# 人口統計データ分析

浜松市と豊橋市の公開人口統計を取得し、正規化、DuckDBでの集計、CSV/RDSと図表の書き出しを行います。

## 実行する

リポジトリのルートで、Python 3.11以降とR 4.4系の環境から実行します。

~~~powershell
python -B run_population.py list
python -B run_population.py list hamamatsu
python -B run_population.py run hamamatsu observed-with-plots --dry-run
~~~

| 用途 | コマンドの `run` 以降 |
|---|---|
| 浜松市の保存済み31候補DBから、人口実績の集計・CSV/RDS・図表まで | `hamamatsu observed-with-plots` |
| 豊橋市の保存済み31候補DBから、人口実績の集計・CSV/RDS・図表まで | `toyohashi observed-with-plots` |
| 候補DuckDBから両市共通の実績集計 | `hamamatsu observed-from-duckdb` または `toyohashi observed-from-duckdb` |
| 既存の実績DBと実績CSV/RDSから、将来推計と比較図まで | `hamamatsu projection-with-plots` または `toyohashi projection-with-plots` |
| 浜松市の最新時点の人口・世帯数を表で確認 | `hamamatsu latest-overview` または `hamamatsu latest-overview-current-admin` |

31工程は一括実行に含まれません。新しい候補DBを作る場合は `python -B run_population.py run <自治体ID> 31` を単独で実行します。浜松市の31は処理負荷が大きい工程です。候補DBを更新するまで、33以降は保存済みの候補DBを使用します。

`--dry-run` は工程順と入出力先を表示します。特定の既存実行を指定するには、たとえば `--input 41="<41工程の実行フォルダ>"` を渡します。まとめて実行した工程同士は、その実行で作ったフォルダを次の工程に渡します。

## ファイルを探す

| 場所 | 内容 |
|---|---|
| [figures/](figures/) | PDF・SVG・PNG・HTMLなどの成果物。自治体と作図工程の名前から探せます |
| [浜松市](浜松市/README.md)・[豊橋市](豊橋市/README.md) | 市ごとに人口実績・将来推計の入口と作業領域を案内 |
| [人口統計共通処理](人口統計共通処理/README.md) | 31の候補DuckDBから共通の実績集計、推計、CSV/RDS、図表を作成 |
| [自治体別人口](自治体別人口/README.md) | 浜松市のExcel、豊橋市のCSVの取得から候補DuckDBまで。各市の設定や資料もここで管理 |
| [自治会](population_pipeline/jichikai/) | 自治会データの取得・集計・描画・地区順設定。 [自治会の実行方法](docs/自治会/自治会パイプライン.md) |
| [単発の分析・図表](population_pipeline/one_off/README.md) | 市ごとの人口実績・将来推計の単発入口と、自治会・作例の一覧 |
| [従来のExcel分析](population_pipeline/legacy_excel/)・[R Markdown帳票](rmarkdown/) | 元Excelの統合、時系列分析、人口ピラミッド、帳票。 [Excel分析の操作](docs/三ヶ日町_旧Excelワークフロー.md) |
| [工程登録](config/population_pipeline.json) | 自治体、工程、まとめて実行する工程順の登録 |
| [浜松市の作業領域](浜松市/町字別・年齢別人口表/)・[豊橋市の作業領域](豊橋市/年齢各歳男女別人口表/) | 原本・中間データ・DB・自治体ごとの従来の実行入口 |
| [自治会の作業領域](data/自治会/) | 年度別の取得・集計データ |
| [アーカイブ](archive/README.md) | 旧成果物・旧コードと移動台帳 |

人口統計の実装は `人口統計共通処理/` と `自治体別人口/`、自治会や従来のExcel分析は `population_pipeline/` にあります。ルートの `fetch/`、`scripts/`、`lib/` にある従来のパスも、互換入口として実行できます。

新しい図表の既定先は `figures/<自治体>/<用途>/<実行ID>/` です。リポジトリ外に保存する場合は `--figures-root "D:/人口成果物"` を指定できます。旧図表は [アーカイブ](archive/README.md) の移動台帳から探せます。処理済みの観測CSV/RDSと推計CSV/RDSは、従来どおり各作業領域の `data/exports/` にあります。

- [00〜99の工程リファレンス](docs/工程リファレンス.md)
- [実行環境と新しい自治体の追加方法](docs/人口統計パイプライン.md)
- [自治会の取得・集計・作図](docs/自治会/自治会パイプライン.md)
- [旧成果物・旧コード・保留ファイルのアーカイブ](archive/README.md)
- [工程ファイル名の旧名と新名](docs/工程ファイル名対応表.md)
