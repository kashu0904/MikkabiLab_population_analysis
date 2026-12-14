# 人口統計共通処理

各自治体の31工程が作る候補DuckDBを受け取る、共通の人口集計・推計・図表の実装です。浜松市と豊橋市の候補DBでは、各歳・男女別等を持つ `population_long` の34列の名前・並び・型が一致しています。公表年齢階級や町字の変遷など、必要な自治体別の監査情報も保持します。 [自治体ごとの取得・取込](../自治体別人口/README.md)

| 処理 | 入力と工程 |
|---|---|
| 人口実績 | 31の候補DuckDB → 33の地域変更の記録 → 34の最終DB → 35の観測指標 → 41のCSV/RDS → 50の人口図表 |
| 将来推計 | 35の実績DB → 36の推計DB → `42-project` の推計CSV/RDS → 52で41の実績と比較して作図 |
| 監査 | `42-validate` で41の出力ファイル・行列数・ハッシュを点検 |

31工程は一括実行に含まれません。新しい候補DBを作る場合は `python -B run_population.py run <自治体ID> 31` を単独で実行します。浜松市の31は処理負荷が大きい工程です。候補DBを更新するまで、33以降は保存済みの候補DBを使用します。

31から引き継ぐ場合は、候補DBが入った `candidate/` と `process_manifest.json` がある実行フォルダを指定します。各市の候補DBは、それぞれの作業領域の `data/processed/31_build_population_duckdb/` に保存されます。

~~~powershell
python -B run_population.py run hamamatsu observed-from-duckdb --input "31=<浜松の31実行フォルダ>" --dry-run
python -B run_population.py run toyohashi observed-from-duckdb-with-plots --input "31=<豊橋の31実行フォルダ>" --dry-run
~~~

`observed-from-duckdb` は33〜41、`observed-from-duckdb-with-plots` は続けて50も実行します。将来推計と比較図は `projection-with-plots` です。観測側の41を指定するときは `--input 41=...` を付けます。 [工程・入出力の詳細](../docs/工程リファレンス.md)

## RStudioから実行する

共通工程のR実行入口は `実行入口/` にあります。`options(population.municipality = "toyohashi")` で豊橋市、`"hamamatsu"` で浜松市を選んでから、対象のRファイルを `source()` します。選択が省略されたときは浜松市の作業領域を使います。 [実績のR入口](実行入口/人口実績/) · [推計のR入口](実行入口/将来推計/)
