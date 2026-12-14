# 浜松市の人口実績

公表Excelから人口の実績を集計し、地区・町字・行政単位の推移や人口ピラミッドを作ります。最新人口概況は、実績人口と地区別世帯数を合わせた確認用の表です。

| 工程 | 内容 |
|---|---|
| 00 → 10 → 11 → 20 → 30 | 公開Excelの取得、ファイル名の監査と確定、地区別Excelの正規化、RDSキャッシュ作成 |
| 31 → 33 → 34 → 35 → 41 | キャッシュをDBに取り込み、観測指標と地区・町字別のCSV/RDSを作成 |
| 50 | 41から人口推移、人口ピラミッド、年齢構成、高齢化率などをPDF・SVG・PNGで出力 |

リポジトリのルートで実行します。保存済みの31候補DBから作図まで進むときは `observed-with-plots`、保存済みの41から作図するときは `50` を使います。

~~~powershell
python -B run_population.py run hamamatsu observed-with-plots --dry-run
python -B run_population.py run hamamatsu 50
~~~

RStudioから作図する場合は、図表の入口を `source()` します。出力先は `figures/浜松市/50_population_plots/` です。 [50_浜松市の地区・町字・行政単位の人口推移と人口ピラミッドを出力.R](50_浜松市の地区・町字・行政単位の人口推移と人口ピラミッドを出力.R)

## 最新人口概況

41の最新の人口指標と、`households` の地区別世帯数を結合し、総人口・世帯数・平均世帯員・高齢化率などのHTMLとCSVを作ります。表の人口年月と世帯数年月、および `join_check.csv` で結合結果を確認できます。

| 実行名 | 表示範囲 | RStudioの入口 |
|---|---|---|
| `latest-overview`（従来の `99`） | 市・区・地区の標準版 | [99_浜松市・区・地区の最新人口と世帯数をHTML・CSV出力.R](99_浜松市・区・地区の最新人口と世帯数をHTML・CSV出力.R) |
| `latest-overview-current-admin`（従来の `99-current`） | 市・現行3区・地区の表。地区は地域別に表示 | [99_浜松市・現行3区・地区の最新人口と世帯数をHTML・CSV出力.R](99_浜松市・現行3区・地区の最新人口と世帯数をHTML・CSV出力.R) |

~~~powershell
python -B run_population.py run hamamatsu latest-overview
python -B run_population.py run hamamatsu latest-overview-current-admin
~~~

既定の保存先は `figures/浜松市/99_quick_latest_area_overview/` と `figures/浜松市/99_current_admin_overview/` です。 [入力と出力の詳細](../../docs/工程リファレンス.md)

期間や地区を決めた人口増減比較、1950年人口ピラミッド、旧Excelの図表はこちらから実行できます。 [人口実績の単発資料](単発資料/README.md)

## 三ヶ日・引佐・細江の平均世帯人員

2006〜2026年の各年4月1日時点相当について、市の「区別・町字別世帯数人口一覧表」の地区小計から、世帯数・男女別人口・総人口を取り出します。平均世帯人員は同じ小計の総人口を世帯数で割った値です。

2006〜2008年は、市の旧表記に合わせて3月末の原本を使います。各年の4月末原本は照合表に参考として載せています。この系列は2012年4月まで日本人住民、2013年4月から日本人住民と外国人住民を対象にしています。 [浜松市の旧公表表記](https://www.city.hamamatsu.shizuoka.jp/gyousei/library/1_jinkou-setai/005_past_kubetsu.html) · [集計対象の説明](https://www.city.hamamatsu.shizuoka.jp/gyousei/library/1_jinkou-setai/005_kubetsu.html)

[原本セル対応表](../../自治体別人口/浜松市/人口実績/households/三地区の世帯数原本セル対応表.csv) に確認したシート、見出し、町字明細、小計の位置があります。2006年は「住民登録計」、2007年以降は「小計」を使います。2013年以降の引佐には神宮寺町を含めます。2013年の原本では「24町」と表示されていますが、神宮寺町を含む25行の明細合計が小計と一致します。

各地区の世帯数・男女別人口・総人口を町字明細の合計と照合し、各行で男＋女＝計を確認します。基準日をそろえた上で、41工程の年齢別人口表の地区計と町字別総人口も照合します。算術の不一致は実行を停止し、年齢別人口との差や町数表記の差は照合結果に記録します。

リポジトリのルートから実行します。使用するPythonは3.11以降です。

~~~powershell
python -m pip install xlrd openpyxl duckdb matplotlib
python -B '自治体別人口/浜松市/人口実績/households/三地区の4月世帯数と平均世帯人員を集計.py'
~~~

既定では世帯数の保存済みスナップショット `2026-04-27T134129+0900` と、41工程の保存済み出力 `20260621_071627` を参照します。出力先は `data/exports/hamamatsu_household_size_april/<実行日時>/` で、3地区の年次一覧、地区別CSV、照合CSV、DuckDB、推移図（PNG・SVG）が入ります。`--check-only` で照合だけ実行できます。DuckDBの `district_april` は各年の採用値、`source_subtotals` と `town_detail` は原本から転記した明細、`reconciliation` は照合結果です。

## 旧北区・旧浜北区・旧中区の比較

2006〜2026年について、2023年末の区割りを基準に同じ区域を追います。旧北区に三方原を含め、都田と新都田は各年の町字をそれぞれ一度だけ加えます。旧中区では東地区とアクト地区を同じ地区として扱い、旧花川地区は2019年まで別に加え、2020年以降は萩丘の小計に含めます。旧浜北区は麁玉・浜名・赤佐・北浜・中瀬です。

2006〜2008年は3月末値です。2012年4月までは日本人住民、2013年4月以降は外国人住民を含みます。旧中区の2006・2024年は、原本で瓜内町と法枝町の旧中区分が分かれていないため、両町の旧中区分を除いた参考値です。2025・2026年は世帯表で旧中区分が別掲され、加算できます。その2町の旧中区分は、年齢別人口表で独立に照合できる範囲から外して差を表示します。

町字明細は年齢別人口表の地区・町字名と対応させ、世帯数、男、女、計を原本の地区小計と照合します。2007〜2023年は公表区計とも照合します。DuckDBの `district_audit` と `town_detail` から原本セルをたどれます。

~~~powershell
python -B '自治体別人口/浜松市/人口実績/households/旧3区の4月世帯数と平均世帯人員を集計.py' --out-dir 'data/exports/hamamatsu_old_wards_household_size_april/再実行'
Rscript --vanilla -e "invisible(Sys.setlocale('LC_CTYPE','Japanese_Japan.utf8')); source(commandArgs(TRUE)[1L], encoding='UTF-8')" '自治体別人口/浜松市/人口実績/households/旧3区の世帯数と平均世帯人員の推移を作図.R' 'data/exports/hamamatsu_old_wards_household_size_april/再実行'
~~~

作図には ggplot2、patchwork、ragg、svglite を使います。ラベルの大きさや図の幅は作図スクリプトの冒頭で調整できます。

地区別の世帯数は、集計フォルダの `世帯数の棒グラフ/` に旧区別で出力できます。花川地区は2020年以降も花川町・西丘町の明細を足し、萩丘の公表小計からその分を引きます。棒グラフに使う値と集計の扱いは、同じフォルダのCSVに入ります。

~~~powershell
Rscript --vanilla -e "invisible(Sys.setlocale('LC_CTYPE','Japanese_Japan.utf8')); source(commandArgs(TRUE)[1L], encoding='UTF-8')" '自治体別人口/浜松市/人口実績/households/旧3区と地区別の世帯数を棒グラフにする.R' 'data/exports/hamamatsu_old_wards_household_size_april/再実行'
~~~

## 世帯数と平均世帯人員の一括作図

旧3区と25地区の年次表および図を、集計フォルダの `世帯数・平均世帯人員/` にまとめます。単体の世帯数は棒グラフ、比較の世帯数と平均世帯人員は折れ線グラフです。花川・萩丘は、世帯数と総人口の両方を合流前の区域にそろえてから平均世帯人員を計算します。旧区と地区のPNG・SVG、比較図、作図した値のCSVが入ります。

~~~powershell
Rscript --vanilla -e "invisible(Sys.setlocale('LC_CTYPE','Japanese_Japan.utf8')); source(commandArgs(TRUE)[1L], encoding='UTF-8')" '自治体別人口/浜松市/人口実績/households/旧3区と地区別の世帯数・平均世帯人員を作図.R' 'data/exports/hamamatsu_old_wards_household_size_april/2006-2026'
~~~

比較の折れ線で使う点の形は、[世帯数・平均世帯人員の作図設定.R](../../自治体別人口/浜松市/人口実績/households/世帯数・平均世帯人員の作図設定.R) で変更できます。区・地区名の右の番号を0〜25の整数に変更し、一括作図を実行します。設定スクリプト内に番号表があり、出力フォルダの `点の形と番号の早見表.png` で実際の記号も確認できます。
