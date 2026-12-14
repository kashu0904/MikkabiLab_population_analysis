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
