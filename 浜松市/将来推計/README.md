# 浜松市の将来推計

35の観測値DBを起点に、浜松市の地区ごとの将来人口を計算します。36で推計DB、`42-project` で推計CSV/RDSを作り、52で41の実績CSV/RDSと合わせて比較図を出力します。

| 実行名 | 結果 |
|---|---|
| `projection` | 36 → `42-project`。推計DBとCSV/RDSを作成 |
| `projection-with-plots` | 36 → `42-project` → 52。保存済みの41を参照して実績・推計の比較図まで作成 |
| `52` | 保存済みの41と `42-project` を使って比較図を作成 |

~~~powershell
python -B run_population.py run hamamatsu projection-with-plots --dry-run
python -B run_population.py run hamamatsu 52
~~~

RStudioで比較図を作る場合は同じ52の入口を `source()` します。出力は `figures/浜松市/52_projection_plots_from_41_42_rds/` です。 [52_浜松市の地区別実績人口と将来推計を比較図・人口ピラミッドで出力.R](52_浜松市の地区別実績人口と将来推計を比較図・人口ピラミッドで出力.R)

基準年・推計年・地区の対応・変化率の重みは浜松市の設定にあります。観測と将来の地区総人口を表にする場合は `43-summary` を使います。 [浜松市の推計設定](../../自治体別人口/浜松市/将来推計/将来人口推計の基準年・対象地域・計算条件設定.R) · [比較図・出力の仕様](../../docs/工程リファレンス.md)

浜名区の公表推計、三ヶ日・引佐・細江の実績・推計ピラミッド、講座配布用CSVはこちらから実行できます。 [将来推計の単発資料](単発資料/README.md)
