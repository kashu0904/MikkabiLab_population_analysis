# 豊橋市の将来推計

公開CSVに基づく市全体の実績DB（35）を入力に、浜松市と共通の36で推計DB、`42-project` で推計CSV/RDSを作ります。52は、保存済みの41と推計CSV/RDSを使って比較図を出力します。

~~~powershell
python -B run_population.py run toyohashi projection-with-plots --dry-run
python -B run_population.py run toyohashi 52
~~~

データまで出力する場合は `projection`、図表まで作成する場合は `projection-with-plots` を使います。RStudioで比較図を出力する場合は、同じ52の入口を `source()` します。 [52_豊橋市全体の実績人口と将来推計を比較図・人口ピラミッドで出力.R](52_豊橋市全体の実績人口と将来推計を比較図・人口ピラミッドで出力.R) · [豊橋市の推計設定](../../自治体別人口/豊橋市/将来推計/将来人口推計の基準年・対象地域・計算条件設定.R)

コード内の日本人人口を使う既存研究用の推計は `report-projection` から実行できます。 [単発資料](単発資料/README.md)
