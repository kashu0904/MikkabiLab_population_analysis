# 豊橋市の人口実績

00で取得した各歳男女別人口CSVを20で共通形式に変換します。31 → 33 → 34 → 35 → 41で市全体の観測DBおよび実績CSV/RDSを作り、50で人口推移・人口ピラミッドなどの図表を出力します。元のCSVが集約年齢階級で公表している箇所は、その公表階級を保持します。

~~~powershell
python -B run_population.py run toyohashi 20
python -B run_population.py run toyohashi observed-with-plots --dry-run
python -B run_population.py run toyohashi 50
~~~

`observed-with-plots` は保存済みの31候補DBから作図まで、`50` は保存済みの41から作図します。RStudioでは同じ50の入口を `source()` します。 [50_豊橋市全体の人口推移・年齢構成・人口ピラミッドを出力.R](50_豊橋市全体の人口推移・年齢構成・人口ピラミッドを出力.R) · [2026年9月の単発資料](単発資料/README.md)
