50代工程 人口図表出力システム README
====================================

目的
----
41工程が生成したRDSを入力として、人口図表を PDF / SVG / PNG で出力します。
Excelは再読込しません。30〜41工程のデータ生成処理には戻らず、50代工程は描画専用工程として扱います。

前提
----
1. 41工程は、人口ピラミッド用に次の設定で再実行してください。

   EXPORT_INCLUDE_SEXES <- c("total", "male", "female")

2. 10月の図も出したい場合は、41工程側でも次のように10月を含めてください。

   EXPORT_MONTHS <- c("04", "10")

3. 50代工程だけで10月を指定しても、41工程RDSに10月がなければ出力されません。その場合は audit/plot_skipped.csv に記録されます。

人口ピラミッドについて
----------------------
人口ピラミッドは既存の完成形を厳守します。

- ggplot2では再実装しません。
- pyramid::pyramids() を使います。
- 男性Left、女性Rightです。
- 色は既存の Population Pyramid of Mikkabi Town.R の指定を固定で踏襲します。
- 割合版の横軸は仕様として 0〜5% 固定です。
- 0〜5%を超える場合も警告は出しません。
- 人数版も出力可能ですが、人数版は人数軸のため pretty() により軸を決めます。

出力形式
--------
PDF / SVG / PNG に対応します。

PDF:
  同一図種だけを1つのPDFにまとめます。
  1ページ1図です。
  人口ピラミッドと総人口推移など、異なる性質の図は混ぜません。

SVG / PNG:
  1図1ファイルです。
  PDFの各ページ相当を、同じグループ名のフォルダ内に分割出力します。

主なgroup profile
-----------------
1. district_with_member_areas
   地区全体 + その地区内の全町字をまとめます。
   例: 三ヶ日地区__人口ピラミッド__percent__2025-04.pdf

2. ward_with_district_totals
   指定区に属する各地区の「地区全体」だけをまとめます。
   例: 浜名区__地区全体__人口ピラミッド__percent__2025-04.pdf

3. city_with_ward_totals
   浜松市（全体） + 中央区 + 浜名区 + 天竜区をまとめます。
   例: 浜松市3区__区全体__人口ピラミッド__percent__2025-04.pdf
   先頭ページは必ず浜松市（全体）です。

作成する主な図表
----------------
人口ピラミッド系:
- population_pyramid_percent  人口ピラミッド割合版
- population_pyramid_count    人口ピラミッド人数版

人口推移・年齢階級系:
- pop_00_04        0〜4歳人口推移
- pop_00_14        0〜14歳人口推移
- pop_15_64        15〜64歳人口推移
- pop_65_plus      65歳以上人口推移
- pop_age3_count   年齢3区分総人口推移（人数）
- pop_age3_share   年齢3区分構成比推移（割合）
- pop_age20_count  年齢20区分総人口推移（人数）
- pop_age20_share  年齢20区分構成比推移（割合）

比率推移系:
- ratio_ageing     高齢化率
- ratio_late       後期高齢化率
- ratio_dep        従属人口比率
- ratio_dep_youth  年少人口従属比率
- ratio_dep_old    老年人口従属比率
- ratio_all        主要人口比率まとめ

最新年横断比較系:
- latest_arate_bar  最新年の各町字高齢化率比較
  ※町字を高齢化率降順、地区全体を右端に配置します。
- latest_total_bar  最新年の各町字人口比較
  ※地区全体は入れず、町字のみ人口降順です。
- latest_total_pie  最新年の各町字人口構成比円グラフ
  ※地区全体は入れません。全地区一括では標準OFF推奨です。

ファイル構成
------------
50_観測人口の推移・年齢構成・人口ピラミッドを出力.R
  50工程本体です。

lib/50_人口図表の配色・文字・レイアウト設定.R
  デザイン設定です。

lib/50_人口図表用に観測RDSと人口・指標の系列を読み込む.R
  41工程RDS読込、グループ作成、データ整形です。

lib/50_人口推移・年齢構成・人口指標のグラフ作成.R
  ggplot2系図表関数です。

lib/50_男女別・年齢別の人数と割合の人口ピラミッド作成.R
  pyramid::pyramids() による人口ピラミッド関数です。

lib/50_人口図表の保存形式・出力パス・実行ログ処理.R
  PDF/SVG/PNG書き出し、ログ、manifest関数です。

scripts/01_指定地区の人口図表をRStudioの画面で確認.R
  単地区のPlot pane確認用です。保存しません。

scripts/02_指定地区の人口図表をPDF・PNG・SVGで試験出力.R
  三ヶ日地区など単発地区で多バリエーションを一括出力するテスト用です。

scripts/03_指定した地区・区・市の組み合わせで人口図表を出力.R
  任意のgroup profileを組み合わせる確認用です。

scripts/04_全地区・区・市の人口推移・年齢構成・ピラミッドを一括出力.R
  全地区一括用です。重いので、02/03で確認してから使ってください。

出力先
------
新しい出力: リポジトリの figures/浜松市/50_population_plots/<run_id>/
過去の出力: リポジトリの archive/outputs/data/exports/50_population_plots/<run_id>/
現行の工程詳細: リポジトリの docs/工程リファレンス.md

主な監査ファイル:
- audit/plot_export_manifest.csv
- audit/plot_skipped.csv
- audit/plot_input_files.csv
- audit/warnings.txt
- audit/process_manifest.json

推奨する最初の実行
------------------
まず単地区テストを実行してください。

Rscript scripts/02_指定地区の人口図表をPDF・PNG・SVGで試験出力.R

その後、必要に応じて scripts/03 または scripts/04 を実行してください。

注意
----
PDFのフォント埋め込みは試行します。失敗しても処理は継続し、warnings.txtに記録します。
