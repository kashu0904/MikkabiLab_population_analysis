# 浜松市 町字別・年齢別人口表 33以降工程 設計メモ

当初の設計の記録です。現行の工程、設定と保存先は [人口統計パイプラインの運用](../../docs/人口統計パイプライン.md) を参照してください。

## 1. 現在の状況

既存システムは、00〜32工程までで以下の流れになっている。

- 00工程: 浜松市HPからExcelを取得し、archiveとして凍結する。
- 10工程: archiveから作業コピーを作り、ファイル名表記揺れを監査する。
- 11工程: 承認済みリネーム計画に基づき、作業コピー側をリネームする。
- 20工程: Excel内部構造を非結合の中間Excelへ正規化する。
- 30工程: 20工程の中間Excelをブック単位RDSキャッシュへ変換する。
- 31工程: RDSキャッシュから candidate DuckDB を作る。
- 32工程: 31工程の area_set_changes_unclassified.csv から known_area_set_changes.csv 登録用ドラフトを作る。

31工程では population_long を作るが、これは「正本人口テーブル」であり、原則として単歳人口のみを入れる。5歳階級、年齢3区分、総人口、高齢化率、平均年齢などは population_long へ混ぜない。

32工程は人口本体を変更しない。known_area_set_changes.csv に登録された差分は、31工程で classified として扱われるが、population_long の area_name や district_name を直接書き換えるものではない。

## 2. ここまで決定した方針

### 2.1 30代工程と40代工程の役割分担

30代工程は DuckDB を作り上げる工程とする。

40代工程は CSV/RDS を書き出す工程とする。

### 2.2 analysis_area_membership_rules.csv は作らない

当初は analysis_area_membership_rules.csv で「どの町字をどの分析地区に所属させるか」を管理する案があったが、これは採用しない。

理由は、分析用という名目で元データ上の地区所属を変えると、正本データの改変に見えるためである。

したがって、30代DuckDBでは元データ上の地区所属を維持し、known_area_set_changes.csv に該当する町字・地区をマーキングするだけにする。

### 2.3 書き出し時だけ処理方針を制御する

地区所属変更、住居表示、町字新設・廃止、表記揺れなどは、30代工程で無理に統合・再配置しない。

40代工程で export_profiles.yml と export_area_treatment_rules.csv を使い、書き出し時にどう扱うかを選ぶ。

処理した内容は必ず audit にログとして残す。

### 2.4 人口ファイルと派生指標ファイルは分ける

人口ファイルと、高齢化率・平均年齢等の派生指標ファイルは分ける。

ただし、それぞれのファイル内では「地区全体」と「地区内の町字」を同じファイルに入れる。

例:

- 三ヶ日地区_population_age1_by_district.csv
- 三ヶ日地区_indicators_by_district.csv

### 2.5 地区全体と町字の区別

同じファイル内では以下の列で区別する。

- export_district_name: 書き出し対象地区名
- area_role: district_total / member_area
- area_level: district / aza など
- area_sort_order: 地区内並び順。0は地区全体。
- area_id: 機械処理用ID
- area_display_name: 図表表示用名称

## 3. 新設工程

### 33_mark_known_area_changes_in_duckdb.R

31工程candidate DuckDBをコピーし、known_area_set_changes.csv により classified になった町字集合差分を population_area_change_marks としてマーキングする。

population_long は書き換えない。

主な出力テーブル:

- area_change_mark_rules
- population_area_change_marks
- population_long_with_change_marks
- area_change_mark_summary
- export_decision_required_area_marks

### 34_build_final_population_duckdb.R

33工程marked DuckDBをfinal DuckDBへ昇格する。

population_long は書き換えない。地区所属再配置・統合・除外は行わない。

基本的なNG項目があれば停止する。

### 35_build_derived_tables_observed.R

34工程final DuckDBに、observedベースの派生テーブルを作る。

高齢化率・平均年齢などの計算方法は metadata/indicator_definitions.yml で管理する。

主な出力テーブル:

- mart_population_age1_observed
- mart_population_total_observed
- mart_population_age3_observed
- mart_population_age5_observed
- mart_population_indicators_observed

### 40_prepare_export_profiles.R

40代書き出し用metadataテンプレートを作る。

作成するファイル:

- metadata/export_profiles.yml
- metadata/export_area_treatment_rules.csv
- metadata/area_export_order.csv
- metadata/README_export_system.md

### 41_export_area_csv_rds.R

35工程DuckDBから、地区別CSV/RDSを書き出す。

export_profiles.yml の各profileに従う。

known_area_set_changes.csv 由来のマーキング対象については、profileごとの mode で扱いを制御する。

mode:

- strict: 未判断のマーキング対象があれば停止。
- observed_only: 元データ上の地区所属のまま出力し、ログだけ残す。
- apply_export_rules: export_area_treatment_rules.csv に従って出力時だけ処理する。

### 42_validate_export_files.R

41工程で書き出したCSV/RDSを再読込し、manifestと照合する。

確認項目:

- ファイル存在
- sha256一致
- 行数一致
- 列数一致
- 読み込み可能性

## 4. 既存システム側で修正を検討すべき点

### 4.1 31工程の重い検証はDuckDB SQL内で完結させる

現行31工程では、重い検証をONにした場合に、population_observed_long や excel_control_totals をRメモリへ読み戻して検証する箇所がある。

これはPC負荷が大きくなるため、将来的にはDuckDB SQL内で検証テーブルを作り、NG行だけRへ取り出す方式に変える方がよい。

### 4.2 32工程のREADMEに「knownはマーキングであり本体変更ではない」と明記する

32工程の既存説明には近い記述があるが、今後はさらに明確にする。

known_area_set_changes.csv は「町字集合差分を既知化するための管理表」であり、地区所属や人口値を変更するものではない。

### 4.3 analysis_area_membership_rules.csv は廃案として残す

誤って新設しないよう、README等に「analysis_area_membership_rules.csv は採用しない」と明記する。

代替は export_area_treatment_rules.csv である。

### 4.4 41工程の初期運用は observed_only が現実的

最初から strict にすると、export_area_treatment_rules.csv が未整備の段階で停止しやすい。

初期確認では export_profiles.yml の mode を observed_only にして、出力とログを確認するのがよい。

本番配布・公表用では strict または apply_export_rules にする。
