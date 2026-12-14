# 既存00〜32工程への修正提案

## 1. 31_build_population_duckdb_from_cache.R

### 修正提案1: 重い検証をDuckDB SQL化する

現行31工程は、初期調査段階では RUN_SINGLE_AGE_SEX_SUM_CHECK / RUN_CONTROL_TOTAL_CHECK / EXTRACT_EXCEL_CONTROL_TOTALS をOFFにしている。これは正しい。

ただし、本番検証でONにする場合、Rメモリへ巨大テーブルを読み戻す処理は避けるべきである。

修正方針:

- population_long を dbReadTable() で全量取得しない。
- DuckDB内で single_age_sex_sum_check_sql を作る。
- DuckDB内で control_total_check_sql を作る。
- Rへ取り出すのはNG行だけにする。

### 修正提案2: validation_summary の意味を明確化する

31工程の validation_summary は candidate DB の抽出状態を示すものとする。
final DB の判定は34工程の final_validation_summary に分離する。

## 2. 32_prepare_known_area_set_changes.R

### 修正提案1: known_area_set_changes.csv の位置づけを明記する

known_area_set_changes.csv は「既知差分管理表」であり、人口データ本体の地区所属を変更するものではない。

### 修正提案2: export_area_treatment_rules.csv との関係を追記する

known_area_set_changes.csv に district_reassignment / residential_addressing などを登録した場合、33工程で export_decision_required_area_marks に現れる。

それを40代書き出し時にどう扱うかは export_area_treatment_rules.csv で決める。

## 3. 新規metadataの位置づけ

### metadata/indicator_definitions.yml

35工程が読む。
高齢化率・平均年齢等の計算方法を一元管理する。

### metadata/export_profiles.yml

41工程が読む。
どのテーブルを、どの列で、CSV/RDSへ書き出すかを定義する。

### metadata/export_area_treatment_rules.csv

41工程が読む。
33工程でマーキングされた町字・地区を、書き出し時にどう扱うかを定義する。

### metadata/area_export_order.csv

41工程が読む。
地区別ファイル内の地区全体・町字の並び順を固定する。
