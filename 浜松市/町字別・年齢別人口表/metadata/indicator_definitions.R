# -*- coding: UTF-8 -*-
# ============================================================
# indicator_definitions.R
#
# 35工程で作成する人口指標・年齢階級派生テーブルの
# 「計算定義モジュール」です。
#
# このファイルは単なる定義書ではありません。
# 35_build_derived_tables_observed.R 本体に計算式を残さないため、
# 次の要素をすべてこのファイルに集約します。
#
#   1. 指標計算に共通する設定
#   2. 年齢集合の定義
#   3. 年齢3区分・5歳階級の作成方法
#   4. 個別指標の定義
#   5. ratio・平均年齢などの計算方法そのもの
#   6. DuckDB SQLを生成する関数
#
# 重要:
#   35工程本体は、このファイルを source() し、
#   build_all_observed_mart_sql() が返すSQLをDuckDBで実行するだけです。
#   35工程本体に、0〜14歳、15〜64歳、65歳以上、75歳以上、
#   SUM(numerator) / SUM(denominator)、age + 0.5 などの
#   指標計算ロジックを置かないでください。
#
# 禁止:
#   - DB接続
#   - CSV/RDSの読込
#   - ファイル出力
#   - setwd()
#   - 35工程の実行制御
#
# このファイルを書き換えると、次回35工程で生成されるSQLが変わり、
# 派生テーブルの計算結果に反映されます。
# 既存ファイルは工程側で自動上書きしません。
# ============================================================

# ============================================================
# 1. 共通設定
# ============================================================
indicator_settings <- list(
  # 指標計算に使う性別。
  # 通常は男女計 total を使います。
  # male / female に変更すれば、男女別指標の作成にも使えます。
  indicator_sex = "total",

  # 秘匿値 x の扱い。
  # TRUE の場合、population_status が 'published' または 'numeric' の人口だけを計算に使います。
  # x は0ではないため、勝手に0扱いしません。
  exclude_suppressed_values = TRUE,
  suppressed_value_strategy = "exclude",

  # ratio指標の出力倍率。
  # 100にすると、0.35ではなく35.0の百分率として出力します。
  ratio_output_multiplier = 100,

  # 平均年齢の計算方法。
  # 総務省統計局系の考え方に合わせ、満年齢の単歳人口に対して
  # 通常年齢は age + 0.5 を代表値として使います。
  average_age_method = "statistics_bureau_japan",
  age_midpoint_offset = 0.5,

  # 104歳以上などの開放階級を平均年齢計算で何歳として扱うか。
  # この値は「開放階級の代表値」としてそのまま使います。
  # 例: 104 にすれば104歳、104.5にすれば104.5歳として扱います。
  open_end_age_assumption = 104.5
)

# ============================================================
# 2. 年齢集合の定義
# ============================================================
# age_sets は、比率指標や人口列作成で使う年齢範囲の正本です。
# 35工程本体には age BETWEEN 0 AND 14 等を書きません。
#
# age_max = Inf は「その年齢以上」を意味します。
# output_column は mart_population_indicators_observed に出す人口列名です。
# ============================================================
age_sets <- list(
  total = list(
    label_ja = "総人口",
    age_min = 0,
    age_max = Inf,
    output_column = "total_population"
  ),

  child = list(
    label_ja = "年少人口",
    age_min = 0,
    age_max = 14,
    output_column = "age_0_14_population"
  ),

  working_age = list(
    label_ja = "生産年齢人口",
    age_min = 15,
    age_max = 64,
    output_column = "age_15_64_population"
  ),

  elderly = list(
    label_ja = "老年人口",
    age_min = 65,
    age_max = Inf,
    output_column = "age_65_plus_population"
  ),

  late_stage_elderly = list(
    label_ja = "後期高齢者人口",
    age_min = 75,
    age_max = Inf,
    output_column = "age_75_plus_population"
  )
)

# ============================================================
# 3. 年齢3区分・5歳階級の定義
# ============================================================
# age3_groups は mart_population_age3_observed の分類定義です。
# age5_bins は mart_population_age5_observed の階級作成ルールです。
# ============================================================
age3_groups <- list(
  list(id = "age_0_14", label_ja = "0〜14歳", age_min = 0, age_max = 14),
  list(id = "age_15_64", label_ja = "15〜64歳", age_min = 15, age_max = 64),
  list(id = "age_65_plus", label_ja = "65歳以上", age_min = 65, age_max = Inf)
)

age5_bins <- list(
  bin_width = 5,
  start_age = 0,
  open_end_min_age = 100,
  open_end_max_age = 104,
  open_end_label_ja = "100歳以上"
)

# ============================================================
# 4. 個別指標の定義
# ============================================================
# indicators は「何を計算するか」の定義です。
# method が計算方法を指し、ratio なら ratio_sql()、
# average_age_statistics_bureau_japan なら average_age_statistics_bureau_sql()
# によってSQL化されます。
#
# output_unit = "percent" は 35.0 のような百分率です。
# method = "ratio" の指標は ratio_sql() で100倍して出力します。
# ============================================================
indicators <- list(
  aging_rate = list(
    enabled = TRUE,
    label_ja = "高齢化率",
    method = "ratio",
    numerator = c("elderly"),
    denominator = c("total"),
    output_unit = "percent",
    description_ja = "65歳以上人口 / 総人口 * 100"
  ),

  late_stage_elderly_rate = list(
    enabled = TRUE,
    label_ja = "後期高齢化率",
    method = "ratio",
    numerator = c("late_stage_elderly"),
    denominator = c("total"),
    output_unit = "percent",
    description_ja = "75歳以上人口 / 総人口 * 100"
  ),

  child_rate = list(
    enabled = TRUE,
    label_ja = "年少人口割合",
    method = "ratio",
    numerator = c("child"),
    denominator = c("total"),
    output_unit = "percent",
    description_ja = "0〜14歳人口 / 総人口 * 100"
  ),

  working_age_rate = list(
    enabled = TRUE,
    label_ja = "生産年齢人口割合",
    method = "ratio",
    numerator = c("working_age"),
    denominator = c("total"),
    output_unit = "percent",
    description_ja = "15〜64歳人口 / 総人口 * 100"
  ),

  dependency_ratio = list(
    enabled = TRUE,
    label_ja = "従属人口比率",
    method = "ratio",
    numerator = c("child", "elderly"),
    denominator = c("working_age"),
    output_unit = "percent",
    description_ja = "(年少人口 + 老年人口) / 生産年齢人口 * 100"
  ),

  child_dependency_ratio = list(
    enabled = TRUE,
    label_ja = "年少従属人口比率",
    method = "ratio",
    numerator = c("child"),
    denominator = c("working_age"),
    output_unit = "percent",
    description_ja = "年少人口 / 生産年齢人口 * 100"
  ),

  old_age_dependency_ratio = list(
    enabled = TRUE,
    label_ja = "老年従属人口比率",
    method = "ratio",
    numerator = c("elderly"),
    denominator = c("working_age"),
    output_unit = "percent",
    description_ja = "老年人口 / 生産年齢人口 * 100"
  ),

  average_age = list(
    enabled = TRUE,
    label_ja = "平均年齢",
    method = "average_age_statistics_bureau_japan",
    population = c("total"),
    output_unit = "years",
    description_ja = "SUM((年齢代表値) * 人口) / SUM(人口)。通常年齢は age + 0.5、開放階級は open_end_age_assumption を代表値とする。"
  )
)

# ============================================================
# 5. SQL生成補助関数
# ============================================================
# ここから下が「計算方法の本体」です。
# 35工程本体ではなく、このファイルでSQL生成ロジックを管理します。
# ============================================================

sql_number <- function(x) {
  if (length(x) != 1 || is.na(x)) stop("SQL数値にできない値です。", call. = FALSE)
  if (is.infinite(x)) stop("InfはSQL数値として直接出力できません。", call. = FALSE)
  as.character(x)
}

sql_string <- function(x) {
  paste0("'", gsub("'", "''", as.character(x)), "'")
}

or_sql <- function(parts) {
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0) stop("OR条件が空です。", call. = FALSE)
  paste(sprintf("(%s)", parts), collapse = " OR ")
}

# 人口値のSQL表現。
# 秘匿値を除外する設定なら、published / published / published / numeric の値だけを population として使います。
# ここに定義しておくことで、35工程本体に population_status 条件を残しません。
population_expr_sql <- function(settings, population_col = "population", status_col = "population_status") {
  if (isTRUE(settings$exclude_suppressed_values)) {
    return(sprintf("CASE WHEN %s IN ('published', 'numeric') THEN %s ELSE NULL END", status_col, population_col))
  }

  if (!identical(settings$suppressed_value_strategy, "exclude")) {
    stop("exclude_suppressed_values=FALSE の運用は未定義です。suppressed_value_strategy を確認してください。", call. = FALSE)
  }

  sprintf("CASE WHEN %s IN ('published', 'numeric') THEN %s ELSE NULL END", status_col, population_col)
}

# 年齢集合IDをSQL条件に変換します。
# 例: child -> age BETWEEN 0 AND 14
# 例: elderly -> age >= 65
age_set_condition_sql <- function(age_set_id, age_sets, age_expr = "age") {
  if (!age_set_id %in% names(age_sets)) stop("未定義のage_setです: ", age_set_id, call. = FALSE)
  s <- age_sets[[age_set_id]]
  if (is.null(s$age_min) || is.null(s$age_max)) stop("age_setのage_min/age_maxが不足しています: ", age_set_id, call. = FALSE)

  if (is.infinite(s$age_max)) {
    sprintf("%s >= %s", age_expr, sql_number(s$age_min))
  } else {
    sprintf("%s BETWEEN %s AND %s", age_expr, sql_number(s$age_min), sql_number(s$age_max))
  }
}

age_set_refs_condition_sql <- function(age_set_ids, age_sets, age_expr = "age") {
  if (length(age_set_ids) == 0) stop("age_set_ids が空です。", call. = FALSE)
  or_sql(vapply(age_set_ids, age_set_condition_sql, character(1), age_sets = age_sets, age_expr = age_expr))
}

# 指定した年齢集合に該当する人口を合計するSQL。
# 従属人口比率の numerator などは、ここを通ってSUMされます。
sum_population_sql <- function(age_set_ids, age_sets, population_expr = "pop", age_expr = "age") {
  condition_sql <- age_set_refs_condition_sql(age_set_ids, age_sets, age_expr = age_expr)
  sprintf("SUM(CASE WHEN %s THEN %s ELSE 0 END)", condition_sql, population_expr)
}

# ratio の計算本体。
# ここで SUM(numerator) / SUM(denominator) * ratio_output_multiplier を定義しています。
# 35工程本体にこの式を置かないため、この関数がratio指標の正本です。
ratio_sql <- function(indicator, settings, age_sets, population_expr = "pop", age_expr = "age") {
  numerator_sql <- sum_population_sql(indicator$numerator, age_sets, population_expr, age_expr)
  denominator_sql <- sum_population_sql(indicator$denominator, age_sets, population_expr, age_expr)
  multiplier <- settings$ratio_output_multiplier
  if (is.null(multiplier)) multiplier <- 1
  if (length(multiplier) != 1 || is.na(multiplier) || is.infinite(multiplier)) stop("ratio_output_multiplier が不正です。", call. = FALSE)

  sprintf(
    "CASE WHEN (%s) > 0 THEN (%s) * (%s)::DOUBLE / (%s)::DOUBLE ELSE NULL END",
    denominator_sql,
    sql_number(multiplier),
    numerator_sql,
    denominator_sql
  )
}

# 平均年齢で使う年齢代表値。
# 通常年齢は age + age_midpoint_offset。
# 104歳以上などの開放階級は open_end_age_assumption を代表値としてそのまま使います。
age_for_average_expr_sql <- function(settings, age_expr = "age", open_end_flag_expr = "age_is_open_end") {
  offset <- settings$age_midpoint_offset
  open_end_age <- settings$open_end_age_assumption

  sprintf(
    "CASE WHEN %s = 'TRUE' THEN %s ELSE (%s + %s) END",
    open_end_flag_expr,
    sql_number(open_end_age),
    age_expr,
    sql_number(offset)
  )
}

# 平均年齢の計算本体。
# 総務省統計局系の方法として、満年齢の単歳人口を age + 0.5 の代表値で加重平均します。
# 式: SUM(age代表値 * population) / SUM(population)
# 35工程本体にこの式を置かないため、この関数が平均年齢指標の正本です。
average_age_statistics_bureau_sql <- function(indicator, settings, age_sets, population_expr = "pop", age_expr = "age", open_end_flag_expr = "age_is_open_end") {
  target_condition_sql <- age_set_refs_condition_sql(indicator$population, age_sets, age_expr = age_expr)
  age_for_average_sql <- age_for_average_expr_sql(settings, age_expr = age_expr, open_end_flag_expr = open_end_flag_expr)

  numerator_sql <- sprintf(
    "SUM(CASE WHEN %s THEN (%s) * (%s) ELSE 0 END)",
    target_condition_sql,
    age_for_average_sql,
    population_expr
  )

  denominator_sql <- sprintf(
    "SUM(CASE WHEN %s THEN %s ELSE 0 END)",
    target_condition_sql,
    population_expr
  )

  sprintf(
    "CASE WHEN (%s) > 0 THEN (%s)::DOUBLE / (%s)::DOUBLE ELSE NULL END",
    denominator_sql,
    numerator_sql,
    denominator_sql
  )
}

# age_setsから、mart_population_indicators_observedに出す人口列SQLを生成します。
age_set_population_select_sql <- function(age_sets, population_expr = "pop", age_expr = "age") {
  out <- character(0)
  for (age_set_id in names(age_sets)) {
    s <- age_sets[[age_set_id]]
    col <- s$output_column
    if (is.null(col) || !nzchar(col)) next
    out <- c(out, sprintf("    %s AS %s", sum_population_sql(age_set_id, age_sets, population_expr, age_expr), col))
  }
  out
}

# 個別指標をSQL式に変換します。
# methodの対応先もこのファイル内に置くため、35工程本体は計算方法を知りません。
indicator_value_sql <- function(indicator, settings, age_sets, population_expr = "pop", age_expr = "age", open_end_flag_expr = "age_is_open_end") {
  method <- indicator$method
  if (identical(method, "ratio")) {
    return(ratio_sql(indicator, settings, age_sets, population_expr = population_expr, age_expr = age_expr))
  }
  if (identical(method, "average_age_statistics_bureau_japan")) {
    return(average_age_statistics_bureau_sql(indicator, settings, age_sets, population_expr = population_expr, age_expr = age_expr, open_end_flag_expr = open_end_flag_expr))
  }
  stop("未対応のindicator methodです: ", method, call. = FALSE)
}

indicator_select_sql <- function(indicators, settings, age_sets, population_expr = "pop", age_expr = "age", open_end_flag_expr = "age_is_open_end") {
  out <- character(0)
  for (indicator_id in names(indicators)) {
    ind <- indicators[[indicator_id]]
    if (!isTRUE(ind$enabled)) next
    out <- c(out, sprintf("  %s AS %s", indicator_value_sql(ind, settings, age_sets, population_expr, age_expr, open_end_flag_expr), indicator_id))
  }
  out
}

# ============================================================
# 6. 派生テーブルSQL生成関数
# ============================================================

build_population_total_sql <- function(settings) {
  pop_expr <- population_expr_sql(settings)
  sprintf("
CREATE TABLE mart_population_total_observed AS
WITH base AS (
  SELECT
    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
    %s AS pop,
    population_status
  FROM mart_population_age1_observed
)
SELECT
  dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
  SUM(pop) AS total_population,
  SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count,
  COUNT(*) AS age_row_count,
  'observed' AS district_treatment_stage
FROM base
GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex
", pop_expr)
}

build_population_age3_sql <- function(settings, age3_groups) {
  pop_expr <- population_expr_sql(settings)
  group_cases <- vapply(age3_groups, function(g) {
    cond <- if (is.infinite(g$age_max)) sprintf("age >= %s", sql_number(g$age_min)) else sprintf("age BETWEEN %s AND %s", sql_number(g$age_min), sql_number(g$age_max))
    sprintf("    WHEN %s THEN %s", cond, sql_string(g$id))
  }, character(1))
  label_cases <- vapply(age3_groups, function(g) {
    cond <- if (is.infinite(g$age_max)) sprintf("age >= %s", sql_number(g$age_min)) else sprintf("age BETWEEN %s AND %s", sql_number(g$age_min), sql_number(g$age_max))
    sprintf("    WHEN %s THEN %s", cond, sql_string(g$label_ja))
  }, character(1))

  sprintf("
CREATE TABLE mart_population_age3_observed AS
WITH classified AS (
  SELECT
    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
    CASE
%s
      ELSE 'unknown'
    END AS age3_group,
    CASE
%s
      ELSE '不明'
    END AS age3_label,
    %s AS pop,
    population_status
  FROM mart_population_age1_observed
)
SELECT
  dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
  age3_group,
  age3_label,
  SUM(pop) AS population,
  SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count,
  'observed' AS district_treatment_stage
FROM classified
GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex, age3_group, age3_label
", paste(group_cases, collapse = "\n"), paste(label_cases, collapse = "\n"), pop_expr)
}

build_population_age5_sql <- function(settings, age5_bins) {
  pop_expr <- population_expr_sql(settings)
  sprintf("
CREATE TABLE mart_population_age5_observed AS
WITH classified AS (
  SELECT
    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
    CASE WHEN age >= %s THEN %s ELSE CAST(FLOOR(age / %s) * %s AS INTEGER) END AS age5_min,
    CASE WHEN age >= %s THEN %s ELSE CAST(FLOOR(age / %s) * %s + (%s - 1) AS INTEGER) END AS age5_max,
    CASE WHEN age >= %s THEN %s ELSE CAST(CAST(FLOOR(age / %s) * %s AS INTEGER) AS VARCHAR) || '〜' || CAST(CAST(FLOOR(age / %s) * %s + (%s - 1) AS INTEGER) AS VARCHAR) || '歳' END AS age5_label,
    %s AS pop,
    population_status
  FROM mart_population_age1_observed
)
SELECT
  dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
  age5_min,
  age5_max,
  age5_label,
  SUM(pop) AS population,
  SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count,
  'observed' AS district_treatment_stage
FROM classified
GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex, age5_min, age5_max, age5_label
",
    sql_number(age5_bins$open_end_min_age), sql_number(age5_bins$open_end_min_age), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width),
    sql_number(age5_bins$open_end_min_age), sql_number(age5_bins$open_end_max_age), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width),
    sql_number(age5_bins$open_end_min_age), sql_string(age5_bins$open_end_label_ja), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width),
    pop_expr)
}

build_population_indicators_sql <- function(settings, age_sets, indicators, definition_sha256 = NA_character_) {
  pop_expr <- population_expr_sql(settings)
  age_value_expr <- age_for_average_expr_sql(settings)
  age_set_cols <- age_set_population_select_sql(age_sets, population_expr = "pop", age_expr = "age")
  ind_cols <- indicator_select_sql(indicators, settings, age_sets, population_expr = "pop", age_expr = "age", open_end_flag_expr = "age_is_open_end")
  all_value_cols <- c(
    age_set_cols,
    "    SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count",
    "    SUM(pop * age_for_average) AS age_weighted_population_sum",
    ind_cols
  )

  sprintf("
CREATE TABLE mart_population_indicators_observed AS
WITH base AS (
  SELECT
    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
    age,
    %s AS pop,
    population_status,
    age_is_open_end,
    %s AS age_for_average
  FROM mart_population_age1_observed
  WHERE sex = %s
), agg AS (
  SELECT
    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
%s
  FROM base
  GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex
), final AS (
  SELECT
    *,
    %s AS average_age_method,
    %s AS open_end_age_assumption,
    %s AS indicator_definition_sha256,
    'observed' AS district_treatment_stage
  FROM agg
)
SELECT * FROM final
",
    pop_expr,
    age_value_expr,
    sql_string(settings$indicator_sex),
    paste(all_value_cols, collapse = ",\n"),
    sql_string(settings$average_age_method),
    sql_number(settings$open_end_age_assumption),
    sql_string(definition_sha256))
}

build_all_observed_mart_sql <- function(settings, age_sets, age3_groups, age5_bins, indicators, definition_sha256 = NA_character_) {
  list(
    mart_population_total_observed = build_population_total_sql(settings),
    mart_population_age3_observed = build_population_age3_sql(settings, age3_groups),
    mart_population_age5_observed = build_population_age5_sql(settings, age5_bins),
    mart_population_indicators_observed = build_population_indicators_sql(settings, age_sets, indicators, definition_sha256 = definition_sha256)
  )
}

# ============================================================
# 7. 検証・監査サマリ
# ============================================================
validate_indicator_definitions <- function(settings, age_sets, age3_groups, age5_bins, indicators) {
  required_settings <- c("indicator_sex", "exclude_suppressed_values", "suppressed_value_strategy", "ratio_output_multiplier", "average_age_method", "age_midpoint_offset", "open_end_age_assumption")
  missing_settings <- setdiff(required_settings, names(settings))
  if (length(missing_settings) > 0) stop("indicator_settings に不足があります: ", paste(missing_settings, collapse = ", "), call. = FALSE)

  for (age_set_id in names(age_sets)) {
    s <- age_sets[[age_set_id]]
    for (nm in c("label_ja", "age_min", "age_max", "output_column")) {
      if (is.null(s[[nm]])) stop("age_sets$", age_set_id, " に ", nm, " がありません。", call. = FALSE)
    }
  }

  if (length(age3_groups) == 0) stop("age3_groups が空です。", call. = FALSE)
  for (i in seq_along(age3_groups)) {
    g <- age3_groups[[i]]
    for (nm in c("id", "label_ja", "age_min", "age_max")) {
      if (is.null(g[[nm]])) stop("age3_groups[[", i, "]] に ", nm, " がありません。", call. = FALSE)
    }
  }

  for (nm in c("bin_width", "start_age", "open_end_min_age", "open_end_max_age", "open_end_label_ja")) {
    if (is.null(age5_bins[[nm]])) stop("age5_bins に ", nm, " がありません。", call. = FALSE)
  }

  supported_methods <- c("ratio", "average_age_statistics_bureau_japan")
  for (indicator_id in names(indicators)) {
    ind <- indicators[[indicator_id]]
    if (!isTRUE(ind$enabled)) next
    if (is.null(ind$method) || !ind$method %in% supported_methods) stop("未対応のmethodです: ", indicator_id, " / ", ind$method, call. = FALSE)
    if (identical(ind$method, "ratio")) {
      if (length(setdiff(ind$numerator, names(age_sets))) > 0) stop("numeratorに未定義age_setがあります: ", indicator_id, call. = FALSE)
      if (length(setdiff(ind$denominator, names(age_sets))) > 0) stop("denominatorに未定義age_setがあります: ", indicator_id, call. = FALSE)
    }
    if (identical(ind$method, "average_age_statistics_bureau_japan")) {
      if (length(setdiff(ind$population, names(age_sets))) > 0) stop("populationに未定義age_setがあります: ", indicator_id, call. = FALSE)
    }
  }

  TRUE
}

get_indicator_definition_summary <- function(settings, age_sets, indicators, definition_path = NA_character_, definition_sha256 = NA_character_) {
  rows <- list()
  n <- 0L
  for (indicator_id in names(indicators)) {
    ind <- indicators[[indicator_id]]
    n <- n + 1L
    rows[[n]] <- data.frame(
      indicator_id = indicator_id,
      enabled = as.character(isTRUE(ind$enabled)),
      label_ja = as.character(ind$label_ja %||% ""),
      method = as.character(ind$method %||% ""),
      numerator = paste(ind$numerator %||% character(0), collapse = "+"),
      denominator = paste(ind$denominator %||% character(0), collapse = "+"),
      population = paste(ind$population %||% character(0), collapse = "+"),
      output_unit = as.character(ind$output_unit %||% ""),
      description_ja = as.character(ind$description_ja %||% ""),
      definition_path = as.character(definition_path),
      definition_sha256 = as.character(definition_sha256),
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0) return(data.frame())
  do.call(rbind, rows)
}

get_age_set_summary <- function(age_sets) {
  rows <- list()
  n <- 0L
  for (age_set_id in names(age_sets)) {
    s <- age_sets[[age_set_id]]
    n <- n + 1L
    rows[[n]] <- data.frame(
      age_set_id = age_set_id,
      label_ja = as.character(s$label_ja),
      age_min = as.character(s$age_min),
      age_max = if (is.infinite(s$age_max)) "Inf" else as.character(s$age_max),
      output_column = as.character(s$output_column),
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0) return(data.frame())
  do.call(rbind, rows)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
