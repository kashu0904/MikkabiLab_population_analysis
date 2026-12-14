# -*- coding: UTF-8 -*-
# 35_観測人口DBから年齢別人口と人口指標を集計.R
# v1.1-indicator-definitions-r
#
# 目的:
#   34工程final DuckDBを入力し、元データ上の地区所属 observed ベースの派生テーブルをDuckDB内に作る。
#
# 重要方針:
#   - population_long は正本として維持し、派生値は mart_* テーブルに分離する。
#   - 高齢化率・平均年齢等の計算方法は metadata/indicator_definitions.R に集約する。
#   - 地区所属の再配置・除外・統合は行わない。40代の書き出し時に処理する。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_34_RUN_DIR <- .population$input("34")

STOP_IF_FINAL_DUCKDB_MISSING <- TRUE
STOP_IF_POPULATION_LONG_MISSING <- TRUE
STOP_IF_INDICATOR_DEFINITIONS_MISSING <- FALSE

# 既存の metadata/indicator_definitions.R に旧式の population_status == 'numeric' 条件が残っている場合、
# 35工程側で安全に互換パッチを当てる。
# 理由:
#   31工程の通常数値人口は population_status == 'published' として保存される。
#   旧式の 'numeric' 条件だけでは単歳人口がすべて NULL 扱いになり、
#   5歳階級・3区分・指標人口が空になる。
PATCH_EXISTING_INDICATOR_DEFINITIONS_POPULATION_STATUS <- TRUE

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
}
ensure_package("DBI"); ensure_package("duckdb"); ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_34_root <- function(root) dir.exists(file.path(root, "data", "processed", "34_build_final_population_duckdb"))
find_34_root_under <- function(root) {
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, recursive = TRUE, full.names = TRUE)
  dirs <- normalizePath(dirs, winslash = "/", mustWork = FALSE)
  dirs[grepl("data/processed/34_build_final_population_duckdb$", dirs)]
}
project_root_from_34_root <- function(step_root) {
  # step_root は .../data/processed/34_build_final_population_duckdb を想定する。
  # 3階層戻すと、data/ を直下に持つプロジェクトルートになる。
  dirname(dirname(dirname(step_root)))
}
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
sha256_file <- function(path) digest::digest(file = path, algo = "sha256", serialize = FALSE)
script_sha256 <- function(path) if (is.na(path) || !file.exists(path)) NA_character_ else sha256_file(path)
write_json_pretty <- function(x, path) { mkdir_p(dirname(path)); jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null") }
write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path)); path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8"); ok <- FALSE
  tryCatch({ utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = ""); ok <- TRUE }, finally = try(close(con), silent = TRUE))
  if (!ok) stop("CSV一時ファイル作成に失敗しました。", call. = FALSE)
  size <- file.info(tmp)$size; bytes <- if (!is.na(size) && size > 0) readBin(tmp, "raw", n = size) else raw(0)
  out <- file(path, "wb")
  tryCatch({ writeBin(as.raw(c(0xEF,0xBB,0xBF)), out); if (length(bytes) > 0) writeBin(bytes, out) }, finally = { try(close(out), silent = TRUE); try(unlink(tmp), silent = TRUE) })
}
write_text_utf8 <- function(lines, path) { mkdir_p(dirname(path)); con <- file(path, "w", encoding = "UTF-8"); tryCatch(writeLines(lines, con, useBytes = TRUE), finally = try(close(con), silent = TRUE)) }
latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}
table_exists <- function(con, table_name) nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0
db_count <- function(con, table_name) if (!table_exists(con, table_name)) NA_integer_ else as.integer(DBI::dbGetQuery(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', table_name))$n[1])

write_default_indicator_definitions <- function(path) {
  # indicator_definitions.R は35工程の計算定義モジュールである。
  # 既存ファイルがある場合は、この関数を呼ばない。
  # 35工程側で自動上書きしないことを前提に、存在しない場合だけ初期ファイルを作成する。
  lines <- c(
    "# -*- coding: UTF-8 -*-",
    "# ============================================================",
    "# indicator_definitions.R",
    "#",
    "# 35工程で作成する人口指標・年齢階級派生テーブルの",
    "# 「計算定義モジュール」です。",
    "#",
    "# このファイルは単なる定義書ではありません。",
    "# 35_観測人口DBから年齢別人口と人口指標を集計.R 本体に計算式を残さないため、",
    "# 次の要素をすべてこのファイルに集約します。",
    "#",
    "#   1. 指標計算に共通する設定",
    "#   2. 年齢集合の定義",
    "#   3. 年齢3区分・5歳階級の作成方法",
    "#   4. 個別指標の定義",
    "#   5. ratio・平均年齢などの計算方法そのもの",
    "#   6. DuckDB SQLを生成する関数",
    "#",
    "# 重要:",
    "#   35工程本体は、このファイルを source() し、",
    "#   build_all_observed_mart_sql() が返すSQLをDuckDBで実行するだけです。",
    "#   35工程本体に、0〜14歳、15〜64歳、65歳以上、75歳以上、",
    "#   SUM(numerator) / SUM(denominator)、age + 0.5 などの",
    "#   指標計算ロジックを置かないでください。",
    "#",
    "# 禁止:",
    "#   - DB接続",
    "#   - CSV/RDSの読込",
    "#   - ファイル出力",
    "#   - setwd()",
    "#   - 35工程の実行制御",
    "#",
    "# このファイルを書き換えると、次回35工程で生成されるSQLが変わり、",
    "# 派生テーブルの計算結果に反映されます。",
    "# 既存ファイルは工程側で自動上書きしません。",
    "# ============================================================",
    "",
    "# ============================================================",
    "# 1. 共通設定",
    "# ============================================================",
    "indicator_settings <- list(",
    "  # 指標計算に使う性別。",
    "  # 通常は男女計 total を使います。",
    "  # male / female に変更すれば、男女別指標の作成にも使えます。",
    "  indicator_sex = \"total\",",
    "",
    "  # 秘匿値 x の扱い。",
    "  # TRUE の場合、population_status が published / numeric の人口だけを計算に使います。",
    "  # x は0ではないため、勝手に0扱いしません。",
    "  exclude_suppressed_values = TRUE,",
    "  suppressed_value_strategy = \"exclude\",",
    "",
    "  # 平均年齢の計算方法。",
    "  # 総務省統計局系の考え方に合わせ、満年齢の単歳人口に対して",
    "  # 通常年齢は age + 0.5 を代表値として使います。",
    "  average_age_method = \"statistics_bureau_japan\",",
    "  age_midpoint_offset = 0.5,",
    "",
    "  # 104歳以上などの開放階級を平均年齢計算で何歳として扱うか。",
    "  # この値は「開放階級の代表値」としてそのまま使います。",
    "  # 例: 104 にすれば104歳、104.5にすれば104.5歳として扱います。",
    "  open_end_age_assumption = 104.5",
    ")",
    "",
    "# ============================================================",
    "# 2. 年齢集合の定義",
    "# ============================================================",
    "# age_sets は、比率指標や人口列作成で使う年齢範囲の正本です。",
    "# 35工程本体には age BETWEEN 0 AND 14 等を書きません。",
    "#",
    "# age_max = Inf は「その年齢以上」を意味します。",
    "# output_column は mart_population_indicators_observed に出す人口列名です。",
    "# ============================================================",
    "age_sets <- list(",
    "  total = list(",
    "    label_ja = \"総人口\",",
    "    age_min = 0,",
    "    age_max = Inf,",
    "    output_column = \"total_population\"",
    "  ),",
    "",
    "  child = list(",
    "    label_ja = \"年少人口\",",
    "    age_min = 0,",
    "    age_max = 14,",
    "    output_column = \"age_0_14_population\"",
    "  ),",
    "",
    "  working_age = list(",
    "    label_ja = \"生産年齢人口\",",
    "    age_min = 15,",
    "    age_max = 64,",
    "    output_column = \"age_15_64_population\"",
    "  ),",
    "",
    "  elderly = list(",
    "    label_ja = \"老年人口\",",
    "    age_min = 65,",
    "    age_max = Inf,",
    "    output_column = \"age_65_plus_population\"",
    "  ),",
    "",
    "  late_stage_elderly = list(",
    "    label_ja = \"後期高齢者人口\",",
    "    age_min = 75,",
    "    age_max = Inf,",
    "    output_column = \"age_75_plus_population\"",
    "  )",
    ")",
    "",
    "# ============================================================",
    "# 3. 年齢3区分・5歳階級の定義",
    "# ============================================================",
    "# age3_groups は mart_population_age3_observed の分類定義です。",
    "# age5_bins は mart_population_age5_observed の階級作成ルールです。",
    "# ============================================================",
    "age3_groups <- list(",
    "  list(id = \"age_0_14\", label_ja = \"0〜14歳\", age_min = 0, age_max = 14),",
    "  list(id = \"age_15_64\", label_ja = \"15〜64歳\", age_min = 15, age_max = 64),",
    "  list(id = \"age_65_plus\", label_ja = \"65歳以上\", age_min = 65, age_max = Inf)",
    ")",
    "",
    "age5_bins <- list(",
    "  bin_width = 5,",
    "  start_age = 0,",
    "  open_end_min_age = 100,",
    "  open_end_max_age = 104,",
    "  open_end_label_ja = \"100歳以上\"",
    ")",
    "",
    "# ============================================================",
    "# 4. 個別指標の定義",
    "# ============================================================",
    "# indicators は「何を計算するか」の定義です。",
    "# method が計算方法を指し、ratio なら ratio_sql()、",
    "# average_age_statistics_bureau_japan なら average_age_statistics_bureau_sql()",
    "# によってSQL化されます。",
    "#",
    "# output_unit = \"ratio\" は 0.35 のような小数比率です。",
    "# 35%として100倍した値ではありません。",
    "# ============================================================",
    "indicators <- list(",
    "  aging_rate = list(",
    "    enabled = TRUE,",
    "    label_ja = \"高齢化率\",",
    "    method = \"ratio\",",
    "    numerator = c(\"elderly\"),",
    "    denominator = c(\"total\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"65歳以上人口 / 総人口\"",
    "  ),",
    "",
    "  late_stage_elderly_rate = list(",
    "    enabled = TRUE,",
    "    label_ja = \"後期高齢化率\",",
    "    method = \"ratio\",",
    "    numerator = c(\"late_stage_elderly\"),",
    "    denominator = c(\"total\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"75歳以上人口 / 総人口\"",
    "  ),",
    "",
    "  child_rate = list(",
    "    enabled = TRUE,",
    "    label_ja = \"年少人口割合\",",
    "    method = \"ratio\",",
    "    numerator = c(\"child\"),",
    "    denominator = c(\"total\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"0〜14歳人口 / 総人口\"",
    "  ),",
    "",
    "  working_age_rate = list(",
    "    enabled = TRUE,",
    "    label_ja = \"生産年齢人口割合\",",
    "    method = \"ratio\",",
    "    numerator = c(\"working_age\"),",
    "    denominator = c(\"total\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"15〜64歳人口 / 総人口\"",
    "  ),",
    "",
    "  dependency_ratio = list(",
    "    enabled = TRUE,",
    "    label_ja = \"従属人口比率\",",
    "    method = \"ratio\",",
    "    numerator = c(\"child\", \"elderly\"),",
    "    denominator = c(\"working_age\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"年少人口 + 老年人口 / 生産年齢人口\"",
    "  ),",
    "",
    "  child_dependency_ratio = list(",
    "    enabled = TRUE,",
    "    label_ja = \"年少従属人口比率\",",
    "    method = \"ratio\",",
    "    numerator = c(\"child\"),",
    "    denominator = c(\"working_age\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"年少人口 / 生産年齢人口\"",
    "  ),",
    "",
    "  old_age_dependency_ratio = list(",
    "    enabled = TRUE,",
    "    label_ja = \"老年従属人口比率\",",
    "    method = \"ratio\",",
    "    numerator = c(\"elderly\"),",
    "    denominator = c(\"working_age\"),",
    "    output_unit = \"ratio\",",
    "    description_ja = \"老年人口 / 生産年齢人口\"",
    "  ),",
    "",
    "  average_age = list(",
    "    enabled = TRUE,",
    "    label_ja = \"平均年齢\",",
    "    method = \"average_age_statistics_bureau_japan\",",
    "    population = c(\"total\"),",
    "    output_unit = \"years\",",
    "    description_ja = \"SUM((年齢代表値) * 人口) / SUM(人口)。通常年齢は age + 0.5、開放階級は open_end_age_assumption を代表値とする。\"",
    "  )",
    ")",
    "",
    "# ============================================================",
    "# 5. SQL生成補助関数",
    "# ============================================================",
    "# ここから下が「計算方法の本体」です。",
    "# 35工程本体ではなく、このファイルでSQL生成ロジックを管理します。",
    "# ============================================================",
    "",
    "sql_number <- function(x) {",
    "  if (length(x) != 1 || is.na(x)) stop(\"SQL数値にできない値です。\", call. = FALSE)",
    "  if (is.infinite(x)) stop(\"InfはSQL数値として直接出力できません。\", call. = FALSE)",
    "  as.character(x)",
    "}",
    "",
    "sql_string <- function(x) {",
    "  paste0(\"'\", gsub(\"'\", \"''\", as.character(x)), \"'\")",
    "}",
    "",
    "or_sql <- function(parts) {",
    "  parts <- parts[nzchar(parts)]",
    "  if (length(parts) == 0) stop(\"OR条件が空です。\", call. = FALSE)",
    "  paste(sprintf(\"(%s)\", parts), collapse = \" OR \")",
    "}",
    "",
    "# 人口値のSQL表現。",
    "# 秘匿値を除外する設定なら、published / numeric の値だけを population として使います。",
    "# ここに定義しておくことで、35工程本体に population_status 条件を残しません。",
    "population_expr_sql <- function(settings, population_col = \"population\", status_col = \"population_status\") {",
    "  if (isTRUE(settings$exclude_suppressed_values)) {",
    "    return(sprintf(\"CASE WHEN %s IN ('published', 'numeric') THEN %s ELSE NULL END\", status_col, population_col))",
    "  }",
    "",
    "  if (!identical(settings$suppressed_value_strategy, \"exclude\")) {",
    "    stop(\"exclude_suppressed_values=FALSE の運用は未定義です。suppressed_value_strategy を確認してください。\", call. = FALSE)",
    "  }",
    "",
    "  sprintf(\"CASE WHEN %s IN ('published', 'numeric') THEN %s ELSE NULL END\", status_col, population_col)",
    "}",
    "",
    "# 年齢集合IDをSQL条件に変換します。",
    "# 例: child -> age BETWEEN 0 AND 14",
    "# 例: elderly -> age >= 65",
    "age_set_condition_sql <- function(age_set_id, age_sets, age_expr = \"age\") {",
    "  if (!age_set_id %in% names(age_sets)) stop(\"未定義のage_setです: \", age_set_id, call. = FALSE)",
    "  s <- age_sets[[age_set_id]]",
    "  if (is.null(s$age_min) || is.null(s$age_max)) stop(\"age_setのage_min/age_maxが不足しています: \", age_set_id, call. = FALSE)",
    "",
    "  if (is.infinite(s$age_max)) {",
    "    sprintf(\"%s >= %s\", age_expr, sql_number(s$age_min))",
    "  } else {",
    "    sprintf(\"%s BETWEEN %s AND %s\", age_expr, sql_number(s$age_min), sql_number(s$age_max))",
    "  }",
    "}",
    "",
    "age_set_refs_condition_sql <- function(age_set_ids, age_sets, age_expr = \"age\") {",
    "  if (length(age_set_ids) == 0) stop(\"age_set_ids が空です。\", call. = FALSE)",
    "  or_sql(vapply(age_set_ids, age_set_condition_sql, character(1), age_sets = age_sets, age_expr = age_expr))",
    "}",
    "",
    "# 指定した年齢集合に該当する人口を合計するSQL。",
    "# 従属人口比率の numerator などは、ここを通ってSUMされます。",
    "sum_population_sql <- function(age_set_ids, age_sets, population_expr = \"pop\", age_expr = \"age\") {",
    "  condition_sql <- age_set_refs_condition_sql(age_set_ids, age_sets, age_expr = age_expr)",
    "  sprintf(\"SUM(CASE WHEN %s THEN %s ELSE 0 END)\", condition_sql, population_expr)",
    "}",
    "",
    "# ratio の計算本体。",
    "# ここで SUM(numerator) / SUM(denominator) を定義しています。",
    "# 35工程本体にこの式を置かないため、この関数がratio指標の正本です。",
    "ratio_sql <- function(indicator, age_sets, population_expr = \"pop\", age_expr = \"age\") {",
    "  numerator_sql <- sum_population_sql(indicator$numerator, age_sets, population_expr, age_expr)",
    "  denominator_sql <- sum_population_sql(indicator$denominator, age_sets, population_expr, age_expr)",
    "",
    "  sprintf(",
    "    \"CASE WHEN (%s) > 0 THEN (%s)::DOUBLE / (%s)::DOUBLE ELSE NULL END\",",
    "    denominator_sql,",
    "    numerator_sql,",
    "    denominator_sql",
    "  )",
    "}",
    "",
    "# 平均年齢で使う年齢代表値。",
    "# 通常年齢は age + age_midpoint_offset。",
    "# 104歳以上などの開放階級は open_end_age_assumption を代表値としてそのまま使います。",
    "age_for_average_expr_sql <- function(settings, age_expr = \"age\", open_end_flag_expr = \"age_is_open_end\") {",
    "  offset <- settings$age_midpoint_offset",
    "  open_end_age <- settings$open_end_age_assumption",
    "",
    "  sprintf(",
    "    \"CASE WHEN %s = 'TRUE' THEN %s ELSE (%s + %s) END\",",
    "    open_end_flag_expr,",
    "    sql_number(open_end_age),",
    "    age_expr,",
    "    sql_number(offset)",
    "  )",
    "}",
    "",
    "# 平均年齢の計算本体。",
    "# 総務省統計局系の方法として、満年齢の単歳人口を age + 0.5 の代表値で加重平均します。",
    "# 式: SUM(age代表値 * population) / SUM(population)",
    "# 35工程本体にこの式を置かないため、この関数が平均年齢指標の正本です。",
    "average_age_statistics_bureau_sql <- function(indicator, settings, age_sets, population_expr = \"pop\", age_expr = \"age\", open_end_flag_expr = \"age_is_open_end\") {",
    "  target_condition_sql <- age_set_refs_condition_sql(indicator$population, age_sets, age_expr = age_expr)",
    "  age_for_average_sql <- age_for_average_expr_sql(settings, age_expr = age_expr, open_end_flag_expr = open_end_flag_expr)",
    "",
    "  numerator_sql <- sprintf(",
    "    \"SUM(CASE WHEN %s THEN (%s) * (%s) ELSE 0 END)\",",
    "    target_condition_sql,",
    "    age_for_average_sql,",
    "    population_expr",
    "  )",
    "",
    "  denominator_sql <- sprintf(",
    "    \"SUM(CASE WHEN %s THEN %s ELSE 0 END)\",",
    "    target_condition_sql,",
    "    population_expr",
    "  )",
    "",
    "  sprintf(",
    "    \"CASE WHEN (%s) > 0 THEN (%s)::DOUBLE / (%s)::DOUBLE ELSE NULL END\",",
    "    denominator_sql,",
    "    numerator_sql,",
    "    denominator_sql",
    "  )",
    "}",
    "",
    "# age_setsから、mart_population_indicators_observedに出す人口列SQLを生成します。",
    "age_set_population_select_sql <- function(age_sets, population_expr = \"pop\", age_expr = \"age\") {",
    "  out <- character(0)",
    "  for (age_set_id in names(age_sets)) {",
    "    s <- age_sets[[age_set_id]]",
    "    col <- s$output_column",
    "    if (is.null(col) || !nzchar(col)) next",
    "    out <- c(out, sprintf(\"    %s AS %s\", sum_population_sql(age_set_id, age_sets, population_expr, age_expr), col))",
    "  }",
    "  out",
    "}",
    "",
    "# 個別指標をSQL式に変換します。",
    "# methodの対応先もこのファイル内に置くため、35工程本体は計算方法を知りません。",
    "indicator_value_sql <- function(indicator, settings, age_sets, population_expr = \"pop\", age_expr = \"age\", open_end_flag_expr = \"age_is_open_end\") {",
    "  method <- indicator$method",
    "  if (identical(method, \"ratio\")) {",
    "    return(ratio_sql(indicator, age_sets, population_expr = population_expr, age_expr = age_expr))",
    "  }",
    "  if (identical(method, \"average_age_statistics_bureau_japan\")) {",
    "    return(average_age_statistics_bureau_sql(indicator, settings, age_sets, population_expr = population_expr, age_expr = age_expr, open_end_flag_expr = open_end_flag_expr))",
    "  }",
    "  stop(\"未対応のindicator methodです: \", method, call. = FALSE)",
    "}",
    "",
    "indicator_select_sql <- function(indicators, settings, age_sets, population_expr = \"pop\", age_expr = \"age\", open_end_flag_expr = \"age_is_open_end\") {",
    "  out <- character(0)",
    "  for (indicator_id in names(indicators)) {",
    "    ind <- indicators[[indicator_id]]",
    "    if (!isTRUE(ind$enabled)) next",
    "    out <- c(out, sprintf(\"  %s AS %s\", indicator_value_sql(ind, settings, age_sets, population_expr, age_expr, open_end_flag_expr), indicator_id))",
    "  }",
    "  out",
    "}",
    "",
    "# ============================================================",
    "# 6. 派生テーブルSQL生成関数",
    "# ============================================================",
    "",
    "build_population_total_sql <- function(settings) {",
    "  pop_expr <- population_expr_sql(settings)",
    "  sprintf(\"",
    "CREATE TABLE mart_population_total_observed AS",
    "WITH base AS (",
    "  SELECT",
    "    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "    %s AS pop,",
    "    population_status",
    "  FROM mart_population_age1_observed",
    ")",
    "SELECT",
    "  dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "  SUM(pop) AS total_population,",
    "  SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count,",
    "  COUNT(*) AS age_row_count,",
    "  'observed' AS district_treatment_stage",
    "FROM base",
    "GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex",
    "\", pop_expr)",
    "}",
    "",
    "build_population_age3_sql <- function(settings, age3_groups) {",
    "  pop_expr <- population_expr_sql(settings)",
    "  group_cases <- vapply(age3_groups, function(g) {",
    "    cond <- if (is.infinite(g$age_max)) sprintf(\"age >= %s\", sql_number(g$age_min)) else sprintf(\"age BETWEEN %s AND %s\", sql_number(g$age_min), sql_number(g$age_max))",
    "    sprintf(\"    WHEN %s THEN %s\", cond, sql_string(g$id))",
    "  }, character(1))",
    "  label_cases <- vapply(age3_groups, function(g) {",
    "    cond <- if (is.infinite(g$age_max)) sprintf(\"age >= %s\", sql_number(g$age_min)) else sprintf(\"age BETWEEN %s AND %s\", sql_number(g$age_min), sql_number(g$age_max))",
    "    sprintf(\"    WHEN %s THEN %s\", cond, sql_string(g$label_ja))",
    "  }, character(1))",
    "",
    "  sprintf(\"",
    "CREATE TABLE mart_population_age3_observed AS",
    "WITH classified AS (",
    "  SELECT",
    "    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "    CASE",
    "%s",
    "      ELSE 'unknown'",
    "    END AS age3_group,",
    "    CASE",
    "%s",
    "      ELSE '不明'",
    "    END AS age3_label,",
    "    %s AS pop,",
    "    population_status",
    "  FROM mart_population_age1_observed",
    ")",
    "SELECT",
    "  dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "  age3_group,",
    "  age3_label,",
    "  SUM(pop) AS population,",
    "  SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count,",
    "  'observed' AS district_treatment_stage",
    "FROM classified",
    "GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex, age3_group, age3_label",
    "\", paste(group_cases, collapse = \"\\n\"), paste(label_cases, collapse = \"\\n\"), pop_expr)",
    "}",
    "",
    "build_population_age5_sql <- function(settings, age5_bins) {",
    "  pop_expr <- population_expr_sql(settings)",
    "  sprintf(\"",
    "CREATE TABLE mart_population_age5_observed AS",
    "WITH classified AS (",
    "  SELECT",
    "    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "    CASE WHEN age >= %s THEN %s ELSE CAST(FLOOR(age / %s) * %s AS INTEGER) END AS age5_min,",
    "    CASE WHEN age >= %s THEN %s ELSE CAST(FLOOR(age / %s) * %s + (%s - 1) AS INTEGER) END AS age5_max,",
    "    CASE WHEN age >= %s THEN %s ELSE CAST(CAST(FLOOR(age / %s) * %s AS INTEGER) AS VARCHAR) || '〜' || CAST(CAST(FLOOR(age / %s) * %s + (%s - 1) AS INTEGER) AS VARCHAR) || '歳' END AS age5_label,",
    "    %s AS pop,",
    "    population_status",
    "  FROM mart_population_age1_observed",
    ")",
    "SELECT",
    "  dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "  age5_min,",
    "  age5_max,",
    "  age5_label,",
    "  SUM(pop) AS population,",
    "  SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count,",
    "  'observed' AS district_treatment_stage",
    "FROM classified",
    "GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex, age5_min, age5_max, age5_label",
    "\",",
    "    sql_number(age5_bins$open_end_min_age), sql_number(age5_bins$open_end_min_age), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width),",
    "    sql_number(age5_bins$open_end_min_age), sql_number(age5_bins$open_end_max_age), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width),",
    "    sql_number(age5_bins$open_end_min_age), sql_string(age5_bins$open_end_label_ja), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width), sql_number(age5_bins$bin_width),",
    "    pop_expr)",
    "}",
    "",
    "build_population_indicators_sql <- function(settings, age_sets, indicators, definition_sha256 = NA_character_) {",
    "  pop_expr <- population_expr_sql(settings)",
    "  age_value_expr <- age_for_average_expr_sql(settings)",
    "  age_set_cols <- age_set_population_select_sql(age_sets, population_expr = \"pop\", age_expr = \"age\")",
    "  ind_cols <- indicator_select_sql(indicators, settings, age_sets, population_expr = \"pop\", age_expr = \"age\", open_end_flag_expr = \"age_is_open_end\")",
    "  all_value_cols <- c(",
    "    age_set_cols,",
    "    \"    SUM(CASE WHEN population_status = 'suppressed_x' THEN 1 ELSE 0 END) AS suppressed_cell_count\",",
    "    \"    SUM(pop * age_for_average) AS age_weighted_population_sum\",",
    "    ind_cols",
    "  )",
    "",
    "  sprintf(\"",
    "CREATE TABLE mart_population_indicators_observed AS",
    "WITH base AS (",
    "  SELECT",
    "    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "    age,",
    "    %s AS pop,",
    "    population_status,",
    "    age_is_open_end,",
    "    %s AS age_for_average",
    "  FROM mart_population_age1_observed",
    "  WHERE sex = %s",
    "), agg AS (",
    "  SELECT",
    "    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,",
    "%s",
    "  FROM base",
    "  GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex",
    "), final AS (",
    "  SELECT",
    "    *,",
    "    %s AS average_age_method,",
    "    %s AS open_end_age_assumption,",
    "    %s AS indicator_definition_sha256,",
    "    'observed' AS district_treatment_stage",
    "  FROM agg",
    ")",
    "SELECT * FROM final",
    "\",",
    "    pop_expr,",
    "    age_value_expr,",
    "    sql_string(settings$indicator_sex),",
    "    paste(all_value_cols, collapse = \",\\n\"),",
    "    sql_string(settings$average_age_method),",
    "    sql_number(settings$open_end_age_assumption),",
    "    sql_string(definition_sha256))",
    "}",
    "",
    "build_all_observed_mart_sql <- function(settings, age_sets, age3_groups, age5_bins, indicators, definition_sha256 = NA_character_) {",
    "  list(",
    "    mart_population_total_observed = build_population_total_sql(settings),",
    "    mart_population_age3_observed = build_population_age3_sql(settings, age3_groups),",
    "    mart_population_age5_observed = build_population_age5_sql(settings, age5_bins),",
    "    mart_population_indicators_observed = build_population_indicators_sql(settings, age_sets, indicators, definition_sha256 = definition_sha256)",
    "  )",
    "}",
    "",
    "# ============================================================",
    "# 7. 検証・監査サマリ",
    "# ============================================================",
    "validate_indicator_definitions <- function(settings, age_sets, age3_groups, age5_bins, indicators) {",
    "  required_settings <- c(\"indicator_sex\", \"exclude_suppressed_values\", \"suppressed_value_strategy\", \"average_age_method\", \"age_midpoint_offset\", \"open_end_age_assumption\")",
    "  missing_settings <- setdiff(required_settings, names(settings))",
    "  if (length(missing_settings) > 0) stop(\"indicator_settings に不足があります: \", paste(missing_settings, collapse = \", \"), call. = FALSE)",
    "",
    "  for (age_set_id in names(age_sets)) {",
    "    s <- age_sets[[age_set_id]]",
    "    for (nm in c(\"label_ja\", \"age_min\", \"age_max\", \"output_column\")) {",
    "      if (is.null(s[[nm]])) stop(\"age_sets$\", age_set_id, \" に \", nm, \" がありません。\", call. = FALSE)",
    "    }",
    "  }",
    "",
    "  if (length(age3_groups) == 0) stop(\"age3_groups が空です。\", call. = FALSE)",
    "  for (i in seq_along(age3_groups)) {",
    "    g <- age3_groups[[i]]",
    "    for (nm in c(\"id\", \"label_ja\", \"age_min\", \"age_max\")) {",
    "      if (is.null(g[[nm]])) stop(\"age3_groups[[\", i, \"]] に \", nm, \" がありません。\", call. = FALSE)",
    "    }",
    "  }",
    "",
    "  for (nm in c(\"bin_width\", \"start_age\", \"open_end_min_age\", \"open_end_max_age\", \"open_end_label_ja\")) {",
    "    if (is.null(age5_bins[[nm]])) stop(\"age5_bins に \", nm, \" がありません。\", call. = FALSE)",
    "  }",
    "",
    "  supported_methods <- c(\"ratio\", \"average_age_statistics_bureau_japan\")",
    "  for (indicator_id in names(indicators)) {",
    "    ind <- indicators[[indicator_id]]",
    "    if (!isTRUE(ind$enabled)) next",
    "    if (is.null(ind$method) || !ind$method %in% supported_methods) stop(\"未対応のmethodです: \", indicator_id, \" / \", ind$method, call. = FALSE)",
    "    if (identical(ind$method, \"ratio\")) {",
    "      if (length(setdiff(ind$numerator, names(age_sets))) > 0) stop(\"numeratorに未定義age_setがあります: \", indicator_id, call. = FALSE)",
    "      if (length(setdiff(ind$denominator, names(age_sets))) > 0) stop(\"denominatorに未定義age_setがあります: \", indicator_id, call. = FALSE)",
    "    }",
    "    if (identical(ind$method, \"average_age_statistics_bureau_japan\")) {",
    "      if (length(setdiff(ind$population, names(age_sets))) > 0) stop(\"populationに未定義age_setがあります: \", indicator_id, call. = FALSE)",
    "    }",
    "  }",
    "",
    "  TRUE",
    "}",
    "",
    "get_indicator_definition_summary <- function(settings, age_sets, indicators, definition_path = NA_character_, definition_sha256 = NA_character_) {",
    "  rows <- list()",
    "  n <- 0L",
    "  for (indicator_id in names(indicators)) {",
    "    ind <- indicators[[indicator_id]]",
    "    n <- n + 1L",
    "    rows[[n]] <- data.frame(",
    "      indicator_id = indicator_id,",
    "      enabled = as.character(isTRUE(ind$enabled)),",
    "      label_ja = as.character(ind$label_ja %||% \"\"),",
    "      method = as.character(ind$method %||% \"\"),",
    "      numerator = paste(ind$numerator %||% character(0), collapse = \"+\"),",
    "      denominator = paste(ind$denominator %||% character(0), collapse = \"+\"),",
    "      population = paste(ind$population %||% character(0), collapse = \"+\"),",
    "      output_unit = as.character(ind$output_unit %||% \"\"),",
    "      description_ja = as.character(ind$description_ja %||% \"\"),",
    "      definition_path = as.character(definition_path),",
    "      definition_sha256 = as.character(definition_sha256),",
    "      stringsAsFactors = FALSE",
    "    )",
    "  }",
    "  if (length(rows) == 0) return(data.frame())",
    "  do.call(rbind, rows)",
    "}",
    "",
    "get_age_set_summary <- function(age_sets) {",
    "  rows <- list()",
    "  n <- 0L",
    "  for (age_set_id in names(age_sets)) {",
    "    s <- age_sets[[age_set_id]]",
    "    n <- n + 1L",
    "    rows[[n]] <- data.frame(",
    "      age_set_id = age_set_id,",
    "      label_ja = as.character(s$label_ja),",
    "      age_min = as.character(s$age_min),",
    "      age_max = if (is.infinite(s$age_max)) \"Inf\" else as.character(s$age_max),",
    "      output_column = as.character(s$output_column),",
    "      stringsAsFactors = FALSE",
    "    )",
    "  }",
    "  if (length(rows) == 0) return(data.frame())",
    "  do.call(rbind, rows)",
    "}",
    "",
    "`%||%` <- function(a, b) if (is.null(a)) b else a"
  )
  write_text_utf8(lines, path)
}


patch_indicator_definitions_population_status <- function(path) {
  # 既存の indicator_definitions.R は35工程側で自動上書きしない設計だが、
  # 旧式の population_status == 'numeric' 条件が残っている場合だけ、限定的に互換修正する。
  # 変更前ファイルは .bak_YYYYMMDD_HHMMSS として同じフォルダに保存する。
  if (!file.exists(path)) return(FALSE)

  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  old_lines <- lines

  lines <- gsub(
    "population_status == 'numeric' の人口だけ",
    "population_status が 'published' または 'numeric' の人口だけ",
    lines,
    fixed = TRUE
  )
  lines <- gsub(
    "numeric の値だけを population として使います。",
    "published / numeric の値だけを population として使います。",
    lines,
    fixed = TRUE
  )
  lines <- gsub(
    "CASE WHEN %s = 'numeric' THEN %s ELSE NULL END",
    "CASE WHEN %s IN ('published', 'numeric') THEN %s ELSE NULL END",
    lines,
    fixed = TRUE
  )

  changed <- !identical(lines, old_lines)
  if (changed) {
    backup_path <- paste0(path, ".bak_", format(Sys.time(), "%Y%m%d_%H%M%S"))
    ok <- file.copy(path, backup_path, overwrite = FALSE)
    if (!isTRUE(ok)) stop("indicator_definitions.R のバックアップ作成に失敗しました: ", backup_path, call. = FALSE)
    write_text_utf8(lines, path)
  }

  changed
}

source_indicator_definitions <- function(path) {
  # 計算定義モジュールを隔離環境に読み込む。
  # parent=baseenv() とし、base関数は使えるが、35工程本体のローカル変数には依存させない。
  env <- new.env(parent = baseenv())
  sys.source(path, envir = env)
  env
}

require_definition_object <- function(env, name) {
  if (!exists(name, envir = env, inherits = FALSE)) {
    stop("indicator_definitions.R に必要なオブジェクトがありません: ", name, call. = FALSE)
  }
  get(name, envir = env, inherits = FALSE)
}

PROJECT_ROOT <- .population$workspace
METADATA_ROOT <- file.path(PROJECT_ROOT, "metadata")
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP34_ROOT <- file.path(PROCESSED_ROOT, "34_build_final_population_duckdb")
STEP35_ROOT <- file.path(PROCESSED_ROOT, "35_build_derived_tables_observed")
mkdir_p(METADATA_ROOT)
indicator_path <- file.path(METADATA_ROOT, "indicator_definitions.R")
if (.population$municipality != "hamamatsu" && !file.exists(indicator_path)) {
  indicator_path <- file.path(.population$repo, "人口統計共通処理", "共通部品", "database", "人口指標・年齢区分の共通定義と集計SQL.R")
}
indicator_exists_before <- file.exists(indicator_path)
if (!indicator_exists_before) {
  if (STOP_IF_INDICATOR_DEFINITIONS_MISSING) stop("indicator_definitions.R がありません: ", indicator_path, call. = FALSE)
  write_default_indicator_definitions(indicator_path)
}
indicator_created <- !indicator_exists_before && file.exists(indicator_path)
indicator_population_status_patched <- FALSE
if (isTRUE(PATCH_EXISTING_INDICATOR_DEFINITIONS_POPULATION_STATUS) && norm_path(dirname(indicator_path)) == norm_path(METADATA_ROOT)) {
  indicator_population_status_patched <- patch_indicator_definitions_population_status(indicator_path)
}
indicator_definition_sha256 <- sha256_file(indicator_path)
indicator_env <- source_indicator_definitions(indicator_path)

indicator_settings <- require_definition_object(indicator_env, "indicator_settings")
age_sets <- require_definition_object(indicator_env, "age_sets")
age3_groups <- require_definition_object(indicator_env, "age3_groups")
age5_bins <- require_definition_object(indicator_env, "age5_bins")
indicators <- require_definition_object(indicator_env, "indicators")
validate_indicator_definitions <- require_definition_object(indicator_env, "validate_indicator_definitions")
build_all_observed_mart_sql <- require_definition_object(indicator_env, "build_all_observed_mart_sql")
get_indicator_definition_summary <- require_definition_object(indicator_env, "get_indicator_definition_summary")
get_age_set_summary <- require_definition_object(indicator_env, "get_age_set_summary")

validate_indicator_definitions(
  settings = indicator_settings,
  age_sets = age_sets,
  age3_groups = age3_groups,
  age5_bins = age5_bins,
  indicators = indicators
)
indicator_sex <- as.character(indicator_settings$indicator_sex)
open_end_age <- indicator_settings$open_end_age_assumption

if (is.null(INPUT_34_RUN_DIR)) INPUT_34_RUN_DIR <- latest_run_dir(STEP34_ROOT, c("process_manifest.json", file.path("final", .population$db_name(""))))
input_run_id <- basename(INPUT_34_RUN_DIR)
input_duckdb <- file.path(INPUT_34_RUN_DIR, "final", .population$db_name(""))
if (STOP_IF_FINAL_DUCKDB_MISSING && !file.exists(input_duckdb)) stop("34工程final DuckDBが見つかりません: ", input_duckdb, call. = FALSE)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP35_ROOT, run_id)
duckdb_dir <- file.path(run_root, "duckdb")
audit_dir <- file.path(run_root, "audit")
mkdir_p(duckdb_dir); mkdir_p(audit_dir)
output_duckdb <- file.path(duckdb_dir, .population$db_name("_with_observed_marts"))
file.copy(input_duckdb, output_duckdb, overwrite = FALSE)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = output_duckdb, read_only = FALSE)
.population$track_connection(con)
if (STOP_IF_POPULATION_LONG_MISSING && !table_exists(con, "population_long")) stop("population_long がありません。", call. = FALSE)

# population_long を正本として残し、出力・集計しやすい observed mart を作る。
DBI::dbExecute(con, "DROP TABLE IF EXISTS mart_population_age1_observed")
DBI::dbExecute(con, sprintf("
CREATE TABLE mart_population_age1_observed AS
SELECT
  dataset_run_id,
  yyyy_mm,
  date,
  source_workbook,
  source_sheet,
  area_name,
  area_name AS area_name_canonical,
  area_level,
  district_name,
  district_name AS observed_district_name,
  sex,
  TRY_CAST(age AS INTEGER) AS age,
  age_label,
  age_is_open_end,
  population_raw,
  TRY_CAST(population AS BIGINT) AS population,
  population_status,
  suppression_marker,
  suppression_group_id,
  suppression_role,
  is_suppression_marked,
  source_row,
  source_col,
  block_index,
  block_start_row,
  'observed' AS district_treatment_stage
FROM population_long
"))

# observed派生テーブルのSQLは indicator_definitions.R 側で生成する。
# ここではテーブル名とSQLを受け取り、DuckDBで実行するだけにする。
# 35工程本体には、年齢区分・比率式・平均年齢式を置かない。
observed_mart_sql <- build_all_observed_mart_sql(
  settings = indicator_settings,
  age_sets = age_sets,
  age3_groups = age3_groups,
  age5_bins = age5_bins,
  indicators = indicators,
  definition_sha256 = indicator_definition_sha256
)
if (table_exists(con, "population_reported_age_bands") && db_count(con, "population_reported_age_bands") > 0L) {
  source(file.path(.population$repo, "人口統計共通処理", "共通部品", "database", "公表年齢階級の人口集計と代表年齢の計算.R"),
         local = environment(), encoding = "UTF-8")
  measure_source <- population_band_input(con, age_sets, age3_groups, age5_bins)
  observed_mart_sql <- lapply(observed_mart_sql, function(sql) {
    original <- "FROM mart_population_age1_observed"
    if (!grepl(original, sql, fixed = TRUE)) stop("Indicator SQL has no supported source for reported age bands.", call. = FALSE)
    gsub(original, paste("FROM", measure_source), sql, fixed = TRUE)
  })
}

for (table_name in names(observed_mart_sql)) {
  DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", table_name))
  DBI::dbExecute(con, observed_mart_sql[[table_name]])
}

metadata_status <- data.frame(
  metadata_name = "indicator_definitions.R",
  path = norm_path(indicator_path),
  required_by_step = "35",
  exists_before = as.character(indicator_exists_before),
  created = as.character(indicator_created),
  overwritten = "FALSE",
  sha256 = indicator_definition_sha256,
  status = ifelse(file.exists(indicator_path), "available", "missing"),
  stringsAsFactors = FALSE
)

indicator_used <- data.frame(
  item = c(
    "indicator_definitions_path",
    "indicator_definitions_sha256",
    "indicator_definition_created",
    "indicator_definition_overwritten",
    "indicator_definition_population_status_patched",
    "open_end_age_assumption",
    "age_midpoint_offset",
    "average_age_method",
    "indicator_sex",
    "created_at"
  ),
  value = c(
    norm_path(indicator_path),
    indicator_definition_sha256,
    as.character(indicator_created),
    "FALSE",
    as.character(indicator_population_status_patched),
    as.character(indicator_settings$open_end_age_assumption),
    as.character(indicator_settings$age_midpoint_offset),
    as.character(indicator_settings$average_age_method),
    as.character(indicator_settings$indicator_sex),
    format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  ),
  stringsAsFactors = FALSE
)
indicator_summary <- get_indicator_definition_summary(
  settings = indicator_settings,
  age_sets = age_sets,
  indicators = indicators,
  definition_path = norm_path(indicator_path),
  definition_sha256 = indicator_definition_sha256
)
age_set_summary <- get_age_set_summary(age_sets)
DBI::dbWriteTable(con, "indicator_definitions_used", indicator_used, overwrite = TRUE)
DBI::dbWriteTable(con, "indicator_definition_indicators", indicator_summary, overwrite = TRUE)
DBI::dbWriteTable(con, "indicator_definition_age_sets", age_set_summary, overwrite = TRUE)
DBI::dbWriteTable(con, "metadata_dependency_status", metadata_status, overwrite = TRUE)

counts <- data.frame(
  table_name = c("mart_population_age1_observed", "mart_population_total_observed", "mart_population_age3_observed", "mart_population_age5_observed", "mart_population_indicators_observed"),
  n_rows = as.character(c(db_count(con, "mart_population_age1_observed"), db_count(con, "mart_population_total_observed"), db_count(con, "mart_population_age3_observed"), db_count(con, "mart_population_age5_observed"), db_count(con, "mart_population_indicators_observed"))),
  stringsAsFactors = FALSE
)
DBI::dbWriteTable(con, "step35_mart_counts", counts, overwrite = TRUE)
write_csv_utf8(counts, file.path(audit_dir, "mart_counts.csv"))
write_csv_utf8(indicator_used, file.path(audit_dir, "indicator_definitions_used.csv"))
write_csv_utf8(indicator_summary, file.path(audit_dir, "indicator_definition_indicators.csv"))
write_csv_utf8(age_set_summary, file.path(audit_dir, "indicator_definition_age_sets.csv"))
write_csv_utf8(metadata_status, file.path(audit_dir, "metadata_dependency_status.csv"))

try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)

process_manifest <- list(
  process = list(
    step_no = "35",
    step_name = "build_derived_tables_observed",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_34_run_dir = norm_path(INPUT_34_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    input_duckdb_sha256 = sha256_file(input_duckdb),
    output_duckdb = norm_path(output_duckdb),
    output_duckdb_sha256 = sha256_file(output_duckdb),
    status = "observed_marts_created"
  ),
  indicator_definitions = list(
    path = norm_path(indicator_path),
    sha256 = indicator_definition_sha256,
    created = indicator_created,
    overwritten = FALSE,
    population_status_compatibility_patched = indicator_population_status_patched,
    open_end_age_assumption = indicator_settings$open_end_age_assumption,
    age_midpoint_offset = indicator_settings$age_midpoint_offset,
    average_age_method = indicator_settings$average_age_method,
    indicator_sex = indicator_settings$indicator_sex,
    indicator_ids = names(indicators)
  ),
  design = list(
    population_long_rewritten = FALSE,
    area_reassignment_applied = FALSE,
    derived_tables_are_observed_based = TRUE
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

readme <- c(
  "35工程: build_derived_tables_observed",
  "",
  "34工程final DuckDBに、observedベースの派生テーブルを作成しました。",
  "population_longは正本として維持し、派生値はmart_*テーブルへ分離しています。",
  "高齢化率・平均年齢などの計算方法は metadata/indicator_definitions.R で管理します。",
  "既存の indicator_definitions.R に旧式の population_status == 'numeric' 条件が残っている場合は、",
  "35工程側で published / numeric を有効人口として扱う互換パッチを当てます。",
  "",
  "主なテーブル:",
  "  mart_population_age1_observed",
  "  mart_population_total_observed",
  "  mart_population_age3_observed",
  "  mart_population_age5_observed",
  "  mart_population_indicators_observed",
  "",
  "注意:",
  "  この工程では地区所属の再配置・統合・除外は行いません。",
  "  export_area_treatment_rules.csv に基づく処理は40代工程で行います。"
)
write_text_utf8(readme, file.path(run_root, "README_35_build_derived_tables_observed.txt"))

message("============================================================")
message("35工程 完了")
message("DuckDB with observed marts: ", output_duckdb)
message("audit: ", audit_dir)
message("============================================================")
