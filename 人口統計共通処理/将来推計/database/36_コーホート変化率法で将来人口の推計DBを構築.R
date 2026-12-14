# -*- coding: UTF-8 -*-
# 36_コーホート変化率法で将来人口の推計DBを構築.R
# v1.1
#
# v1.1の変更点:
#   - 将来推計用の地区定義補正として、花川地区を萩丘地区へ合算する。
#   - これにより、2010・2015に存在する花川地区を2020・2025の地区定義に合わせ、
#     projection_observed_age5_base作成前に萩丘地区へ寄せる。
#
# 目的:
#   35工程の observed mart DuckDB を入力し、地区別・男女別・5歳階級の
#   コーホート変化率法による将来推計テーブルをDuckDB内に作成する。
#
# 重要方針:
#   - 31〜35工程の observed 正本テーブルは書き換えない。
#   - 35工程DuckDBを36工程用DuckDBへコピーし、projected martを追加する。
#   - 推計単位は地区単位、男女別、5歳階級とする。
#   - 母数が小さい場合でも上位地域ブレンドは行わない。
#   - 中位推計は weighted_recent と simple_mean の2系統を作る。
#   - 低位は過去3期間の最小変化率、高位は最大変化率とする。
#   - 高齢層は低位・中位・高位で分けず、method別の中位変化率を全シナリオ共通で使う。
#   - 95歳以上は開放終端階級として別処理する。
#   - 0〜4歳は子ども女性比で推計し、男51%・女49%で按分する。
#   - 花川地区は萩丘地区へ合算し、全期間を2025年基準の地区定義に寄せる。
#
# 入力:
#   data/processed/35_build_derived_tables_observed/<run_id>/duckdb/hamamatsu_population_with_observed_marts.duckdb
#
# 出力:
#   data/processed/36_build_population_projection_duckdb/<run_id>/duckdb/hamamatsu_population_with_projection.duckdb
#   data/processed/36_build_population_projection_duckdb/<run_id>/audit/*.csv
#   data/processed/36_build_population_projection_duckdb/<run_id>/process_manifest.json

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_35_RUN_DIR <- .population$input("35")

# =========================
# 36工程 推計設定
# =========================

policy <- .population$projection
BASE_YYYY_MM <- policy$base_yyyy_mm
PROJECTION_TARGET_YYYY_MM <- policy$target_yyyy_mm
CCR_PERIODS <- policy$ccr_periods
CWR_YEARS <- policy$cwr_years

PROJECTION_METHODS <- c("weighted_recent", "simple_mean")
PROJECTION_SCENARIOS <- c("low", "mid", "high")

# 低位・高位の差を設ける通常コーホートの年齢範囲。
# 15〜19 -> 20〜24 から 40〜44 -> 45〜49 まで。
SCENARIO_SPLIT_AGE5_FROM_MIN <- 15L
SCENARIO_SPLIT_AGE5_FROM_MAX <- 40L

# 推計対象。今回の方針では地区単位のみ。
PROJECTION_TARGET_AREA_LEVELS <- policy$area_levels
PROJECTION_AREA_MERGE_RULES <- policy$area_merge_rules

PROJECTION_INPUT_SEXES <- c("male", "female")
INCLUDE_BASE_YEAR_IN_PROJECTED_TABLE <- TRUE

# 0〜4歳男女按分。
BIRTH_MALE_SHARE <- 0.51
BIRTH_FEMALE_SHARE <- 0.49

# 5歳階級推計における平均年齢用代表値。
OPEN_END_AGE5_MIN <- 95L
OPEN_END_AGE5_LABEL <- "95歳以上"
OPEN_END_AGE5_MIDPOINT <- 97.5
RATIO_OUTPUT_MULTIPLIER <- 100

STOP_IF_INPUT_RUN_NOT_FOUND <- TRUE
STOP_IF_INPUT_DUCKDB_MISSING <- TRUE
STOP_IF_REQUIRED_TABLE_MISSING <- TRUE
STOP_IF_NO_BASE_ROWS <- TRUE
STOP_IF_OUTPUT_DUCKDB_EXISTS <- TRUE

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("DBI"); ensure_package("duckdb"); ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_35_root <- function(root) dir.exists(file.path(root, "data", "processed", "35_build_derived_tables_observed"))
project_root_from_35_root <- function(step_root) dirname(dirname(dirname(step_root)))
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
sha256_file <- function(path) {
  if (length(path) != 1 || is.na(path) || !nzchar(path) || !file.exists(path)) return(NA_character_)
  tryCatch(digest::digest(file = path, algo = "sha256", serialize = FALSE), error = function(e) NA_character_)
}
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
latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) {
    if (STOP_IF_INPUT_RUN_NOT_FOUND) stop("入力rootが存在しません: ", root, call. = FALSE)
    return(NA_character_)
  }
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) {
    if (STOP_IF_INPUT_RUN_NOT_FOUND) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
    return(NA_character_)
  }
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}
table_exists <- function(con, table_name) nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0
sql_quote <- function(x) paste0("'", gsub("'", "''", as.character(x)), "'")
sql_in <- function(x) paste(sql_quote(x), collapse = ",")
db_drop <- function(con, table_name) DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", table_name))
db_write_query <- function(con, path, query) write_csv_utf8(DBI::dbGetQuery(con, query), path)

make_age5_dimension <- function() {
  mins <- seq(0L, 95L, by = 5L)
  data.frame(
    age5_min = mins,
    age5_max = ifelse(mins >= OPEN_END_AGE5_MIN, NA_integer_, mins + 4L),
    age5_label = ifelse(mins >= OPEN_END_AGE5_MIN, OPEN_END_AGE5_LABEL, paste0(mins, "〜", mins + 4L, "歳")),
    age_midpoint = ifelse(mins >= OPEN_END_AGE5_MIN, OPEN_END_AGE5_MIDPOINT, mins + 2.5),
    age3_group = ifelse(mins <= 10L, "age_0_14", ifelse(mins <= 60L, "age_15_64", "age_65_plus")),
    age3_label = ifelse(mins <= 10L, "0〜14歳", ifelse(mins <= 60L, "15〜64歳", "65歳以上")),
    stringsAsFactors = FALSE
  )
}

# =========================
# 実行準備
# =========================

PROJECT_ROOT <- .population$workspace
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP35_ROOT <- file.path(PROCESSED_ROOT, "35_build_derived_tables_observed")
STEP36_ROOT <- file.path(PROCESSED_ROOT, "36_build_population_projection_duckdb")

if (is.null(INPUT_35_RUN_DIR)) INPUT_35_RUN_DIR <- latest_run_dir(STEP35_ROOT, c("process_manifest.json", file.path("duckdb", .population$db_name("_with_observed_marts"))))
input_run_id <- basename(INPUT_35_RUN_DIR)
input_duckdb <- file.path(INPUT_35_RUN_DIR, "duckdb", .population$db_name("_with_observed_marts"))
if (!file.exists(input_duckdb) && STOP_IF_INPUT_DUCKDB_MISSING) stop("35工程 DuckDB が見つかりません: ", input_duckdb, call. = FALSE)
input_duckdb_sha256 <- sha256_file(input_duckdb)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP36_ROOT, run_id)
duckdb_dir <- file.path(run_root, "duckdb")
audit_dir <- file.path(run_root, "audit")
mkdir_p(duckdb_dir); mkdir_p(audit_dir)

output_duckdb <- file.path(duckdb_dir, .population$db_name("_with_projection"))
if (file.exists(output_duckdb) && STOP_IF_OUTPUT_DUCKDB_EXISTS) stop("36工程出力DuckDBが既に存在します: ", output_duckdb, call. = FALSE)
ok_copy <- file.copy(input_duckdb, output_duckdb, overwrite = FALSE)
if (!isTRUE(ok_copy)) stop("入力DuckDBのコピーに失敗しました: ", input_duckdb, " -> ", output_duckdb, call. = FALSE)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = output_duckdb, read_only = FALSE)
.population$track_connection(con)

if (STOP_IF_REQUIRED_TABLE_MISSING && !table_exists(con, "mart_population_age1_observed")) {
  stop("mart_population_age1_observed がありません。35工程を確認してください。", call. = FALSE)
}

DBI::dbWriteTable(con, "projection_period_weights", CCR_PERIODS, overwrite = TRUE)
DBI::dbWriteTable(con, "projection_cwr_years", CWR_YEARS, overwrite = TRUE)
DBI::dbWriteTable(con, "projection_age5_dimension", make_age5_dimension(), overwrite = TRUE)
DBI::dbWriteTable(con, "projection_methods", data.frame(method = PROJECTION_METHODS, stringsAsFactors = FALSE), overwrite = TRUE)
DBI::dbWriteTable(con, "projection_scenarios", data.frame(scenario = PROJECTION_SCENARIOS, stringsAsFactors = FALSE), overwrite = TRUE)
DBI::dbWriteTable(con, "projection_birth_sex_split", data.frame(sex = c("male", "female"), share = c(BIRTH_MALE_SHARE, BIRTH_FEMALE_SHARE), stringsAsFactors = FALSE), overwrite = TRUE)
DBI::dbWriteTable(con, "projection_area_merge_rules", PROJECTION_AREA_MERGE_RULES, overwrite = TRUE)

required_yyyy_mm <- unique(c(CCR_PERIODS$yyyy_mm_from, CCR_PERIODS$yyyy_mm_to, CWR_YEARS$yyyy_mm, BASE_YYYY_MM))
measure_source <- "mart_population_age1_observed"
if (table_exists(con, "population_reported_age_bands") &&
    DBI::dbGetQuery(con, "SELECT EXISTS (SELECT 1 FROM population_reported_age_bands) AS available")$available[1L]) {
  source(file.path(.population$repo, "人口統計共通処理", "共通部品", "database", "公表年齢階級の人口集計と代表年齢の計算.R"),
         local = environment(), encoding = "UTF-8")
  measure_source <- population_band_input(con, list(), list(), list(open_end_min_age = OPEN_END_AGE5_MIN, bin_width = 5L))
}

message("============================================================")
message("36工程 将来推計DuckDB作成を開始")
message("PROJECT_ROOT: ", PROJECT_ROOT)
message("INPUT_35_RUN_DIR: ", INPUT_35_RUN_DIR)
message("OUTPUT_DUCKDB: ", output_duckdb)
message("BASE_YYYY_MM: ", BASE_YYYY_MM)
message("TARGET_YYYY_MM: ", paste(PROJECTION_TARGET_YYYY_MM, collapse = ", "))
message("============================================================")

# =========================
# 1. 観測値からprojection用5歳階級人口を作成
# =========================

db_drop(con, "projection_observed_age5_base")
DBI::dbExecute(con, sprintf("
CREATE TABLE projection_observed_age5_base AS
WITH raw AS (
  SELECT
    dataset_run_id,
    yyyy_mm,
    CAST(yyyy_mm || '-01' AS DATE) AS date,
    area_name AS source_area_name,
    area_name_canonical AS source_area_name_canonical,
    area_level,
    district_name AS source_district_name,
    observed_district_name AS source_observed_district_name,
    sex,
    age,
    population,
    population_status
  FROM %s
  WHERE yyyy_mm IN (%s)
    AND sex IN (%s)
    AND area_level IN (%s)
), classified AS (
  SELECT
    r.dataset_run_id,
    r.yyyy_mm,
    r.date,
    COALESCE(m.to_area_name_canonical, r.source_area_name) AS area_name,
    COALESCE(m.to_area_name_canonical, r.source_area_name_canonical) AS area_name_canonical,
    r.area_level,
    CASE WHEN m.to_area_name_canonical IS NOT NULL THEN m.to_area_name_canonical ELSE r.source_district_name END AS district_name,
    CASE WHEN m.to_area_name_canonical IS NOT NULL THEN m.to_area_name_canonical ELSE r.source_observed_district_name END AS observed_district_name,
    r.sex,
    CASE WHEN r.age >= %s THEN %s ELSE CAST(FLOOR(r.age / 5) * 5 AS INTEGER) END AS age5_min,
    CASE WHEN r.age >= %s THEN NULL ELSE CAST(FLOOR(r.age / 5) * 5 + 4 AS INTEGER) END AS age5_max,
    CASE WHEN r.age >= %s THEN %s ELSE CAST(CAST(FLOOR(r.age / 5) * 5 AS INTEGER) AS VARCHAR) || '〜' || CAST(CAST(FLOOR(r.age / 5) * 5 + 4 AS INTEGER) AS VARCHAR) || '歳' END AS age5_label,
    CASE WHEN r.age >= %s THEN %s ELSE CAST(FLOOR(r.age / 5) * 5 AS DOUBLE) + 2.5 END AS age_midpoint,
    CASE WHEN r.population_status IN ('published', 'numeric') THEN TRY_CAST(r.population AS DOUBLE) ELSE NULL END AS pop,
    CASE WHEN r.population_status = 'suppressed_x' THEN 1 ELSE 0 END AS suppressed_cell_count
  FROM raw r
  LEFT JOIN projection_area_merge_rules m
    ON m.area_level = r.area_level
   AND m.from_area_name_canonical = r.source_area_name_canonical
), agg AS (
  SELECT
    dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,
    age5_min, age5_max, age5_label, age_midpoint,
    SUM(COALESCE(pop, 0)) AS population,
    SUM(suppressed_cell_count) AS suppressed_cell_count,
    COUNT(*) AS source_age_row_count
  FROM classified
  GROUP BY dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex, age5_min, age5_max, age5_label, age_midpoint
)
SELECT * FROM agg
", measure_source, sql_in(required_yyyy_mm), sql_in(PROJECTION_INPUT_SEXES), sql_in(PROJECTION_TARGET_AREA_LEVELS), OPEN_END_AGE5_MIN, OPEN_END_AGE5_MIN, OPEN_END_AGE5_MIN, OPEN_END_AGE5_MIN, sql_quote(OPEN_END_AGE5_LABEL), OPEN_END_AGE5_MIN, OPEN_END_AGE5_MIDPOINT))

base_count <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM projection_observed_age5_base")$n[1]
if (STOP_IF_NO_BASE_ROWS && base_count == 0) stop("projection_observed_age5_base が0行です。入力年・対象area_level・sexを確認してください。", call. = FALSE)

# =========================
# 2. 過去3期間のCCRを作成
# =========================

db_drop(con, "projection_ccr_periods")
DBI::dbExecute(con, "\nCREATE TABLE projection_ccr_periods AS\nSELECT\n  p.period_id, p.yyyy_mm_from, p.yyyy_mm_to, p.recent_weight,\n  f.dataset_run_id,\n  f.area_name, f.area_name_canonical, f.area_level, f.district_name, f.observed_district_name, f.sex,\n  'normal' AS ccr_kind,\n  f.age5_min AS age5_from_min,\n  f.age5_min + 5 AS age5_to_min,\n  f.population AS pop_from,\n  COALESCE(t.population, 0) AS pop_to,\n  CASE\n    WHEN f.population > 0 THEN COALESCE(t.population, 0) / f.population\n    WHEN f.population = 0 AND COALESCE(t.population, 0) = 0 THEN 0\n    ELSE NULL\n  END AS ccr\nFROM projection_period_weights p\nJOIN projection_observed_age5_base f\n  ON f.yyyy_mm = p.yyyy_mm_from\n AND f.age5_min BETWEEN 0 AND 85\nLEFT JOIN projection_observed_age5_base t\n  ON t.yyyy_mm = p.yyyy_mm_to\n AND t.area_name_canonical = f.area_name_canonical\n AND t.area_level = f.area_level\n AND COALESCE(t.district_name, '') = COALESCE(f.district_name, '')\n AND COALESCE(t.observed_district_name, '') = COALESCE(f.observed_district_name, '')\n AND t.sex = f.sex\n AND t.age5_min = f.age5_min + 5\n")

DBI::dbExecute(con, "\nINSERT INTO projection_ccr_periods\nWITH from_terminal AS (\n  SELECT\n    p.period_id, p.yyyy_mm_from, p.yyyy_mm_to, p.recent_weight,\n    f.dataset_run_id,\n    f.area_name, f.area_name_canonical, f.area_level, f.district_name, f.observed_district_name, f.sex,\n    SUM(f.population) AS pop_from\n  FROM projection_period_weights p\n  JOIN projection_observed_age5_base f\n    ON f.yyyy_mm = p.yyyy_mm_from\n   AND f.age5_min IN (90, 95)\n  GROUP BY p.period_id, p.yyyy_mm_from, p.yyyy_mm_to, p.recent_weight, f.dataset_run_id, f.area_name, f.area_name_canonical, f.area_level, f.district_name, f.observed_district_name, f.sex\n), to_terminal AS (\n  SELECT\n    p.period_id, t.area_name_canonical, t.area_level, t.district_name, t.observed_district_name, t.sex,\n    SUM(t.population) AS pop_to\n  FROM projection_period_weights p\n  JOIN projection_observed_age5_base t\n    ON t.yyyy_mm = p.yyyy_mm_to\n   AND t.age5_min = 95\n  GROUP BY p.period_id, t.area_name_canonical, t.area_level, t.district_name, t.observed_district_name, t.sex\n)\nSELECT\n  f.period_id, f.yyyy_mm_from, f.yyyy_mm_to, f.recent_weight,\n  f.dataset_run_id,\n  f.area_name, f.area_name_canonical, f.area_level, f.district_name, f.observed_district_name, f.sex,\n  'terminal_95_plus' AS ccr_kind,\n  90 AS age5_from_min,\n  95 AS age5_to_min,\n  f.pop_from,\n  COALESCE(t.pop_to, 0) AS pop_to,\n  CASE\n    WHEN f.pop_from > 0 THEN COALESCE(t.pop_to, 0) / f.pop_from\n    WHEN f.pop_from = 0 AND COALESCE(t.pop_to, 0) = 0 THEN 0\n    ELSE NULL\n  END AS ccr\nFROM from_terminal f\nLEFT JOIN to_terminal t\n  ON t.period_id = f.period_id\n AND t.area_name_canonical = f.area_name_canonical\n AND t.area_level = f.area_level\n AND COALESCE(t.district_name, '') = COALESCE(f.district_name, '')\n AND COALESCE(t.observed_district_name, '') = COALESCE(f.observed_district_name, '')\n AND t.sex = f.sex\n")

# =========================
# 3. CCRシナリオを作成
# =========================

db_drop(con, "projection_ccr_scenarios")
DBI::dbExecute(con, sprintf("\nCREATE TABLE projection_ccr_scenarios AS\nWITH agg AS (\n  SELECT\n    dataset_run_id, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,\n    ccr_kind, age5_from_min, age5_to_min,\n    MIN(ccr) AS low_ccr,\n    MAX(ccr) AS high_ccr,\n    AVG(ccr) AS simple_mid_ccr,\n    SUM(CASE WHEN ccr IS NOT NULL THEN ccr * recent_weight ELSE 0 END) / NULLIF(SUM(CASE WHEN ccr IS NOT NULL THEN recent_weight ELSE 0 END), 0) AS weighted_mid_ccr,\n    COUNT(ccr) AS valid_period_count\n  FROM projection_ccr_periods\n  GROUP BY dataset_run_id, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex, ccr_kind, age5_from_min, age5_to_min\n), expanded AS (\n  SELECT a.*, m.method, s.scenario,\n    CASE\n      WHEN a.ccr_kind = 'normal' AND a.age5_from_min BETWEEN %s AND %s THEN 'TRUE'\n      ELSE 'FALSE'\n    END AS scenario_split_enabled\n  FROM agg a\n  CROSS JOIN projection_methods m\n  CROSS JOIN projection_scenarios s\n)\nSELECT\n  dataset_run_id, method, scenario,\n  area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,\n  ccr_kind, age5_from_min, age5_to_min, scenario_split_enabled, valid_period_count,\n  COALESCE(\n    CASE\n      WHEN scenario_split_enabled = 'TRUE' AND scenario = 'low' THEN low_ccr\n      WHEN scenario_split_enabled = 'TRUE' AND scenario = 'high' THEN high_ccr\n      WHEN method = 'weighted_recent' THEN weighted_mid_ccr\n      WHEN method = 'simple_mean' THEN simple_mid_ccr\n      ELSE weighted_mid_ccr\n    END,\n    0\n  ) AS ccr\nFROM expanded\n", SCENARIO_SPLIT_AGE5_FROM_MIN, SCENARIO_SPLIT_AGE5_FROM_MAX))

# =========================
# 4. 子ども女性比 CWR を作成
# =========================

db_drop(con, "projection_cwr_periods")
DBI::dbExecute(con, "\nCREATE TABLE projection_cwr_periods AS\nWITH child_total AS (\n  SELECT\n    y.cwr_year_id, y.yyyy_mm, y.recent_weight,\n    b.dataset_run_id, b.area_name, b.area_name_canonical, b.area_level, b.district_name, b.observed_district_name,\n    SUM(b.population) AS age_0_4_total_population\n  FROM projection_cwr_years y\n  JOIN projection_observed_age5_base b\n    ON b.yyyy_mm = y.yyyy_mm\n   AND b.age5_min = 0\n   AND b.sex IN ('male', 'female')\n  GROUP BY y.cwr_year_id, y.yyyy_mm, y.recent_weight, b.dataset_run_id, b.area_name, b.area_name_canonical, b.area_level, b.district_name, b.observed_district_name\n), female_1549 AS (\n  SELECT\n    y.cwr_year_id, b.area_name_canonical, b.area_level, b.district_name, b.observed_district_name,\n    SUM(b.population) AS female_15_49_population\n  FROM projection_cwr_years y\n  JOIN projection_observed_age5_base b\n    ON b.yyyy_mm = y.yyyy_mm\n   AND b.sex = 'female'\n   AND b.age5_min BETWEEN 15 AND 45\n  GROUP BY y.cwr_year_id, b.area_name_canonical, b.area_level, b.district_name, b.observed_district_name\n)\nSELECT\n  c.cwr_year_id, c.yyyy_mm, c.recent_weight,\n  c.dataset_run_id, c.area_name, c.area_name_canonical, c.area_level, c.district_name, c.observed_district_name,\n  c.age_0_4_total_population,\n  COALESCE(f.female_15_49_population, 0) AS female_15_49_population,\n  CASE\n    WHEN COALESCE(f.female_15_49_population, 0) > 0 THEN c.age_0_4_total_population / f.female_15_49_population\n    WHEN COALESCE(f.female_15_49_population, 0) = 0 AND c.age_0_4_total_population = 0 THEN 0\n    ELSE NULL\n  END AS cwr\nFROM child_total c\nLEFT JOIN female_1549 f\n  ON f.cwr_year_id = c.cwr_year_id\n AND f.area_name_canonical = c.area_name_canonical\n AND f.area_level = c.area_level\n AND COALESCE(f.district_name, '') = COALESCE(c.district_name, '')\n AND COALESCE(f.observed_district_name, '') = COALESCE(c.observed_district_name, '')\n")

db_drop(con, "projection_cwr_scenarios")
DBI::dbExecute(con, "\nCREATE TABLE projection_cwr_scenarios AS\nWITH agg AS (\n  SELECT\n    dataset_run_id, area_name, area_name_canonical, area_level, district_name, observed_district_name,\n    MIN(cwr) AS low_cwr,\n    MAX(cwr) AS high_cwr,\n    AVG(cwr) AS simple_mid_cwr,\n    SUM(CASE WHEN cwr IS NOT NULL THEN cwr * recent_weight ELSE 0 END) / NULLIF(SUM(CASE WHEN cwr IS NOT NULL THEN recent_weight ELSE 0 END), 0) AS weighted_mid_cwr,\n    COUNT(cwr) AS valid_year_count\n  FROM projection_cwr_periods\n  GROUP BY dataset_run_id, area_name, area_name_canonical, area_level, district_name, observed_district_name\n), expanded AS (\n  SELECT a.*, m.method, s.scenario\n  FROM agg a\n  CROSS JOIN projection_methods m\n  CROSS JOIN projection_scenarios s\n)\nSELECT\n  dataset_run_id, method, scenario,\n  area_name, area_name_canonical, area_level, district_name, observed_district_name, valid_year_count,\n  COALESCE(\n    CASE\n      WHEN scenario = 'low' THEN low_cwr\n      WHEN scenario = 'high' THEN high_cwr\n      WHEN method = 'weighted_recent' THEN weighted_mid_cwr\n      WHEN method = 'simple_mean' THEN simple_mid_cwr\n      ELSE weighted_mid_cwr\n    END,\n    0\n  ) AS cwr\nFROM expanded\n")

# =========================
# 5. 将来人口を5年刻みで反復推計
# =========================

db_drop(con, "mart_population_age5_projected")
DBI::dbExecute(con, "\nCREATE TABLE mart_population_age5_projected (\n  projection_run_id VARCHAR,\n  input_35_run_id VARCHAR,\n  base_yyyy_mm VARCHAR,\n  yyyy_mm VARCHAR,\n  date DATE,\n  projection_year INTEGER,\n  method VARCHAR,\n  scenario VARCHAR,\n  area_name VARCHAR,\n  area_name_canonical VARCHAR,\n  area_level VARCHAR,\n  district_name VARCHAR,\n  observed_district_name VARCHAR,\n  sex VARCHAR,\n  age5_min INTEGER,\n  age5_max INTEGER,\n  age5_label VARCHAR,\n  age_midpoint DOUBLE,\n  population DOUBLE,\n  population_rounded BIGINT,\n  suppressed_cell_count BIGINT,\n  projection_stage VARCHAR\n)\n")

db_drop(con, "projection_current")
DBI::dbExecute(con, sprintf("\nCREATE TEMP TABLE projection_current AS\nSELECT\n  %s AS projection_run_id,\n  %s AS input_35_run_id,\n  %s AS base_yyyy_mm,\n  b.yyyy_mm,\n  CAST(b.yyyy_mm || '-01' AS DATE) AS date,\n  CAST(SUBSTR(b.yyyy_mm, 1, 4) AS INTEGER) AS projection_year,\n  m.method,\n  s.scenario,\n  b.area_name, b.area_name_canonical, b.area_level, b.district_name, b.observed_district_name,\n  b.sex, b.age5_min, b.age5_max, b.age5_label, b.age_midpoint,\n  CAST(b.population AS DOUBLE) AS population,\n  CAST(ROUND(b.population) AS BIGINT) AS population_rounded,\n  b.suppressed_cell_count,\n  'base_observed' AS projection_stage\nFROM projection_observed_age5_base b\nCROSS JOIN projection_methods m\nCROSS JOIN projection_scenarios s\nWHERE b.yyyy_mm = %s\n", sql_quote(run_id), sql_quote(input_run_id), sql_quote(BASE_YYYY_MM), sql_quote(BASE_YYYY_MM)))

if (isTRUE(INCLUDE_BASE_YEAR_IN_PROJECTED_TABLE)) {
  DBI::dbExecute(con, "INSERT INTO mart_population_age5_projected SELECT * FROM projection_current")
}

for (target_yyyy_mm in PROJECTION_TARGET_YYYY_MM) {
  message("推計: ", target_yyyy_mm)

  db_drop(con, "projection_next_nonbirth")
  DBI::dbExecute(con, sprintf("\nCREATE TEMP TABLE projection_next_nonbirth AS\nSELECT\n  c.projection_run_id, c.input_35_run_id, c.base_yyyy_mm,\n  %s AS yyyy_mm,\n  CAST(%s || '-01' AS DATE) AS date,\n  CAST(SUBSTR(%s, 1, 4) AS INTEGER) AS projection_year,\n  c.method, c.scenario,\n  c.area_name, c.area_name_canonical, c.area_level, c.district_name, c.observed_district_name,\n  c.sex,\n  d.age5_min, d.age5_max, d.age5_label, d.age_midpoint,\n  c.population * r.ccr AS population,\n  CAST(ROUND(c.population * r.ccr) AS BIGINT) AS population_rounded,\n  c.suppressed_cell_count,\n  'projected_ccr' AS projection_stage\nFROM projection_current c\nJOIN projection_ccr_scenarios r\n  ON r.method = c.method\n AND r.scenario = c.scenario\n AND r.area_name_canonical = c.area_name_canonical\n AND r.area_level = c.area_level\n AND COALESCE(r.district_name, '') = COALESCE(c.district_name, '')\n AND COALESCE(r.observed_district_name, '') = COALESCE(c.observed_district_name, '')\n AND r.sex = c.sex\n AND r.ccr_kind = 'normal'\n AND r.age5_from_min = c.age5_min\nJOIN projection_age5_dimension d\n  ON d.age5_min = r.age5_to_min\nWHERE c.sex IN ('male', 'female')\n  AND c.age5_min BETWEEN 0 AND 85\n", sql_quote(target_yyyy_mm), sql_quote(target_yyyy_mm), sql_quote(target_yyyy_mm)))

  DBI::dbExecute(con, sprintf("\nINSERT INTO projection_next_nonbirth\nWITH terminal_from AS (\n  SELECT\n    projection_run_id, input_35_run_id, base_yyyy_mm, method, scenario,\n    area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,\n    SUM(population) AS population,\n    SUM(suppressed_cell_count) AS suppressed_cell_count\n  FROM projection_current\n  WHERE sex IN ('male', 'female')\n    AND age5_min IN (90, 95)\n  GROUP BY projection_run_id, input_35_run_id, base_yyyy_mm, method, scenario, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex\n)\nSELECT\n  f.projection_run_id, f.input_35_run_id, f.base_yyyy_mm,\n  %s AS yyyy_mm,\n  CAST(%s || '-01' AS DATE) AS date,\n  CAST(SUBSTR(%s, 1, 4) AS INTEGER) AS projection_year,\n  f.method, f.scenario,\n  f.area_name, f.area_name_canonical, f.area_level, f.district_name, f.observed_district_name,\n  f.sex,\n  d.age5_min, d.age5_max, d.age5_label, d.age_midpoint,\n  f.population * r.ccr AS population,\n  CAST(ROUND(f.population * r.ccr) AS BIGINT) AS population_rounded,\n  f.suppressed_cell_count,\n  'projected_terminal_95_plus' AS projection_stage\nFROM terminal_from f\nJOIN projection_ccr_scenarios r\n  ON r.method = f.method\n AND r.scenario = f.scenario\n AND r.area_name_canonical = f.area_name_canonical\n AND r.area_level = f.area_level\n AND COALESCE(r.district_name, '') = COALESCE(f.district_name, '')\n AND COALESCE(r.observed_district_name, '') = COALESCE(f.observed_district_name, '')\n AND r.sex = f.sex\n AND r.ccr_kind = 'terminal_95_plus'\nJOIN projection_age5_dimension d\n  ON d.age5_min = 95\n", sql_quote(target_yyyy_mm), sql_quote(target_yyyy_mm), sql_quote(target_yyyy_mm)))

  db_drop(con, "projection_next_birth_total")
  DBI::dbExecute(con, "\nCREATE TEMP TABLE projection_next_birth_total AS\nWITH female_1549 AS (\n  SELECT\n    projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario,\n    area_name, area_name_canonical, area_level, district_name, observed_district_name,\n    SUM(population) AS female_15_49_population\n  FROM projection_next_nonbirth\n  WHERE sex = 'female'\n    AND age5_min BETWEEN 15 AND 45\n  GROUP BY projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario, area_name, area_name_canonical, area_level, district_name, observed_district_name\n)\nSELECT\n  f.*,\n  COALESCE(c.cwr, 0) AS cwr,\n  f.female_15_49_population * COALESCE(c.cwr, 0) AS age_0_4_total_population\nFROM female_1549 f\nLEFT JOIN projection_cwr_scenarios c\n  ON c.method = f.method\n AND c.scenario = f.scenario\n AND c.area_name_canonical = f.area_name_canonical\n AND c.area_level = f.area_level\n AND COALESCE(c.district_name, '') = COALESCE(f.district_name, '')\n AND COALESCE(c.observed_district_name, '') = COALESCE(f.observed_district_name, '')\n")

  db_drop(con, "projection_next")
  DBI::dbExecute(con, "\nCREATE TEMP TABLE projection_next AS\nSELECT * FROM projection_next_nonbirth\nUNION ALL\nSELECT\n  b.projection_run_id, b.input_35_run_id, b.base_yyyy_mm, b.yyyy_mm, b.date, b.projection_year,\n  b.method, b.scenario, b.area_name, b.area_name_canonical, b.area_level, b.district_name, b.observed_district_name,\n  s.sex, d.age5_min, d.age5_max, d.age5_label, d.age_midpoint,\n  b.age_0_4_total_population * s.share AS population,\n  CAST(ROUND(b.age_0_4_total_population * s.share) AS BIGINT) AS population_rounded,\n  0 AS suppressed_cell_count,\n  'projected_birth_cwr' AS projection_stage\nFROM projection_next_birth_total b\nCROSS JOIN projection_birth_sex_split s\nJOIN projection_age5_dimension d\n  ON d.age5_min = 0\n")

  DBI::dbExecute(con, "INSERT INTO mart_population_age5_projected SELECT * FROM projection_next")
  db_drop(con, "projection_current")
  DBI::dbExecute(con, "CREATE TEMP TABLE projection_current AS SELECT * FROM projection_next")
}

# 男女計 total を作成する。総数は独立推計せず、male+femaleで作る。
DBI::dbExecute(con, "\nINSERT INTO mart_population_age5_projected\nSELECT\n  projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario,\n  area_name, area_name_canonical, area_level, district_name, observed_district_name,\n  'total' AS sex,\n  age5_min, age5_max, age5_label, age_midpoint,\n  SUM(population) AS population,\n  CAST(ROUND(SUM(population)) AS BIGINT) AS population_rounded,\n  SUM(suppressed_cell_count) AS suppressed_cell_count,\n  CASE WHEN yyyy_mm = base_yyyy_mm THEN 'base_observed_total_from_sexes' ELSE 'projected_total_from_sexes' END AS projection_stage\nFROM mart_population_age5_projected\nWHERE sex IN ('male', 'female')\nGROUP BY projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario, area_name, area_name_canonical, area_level, district_name, observed_district_name, age5_min, age5_max, age5_label, age_midpoint\n")

# =========================
# 6. 推計派生martを作成
# =========================

db_drop(con, "mart_population_total_projected")
DBI::dbExecute(con, "\nCREATE TABLE mart_population_total_projected AS\nSELECT\n  projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario,\n  area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,\n  SUM(population) AS total_population,\n  CAST(ROUND(SUM(population)) AS BIGINT) AS total_population_rounded,\n  SUM(suppressed_cell_count) AS suppressed_cell_count\nFROM mart_population_age5_projected\nGROUP BY projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex\n")

db_drop(con, "mart_population_age3_projected")
DBI::dbExecute(con, "\nCREATE TABLE mart_population_age3_projected AS\nSELECT\n  p.projection_run_id, p.input_35_run_id, p.base_yyyy_mm, p.yyyy_mm, p.date, p.projection_year, p.method, p.scenario,\n  p.area_name, p.area_name_canonical, p.area_level, p.district_name, p.observed_district_name, p.sex,\n  d.age3_group, d.age3_label,\n  SUM(p.population) AS population,\n  CAST(ROUND(SUM(p.population)) AS BIGINT) AS population_rounded,\n  SUM(p.suppressed_cell_count) AS suppressed_cell_count\nFROM mart_population_age5_projected p\nJOIN projection_age5_dimension d\n  ON d.age5_min = p.age5_min\nGROUP BY p.projection_run_id, p.input_35_run_id, p.base_yyyy_mm, p.yyyy_mm, p.date, p.projection_year, p.method, p.scenario, p.area_name, p.area_name_canonical, p.area_level, p.district_name, p.observed_district_name, p.sex, d.age3_group, d.age3_label\n")

db_drop(con, "mart_population_indicators_projected")
DBI::dbExecute(con, sprintf("\nCREATE TABLE mart_population_indicators_projected AS\nWITH agg AS (\n  SELECT\n    projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario,\n    area_name, area_name_canonical, area_level, district_name, observed_district_name, sex,\n    SUM(population) AS total_population,\n    SUM(CASE WHEN age5_min BETWEEN 0 AND 10 THEN population ELSE 0 END) AS age_0_14_population,\n    SUM(CASE WHEN age5_min BETWEEN 15 AND 60 THEN population ELSE 0 END) AS age_15_64_population,\n    SUM(CASE WHEN age5_min >= 65 THEN population ELSE 0 END) AS age_65_plus_population,\n    SUM(CASE WHEN age5_min >= 75 THEN population ELSE 0 END) AS age_75_plus_population,\n    SUM(CASE WHEN age5_min >= 85 THEN population ELSE 0 END) AS age_85_plus_population,\n    SUM(CASE WHEN age5_min >= 95 THEN population ELSE 0 END) AS age_95_plus_population,\n    SUM(population * age_midpoint) AS age_weighted_population_sum,\n    SUM(suppressed_cell_count) AS suppressed_cell_count\n  FROM mart_population_age5_projected\n  GROUP BY projection_run_id, input_35_run_id, base_yyyy_mm, yyyy_mm, date, projection_year, method, scenario, area_name, area_name_canonical, area_level, district_name, observed_district_name, sex\n)\nSELECT\n  *,\n  CAST(ROUND(total_population) AS BIGINT) AS total_population_rounded,\n  CAST(ROUND(age_0_14_population) AS BIGINT) AS age_0_14_population_rounded,\n  CAST(ROUND(age_15_64_population) AS BIGINT) AS age_15_64_population_rounded,\n  CAST(ROUND(age_65_plus_population) AS BIGINT) AS age_65_plus_population_rounded,\n  CAST(ROUND(age_75_plus_population) AS BIGINT) AS age_75_plus_population_rounded,\n  CAST(ROUND(age_85_plus_population) AS BIGINT) AS age_85_plus_population_rounded,\n  CAST(ROUND(age_95_plus_population) AS BIGINT) AS age_95_plus_population_rounded,\n  CASE WHEN total_population > 0 THEN age_0_14_population / total_population * %s ELSE NULL END AS child_rate,\n  CASE WHEN total_population > 0 THEN age_15_64_population / total_population * %s ELSE NULL END AS working_age_rate,\n  CASE WHEN total_population > 0 THEN age_65_plus_population / total_population * %s ELSE NULL END AS aging_rate,\n  CASE WHEN total_population > 0 THEN age_75_plus_population / total_population * %s ELSE NULL END AS late_stage_elderly_rate,\n  CASE WHEN total_population > 0 THEN age_85_plus_population / total_population * %s ELSE NULL END AS age_85_plus_rate,\n  CASE WHEN total_population > 0 THEN age_95_plus_population / total_population * %s ELSE NULL END AS age_95_plus_rate,\n  CASE WHEN age_15_64_population > 0 THEN (age_0_14_population + age_65_plus_population) / age_15_64_population * %s ELSE NULL END AS dependency_ratio,\n  CASE WHEN age_15_64_population > 0 THEN age_0_14_population / age_15_64_population * %s ELSE NULL END AS child_dependency_ratio,\n  CASE WHEN age_15_64_population > 0 THEN age_65_plus_population / age_15_64_population * %s ELSE NULL END AS old_age_dependency_ratio,\n  CASE WHEN total_population > 0 THEN age_weighted_population_sum / total_population ELSE NULL END AS average_age,\n  'projection_age5_midpoint' AS average_age_method,\n  %s AS open_end_age_assumption,\n  'TRUE' AS average_age_is_approx\nFROM agg\n", RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, RATIO_OUTPUT_MULTIPLIER, OPEN_END_AGE5_MIDPOINT))

# =========================
# 7. 監査・マニフェスト
# =========================

db_write_query(con, file.path(audit_dir, "projection_area_merge_applied.csv"), "
SELECT
  r.area_level,
  r.from_area_name_canonical,
  r.to_area_name_canonical,
  r.merge_scope,
  b.yyyy_mm,
  b.sex,
  COUNT(*) AS source_age_rows,
  SUM(CASE WHEN b.population_status IN ('published', 'numeric') THEN TRY_CAST(b.population AS DOUBLE) ELSE 0 END) AS source_population_sum,
  r.note
FROM projection_area_merge_rules r
LEFT JOIN mart_population_age1_observed b
  ON b.area_level = r.area_level
 AND b.area_name_canonical = r.from_area_name_canonical
 AND b.yyyy_mm IN (SELECT yyyy_mm_from FROM projection_period_weights UNION SELECT yyyy_mm_to FROM projection_period_weights UNION SELECT yyyy_mm FROM projection_cwr_years)
 AND b.sex IN ('male', 'female')
GROUP BY r.area_level, r.from_area_name_canonical, r.to_area_name_canonical, r.merge_scope, b.yyyy_mm, b.sex, r.note
ORDER BY r.area_level, r.from_area_name_canonical, b.yyyy_mm, b.sex
")

db_write_query(con, file.path(audit_dir, "projection_input_years.csv"), "\nSELECT yyyy_mm, sex, area_level, COUNT(*) AS n_rows, SUM(population) AS population_sum\nFROM projection_observed_age5_base\nGROUP BY yyyy_mm, sex, area_level\nORDER BY yyyy_mm, sex, area_level\n")

db_write_query(con, file.path(audit_dir, "projection_observed_age5_base_summary.csv"), "\nSELECT yyyy_mm, area_level, sex, COUNT(DISTINCT area_name_canonical) AS n_areas, COUNT(*) AS n_rows, SUM(population) AS population_sum\nFROM projection_observed_age5_base\nGROUP BY yyyy_mm, area_level, sex\nORDER BY yyyy_mm, area_level, sex\n")

db_write_query(con, file.path(audit_dir, "projection_ccr_periods_summary.csv"), "\nSELECT ccr_kind, period_id, sex, COUNT(*) AS n_rows, COUNT(ccr) AS n_valid_ccr, MIN(ccr) AS min_ccr, AVG(ccr) AS avg_ccr, MAX(ccr) AS max_ccr\nFROM projection_ccr_periods\nGROUP BY ccr_kind, period_id, sex\nORDER BY ccr_kind, period_id, sex\n")

db_write_query(con, file.path(audit_dir, "projection_ccr_scenarios_summary.csv"), "\nSELECT ccr_kind, method, scenario, sex, COUNT(*) AS n_rows, MIN(ccr) AS min_ccr, AVG(ccr) AS avg_ccr, MAX(ccr) AS max_ccr\nFROM projection_ccr_scenarios\nGROUP BY ccr_kind, method, scenario, sex\nORDER BY ccr_kind, method, scenario, sex\n")

db_write_query(con, file.path(audit_dir, "projection_cwr_summary.csv"), "\nSELECT 'period' AS table_type, yyyy_mm AS key, COUNT(*) AS n_rows, MIN(cwr) AS min_cwr, AVG(cwr) AS avg_cwr, MAX(cwr) AS max_cwr\nFROM projection_cwr_periods\nGROUP BY yyyy_mm\nUNION ALL\nSELECT 'scenario' AS table_type, method || ':' || scenario AS key, COUNT(*) AS n_rows, MIN(cwr) AS min_cwr, AVG(cwr) AS avg_cwr, MAX(cwr) AS max_cwr\nFROM projection_cwr_scenarios\nGROUP BY method, scenario\nORDER BY table_type, key\n")

db_write_query(con, file.path(audit_dir, "projection_output_summary.csv"), "\nSELECT method, scenario, yyyy_mm, sex, COUNT(DISTINCT area_name_canonical) AS n_areas, COUNT(*) AS n_rows, SUM(population) AS population_sum\nFROM mart_population_age5_projected\nGROUP BY method, scenario, yyyy_mm, sex\nORDER BY method, scenario, yyyy_mm, sex\n")

db_write_query(con, file.path(audit_dir, "projection_indicator_summary.csv"), "\nSELECT method, scenario, yyyy_mm, sex, COUNT(*) AS n_rows, SUM(total_population) AS total_population_sum, AVG(aging_rate) AS avg_aging_rate, AVG(average_age) AS avg_average_age\nFROM mart_population_indicators_projected\nGROUP BY method, scenario, yyyy_mm, sex\nORDER BY method, scenario, yyyy_mm, sex\n")

table_counts <- data.frame(
  table_name = c(
    "projection_observed_age5_base",
    "projection_ccr_periods",
    "projection_ccr_scenarios",
    "projection_cwr_periods",
    "projection_cwr_scenarios",
    "mart_population_age5_projected",
    "mart_population_total_projected",
    "mart_population_age3_projected",
    "mart_population_indicators_projected"
  ),
  n_rows = NA_character_,
  stringsAsFactors = FALSE
)
for (i in seq_len(nrow(table_counts))) {
  table_counts$n_rows[i] <- as.character(DBI::dbGetQuery(con, paste0("SELECT COUNT(*) AS n FROM ", table_counts$table_name[i]))$n[1])
}
DBI::dbWriteTable(con, "step36_projection_table_counts", table_counts, overwrite = TRUE)
write_csv_utf8(table_counts, file.path(audit_dir, "projection_table_counts.csv"))

settings_used <- data.frame(
  item = c(
    "base_yyyy_mm", "projection_target_yyyy_mm", "ccr_periods", "cwr_years", "methods", "scenarios",
    "scenario_split_age5_from_min", "scenario_split_age5_from_max", "target_area_levels", "area_merge_rules", "input_sexes",
    "birth_male_share", "birth_female_share", "open_end_age5_min", "open_end_age5_midpoint", "include_base_year"
  ),
  value = c(
    BASE_YYYY_MM,
    paste(PROJECTION_TARGET_YYYY_MM, collapse = ","),
    paste(paste(CCR_PERIODS$yyyy_mm_from, CCR_PERIODS$yyyy_mm_to, sep = "->"), collapse = ","),
    paste(CWR_YEARS$yyyy_mm, collapse = ","),
    paste(PROJECTION_METHODS, collapse = ","),
    paste(PROJECTION_SCENARIOS, collapse = ","),
    as.character(SCENARIO_SPLIT_AGE5_FROM_MIN),
    as.character(SCENARIO_SPLIT_AGE5_FROM_MAX),
    paste(PROJECTION_TARGET_AREA_LEVELS, collapse = ","),
    paste(paste(PROJECTION_AREA_MERGE_RULES$from_area_name_canonical, PROJECTION_AREA_MERGE_RULES$to_area_name_canonical, sep = "=>"), collapse = ","),
    paste(PROJECTION_INPUT_SEXES, collapse = ","),
    as.character(BIRTH_MALE_SHARE),
    as.character(BIRTH_FEMALE_SHARE),
    as.character(OPEN_END_AGE5_MIN),
    as.character(OPEN_END_AGE5_MIDPOINT),
    as.character(INCLUDE_BASE_YEAR_IN_PROJECTED_TABLE)
  ),
  stringsAsFactors = FALSE
)
DBI::dbWriteTable(con, "projection_settings_used", settings_used, overwrite = TRUE)
write_csv_utf8(settings_used, file.path(audit_dir, "projection_settings_used.csv"))

try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
con <- NULL

process_manifest <- list(
  process = list(
    step_no = "36",
    step_name = "build_population_projection_duckdb",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_35_run_dir = norm_path(INPUT_35_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    input_duckdb_sha256 = input_duckdb_sha256,
    output_duckdb = norm_path(output_duckdb),
    output_dir = norm_path(run_root),
    status = "projection_tables_created"
  ),
  projection_settings = as.list(setNames(settings_used$value, settings_used$item)),
  design = list(
    observed_tables_rewritten = FALSE,
    projection_tables_added = TRUE,
    projection_unit = "district_by_sex_by_age5",
    upper_region_blending = FALSE,
    low_mid_high_for_elderly = FALSE,
    open_end_age5 = "95_plus",
    area_merge_rules_applied = TRUE,
    area_merge_rules = paste(paste(PROJECTION_AREA_MERGE_RULES$from_area_name_canonical, PROJECTION_AREA_MERGE_RULES$to_area_name_canonical, sep = "=>"), collapse = ","),
    mid_methods = PROJECTION_METHODS
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

message("============================================================")
message("36工程 完了")
message("duckdb: ", output_duckdb)
message("audit: ", audit_dir)
message("============================================================")
