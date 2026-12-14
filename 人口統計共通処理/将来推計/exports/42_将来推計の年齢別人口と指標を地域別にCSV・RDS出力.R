# -*- coding: UTF-8 -*-
# 42_将来推計の年齢別人口と指標を地域別にCSV・RDS出力.R
# v1.0
#
# 目的:
#   36工程の projected mart DuckDB から、将来推計結果を地区別CSV/RDSとして書き出す。
#
# 重要方針:
#   - 41工程は改修しない。
#   - observedの書き出しとprojectedの書き出しを分離する。
#   - projection_age5 / projection_age3 / projection_indicators を分けて出力する。
#   - 出力は縦持ちのまま。横持ち・ワイド形式は作らない。
#   - method = weighted_recent / simple_mean、scenario = low / mid / high を列として保持する。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_36_RUN_DIR <- .population$input("36")

# =========================
# 42工程 出力設定
# =========================

EXPORT_YYYY_MM_FROM <- min(.population$projection$target_yyyy_mm)
EXPORT_MONTHS <- unique(substr(.population$projection$target_yyyy_mm, 6L, 7L))
EXPORT_TARGET_DISTRICTS <- character(0) # 例: c("三ヶ日地区", "細江地区", "引佐地区")
EXPORT_TARGET_METHODS <- c("weighted_recent", "simple_mean")
EXPORT_TARGET_SCENARIOS <- c("low", "mid", "high")
EXPORT_OUTPUT_FORMATS <- c("csv", "rds")

# 36工程の標準は地区単位のみなので、通常はdistrict_totalだけでよい。
EXPORT_INCLUDE_ROWS <- c("district_total")
EXPORT_INCLUDE_SEXES_POPULATION <- c("total", "male", "female")
EXPORT_INCLUDE_SEXES_INDICATORS <- c("total")

# 41工程と同じ思想で、known_area_set_changes由来の書き出しルールを適用可能にしておく。
# ただし36工程が地区単位のみなら通常ほぼ影響しない。
EXPORT_KNOWN_AREA_CHANGE_MODE <- "apply_export_rules"
EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE <- FALSE
WARD_REORG_YYYY_MM <- .population$geography$ward_reorg

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
}
ensure_package("DBI"); ensure_package("duckdb"); ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_36_root <- function(root) dir.exists(file.path(root, "data", "processed", "36_build_population_projection_duckdb"))
project_root_from_36_root <- function(step_root) dirname(dirname(dirname(step_root)))
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
sha256_file <- function(path) {
  if (length(path) != 1 || is.na(path) || !nzchar(path) || !file.exists(path)) return(NA_character_)
  tryCatch(digest::digest(file = path, algo = "sha256", serialize = FALSE), error = function(e) NA_character_)
}
script_sha256 <- function(path) if (is.na(path) || !file.exists(path)) NA_character_ else sha256_file(path)
`%||%` <- function(a, b) if (is.null(a)) b else a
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
read_csv_safe <- function(path) {
  if (!file.exists(path)) return(data.frame(stringsAsFactors = FALSE))
  try_read <- function(enc) tryCatch(read.csv(path, stringsAsFactors = FALSE, fileEncoding = enc, check.names = FALSE, colClasses = "character"), error = function(e) NULL)
  x <- try_read("UTF-8-BOM"); if (!is.null(x)) return(x)
  x <- try_read("UTF-8"); if (!is.null(x)) return(x)
  x <- try_read("CP932"); if (!is.null(x)) return(x)
  stop("CSVを読み込めません: ", path, call. = FALSE)
}
latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}
table_exists <- function(con, table_name) nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0
sql_quote <- function(x) paste0("'", gsub("'", "''", as.character(x)), "'")
sql_in <- function(x) paste(sql_quote(x), collapse = ",")
safe_file_name <- function(x) {
  x <- gsub("[\\/:*?\"<>|]", "_", x)
  x <- gsub("\\s+", "_", x)
  x
}

# =========================
# 20工程に寄せた出力順・出力先定義
# =========================

source(file.path(.population$repo, "人口統計共通処理", "共通部品", "exports", "地域別人口データの出力区分・フォルダ順の共通処理.R"),
       local = environment(), encoding = "UTF-8")

# =========================
# 標準出力プロファイル
# =========================

profiles <- list(
  projection_age5_by_district = list(
    enabled = TRUE,
    file_no = 1L,
    file_label = "projection_age5",
    source_table = "mart_population_age5_projected",
    include_sexes = EXPORT_INCLUDE_SEXES_POPULATION,
    columns = c(
      "yyyy_mm", "method", "scenario", "export_district_name", "area_role", "area_level", "area_sort_order", "area_id",
      "area_name_canonical", "area_display_name", "sex", "age5_min", "age5_max", "age5_label",
      "population", "population_rounded", "projection_stage"
    )
  ),
  projection_age3_by_district = list(
    enabled = TRUE,
    file_no = 2L,
    file_label = "projection_age3",
    source_table = "mart_population_age3_projected",
    include_sexes = EXPORT_INCLUDE_SEXES_POPULATION,
    columns = c(
      "yyyy_mm", "method", "scenario", "export_district_name", "area_role", "area_level", "area_sort_order", "area_id",
      "area_name_canonical", "area_display_name", "sex", "age3_group", "age3_label", "population", "population_rounded"
    )
  ),
  projection_indicators_by_district = list(
    enabled = TRUE,
    file_no = 3L,
    file_label = "projection_indicators",
    source_table = "mart_population_indicators_projected",
    include_sexes = EXPORT_INCLUDE_SEXES_INDICATORS,
    columns = c(
      "yyyy_mm", "method", "scenario", "export_district_name", "area_role", "area_level", "area_sort_order", "area_id",
      "area_name_canonical", "area_display_name", "sex",
      "total_population", "total_population_rounded",
      "age_0_14_population", "age_15_64_population", "age_65_plus_population", "age_75_plus_population", "age_85_plus_population", "age_95_plus_population",
      "child_rate", "working_age_rate", "aging_rate", "late_stage_elderly_rate", "age_85_plus_rate", "age_95_plus_rate",
      "dependency_ratio", "child_dependency_ratio", "old_age_dependency_ratio", "average_age", "average_age_method", "average_age_is_approx"
    )
  )
)

resolve_required_col <- function(col) if (identical(col, "export_district_name")) "output_export_district_name" else col
select_expr_for_col <- function(col) if (identical(col, "export_district_name")) '"output_export_district_name" AS "export_district_name"' else sprintf('"%s"', col)
make_order_by_sql <- function(columns) {
  order_cols <- c("yyyy_mm", "method", "scenario", "area_sort_order", "area_level", "area_name_canonical")
  if ("sex" %in% columns) order_cols <- c(order_cols, "sex")
  if ("age5_min" %in% columns) order_cols <- c(order_cols, "age5_min")
  if ("age3_group" %in% columns) order_cols <- c(order_cols, "age3_group")
  paste(unique(order_cols), collapse = ", ")
}

make_export_filter_sql <- function(table_alias = "adjusted") {
  filters <- character(0)
  if (!is.null(EXPORT_YYYY_MM_FROM) && nzchar(EXPORT_YYYY_MM_FROM)) filters <- c(filters, sprintf("%s.yyyy_mm >= %s", table_alias, sql_quote(EXPORT_YYYY_MM_FROM)))
  if (length(EXPORT_MONTHS) > 0) filters <- c(filters, sprintf("SUBSTR(%s.yyyy_mm, 6, 2) IN (%s)", table_alias, sql_in(EXPORT_MONTHS)))
  if (length(EXPORT_TARGET_DISTRICTS) > 0) filters <- c(filters, sprintf("%s.output_export_district_name IN (%s)", table_alias, sql_in(EXPORT_TARGET_DISTRICTS)))
  if (length(EXPORT_TARGET_METHODS) > 0) filters <- c(filters, sprintf("%s.method IN (%s)", table_alias, sql_in(EXPORT_TARGET_METHODS)))
  if (length(EXPORT_TARGET_SCENARIOS) > 0) filters <- c(filters, sprintf("%s.scenario IN (%s)", table_alias, sql_in(EXPORT_TARGET_SCENARIOS)))
  if (length(filters) == 0) return("")
  paste0("\n  AND ", paste(filters, collapse = "\n  AND "))
}

# =========================
# 実行準備
# =========================

PROJECT_ROOT <- .population$workspace
METADATA_ROOT <- file.path(PROJECT_ROOT, "metadata")
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP36_ROOT <- file.path(PROCESSED_ROOT, "36_build_population_projection_duckdb")
EXPORT_ROOT <- file.path(PROJECT_ROOT, "data", "exports", "42_projection_area_csv_rds")

if (is.null(INPUT_36_RUN_DIR)) INPUT_36_RUN_DIR <- latest_run_dir(STEP36_ROOT, c("process_manifest.json", file.path("duckdb", .population$db_name("_with_projection"))))
input_run_id <- basename(INPUT_36_RUN_DIR)
input_duckdb <- file.path(INPUT_36_RUN_DIR, "duckdb", .population$db_name("_with_projection"))
if (!file.exists(input_duckdb)) stop("36工程 DuckDB が見つかりません: ", input_duckdb, call. = FALSE)
input_duckdb_sha256_before_export <- sha256_file(input_duckdb)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(EXPORT_ROOT, run_id)
audit_dir <- file.path(run_root, "audit")
mkdir_p(audit_dir)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = input_duckdb, read_only = FALSE)
.population$track_connection(con)

# population_area_change_marks が無い場合でも42工程は動かす。
if (!table_exists(con, "population_area_change_marks")) {
  DBI::dbExecute(con, "\nCREATE TABLE population_area_change_marks (\n  yyyy_mm VARCHAR,\n  area_name VARCHAR,\n  area_level VARCHAR,\n  observed_district_name VARCHAR,\n  requires_export_decision VARCHAR,\n  classification VARCHAR\n)\n")
}

area_order_path <- file.path(METADATA_ROOT, "area_export_order.csv")
area_order <- read_csv_safe(area_order_path)
order_cols <- c("export_district_name", "area_role", "area_level", "area_name_canonical", "area_sort_order", "is_active", "note")
for (cc in order_cols) if (!cc %in% names(area_order)) area_order[[cc]] <- rep("", nrow(area_order))
area_order <- area_order[, order_cols, drop = FALSE]
DBI::dbWriteTable(con, "export_area_order_rules", area_order, overwrite = TRUE)

treatment_path_default <- file.path(METADATA_ROOT, "export_area_treatment_rules.csv")
treatment <- read_csv_safe(treatment_path_default)
treatment_cols <- c("rule_id", "is_active", "profile_name", "area_name_canonical", "observed_district_name", "area_level", "valid_from", "valid_to", "known_change_classification", "treatment_action", "target_export_district_name", "include_in_export", "confidence", "evidence", "note")
for (cc in treatment_cols) if (!cc %in% names(treatment)) treatment[[cc]] <- rep("", nrow(treatment))
treatment <- treatment[, treatment_cols, drop = FALSE]
DBI::dbWriteTable(con, "export_area_treatment_rules", treatment, overwrite = TRUE)

manifest_rows <- list(); manifest_n <- 0L
treatment_logs <- list(); treatment_log_n <- 0L
unresolved_logs <- list(); unresolved_log_n <- 0L

make_export_base_sql <- function(source_table, profile_name, include_rows, include_sexes, mode) {
  include_roles <- sql_in(include_rows)
  include_sexes_sql <- sql_in(include_sexes)
  extra_filters <- make_export_filter_sql("adjusted")
  sprintf("\nCREATE TABLE export_base_%s AS\nWITH src AS (\n  SELECT\n    *,\n    CASE WHEN area_level IN ('prefecture', 'city', 'ward') THEN area_name_canonical ELSE district_name END AS original_export_district_name,\n    CASE WHEN area_level IN ('prefecture', 'city', 'ward') THEN area_name_canonical ELSE district_name END AS export_district_name,\n    CASE WHEN area_level IN ('district', 'prefecture', 'city', 'ward') THEN 'district_total' ELSE 'member_area' END AS area_role,\n    CASE\n      WHEN area_level = 'district' THEN 'district:' || area_name_canonical\n      WHEN area_level IN ('prefecture', 'city', 'ward') THEN area_level || ':' || area_name_canonical\n      ELSE area_level || ':' || district_name || ':' || area_name_canonical\n    END AS area_id,\n    CASE WHEN area_level IN ('district', 'prefecture', 'city', 'ward') THEN area_name_canonical || '全体' ELSE area_name_canonical END AS area_display_name\n  FROM %s\n), marked AS (\n  SELECT\n    s.*,\n    COALESCE(m.requires_export_decision, 'FALSE') AS requires_export_decision,\n    COALESCE(m.classification, '') AS known_change_classification\n  FROM src s\n  LEFT JOIN (\n    SELECT DISTINCT yyyy_mm, area_name AS area_name_canonical, area_level, observed_district_name, requires_export_decision, classification\n    FROM population_area_change_marks\n  ) m\n    ON s.yyyy_mm = m.yyyy_mm\n   AND s.area_name_canonical = m.area_name_canonical\n   AND s.area_level = m.area_level\n   AND COALESCE(s.observed_district_name, '') = COALESCE(m.observed_district_name, '')\n), ruled AS (\n  SELECT\n    marked.*,\n    r.rule_id, r.treatment_action, r.target_export_district_name, r.include_in_export,\n    r.evidence AS treatment_evidence, r.note AS treatment_note\n  FROM marked\n  LEFT JOIN export_area_treatment_rules r\n    ON r.is_active = 'TRUE'\n   AND (r.profile_name IN ('*', '', '%s'))\n   AND (r.area_name_canonical IN ('*', '', marked.area_name_canonical))\n   AND (r.observed_district_name IN ('*', '', COALESCE(marked.observed_district_name, '')))\n   AND (r.area_level IN ('*', '', marked.area_level))\n   AND (r.known_change_classification IN ('*', '', marked.known_change_classification))\n   AND (r.valid_from = '' OR marked.yyyy_mm >= r.valid_from)\n   AND (r.valid_to = '' OR marked.yyyy_mm <= r.valid_to)\n), adjusted AS (\n  SELECT\n    *,\n    CASE\n      WHEN '%s' = 'apply_export_rules' AND treatment_action = 'include_in_target_export_district' AND target_export_district_name <> '' THEN target_export_district_name\n      ELSE export_district_name\n    END AS output_export_district_name,\n    CASE\n      WHEN '%s' = 'apply_export_rules' AND treatment_action = 'exclude_from_export' THEN 'FALSE'\n      WHEN '%s' = 'apply_export_rules' AND include_in_export IN ('FALSE', 'false', '0') THEN 'FALSE'\n      ELSE 'TRUE'\n    END AS output_include_flag\n  FROM ruled\n)\nSELECT\n  adjusted.*,\n  COALESCE(TRY_CAST(o.area_sort_order AS INTEGER), CASE WHEN adjusted.area_role = 'district_total' THEN 0 ELSE 9999 END) AS area_sort_order\nFROM adjusted\nLEFT JOIN export_area_order_rules o\n  ON o.is_active = 'TRUE'\n AND o.export_district_name = adjusted.output_export_district_name\n AND o.area_role = adjusted.area_role\n AND o.area_level = adjusted.area_level\n AND o.area_name_canonical = adjusted.area_name_canonical\nWHERE adjusted.area_role IN (%s)\n  AND adjusted.sex IN (%s)\n  AND adjusted.output_include_flag = 'TRUE'%s\n", profile_name, source_table, profile_name, mode, mode, mode, include_roles, include_sexes_sql, extra_filters)
}

message("============================================================")
message("42工程 将来推計CSV/RDS出力を開始")
message("INPUT_36_RUN_DIR: ", INPUT_36_RUN_DIR)
message("EXPORT_ROOT: ", run_root)
message("============================================================")

for (profile_name in names(profiles)) {
  prof <- profiles[[profile_name]]
  if (!isTRUE(prof$enabled)) next

  source_table <- prof$source_table
  if (is.null(source_table) || !table_exists(con, source_table)) stop("source_table が存在しません: ", source_table, call. = FALSE)

  include_rows <- EXPORT_INCLUDE_ROWS
  include_sexes <- prof$include_sexes %||% EXPORT_INCLUDE_SEXES_POPULATION
  columns <- unlist(prof$columns)
  output_formats <- EXPORT_OUTPUT_FORMATS
  mode <- EXPORT_KNOWN_AREA_CHANGE_MODE

  base_table <- paste0("export_base_", profile_name)
  DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", base_table))
  DBI::dbExecute(con, make_export_base_sql(source_table, profile_name, include_rows, include_sexes, mode))

  unresolved <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT '%s' AS profile_name, yyyy_mm, area_name_canonical, area_level, observed_district_name, known_change_classification FROM %s WHERE requires_export_decision = 'TRUE' AND (rule_id IS NULL OR rule_id = '')", profile_name, base_table))
  if (nrow(unresolved) > 0) {
    unresolved_log_n <- unresolved_log_n + 1L; unresolved_logs[[unresolved_log_n]] <- unresolved
    if (mode == "strict" && isTRUE(EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE)) {
      write_csv_utf8(unresolved, file.path(audit_dir, paste0("unresolved_", profile_name, ".csv")))
      stop("42工程: strict modeで未解決のexport判断対象があります: ", profile_name, call. = FALSE)
    }
  }

  applied <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT '%s' AS profile_name, rule_id, treatment_action, target_export_district_name, area_name_canonical, area_level, observed_district_name, known_change_classification, output_export_district_name, treatment_evidence, treatment_note FROM %s WHERE rule_id IS NOT NULL AND rule_id <> ''", profile_name, base_table))
  treatment_log_n <- treatment_log_n + 1L; treatment_logs[[treatment_log_n]] <- applied

  available_cols <- DBI::dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 0", base_table))
  required_cols <- vapply(columns, resolve_required_col, character(1))
  missing_cols <- setdiff(required_cols, names(available_cols))
  if (length(missing_cols) > 0) stop("profile ", profile_name, " のcolumnsに存在しない列があります: ", paste(missing_cols, collapse = ", "), call. = FALSE)

  districts <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT output_export_district_name AS export_district_name FROM %s WHERE output_export_district_name IS NOT NULL AND output_export_district_name <> '' ORDER BY output_export_district_name", base_table))

  for (i in seq_len(nrow(districts))) {
    d <- districts$export_district_name[i]
    slices <- get_output_slices(d)

    for (si in seq_len(nrow(slices))) {
      slice <- slices[si, , drop = FALSE]
      select_sql <- paste(vapply(columns, select_expr_for_col, character(1)), collapse = ", ")
      order_by_sql <- make_order_by_sql(columns)
      q <- sprintf("SELECT %s FROM %s WHERE output_export_district_name = %s AND (%s) ORDER BY %s", select_sql, base_table, sql_quote(d), slice$date_filter_sql[1], order_by_sql)
      df <- DBI::dbGetQuery(con, q)
      if (nrow(df) == 0) next

      area_folder <- make_area_folder_name(slice$output_order_no[1], d)
      base_name <- paste0(area_folder, "_", sprintf("%02d", as.integer(prof$file_no)), "_", prof$file_label)
      output_base_dir <- get_output_base_dir(run_root, slice, d)
      csv_dir <- file.path(output_base_dir, "csv")
      rds_dir <- file.path(output_base_dir, "rds")
      if ("csv" %in% output_formats) mkdir_p(csv_dir)
      if ("rds" %in% output_formats) mkdir_p(rds_dir)

      if ("csv" %in% output_formats) {
        csv_path <- file.path(csv_dir, paste0(base_name, ".csv"))
        write_csv_utf8(df, csv_path)
        manifest_n <- manifest_n + 1L
        manifest_rows[[manifest_n]] <- data.frame(
          profile_name = profile_name, export_file_label = prof$file_label, export_district_name = d,
          output_category = slice$output_category[1], output_subcategory = slice$output_subcategory[1], output_order_no = as.character(slice$output_order_no[1]),
          file_type = "csv", path = norm_path(csv_path), n_rows = nrow(df), n_cols = ncol(df), sha256 = sha256_file(csv_path),
          stringsAsFactors = FALSE
        )
      }

      if ("rds" %in% output_formats) {
        rds_path <- file.path(rds_dir, paste0(base_name, ".rds"))
        saveRDS(df, rds_path, compress = FALSE)
        manifest_n <- manifest_n + 1L
        manifest_rows[[manifest_n]] <- data.frame(
          profile_name = profile_name, export_file_label = prof$file_label, export_district_name = d,
          output_category = slice$output_category[1], output_subcategory = slice$output_subcategory[1], output_order_no = as.character(slice$output_order_no[1]),
          file_type = "rds", path = norm_path(rds_path), n_rows = nrow(df), n_cols = ncol(df), sha256 = sha256_file(rds_path),
          stringsAsFactors = FALSE
        )
      }
    }
  }
}

manifest <- if (length(manifest_rows) == 0) data.frame() else do.call(rbind, manifest_rows)
write_csv_utf8(manifest, file.path(audit_dir, "export_manifest.csv"))
if (length(treatment_logs) > 0) write_csv_utf8(do.call(rbind, treatment_logs), file.path(audit_dir, "export_area_treatment_applied.csv")) else write_csv_utf8(data.frame(), file.path(audit_dir, "export_area_treatment_applied.csv"))
if (length(unresolved_logs) > 0) write_csv_utf8(do.call(rbind, unresolved_logs), file.path(audit_dir, "export_area_treatment_unresolved.csv")) else write_csv_utf8(data.frame(), file.path(audit_dir, "export_area_treatment_unresolved.csv"))

try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
con <- NULL

process_manifest <- list(
  process = list(
    step_no = "42",
    step_name = "export_projection_area_csv_rds",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_36_run_dir = norm_path(INPUT_36_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    input_duckdb_sha256 = input_duckdb_sha256_before_export,
    output_dir = norm_path(run_root),
    status = "projection_exports_created"
  ),
  export_settings = list(
    export_yyyy_mm_from = EXPORT_YYYY_MM_FROM,
    export_months = EXPORT_MONTHS,
    export_target_districts = EXPORT_TARGET_DISTRICTS,
    export_target_methods = EXPORT_TARGET_METHODS,
    export_target_scenarios = EXPORT_TARGET_SCENARIOS,
    export_output_formats = EXPORT_OUTPUT_FORMATS,
    export_include_rows = EXPORT_INCLUDE_ROWS,
    export_include_sexes_population = EXPORT_INCLUDE_SEXES_POPULATION,
    export_include_sexes_indicators = EXPORT_INCLUDE_SEXES_INDICATORS,
    known_area_change_mode = EXPORT_KNOWN_AREA_CHANGE_MODE,
    stop_if_unresolved_area_change = EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE
  ),
  design = list(
    observed_export_step_41_unchanged = TRUE,
    projected_export_separated = TRUE,
    population_and_indicators_separated = TRUE,
    long_format_only = TRUE,
    wide_format_created = FALSE,
    method_and_scenario_columns_preserved = TRUE
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

message("============================================================")
message("42工程 完了")
message("exports: ", run_root)
message("files: ", nrow(manifest))
message("audit: ", audit_dir)
message("============================================================")
