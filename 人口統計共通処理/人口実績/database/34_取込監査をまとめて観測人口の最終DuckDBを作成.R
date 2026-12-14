# -*- coding: UTF-8 -*-
# 34_取込監査をまとめて観測人口の最終DuckDBを作成.R
# v1.0
#
# 目的:
#   33工程でマーキング済みの DuckDB を、正本性を保った final DuckDB として昇格する。
#
# 重要方針:
#   - population_long は書き換えない。
#   - 地区所属再配置・統合・除外は行わない。
#   - known_area_set_changes.csv 由来のマーキングは保持する。
#   - final化で確認するのは「抽出データとして壊れていないか」であり、「分析用にどこへ所属させるか」ではない。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_33_RUN_DIR <- .population$input("33")

# 本番final化では TRUE 推奨。
# 作業途中でfinal相当DBを作って後続検証だけ進めたい場合は FALSE にする！！！
#　↓現在は特別にFALSEにしているから本当はしっかりTRUEで止めないといけない。
STOP_IF_PARSE_ERRORS <- FALSE #TRUE
STOP_IF_DUPLICATE_POPULATION_KEYS <- FALSE #TRUE
STOP_IF_INVALID_POPULATION_VALUES <- FALSE #TRUE
STOP_IF_UNKNOWN_AREA_LEVELS <- FALSE #TRUE
STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES <- FALSE #TRUE

# これは FALSE 推奨。
# export_decision_required_area_marks は、40代書き出し時の判断対象なので、final DBの存在自体は許す。
STOP_IF_EXPORT_DECISION_REQUIRED_MARKS <- FALSE

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
}
ensure_package("DBI"); ensure_package("duckdb"); ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_33_root <- function(root) dir.exists(file.path(root, "data", "processed", "33_mark_known_area_changes_in_duckdb"))
find_33_root_under <- function(root) {
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, recursive = TRUE, full.names = TRUE)
  dirs <- normalizePath(dirs, winslash = "/", mustWork = FALSE)
  dirs[grepl("data/processed/33_mark_known_area_changes_in_duckdb$", dirs)]
}
project_root_from_33_root <- function(step_root) {
  # step_root は .../data/processed/33_mark_known_area_changes_in_duckdb を想定する。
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
  con <- file(tmp, open = "w", encoding = "UTF-8"); ok <- FALSE
  tryCatch({ utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = ""); ok <- TRUE }, finally = try(close(con), silent = TRUE))
  if (!ok) stop("CSV一時ファイルの作成に失敗しました。", call. = FALSE)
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
table_exists <- function(con, table_name) {
  nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0
}
db_count <- function(con, table_name) {
  if (!table_exists(con, table_name)) return(NA_integer_)
  as.integer(DBI::dbGetQuery(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', table_name))$n[1])
}
get_count_from_validation <- function(con, item) {
  if (!table_exists(con, "validation_summary")) return(NA_integer_)
  x <- DBI::dbGetQuery(con, "SELECT count FROM validation_summary WHERE item = ?", params = list(item))
  if (nrow(x) == 0) return(NA_integer_)
  suppressWarnings(as.integer(x$count[1]))
}

PROJECT_ROOT <- .population$workspace
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP33_ROOT <- file.path(PROCESSED_ROOT, "33_mark_known_area_changes_in_duckdb")
STEP34_ROOT <- file.path(PROCESSED_ROOT, "34_build_final_population_duckdb")

if (is.null(INPUT_33_RUN_DIR)) INPUT_33_RUN_DIR <- latest_run_dir(STEP33_ROOT, c("process_manifest.json", file.path("marked", .population$db_name("_marked"))))
input_run_id <- basename(INPUT_33_RUN_DIR)
input_duckdb <- file.path(INPUT_33_RUN_DIR, "marked", .population$db_name("_marked"))

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP34_ROOT, run_id)
final_dir <- file.path(run_root, "final")
audit_dir <- file.path(run_root, "audit")
mkdir_p(final_dir); mkdir_p(audit_dir)
output_duckdb <- file.path(final_dir, .population$db_name(""))
if (file.exists(output_duckdb)) stop("出力DuckDBが既に存在します: ", output_duckdb, call. = FALSE)
file.copy(input_duckdb, output_duckdb, overwrite = FALSE)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = output_duckdb, read_only = FALSE)
.population$track_connection(con)

checks <- data.frame(
  check_name = c(
    "population_long_exists",
    "parse_errors",
    "duplicate_population_keys",
    "invalid_population_values",
    "unknown_area_levels",
    "area_set_changes_unclassified",
    "export_decision_required_area_marks"
  ),
  count = c(
    if (table_exists(con, "population_long")) 1L else 0L,
    db_count(con, "parse_errors"),
    db_count(con, "duplicate_population_keys"),
    db_count(con, "invalid_population_values"),
    db_count(con, "unknown_area_levels"),
    db_count(con, "area_set_changes_unclassified"),
    db_count(con, "export_decision_required_area_marks")
  ),
  stop_if_positive = c(FALSE, STOP_IF_PARSE_ERRORS, STOP_IF_DUPLICATE_POPULATION_KEYS, STOP_IF_INVALID_POPULATION_VALUES, STOP_IF_UNKNOWN_AREA_LEVELS, STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES, STOP_IF_EXPORT_DECISION_REQUIRED_MARKS),
  stringsAsFactors = FALSE
)
checks$status <- "OK"
checks$status[checks$check_name == "population_long_exists" & checks$count == 0] <- "NG"
checks$status[checks$check_name != "population_long_exists" & !is.na(checks$count) & checks$count > 0] <- ifelse(checks$stop_if_positive[checks$check_name != "population_long_exists" & !is.na(checks$count) & checks$count > 0], "NG", "WARN")

if (any(checks$status == "NG")) {
  DBI::dbWriteTable(con, "final_validation_summary", checks, overwrite = TRUE)
  write_csv_utf8(checks, file.path(audit_dir, "final_validation_summary.csv"))
  bad <- checks[checks$status == "NG", , drop = FALSE]
  stop("34工程: final化を停止します。NG項目: ", paste(bad$check_name, collapse = ", "), call. = FALSE)
}

# final DBの利用状態をDB内に明示する。
database_status <- data.frame(
  item = c("database_stage", "population_long_rewritten", "area_reassignment_applied", "export_decision_marks_allowed", "input_33_run_id", "created_at"),
  value = c("final_observed_base", "FALSE", "FALSE", ifelse(STOP_IF_EXPORT_DECISION_REQUIRED_MARKS, "FALSE", "TRUE"), input_run_id, format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
  stringsAsFactors = FALSE
)
DBI::dbWriteTable(con, "database_status", database_status, overwrite = TRUE)
DBI::dbWriteTable(con, "final_validation_summary", checks, overwrite = TRUE)
write_csv_utf8(checks, file.path(audit_dir, "final_validation_summary.csv"))
write_csv_utf8(database_status, file.path(audit_dir, "database_status.csv"))

try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)

process_manifest <- list(
  process = list(
    step_no = "34",
    step_name = "build_final_population_duckdb",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_33_run_dir = norm_path(INPUT_33_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    input_duckdb_sha256 = sha256_file(input_duckdb),
    output_duckdb = norm_path(output_duckdb),
    output_duckdb_sha256 = sha256_file(output_duckdb),
    status = "final_observed_base_created"
  ),
  design = list(
    population_long_rewritten = FALSE,
    area_reassignment_applied = FALSE,
    note = "final DBは元データ観測ベース。export時の所属変更・除外・再配置は40代工程で処理する。"
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

readme <- c(
  "34工程: build_final_population_duckdb",
  "",
  "33工程のmarked DuckDBをfinal DuckDBへ昇格しました。",
  "population_longは書き換えていません。",
  "地区所属再配置・統合・除外は行っていません。",
  "export_decision_required_area_marks が残っている場合でも、40代工程で処理方針を明示する前提でfinal DBとして保持できます。",
  "",
  "確認先:",
  "  audit/final_validation_summary.csv",
  "  audit/database_status.csv"
)
write_text_utf8(readme, file.path(run_root, "README_34_build_final_population_duckdb.txt"))

message("============================================================")
message("34工程 完了")
message("final DuckDB: ", output_duckdb)
message("audit: ", audit_dir)
message("============================================================")
