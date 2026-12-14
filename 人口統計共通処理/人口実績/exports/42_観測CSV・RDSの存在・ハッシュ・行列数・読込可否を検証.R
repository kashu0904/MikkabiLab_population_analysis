# -*- coding: UTF-8 -*-
# 42_観測CSV・RDSの存在・ハッシュ・行列数・読込可否を検証.R
# v1.0
#
# 目的:
#   41工程で書き出したCSV/RDSを再読込し、manifest上の行数・列数・sha256・存在確認を行う。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_41_RUN_DIR <- .population$input("41")
STOP_IF_VALIDATION_FAILED <- TRUE

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
}
ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_41_root <- function(root) dir.exists(file.path(root, "data", "exports", "41_area_csv_rds"))
find_41_root_under <- function(root) {
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, recursive = TRUE, full.names = TRUE)
  dirs <- normalizePath(dirs, winslash = "/", mustWork = FALSE)
  dirs[grepl("data/exports/41_area_csv_rds$", dirs)]
}
project_root_from_41_root <- function(step_root) {
  # step_root は .../data/exports/41_area_csv_rds を想定する。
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
read_csv_safe <- function(path) {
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

PROJECT_ROOT <- .population$workspace
EXPORT_ROOT <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")
STEP42_ROOT <- file.path(PROJECT_ROOT, "data", "exports", "42_validate_export_files")
if (is.null(INPUT_41_RUN_DIR)) INPUT_41_RUN_DIR <- latest_run_dir(EXPORT_ROOT, c("process_manifest.json", file.path("audit", "export_manifest.csv")))
input_run_id <- basename(INPUT_41_RUN_DIR)
manifest_path <- file.path(INPUT_41_RUN_DIR, "audit", "export_manifest.csv")
manifest <- read_csv_safe(manifest_path)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP42_ROOT, run_id)
audit_dir <- file.path(run_root, "audit")
mkdir_p(audit_dir)

validate_one <- function(row) {
  path <- row$path
  exists <- file.exists(path)
  actual_sha <- if (exists) sha256_file(path) else ""
  actual_rows <- NA_integer_; actual_cols <- NA_integer_; read_status <- "not_read"
  if (exists) {
    if (row$file_type == "csv") {
      x <- tryCatch(read_csv_safe(path), error = function(e) e)
      if (inherits(x, "error")) read_status <- paste0("read_error: ", conditionMessage(x)) else { actual_rows <- nrow(x); actual_cols <- ncol(x); read_status <- "read_ok" }
    } else if (row$file_type == "rds") {
      x <- tryCatch(readRDS(path), error = function(e) e)
      if (inherits(x, "error")) read_status <- paste0("read_error: ", conditionMessage(x)) else { actual_rows <- nrow(x); actual_cols <- ncol(x); read_status <- "read_ok" }
    }
  }
  expected_rows <- suppressWarnings(as.integer(row$n_rows)); expected_cols <- suppressWarnings(as.integer(row$n_cols))
  status <- if (!exists) "NG_missing_file" else if (!identical(actual_sha, row$sha256)) "NG_sha256_mismatch" else if (!is.na(expected_rows) && !is.na(actual_rows) && expected_rows != actual_rows) "NG_row_mismatch" else if (!is.na(expected_cols) && !is.na(actual_cols) && expected_cols != actual_cols) "NG_col_mismatch" else if (read_status != "read_ok") "NG_read_error" else "OK"
  data.frame(profile_name = row$profile_name, export_district_name = row$export_district_name, file_type = row$file_type, path = path, expected_rows = row$n_rows, actual_rows = as.character(actual_rows), expected_cols = row$n_cols, actual_cols = as.character(actual_cols), expected_sha256 = row$sha256, actual_sha256 = actual_sha, read_status = read_status, status = status, stringsAsFactors = FALSE)
}
rows <- vector("list", nrow(manifest))
for (i in seq_len(nrow(manifest))) rows[[i]] <- validate_one(manifest[i, , drop = FALSE])
validation <- if (length(rows) == 0) data.frame() else do.call(rbind, rows)
write_csv_utf8(validation, file.path(audit_dir, "export_file_validation.csv"))
summary <- data.frame(status = names(table(validation$status)), count = as.character(as.integer(table(validation$status))), stringsAsFactors = FALSE)
write_csv_utf8(summary, file.path(audit_dir, "export_file_validation_summary.csv"))

if (STOP_IF_VALIDATION_FAILED && any(validation$status != "OK")) {
  stop("42工程: 書き出し検証でNGがあります。audit/export_file_validation.csv を確認してください。", call. = FALSE)
}

write_json_pretty(list(process = list(step_no = "42", step_name = "validate_export_files", run_id = run_id, executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), project_root = norm_path(PROJECT_ROOT), script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_, script_sha256 = script_sha256(SCRIPT_PATH), input_41_run_dir = norm_path(INPUT_41_RUN_DIR), status = "export_files_validated")), file.path(run_root, "process_manifest.json"))

message("============================================================")
message("42工程 完了")
message("validation: ", file.path(audit_dir, "export_file_validation.csv"))
message("============================================================")
