# -*- coding: UTF-8 -*-
# 30_cache_normalized_excel_sheets.R
# v1.0: 20工程の非結合中間Excelを、31工程用のブック単位RDSキャッシュへ変換する。
#
# 工程番号:
#   20 = Excel内部構造の正規化 + 地区ごとの年月別シート化
#   30 = 20工程Excelの高速再読込用RDSキャッシュ作成
#   31 = RDSキャッシュから人口DuckDB候補を作成
#
# 目的:
#   20_normalize_excel_structure_by_area_date.R が作成した非結合中間Excelを読み、
#   各ブックの各YYYY-MMシートを character matrix としてRDS保存する。
#
# 重要:
#   - この工程では人口値の意味解釈・地域名判定・秘匿処理は行わない。
#   - 31工程が高速に再実行できるよう、Excel読込だけを分離する。
#   - RDSはシート単位ではなくブック単位で保存する。
#   - 20工程の出力Excelは編集しない。
#
# 入力:
#   data/normalized/20_excel_structure/<run_id>/
#
# 出力:
#   data/cache/30_excel_sheet_cache/<run_id>/
#     workbooks/*.rds
#     audit/input_workbook_inventory.csv
#     audit/input_sheet_manifest.csv
#     audit/workbook_cache_manifest.csv
#     audit/sheet_cache_manifest.csv
#     process_manifest.json

# =========================
# 設定
# =========================

DOWNLOAD_SCRIPT_NAME <- "00_download_町字別・年齢別人口表_浜松市.py"
NORMALIZE_RUN_DIR <- NULL

STOP_IF_INPUT_RUN_NOT_FOUND <- TRUE
STOP_IF_MANIFEST_MISSING <- TRUE
STOP_IF_READ_ERRORS <- FALSE
STOP_IF_NO_CACHE_CREATED <- TRUE

# 31工程で使う列だけ読む。地域名ヘッダーは11・12列、人口表本体も12列までで足りる。
EXTRACT_MAX_COL <- 12L

# RDSキャッシュ設定
RDS_CACHE_COMPRESS <- FALSE
CALCULATE_SOURCE_EXCEL_SHA256 <- FALSE

# デバッグ・進捗
DEBUG_MAX_WORKBOOKS <- NULL
DEBUG_MAX_SHEETS_PER_WORKBOOK <- NULL
DEBUG_TARGET_WORKBOOK_AREAS <- character(0)
PROGRESS_EVERY_WORKBOOKS <- 1L
VERBOSE_SHEET_PROGRESS <- TRUE

# =========================
# パッケージ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}

ensure_package("openxlsx")
ensure_package("digest")
ensure_package("jsonlite")

# =========================
# 共通ユーティリティ
# =========================

get_script_path <- function() {
  cmd <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd, value = TRUE)
  if (length(file_arg) > 0) return(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/", mustWork = FALSE))

  frames <- sys.frames()
  for (i in rev(seq_along(frames))) {
    if (!is.null(frames[[i]]$ofile)) return(normalizePath(frames[[i]]$ofile, winslash = "/", mustWork = FALSE))
  }
  NA_character_
}

SCRIPT_PATH <- get_script_path()
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

parent_chain <- function(path, max_depth = 8L) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  out <- path
  cur <- path
  for (i in seq_len(max_depth)) {
    nxt <- dirname(cur)
    if (identical(nxt, cur)) break
    out <- c(out, nxt)
    cur <- nxt
  }
  unique(out)
}

has_download_script <- function(root) {
  file.exists(file.path(root, DOWNLOAD_SCRIPT_NAME))
}

has_normalized_root <- function(root) {
  dir.exists(file.path(root, "data", "normalized", "20_excel_structure"))
}

find_project_root <- function() {
  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates <- candidates[vapply(candidates, has_download_script, logical(1))]
  if (length(candidates) > 0) return(candidates[1])

  candidates2 <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates2 <- candidates2[vapply(candidates2, has_normalized_root, logical(1))]
  if (length(candidates2) > 0) return(candidates2[1])

  search_roots <- unique(c(SCRIPT_DIR, getwd()))
  found <- character(0)
  for (sr in search_roots) {
    if (!dir.exists(sr)) next
    x <- list.files(sr, pattern = paste0("^", DOWNLOAD_SCRIPT_NAME, "$"), recursive = TRUE, full.names = TRUE)
    found <- c(found, x)
  }
  found <- unique(normalizePath(found, winslash = "/", mustWork = FALSE))
  if (length(found) > 0) return(dirname(found[1]))

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "このRスクリプトは ", DOWNLOAD_SCRIPT_NAME, " と同じ階層、またはプロジェクト配下から実行してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

PROJECT_ROOT <- find_project_root()
DATA_ROOT <- file.path(PROJECT_ROOT, "data")
NORMALIZED_ROOT <- file.path(DATA_ROOT, "normalized")
NORMALIZE_ROOT <- file.path(NORMALIZED_ROOT, "20_excel_structure")
CACHE_ROOT <- file.path(DATA_ROOT, "cache", "30_excel_sheet_cache")

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

rel_path <- function(path, base) {
  path <- norm_path(path)
  base <- sub("/$", "", norm_path(base))
  prefix <- paste0(base, "/")
  if (startsWith(path, prefix)) return(substring(path, nchar(prefix) + 1L))
  path
}

empty_df <- function(cols) {
  as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)
}

safe_rbind <- function(x, cols) {
  x <- x[!vapply(x, is.null, logical(1))]
  if (length(x) == 0) return(empty_df(cols))
  x <- lapply(x, function(df) {
    missing <- setdiff(cols, names(df))
    for (m in missing) df[[m]] <- NA_character_
    df[, cols, drop = FALSE]
  })
  out <- do.call(rbind, x)
  rownames(out) <- NULL
  out
}

read_csv_safe <- function(path) {
  if (!file.exists(path)) return(data.frame())
  try_read <- function(enc) {
    tryCatch(
      read.csv(path, stringsAsFactors = FALSE, fileEncoding = enc, check.names = FALSE, colClasses = "character"),
      error = function(e) NULL
    )
  }
  x <- try_read("UTF-8-BOM")
  if (!is.null(x)) return(x)
  x <- try_read("UTF-8")
  if (!is.null(x)) return(x)
  x <- try_read("CP932")
  if (!is.null(x)) return(x)
  stop(sprintf("CSVを読み込めませんでした: %s", path), call. = FALSE)
}

write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, open = "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = {
    try(close(con), silent = TRUE)
  })
  if (!ok || !file.exists(tmp)) stop("CSV一時ファイルの作成に失敗しました: ", tmp, call. = FALSE)
  size <- file.info(tmp)$size
  bytes <- if (!is.na(size) && size > 0) readBin(tmp, what = "raw", n = size) else raw(0)
  out <- file(path, open = "wb")
  tryCatch({
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = {
    try(close(out), silent = TRUE)
    try(unlink(tmp), silent = TRUE)
  })
  invisible(path)
}

write_json_pretty <- function(x, path) {
  mkdir_p(dirname(path))
  jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
}

write_text_utf8 <- function(lines, path) {
  mkdir_p(dirname(path))
  con <- file(path, open = "w", encoding = "UTF-8")
  tryCatch({
    writeLines(lines, con, useBytes = TRUE)
  }, finally = {
    try(close(con), silent = TRUE)
  })
  invisible(path)
}

sha256_file <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

script_sha256 <- function(path) {
  if (is.na(path) || !file.exists(path)) return(NA_character_)
  sha256_file(path)
}

sanitize_filename_part <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.(xls|xlsx)$", "", x, ignore.case = TRUE, perl = TRUE)
  x <- gsub("[\\\\/:*?\"<>|]", "_", x, perl = TRUE)
  x <- gsub("[[:space:]　]+", "", x, perl = TRUE)
  ifelse(is.na(x) | x == "", "unnamed", x)
}

latest_normalize_run_dir <- function(normalize_root) {
  if (!dir.exists(normalize_root)) {
    if (STOP_IF_INPUT_RUN_NOT_FOUND) stop(sprintf("NORMALIZE_ROOT が存在しません: %s", normalize_root), call. = FALSE)
    return(NA_character_)
  }
  required_files <- c("process_manifest.json", file.path("audit", "output_workbook_manifest.csv"), file.path("audit", "output_sheet_manifest.csv"))
  candidates <- list.dirs(normalize_root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) {
    if (STOP_IF_INPUT_RUN_NOT_FOUND) stop("完了済みの20工程runが見つかりません。先に20工程を正常完了させてください。", call. = FALSE)
    return(NA_character_)
  }
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

load_population_workbook <- function(wb_path) {
  openxlsx::loadWorkbook(wb_path)
}

read_population_sheet <- function(wb_obj, sheet_name) {
  dat <- openxlsx::read.xlsx(
    xlsxFile = wb_obj,
    sheet = sheet_name,
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE,
    cols = seq_len(EXTRACT_MAX_COL)
  )
  mat <- as.matrix(dat)
  storage.mode(mat) <- "character"
  mat
}

file_info_value <- function(path, field) {
  if (!file.exists(path)) return(NA_character_)
  x <- file.info(path)[[field]]
  if (inherits(x, "POSIXt")) return(format(x, "%Y-%m-%dT%H:%M:%S%z"))
  as.character(x)
}

# =========================
# 実行開始
# =========================

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_root <- file.path(CACHE_ROOT, run_id)
workbooks_dir <- file.path(run_root, "workbooks")
audit_dir <- file.path(run_root, "audit")
mkdir_p(workbooks_dir)
mkdir_p(audit_dir)

if (is.null(NORMALIZE_RUN_DIR)) {
  NORMALIZE_RUN_DIR <- latest_normalize_run_dir(NORMALIZE_ROOT)
} else {
  if (!file.exists(NORMALIZE_RUN_DIR)) NORMALIZE_RUN_DIR <- file.path(PROJECT_ROOT, NORMALIZE_RUN_DIR)
  NORMALIZE_RUN_DIR <- norm_path(NORMALIZE_RUN_DIR)
}

if (STOP_IF_INPUT_RUN_NOT_FOUND && (is.na(NORMALIZE_RUN_DIR) || !dir.exists(NORMALIZE_RUN_DIR))) {
  stop("20工程runが見つかりません。", call. = FALSE)
}

message("検出したプロジェクトルート: ", PROJECT_ROOT)
message("入力20工程run: ", NORMALIZE_RUN_DIR)
message("30工程RDSキャッシュ出力先: ", run_root)

workbook_manifest_path <- file.path(NORMALIZE_RUN_DIR, "audit", "output_workbook_manifest.csv")
sheet_manifest_path <- file.path(NORMALIZE_RUN_DIR, "audit", "output_sheet_manifest.csv")

if (STOP_IF_MANIFEST_MISSING && !file.exists(workbook_manifest_path)) stop("output_workbook_manifest.csv が見つかりません: ", workbook_manifest_path, call. = FALSE)
if (STOP_IF_MANIFEST_MISSING && !file.exists(sheet_manifest_path)) stop("output_sheet_manifest.csv が見つかりません: ", sheet_manifest_path, call. = FALSE)

workbook_manifest <- read_csv_safe(workbook_manifest_path)
sheet_manifest <- read_csv_safe(sheet_manifest_path)

required_wb_cols <- c("area_name", "output_category", "output_subcategory", "output_workbook", "output_rel_path")
missing_wb_cols <- setdiff(required_wb_cols, names(workbook_manifest))
if (length(missing_wb_cols) > 0) stop("output_workbook_manifest.csv の列が不足しています: ", paste(missing_wb_cols, collapse = ", "), call. = FALSE)

required_sheet_cols <- c("output_workbook", "output_sheet")
missing_sheet_cols <- setdiff(required_sheet_cols, names(sheet_manifest))
if (length(missing_sheet_cols) > 0) stop("output_sheet_manifest.csv の列が不足しています: ", paste(missing_sheet_cols, collapse = ", "), call. = FALSE)

workbook_manifest$current_output_abs_path <- norm_path(file.path(NORMALIZE_RUN_DIR, workbook_manifest$output_rel_path))
workbook_manifest$file_exists <- file.exists(workbook_manifest$current_output_abs_path)

if (length(DEBUG_TARGET_WORKBOOK_AREAS) > 0) {
  workbook_manifest <- workbook_manifest[workbook_manifest$area_name %in% DEBUG_TARGET_WORKBOOK_AREAS, , drop = FALSE]
}
if (!is.null(DEBUG_MAX_WORKBOOKS)) {
  workbook_manifest <- utils::head(workbook_manifest, DEBUG_MAX_WORKBOOKS)
}

sheet_manifest <- sheet_manifest[grepl("^[0-9]{4}-(04|10)$", sheet_manifest$output_sheet), , drop = FALSE]
sheet_manifest <- sheet_manifest[sheet_manifest$output_workbook %in% workbook_manifest$output_workbook, , drop = FALSE]
sheets_by_workbook <- split(sheet_manifest, sheet_manifest$output_workbook)

write_csv_utf8(workbook_manifest, file.path(audit_dir, "input_workbook_inventory.csv"))
write_csv_utf8(sheet_manifest, file.path(audit_dir, "input_sheet_manifest.csv"))

workbook_rows <- list()
sheet_rows <- list()
parse_errors <- list()
wb_n <- 0L
sheet_n <- 0L
err_n <- 0L

for (i in seq_len(nrow(workbook_manifest))) {
  if (i %% PROGRESS_EVERY_WORKBOOKS == 0L || i == 1L || i == nrow(workbook_manifest)) {
    message(sprintf("30工程 RDSキャッシュ作成中: workbook %d / %d", i, nrow(workbook_manifest)))
  }

  wb_row <- workbook_manifest[i, , drop = FALSE]
  wb_path <- wb_row$current_output_abs_path
  output_workbook <- wb_row$output_workbook
  sm_wb <- sheets_by_workbook[[output_workbook]]

  if (!isTRUE(as.logical(wb_row$file_exists)) && !file.exists(wb_path)) {
    err_n <- err_n + 1L
    parse_errors[[err_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "workbook_not_found", error_message = wb_path, stringsAsFactors = FALSE)
    next
  }

  if (is.null(sm_wb) || nrow(sm_wb) == 0) {
    err_n <- err_n + 1L
    parse_errors[[err_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "no_sheet_manifest_rows", error_message = "output_sheet_manifest.csv に対象YYYY-MMシートがありません。", stringsAsFactors = FALSE)
    next
  }

  sm_wb <- sm_wb[order(sm_wb$output_sheet), , drop = FALSE]
  if (!is.null(DEBUG_MAX_SHEETS_PER_WORKBOOK)) sm_wb <- utils::head(sm_wb, DEBUG_MAX_SHEETS_PER_WORKBOOK)

  rds_name <- sprintf("%03d_%s.rds", i, sanitize_filename_part(output_workbook))
  rds_path <- file.path(workbooks_dir, rds_name)
  rds_rel_path <- rel_path(rds_path, run_root)

  wb_load_t0 <- proc.time()[["elapsed"]]
  wb_obj <- tryCatch(load_population_workbook(wb_path), error = function(e) e)
  wb_load_elapsed <- proc.time()[["elapsed"]] - wb_load_t0

  source_size <- file_info_value(wb_path, "size")
  source_mtime <- file_info_value(wb_path, "mtime")
  source_sha256 <- if (isTRUE(CALCULATE_SOURCE_EXCEL_SHA256)) sha256_file(wb_path) else NA_character_

  if (inherits(wb_obj, "error")) {
    err_n <- err_n + 1L
    parse_errors[[err_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "workbook_load_failed", error_message = conditionMessage(wb_obj), stringsAsFactors = FALSE)
    wb_n <- wb_n + 1L
    workbook_rows[[wb_n]] <- data.frame(
      output_workbook = output_workbook,
      source_excel_abs_path = wb_path,
      source_excel_size = source_size,
      source_excel_mtime = source_mtime,
      source_excel_sha256 = source_sha256,
      cache_workbook_rds_rel_path = rds_rel_path,
      cache_workbook_rds_abs_path = norm_path(rds_path),
      n_sheets_expected = as.character(nrow(sm_wb)),
      n_sheets_cached = "0",
      workbook_load_elapsed_sec = as.character(wb_load_elapsed),
      cache_status = "workbook_load_failed",
      error_message = conditionMessage(wb_obj),
      stringsAsFactors = FALSE
    )
    message(sprintf("  workbook load failed: %s | %s", output_workbook, conditionMessage(wb_obj)))
    next
  }

  if (isTRUE(VERBOSE_SHEET_PROGRESS)) {
    message(sprintf("  workbook loaded: %s | sheets=%d | elapsed=%.2f sec", output_workbook, nrow(sm_wb), wb_load_elapsed))
  }

  cached_sheets <- list()
  cached_n <- 0L

  for (si in seq_len(nrow(sm_wb))) {
    sh <- sm_wb$output_sheet[si]
    if (isTRUE(VERBOSE_SHEET_PROGRESS)) message(sprintf("  sheet cache start: workbook=%s | sheet=%s | %d/%d", output_workbook, sh, si, nrow(sm_wb)))
    t0 <- proc.time()[["elapsed"]]
    dat <- tryCatch(read_population_sheet(wb_obj, sh), error = function(e) e)
    read_elapsed <- proc.time()[["elapsed"]] - t0

    if (inherits(dat, "error")) {
      err_n <- err_n + 1L
      parse_errors[[err_n]] <- data.frame(output_workbook = output_workbook, output_sheet = sh, error_type = "read_sheet_failed", error_message = conditionMessage(dat), stringsAsFactors = FALSE)
      sheet_n <- sheet_n + 1L
      sheet_rows[[sheet_n]] <- data.frame(
        output_workbook = output_workbook,
        output_sheet = sh,
        source_rel_path = if ("source_rel_path" %in% names(sm_wb)) sm_wb$source_rel_path[si] else NA_character_,
        cache_workbook_rds_rel_path = rds_rel_path,
        rows = NA_character_,
        cols = NA_character_,
        read_elapsed_sec = as.character(read_elapsed),
        read_status = "read_sheet_failed",
        error_message = conditionMessage(dat),
        stringsAsFactors = FALSE
      )
      message(sprintf("  sheet cache failed: workbook=%s | sheet=%s | %s", output_workbook, sh, conditionMessage(dat)))
      next
    }

    cached_sheets[[sh]] <- dat
    cached_n <- cached_n + 1L
    sheet_n <- sheet_n + 1L
    sheet_rows[[sheet_n]] <- data.frame(
      output_workbook = output_workbook,
      output_sheet = sh,
      source_rel_path = if ("source_rel_path" %in% names(sm_wb)) sm_wb$source_rel_path[si] else NA_character_,
      cache_workbook_rds_rel_path = rds_rel_path,
      rows = as.character(nrow(dat)),
      cols = as.character(ncol(dat)),
      read_elapsed_sec = as.character(read_elapsed),
      read_status = "cached",
      error_message = NA_character_,
      stringsAsFactors = FALSE
    )
    if (isTRUE(VERBOSE_SHEET_PROGRESS)) {
      message(sprintf("  sheet cached: workbook=%s | sheet=%s | rows=%d | cols=%d | read=%.2f sec", output_workbook, sh, nrow(dat), ncol(dat), read_elapsed))
    }
  }

  cache_obj <- list(
    cache_format = "workbook_rds_character_matrix_list_v1",
    output_workbook = output_workbook,
    output_workbook_row = wb_row,
    source_excel_abs_path = wb_path,
    source_excel_size = source_size,
    source_excel_mtime = source_mtime,
    source_excel_sha256 = source_sha256,
    cached_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    sheets = cached_sheets
  )

  save_ok <- TRUE
  save_error <- NA_character_
  tryCatch({
    saveRDS(cache_obj, rds_path, compress = RDS_CACHE_COMPRESS)
  }, error = function(e) {
    save_ok <<- FALSE
    save_error <<- conditionMessage(e)
  })

  wb_n <- wb_n + 1L
  workbook_rows[[wb_n]] <- data.frame(
    output_workbook = output_workbook,
    source_excel_abs_path = wb_path,
    source_excel_size = source_size,
    source_excel_mtime = source_mtime,
    source_excel_sha256 = source_sha256,
    cache_workbook_rds_rel_path = rds_rel_path,
    cache_workbook_rds_abs_path = norm_path(rds_path),
    n_sheets_expected = as.character(nrow(sm_wb)),
    n_sheets_cached = as.character(cached_n),
    workbook_load_elapsed_sec = as.character(wb_load_elapsed),
    cache_status = if (save_ok) "cached" else "save_rds_failed",
    error_message = save_error,
    stringsAsFactors = FALSE
  )

  if (!save_ok) {
    err_n <- err_n + 1L
    parse_errors[[err_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "save_rds_failed", error_message = save_error, stringsAsFactors = FALSE)
  }

  rm(wb_obj, cache_obj, cached_sheets)
  invisible(gc(FALSE))
}

workbook_cache_cols <- c(
  "output_workbook", "source_excel_abs_path", "source_excel_size", "source_excel_mtime", "source_excel_sha256",
  "cache_workbook_rds_rel_path", "cache_workbook_rds_abs_path", "n_sheets_expected", "n_sheets_cached",
  "workbook_load_elapsed_sec", "cache_status", "error_message"
)
sheet_cache_cols <- c(
  "output_workbook", "output_sheet", "source_rel_path", "cache_workbook_rds_rel_path",
  "rows", "cols", "read_elapsed_sec", "read_status", "error_message"
)
parse_error_cols <- c("output_workbook", "output_sheet", "error_type", "error_message")

workbook_cache_manifest <- safe_rbind(workbook_rows, workbook_cache_cols)
sheet_cache_manifest <- safe_rbind(sheet_rows, sheet_cache_cols)
parse_errors_df <- safe_rbind(parse_errors, parse_error_cols)

write_csv_utf8(workbook_cache_manifest, file.path(audit_dir, "workbook_cache_manifest.csv"))
write_csv_utf8(sheet_cache_manifest, file.path(audit_dir, "sheet_cache_manifest.csv"))
write_csv_utf8(parse_errors_df, file.path(audit_dir, "parse_errors.csv"))

validation_summary <- data.frame(
  item = c("input_workbooks", "cached_workbooks", "input_sheets", "cached_sheets", "parse_errors"),
  count = as.character(c(
    nrow(workbook_manifest),
    sum(workbook_cache_manifest$cache_status == "cached", na.rm = TRUE),
    nrow(sheet_manifest),
    sum(sheet_cache_manifest$read_status == "cached", na.rm = TRUE),
    nrow(parse_errors_df)
  )),
  stringsAsFactors = FALSE
)
write_csv_utf8(validation_summary, file.path(audit_dir, "validation_summary.csv"))

if (STOP_IF_READ_ERRORS && nrow(parse_errors_df) > 0) stop("30工程: parse_errors.csv に読み込みエラーがあります。", call. = FALSE)
if (STOP_IF_NO_CACHE_CREATED && sum(workbook_cache_manifest$cache_status == "cached", na.rm = TRUE) == 0) stop("30工程: RDSキャッシュが1件も作成されませんでした。", call. = FALSE)

process_manifest <- list(
  process = list(
    step_no = "30",
    step_name = "cache_normalized_excel_sheets",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_20_run_dir = norm_path(NORMALIZE_RUN_DIR),
    input_20_process_manifest = norm_path(file.path(NORMALIZE_RUN_DIR, "process_manifest.json")),
    input_20_process_manifest_sha256 = sha256_file(file.path(NORMALIZE_RUN_DIR, "process_manifest.json")),
    output_cache_run_dir = norm_path(run_root),
    status = "rds_cache_created"
  ),
  cache_design = list(
    cache_format = "one RDS per workbook; each RDS contains named list of YYYY-MM sheets as character matrix",
    extract_max_col = EXTRACT_MAX_COL,
    rds_compress = RDS_CACHE_COMPRESS,
    source_excel_sha256_calculated = CALCULATE_SOURCE_EXCEL_SHA256
  ),
  outputs = list(
    workbooks_dir = norm_path(workbooks_dir),
    audit_dir = norm_path(audit_dir),
    workbook_cache_manifest = norm_path(file.path(audit_dir, "workbook_cache_manifest.csv")),
    sheet_cache_manifest = norm_path(file.path(audit_dir, "sheet_cache_manifest.csv"))
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

readme <- c(
  "30工程: cache_normalized_excel_sheets",
  "",
  "この工程は、20工程の非結合中間Excelを読み、31工程用のRDSキャッシュを作成します。",
  "人口値の解釈、地域名判定、秘匿処理、DuckDB作成は行いません。",
  "",
  "RDS構造:",
  "  1ブックにつき1つのRDSを作成します。",
  "  RDS内の sheets は、YYYY-MM を名前に持つ character matrix のlistです。",
  "  小さいRDSを大量に作らず、Windows上のファイルI/O負荷を抑えます。",
  "",
  "31工程:",
  "  31_build_population_duckdb_from_cache.R は、この工程の latest cache run を読みます。",
  "  20工程Excelが変わった場合は、この30工程を再実行してください。",
  "",
  "主な確認先:",
  "  audit/workbook_cache_manifest.csv",
  "  audit/sheet_cache_manifest.csv",
  "  audit/parse_errors.csv"
)
write_text_utf8(readme, file.path(run_root, "README_30_cache_normalized_excel_sheets.txt"))

message("============================================================")
message("30工程 完了")
message("RDS cache run: ", run_root)
message("cached workbooks: ", sum(workbook_cache_manifest$cache_status == "cached", na.rm = TRUE), " / ", nrow(workbook_manifest))
message("cached sheets: ", sum(sheet_cache_manifest$read_status == "cached", na.rm = TRUE), " / ", nrow(sheet_manifest))
message("parse errors: ", nrow(parse_errors_df))
message("audit: ", audit_dir)
message("============================================================")
