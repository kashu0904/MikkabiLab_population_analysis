# -*- coding: UTF-8 -*-
# 32_prepare_known_area_set_changes_review.R
#
# 目的:
#   31工程が出力した audit/area_set_changes_unclassified.csv から、
#   目視確認・既知変遷登録用のドラフトCSVを作る補助スクリプト。
#
# 入力:
#   data/processed/31_build_population_duckdb/<latest_run>/audit/area_set_changes_unclassified.csv
#
# 出力:
#   data/metadata/known_area_set_changes_draft_from_<run_id>.csv
#   data/metadata/known_area_set_changes.csv が無ければ、空の管理表も作成する。
#
# 運用:
#   1) 31_build_population_duckdb_from_cache.R を実行する。
#   2) 本スクリプトを実行する。
#   3) data/metadata/known_area_set_changes_draft_from_<run_id>.csv を開く。
#   4) 目視確認した行だけ classification / action / note 等を記入する。
#   5) 確定行を data/metadata/known_area_set_changes.csv へ追記する。
#   6) 31工程を再実行し、area_set_changes_unclassified.csv が減ることを確認する。

DOWNLOAD_SCRIPT_NAME <- "00_download_町字別・年齢別人口表_浜松市.py"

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

has_31_root <- function(root) {
  dir.exists(file.path(root, "data", "processed", "31_build_population_duckdb"))
}

find_project_root <- function() {
  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates <- candidates[vapply(candidates, has_download_script, logical(1))]
  if (length(candidates) > 0) return(candidates[1])

  candidates2 <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates2 <- candidates2[vapply(candidates2, has_31_root, logical(1))]
  if (length(candidates2) > 0) return(candidates2[1])

  stop("プロジェクトルートを特定できません。31工程と同じプロジェクト配下から実行してください。", call. = FALSE)
}

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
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

empty_df <- function(cols) {
  as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)
}

latest_31_run_dir <- function(step_root) {
  if (!dir.exists(step_root)) stop("31工程の出力フォルダが見つかりません: ", step_root, call. = FALSE)
  candidates <- list.dirs(step_root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) {
    file.exists(file.path(d, "audit", "area_set_changes_unclassified.csv"))
  }, logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("area_set_changes_unclassified.csv を持つ31工程runが見つかりません。先に31工程を実行してください。", call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

rule_cols <- c(
  "source_workbook", "source_sheet", "reference_sheet", "change_type", "area_name", "area_level",
  "classification", "canonical_area_name", "action", "valid_from", "valid_to", "confidence", "note"
)

PROJECT_ROOT <- find_project_root()
STEP_ROOT <- file.path(PROJECT_ROOT, "data", "processed", "31_build_population_duckdb")
METADATA_ROOT <- file.path(PROJECT_ROOT, "data", "metadata")
mkdir_p(METADATA_ROOT)

RUN_DIR <- latest_31_run_dir(STEP_ROOT)
run_id <- basename(RUN_DIR)
input_path <- file.path(RUN_DIR, "audit", "area_set_changes_unclassified.csv")
known_path <- file.path(METADATA_ROOT, "known_area_set_changes.csv")
draft_path <- file.path(METADATA_ROOT, paste0("known_area_set_changes_draft_from_", run_id, ".csv"))
summary_path <- file.path(METADATA_ROOT, paste0("known_area_set_changes_draft_summary_from_", run_id, ".csv"))

x <- read_csv_safe(input_path)
for (cc in c("source_workbook", "source_sheet", "reference_sheet", "change_type", "area_name", "area_level")) {
  if (!cc %in% names(x)) x[[cc]] <- character(nrow(x))
}

if (!file.exists(known_path)) {
  write_csv_utf8(empty_df(rule_cols), known_path)
}

if (nrow(x) == 0) {
  draft <- empty_df(rule_cols)
  summary <- empty_df(c("source_workbook", "area_name", "change_type", "area_level", "n_rows", "first_source_sheet", "last_source_sheet", "classification_hint"))
} else {
  key_cols <- c("source_workbook", "area_name", "change_type", "area_level")
  key <- do.call(paste, c(x[key_cols], sep = "\r"))
  keys <- unique(key)
  rows <- vector("list", length(keys))
  sum_rows <- vector("list", length(keys))
  for (i in seq_along(keys)) {
    hit <- x[key == keys[i], , drop = FALSE]
    first <- hit[1, , drop = FALSE]
    classification_hint <- "unresolved"
    action_hint <- "manual_review"
    note_hint <- "目視確認後、classification/action/canonical_area_name/valid_from/valid_to/noteを記入して known_area_set_changes.csv へ転記"

    # あくまで入力補助の目安。自動確定ではない。
    if (grepl("^.+区", first$area_name) && first$area_level == "aza") {
      classification_hint <- "ward_prefix_variant"
      action_hint <- "manual_review"
      note_hint <- "区名接頭辞の可能性。ただし地区またぎ・分割計上を壊さないよう目視確認が必要。"
    }

    rows[[i]] <- data.frame(
      source_workbook = first$source_workbook,
      source_sheet = "",
      reference_sheet = "",
      change_type = first$change_type,
      area_name = first$area_name,
      area_level = first$area_level,
      classification = classification_hint,
      canonical_area_name = "",
      action = action_hint,
      valid_from = "",
      valid_to = "",
      confidence = "unresolved",
      note = note_hint,
      stringsAsFactors = FALSE
    )
    sum_rows[[i]] <- data.frame(
      source_workbook = first$source_workbook,
      area_name = first$area_name,
      change_type = first$change_type,
      area_level = first$area_level,
      n_rows = as.character(nrow(hit)),
      first_source_sheet = sort(unique(hit$source_sheet))[1],
      last_source_sheet = tail(sort(unique(hit$source_sheet)), 1),
      classification_hint = classification_hint,
      stringsAsFactors = FALSE
    )
  }
  draft <- do.call(rbind, rows)
  summary <- do.call(rbind, sum_rows)
}

write_csv_utf8(draft, draft_path)
write_csv_utf8(summary, summary_path)

message("31工程run: ", RUN_DIR)
message("入力: ", input_path)
message("既知変遷管理表: ", known_path)
message("ドラフト出力: ", draft_path)
message("要約出力: ", summary_path)
message("未分類差分グループ数: ", nrow(draft))
