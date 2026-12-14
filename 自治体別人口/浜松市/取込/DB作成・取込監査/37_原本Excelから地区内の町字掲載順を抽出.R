# -*- coding: UTF-8 -*-
# 37_原本Excelから地区内の町字掲載順を抽出.R
#
# 目的:
#   31工程の audit/block_manifest.csv を入力にして、元Excel上のブロック縦順を一覧化する。
#   「地区全体 → 町字」の並びを、元Excelの上から下の順番としてCSVに出す。
#
# 入力:
#   data/processed/31_build_population_duckdb/<latest_run>/audit/block_manifest.csv
#
# 出力:
#   data/processed/37_export_original_excel_area_order/<run_id>/exports/original_excel_area_order_all_sheets.csv
#   data/processed/37_export_original_excel_area_order/<run_id>/exports/original_excel_area_order_latest_by_workbook.csv
#   data/processed/37_export_original_excel_area_order/<run_id>/exports/district_member_order_latest.csv
#   data/processed/37_export_original_excel_area_order/<run_id>/exports/district_workbook_order_latest.csv
#   data/processed/37_export_original_excel_area_order/<run_id>/exports/area_export_order_from_original_excel_latest.csv
#   data/processed/37_export_original_excel_area_order/<run_id>/audit/*.csv
#
# 重要:
#   - 人口データは一切加工しない。
#   - 31工程が検出したブロック順を使うため、31工程の例外処理・秘匿記号処理・ヘッダー検出結果と一致する。
#   - area_export_order_from_original_excel_latest.csv は metadata/area_export_order.csv の原案であり、
#     既存 metadata/area_export_order.csv はデフォルトでは上書きしない。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_31_RUN_DIR <- .population$input("31")

# =========================
# 37工程 出力設定
# =========================

# TRUEにすると、metadata/area_export_order_from_original_excel_latest.csv にも原案をコピーする。
WRITE_METADATA_DRAFT <- TRUE

# TRUEにすると、metadata/area_export_order.csv を直接上書きする。
# 通常は FALSE のまま。まず原案CSVを確認してから手動で差し替える方が安全。
OVERWRITE_METADATA_AREA_EXPORT_ORDER <- FALSE

# 地区ブックだけの area_export_order 原案を作る。
# city / ward も含めたい場合は FALSE にする。
AREA_EXPORT_ORDER_DISTRICTS_ONLY <- TRUE

# =========================
# ユーティリティ
# =========================


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()



has_31_root <- function(root) {
  dir.exists(file.path(root, "data", "processed", "31_build_population_duckdb"))
}

find_31_root_under <- function(root) {
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, recursive = TRUE, full.names = TRUE)
  dirs <- normalizePath(dirs, winslash = "/", mustWork = FALSE)
  dirs[grepl("data/processed/31_build_population_duckdb$", dirs)]
}

project_root_from_31_root <- function(step_root) {
  dirname(dirname(dirname(step_root)))
}


norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

empty_df <- function(cols) {
  as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)
}

read_csv_safe <- function(path) {
  if (!file.exists(path)) stop("CSVが見つかりません: ", path, call. = FALSE)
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
  stop("CSVを読み込めませんでした: ", path, call. = FALSE)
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

write_text_utf8 <- function(lines, path) {
  mkdir_p(dirname(path))
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con = con, useBytes = TRUE)
  invisible(path)
}

latest_run_dir <- function(root, required_files) {
  if (!dir.exists(root)) stop("31工程出力フォルダが存在しません: ", root, call. = FALSE)
  runs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  runs <- runs[basename(runs) != ""]
  runs <- sort(runs, decreasing = TRUE)
  for (rd in runs) {
    ok <- all(file.exists(file.path(rd, required_files)))
    if (ok) return(norm_path(rd))
  }
  stop("必要ファイルを持つ31工程runが見つかりません: ", root, call. = FALSE)
}

as_int_safe <- function(x) {
  suppressWarnings(as.integer(x))
}

parse_workbook_number <- function(x) {
  y <- sub("^([0-9]+)_.*$", "\\1", x)
  suppressWarnings(as.integer(ifelse(grepl("^[0-9]+$", y), y, NA_character_)))
}

sort_order_df <- function(df) {
  if (nrow(df) == 0) return(df)
  df$.source_workbook_order_int <- parse_workbook_number(df$source_workbook)
  df$.block_index_int <- as_int_safe(df$block_index)
  df <- df[order(
    is.na(df$.source_workbook_order_int), df$.source_workbook_order_int,
    df$source_workbook,
    df$source_sheet,
    is.na(df$.block_index_int), df$.block_index_int,
    na.last = TRUE
  ), , drop = FALSE]
  df$.source_workbook_order_int <- NULL
  df$.block_index_int <- NULL
  rownames(df) <- NULL
  df
}

calc_area_role <- function(area_level) {
  ifelse(area_level %in% c("city", "ward", "district"), "district_total",
         ifelse(area_level == "aza", "member_area", "unknown"))
}

calc_export_district_name <- function(area_name, area_level, district_name, source_workbook_area) {
  out <- ifelse(area_level == "district", area_name,
                ifelse(area_level == "aza", district_name, source_workbook_area))
  out
}

add_required_cols <- function(df, cols) {
  for (cc in cols) if (!cc %in% names(df)) df[[cc]] <- NA_character_
  df
}

make_latest_by_workbook <- function(df) {
  if (nrow(df) == 0) return(df)
  latest_sheet <- aggregate(source_sheet ~ source_workbook, data = df, FUN = max)
  names(latest_sheet)[names(latest_sheet) == "source_sheet"] <- "latest_source_sheet"
  tmp <- merge(df, latest_sheet, by = "source_workbook", all.x = TRUE, sort = FALSE)
  tmp <- tmp[tmp$source_sheet == tmp$latest_source_sheet, , drop = FALSE]
  tmp$latest_source_sheet <- NULL
  sort_order_df(tmp)
}

make_area_export_order <- function(latest_df) {
  if (nrow(latest_df) == 0) {
    return(empty_df(c("export_district_name", "area_role", "area_level", "area_name_canonical", "area_sort_order", "is_active", "note")))
  }

  x <- latest_df
  if (isTRUE(AREA_EXPORT_ORDER_DISTRICTS_ONLY)) {
    x <- x[x$source_category %in% c("districts") & x$area_level %in% c("district", "aza"), , drop = FALSE]
  } else {
    x <- x[x$area_level %in% c("city", "ward", "district", "aza"), , drop = FALSE]
  }
  if (nrow(x) == 0) {
    return(empty_df(c("export_district_name", "area_role", "area_level", "area_name_canonical", "area_sort_order", "is_active", "note")))
  }

  x <- sort_order_df(x)
  x$export_district_name <- calc_export_district_name(x$area_name, x$area_level, x$district_name, x$source_workbook_area)
  x$area_role <- calc_area_role(x$area_level)

  rows <- list()
  n <- 0L
  keys <- unique(x$source_workbook)
  for (wb in keys) {
    z <- x[x$source_workbook == wb, , drop = FALSE]
    z$.block_index_int <- as_int_safe(z$block_index)
    z <- z[order(is.na(z$.block_index_int), z$.block_index_int, na.last = TRUE), , drop = FALSE]

    member_i <- 0L
    for (i in seq_len(nrow(z))) {
      role <- z$area_role[i]
      sort_val <- if (identical(role, "district_total")) {
        0L
      } else {
        member_i <- member_i + 1L
        member_i
      }
      n <- n + 1L
      rows[[n]] <- data.frame(
        export_district_name = z$export_district_name[i],
        area_role = role,
        area_level = z$area_level[i],
        area_name_canonical = z$area_name[i],
        area_sort_order = as.character(sort_val),
        is_active = "TRUE",
        note = paste0("37工程が31工程block_manifestから作成。source_workbook=", z$source_workbook[i], "; source_sheet=", z$source_sheet[i], "; block_index=", z$block_index[i]),
        stringsAsFactors = FALSE
      )
    }
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# =========================
# 実行
# =========================

PROJECT_ROOT <- .population$workspace
DATA_ROOT <- file.path(PROJECT_ROOT, "data")
STEP31_ROOT <- file.path(DATA_ROOT, "processed", "31_build_population_duckdb")
STEP37_ROOT <- file.path(DATA_ROOT, "processed", "37_export_original_excel_area_order")
METADATA_ROOT <- file.path(PROJECT_ROOT, "metadata")

if (is.null(INPUT_31_RUN_DIR)) {
  INPUT_31_RUN_DIR <- latest_run_dir(STEP31_ROOT, c(file.path("audit", "block_manifest.csv")))
} else {
  if (!file.exists(INPUT_31_RUN_DIR)) INPUT_31_RUN_DIR <- file.path(PROJECT_ROOT, INPUT_31_RUN_DIR)
  INPUT_31_RUN_DIR <- norm_path(INPUT_31_RUN_DIR)
}

input_run_id <- basename(INPUT_31_RUN_DIR)
block_manifest_path <- file.path(INPUT_31_RUN_DIR, "audit", "block_manifest.csv")
block_candidate_manifest_path <- file.path(INPUT_31_RUN_DIR, "audit", "block_candidate_manifest.csv")

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP37_ROOT, run_id)
exports_dir <- file.path(run_root, "exports")
audit_dir <- file.path(run_root, "audit")
mkdir_p(exports_dir)
mkdir_p(audit_dir)

message("------------------------------------------------------------")
message("37工程: 元Excelブロック順一覧の作成を開始")
message("------------------------------------------------------------")
message("PROJECT_ROOT: ", PROJECT_ROOT)
message("入力31工程run: ", INPUT_31_RUN_DIR)
message("37工程出力先: ", run_root)

block_manifest <- read_csv_safe(block_manifest_path)
required_cols <- c(
  "dataset_run_id", "yyyy_mm", "source_workbook", "source_sheet", "source_workbook_area",
  "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name",
  "block_index", "block_start_row", "data_row_shift", "area_name_source_col",
  "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_name", "area_compare_key",
  "suppression_marker", "suppression_group_id", "suppression_role", "is_suppression_marked",
  "area_level", "district_name", "is_first_block", "first_block_matches_workbook_area"
)
block_manifest <- add_required_cols(block_manifest, required_cols)

if (nrow(block_manifest) == 0) {
  stop("31工程の block_manifest.csv に行がありません。31工程の抽出結果を確認してください。", call. = FALSE)
}

block_manifest$source_workbook_order <- as.character(parse_workbook_number(block_manifest$source_workbook))
block_manifest$source_workbook_order[is.na(block_manifest$source_workbook_order)] <- NA_character_
block_manifest$area_order_in_sheet <- as.character(as_int_safe(block_manifest$block_index))
block_manifest$area_role <- calc_area_role(block_manifest$area_level)
block_manifest$export_district_name <- calc_export_district_name(
  block_manifest$area_name,
  block_manifest$area_level,
  block_manifest$district_name,
  block_manifest$source_workbook_area
)

order_cols <- c(
  "source_workbook_order", "source_workbook", "source_sheet", "yyyy_mm", "source_workbook_area",
  "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name",
  "area_order_in_sheet", "block_index", "block_start_row", "data_row_shift", "area_name_source_col",
  "export_district_name", "area_role", "area_level", "district_name",
  "area_name", "area_name_marker_removed", "area_name_raw", "area_compare_key",
  "suppression_marker", "suppression_group_id", "suppression_role", "is_suppression_marked",
  "is_first_block", "first_block_matches_workbook_area"
)
original_all <- sort_order_df(block_manifest[, order_cols, drop = FALSE])
original_latest <- make_latest_by_workbook(original_all)

# 地区ブックごとの最新年月に限定した、地区全体→町字の一覧。
district_latest <- original_latest[
  original_latest$source_category %in% c("districts") & original_latest$area_level %in% c("district", "aza"),
  ,
  drop = FALSE
]
district_latest <- sort_order_df(district_latest)

# 地区ブック自体の並び。ファイル名先頭番号を地区順として使う。
if (nrow(district_latest) > 0) {
  first_rows <- district_latest[district_latest$area_role == "district_total", , drop = FALSE]
  if (nrow(first_rows) == 0) first_rows <- district_latest[!duplicated(district_latest$source_workbook), , drop = FALSE]
  district_order_latest <- first_rows[!duplicated(first_rows$source_workbook), c(
    "source_workbook_order", "source_workbook", "source_sheet", "source_workbook_area", "area_name", "area_level", "first_block_matches_workbook_area"
  ), drop = FALSE]
  names(district_order_latest)[names(district_order_latest) == "area_name"] <- "first_area_name"
  district_order_latest <- sort_order_df(district_order_latest)
} else {
  district_order_latest <- empty_df(c("source_workbook_order", "source_workbook", "source_sheet", "source_workbook_area", "first_area_name", "area_level", "first_block_matches_workbook_area"))
}

area_export_order <- make_area_export_order(original_latest)

write_csv_utf8(original_all, file.path(exports_dir, "original_excel_area_order_all_sheets.csv"))
write_csv_utf8(original_latest, file.path(exports_dir, "original_excel_area_order_latest_by_workbook.csv"))
write_csv_utf8(district_latest, file.path(exports_dir, "district_member_order_latest.csv"))
write_csv_utf8(district_order_latest, file.path(exports_dir, "district_workbook_order_latest.csv"))
write_csv_utf8(area_export_order, file.path(exports_dir, "area_export_order_from_original_excel_latest.csv"))

# 監査: 第1ブロックがブック名と一致しないもの。
first_block_check <- original_all[original_all$is_first_block %in% c("TRUE", "true", "1"), , drop = FALSE]
first_block_mismatch <- first_block_check[!(first_block_check$first_block_matches_workbook_area %in% c("TRUE", "true", "1")), , drop = FALSE]
write_csv_utf8(first_block_check, file.path(audit_dir, "first_block_check.csv"))
write_csv_utf8(first_block_mismatch, file.path(audit_dir, "first_block_mismatch.csv"))

# 監査: 最新シートの中で地区全体が先頭でない地区ブック。
if (nrow(district_latest) > 0) {
  top_by_wb <- district_latest[!duplicated(district_latest$source_workbook), , drop = FALSE]
  district_total_not_first <- top_by_wb[top_by_wb$area_role != "district_total", , drop = FALSE]
} else {
  district_total_not_first <- district_latest
}
write_csv_utf8(district_total_not_first, file.path(audit_dir, "district_total_not_first_latest.csv"))

# metadata原案へのコピー。
metadata_draft_path <- file.path(METADATA_ROOT, "area_export_order_from_original_excel_latest.csv")
metadata_main_path <- file.path(METADATA_ROOT, "area_export_order.csv")
if (isTRUE(WRITE_METADATA_DRAFT)) {
  mkdir_p(METADATA_ROOT)
  write_csv_utf8(area_export_order, metadata_draft_path)
}
if (isTRUE(OVERWRITE_METADATA_AREA_EXPORT_ORDER)) {
  mkdir_p(METADATA_ROOT)
  write_csv_utf8(area_export_order, metadata_main_path)
}

summary_df <- data.frame(
  item = c(
    "input_31_run_id", "all_sheet_rows", "latest_sheet_rows", "district_member_latest_rows",
    "district_workbook_latest_rows", "area_export_order_rows", "first_block_mismatch_rows", "district_total_not_first_latest_rows",
    "metadata_draft_written", "metadata_area_export_order_overwritten"
  ),
  value = c(
    input_run_id, as.character(nrow(original_all)), as.character(nrow(original_latest)), as.character(nrow(district_latest)),
    as.character(nrow(district_order_latest)), as.character(nrow(area_export_order)), as.character(nrow(first_block_mismatch)), as.character(nrow(district_total_not_first)),
    as.character(isTRUE(WRITE_METADATA_DRAFT)), as.character(isTRUE(OVERWRITE_METADATA_AREA_EXPORT_ORDER))
  ),
  stringsAsFactors = FALSE
)
write_csv_utf8(summary_df, file.path(audit_dir, "summary.csv"))

readme <- c(
  "37工程: 元Excelブロック順一覧",
  "",
  "この工程は31工程の audit/block_manifest.csv を入力にし、元Excel上の地区全体・町字の縦順を一覧化します。",
  "人口値は読み直さず、31工程のヘッダー検出結果だけを使います。",
  "",
  "主な出力:",
  "  exports/original_excel_area_order_all_sheets.csv: 全年月・全ブックの元Excel縦順",
  "  exports/original_excel_area_order_latest_by_workbook.csv: 各ブックの最新年月だけの元Excel縦順",
  "  exports/district_member_order_latest.csv: 地区ブックだけの『地区全体→町字』順",
  "  exports/district_workbook_order_latest.csv: 地区ブック自体の並び",
  "  exports/area_export_order_from_original_excel_latest.csv: metadata/area_export_order.csv の原案",
  "",
  "注意:",
  "  metadata/area_export_order.csv はデフォルトでは上書きしません。",
  "  上書きしたい場合は OVERWRITE_METADATA_AREA_EXPORT_ORDER <- TRUE に変更してください。"
)
write_text_utf8(readme, file.path(run_root, "README_37_original_excel_area_order.txt"))

message("------------------------------------------------------------")
message("37工程 完了")
message("------------------------------------------------------------")
message("all_sheet_rows: ", nrow(original_all))
message("latest_sheet_rows: ", nrow(original_latest))
message("district_member_latest_rows: ", nrow(district_latest))
message("area_export_order_rows: ", nrow(area_export_order))
message("first_block_mismatch_rows: ", nrow(first_block_mismatch))
message("district_total_not_first_latest_rows: ", nrow(district_total_not_first))
message("exports: ", exports_dir)
if (isTRUE(WRITE_METADATA_DRAFT)) message("metadata draft: ", metadata_draft_path)
if (isTRUE(OVERWRITE_METADATA_AREA_EXPORT_ORDER)) message("metadata area_export_order overwritten: ", metadata_main_path)
message("------------------------------------------------------------")
