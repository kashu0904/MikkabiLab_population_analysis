# -*- coding: UTF-8 -*-
# 51_地区・町字の掲載順・重複・欠けをHTMLとCSVで点検.R
#
# 目的:
#   41工程が出力したCSV/RDSに含まれる area_sort_order を、地区ごとにHTMLで一覧確認する。
#   50工程のPDF出力・作図処理とは混ぜない。これは町字順確認専用の別システムである。
#
# 出力:
#   data/exports/51_area_sort_order_html/<run_id>/
#     area_sort_order_by_district.html
#     area_sort_order_by_district.csv
#     area_sort_order_problem_rows.csv
#     process_manifest.json
#
# 判定:
#   OK
#   MISSING_ORDER_RULE          member_area の area_sort_order が NA または 9999 以上
#   DUPLICATED_SORT_ORDER      同一 export_district_name / area_role 内で area_sort_order が重複
#   DISTRICT_TOTAL_NOT_FIRST   district_total の area_sort_order が 0 ではない
#   DISTRICT_TOTAL_DUPLICATED  同一地区で district_total が複数ある

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_41_RUN_DIR <- .population$input("41")
EXPORT_ROOT_NAME <- "51_area_sort_order_html"
STOP_IF_PROBLEM_ROWS <- FALSE

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("jsonlite")


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()


has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_41_root <- function(root) dir.exists(file.path(root, "data", "exports", "41_area_csv_rds"))


mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x

write_json_pretty <- function(x, path) {
  mkdir_p(dirname(path))
  jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
}

write_csv_utf8_bom <- function(df, path) {
  mkdir_p(dirname(path))
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = {
    try(close(con), silent = TRUE)
  })
  if (!ok) stop("CSV一時ファイル作成に失敗しました: ", path, call. = FALSE)
  bytes <- readBin(tmp, "raw", n = file.info(tmp)$size %||% 0)
  out <- file(path, "wb")
  tryCatch({
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = {
    try(close(out), silent = TRUE)
    try(unlink(tmp), silent = TRUE)
  })
  invisible(path)
}

latest_run_dir <- function(root) {
  dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  dirs <- dirs[dir.exists(dirs)]
  if (length(dirs) == 0) stop("41工程runフォルダが見つかりません: ", root, call. = FALSE)
  dirs[order(basename(dirs), decreasing = TRUE)][1]
}

html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

find_manifest <- function(run_dir) {
  candidates <- c(
    file.path(run_dir, "export_manifest.csv"),
    file.path(run_dir, "audit", "export_manifest.csv")
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit) > 0) return(hit[1])
  found <- list.files(run_dir, pattern = "manifest.*\\.csv$", recursive = TRUE, full.names = TRUE)
  if (length(found) == 0) stop("41工程のmanifest CSVが見つかりません: ", run_dir, call. = FALSE)
  found[1]
}

resolve_path <- function(path, base_dir) {
  if (is.na(path) || !nzchar(path)) return(NA_character_)
  path <- gsub("\\\\", "/", path)
  if (grepl("^[A-Za-z]:/|^/", path)) return(norm_path(path))
  norm_path(file.path(base_dir, path))
}

pick_manifest_path_col <- function(mf) {
  candidates <- c("file_path", "output_path", "path", "export_file_path", "relative_path", "rel_path")
  hit <- intersect(candidates, names(mf))
  if (length(hit) == 0) stop("manifestにファイルパス列が見つかりません。候補列: ", paste(candidates, collapse = ", "), call. = FALSE)
  hit[1]
}

make_area_key <- function(df) {
  area_id <- if ("area_id" %in% names(df)) as.character(df$area_id) else rep(NA_character_, nrow(df))
  area_name <- if ("area_name_canonical" %in% names(df)) as.character(df$area_name_canonical) else if ("area_display_name" %in% names(df)) as.character(df$area_display_name) else rep(NA_character_, nrow(df))
  paste(ifelse(is.na(area_id), "", area_id), ifelse(is.na(area_name), "", area_name), sep = "\r")
}

extract_order_from_rds <- function(path, manifest_row) {
  x <- readRDS(path)
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  required_any <- c("area_sort_order", "area_role", "area_level", "area_name_canonical", "area_display_name")
  if (!any(required_any %in% names(x))) return(data.frame())

  n <- nrow(x)
  if (n == 0) return(data.frame())
  if (!"area_sort_order" %in% names(x)) x$area_sort_order <- NA_integer_
  if (!"area_role" %in% names(x)) x$area_role <- NA_character_
  if (!"area_level" %in% names(x)) x$area_level <- NA_character_
  if (!"area_id" %in% names(x)) x$area_id <- NA_character_
  if (!"area_name_canonical" %in% names(x)) x$area_name_canonical <- NA_character_
  if (!"area_display_name" %in% names(x)) x$area_display_name <- x$area_name_canonical
  if (!"yyyy_mm" %in% names(x)) x$yyyy_mm <- NA_character_

  x$.__area_key <- make_area_key(x)
  split_x <- split(x, x$.__area_key, drop = TRUE)
  out <- do.call(rbind, lapply(split_x, function(d) {
    data.frame(
      output_category = as.character(manifest_row[["output_category"]] %||% NA_character_),
      export_district_name = as.character(manifest_row[["export_district_name"]] %||% manifest_row[["group_name"]] %||% NA_character_),
      export_file_label = as.character(manifest_row[["export_file_label"]] %||% NA_character_),
      source_rds = path,
      area_sort_order = suppressWarnings(min(as.integer(d$area_sort_order), na.rm = TRUE)),
      area_role = as.character(d$area_role[1]),
      area_level = as.character(d$area_level[1]),
      area_id = as.character(d$area_id[1]),
      area_name_canonical = as.character(d$area_name_canonical[1]),
      area_display_name = as.character(d$area_display_name[1]),
      first_yyyy_mm = as.character(stats::na.omit(unique(d$yyyy_mm))[1] %||% NA_character_),
      last_yyyy_mm = as.character(tail(stats::na.omit(unique(d$yyyy_mm)), 1) %||% NA_character_),
      stringsAsFactors = FALSE
    )
  }))
  row.names(out) <- NULL
  out$area_sort_order[!is.finite(out$area_sort_order)] <- NA_integer_
  out
}

apply_status <- function(df) {
  if (nrow(df) == 0) return(df)
  df$order_status <- "OK"
  df$area_sort_order <- suppressWarnings(as.integer(df$area_sort_order))
  is_member <- !is.na(df$area_role) & df$area_role == "member_area"
  is_total <- !is.na(df$area_role) & df$area_role == "district_total"

  df$order_status[is_member & (is.na(df$area_sort_order) | df$area_sort_order >= 9999)] <- "MISSING_ORDER_RULE"
  df$order_status[is_total & (is.na(df$area_sort_order) | df$area_sort_order != 0)] <- "DISTRICT_TOTAL_NOT_FIRST"

  key_dup <- paste(df$export_district_name, df$area_role, df$area_sort_order, sep = "\r")
  dup <- is_member & !is.na(df$area_sort_order) & df$area_sort_order < 9999 & (duplicated(key_dup) | duplicated(key_dup, fromLast = TRUE))
  df$order_status[dup & df$order_status == "OK"] <- "DUPLICATED_SORT_ORDER"
  df$order_status[dup & df$order_status != "OK"] <- paste(df$order_status[dup & df$order_status != "OK"], "DUPLICATED_SORT_ORDER", sep = ";")

  total_key <- paste(df$export_district_name, df$area_role, sep = "\r")
  total_dup <- is_total & (duplicated(total_key) | duplicated(total_key, fromLast = TRUE))
  df$order_status[total_dup & df$order_status == "OK"] <- "DISTRICT_TOTAL_DUPLICATED"
  df$order_status[total_dup & df$order_status != "OK"] <- paste(df$order_status[total_dup & df$order_status != "OK"], "DISTRICT_TOTAL_DUPLICATED", sep = ";")

  df
}

write_order_html <- function(df, path, input_41_run_dir) {
  mkdir_p(dirname(path))
  df <- df[order(df$export_district_name, df$area_sort_order, df$area_display_name), , drop = FALSE]
  groups <- unique(df$export_district_name)
  groups <- groups[!is.na(groups) & nzchar(groups)]
  parts <- character(0)

  for (g in groups) {
    x <- df[df$export_district_name == g, , drop = FALSE]
    problem_n <- sum(!is.na(x$order_status) & x$order_status != "OK")
    rows <- apply(x, 1, function(r) {
      st <- r[["order_status"]]
      cls <- if (!is.na(st) && st != "OK") " class=\"problem\"" else ""
      paste0(
        "<tr", cls, ">",
        "<td class=\"num\">", html_escape(r[["area_sort_order"]]), "</td>",
        "<td>", html_escape(r[["area_role"]]), "</td>",
        "<td>", html_escape(r[["area_level"]]), "</td>",
        "<td>", html_escape(r[["area_display_name"]]), "</td>",
        "<td>", html_escape(r[["area_name_canonical"]]), "</td>",
        "<td>", html_escape(r[["area_id"]]), "</td>",
        "<td>", html_escape(r[["first_yyyy_mm"]]), "</td>",
        "<td>", html_escape(r[["last_yyyy_mm"]]), "</td>",
        "<td>", html_escape(st), "</td>",
        "</tr>"
      )
    })
    parts <- c(parts, paste0(
      "<section><h2>", html_escape(g),
      if (problem_n > 0) paste0(" <span class=\"badge-ng\">問題 ", problem_n, "件</span>") else " <span class=\"badge-ok\">OK</span>",
      "</h2><table><thead><tr>",
      "<th>area_sort_order</th><th>area_role</th><th>area_level</th><th>表示名</th><th>正規名</th><th>area_id</th><th>最初の年月</th><th>最後の年月</th><th>判定</th>",
      "</tr></thead><tbody>", paste(rows, collapse = "\n"), "</tbody></table></section>"
    ))
  }

  html <- paste0(
    "<!doctype html>\n<html lang=\"ja\">\n<head>\n<meta charset=\"UTF-8\">\n",
    "<title>町字順 area_sort_order 一覧</title>\n",
    "<style>",
    "body{font-family:-apple-system,BlinkMacSystemFont,'Segoe UI','Meiryo','Yu Gothic',sans-serif;margin:24px;color:#222;background:#fff;}",
    "h1{font-size:24px;margin:0 0 8px;} h2{font-size:18px;margin:28px 0 8px;border-left:6px solid #444;padding-left:10px;}",
    ".note{background:#f7f7f7;border:1px solid #ddd;padding:10px 12px;margin:12px 0 20px;line-height:1.6;}",
    "table{border-collapse:collapse;width:100%;margin:8px 0 24px;font-size:13px;} th,td{border:1px solid #ddd;padding:6px 8px;vertical-align:top;}",
    "th{background:#f2f2f2;position:sticky;top:0;} td.num{text-align:right;font-variant-numeric:tabular-nums;} tr.problem{background:#fff0f0;}",
    ".badge-ok{background:#e6f4ea;color:#137333;border-radius:10px;padding:2px 8px;font-size:12px;} .badge-ng{background:#fce8e6;color:#a50e0e;border-radius:10px;padding:2px 8px;font-size:12px;}",
    "</style>\n</head>\n<body>\n",
    "<h1>町字順 area_sort_order 一覧</h1>\n",
    "<div class=\"note\">入力41工程run: ", html_escape(norm_path(input_41_run_dir)), "<br>",
    "このHTMLは町字順確認専用の別システムであり、50工程のPDF出力には関与しません。<br>",
    "MISSING_ORDER_RULE は member_area の area_sort_order が未設定または9999以上、DUPLICATED_SORT_ORDER は同一地区内の町字で番号重複です。</div>\n",
    paste(parts, collapse = "\n"),
    "\n</body>\n</html>\n"
  )
  writeLines(html, path, useBytes = TRUE)
  invisible(path)
}

run_export_area_sort_order_html <- function(input_41_run_dir = INPUT_41_RUN_DIR) {
  project_root <- .population$workspace
  exports_root <- file.path(project_root, "data", "exports")
  root41 <- file.path(exports_root, "41_area_csv_rds")
  run41 <- if (is.null(input_41_run_dir) || is.na(input_41_run_dir) || !nzchar(input_41_run_dir)) latest_run_dir(root41) else {
    if (dir.exists(input_41_run_dir)) input_41_run_dir else file.path(project_root, input_41_run_dir)
  }
  run41 <- norm_path(run41)
  manifest_path <- find_manifest(run41)
  mf <- utils::read.csv(manifest_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  path_col <- pick_manifest_path_col(mf)

  if ("file_type" %in% names(mf)) mf <- mf[mf$file_type == "rds", , drop = FALSE]
  if ("export_file_label" %in% names(mf)) {
    preferred <- mf$export_file_label %in% c("population_age5", "population_indicators", "population_age1")
    if (any(preferred)) mf <- mf[preferred, , drop = FALSE]
  }
  if (nrow(mf) == 0) stop("対象RDSがmanifest内に見つかりません。", call. = FALSE)

  rows <- list()
  for (i in seq_len(nrow(mf))) {
    p <- resolve_path(mf[[path_col]][i], run41)
    if (is.na(p) || !file.exists(p)) next
    got <- tryCatch(extract_order_from_rds(p, mf[i, , drop = FALSE]), error = function(e) {
      warning("RDS読込をスキップ: ", p, " / ", conditionMessage(e), call. = FALSE)
      data.frame()
    })
    if (nrow(got) > 0) rows[[length(rows) + 1L]] <- got
  }
  if (length(rows) == 0) stop("area_sort_order を含むRDSが見つかりません。", call. = FALSE)

  out <- do.call(rbind, rows)
  # 同じ地区・同じ町字が複数RDSから出た場合は1行に圧縮。
  out$dedup_key <- paste(out$export_district_name, out$area_role, out$area_level, out$area_id, out$area_name_canonical, sep = "\r")
  out <- out[order(out$export_district_name, out$area_sort_order, out$area_display_name), , drop = FALSE]
  out <- out[!duplicated(out$dedup_key), , drop = FALSE]
  out$dedup_key <- NULL
  out <- apply_status(out)
  out <- out[order(out$export_district_name, out$area_sort_order, out$area_display_name), , drop = FALSE]
  row.names(out) <- NULL

  run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
  run_root <- .population$figure_path(EXPORT_ROOT_NAME, run_id)
  mkdir_p(run_root)

  csv_path <- file.path(run_root, "area_sort_order_by_district.csv")
  html_path <- file.path(run_root, "area_sort_order_by_district.html")
  problem_path <- file.path(run_root, "area_sort_order_problem_rows.csv")
  write_csv_utf8_bom(out, csv_path)
  write_order_html(out, html_path, run41)

  problem <- out[!is.na(out$order_status) & out$order_status != "OK", , drop = FALSE]
  write_csv_utf8_bom(problem, problem_path)

  manifest <- list(
    script = "51_地区・町字の掲載順・重複・欠けをHTMLとCSVで点検.R",
    project_root = norm_path(project_root),
    input_41_run_dir = run41,
    output_run_root = norm_path(run_root),
    created_at = as.character(Sys.time()),
    rows = nrow(out),
    problem_rows = nrow(problem),
    files = list(
      html = norm_path(html_path),
      csv = norm_path(csv_path),
      problem_csv = norm_path(problem_path)
    )
  )
  write_json_pretty(manifest, file.path(run_root, "process_manifest.json"))

  message("------------------------------------------------------------")
  message("OK | 町字順HTMLを作成しました")
  message("------------------------------------------------------------")
  message("入力41工程run: ", run41)
  message("出力先: ", norm_path(run_root))
  message("HTML: ", norm_path(html_path))
  message("一覧CSV: ", norm_path(csv_path))
  message("問題行CSV: ", norm_path(problem_path))
  message("問題行数: ", nrow(problem))
  message("------------------------------------------------------------")

  if (nrow(problem) > 0 && isTRUE(STOP_IF_PROBLEM_ROWS)) {
    stop("町字順に問題があります。area_sort_order_problem_rows.csv を確認してください。", call. = FALSE)
  }

  invisible(out)
}

# Rscript実行時はそのまま出力する。source()した場合は関数だけ使える。
if (identical(environment(), globalenv()) && !interactive()) {
  run_export_area_sort_order_html()
}
