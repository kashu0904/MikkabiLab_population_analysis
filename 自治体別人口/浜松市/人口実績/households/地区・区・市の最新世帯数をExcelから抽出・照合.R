# -*- coding: UTF-8 -*-
# 42_extract_latest_households_from_excel.R
# v0.4.1-absolute-export-and-verbose-consistency-console
#
# 目的:
#   浜松市の最新「総世帯数」を Excel / XLS / XLSX から手指定セルで抜き出し、
#   浜松市全体・現行3区・50地区を1つのCSV/RDSにまとめる。
#
# 今回の仕様:
#   - 浜松市・区・地区のすべてで同じ指定方式にする。
#   - label_row は対象行。
#   - label_col は世帯数の数値セル列として読む。
#   - household_col は行種別セル列として読む。浜松市は「計」、区は「総計」、地区は「小計」を期待する。
#   - 行種別が期待値と違う場合は warning_row_type_mismatch とし、households_total には採用しない。
#   - RStudioでは、set_cell(...) の1行だけ選択して Ctrl+Enter すれば、
#     コンソールに世帯数セル・行種別セル・判定結果が表示され、そのまま cell_map に登録される。
#   - source() しても自動ではCSV/RDSを書き出さない。run_export(cell_map) を実行した時だけ出力する。
#   - 出力前に、浜松市=3区合計、各区=配下地区合計を検証し、不一致ならファイルを作成しない。
#   - readxlが空白セル・空白範囲を0列/0行として返す場合でも、指定したExcel範囲の形でNAを補完する。

# =========================
# 設定
# =========================

SOURCE_EXCEL_PATH <- file.path(.population$workspace, "data", "setaisu-jinkousu_area_r08-04.xlsx")

SHEET_CITY   <- "表紙"
SHEET_CHUO   <- "中央区"
SHEET_HAMANA <- "浜名区"
SHEET_TENRYU <- "天竜区"

# 最新値の基準年月。不要なら NA のままでよい。
SOURCE_YYYY_MM <- "2026-04"

# TRUE  : 未入力地区は skipped として残し、入力済みだけ抽出する。作業中向き。
# FALSE : 未入力地区が1つでもあれば停止する。本番向き。
ALLOW_INCOMPLETE_CELL_MAP <- TRUE

EXPORT_ROOT <- file.path(.population$workspace, "data", "exports", "42_latest_households_from_excel")
EXPORT_OUTPUT_FORMATS <- c("csv", "rds")

# =========================
# パッケージ・基本関数
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("readxl")

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

safe_file_name <- function(x) {
  x <- gsub("[\\\\/:*?\"<>|]", "_", x)
  x <- gsub("\\s+", "_", x)
  x
}

write_csv_utf8_bom <- function(df, path) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = {
    try(close(con), silent = TRUE)
  })
  if (!ok) stop("CSV一時ファイル作成に失敗しました。", call. = FALSE)

  size <- file.info(tmp)$size
  bytes <- if (!is.na(size) && size > 0) readBin(tmp, "raw", n = size) else raw(0)
  out <- file(path, "wb")
  tryCatch({
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = {
    try(close(out), silent = TRUE)
    try(unlink(tmp), silent = TRUE)
  })
}

# =========================
# コンソール表示ユーティリティ
# =========================

# RStudio の通常コンソールでは ANSI の背景色が効かないことがある。
# そのため、背景色には依存せず、confirm_area() と同じ罫線型で安定表示する。
console_box <- function(title, lines = character(0), status = c("info", "ok", "warn", "error")) {
  status <- match.arg(status)
  prefix <- switch(status, ok = "OK", warn = "WARN", error = "ERROR", info = "INFO")

  message("------------------------------------------------------------")
  message(prefix, " | ", title)
  message("------------------------------------------------------------")

  if (length(lines) > 0) {
    for (ln in lines) message(ln)
  }

  message("------------------------------------------------------------")
}

fmt_int <- function(x) {
  if (length(x) == 0 || is.na(x)) return("NA")
  format(as.integer(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

excel_col <- function(n) {
  n <- as.integer(n)
  if (length(n) != 1 || is.na(n) || n < 1) stop("Excel列番号は1以上の整数で指定してください。", call. = FALSE)
  letters <- character(0)
  while (n > 0) {
    r <- (n - 1) %% 26
    letters <- c(LETTERS[r + 1], letters)
    n <- (n - 1) %/% 26
  }
  paste0(letters, collapse = "")
}

cell_addr <- function(row, col) {
  if (is.na(row) || is.na(col)) return(NA_character_)
  paste0(excel_col(col), as.integer(row))
}

excel_range <- function(row1, col1, row2 = row1, col2 = col1) {
  paste0(excel_col(col1), as.integer(row1), ":", excel_col(col2), as.integer(row2))
}

read_excel_block <- function(file_path, sheet, row1, col1, row2 = row1, col2 = col1) {
  if (!file.exists(file_path)) stop("Excelファイルが見つかりません: ", file_path, call. = FALSE)

  row1 <- as.integer(row1); col1 <- as.integer(col1)
  row2 <- as.integer(row2); col2 <- as.integer(col2)
  if (any(is.na(c(row1, col1, row2, col2)))) {
    stop("read_excel_block: row/col に NA が含まれています。", call. = FALSE)
  }
  if (row1 < 1 || col1 < 1 || row2 < row1 || col2 < col1) {
    stop("read_excel_block: Excel範囲指定が不正です。", call. = FALSE)
  }

  rng <- excel_range(row1, col1, row2, col2)
  n_req_rows <- row2 - row1 + 1L
  n_req_cols <- col2 - col1 + 1L
  req_names <- vapply(seq.int(col1, col2), excel_col, character(1))

  x <- tryCatch(
    readxl::read_excel(
      path = file_path,
      sheet = sheet,
      range = rng,
      col_names = FALSE,
      col_types = "text",
      .name_repair = "minimal"
    ),
    error = function(e) {
      stop("Excel範囲の読み込みに失敗しました: ", rng, " / ", conditionMessage(e), call. = FALSE)
    }
  )

  x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)

  # readxl は、完全に空白のセル・範囲を 0列/0行 として返すことがある。
  # そのまま names(x) <- ... を行うと、今回のように
  #   'names' attribute [1] must be the same length as the vector [0]
  # で落ちるため、必ず指定範囲サイズまで NA で補完する。
  if (ncol(x) == 0L) {
    x <- as.data.frame(matrix(NA_character_, nrow = n_req_rows, ncol = n_req_cols), stringsAsFactors = FALSE)
  } else {
    if (ncol(x) < n_req_cols) {
      for (j in seq.int(ncol(x) + 1L, n_req_cols)) x[[j]] <- NA_character_
    }
    if (ncol(x) > n_req_cols) {
      x <- x[, seq_len(n_req_cols), drop = FALSE]
    }
  }

  if (nrow(x) < n_req_rows) {
    add <- as.data.frame(matrix(NA_character_, nrow = n_req_rows - nrow(x), ncol = n_req_cols), stringsAsFactors = FALSE)
    names(add) <- names(x)
    x <- rbind(x, add)
  }
  if (nrow(x) > n_req_rows) {
    x <- x[seq_len(n_req_rows), , drop = FALSE]
  }

  names(x) <- req_names
  x$.row <- seq.int(row1, row2)
  x <- x[, c(".row", setdiff(names(x), ".row")), drop = FALSE]
  x
}

read_excel_cell <- function(file_path, sheet, row, col) {
  if (is.na(row) || is.na(col)) return(NA)
  x <- read_excel_block(file_path, sheet, row, col, row, col)
  val <- x[[excel_col(col)]][1]
  if (length(val) == 0) NA else val
}

parse_households <- function(x) {
  if (length(x) == 0 || is.na(x)) return(NA_integer_)
  if (is.numeric(x)) return(as.integer(round(x)))

  s <- trimws(as.character(x))
  if (!nzchar(s)) return(NA_integer_)
  s <- gsub(",", "", s)
  s <- gsub("世帯", "", s)
  s <- gsub("戸", "", s)
  s <- gsub("[^0-9.-]", "", s)
  if (!nzchar(s) || s %in% c("-", ".", "-.")) return(NA_integer_)
  as.integer(round(as.numeric(s)))
}

# =========================
# 面・地区マスター
# =========================

make_area_folder_name <- function(order_no, area_name) {
  paste0(sprintf("%02d", as.integer(order_no)), "_", safe_file_name(area_name))
}

make_area_master <- function() {
  city <- data.frame(
    output_category = "行政単位",
    output_subcategory = "浜松市",
    area_level = "city",
    output_order_no = 1L,
    area_name = "浜松市",
    stringsAsFactors = FALSE
  )

  wards <- data.frame(
    output_category = "行政単位",
    output_subcategory = "行政区再編後",
    area_level = "ward",
    output_order_no = seq_along(c("中央区", "浜名区", "天竜区")),
    area_name = c("中央区", "浜名区", "天竜区"),
    stringsAsFactors = FALSE
  )

  districts <- c(
    "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区",
    "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区",
    "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区",
    "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区"
  )

  districts <- data.frame(
    output_category = "地区",
    output_subcategory = "地区",
    area_level = "district",
    output_order_no = seq_along(districts),
    area_name = districts,
    stringsAsFactors = FALSE
  )

  out <- rbind(city, wards, districts)
  out$area_folder_name <- mapply(make_area_folder_name, out$output_order_no, out$area_name)
  out$combined_sort_order <- ifelse(
    out$area_level == "city", 0L,
    ifelse(out$area_level == "ward", 1000L + out$output_order_no, 2000L + out$output_order_no)
  )
  out[order(out$combined_sort_order), , drop = FALSE]
}

default_sheet_for_area <- function(area_name) {
  if (identical(area_name, "浜松市")) return(SHEET_CITY)
  if (identical(area_name, "中央区")) return(SHEET_CHUO)
  if (identical(area_name, "浜名区")) return(SHEET_HAMANA)
  if (identical(area_name, "天竜区")) return(SHEET_TENRYU)

  hamana <- c("三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区")
  tenryu <- c("天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")

  if (area_name %in% hamana) return(SHEET_HAMANA)
  if (area_name %in% tenryu) return(SHEET_TENRYU)
  SHEET_CHUO
}

init_cell_map <- function() {
  x <- make_area_master()
  x$file_path <- SOURCE_EXCEL_PATH
  x$sheet <- vapply(x$area_name, default_sheet_for_area, character(1))
  x$check_row <- NA_integer_
  x$check_col <- NA_integer_
  x$value_row <- NA_integer_
  x$value_col <- NA_integer_
  x
}

show_area_sheets <- function(cell_map = init_cell_map()) {
  out <- cell_map[, c("area_level", "area_name", "sheet"), drop = FALSE]
  print(out, row.names = FALSE)
  invisible(out)
}


expected_row_type_for_area <- function(area_name) {
  master <- make_area_master()
  hit <- master[master$area_name == area_name, , drop = FALSE]
  if (nrow(hit) != 1) stop("area_name がマスターに存在しません: ", area_name, call. = FALSE)

  if (identical(hit$area_level[1], "city")) return("計")
  if (identical(hit$area_level[1], "ward")) return("総計")
  if (identical(hit$area_level[1], "district")) return("小計")
  NA_character_
}

normalize_row_type <- function(x) {
  if (length(x) == 0 || is.na(x)) return(NA_character_)
  s <- as.character(x)
  s <- gsub("[[:space:]　]+", "", s)
  s
}

row_type_matches <- function(actual, expected) {
  actual <- normalize_row_type(actual)
  expected <- normalize_row_type(expected)
  if (is.na(actual) || is.na(expected)) return(FALSE)
  identical(actual, expected)
}

# =========================
# 確認用コンソール関数
# =========================

peek_right <- function(file_path = SOURCE_EXCEL_PATH, sheet,
                       row, col, width = 8) {
  out <- read_excel_block(
    file_path = file_path,
    sheet = sheet,
    row1 = row,
    col1 = col,
    row2 = row,
    col2 = col + width - 1
  )
  print(out, row.names = FALSE)
  invisible(out)
}

check_pair <- function(file_path = SOURCE_EXCEL_PATH, sheet,
                       household_row, household_col, row_type_row, row_type_col,
                       area_name = NULL) {
  household_raw <- read_excel_cell(file_path, sheet, household_row, household_col)
  row_type_raw <- read_excel_cell(file_path, sheet, row_type_row, row_type_col)
  expected_row_type <- if (is.null(area_name)) NA_character_ else expected_row_type_for_area(area_name)
  row_type_ok <- if (is.na(expected_row_type)) NA else row_type_matches(row_type_raw, expected_row_type)

  households_candidate <- parse_households(household_raw)
  households_total <- if (isTRUE(row_type_ok)) households_candidate else NA_integer_

  out <- data.frame(
    file_path = norm_path(file_path),
    sheet = as.character(sheet),
    household_cell = cell_addr(household_row, household_col),
    household_raw = as.character(household_raw),
    households_candidate = households_candidate,
    row_type_cell = cell_addr(row_type_row, row_type_col),
    row_type_raw = as.character(row_type_raw),
    expected_row_type = expected_row_type,
    row_type_ok = row_type_ok,
    households_total = households_total,
    stringsAsFactors = FALSE
  )
  print(out, row.names = FALSE)

  if (!isTRUE(row_type_ok)) {
    warning(
      paste0(
        "行種別が期待値と一致しません: area_name=", area_name,
        " / row_type_cell=", cell_addr(row_type_row, row_type_col),
        " / row_type_raw=", as.character(row_type_raw),
        " / expected=", expected_row_type,
        "。この行の households_total は採用しません。"
      ),
      call. = FALSE
    )
  }

  invisible(out)
}
peek_pair_window <- function(file_path = SOURCE_EXCEL_PATH, sheet,
                             check_row, check_col, value_row, value_col,
                             pad_rows = 1, pad_cols = 2) {
  r1 <- max(1L, min(check_row, value_row) - pad_rows)
  r2 <- max(check_row, value_row) + pad_rows
  c1 <- max(1L, min(check_col, value_col) - pad_cols)
  c2 <- max(check_col, value_col) + pad_cols
  out <- read_excel_block(file_path, sheet, r1, c1, r2, c2)
  print(out, row.names = FALSE)
  invisible(out)
}

find_keyword_in_sheet <- function(file_path = SOURCE_EXCEL_PATH, sheet,
                                  keyword, row_from = 1, row_to = 250,
                                  col_from = 1, col_to = 40) {
  x <- read_excel_block(file_path, sheet, row_from, col_from, row_to, col_to)
  long <- data.frame(stringsAsFactors = FALSE)
  for (nm in setdiff(names(x), ".row")) {
    tmp <- data.frame(
      row = x$.row,
      col = match(nm, vapply(seq.int(col_from, col_to), excel_col, character(1))) + col_from - 1L,
      col_letter = nm,
      value = as.character(x[[nm]]),
      stringsAsFactors = FALSE
    )
    long <- rbind(long, tmp)
  }
  long <- long[!is.na(long$value) & grepl(keyword, long$value), , drop = FALSE]
  long$cell <- mapply(cell_addr, long$row, long$col)
  long <- long[, c("cell", "row", "col", "col_letter", "value"), drop = FALSE]
  print(long, row.names = FALSE)
  invisible(long)
}

# area_nameごとのデフォルトシートで確認する。
# left/check cell は位置確認用。value cell だけを世帯数として数値化する。
confirm_area <- function(area_name,
                         check_row = NULL, check_col = NULL,
                         value_row = NULL, value_col = NULL,
                         label_row = NULL, label_col = NULL,
                         household_row = NULL, household_col = NULL,
                         sheet = NULL,
                         file_path = SOURCE_EXCEL_PATH,
                         show_window = TRUE) {
  # 旧引数名も使えるようにする。
  # 現在の運用では、label_row が対象行、label_col が世帯数の数値列、household_col が「計/総計/小計」の行種別列。
  if (is.null(check_row)) check_row <- label_row
  if (is.null(check_col)) check_col <- label_col
  if (is.null(value_row)) value_row <- household_row
  if (is.null(value_col)) value_col <- household_col
  if (is.null(value_row)) value_row <- check_row

  if (is.null(sheet)) sheet <- default_sheet_for_area(area_name)
  expected_row_type <- expected_row_type_for_area(area_name)

  message("------------------------------------------------------------")
  message("confirm_area")
  message("area_name: ", area_name)
  message("sheet: ", sheet)
  message("household_cell: ", cell_addr(check_row, check_col), "  ※世帯数として数値化するセル")
  message("row_type_cell: ", cell_addr(value_row, value_col), "  ※行種別チェック用。期待値=", expected_row_type)
  message("------------------------------------------------------------")

  out <- check_pair(
    file_path = file_path,
    sheet = sheet,
    household_row = check_row,
    household_col = check_col,
    row_type_row = value_row,
    row_type_col = value_col,
    area_name = area_name
  )

  if (isTRUE(show_window)) {
    message("[周辺確認]")
    peek_pair_window(
      file_path = file_path,
      sheet = sheet,
      check_row = check_row,
      check_col = check_col,
      value_row = value_row,
      value_col = value_col,
      pad_rows = 1,
      pad_cols = 2
    )
  }

  invisible(out)
}

# =========================
# cell_map登録関数
# =========================

set_cell <- function(cell_map, area_name,
                     sheet = NULL,
                     check_row = NULL, check_col = NULL,
                     value_row = NULL, value_col = NULL,
                     label_row = NULL, label_col = NULL,
                     household_row = NULL, household_col = NULL,
                     file_path = SOURCE_EXCEL_PATH,
                     preview = TRUE) {
  # 旧引数名も使えるようにする。
  if (is.null(check_row)) check_row <- label_row
  if (is.null(check_col)) check_col <- label_col
  if (is.null(value_row)) value_row <- household_row
  if (is.null(value_col)) value_col <- household_col
  if (is.null(value_row)) value_row <- check_row
  if (is.null(sheet)) sheet <- default_sheet_for_area(area_name)

  idx <- which(cell_map$area_name == area_name)
  if (length(idx) != 1) {
    stop("area_name がマスターに存在しない、または重複しています: ", area_name, call. = FALSE)
  }

  if (isTRUE(preview)) {
    confirm_area(
      area_name = area_name,
      check_row = check_row,
      check_col = check_col,
      value_row = value_row,
      value_col = value_col,
      sheet = sheet,
      file_path = file_path,
      show_window = FALSE
    )
  }

  cell_map$file_path[idx] <- file_path
  cell_map$sheet[idx] <- sheet
  cell_map$check_row[idx] <- as.integer(check_row)
  cell_map$check_col[idx] <- as.integer(check_col)
  cell_map$value_row[idx] <- as.integer(value_row)
  cell_map$value_col[idx] <- as.integer(value_col)
  cell_map
}

# =========================
# セル位置の手入力欄
# =========================

cell_map <- init_cell_map()

# 使い方:
#   1. 最初にこのファイル全体を source() して、関数と cell_map を読み込む。
#   2. 下の「確定登録用」の set_cell(...) を1行だけ選択して Ctrl+Enter する。
#   3. コンソールで household_raw / row_type_raw / row_type_ok / households_total を確認する。
#   4. row_type_ok が TRUE で、households_total が正しければ、その行は登録済み。
#
# 意味:
#   label_row     = 対象行。
#   label_col     = 世帯数の数値が入っている列。households_total はここから作る。
#   household_col = 行種別が入っている列。浜松市は「計」、区は「総計」、地区は「小計」かを確認する。
#   household_row = 行種別セルの行。省略時は label_row と同じ行。
#
# 例:
#   cell_map <- set_cell(cell_map, "浜松市", label_row = 12, label_col = 3, household_col = 2, sheet = SHEET_CITY)
#   cell_map <- set_cell(cell_map, "中央区", label_row = 256, label_col = 9, household_col = 8, sheet = SHEET_CHUO)

# ---- 確定登録用: 1行だけ選択して Ctrl+Enter。確認表示 + cell_map登録を同時に行う ----
# 注意:
#   label_row     = 対象行
#   label_col     = 世帯数の数値が入っている列
#   household_col = 行種別が入っている列。浜松市=計、区=総計、地区=小計でなければ採用しない
#   household_row = 省略時は label_row と同じ行
#
# ここは source() では実行されない。必要な1行だけ選択して Ctrl+Enter する。
#if (FALSE) {
cell_map <- init_cell_map()

  cell_map <- set_cell(cell_map, "浜松市", label_row = 21, label_col = 3, household_col = 2, sheet = SHEET_CITY)
  cell_map <- set_cell(cell_map, "中央区", label_row = 256, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "浜名区", label_row = 127, label_col = 9, household_col = 8, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "天竜区", label_row = 62, label_col = 9, household_col = 8, sheet = SHEET_TENRYU)
  
  cell_map <- set_cell(cell_map, "三ヶ日地区", label_row = 36, label_col = 9, household_col = 8, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "引佐地区", label_row = 64, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "細江地区", label_row = 35, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "都田地区", label_row = 15, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "新都田地区", label_row = 25, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  
  cell_map <- set_cell(cell_map, "麁玉地区", label_row = 80, label_col = 9, household_col = 8, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "赤佐地区", label_row = 129, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "中瀬地区", label_row = 114, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "浜名地区", label_row = 64, label_col = 9, household_col = 8, sheet = SHEET_HAMANA)
  cell_map <- set_cell(cell_map, "北浜地区", label_row = 99, label_col = 3, household_col = 2, sheet = SHEET_HAMANA)
  
  cell_map <- set_cell(cell_map, "中ノ町地区", label_row = 168, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "和田地区", label_row = 183, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "積志地区", label_row = 131, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "笠井地区", label_row = 159, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "蒲地区", label_row = 196, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "長上地区", label_row = 147, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  
  cell_map <- set_cell(cell_map, "伊佐見地区", label_row = 196, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "入野地区", label_row = 150, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "和地地区", label_row = 186, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "庄内地区", label_row = 172, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "神久呂地区", label_row = 209, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "篠原地区", label_row = 158, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "舞阪地区", label_row = 225, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "雄踏地区", label_row = 217, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  
  cell_map <- set_cell(cell_map, "五島地区", label_row = 238, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "可美地区", label_row = 244, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "新津地区", label_row = 248, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "河輪地区", label_row = 228, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "白脇地区", label_row = 236, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "芳川地区", label_row = 220, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "飯田地区", label_row = 261, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  
  cell_map <- set_cell(cell_map, "アクト地区", label_row = 21, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "中央地区", label_row = 29, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "佐鳴台地区", label_row = 43, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "北地区", label_row = 66, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "城北地区", label_row = 61, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "富塚地区", label_row = 46, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "曳馬地区", label_row = 131, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "江東地区", label_row = 91, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "江西地区", label_row = 109, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "県居地区", label_row = 35, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "萩丘地区", label_row = 105, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "西地区", label_row = 40, label_col = 3, household_col = 2, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "駅南地区", label_row = 26, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  cell_map <- set_cell(cell_map, "三方原地区", label_row = 253, label_col = 9, household_col = 8, sheet = SHEET_CHUO)
  
  cell_map <- set_cell(cell_map, "天竜地区", label_row = 49, label_col = 3, household_col = 2, sheet = SHEET_TENRYU)
  cell_map <- set_cell(cell_map, "春野地区", label_row = 32, label_col = 9, household_col = 8, sheet = SHEET_TENRYU)
  cell_map <- set_cell(cell_map, "佐久間地区", label_row = 64, label_col = 3, household_col = 2, sheet = SHEET_TENRYU)
  cell_map <- set_cell(cell_map, "水窪地区", label_row = 38, label_col = 9, household_col = 8, sheet = SHEET_TENRYU)
  cell_map <- set_cell(cell_map, "龍山地区", label_row = 45, label_col = 9, household_col = 8, sheet = SHEET_TENRYU)
# }

# ---- 必要なら、確定登録済み cell_map をまとめて確認 ----
if (FALSE) {
  cell_map
}

# =========================
# 抽出処理
# =========================

validate_cell_map <- function(cell_map) {
  required <- c("area_name", "file_path", "sheet", "check_row", "check_col", "value_row", "value_col")
  missing <- setdiff(required, names(cell_map))
  if (length(missing) > 0) stop("cell_map に必要列がありません: ", paste(missing, collapse = ", "), call. = FALSE)

  incomplete <- is.na(cell_map$check_row) | is.na(cell_map$check_col) |
    is.na(cell_map$value_row) | is.na(cell_map$value_col)

  if (any(incomplete) && !isTRUE(ALLOW_INCOMPLETE_CELL_MAP)) {
    stop(
      "セル未入力の地区があります。ALLOW_INCOMPLETE_CELL_MAP <- TRUE にするか、全地区のセルを入力してください: ",
      paste(cell_map$area_name[incomplete], collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

extract_one_area <- function(row) {
  incomplete <- is.na(row$check_row) | is.na(row$check_col) |
    is.na(row$value_row) | is.na(row$value_col)

  if (isTRUE(incomplete)) {
    return(data.frame(
      output_category = row$output_category,
      output_subcategory = row$output_subcategory,
      area_level = row$area_level,
      output_order_no = row$output_order_no,
      area_folder_name = row$area_folder_name,
      area_name = row$area_name,
      source_yyyy_mm = SOURCE_YYYY_MM,
      households_total = NA_integer_,
      household_cell = NA_character_,
      household_raw = NA_character_,
      households_candidate = NA_integer_,
      row_type_cell = NA_character_,
      row_type_raw = NA_character_,
      expected_row_type = expected_row_type_for_area(row$area_name),
      row_type_ok = NA,
      source_file_path = norm_path(row$file_path),
      source_sheet = as.character(row$sheet),
      extraction_status = "skipped_cell_not_set",
      extraction_note = "セル位置未入力",
      stringsAsFactors = FALSE
    ))
  }

  household_raw <- tryCatch(
    read_excel_cell(row$file_path, row$sheet, row$check_row, row$check_col),
    error = function(e) structure(NA, error_message = conditionMessage(e))
  )
  row_type_raw <- tryCatch(
    read_excel_cell(row$file_path, row$sheet, row$value_row, row$value_col),
    error = function(e) structure(NA, error_message = conditionMessage(e))
  )

  household_error <- attr(household_raw, "error_message")
  row_type_error <- attr(row_type_raw, "error_message")
  expected_row_type <- expected_row_type_for_area(row$area_name)
  row_type_ok <- row_type_matches(row_type_raw, expected_row_type)
  households_candidate <- parse_households(household_raw)
  households_total <- if (isTRUE(row_type_ok)) households_candidate else NA_integer_

  status <- "ok"
  note <- ""

  if (!is.null(household_error) || !is.null(row_type_error)) {
    status <- "error_read_cell"
    note <- paste(na.omit(c(household_error, row_type_error)), collapse = " / ")
  } else if (!isTRUE(row_type_ok)) {
    status <- "warning_row_type_mismatch"
    note <- paste0("行種別が期待値と一致しないため採用しません: row_type_raw=", as.character(row_type_raw), " / expected=", expected_row_type)
  } else if (is.na(households_candidate)) {
    status <- "error_parse_households"
    note <- "世帯数セルを数値化できません"
  }

  data.frame(
    output_category = row$output_category,
    output_subcategory = row$output_subcategory,
    area_level = row$area_level,
    output_order_no = row$output_order_no,
    area_folder_name = row$area_folder_name,
    area_name = row$area_name,
    source_yyyy_mm = SOURCE_YYYY_MM,
    households_total = households_total,
    household_cell = cell_addr(row$check_row, row$check_col),
    household_raw = as.character(household_raw),
    households_candidate = households_candidate,
    row_type_cell = cell_addr(row$value_row, row$value_col),
    row_type_raw = as.character(row_type_raw),
    expected_row_type = expected_row_type,
    row_type_ok = row_type_ok,
    source_file_path = norm_path(row$file_path),
    source_sheet = as.character(row$sheet),
    extraction_status = status,
    extraction_note = note,
    stringsAsFactors = FALSE
  )
}

extract_households <- function(cell_map) {
  validate_cell_map(cell_map)
  rows <- split(cell_map, seq_len(nrow(cell_map)))
  out <- do.call(rbind, lapply(rows, extract_one_area))
  out <- out[order(
    ifelse(out$area_level == "city", 0L, ifelse(out$area_level == "ward", 1000L, 2000L)) + out$output_order_no
  ), , drop = FALSE]
  row.names(out) <- NULL
  out
}

# =========================
# 合計整合性チェック
# =========================

make_ward_district_map <- function() {
  data.frame(
    ward_name = c(
      rep("浜名区", 10),
      rep("中央区", 35),
      rep("天竜区", 5)
    ),
    district_name = c(
      "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区",
      "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区",
      "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区",
      "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区"
    ),
    stringsAsFactors = FALSE
  )
}

get_households_value <- function(result, area_name) {
  hit <- result[result$area_name == area_name, , drop = FALSE]
  if (nrow(hit) != 1) return(NA_integer_)
  hit$households_total[1]
}

make_consistency_row <- function(check_type, parent_area, parent_value, child_areas, child_values) {
  child_values <- as.integer(child_values)
  has_na <- any(is.na(child_values)) || is.na(parent_value)
  child_sum <- if (has_na) NA_integer_ else sum(child_values)
  diff <- if (has_na) NA_integer_ else as.integer(parent_value - child_sum)
  ok <- !has_na && identical(as.integer(diff), 0L)

  note <- if (ok) {
    "ok"
  } else if (is.na(parent_value)) {
    "親エリアの世帯数がNAです"
  } else if (any(is.na(child_values))) {
    paste0("子エリアにNAがあります: ", paste(child_areas[is.na(child_values)], collapse = ", "))
  } else {
    paste0("合計不一致: ", parent_area, "=", parent_value, " / 子合計=", child_sum, " / 差=", diff)
  }

  data.frame(
    check_type = check_type,
    parent_area = parent_area,
    parent_value = as.integer(parent_value),
    child_areas = paste(child_areas, collapse = ", "),
    child_sum = as.integer(child_sum),
    difference = as.integer(diff),
    check_ok = ok,
    note = note,
    stringsAsFactors = FALSE
  )
}

validate_household_consistency <- function(result, stop_on_error = TRUE) {
  required <- c("area_name", "area_level", "households_total", "extraction_status")
  missing <- setdiff(required, names(result))
  if (length(missing) > 0) stop("result に必要列がありません: ", paste(missing, collapse = ", "), call. = FALSE)

  checks <- list()

  # まず、抽出自体が ok でない行があれば、合計検証以前に失敗とする。
  bad_extract <- result[is.na(result$extraction_status) | result$extraction_status != "ok", , drop = FALSE]
  if (nrow(bad_extract) > 0) {
    for (i in seq_len(nrow(bad_extract))) {
      checks[[length(checks) + 1L]] <- data.frame(
        check_type = "extraction_status",
        parent_area = bad_extract$area_name[i],
        parent_value = bad_extract$households_total[i],
        child_areas = NA_character_,
        child_sum = NA_integer_,
        difference = NA_integer_,
        check_ok = FALSE,
        note = paste0("抽出ステータスが ok ではありません: ", bad_extract$extraction_status[i], " / ", bad_extract$extraction_note[i]),
        stringsAsFactors = FALSE
      )
    }
  }

  # 浜松市 = 中央区 + 浜名区 + 天竜区
  ward_names <- c("中央区", "浜名区", "天竜区")
  checks[[length(checks) + 1L]] <- make_consistency_row(
    check_type = "city_vs_wards",
    parent_area = "浜松市",
    parent_value = get_households_value(result, "浜松市"),
    child_areas = ward_names,
    child_values = vapply(ward_names, function(x) get_households_value(result, x), integer(1))
  )

  # 各区 = 区内地区合計
  wdm <- make_ward_district_map()
  for (ward in ward_names) {
    ds <- wdm$district_name[wdm$ward_name == ward]
    checks[[length(checks) + 1L]] <- make_consistency_row(
      check_type = "ward_vs_districts",
      parent_area = ward,
      parent_value = get_households_value(result, ward),
      child_areas = ds,
      child_values = vapply(ds, function(x) get_households_value(result, x), integer(1))
    )
  }

  out <- do.call(rbind, checks)
  row.names(out) <- NULL

  console_box(
    title = "合計整合性チェックを実行",
    lines = c(
      "検証1: 浜松市の総世帯数 = 中央区 + 浜名区 + 天竜区 の合計か確認します。",
      "検証2: 各区の総世帯数 = その区に属する地区の合計か確認します。",
      "検証3: 抽出ステータスが ok ではない行が1件でもあれば、出力を停止します。"
    ),
    status = "info"
  )

  for (i in seq_len(nrow(out))) {
    row <- out[i, , drop = FALSE]
    label <- if (identical(row$check_type[1], "city_vs_wards")) {
      "浜松市と3区合計"
    } else if (identical(row$check_type[1], "ward_vs_districts")) {
      paste0(row$parent_area[1], "と配下地区合計")
    } else {
      paste0("抽出ステータス: ", row$parent_area[1])
    }

    lines <- c(
      paste0("対象: ", row$parent_area[1]),
      paste0("親エリアの世帯数: ", fmt_int(row$parent_value[1])),
      paste0("比較対象の合計: ", fmt_int(row$child_sum[1])),
      paste0("差分: ", fmt_int(row$difference[1])),
      paste0("判定: ", if (isTRUE(row$check_ok[1])) "一致" else "不一致または抽出不備"),
      paste0("内容: ", row$note[1])
    )
    console_box(
      title = label,
      lines = lines,
      status = if (isTRUE(row$check_ok[1])) "ok" else "error"
    )
  }

  failed <- out[!isTRUE(out$check_ok) & (is.na(out$check_ok) | out$check_ok == FALSE), , drop = FALSE]
  if (nrow(failed) > 0) {
    msg <- paste0(
      "合計整合性チェックに失敗しました。CSV/RDSは作成しません。\n",
      paste(paste0("- ", failed$check_type, " / ", failed$parent_area, " / ", failed$note), collapse = "\n")
    )
    warning(msg, call. = FALSE)
    if (isTRUE(stop_on_error)) stop(msg, call. = FALSE)
  }

  invisible(out)
}

run_export <- function(cell_map) {
  console_box(
    title = "42工程を開始",
    lines = c(
      paste0("Excel入力: ", norm_path(SOURCE_EXCEL_PATH)),
      paste0("固定出力先ルート: ", norm_path(EXPORT_ROOT)),
      "処理順: Excelセル抽出 → 行種別チェック → 合計整合性チェック → CSV/RDS作成"
    ),
    status = "info"
  )

  result <- extract_households(cell_map)

  # ここで合計整合性を検証する。
  # 1. 浜松市 = 中央区 + 浜名区 + 天竜区
  # 2. 各区 = その区に属する地区の合計
  # 3. 抽出ステータスが ok でない行があれば失敗
  # 失敗した場合は、この時点で stop するため、出力フォルダもCSV/RDSも作成しない。
  consistency_check <- validate_household_consistency(result, stop_on_error = TRUE)

  run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
  run_root <- file.path(EXPORT_ROOT, run_id)
  mkdir_p(run_root)

  if ("csv" %in% EXPORT_OUTPUT_FORMATS) {
    write_csv_utf8_bom(result, file.path(run_root, "latest_households_by_area.csv"))
    write_csv_utf8_bom(cell_map, file.path(run_root, "audit_cell_map.csv"))
    write_csv_utf8_bom(consistency_check, file.path(run_root, "household_consistency_check.csv"))
  }

  if ("rds" %in% EXPORT_OUTPUT_FORMATS) {
    saveRDS(result, file.path(run_root, "latest_households_by_area.rds"), compress = FALSE)
    saveRDS(cell_map, file.path(run_root, "audit_cell_map.rds"), compress = FALSE)
    saveRDS(consistency_check, file.path(run_root, "household_consistency_check.rds"), compress = FALSE)
  }

  console_box(
    title = "42工程 完了: CSV/RDSを作成しました",
    lines = c(
      paste0("出力先: ", norm_path(run_root)),
      paste0("出力件数: ", nrow(result), "件"),
      paste0("抽出OK: ", sum(result$extraction_status == "ok", na.rm = TRUE), "件"),
      paste0("警告・エラー・未入力: ", sum(result$extraction_status != "ok", na.rm = TRUE), "件"),
      "合計整合性: すべて一致。浜松市=3区合計、各区=配下地区合計を確認済み。",
      "作成ファイル: latest_households_by_area.csv / .rds",
      "作成ファイル: audit_cell_map.csv / .rds",
      "作成ファイル: household_consistency_check.csv / .rds"
    ),
    status = "ok"
  )

  invisible(result)
}

# =========================
# RStudioでの確認例
# =========================

if (FALSE) {
  # 文字検索
  find_keyword_in_sheet(sheet = SHEET_CITY, keyword = "浜松市")
  find_keyword_in_sheet(sheet = SHEET_HAMANA, keyword = "三ヶ日")

  # 右方向確認
  peek_right(sheet = SHEET_CITY, row = 10, col = 3, width = 8)

  # 確認だけ。旧名でも可。
  confirm_area("浜松市", label_row = 12, label_col = 3, household_col = 2, sheet = SHEET_CITY)

  # 登録。旧名でも可。
  cell_map <- set_cell(cell_map, "浜松市", label_row = 12, label_col = 3, household_col = 2, sheet = SHEET_CITY)

  # 全件入力後に出力。
  result <- run_export(cell_map)
}

