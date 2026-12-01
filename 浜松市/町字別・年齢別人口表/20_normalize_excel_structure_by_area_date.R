# -*- coding: UTF-8 -*-
# v3.2: 非結合中間Excel化 + 市区シート出力 + シート別名解決強化 + 期間連続性監査
# 20_normalize_excel_structure_by_area_date.R
#
# 工程番号:
#   00 = Pythonダウンローダーによる取得・凍結
#   10 = 作業コピー作成 + ファイル名監査 + リネーム計画作成
#   11 = 承認済みリネーム計画に基づくリネーム
#   20 = Excel内部構造の正規化 + 地区ごとの年月別シート化
#
# 目的:
#   11_rename_files_from_plan.R が作成した正規化済みExcelファイル群を入力にし、
#   行政Excelの結合セル・装飾的レイアウトを含むシートを、結合セルを持たない中間Excelへ変換する。
#
# この工程で行うこと:
#   - 11工程の最新runを入力にする。
#   - 原本 archive と 10工程・11工程の出力は編集しない。
#   - 入力Excelは .xls / .xlsx を区別せず readxl::read_excel() で同じ条件で読む。
#   - 結合セル由来の空欄は下方向・右方向とも補完しない。
#   - 出力時は openxlsx::writeData() で通常セルとして書き出し、結合セルを作らない。
#   - 再編前・再編後・政令指定都市移行前の行政区分に応じて、
#     そのファイルに含まれるべき地区シートを検査する。
#   - 地区ごとに1つのExcelブックを作成し、各年月を YYYY-MM のシートとして格納する。
#   - 東地区は名称変更としてアクト地区へ寄せる。
#   - 三ヶ日地区 / 三ケ日地区 / 三ヶ日町 / 三ケ日町 / 三ヶ日 / 三ケ日 は同一地区として扱う。
#   - 花川地区は萩丘地区へ合算せず、独立した旧地区として保持し、定義変更を監査ログへ残す。
#   - 2006-10以降、旧市町村地区・旧浜松市地区に属する地区の04/10半年ごとの連続性を監査する。
#   - 想定外シートはすべてCSVに出し、特にシート名に「地区」を含むもの、または既知地区名に一致するものは警告として別CSVにも出す。
#
# この工程でまだ行わないこと:
#   - area_name / age / sex / population の縦持ち分析データ化。
#   - 年齢階級や人口値の意味解釈。
#   - 合計行・小計行の除去。
#
# 重要:
#   20工程は「非結合の中間ブック」を作る工程である。
#   値の補完・人口値の再集計・最終分析用データセット化は、後続工程で行う。

# =========================
# 設定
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

DOWNLOAD_SCRIPT_NAME <- "00_download_町字別・年齢別人口表_浜松市.py"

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

has_rename_under_project <- function(root) {
  dir.exists(file.path(root, "data", "derived", "11_rename")) ||
    dir.exists(file.path(root, "data", "archive"))
}

find_project_root <- function() {
  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates <- candidates[vapply(candidates, has_download_script, logical(1))]
  if (length(candidates) > 0) return(candidates[1])

  search_roots <- unique(c(SCRIPT_DIR, getwd()))
  found <- character(0)
  for (sr in search_roots) {
    if (!dir.exists(sr)) next
    x <- list.files(sr, pattern = paste0("^", DOWNLOAD_SCRIPT_NAME, "$"), recursive = TRUE, full.names = TRUE)
    found <- c(found, x)
  }
  found <- unique(normalizePath(found, winslash = "/", mustWork = FALSE))
  if (length(found) > 0) return(dirname(found[1]))

  candidates2 <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates2 <- candidates2[vapply(candidates2, has_rename_under_project, logical(1))]
  if (length(candidates2) > 0) return(candidates2[1])

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "このRスクリプトは ", DOWNLOAD_SCRIPT_NAME, " と同じ階層、またはその上位階層から実行してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

PROJECT_ROOT <- find_project_root()
DATA_ROOT <- file.path(PROJECT_ROOT, "data")
DERIVED_ROOT <- file.path(DATA_ROOT, "derived")
RENAME_ROOT <- file.path(DERIVED_ROOT, "11_rename")

# 20工程の成果物は、後続工程で使う「正規化済み中間データ」である。
# 10/11工程の監査・作業派生成果とは性格が異なるため、derived ではなく data/normalized 配下に出す。
NORMALIZED_ROOT <- file.path(DATA_ROOT, "normalized")
NORMALIZE_ROOT <- file.path(NORMALIZED_ROOT, "20_excel_structure")

# NULLなら最新の11_rename runを使用。
# 固定したい場合は、以下のように明示してください。
# RENAME_RUN_DIR <- "data/derived/11_rename/20260503_123456"
RENAME_RUN_DIR <- NULL

# 厳格性の設定。
# 20工程は中間データ作成なので、未知シート・欠落シートは原則CSVへ記録し、停止まではしない。
# 一方、読み込みエラーや同一地区・同一年月の重複は、後続データの破壊につながるため停止を推奨する。
STOP_IF_UNPARSED_INPUT_FILE <- TRUE
STOP_IF_READ_ERRORS <- TRUE
STOP_IF_DUPLICATE_AREA_DATE <- TRUE
STOP_IF_MISSING_EXPECTED_SHEETS <- FALSE
STOP_IF_UNEXPECTED_SHEETS <- FALSE
STOP_IF_NO_OUTPUT_WORKBOOKS <- TRUE

# 2006-10以降、旧市町村地区・旧浜松市地区に属する地区について、
# 04/10の半年ごとの出力シート連続性を監査する。
# 初回は監査CSVを確認するため FALSE 推奨。
STOP_IF_CONTINUITY_MISSING <- FALSE
CONTINUITY_START_YYYY_MM <- "2006-10"

# 入力Excelは .xls / .xlsx を区別せず readxl で読む。
# 結合セル由来の空欄は補完しない。
# 20工程では「非結合の中間Excelへ書き出す」ことを優先し、値の推定補完は行わない。
FILL_MERGED_CELL_BLANKS <- FALSE

# テスト実行用。
# NULLなら全ファイルを対象にする。例: DEBUG_MAX_FILES <- 5L
DEBUG_MAX_FILES <- NULL

# character(0)なら全地区を対象にする。例: c("三ヶ日地区")
# ここで指定する場合、東地区はアクト地区の別名として扱われる。
DEBUG_TARGET_AREAS <- character(0)

# セル内改行・全角空白などを整理する。
# これは中間Excelの可読性・機械処理性を上げるための軽い文字列正規化であり、
# 地区名や数値の意味解釈までは行わない。
NORMALIZE_CELL_TEXT <- TRUE
CELL_NEWLINE_REPLACEMENT <- " "

# 出力ブック名の形式。
# 例: 01_三ヶ日地区.xlsx
OUTPUT_WORKBOOK_PREFIX_WITH_ORDER <- TRUE

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("digest")
ensure_package("jsonlite")
ensure_package("openxlsx")
ensure_package("readxl")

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
  out <- as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)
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

  stop(sprintf("CSVを読み込めませんでした。文字コードを確認してください: %s", path), call. = FALSE)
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

  if (!ok || !file.exists(tmp)) {
    stop("CSV一時ファイルの作成に失敗しました: ", tmp, call. = FALSE)
  }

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
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

script_sha256 <- function(path) {
  if (is.na(path) || !file.exists(path)) return(NA_character_)
  sha256_file(path)
}

as_logical_safe <- function(x) {
  tolower(as.character(x)) %in% c("true", "t", "1", "yes", "y")
}

latest_rename_run_dir <- function(rename_root) {
  if (!dir.exists(rename_root)) stop(sprintf("RENAME_ROOT が存在しません: %s", rename_root), call. = FALSE)

  required_files <- c(
    "process_manifest.json",
    "post_rename_audit.csv",
    "post_rename_irregularities.csv",
    "dataset_file_lineage.csv",
    "dataset_file_lineage_missing_files.csv"
  )

  candidates <- list.dirs(rename_root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) {
    all(file.exists(file.path(d, required_files)))
  }, logical(1))
  candidates <- candidates[complete]

  if (length(candidates) == 0) {
    stop("完了済みの 11_rename run が見つかりません。先に11を正常完了させてください。", call. = FALSE)
  }
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

sanitize_filename_part <- function(x) {
  x <- as.character(x)
  x <- gsub("[\\\\/:*?\"<>|]", "_", x, perl = TRUE)
  x <- gsub("[[:space:]　]+", "", x, perl = TRUE)
  x
}

# =========================
# 行政区・地区シート定義
# =========================

# ユーザー指定の「全地区」定義。
# ここに含めた地区だけを、地区別ブック作成の対象にする。
order_admin_area_pre_ward_reorg <- list()
order_admin_area_pre_ward_reorg[["北区"]] <- c("北区", "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "三方原地区")
order_admin_area_pre_ward_reorg[["東区"]] <- c("東区", "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区")
order_admin_area_pre_ward_reorg[["西区"]] <- c("西区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区")
order_admin_area_pre_ward_reorg[["南区"]] <- c("南区", "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区")
order_admin_area_pre_ward_reorg[["中区"]] <- c("中区", "東地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "花川地区", "萩丘地区", "西地区", "駅南地区")
order_admin_area_pre_ward_reorg[["浜北区"]] <- c("浜北区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区")
order_admin_area_pre_ward_reorg[["天竜区"]] <- c("天竜区", "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")

order_admin_area_post_ward_reorg <- list()
order_admin_area_post_ward_reorg[["浜名区"]] <- c("浜名区", "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区")
order_admin_area_post_ward_reorg[["中央区"]] <- c("中央区", "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区", "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区")
order_admin_area_post_ward_reorg[["天竜区"]] <- c("天竜区", "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")

order_admin_area_pre_designated_city <- list()
order_admin_area_pre_designated_city[["旧市町村地区"]] <- c("三ヶ日地区", "引佐地区", "細江地区", "三方原地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区", "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区", "舞阪地区", "雄踏地区")
order_admin_area_pre_designated_city[["旧浜松市地区"]] <- c("中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "花川地区", "東地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "都田地区", "新都田地区")

# 00工程の政令指定都市移行前ファイルは、実フォルダ上では以下の3分類になっている。
# そのため、ユーザー指定の2分類とは別に、実フォルダ名に合わせた期待シート定義を持たせる。
pre_designated_source_groups <- list()
pre_designated_source_groups[["浜松市、中央～江東"]] <- c("浜松市", "中央地区", "西地区", "城北地区", "北地区", "東地区", "駅南地区", "県居地区", "入野地区", "佐鳴台地区", "富塚地区", "萩丘地区", "曳馬地区", "江東地区")
pre_designated_source_groups[["白脇～可美"]] <- c("白脇地区", "江西地区", "新津地区", "篠原地区", "庄内地区", "和地地区", "伊佐見地区", "神久呂地区", "都田地区", "新都田地区", "三方原地区", "花川地区", "積志地区", "長上地区", "笠井地区", "中ノ町地区", "和田地区", "蒲地区", "飯田地区", "芳川地区", "河輪地区", "五島地区", "可美地区")
pre_designated_source_groups[["浜名～龍山"]] <- c("浜名地区", "北浜地区", "中瀬地区", "赤佐地区", "麁玉地区", "天竜地区", "舞阪地区", "雄踏地区", "細江地区", "引佐地区", "三ヶ日地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")

# 浜松市全体ファイルに含まれる市シートも、地区シートと同様に1ブック化する。
city_source_groups <- list()
city_source_groups[["再編前::浜松市"]] <- c("浜松市")
city_source_groups[["再編後::浜松市"]] <- c("浜松市")

# 実際のファイル配置（era_dir + district_dir）から、期待される地区シートを引くための辞書。
expected_sheets_by_source_group <- list()
for (nm in names(order_admin_area_pre_ward_reorg)) {
  expected_sheets_by_source_group[[paste("再編前", nm, sep = "::")]] <- order_admin_area_pre_ward_reorg[[nm]]
}
for (nm in names(order_admin_area_post_ward_reorg)) {
  expected_sheets_by_source_group[[paste("再編後", nm, sep = "::")]] <- order_admin_area_post_ward_reorg[[nm]]
}
for (nm in names(pre_designated_source_groups)) {
  expected_sheets_by_source_group[[paste("政令指定都市移行前", nm, sep = "::")]] <- pre_designated_source_groups[[nm]]
}
for (nm in names(city_source_groups)) {
  expected_sheets_by_source_group[[nm]] <- city_source_groups[[nm]]
}
for (nm in names(order_admin_area_pre_designated_city)) {
  expected_sheets_by_source_group[[paste("政令指定都市移行前", nm, sep = "::")]] <- order_admin_area_pre_designated_city[[nm]]
}

# 地区名称・集計定義に関する明示ルール。
# 東地区 -> アクト地区は名称変更として扱い、出力ブックはアクト地区へ寄せる。
# 花川地区 -> 萩丘地区は集計単位変更であり、20工程では合算しない。
AREA_NAME_RULES <- data.frame(
  source_area_name = c("東地区", "三ケ日地区", "三ヶ日町", "三ケ日町", "三ヶ日", "三ケ日", "富塚地区", "富塚", "吉野地区", "花川地区"),
  canonical_area_name = c("アクト地区", "三ヶ日地区", "三ヶ日地区", "三ヶ日地区", "三ヶ日地区", "三ヶ日地区", "富塚地区", "富塚地区", "花川地区", "花川地区"),
  effective_from = c("2020-01-01", NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, "2020-01-01"),
  rule_type = c("rename", "sheet_name_alias", "sheet_name_alias", "sheet_name_alias", "sheet_name_alias", "sheet_name_alias", "old_kanji_alias", "old_kanji_alias", "historical_area_rename", "absorbed_into_other_area_not_merged_in_step20"),
  related_area_name = c(NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, NA_character_, "萩丘地区"),
  note = c(
    "令和2年1月1日から東地区はアクト地区へ名称変更。20工程では東地区シートをアクト地区ブックへ格納する。",
    "三ケ日地区は三ヶ日地区のシート名別名として扱う。",
    "三ヶ日町は三ヶ日地区のシート名別名として扱う。",
    "三ケ日町は三ヶ日地区のシート名別名として扱う。",
    "三ヶ日は三ヶ日地区のシート名別名として扱う。地区の文字が省略されているため、検出時は監査ログに記録する。",
    "三ケ日は三ヶ日地区のシート名別名として扱う。地区の文字が省略されているため、検出時は監査ログに記録する。",
    "富塚地区は富塚地区の旧字体表記として扱う。",
    "富塚は富塚地区の旧字体・地区省略表記として扱う。",
    "吉野地区は改称前名称として花川地区へ寄せる。",
    "令和2年1月1日から花川地区は萩丘地区で集計。20工程では旧花川地区を萩丘地区へ合算しない。"
  ),
  stringsAsFactors = FALSE
)

canonicalize_area_name <- function(area_name, sheet_yyyy_mm = NA_character_) {
  area_name <- as.character(area_name)
  if (area_name %in% c("東地区")) return("アクト地区")
  if (area_name %in% c("三ケ日地区", "三ヶ日町", "三ケ日町", "三ヶ日", "三ケ日")) return("三ヶ日地区")
  if (area_name %in% c("富塚地区", "富塚")) return("富塚地区")
  if (area_name %in% c("吉野地区", "吉野")) return("花川地区")
  area_name
}

# 出力対象地区の順序。
# 再編後の分類を基本順にし、再編前・政令指定都市移行前でのみ現れる地区を後ろへ追加する。
# ただし、東地区は名称変更としてアクト地区へ寄せ、東地区ブックは作らない。
raw_target_areas <- unique(c(
  unlist(order_admin_area_post_ward_reorg, use.names = FALSE),
  unlist(order_admin_area_pre_ward_reorg, use.names = FALSE),
  unlist(order_admin_area_pre_designated_city, use.names = FALSE),
  unlist(city_source_groups, use.names = FALSE)
))
ALL_TARGET_AREAS <- unique(vapply(raw_target_areas, canonicalize_area_name, character(1)))

normalize_area_key <- function(x) {
  x <- as.character(x)
  x <- gsub("[[:space:]　]+", "", x, perl = TRUE)
  x <- gsub("（.*?）", "", x, perl = TRUE)
  x <- gsub("\\(.*?\\)", "", x, perl = TRUE)
  # 「三ヶ日」「三ケ日」の大小違いを同一キーに寄せる。
  # ここでは全地区名のキー比較用にだけ変換し、出力名は canonicalize_area_name() で制御する。
  x <- gsub("ヶ", "ケ", x, fixed = TRUE)
  x <- gsub("塚", "塚", x, fixed = TRUE)
  x <- sub("地区$", "", x)
  x[x %in% c("三ケ日町")] <- "三ケ日"
  x[x %in% c("吉野")] <- "花川"
  x
}

area_key <- normalize_area_key(ALL_TARGET_AREAS)
if (any(duplicated(area_key))) {
  dup <- unique(area_key[duplicated(area_key)])
  stop(sprintf("ALL_TARGET_AREAS の正規化キーが重複しています: %s", paste(dup, collapse = ", ")), call. = FALSE)
}
CANONICAL_AREA_BY_KEY <- setNames(ALL_TARGET_AREAS, area_key)
AREA_ORDER <- setNames(seq_along(ALL_TARGET_AREAS), ALL_TARGET_AREAS)

ADMIN_UNIT_AREAS <- c("浜松市", "中区", "東区", "西区", "南区", "北区", "浜北区", "天竜区", "中央区", "浜名区")
KNOWN_IGNORED_SHEET_NAMES <- c(
  "利用上の注意", "Module1", "Module8", "Sheet1", "元データ", "連想CD",
  "浜松総合事務所", "浜北総合事務所"
)

# 出力ファイルのナンバリングは、地区・市・再編前区・再編後区で分離する。
DISTRICT_OUTPUT_AREAS <- setdiff(ALL_TARGET_AREAS, ADMIN_UNIT_AREAS)
DISTRICT_OUTPUT_ORDER <- setNames(seq_along(DISTRICT_OUTPUT_AREAS), DISTRICT_OUTPUT_AREAS)
ADMIN_CITY_ORDER <- setNames(seq_along(c("浜松市")), c("浜松市"))
ADMIN_PRE_WARD_REORG_ORDER <- setNames(
  seq_along(c("中区", "東区", "西区", "南区", "北区", "浜北区", "天竜区")),
  c("中区", "東区", "西区", "南区", "北区", "浜北区", "天竜区")
)
ADMIN_POST_WARD_REORG_ORDER <- setNames(
  seq_along(c("中央区", "浜名区", "天竜区")),
  c("中央区", "浜名区", "天竜区")
)

get_output_subcategory <- function(area_name, source_group_key) {
  source_group_key <- as.character(source_group_key)
  if (identical(area_name, "浜松市")) return("city")
  if (is.na(source_group_key)) return("admin_units_other")
  if (startsWith(source_group_key, "再編前::")) return("pre_ward_reorg")
  if (startsWith(source_group_key, "再編後::")) return("post_ward_reorg")
  "admin_units_other"
}

get_output_order <- function(area_name, output_category, output_subcategory) {
  lookup_order <- function(order_map, key) {
    if (key %in% names(order_map)) return(unname(order_map[[key]]))
    NA_integer_
  }

  if (identical(output_category, "districts")) {
    return(lookup_order(DISTRICT_OUTPUT_ORDER, area_name))
  }
  if (identical(output_subcategory, "city")) {
    return(lookup_order(ADMIN_CITY_ORDER, area_name))
  }
  if (identical(output_subcategory, "pre_ward_reorg")) {
    return(lookup_order(ADMIN_PRE_WARD_REORG_ORDER, area_name))
  }
  if (identical(output_subcategory, "post_ward_reorg")) {
    return(lookup_order(ADMIN_POST_WARD_REORG_ORDER, area_name))
  }
  NA_integer_
}

is_admin_unit_area <- function(area_name) {
  area_name %in% ADMIN_UNIT_AREAS
}

is_primary_hamamatsu_source <- function(era_dir, admin_area_dir) {
  (identical(era_dir, "政令指定都市移行前") && identical(admin_area_dir, "浜松市、中央～江東")) ||
    (identical(era_dir, "再編前") && identical(admin_area_dir, "浜松市")) ||
    (identical(era_dir, "再編後") && identical(admin_area_dir, "浜松市"))
}

classify_known_ignored_sheet <- function(sheet_name, era_dir, admin_area_dir) {
  sheet_name <- as.character(sheet_name)

  if (sheet_name %in% KNOWN_IGNORED_SHEET_NAMES) {
    return(list(
      ignore = TRUE,
      ignore_reason = "known_non_data_or_non_target_sheet",
      note = "利用上の注意・Module・消し忘れ・作業用・総合事務所など、既知の非対象シートとして無視します。"
    ))
  }

  if (identical(sheet_name, "浜松市") && !is_primary_hamamatsu_source(era_dir, admin_area_dir)) {
    return(list(
      ignore = TRUE,
      ignore_reason = "hamamatsu_sheet_outside_primary_source",
      note = "浜松市シートは、政令指定都市移行前は『浜松市、中央～江東』、再編前・再編後は『浜松市』ファイルからのみ採用します。区ファイル等に混在する浜松市シートは重複・混同防止のため無視します。"
    ))
  }

  list(ignore = FALSE, ignore_reason = NA_character_, note = NA_character_)
}

resolve_sheet_name <- function(sheet_names, area_name) {
  sheet_keys <- normalize_area_key(sheet_names)
  target_key <- normalize_area_key(area_name)
  hit <- which(sheet_keys == target_key)
  if (length(hit) == 0) {
    return(list(found = FALSE, sheet_name = NA_character_, duplicate_alias = FALSE, matched_count = 0L))
  }
  list(found = TRUE, sheet_name = sheet_names[hit[1]], duplicate_alias = length(hit) > 1, matched_count = length(hit))
}

classify_sheet_alias <- function(expected_area, actual_sheet_name) {
  if (length(actual_sheet_name) == 0 || is.na(actual_sheet_name)) {
    return(list(is_alias = FALSE, alias_type = NA_character_, note = NA_character_))
  }

  expected_area <- as.character(expected_area)
  actual_sheet_name <- as.character(actual_sheet_name)

  if (identical(expected_area, actual_sheet_name)) {
    return(list(is_alias = FALSE, alias_type = NA_character_, note = NA_character_))
  }

  if (identical(normalize_area_key(expected_area), normalize_area_key(actual_sheet_name))) {
    alias_type <- if (actual_sheet_name %in% c("富塚地区", "富塚")) {
      "old_kanji_alias"
    } else if (actual_sheet_name %in% c("吉野地区", "吉野") && expected_area %in% c("花川地区", "花川")) {
      "historical_area_rename"
    } else if (!grepl("地区", actual_sheet_name, fixed = TRUE) && grepl("地区", expected_area, fixed = TRUE)) {
      "omitted_district_suffix"
    } else {
      "sheet_name_alias"
    }

    note <- sprintf(
      "期待シート名 '%s' に対して、実シート名 '%s' を同一地区として吸収しました。",
      expected_area, actual_sheet_name
    )

    if (identical(alias_type, "omitted_district_suffix")) {
      note <- paste0(note, " 実シート名では『地区』が省略されています。")
    } else if (identical(alias_type, "old_kanji_alias")) {
      note <- paste0(note, " 実シート名は旧字体表記です。")
    } else if (identical(alias_type, "historical_area_rename")) {
      note <- paste0(note, " 吉野地区は花川地区の改称前名称として扱います。")
    }

    return(list(is_alias = TRUE, alias_type = alias_type, note = note))
  }

  list(is_alias = FALSE, alias_type = NA_character_, note = NA_character_)
}

classify_unexpected_sheet <- function(sheet_name) {
  skey <- normalize_area_key(sheet_name)
  matched_area <- if (skey %in% names(CANONICAL_AREA_BY_KEY)) CANONICAL_AREA_BY_KEY[[skey]] else NA_character_

  reason <- character(0)
  if (grepl("地区", sheet_name, fixed = TRUE)) reason <- c(reason, "contains_地区")
  if (!is.na(matched_area)) reason <- c(reason, "matches_known_area_key")

  list(
    is_area_like_sheet = length(reason) > 0,
    area_like_reason = if (length(reason) == 0) NA_character_ else paste(reason, collapse = ";"),
    matched_canonical_area = matched_area
  )
}

# =========================
# Excel読み込み・構造正規化
# =========================

normalize_cell_text <- function(df) {
  if (!NORMALIZE_CELL_TEXT || nrow(df) == 0 || ncol(df) == 0) return(df)

  for (j in seq_len(ncol(df))) {
    if (is.character(df[[j]]) || is.factor(df[[j]])) {
      x <- as.character(df[[j]])
      x <- gsub("\\r\\n|\\r|\\n", CELL_NEWLINE_REPLACEMENT, x, perl = TRUE)
      x <- gsub("\u00A0", " ", x, fixed = TRUE)
      x <- gsub("　", " ", x, fixed = TRUE)
      x <- gsub("[[:space:]]+", " ", x, perl = TRUE)
      x <- trimws(x)
      x[x == ""] <- NA_character_
      df[[j]] <- x
    }
  }
  df
}

standardize_dataframe_columns <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  if (ncol(df) > 0) names(df) <- sprintf("V%03d", seq_len(ncol(df)))
  df
}

read_sheet_normalized <- function(path, sheet_name) {
  # .xls / .xlsx を同じ条件で扱うため、入力読み込みは readxl に統一する。
  # ここでは結合セル由来の空欄を補完しない。
  # 出力時に openxlsx::writeData() で書き出すことで、結果ブックには結合セルを作らない。
  dat <- readxl::read_excel(
    path = path,
    sheet = sheet_name,
    col_names = FALSE,
    col_types = "text",
    trim_ws = FALSE,
    .name_repair = "minimal"
  )

  dat <- standardize_dataframe_columns(dat)
  dat <- normalize_cell_text(dat)

  list(
    data = dat,
    method = "readxl_common_no_fill",
    warning = NA_character_,
    rows = nrow(dat),
    cols = ncol(dat)
  )
}

# =========================
# ファイル情報の取得
# =========================

parse_canonical_filename <- function(filename) {
  filename_l <- tolower(filename)
  pattern <- "^jinkousu_areaage_([rh])([0-9]{2})-(04|10)-01_([a-z]+)\\.(xlsx?)$"
  m <- regexec(pattern, filename_l, perl = TRUE)
  x <- regmatches(filename_l, m)[[1]]
  if (length(x) == 0) {
    return(list(
      parse_status = "unparsed",
      era_symbol = NA_character_, era_year = NA_integer_, year_ad = NA_integer_,
      month = NA_character_, area_code = NA_character_, ext = tolower(sub("^.*\\.", "", filename))
    ))
  }

  era_symbol <- x[2]
  era_year <- as.integer(x[3])
  month <- x[4]
  year_ad <- if (era_symbol == "h") 1988L + era_year else 2018L + era_year

  list(
    parse_status = "parsed",
    era_symbol = era_symbol,
    era_year = era_year,
    year_ad = year_ad,
    month = month,
    area_code = x[5],
    ext = x[6]
  )
}

build_input_inventory <- function(rename_run_dir) {
  lineage_path <- file.path(rename_run_dir, "dataset_file_lineage.csv")
  lineage <- read_csv_safe(lineage_path)

  if (nrow(lineage) > 0 && all(c("renamed_rel_path", "renamed_abs_path") %in% names(lineage))) {
    # dataset_file_lineage.csv の renamed_abs_path は、11工程実行時点の絶対パスである。
    # プロジェクトフォルダを移動すると古い絶対パスは無効になるため、
    # 20工程では renamed_rel_path を RENAME_RUN_DIR 配下に再構成したパスを優先する。
    # renamed_abs_path は、相対パス側で見つからない場合のフォールバックとしてのみ使う。
    lineage$current_renamed_abs_path <- norm_path(file.path(rename_run_dir, lineage$renamed_rel_path))
    lineage$fallback_renamed_abs_path <- norm_path(lineage$renamed_abs_path)
    lineage$current_renamed_file_exists <- file.exists(lineage$current_renamed_abs_path)
    lineage$fallback_renamed_file_exists <- file.exists(lineage$fallback_renamed_abs_path)
    lineage <- lineage[lineage$current_renamed_file_exists | lineage$fallback_renamed_file_exists, , drop = FALSE]

    # 旧名ファイルが重複統合された場合、lineage上は同じrenamed_rel_pathが複数行に出る可能性がある。
    # 20工程では実ファイル単位で処理するため、renamed_rel_pathで一意化する。
    lineage <- lineage[!duplicated(lineage$renamed_rel_path), , drop = FALSE]

    rows <- vector("list", nrow(lineage))
    for (i in seq_len(nrow(lineage))) {
      rel <- lineage$renamed_rel_path[i]
      abs_path <- if (isTRUE(lineage$current_renamed_file_exists[i])) {
        lineage$current_renamed_abs_path[i]
      } else {
        lineage$fallback_renamed_abs_path[i]
      }
      parts <- strsplit(rel, "/|\\\\", perl = TRUE)[[1]]
      filename <- if (length(parts) >= 1) parts[length(parts)] else basename(abs_path)
      p <- parse_canonical_filename(filename)
      rows[[i]] <- data.frame(
        input_source = "dataset_file_lineage.csv",
        abs_path = abs_path,
        rel_path = rel,
        era_dir = if (length(parts) >= 1) parts[1] else NA_character_,
        admin_area_dir = if (length(parts) >= 2) parts[2] else NA_character_,
        month_dir = if (length(parts) >= 3) parts[3] else NA_character_,
        filename = filename,
        parse_status = p$parse_status,
        era_symbol = p$era_symbol,
        era_year = as.character(p$era_year),
        year_ad = as.character(p$year_ad),
        month = p$month,
        sheet_yyyy_mm = if (!is.na(p$year_ad) && !is.na(p$month)) sprintf("%04d-%s", p$year_ad, p$month) else NA_character_,
        area_code = p$area_code,
        ext = p$ext,
        file_size_bytes = as.character(file.info(abs_path)$size),
        renamed_sha256 = if ("renamed_sha256" %in% names(lineage)) lineage$renamed_sha256[i] else if (file.exists(abs_path)) sha256_file(abs_path) else NA_character_,
        source_snapshot_id = if ("source_snapshot_id" %in% names(lineage)) lineage$source_snapshot_id[i] else NA_character_,
        source_rel_path = if ("source_rel_path" %in% names(lineage)) lineage$source_rel_path[i] else NA_character_,
        copied_rel_path = if ("copied_rel_path" %in% names(lineage)) lineage$copied_rel_path[i] else NA_character_,
        stringsAsFactors = FALSE
      )
    }
    out <- if (length(rows) == 0) data.frame() else do.call(rbind, rows)
    return(out)
  }

  # lineageがない場合の保険。通常は通らない。
  files <- list.files(rename_run_dir, recursive = TRUE, full.names = TRUE, pattern = "\\.(xls|xlsx)$", ignore.case = TRUE)
  files <- files[!grepl("/(tools|source_pages)/", norm_path(files), ignore.case = TRUE)]
  files <- files[!grepl("snapshot\\.zip", basename(files), ignore.case = TRUE)]

  rows <- vector("list", length(files))
  for (i in seq_along(files)) {
    abs_path <- norm_path(files[i])
    rel <- rel_path(abs_path, rename_run_dir)
    parts <- strsplit(rel, "/|\\\\", perl = TRUE)[[1]]
    filename <- basename(abs_path)
    p <- parse_canonical_filename(filename)
    rows[[i]] <- data.frame(
      input_source = "file_scan_fallback",
      abs_path = abs_path,
      rel_path = rel,
      era_dir = if (length(parts) >= 1) parts[1] else NA_character_,
      admin_area_dir = if (length(parts) >= 2) parts[2] else NA_character_,
      month_dir = if (length(parts) >= 3) parts[3] else NA_character_,
      filename = filename,
      parse_status = p$parse_status,
      era_symbol = p$era_symbol,
      era_year = as.character(p$era_year),
      year_ad = as.character(p$year_ad),
      month = p$month,
      sheet_yyyy_mm = if (!is.na(p$year_ad) && !is.na(p$month)) sprintf("%04d-%s", p$year_ad, p$month) else NA_character_,
      area_code = p$area_code,
      ext = p$ext,
      file_size_bytes = as.character(file.info(abs_path)$size),
      renamed_sha256 = if (file.exists(abs_path)) sha256_file(abs_path) else NA_character_,
      source_snapshot_id = NA_character_,
      source_rel_path = NA_character_,
      copied_rel_path = NA_character_,
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0) data.frame() else do.call(rbind, rows)
}

get_expected_areas_for_file <- function(era_dir, admin_area_dir, sheet_yyyy_mm = NA_character_) {
  key <- paste(era_dir, admin_area_dir, sep = "::")
  if (!(key %in% names(expected_sheets_by_source_group))) return(character(0))

  areas <- expected_sheets_by_source_group[[key]]
  d <- suppressWarnings(as.Date(paste0(sheet_yyyy_mm, "-01")))

  # 新都田地区は2003-04以降だけ期待する。
  # それ以前は都田地区の一部として扱い、missing 扱いにしない。
  if (!is.na(d) && d < as.Date("2003-04-01")) {
    areas <- setdiff(areas, "新都田地区")
  }

  # 再編前の中区では、令和2年1月1日を境に東地区 -> アクト地区、花川地区 -> 萩丘地区で集計という変更がある。
  # 東地区は名称変更なので、時点に応じて期待シート名を切り替える。
  # 花川地区は集計単位変更なので、令和2年1月1日以後は期待シートから外すが、旧花川地区の過去シートは保持する。
  if (identical(era_dir, "再編前") && identical(admin_area_dir, "中区") && !is.na(d)) {
    if (d < as.Date("2020-01-01")) {
      areas <- setdiff(areas, "アクト地区")
      if (!("東地区" %in% areas)) areas <- c("東地区", areas)
      if (!("花川地区" %in% areas)) areas <- c(areas, "花川地区")
    } else {
      areas <- setdiff(areas, c("東地区", "花川地区"))
      if (!("アクト地区" %in% areas)) areas <- c("アクト地区", areas)
    }
  }

  unique(areas)
}


# =========================
# 期間連続性監査ユーティリティ
# =========================

yyyy_mm_to_date <- function(x) {
  suppressWarnings(as.Date(paste0(as.character(x), "-01")))
}

add_months_simple <- function(d, months) {
  y <- as.integer(format(d, "%Y"))
  m <- as.integer(format(d, "%m")) + months
  y <- y + (m - 1L) %/% 12L
  m <- ((m - 1L) %% 12L) + 1L
  as.Date(sprintf("%04d-%02d-01", y, m))
}

make_halfyear_ym_sequence <- function(start_ym, end_ym) {
  start_d <- yyyy_mm_to_date(start_ym)
  end_d <- yyyy_mm_to_date(end_ym)
  if (is.na(start_d) || is.na(end_d) || start_d > end_d) return(character(0))
  out <- character(0)
  cur <- start_d
  while (cur <= end_d) {
    mm <- format(cur, "%m")
    if (mm %in% c("04", "10")) out <- c(out, format(cur, "%Y-%m"))
    cur <- add_months_simple(cur, 6L)
  }
  out
}

build_area_period_continuity_audit <- function(read_log, continuity_start_ym = CONTINUITY_START_YYYY_MM) {
  cols <- c(
    "continuity_group", "area_name", "expected_yyyy_mm", "found", "definition_note",
    "source_rel_path", "source_sheet_name", "source_area_name"
  )
  if (nrow(read_log) == 0 || !("sheet_yyyy_mm" %in% names(read_log))) return(empty_df(cols))

  observed_ym <- read_log$sheet_yyyy_mm[grepl("^[0-9]{4}-(04|10)$", read_log$sheet_yyyy_mm)]
  if (length(observed_ym) == 0) return(empty_df(cols))

  max_ym <- max(observed_ym, na.rm = TRUE)
  base_expected_yms <- make_halfyear_ym_sequence(continuity_start_ym, max_ym)
  if (length(base_expected_yms) == 0) return(empty_df(cols))

  continuity_groups <- list(
    "旧市町村地区" = unique(vapply(order_admin_area_pre_designated_city[["旧市町村地区"]], canonicalize_area_name, character(1))),
    "旧浜松市地区" = unique(vapply(order_admin_area_pre_designated_city[["旧浜松市地区"]], canonicalize_area_name, character(1)))
  )

  rows <- list()
  n <- 0L
  for (grp in names(continuity_groups)) {
    for (area in continuity_groups[[grp]]) {
      expected_yms <- base_expected_yms
      note <- "2006-10以降、04/10半期ごとの連続性を期待。"

      # 花川地区は令和2年1月1日から萩丘地区で集計されるため、20工程では2020-01以降の花川単独シートを期待しない。
      if (identical(area, "花川地区")) {
        expected_yms <- expected_yms[yyyy_mm_to_date(expected_yms) < as.Date("2020-01-01")]
        note <- "花川地区は令和2年1月1日から萩丘地区で集計。20工程では2019-10までの連続性を期待。"
      }

      if (length(expected_yms) == 0) next
      area_log <- read_log[read_log$area_name == area, , drop = FALSE]
      for (ym in expected_yms) {
        hit <- area_log[area_log$sheet_yyyy_mm == ym, , drop = FALSE]
        n <- n + 1L
        rows[[n]] <- data.frame(
          continuity_group = grp,
          area_name = area,
          expected_yyyy_mm = ym,
          found = nrow(hit) > 0,
          definition_note = note,
          source_rel_path = if (nrow(hit) > 0) hit$source_rel_path[1] else NA_character_,
          source_sheet_name = if (nrow(hit) > 0) hit$source_sheet_name[1] else NA_character_,
          source_area_name = if (nrow(hit) > 0) hit$source_area_name[1] else NA_character_,
          stringsAsFactors = FALSE
        )
      }
    }
  }

  if (length(rows) == 0) empty_df(cols) else do.call(rbind, rows)
}

# =========================
# 実行開始
# =========================

message("PROJECT_ROOT: ", norm_path(PROJECT_ROOT))
message("RENAME_ROOT: ", norm_path(RENAME_ROOT))

if (is.null(RENAME_RUN_DIR)) {
  RENAME_RUN_DIR <- latest_rename_run_dir(RENAME_ROOT)
}
RENAME_RUN_DIR <- norm_path(RENAME_RUN_DIR)

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_root <- file.path(NORMALIZE_ROOT, run_id)
districts_dir <- file.path(run_root, "地区")
admin_units_dir <- file.path(run_root, "行政単位")
admin_city_dir <- file.path(admin_units_dir, "浜松市")
admin_pre_ward_reorg_dir <- file.path(admin_units_dir, "行政区再編前")
admin_post_ward_reorg_dir <- file.path(admin_units_dir, "行政区再編後")
audit_dir <- file.path(run_root, "audit")
mkdir_p(districts_dir)
mkdir_p(admin_units_dir)
mkdir_p(admin_city_dir)
mkdir_p(admin_pre_ward_reorg_dir)
mkdir_p(admin_post_ward_reorg_dir)
mkdir_p(audit_dir)

message("11_rename 入力: ", RENAME_RUN_DIR)
message("20_normalize_excel_structure 出力先: ", run_root)

input_process_manifest_path <- file.path(RENAME_RUN_DIR, "process_manifest.json")
input_process_manifest <- NULL
if (file.exists(input_process_manifest_path)) {
  input_process_manifest <- jsonlite::read_json(input_process_manifest_path, simplifyVector = FALSE)
}

post_irregular_path <- file.path(RENAME_RUN_DIR, "post_rename_irregularities.csv")
post_irregular <- read_csv_safe(post_irregular_path)
if (nrow(post_irregular) > 0) {
  stop(sprintf(
    "11工程後の表記揺れが残っています。20工程に進む前に post_rename_irregularities.csv を確認してください: %s",
    post_irregular_path
  ), call. = FALSE)
}

inventory <- build_input_inventory(RENAME_RUN_DIR)
if (nrow(inventory) == 0) {
  stop("11_rename run 内に処理対象Excelファイルが見つかりません。", call. = FALSE)
}

inventory$source_group_key <- paste(inventory$era_dir, inventory$admin_area_dir, sep = "::")
inventory$expected_area_count <- vapply(seq_len(nrow(inventory)), function(i) {
  length(get_expected_areas_for_file(inventory$era_dir[i], inventory$admin_area_dir[i], inventory$sheet_yyyy_mm[i]))
}, integer(1))
inventory$process_status <- ifelse(inventory$parse_status != "parsed", "unparsed_filename",
                                   ifelse(inventory$expected_area_count == 0, "skipped_no_expected_area_group", "ready"))

write_csv_utf8(inventory, file.path(audit_dir, "source_file_inventory.csv"))

unparsed <- inventory[inventory$process_status == "unparsed_filename", , drop = FALSE]
if (STOP_IF_UNPARSED_INPUT_FILE && nrow(unparsed) > 0) {
  write_csv_utf8(unparsed, file.path(audit_dir, "unparsed_input_files.csv"))
  stop(sprintf("ファイル名を解析できない入力ファイルがあります: %s", file.path(audit_dir, "unparsed_input_files.csv")), call. = FALSE)
}

# 時系列順で処理する。これにより、出力シートも基本的に年月順になる。
target_inventory <- inventory[inventory$process_status == "ready", , drop = FALSE]
target_inventory <- target_inventory[order(target_inventory$sheet_yyyy_mm, target_inventory$era_dir, target_inventory$admin_area_dir, target_inventory$rel_path), , drop = FALSE]

if (!is.null(DEBUG_MAX_FILES)) {
  target_inventory <- head(target_inventory, DEBUG_MAX_FILES)
}

if (nrow(target_inventory) == 0) {
  stop("処理対象の地区シートを含むExcelファイルがありません。source_file_inventory.csv を確認してください。", call. = FALSE)
}

area_sheets <- setNames(vector("list", length(ALL_TARGET_AREAS)), ALL_TARGET_AREAS)

sheet_presence_rows <- list()
unexpected_sheet_rows <- list()
ignored_known_sheet_rows <- list()
read_log_rows <- list()
read_error_rows <- list()
duplicate_rows <- list()
structure_warning_rows <- list()
area_rule_event_rows <- list()

presence_n <- 0L
unexpected_n <- 0L
ignored_known_n <- 0L
read_log_n <- 0L
read_error_n <- 0L
duplicate_n <- 0L
structure_warning_n <- 0L
area_rule_event_n <- 0L

for (i in seq_len(nrow(target_inventory))) {
  row <- target_inventory[i, , drop = FALSE]
  file <- row$abs_path[1]
  expected_areas <- get_expected_areas_for_file(row$era_dir[1], row$admin_area_dir[1], row$sheet_yyyy_mm[1])

  if (length(DEBUG_TARGET_AREAS) > 0) {
    debug_keys <- normalize_area_key(unique(c(DEBUG_TARGET_AREAS, vapply(DEBUG_TARGET_AREAS, canonicalize_area_name, character(1)))))
    expected_areas <- expected_areas[normalize_area_key(vapply(expected_areas, canonicalize_area_name, character(1))) %in% debug_keys |
                                     normalize_area_key(expected_areas) %in% debug_keys]
  }

  if (length(expected_areas) == 0) next

  message(sprintf(
    "[%d/%d] %s | %s | %s | %s",
    i, nrow(target_inventory), row$sheet_yyyy_mm[1], row$era_dir[1], row$admin_area_dir[1], row$filename[1]
  ))
  flush.console()

  sheet_names <- tryCatch(
    readxl::excel_sheets(file),
    error = function(e) {
      read_error_n <<- read_error_n + 1L
      read_error_rows[[read_error_n]] <<- data.frame(
        rel_path = row$rel_path[1],
        abs_path = file,
        era_dir = row$era_dir[1],
        admin_area_dir = row$admin_area_dir[1],
        sheet_yyyy_mm = row$sheet_yyyy_mm[1],
        area_name = NA_character_,
        source_sheet_name = NA_character_,
        error_stage = "excel_sheets",
        error_message = conditionMessage(e),
        stringsAsFactors = FALSE
      )
      character(0)
    }
  )

  if (length(sheet_names) == 0) next

  expected_keys <- normalize_area_key(expected_areas)

  # 期待される地区シートの有無を監査する。
  for (expected_area in expected_areas) {
    canonical_area <- canonicalize_area_name(expected_area, row$sheet_yyyy_mm[1])
    resolved <- resolve_sheet_name(sheet_names, expected_area)
    presence_n <- presence_n + 1L
    sheet_presence_rows[[presence_n]] <- data.frame(
      rel_path = row$rel_path[1],
      era_dir = row$era_dir[1],
      admin_area_dir = row$admin_area_dir[1],
      month_dir = row$month_dir[1],
      filename = row$filename[1],
      year_ad = row$year_ad[1],
      month = row$month[1],
      sheet_yyyy_mm = row$sheet_yyyy_mm[1],
      expected_area_name = expected_area,
      canonical_area_name = canonical_area,
      expected_area_key = normalize_area_key(expected_area),
      found = resolved$found,
      actual_sheet_name = resolved$sheet_name,
      duplicate_sheet_alias = resolved$duplicate_alias,
      matched_sheet_count = as.character(resolved$matched_count),
      stringsAsFactors = FALSE
    )

    if (!resolved$found) next

    if (!identical(expected_area, canonical_area)) {
      area_rule_event_n <- area_rule_event_n + 1L
      area_rule_event_rows[[area_rule_event_n]] <- data.frame(
        rel_path = row$rel_path[1],
        sheet_yyyy_mm = row$sheet_yyyy_mm[1],
        source_area_name = expected_area,
        canonical_area_name = canonical_area,
        source_sheet_name = resolved$sheet_name,
        rule_type = "rename",
        note = "東地区はアクト地区へ名称変更として扱い、出力ブックはアクト地区へ寄せる。",
        stringsAsFactors = FALSE
      )
    }

    alias_info <- classify_sheet_alias(expected_area, resolved$sheet_name)
    if (isTRUE(alias_info$is_alias)) {
      msg <- sprintf(
        "既知処理: シート名別名を吸収しました: %s | %s | %s | 期待=%s | 実シート=%s | 出力地区=%s | 種別=%s",
        row$sheet_yyyy_mm[1], row$era_dir[1], row$admin_area_dir[1],
        expected_area, resolved$sheet_name, canonical_area, alias_info$alias_type
      )
      message(msg)

      area_rule_event_n <- area_rule_event_n + 1L
      area_rule_event_rows[[area_rule_event_n]] <- data.frame(
        rel_path = row$rel_path[1],
        sheet_yyyy_mm = row$sheet_yyyy_mm[1],
        source_area_name = expected_area,
        canonical_area_name = canonical_area,
        source_sheet_name = resolved$sheet_name,
        rule_type = alias_info$alias_type,
        note = alias_info$note,
        stringsAsFactors = FALSE
      )

    }

    if (identical(canonical_area, "萩丘地区") && !is.na(suppressWarnings(as.Date(paste0(row$sheet_yyyy_mm[1], "-01")))) &&
        suppressWarnings(as.Date(paste0(row$sheet_yyyy_mm[1], "-01"))) >= as.Date("2020-01-01")) {
      area_rule_event_n <- area_rule_event_n + 1L
      area_rule_event_rows[[area_rule_event_n]] <- data.frame(
        rel_path = row$rel_path[1],
        sheet_yyyy_mm = row$sheet_yyyy_mm[1],
        source_area_name = expected_area,
        canonical_area_name = canonical_area,
        source_sheet_name = resolved$sheet_name,
        rule_type = "definition_change",
        note = "令和2年1月1日から花川地区は萩丘地区で集計される。20工程では再集計せず、定義変更として記録する。",
        stringsAsFactors = FALSE
      )
    }

    if (resolved$duplicate_alias) {
      structure_warning_n <- structure_warning_n + 1L
      structure_warning_rows[[structure_warning_n]] <- data.frame(
        rel_path = row$rel_path[1],
        sheet_yyyy_mm = row$sheet_yyyy_mm[1],
        area_name = canonical_area,
        source_sheet_name = resolved$sheet_name,
        warning_type = "duplicate_sheet_alias",
        warning_message = "同じ地区キーに一致するシート名が複数あります。先頭のシートだけを採用しました。",
        stringsAsFactors = FALSE
      )
    }

    sheet_label <- row$sheet_yyyy_mm[1]
    if (!is.null(area_sheets[[canonical_area]][[sheet_label]])) {
      duplicate_n <- duplicate_n + 1L
      duplicate_rows[[duplicate_n]] <- data.frame(
        area_name = canonical_area,
        sheet_yyyy_mm = sheet_label,
        existing_source_rel_path = area_sheets[[canonical_area]][[sheet_label]]$source_rel_path,
        duplicate_source_rel_path = row$rel_path[1],
        duplicate_source_sheet_name = resolved$sheet_name,
        stringsAsFactors = FALSE
      )
      next
    }

    normalized <- tryCatch(
      {
        message(sprintf("  読み込み中: %s -> %s", canonical_area, resolved$sheet_name))
        flush.console()
        read_sheet_normalized(file, resolved$sheet_name)
      },
      error = function(e) {
        read_error_n <<- read_error_n + 1L
        read_error_rows[[read_error_n]] <<- data.frame(
          rel_path = row$rel_path[1],
          abs_path = file,
          era_dir = row$era_dir[1],
          admin_area_dir = row$admin_area_dir[1],
          sheet_yyyy_mm = sheet_label,
          area_name = canonical_area,
          source_sheet_name = resolved$sheet_name,
          error_stage = "read_sheet_normalized",
          error_message = conditionMessage(e),
          stringsAsFactors = FALSE
        )
        NULL
      }
    )
    if (is.null(normalized)) next

    if (!is.na(normalized$warning)) {
      structure_warning_n <- structure_warning_n + 1L
      structure_warning_rows[[structure_warning_n]] <- data.frame(
        rel_path = row$rel_path[1],
        sheet_yyyy_mm = sheet_label,
        area_name = canonical_area,
        source_sheet_name = resolved$sheet_name,
        warning_type = "read_method_warning",
        warning_message = normalized$warning,
        stringsAsFactors = FALSE
      )
    }

    area_sheets[[canonical_area]][[sheet_label]] <- list(
      data = normalized$data,
      source_rel_path = row$rel_path[1],
      source_abs_path = file,
      source_sheet_name = resolved$sheet_name,
      source_area_name = expected_area,
      read_method = normalized$method,
      rows = normalized$rows,
      cols = normalized$cols,
      source_sha256 = row$renamed_sha256[1],
      source_group_key = row$source_group_key[1]
    )

    read_log_n <- read_log_n + 1L
    read_log_rows[[read_log_n]] <- data.frame(
      area_name = canonical_area,
      source_area_name = expected_area,
      sheet_yyyy_mm = sheet_label,
      source_rel_path = row$rel_path[1],
      source_sheet_name = resolved$sheet_name,
      era_dir = row$era_dir[1],
      admin_area_dir = row$admin_area_dir[1],
      month_dir = row$month_dir[1],
      year_ad = row$year_ad[1],
      month = row$month[1],
      read_method = normalized$method,
      rows = as.character(normalized$rows),
      cols = as.character(normalized$cols),
      source_sha256 = row$renamed_sha256[1],
      stringsAsFactors = FALSE
    )
  }

  # 想定外シートの監査。
  # 実際のExcelには「浜松市計」などの総数シートや注記シートがある可能性があるため、原則は停止せず記録する。
  for (s in sheet_names) {
    skey <- normalize_area_key(s)
    if (!(skey %in% expected_keys)) {
      known_ignored <- classify_known_ignored_sheet(s, row$era_dir[1], row$admin_area_dir[1])

      if (isTRUE(known_ignored$ignore)) {
        ignored_known_n <- ignored_known_n + 1L
        ignored_known_sheet_rows[[ignored_known_n]] <- data.frame(
          rel_path = row$rel_path[1],
          era_dir = row$era_dir[1],
          admin_area_dir = row$admin_area_dir[1],
          sheet_yyyy_mm = row$sheet_yyyy_mm[1],
          ignored_sheet_name = s,
          ignored_sheet_key = skey,
          ignore_reason = known_ignored$ignore_reason,
          note = known_ignored$note,
          stringsAsFactors = FALSE
        )
        next
      }

      unexpected_n <- unexpected_n + 1L
      unexpected_info <- classify_unexpected_sheet(s)
      is_area_like_sheet <- unexpected_info$is_area_like_sheet
      unexpected_sheet_rows[[unexpected_n]] <- data.frame(
        rel_path = row$rel_path[1],
        era_dir = row$era_dir[1],
        admin_area_dir = row$admin_area_dir[1],
        sheet_yyyy_mm = row$sheet_yyyy_mm[1],
        unexpected_sheet_name = s,
        unexpected_sheet_key = skey,
        is_area_like_sheet = is_area_like_sheet,
        area_like_reason = unexpected_info$area_like_reason,
        matched_canonical_area = unexpected_info$matched_canonical_area,
        stringsAsFactors = FALSE
      )

      msg_unexpected <- sprintf(
        "想定外処理: 想定外シートを検出しました: %s | %s | %s | %s",
        row$sheet_yyyy_mm[1], row$era_dir[1], row$admin_area_dir[1], s
      )
      message(msg_unexpected)

      if (is_area_like_sheet) {
        msg <- sprintf(
          "想定外警告: 未処理の地区候補シートがあります: %s | %s | %s | %s | 理由=%s | 推定地区=%s",
          row$sheet_yyyy_mm[1], row$era_dir[1], row$admin_area_dir[1], s,
          unexpected_info$area_like_reason,
          ifelse(is.na(unexpected_info$matched_canonical_area), "", unexpected_info$matched_canonical_area)
        )
        message(msg)
        structure_warning_n <- structure_warning_n + 1L
        structure_warning_rows[[structure_warning_n]] <- data.frame(
          rel_path = row$rel_path[1],
          sheet_yyyy_mm = row$sheet_yyyy_mm[1],
          area_name = unexpected_info$matched_canonical_area,
          source_sheet_name = s,
          warning_type = "ignored_area_like_sheet",
          warning_message = msg,
          stringsAsFactors = FALSE
        )
      }
    }
  }
}

sheet_presence_audit <- if (length(sheet_presence_rows) == 0) empty_df(c(
  "rel_path", "era_dir", "admin_area_dir", "month_dir", "filename", "year_ad", "month",
  "sheet_yyyy_mm", "expected_area_name", "canonical_area_name", "expected_area_key", "found", "actual_sheet_name",
  "duplicate_sheet_alias", "matched_sheet_count"
)) else do.call(rbind, sheet_presence_rows)

unexpected_sheets <- if (length(unexpected_sheet_rows) == 0) empty_df(c(
  "rel_path", "era_dir", "admin_area_dir", "sheet_yyyy_mm", "unexpected_sheet_name", "unexpected_sheet_key",
  "is_area_like_sheet", "area_like_reason", "matched_canonical_area"
)) else do.call(rbind, unexpected_sheet_rows)

ignored_known_sheets <- if (length(ignored_known_sheet_rows) == 0) empty_df(c(
  "rel_path", "era_dir", "admin_area_dir", "sheet_yyyy_mm", "ignored_sheet_name", "ignored_sheet_key",
  "ignore_reason", "note"
)) else do.call(rbind, ignored_known_sheet_rows)

ignored_area_like_sheets <- if (nrow(unexpected_sheets) == 0) {
  empty_df(names(unexpected_sheets))
} else {
  unexpected_sheets[as_logical_safe(unexpected_sheets$is_area_like_sheet), , drop = FALSE]
}

read_log <- if (length(read_log_rows) == 0) empty_df(c(
  "area_name", "source_area_name", "sheet_yyyy_mm", "source_rel_path", "source_sheet_name", "era_dir", "admin_area_dir",
  "month_dir", "year_ad", "month", "read_method", "rows", "cols", "source_sha256"
)) else do.call(rbind, read_log_rows)

read_errors <- if (length(read_error_rows) == 0) empty_df(c(
  "rel_path", "abs_path", "era_dir", "admin_area_dir", "sheet_yyyy_mm", "area_name",
  "source_sheet_name", "error_stage", "error_message"
)) else do.call(rbind, read_error_rows)

duplicate_area_date <- if (length(duplicate_rows) == 0) empty_df(c(
  "area_name", "sheet_yyyy_mm", "existing_source_rel_path", "duplicate_source_rel_path", "duplicate_source_sheet_name"
)) else do.call(rbind, duplicate_rows)

structure_warnings <- if (length(structure_warning_rows) == 0) empty_df(c(
  "rel_path", "sheet_yyyy_mm", "area_name", "source_sheet_name", "warning_type", "warning_message"
)) else do.call(rbind, structure_warning_rows)

area_rule_events <- if (length(area_rule_event_rows) == 0) empty_df(c(
  "rel_path", "sheet_yyyy_mm", "source_area_name", "canonical_area_name", "source_sheet_name", "rule_type", "note"
)) else do.call(rbind, area_rule_event_rows)

missing_expected_sheets <- if (nrow(sheet_presence_audit) == 0) {
  empty_df(names(sheet_presence_audit))
} else {
  sheet_presence_audit[!as_logical_safe(sheet_presence_audit$found), , drop = FALSE]
}

area_period_continuity_audit <- build_area_period_continuity_audit(read_log, CONTINUITY_START_YYYY_MM)
area_period_continuity_missing <- if (nrow(area_period_continuity_audit) == 0) {
  empty_df(names(area_period_continuity_audit))
} else {
  area_period_continuity_audit[!as_logical_safe(area_period_continuity_audit$found), , drop = FALSE]
}

write_csv_utf8(sheet_presence_audit, file.path(audit_dir, "sheet_presence_audit.csv"))
write_csv_utf8(missing_expected_sheets, file.path(audit_dir, "missing_expected_sheets.csv"))
write_csv_utf8(unexpected_sheets, file.path(audit_dir, "unexpected_sheets.csv"))
write_csv_utf8(ignored_area_like_sheets, file.path(audit_dir, "ignored_area_like_sheets.csv"))
write_csv_utf8(ignored_known_sheets, file.path(audit_dir, "ignored_known_sheets.csv"))
write_csv_utf8(read_log, file.path(audit_dir, "normalized_sheet_manifest.csv"))
write_csv_utf8(read_errors, file.path(audit_dir, "sheet_read_errors.csv"))
write_csv_utf8(duplicate_area_date, file.path(audit_dir, "duplicate_area_date.csv"))
write_csv_utf8(structure_warnings, file.path(audit_dir, "structure_warnings.csv"))
write_csv_utf8(AREA_NAME_RULES, file.path(audit_dir, "area_name_rules.csv"))
write_csv_utf8(area_rule_events, file.path(audit_dir, "area_rule_events.csv"))
write_csv_utf8(area_period_continuity_audit, file.path(audit_dir, "area_period_continuity_audit.csv"))
write_csv_utf8(area_period_continuity_missing, file.path(audit_dir, "area_period_continuity_missing.csv"))

if (STOP_IF_READ_ERRORS && nrow(read_errors) > 0) {
  stop(sprintf("Excelシートの読み込みエラーがあります。sheet_read_errors.csv を確認してください: %s", file.path(audit_dir, "sheet_read_errors.csv")), call. = FALSE)
}

if (STOP_IF_DUPLICATE_AREA_DATE && nrow(duplicate_area_date) > 0) {
  stop(sprintf("同一地区・同一年月の重複があります。duplicate_area_date.csv を確認してください: %s", file.path(audit_dir, "duplicate_area_date.csv")), call. = FALSE)
}

if (STOP_IF_MISSING_EXPECTED_SHEETS && nrow(missing_expected_sheets) > 0) {
  stop(sprintf("期待される地区シートの欠落があります。missing_expected_sheets.csv を確認してください: %s", file.path(audit_dir, "missing_expected_sheets.csv")), call. = FALSE)
}

if (STOP_IF_UNEXPECTED_SHEETS && nrow(unexpected_sheets) > 0) {
  stop(sprintf("想定外シートがあります。unexpected_sheets.csv を確認してください: %s", file.path(audit_dir, "unexpected_sheets.csv")), call. = FALSE)
}

if (STOP_IF_CONTINUITY_MISSING && nrow(area_period_continuity_missing) > 0) {
  stop(sprintf("2006-10以降の04/10連続性に欠落があります。area_period_continuity_missing.csv を確認してください: %s", file.path(audit_dir, "area_period_continuity_missing.csv")), call. = FALSE)
}

# =========================
# 地区別ブック・行政単位ブックの書き出し
# =========================

output_workbook_rows <- list()
output_sheet_rows <- list()
output_workbook_n <- 0L
output_sheet_n <- 0L

write_area_workbook <- function(area, entries, output_category, output_subcategory, output_dir) {
  if (length(entries) == 0) return(invisible(NULL))

  sheet_labels <- names(entries)
  sheet_labels <- sheet_labels[order(sheet_labels)]

  output_order_no <- get_output_order(area, output_category, output_subcategory)
  if (is.na(output_order_no)) {
    output_order_no <- length(output_workbook_rows) + 1L
  }

  filename_body <- sanitize_filename_part(area)
  output_filename <- if (OUTPUT_WORKBOOK_PREFIX_WITH_ORDER) {
    sprintf("%02d_%s.xlsx", output_order_no, filename_body)
  } else {
    sprintf("%s.xlsx", filename_body)
  }
  output_path <- file.path(output_dir, output_filename)

  mkdir_p(dirname(output_path))
  if (file.exists(output_path)) {
    stop(sprintf("出力先ファイルが既に存在します。上書き防止のため停止します: %s", output_path), call. = FALSE)
  }

  wb <- openxlsx::createWorkbook()

  for (sheet_label in sheet_labels) {
    ent <- entries[[sheet_label]]
    openxlsx::addWorksheet(wb, sheetName = sheet_label)
    openxlsx::writeData(
      wb,
      sheet = sheet_label,
      x = ent$data,
      colNames = FALSE,
      rowNames = FALSE,
      keepNA = FALSE
    )

    output_sheet_n <<- output_sheet_n + 1L
    output_sheet_rows[[output_sheet_n]] <<- data.frame(
      area_name = area,
      output_category = output_category,
      output_subcategory = output_subcategory,
      output_workbook = output_filename,
      output_sheet = sheet_label,
      source_rel_path = ent$source_rel_path,
      source_sheet_name = ent$source_sheet_name,
      source_area_name = ent$source_area_name,
      read_method = ent$read_method,
      rows = as.character(ent$rows),
      cols = as.character(ent$cols),
      source_sha256 = ent$source_sha256,
      stringsAsFactors = FALSE
    )
  }

  openxlsx::saveWorkbook(wb, output_path, overwrite = FALSE)
  output_sha256 <- sha256_file(output_path)

  output_workbook_n <<- output_workbook_n + 1L
  output_workbook_rows[[output_workbook_n]] <<- data.frame(
    area_name = area,
    output_order = as.character(output_order_no),
    output_category = output_category,
    output_subcategory = output_subcategory,
    output_workbook = output_filename,
    output_abs_path = norm_path(output_path),
    output_rel_path = rel_path(output_path, run_root),
    sheet_count = as.character(length(sheet_labels)),
    first_sheet = sheet_labels[1],
    last_sheet = sheet_labels[length(sheet_labels)],
    output_sha256 = output_sha256,
    stringsAsFactors = FALSE
  )

  invisible(NULL)
}

for (area in ALL_TARGET_AREAS) {
  entries <- area_sheets[[area]]
  if (length(entries) == 0) next

  if (!is_admin_unit_area(area)) {
    write_area_workbook(
      area = area,
      entries = entries,
      output_category = "districts",
      output_subcategory = "districts",
      output_dir = districts_dir
    )
    next
  }

  subcategories <- unique(vapply(entries, function(ent) {
    get_output_subcategory(area, ent$source_group_key)
  }, character(1)))

  preferred_subcategories <- c("city", "pre_ward_reorg", "post_ward_reorg", "admin_units_other")
  subcategories <- preferred_subcategories[preferred_subcategories %in% subcategories]

  for (output_subcategory in subcategories) {
    sub_entries <- entries[vapply(entries, function(ent) {
      identical(get_output_subcategory(area, ent$source_group_key), output_subcategory)
    }, logical(1))]

    output_dir <- switch(
      output_subcategory,
      city = admin_city_dir,
      pre_ward_reorg = admin_pre_ward_reorg_dir,
      post_ward_reorg = admin_post_ward_reorg_dir,
      file.path(admin_units_dir, output_subcategory)
    )

    write_area_workbook(
      area = area,
      entries = sub_entries,
      output_category = "admin_units",
      output_subcategory = output_subcategory,
      output_dir = output_dir
    )
  }
}

output_workbook_manifest <- if (length(output_workbook_rows) == 0) empty_df(c(
  "area_name", "output_order", "output_category", "output_subcategory", "output_workbook",
  "output_abs_path", "output_rel_path", "sheet_count", "first_sheet", "last_sheet", "output_sha256"
)) else do.call(rbind, output_workbook_rows)

output_sheet_manifest <- if (length(output_sheet_rows) == 0) empty_df(c(
  "area_name", "output_category", "output_subcategory", "output_workbook", "output_sheet",
  "source_rel_path", "source_sheet_name", "source_area_name", "read_method", "rows", "cols", "source_sha256"
)) else do.call(rbind, output_sheet_rows)

write_csv_utf8(output_workbook_manifest, file.path(audit_dir, "output_workbook_manifest.csv"))
write_csv_utf8(output_sheet_manifest, file.path(audit_dir, "output_sheet_manifest.csv"))

if (STOP_IF_NO_OUTPUT_WORKBOOKS && nrow(output_workbook_manifest) == 0) {
  stop("地区別・行政単位別出力ブックが1件も作成されませんでした。監査CSVを確認してください。", call. = FALSE)
}

# =========================
# process_manifest / README
# =========================

process_manifest <- list(
  process = list(
    step_no = "20",
    step_name = "normalize_excel_structure_by_area_date",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    r_version = R.version.string,
    packages = list(
      digest = as.character(utils::packageVersion("digest")),
      jsonlite = as.character(utils::packageVersion("jsonlite")),
      openxlsx = as.character(utils::packageVersion("openxlsx")),
      readxl = as.character(utils::packageVersion("readxl"))
    )
  ),
  input = list(
    rename_run_dir = RENAME_RUN_DIR,
    rename_process_manifest = if (file.exists(input_process_manifest_path)) norm_path(input_process_manifest_path) else NA_character_,
    inherited_lineage = if (!is.null(input_process_manifest)) input_process_manifest$input else NULL
  ),
  output = list(
    run_root = norm_path(run_root),
    districts_dir = norm_path(districts_dir),
    admin_units_dir = norm_path(admin_units_dir),
    admin_city_dir = norm_path(admin_city_dir),
    admin_pre_ward_reorg_dir = norm_path(admin_pre_ward_reorg_dir),
    admin_post_ward_reorg_dir = norm_path(admin_post_ward_reorg_dir),
    audit_dir = norm_path(audit_dir),
    source_file_inventory_csv = norm_path(file.path(audit_dir, "source_file_inventory.csv")),
    sheet_presence_audit_csv = norm_path(file.path(audit_dir, "sheet_presence_audit.csv")),
    missing_expected_sheets_csv = norm_path(file.path(audit_dir, "missing_expected_sheets.csv")),
    unexpected_sheets_csv = norm_path(file.path(audit_dir, "unexpected_sheets.csv")),
    ignored_area_like_sheets_csv = norm_path(file.path(audit_dir, "ignored_area_like_sheets.csv")),
    ignored_known_sheets_csv = norm_path(file.path(audit_dir, "ignored_known_sheets.csv")),
    normalized_sheet_manifest_csv = norm_path(file.path(audit_dir, "normalized_sheet_manifest.csv")),
    sheet_read_errors_csv = norm_path(file.path(audit_dir, "sheet_read_errors.csv")),
    duplicate_area_date_csv = norm_path(file.path(audit_dir, "duplicate_area_date.csv")),
    structure_warnings_csv = norm_path(file.path(audit_dir, "structure_warnings.csv")),
    area_name_rules_csv = norm_path(file.path(audit_dir, "area_name_rules.csv")),
    area_rule_events_csv = norm_path(file.path(audit_dir, "area_rule_events.csv")),
    area_period_continuity_audit_csv = norm_path(file.path(audit_dir, "area_period_continuity_audit.csv")),
    area_period_continuity_missing_csv = norm_path(file.path(audit_dir, "area_period_continuity_missing.csv")),
    output_workbook_manifest_csv = norm_path(file.path(audit_dir, "output_workbook_manifest.csv")),
    output_sheet_manifest_csv = norm_path(file.path(audit_dir, "output_sheet_manifest.csv"))
  ),
  checks = list(
    input_excel_files = nrow(inventory),
    ready_input_excel_files = nrow(target_inventory),
    skipped_no_expected_area_group = sum(inventory$process_status == "skipped_no_expected_area_group"),
    unparsed_input_files = nrow(unparsed),
    expected_sheet_checks = nrow(sheet_presence_audit),
    missing_expected_sheets = nrow(missing_expected_sheets),
    unexpected_sheets = nrow(unexpected_sheets),
    ignored_area_like_sheets = nrow(ignored_area_like_sheets),
    ignored_known_sheets = nrow(ignored_known_sheets),
    normalized_sheets = nrow(read_log),
    read_errors = nrow(read_errors),
    duplicate_area_date = nrow(duplicate_area_date),
    structure_warnings = nrow(structure_warnings),
    area_rule_events = nrow(area_rule_events),
    area_period_continuity_missing = nrow(area_period_continuity_missing),
    output_workbooks = nrow(output_workbook_manifest),
    output_sheets = nrow(output_sheet_manifest)
  ),
  policy = list(
    archive_is_immutable = TRUE,
    input_11_rename_is_immutable = TRUE,
    output_overwrite_is_disabled = TRUE,
    input_excel_read_engine = "readxl_common",
    fill_merged_cell_blanks = FILL_MERGED_CELL_BLANKS,
    merged_cell_blanks_are_not_filled = !FILL_MERGED_CELL_BLANKS,
    output_workbooks_do_not_create_merged_cells = TRUE,
    stop_if_unparsed_input_file = STOP_IF_UNPARSED_INPUT_FILE,
    stop_if_read_errors = STOP_IF_READ_ERRORS,
    stop_if_duplicate_area_date = STOP_IF_DUPLICATE_AREA_DATE,
    stop_if_missing_expected_sheets = STOP_IF_MISSING_EXPECTED_SHEETS,
    stop_if_unexpected_sheets = STOP_IF_UNEXPECTED_SHEETS,
    stop_if_continuity_missing = STOP_IF_CONTINUITY_MISSING,
    continuity_start_yyyy_mm = CONTINUITY_START_YYYY_MM
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

readme <- c(
  "# 20 normalize excel structure result",
  "",
  paste0("rename_run_dir: ", RENAME_RUN_DIR),
  paste0("run_root: ", norm_path(run_root)),
  "",
  "## rule",
  "This step reads canonicalized Excel files produced by 11_rename_files_from_plan.R.",
  "The original archive under data/archive is not modified.",
  "The 10_copy_audit and 11_rename outputs are not modified.",
  "This step creates intermediate Excel workbooks by area, with YYYY-MM sheets.",
  "This step does not create final tidy analysis data.",
  "",
  "## normalization",
  "Input .xls and .xlsx files are both read with readxl::read_excel() under the same conditions.",
  "Merged-cell blanks are not filled down or right. Values are preserved only where readxl reads them.",
  "Output workbooks are written with ordinary cells only; this step does not create merged cells.",
  "Cell text is lightly normalized: internal newlines and repeated whitespace are replaced by single spaces.",
  "East district sheets are stored in the Act district workbook as a rename rule.",
  "Mikkabi district sheet aliases such as 三ケ日地区 are treated as 三ヶ日地区.",
  "Ward and city sheets such as 浜松市, 中区, 浜名区, 中央区 are written under 行政単位/.",
  "Administrative unit workbooks are split into 行政単位/浜松市, 行政単位/行政区再編前, and 行政単位/行政区再編後.",
  "富塚地区 is treated as 富塚地区, and 吉野地区 is treated as historical name of 花川地区.",
  "新都田地区 is expected only from 2003-04 onward; earlier periods are not treated as missing.",
  "Hanakawa district is not merged into Hagioka in this step; the area definition change is logged for downstream processing.",
  "Area-period continuity from 2006-10 is audited for old municipality and old Hamamatsu city area groups.",
  "",
  "## outputs",
  "地区/: one workbook per district. Each workbook contains YYYY-MM sheets.",
  "行政単位/浜松市/: one workbook for city-wide sheets.",
  "行政単位/行政区再編前/: one workbook per pre-ward-reorganization ward.",
  "行政単位/行政区再編後/: one workbook per post-ward-reorganization ward.",
  "audit/source_file_inventory.csv: input file inventory inherited from 11 lineage.",
  "audit/sheet_presence_audit.csv: expected sheet presence by file.",
  "audit/missing_expected_sheets.csv: expected area sheets not found.",
  "audit/unexpected_sheets.csv: sheets not expected for that source group after excluding known non-target sheets.",
  "audit/ignored_area_like_sheets.csv: unexpected sheets whose names contain 地区 or match known area keys even without 地区 suffix. These require manual confirmation.",
  "audit/ignored_known_sheets.csv: known non-data or non-target sheets intentionally ignored without warning, including usage notes, Module sheets, work sheets, 総合事務所 sheets, and 浜松市 sheets outside the primary source.",
  "audit/normalized_sheet_manifest.csv: successfully read and normalized sheets.",
  "audit/sheet_read_errors.csv: read errors. Should be empty.",
  "audit/duplicate_area_date.csv: duplicate area + YYYY-MM conflicts. Should be empty.",
  "audit/structure_warnings.csv: unexpected non-fatal structure warnings only.",
  "audit/area_name_rules.csv: static known area rename and definition-change rules used by this step.",
  "audit/area_rule_events.csv: observed applications of known area rename or definition-change rules.",
  "audit/area_period_continuity_audit.csv: expected 04/10 half-year continuity from 2006-10 by area group.",
  "audit/area_period_continuity_missing.csv: missing expected area-period sheets.",
  "audit/output_workbook_manifest.csv: generated workbook list.",
  "audit/output_sheet_manifest.csv: generated sheet list.",
  "process_manifest.json: lineage reference to 11_rename and this step outputs.",
  ""
)
write_text_utf8(readme, file.path(run_root, "README_20_normalize_excel_structure.txt"))

# =========================
# 終了メッセージ
# =========================

# 最後のコンソール出力は、message() を大量に直書きしない。
# 先に completion_report という文字列ベクトルを組み立て、最後に1回だけ表示する。
# ここでは「何を処理したのか」「それは問題なのか」「次に何を確認するのか」を分類して表示する。

format_count <- function(x) {
  format(x, big.mark = ",", scientific = FALSE)
}

add_lines <- function(lines, ...) {
  c(lines, ...)
}

add_count <- function(lines, label, value, explanation = character(0)) {
  lines <- c(lines, sprintf("%s: %s件", label, format_count(value)))
  if (length(explanation) > 0) {
    lines <- c(lines, paste0("  → ", explanation))
  }
  lines
}

add_df_preview <- function(lines, df, title, csv_name, cols, max_rows = 100L) {
  lines <- c(lines, sprintf("%s: %s件", title, format_count(nrow(df))))

  if (nrow(df) == 0) {
    lines <- c(lines, "  → 該当ありません。", "")
    return(lines)
  }

  n_show <- if (is.infinite(max_rows)) nrow(df) else min(max_rows, nrow(df))
  lines <- c(
    lines,
    sprintf("  → 詳細は audit/%s を確認してください。", csv_name),
    sprintf("  → コンソールには%s件まで表示します。", format_count(n_show))
  )

  use_cols <- intersect(cols, names(df))
  show_df <- df[seq_len(n_show), use_cols, drop = FALSE]

  for (j in seq_len(nrow(show_df))) {
    vals <- vapply(show_df[j, , drop = FALSE], function(x) {
      x <- as.character(x)
      if (length(x) == 0 || is.na(x) || identical(x, "")) "" else x
    }, character(1))
    lines <- c(lines, sprintf("    %03d: %s", j, paste(paste0(names(vals), "=", vals), collapse = " | ")))
  }

  c(lines, "")
}

add_rule_count_lines <- function(lines, df, column_name, empty_message) {
  if (nrow(df) == 0 || !(column_name %in% names(df))) {
    return(c(lines, paste0("  → ", empty_message)))
  }

  counts <- sort(table(df[[column_name]]), decreasing = TRUE)
  for (nm in names(counts)) {
    lines <- c(lines, sprintf("     - %s: %s件", nm, format_count(as.integer(counts[[nm]]))))
  }
  lines
}

build_completion_report <- function() {
  district_workbook_count <- sum(output_workbook_manifest$output_category == "districts")
  admin_workbook_count <- sum(output_workbook_manifest$output_category == "admin_units")
  city_workbook_count <- sum(output_workbook_manifest$output_subcategory == "city")
  pre_ward_workbook_count <- sum(output_workbook_manifest$output_subcategory == "pre_ward_reorg")
  post_ward_workbook_count <- sum(output_workbook_manifest$output_subcategory == "post_ward_reorg")

  has_read_errors <- nrow(read_errors) > 0
  has_duplicate_area_date <- nrow(duplicate_area_date) > 0
  has_missing_expected_sheets <- nrow(missing_expected_sheets) > 0
  has_unexpected_sheets <- nrow(unexpected_sheets) > 0
  has_ignored_area_like_sheets <- nrow(ignored_area_like_sheets) > 0
  has_continuity_missing <- nrow(area_period_continuity_missing) > 0
  has_structure_warnings <- nrow(structure_warnings) > 0

  has_problem <- has_read_errors ||
    has_duplicate_area_date ||
    has_missing_expected_sheets ||
    has_unexpected_sheets ||
    has_ignored_area_like_sheets ||
    has_continuity_missing ||
    has_structure_warnings

  confirm_files <- character(0)
  if (has_read_errors) confirm_files <- c(confirm_files, "audit/sheet_read_errors.csv")
  if (has_duplicate_area_date) confirm_files <- c(confirm_files, "audit/duplicate_area_date.csv")
  if (has_missing_expected_sheets) confirm_files <- c(confirm_files, "audit/missing_expected_sheets.csv")
  if (has_unexpected_sheets) confirm_files <- c(confirm_files, "audit/unexpected_sheets.csv")
  if (has_ignored_area_like_sheets) confirm_files <- c(confirm_files, "audit/ignored_area_like_sheets.csv")
  if (has_continuity_missing) confirm_files <- c(confirm_files, "audit/area_period_continuity_missing.csv")
  if (has_structure_warnings) confirm_files <- c(confirm_files, "audit/structure_warnings.csv")

  lines <- character(0)

  lines <- add_lines(lines,
    "",
    "============================================================",
    "20工程 完了レポート",
    "Excel内部構造の正規化 + 地区・市区別の年月シート化",
    "============================================================",
    ""
  )

  lines <- add_lines(lines,
    "【0. この工程で行ったこと】",
    "11_rename工程でファイル名が正規化されたExcel群を入力し、各Excel内の市・区・地区シートを読み取りました。",
    "読み取ったシートは、地区・浜松市全体・行政区ごとの中間Excelブックに分け、各年月を YYYY-MM シートとして保存しました。",
    "この工程では、人口値の集計、年齢階級の解釈、合計行・小計行の除去は行っていません。",
    "結合セル由来の空欄も補完していません。出力時は通常セルとして書き出すため、中間Excelブックには結合セルを作成していません。",
    "目的は、後続工程で縦持ち分析データを作る前段階として、Excelの装飾的構造を取り除いた『非結合の中間Excel』を作ることです。",
    ""
  )

  lines <- add_lines(lines,
    "【1. 総合判定】",
    paste0("判定: ", if (!has_problem) "正常完了" else "要確認"),
    "判定対象: 読み込みエラー、同一市区地区・同一年月の重複、期待シート欠落、想定外シート、未処理の地区候補シート、期間連続性欠落、構造上の警告。"
  )

  if (!has_problem) {
    lines <- add_lines(lines,
      "理由: 上記の確認項目はいずれも0件です。既知の表記揺れ・名称変更・定義変更・既知除外シートは、問題ではなくルール適用として記録しています。",
      ""
    )
  } else {
    lines <- add_lines(lines,
      "理由: 上記の確認項目のうち、1件以上の確認対象が検出されています。出力自体は作成されていますが、次工程へ進む前に audit/ 配下のCSVを確認してください。",
      ""
    )
  }

  lines <- add_lines(lines,
    "【2. 入力と出力】",
    paste0("入力元11工程: ", RENAME_RUN_DIR),
    paste0("20工程の出力先: ", run_root),
    paste0("地区別ブック出力先: ", districts_dir),
    paste0("行政単位ブック出力先: ", admin_units_dir),
    paste0("監査CSV出力先: ", audit_dir),
    ""
  )

  lines <- add_lines(lines, "処理件数:")
  lines <- add_count(lines, "入力Excelファイル数", nrow(inventory), "11_rename工程から引き継いだ正規化済みExcelファイルの総数です。")
  lines <- add_count(lines, "処理対象Excelファイル数", nrow(target_inventory), "期待される市・区・地区シートを含むものとして、20工程で実際に処理対象になったExcelファイル数です。")
  lines <- add_count(lines, "正規化して取り込んだシート数", nrow(read_log), "市・区・地区シートとして読み込み、地区別・行政単位別ブックへ格納したシート数です。")
  lines <- add_count(lines, "出力ブック数", nrow(output_workbook_manifest), "『地区/』および『行政単位/』配下に作成されたExcelブックの合計数です。")
  lines <- add_count(lines, "出力シート数", nrow(output_sheet_manifest), "作成された各Excelブック内に、YYYY-MM形式の年月シートとして書き出したシートの総数です。")
  lines <- add_lines(lines, "")

  lines <- add_lines(lines,
    "【3. 出力ブックの内訳】",
    "20工程では、地区データと行政単位データを混ぜずに、出力先フォルダを分離しています。"
  )
  lines <- add_count(lines, "地区ブック数", district_workbook_count, "『地区/』フォルダに出力された、地区単位のExcelブック数です。例: 三ヶ日地区、引佐地区、細江地区、富塚地区、花川地区などです。2026年時点での浜松市の地区数は50ですが、花川地区は令和2年1月1日以降は萩丘地区に統合された関係で51件となるはずです。")
  lines <- add_count(lines, "市・区ブック数", admin_workbook_count, "『行政単位/』フォルダ配下に出力された、浜松市全体および行政区単位のExcelブック数です。")
  lines <- add_count(lines, "市ブック数", city_workbook_count, "『行政単位/浜松市/』に出力された、浜松市全体のExcelブック数です。")
  lines <- add_lines(lines, "  → 政令指定都市移行前は『浜松市、中央～江東』ファイル内の浜松市シートを、再編前・再編後は『浜松市』ファイル内の浜松市シートを正規ソースとして採用しています。")
  lines <- add_count(lines, "行政区再編前の区ブック数", pre_ward_workbook_count, "『行政単位/行政区再編前/』に出力された、行政区再編前の区ブック数です。対象は中区、東区、西区、南区、北区、浜北区、天竜区です。")
  lines <- add_count(lines, "行政区再編後の区ブック数", post_ward_workbook_count, "『行政単位/行政区再編後/』に出力された、行政区再編後の区ブック数です。対象は中央区、浜名区、天竜区です。")
  lines <- add_lines(lines,
    "  → 天竜区は再編前後の両方に存在しますが、フォルダを分けているため、再編前天竜区ブックと再編後天竜区ブックを別物として管理します。",
    ""
  )

  lines <- add_lines(lines,
    "【4. ルールに基づいて処理したもの】",
    "ここはエラーではありません。事前に決めた地区名ルール、表記揺れ、旧字体、名称変更、定義変更を、20工程の方針に従って処理したものです。"
  )
  lines <- add_count(lines, "既知ルール適用件数", nrow(area_rule_events), "表記揺れ・旧字体・改称・定義変更などを、既知ルールとして吸収または記録した件数です。詳細は audit/area_rule_events.csv に記録しています。")
  lines <- add_lines(lines, "  → 既知ルール適用の内訳:")
  lines <- add_rule_count_lines(lines, area_rule_events, "rule_type", "既知ルールの適用はありません。")
  lines <- add_lines(lines,
    "",
    "  → 主な既知ルールの意味:",
    "     - rename: 名称変更として処理したものです。代表例は『東地区 → アクト地区』です。東地区ブックは作らず、アクト地区ブックに格納します。",
    "     - sheet_name_alias: 表記揺れ・別名として同じ地区に吸収したものです。代表例は『三ケ日地区 / 三ヶ日 / 三ケ日 → 三ヶ日地区』です。これは「ヶ」と「ケ」の、すなわちケの大小違いです。",
    "     - old_kanji_alias: 旧字体を通常表記に寄せたものです。代表例は『富塚地区 → 富塚地区』です。別地区とは扱いません。",
    "     - historical_area_rename: 過去の地区名を現在の整理上の地区名へ寄せたものです。代表例は『吉野地区 → 花川地区』です。",
    "     - definition_change: 集計定義の変更を検出し、20工程では再集計せず、定義変更イベントとして記録したものです。代表例は花川地区の萩丘地区への集計変更です。",
    "",
    "  → 重要な補足:",
    "     - 花川地区は、令和2年1月1日以降は萩丘地区で集計されます。ただし20工程では萩丘地区へ合算しません。この工程では、旧花川地区の過去データを保持し、定義変更を監査ログに残すだけです。",
    "     - 三ヶ日地区と三ヶ日町・三ケ日町・三ヶ日・三ケ日は、シート名の別名として同一地区に寄せます。三ヶ日町全体と大字の三ヶ日を扱う後続工程とは、ここでは別の論点です。",
    ""
  )

  lines <- add_lines(lines,
    "【5. 明示的に無視したシート】",
    "ここもエラーではありません。利用上の注意、Module、作業用シート、総合事務所シートなど、事前に処理対象外と決めたシートです。"
  )
  lines <- add_count(lines, "既知除外シート数", nrow(ignored_known_sheets), "処理対象外として明示的に無視したシートの件数です。詳細は audit/ignored_known_sheets.csv に記録しています。")
  if (nrow(ignored_known_sheets) > 0 && "ignored_sheet_name" %in% names(ignored_known_sheets)) {
    ignored_counts <- sort(table(ignored_known_sheets$ignored_sheet_name), decreasing = TRUE)
    lines <- add_lines(lines, "  → 既知除外シートの内訳:")
    for (nm in names(ignored_counts)) {
      lines <- add_lines(lines, sprintf("     - %s: %s件", nm, format_count(as.integer(ignored_counts[[nm]]))))
    }
  } else {
    lines <- add_lines(lines, "  → 既知除外シートはありません。")
  }
  lines <- add_lines(lines,
    "",
    "  → 主な既知除外の意味:",
    "     - 利用上の注意: 説明用シートであり、人口表本体ではないため処理対象外です。",
    "     - Module1 / Module8: Excel内部のマクロ・VBAモジュール由来と思われる名前であり、市・区・地区の人口表シートではないため処理対象外です。",
    "     - Sheet1 / 元データ / 連想CD: 消し忘れ・作業用・補助用と判断したシートであり、人口表本体ではないため処理対象外です。",
    "     - 浜松総合事務所 / 浜北総合事務所: 今回の処理単位である市・区・地区とは別の管理単位であるため、現時点では処理対象外です。",
    "     - 区ファイル内に混在する浜松市シート: 浜松市シートは時代区分ごとに正規取得元を限定しており、重複・混同防止のため除外しています。",
    ""
  )

  lines <- add_lines(lines,
    "【6. 問題または確認が必要なもの】",
    "ここは次工程へ進む前に確認する領域です。既知処理・既知除外とは意味が違います。"
  )

  if (!has_problem) {
    lines <- add_lines(lines,
      "確認が必要な項目はありません。",
      "読み込みエラー、重複、期待シート欠落、想定外シート、未処理の地区候補シート、期間連続性欠落、構造上の警告はいずれも0件です。",
      ""
    )
  } else {
    lines <- add_lines(lines,
      "確認が必要な項目があります。下記の件数と、該当する audit/ 配下のCSVを確認してください。",
      ""
    )
  }

  if (nrow(read_errors) == 0) {
    lines <- add_count(lines, "読み込みエラー", 0, "Excelファイルまたはシートを読めなかったケースはありません。0件であるべき項目です。")
  } else {
    lines <- add_count(lines, "読み込みエラー", nrow(read_errors), "Excelファイルまたはシートを読めなかった件数です。0件であるべき項目です。次工程へ進む前に必ず確認してください。")
    lines <- add_df_preview(lines, read_errors, "読み込みエラーの詳細", "sheet_read_errors.csv", c("sheet_yyyy_mm", "era_dir", "admin_area_dir", "area_name", "source_sheet_name", "error_stage", "error_message"), Inf)
  }

  if (nrow(duplicate_area_date) == 0) {
    lines <- add_count(lines, "同一市区地区・同一年月の重複", 0, "同じ市・区・地区名かつ同じYYYY-MMのシートが、複数ソースから採用される問題はありません。0件であるべき項目です。")
  } else {
    lines <- add_count(lines, "同一市区地区・同一年月の重複", nrow(duplicate_area_date), "同じ市・区・地区名かつ同じYYYY-MMのシートが複数ソースから採用されそうになった件数です。0件であるべき項目です。")
    lines <- add_df_preview(lines, duplicate_area_date, "重複の詳細", "duplicate_area_date.csv", c("area_name", "sheet_yyyy_mm", "existing_source_rel_path", "duplicate_source_rel_path", "duplicate_source_sheet_name"), Inf)
  }

  if (nrow(missing_expected_sheets) == 0) {
    lines <- add_count(lines, "期待シート欠落", 0, "定義上『このファイルに存在するはず』とした市・区・地区シートは、すべて見つかりました。")
  } else {
    lines <- add_count(lines, "期待シート欠落", nrow(missing_expected_sheets), "そのファイルに存在するはずの市・区・地区シートが見つからなかった件数です。行政区分や時期による正当な欠落の可能性もありますが、確認が必要です。")
    lines <- add_df_preview(lines, missing_expected_sheets, "欠落した期待シートの詳細", "missing_expected_sheets.csv", c("sheet_yyyy_mm", "era_dir", "admin_area_dir", "rel_path", "expected_area_name", "canonical_area_name"), Inf)
  }

  if (nrow(unexpected_sheets) == 0) {
    lines <- add_count(lines, "想定外シート", 0, "定義されておらず、既知除外にも該当しないシートは検出されませんでした。")
  } else {
    lines <- add_count(lines, "想定外シート", nrow(unexpected_sheets), "定義されておらず、既知除外にも該当しないシートです。地区データではない可能性もありますが、確認が必要です。")
    lines <- add_df_preview(lines, unexpected_sheets, "想定外シートの詳細", "unexpected_sheets.csv", c("sheet_yyyy_mm", "era_dir", "admin_area_dir", "unexpected_sheet_name", "unexpected_sheet_key", "is_area_like_sheet", "area_like_reason", "matched_canonical_area"), 100L)
  }

  if (nrow(ignored_area_like_sheets) == 0) {
    lines <- add_count(lines, "未処理の地区候補シート", 0, "『地区』を含むのに処理対象にならなかったシート、または既知地区名に近いのに処理対象にならなかったシートはありません。")
  } else {
    lines <- add_count(lines, "未処理の地区候補シート", nrow(ignored_area_like_sheets), "想定外シートのうち、地区データに見えるのに処理対象外になったシートです。取りこぼしの可能性があるため、想定外シートの中でも特に注意が必要です。")
    lines <- add_df_preview(lines, ignored_area_like_sheets, "未処理の地区候補シートの詳細", "ignored_area_like_sheets.csv", c("sheet_yyyy_mm", "era_dir", "admin_area_dir", "unexpected_sheet_name", "area_like_reason", "matched_canonical_area"), Inf)
  }

  if (nrow(area_period_continuity_missing) == 0) {
    lines <- add_count(lines, "2006-10以降の04/10連続性欠落", 0, "旧市町村地区・旧浜松市地区について、2006-10以降の04/10半期データが連続していることを確認しました。")
  } else {
    lines <- add_count(lines, "2006-10以降の04/10連続性欠落", nrow(area_period_continuity_missing), "2006-10以降の04/10半期データに欠落があります。ファイル欠落、行政上の定義変更、もともと未公表などの可能性があります。")
    lines <- add_df_preview(lines, area_period_continuity_missing, "期間連続性欠落の詳細", "area_period_continuity_missing.csv", c("continuity_group", "area_name", "expected_yyyy_mm", "definition_note"), Inf)
  }

  if (nrow(structure_warnings) == 0) {
    lines <- add_count(lines, "構造上の警告", 0, "処理は継続したが想定と違う、という構造差は検出されていません。既知の表記揺れや改称処理は警告ではなく area_rule_events.csv に記録しています。")
  } else {
    lines <- add_count(lines, "構造上の警告", nrow(structure_warnings), "処理は継続しましたが、想定と違う構造差を検出した件数です。")
    lines <- add_df_preview(lines, structure_warnings, "構造上の警告の詳細", "structure_warnings.csv", c("sheet_yyyy_mm", "area_name", "source_sheet_name", "warning_type", "warning_message"), Inf)
  }
  lines <- add_lines(lines, "")

  lines <- add_lines(lines, "【7. 次に確認するファイル】")
  if (length(confirm_files) == 0) {
    lines <- add_lines(lines,
      "確認必須のCSVはありません。",
      "詳細な処理履歴は process_manifest.json と audit/ 配下の各CSVに記録済みです。必要に応じて source_file_inventory.csv、normalized_sheet_manifest.csv、output_workbook_manifest.csv を確認してください。",
      ""
    )
  } else {
    lines <- add_lines(lines, "確認対象があるため、次のCSVを確認してください。")
    for (csv in confirm_files) {
      lines <- add_lines(lines, paste0("  - ", csv))
    }
    lines <- add_lines(lines,
      "",
      "補助的に、入力ファイル一覧は audit/source_file_inventory.csv、正常読込シート一覧は audit/normalized_sheet_manifest.csv、出力ブック一覧は audit/output_workbook_manifest.csv に記録しています。",
      ""
    )
  }

  lines <- add_lines(lines, "【8. 結論】")
  if (!has_problem) {
    lines <- add_lines(lines,
      "20工程は正常に完了しました。",
      "この結果を見る限り、次工程で利用するための市・区・地区別の非結合中間Excelブックは正常に作成されています。",
      "既知処理と既知除外は問題ではありません。これらは area_rule_events.csv と ignored_known_sheets.csv に記録済みです。"
    )
  } else {
    lines <- add_lines(lines,
      "20工程の出力自体は作成されました。",
      "ただし、確認が必要な監査項目があります。次工程へ進む前に、上記CSVを確認してください。",
      "既知処理と既知除外は問題ではありません。問題として見るべきなのは、読み込みエラー、重複、期待シート欠落、想定外シート、未処理の地区候補シート、期間連続性欠落、構造上の警告です。"
    )
  }

  add_lines(lines, "============================================================")
}

completion_report <- build_completion_report()
message(paste(completion_report, collapse = "\n"))
