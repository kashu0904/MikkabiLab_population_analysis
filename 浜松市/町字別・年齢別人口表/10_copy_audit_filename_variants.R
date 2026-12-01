# -*- coding: UTF-8 -*-
# v15.1: strict canonical判定修正 + 地区コード許可リスト化 + manifest列名対応 + 詳細コメント強化
# 10_copy_audit_filename_variants.R
#
# 工程番号:
#   00 = Pythonダウンローダーによる取得・凍結
#   10 = 作業コピー作成 + ファイル名監査 + リネーム計画作成
#   11 = 承認済みリネーム計画に基づくリネーム
#
# 目的:
#   data/archive/<snapshot_id>/ に凍結された原本スナップショットを直接編集せず、
#   data/derived/10_copy_audit/<run_id>/ へExcelファイルだけをコピーする。
#   そのうえで、最下層フォルダごとにファイル名の規則性を検査し、
#   既知の表記揺れと新規の表記揺れを分離する。
#
# v15.1の重要変更:
#   - strict_canonical 判定を修正。
#     旧版では area_code_norm を使っていたため、tenryuuku のような地区コード揺れを
#     「正規形」と誤判定するケースがあった。
#   - canonical_name と実ファイル名が完全一致しているかを必須条件にした。
#   - 地区コード部分の [a-z]+ 判定をやめ、正規コード一覧 + 既知variantに限定した。
#   - area_code_raw と area_code_norm の照合結果を分け、CSV上で確認できるようにした。
#   - _manifest_download.csv の列名 filename_saved / filename_original に対応。
#   - baselineファイルを v2_strict_canonical として分離し、旧66件baselineと混線しないようにした。
#
# 重要:
#   取得元URL・ETag・Last-Modified・取得日時・元ファイルsha256等は
#   data/archive/<snapshot_id>/_manifest_download.csv を原本とする。
#   この工程では、それらを丸ごと複製するのではなく、process_manifest.json から参照する。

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

has_archive_manifest <- function(root) {
  archive_root <- file.path(root, "data", "archive")
  if (!dir.exists(archive_root)) return(FALSE)
  length(list.files(
    archive_root,
    pattern = "^_manifest_download\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  )) > 0
}

find_project_root <- function() {
  # 1) sourceされたRスクリプト自身の場所を最優先する。
  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates <- candidates[vapply(candidates, has_download_script, logical(1))]

  if (length(candidates) > 0) {
    with_manifest <- candidates[vapply(candidates, has_archive_manifest, logical(1))]
    if (length(with_manifest) > 0) return(with_manifest[1])
    return(candidates[1])
  }

  # 2) getwd()配下を再帰探索する。RStudioの作業ディレクトリが上位階層でも拾うため。
  search_roots <- unique(c(SCRIPT_DIR, getwd()))
  found <- character(0)
  for (sr in search_roots) {
    if (!dir.exists(sr)) next
    x <- list.files(sr, pattern = paste0("^", DOWNLOAD_SCRIPT_NAME, "$"), recursive = TRUE, full.names = TRUE)
    found <- c(found, x)
  }
  found <- unique(normalizePath(found, winslash = "/", mustWork = FALSE))

  if (length(found) > 0) {
    roots <- unique(dirname(found))
    with_manifest <- roots[vapply(roots, has_archive_manifest, logical(1))]
    if (length(with_manifest) > 0) return(with_manifest[1])
    return(roots[1])
  }

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "このRスクリプトは ", DOWNLOAD_SCRIPT_NAME, " と同じ階層、またはその上位階層から実行してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

PROJECT_ROOT <- find_project_root()
DATA_ROOT <- file.path(PROJECT_ROOT, "data")
ARCHIVE_ROOT <- file.path(DATA_ROOT, "archive")
DERIVED_ROOT <- file.path(DATA_ROOT, "derived")
AUDIT_ROOT <- file.path(DERIVED_ROOT, "10_copy_audit")
BASELINE_ROOT <- file.path(DERIVED_ROOT, "_baseline", "filename_irregularities")

BASELINE_AS_OF <- "2026-05-01"
BASELINE_VERSION <- "v2_strict_canonical"
BASELINE_FILE <- file.path(BASELINE_ROOT, paste0("baseline_filename_irregularities_", BASELINE_AS_OF, "_", BASELINE_VERSION, ".csv"))

# 2026-05-01時点の既知揺れ数。
#
# v15以前は、日付部分がすでに正規形で、地区コードだけが tenryuuku になっている
# ファイルを誤って「正規形」と判定していたため、66件と数えていた。
# v15では strict_canonical 判定を修正したため、これら17件も表記揺れとして検出する。
# したがって、正しい既知揺れ数は 66 + 17 = 83 件である。
BASELINE_EXPECTED_IRREGULAR_COUNT <- 83L

# 初回のみ TRUE。
#
# v15では baselineファイル名を v2_strict_canonical 付きにしているため、
# 初回実行では新しい基準CSVを作成する必要がある。
# 作成後は FALSE に戻す運用を推奨する。
INITIALIZE_BASELINE_IF_MISSING <- FALSE

TARGET_EXT_PATTERN <- "\\.(xls|xlsx)$"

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

write_csv_utf8 <- function(df, path) {
  # Windows版Excelで日本語が文字化けしないよう、UTF-8 BOM付きCSVとして出力する。
  # 注意: write.csv(..., fileEncoding = "UTF-8-BOM") はR環境によって
  #       「コネクションが不正です」になるため使わない。
  # 方針: いったんUTF-8で一時CSVを書き、最後にBOMをバイナリで付与する。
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

read_csv_safe <- function(path) {
  if (!file.exists(path)) return(data.frame())

  # まずUTF-8 BOM付きとして読む。旧版CSVや手動保存ファイルに備えてUTF-8/CP932も試す。
  # colClasses = "character" を指定し、"04" が数値 4 に変換される事故を防ぐ。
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

sha256_file <- function(path) {
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

sha256_text <- function(text) {
  digest::digest(text, algo = "sha256", serialize = FALSE)
}

script_sha256 <- function(path) {
  if (is.na(path) || !file.exists(path)) return(NA_character_)
  sha256_file(path)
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

find_snapshot_candidates <- function(archive_root) {
  if (!dir.exists(archive_root)) {
    stop(sprintf("ARCHIVE_ROOT が存在しません: %s", archive_root), call. = FALSE)
  }

  manifests <- list.files(
    archive_root,
    pattern = "^_manifest_download\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  )
  manifests <- manifests[!grepl("/failed(/|$)", norm_path(manifests), ignore.case = TRUE)]

  if (length(manifests) == 0) {
    return(data.frame())
  }

  roots <- dirname(norm_path(manifests))
  info <- file.info(manifests)
  out <- data.frame(
    snapshot_id = basename(roots),
    snapshot_root = roots,
    manifest_path = norm_path(manifests),
    manifest_mtime = as.character(info$mtime),
    stringsAsFactors = FALSE
  )

  # timestamp形式のフォルダ名は文字列降順で最新判定できる。
  # 念のため、同名候補ではmanifest更新時刻も補助的に使う。
  out <- out[order(out$snapshot_id, out$manifest_mtime, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out$selected <- FALSE
  if (nrow(out) > 0) out$selected[1] <- TRUE
  out
}

latest_snapshot_dir <- function(archive_root) {
  candidates <- find_snapshot_candidates(archive_root)
  if (nrow(candidates) == 0) {
    stop(paste0(
      "_manifest_download.csv を持つスナップショットが見つかりません。\n",
      "探索先: ", archive_root, "\n",
      "想定: data/archive/<timestamp>/_manifest_download.csv"
    ), call. = FALSE)
  }
  candidates$snapshot_root[which(candidates$selected)[1]]
}

pick_first_existing_col <- function(df, candidates) {
  # _manifest_download.csv の列名は、ダウンローダーの版によって微妙に変わる可能性がある。
  # 例:
  #   filename_saved / saved_filename
  #   filename_original / filename
  # ここでは候補名のうち、実在する最初の列名を返す。
  hit <- candidates[candidates %in% names(df)]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

lookup_manifest_row <- function(manifest_df, rel) {
  # 10工程では、コピーしたExcelと00工程の _manifest_download.csv を結びつける。
  # ここが失敗すると、copy_manifest.csv の URL / ETag / Last-Modified / sha256 が NA になる。
  #
  # Pythonダウンローダーの現在の列名は以下である。
  #   era, district, month, filename_original, filename_saved, url, ... , sha256
  # 旧版・将来版に備えて、saved_filename / filename などの別名も許容する。
  if (nrow(manifest_df) == 0) return(NULL)

  era_col      <- pick_first_existing_col(manifest_df, c("era", "era_dir"))
  district_col <- pick_first_existing_col(manifest_df, c("district", "district_dir"))
  month_col    <- pick_first_existing_col(manifest_df, c("month", "month_dir"))
  saved_col    <- pick_first_existing_col(manifest_df, c("filename_saved", "saved_filename", "saved_file", "file_saved"))
  original_col <- pick_first_existing_col(manifest_df, c("filename_original", "filename", "original_filename"))

  if (any(is.na(c(era_col, district_col, month_col))) || is.na(saved_col)) return(NULL)

  # まず、実際に保存されたファイル名 filename_saved で照合する。
  key_saved <- file.path(manifest_df[[era_col]], manifest_df[[district_col]], manifest_df[[month_col]], manifest_df[[saved_col]])
  hit <- which(norm_path(key_saved) == norm_path(rel))

  # 衝突回避等がない通常ケースでは filename_original と filename_saved は同じだが、
  # 念のため original 側でも照合する。
  if (length(hit) == 0 && !is.na(original_col)) {
    key_original <- file.path(manifest_df[[era_col]], manifest_df[[district_col]], manifest_df[[month_col]], manifest_df[[original_col]])
    hit <- which(norm_path(key_original) == norm_path(rel))
  }

  if (length(hit) == 0) return(NULL)
  manifest_df[hit[1], , drop = FALSE]
}

make_writable_if_possible <- function(path) {
  try(Sys.chmod(path, mode = "0666", use_umask = FALSE), silent = TRUE)
}

# =========================
# ファイル名判定ロジック
# =========================

expected_codes <- data.frame(
  era_dir = c(
    rep("再編後", 4),
    rep("再編前", 8),
    rep("政令指定都市移行前", 3)
  ),
  district_dir = c(
    "浜松市", "中央区", "浜名区", "天竜区",
    "浜松市", "中区", "東区", "西区", "南区", "北区", "浜北区", "天竜区",
    "浜松市、中央～江東", "白脇～可美", "浜名～龍山"
  ),
  expected_code = c(
    "hamamatsushi", "chuouku", "hamanaku", "tenryuku",
    "hamamatsushi", "nakaku", "higashiku", "nishiku", "minamiku", "kitaku", "hamakitaku", "tenryuku",
    "cyu", "shiro", "hama"
  ),
  stringsAsFactors = FALSE
)

# 地区コードは自由文字列ではなく、expected_codes で定義した正規コードだけを正とする。
# ただし、公式ファイル側に実在する既知の表記揺れだけは variant として明示的に許可し、
# 解析後に正規コードへ寄せる。
allowed_area_codes <- unique(expected_codes$expected_code)
known_area_code_variants <- c(
  "tenryuuku" = "tenryuku",
  "tennryuuku" = "tenryuku"
)

make_regex_alternation <- function(values) {
  # 今回の地区コードは英小文字のみだが、念のため長い文字列から先に評価する。
  # 例: hama と hamamatsushi のような前方一致関係があっても誤判定しにくくする。
  values <- unique(values)
  values <- values[order(nchar(values), values, decreasing = TRUE)]
  paste(values, collapse = "|")
}

area_code_pattern_strict <- make_regex_alternation(allowed_area_codes)
area_code_pattern_loose <- make_regex_alternation(c(allowed_area_codes, names(known_area_code_variants)))

normalize_area_code <- function(code) {
  # 行政区コード部分だけを正規化する。
  #
  # 例:
  #   tenryuuku  -> tenryuku
  #   tennryuuku -> tenryuku
  #
  # ここで対象にしているのは known_area_code_variants に明示した既知揺れだけである。
  # 未知パターンは勝手に直さず、parse_status = "unparsed" または manual_review 側に回す。
  if (length(code) == 0 || is.na(code)) return(NA_character_)
  code <- tolower(code)
  if (code %in% names(known_area_code_variants)) return(unname(known_area_code_variants[[code]]))
  code
}

is_strict_canonical_name <- function(filename) {
  # 厳格な正規形では、地区コード部分を [a-z]+ で広く許可しない。
  # expected_codes$expected_code に存在する正規コードのみ許可する。
  pattern <- paste0(
    "^jinkousu_areaage_[rh][0-9]{2}-(04|10)-01_(",
    area_code_pattern_strict,
    ")\\.xlsx?$"
  )
  grepl(pattern, tolower(filename), perl = TRUE)
}

parse_and_canonicalize <- function(filename) {
  filename_l <- tolower(filename)
  ext <- sub("^.*\\.", "", filename_l)

  # 既知揺れを「解析のためだけに」吸収する緩いパターン。
  # 実際のリネーム可否は、baselineとの照合で別途判定する。
  # 重要:
  #   地区コード部分は [a-z]+ で無制限に受けない。
  #   正規コード allowed_area_codes と、既知variant known_area_code_variants だけを受ける。
  #   これにより、未知の地区コードは canonical_name を生成せず manual_review 側に回す。
  pattern <- paste0(
    "^jinkousu+_areaage_",
    "([rh])",
    "([0-9]{1,2})",
    "[-_]",
    "([0-9]{1,2})",
    "[-_]?",
    "01_?",
    "(", area_code_pattern_loose, ")",
    "\\.(xlsx?)$"
  )
  m <- regexec(pattern, filename_l, perl = TRUE)
  x <- regmatches(filename_l, m)[[1]]

  if (length(x) == 0) {
    return(list(
      parse_status = "unparsed",
      era_symbol = NA_character_, era_year = NA_character_, month = NA_character_,
      area_code_raw = NA_character_, area_code_norm = NA_character_, extension = ext,
      canonical_name = NA_character_
    ))
  }

  era_symbol <- x[2]
  era_year <- sprintf("%02d", as.integer(x[3]))
  month <- sprintf("%02d", as.integer(x[4]))
  area_code_raw <- x[5]
  area_code_norm <- normalize_area_code(area_code_raw)
  extension <- x[6]

  canonical_name <- paste0("jinkousu_areaage_", era_symbol, era_year, "-", month, "-01_", area_code_norm, ".", extension)

  list(
    parse_status = "parsed",
    era_symbol = era_symbol,
    era_year = era_year,
    month = month,
    area_code_raw = area_code_raw,
    area_code_norm = area_code_norm,
    extension = extension,
    canonical_name = canonical_name
  )
}

classify_filename_issue <- function(filename, canonical_name) {
  f <- tolower(filename)
  c <- tolower(canonical_name)

  if (is.na(canonical_name)) return("unparsed_new_pattern")
  if (f == c && is_strict_canonical_name(filename)) return("canonical")

  issues <- character(0)
  if (grepl("^jinkousuu_", f)) issues <- c(issues, "prefix_typo_jinkousuu")
  if (grepl("tennryuuku|tenryuuku", f)) issues <- c(issues, "district_code_typo_tenryu")
  if (grepl("_[0-9]{1,2}_[0-9]{2}_01_", f) || grepl("-[0-9]{1}-01_", f)) {
    issues <- c(issues, "date_separator_or_zero_padding")
  }
  if (grepl("01[a-z]+\\.xlsx?$", f)) issues <- c(issues, "missing_underscore_before_area_code")
  if (length(issues) == 0 && f != c) issues <- c(issues, "other_fixable_by_canonicalization")

  paste(unique(issues), collapse = ";")
}



has_forbidden_variant_after_canonicalize <- function(path) {
  # new_rel_path / canonical_name に残っていてはいけない表記揺れを検査する。
  #
  # この関数は「念のための安全弁」である。
  # 10工程の parse_and_canonicalize() が正しく動けば、new_rel_path には
  # tenryuuku / tennryuuku / jinkousuu / h30_10_01 / h27-4-01 のような揺れは残らない。
  # もし残る場合、11工程で後処理するのではなく、10工程の正規化ルールの不備として止める。
  if (length(path) == 0 || is.na(path) || path == "") return(TRUE)
  x <- tolower(path)
  grepl("tennryuuku|tenryuuku", x) ||
    grepl("jinkousuu_", x) ||
    grepl("_[0-9]{1,2}_[0-9]{2}_01_", x) ||
    grepl("-[0-9]{1}-01_", x) ||
    grepl("01[a-z]+\\.xlsx?$", x)
}

# =========================
# 実行開始
# =========================

mkdir_p(DERIVED_ROOT)
mkdir_p(AUDIT_ROOT)
mkdir_p(BASELINE_ROOT)

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_root <- file.path(AUDIT_ROOT, run_id)
mkdir_p(run_root)

snapshot_candidates <- find_snapshot_candidates(ARCHIVE_ROOT)
if (nrow(snapshot_candidates) == 0) {
  stop(paste0(
    "_manifest_download.csv を持つスナップショットが見つかりません。\n",
    "探索先: ", ARCHIVE_ROOT, "\n",
    "現在のPROJECT_ROOT: ", PROJECT_ROOT, "\n",
    "00_downloadスクリプト: ", file.path(PROJECT_ROOT, DOWNLOAD_SCRIPT_NAME)
  ), call. = FALSE)
}
write_csv_utf8(snapshot_candidates, file.path(run_root, "snapshot_candidates.csv"))

snapshot_root <- snapshot_candidates$snapshot_root[which(snapshot_candidates$selected)[1]]
snapshot_id <- basename(snapshot_root)
manifest_download_path <- file.path(snapshot_root, "_manifest_download.csv")
manifest_download <- read_csv_safe(manifest_download_path)

message("検出したプロジェクトルート: ", PROJECT_ROOT)
message("選択した最新スナップショット: ", snapshot_root)
message("10_copy_audit 出力先: ", run_root)

source_files <- list.files(snapshot_root, recursive = TRUE, full.names = TRUE, pattern = TARGET_EXT_PATTERN, ignore.case = TRUE)
source_files <- source_files[!grepl("/(tools|source_pages)/", norm_path(source_files), ignore.case = TRUE)]
source_files <- source_files[!grepl("snapshot\\.zip", basename(source_files), ignore.case = TRUE)]

if (length(source_files) == 0) {
  stop("対象Excelファイルが見つかりません。スナップショット構造を確認してください。", call. = FALSE)
}

copy_rows <- vector("list", length(source_files))

for (i in seq_along(source_files)) {
  src <- source_files[i]
  rel <- rel_path(src, snapshot_root)
  dst <- file.path(run_root, rel)
  mkdir_p(dirname(dst))
  ok <- file.copy(src, dst, overwrite = FALSE, copy.date = TRUE)
  if (!ok) stop(sprintf("コピーに失敗しました: %s", src), call. = FALSE)
  make_writable_if_possible(dst)

  mrow <- lookup_manifest_row(manifest_download, rel)
  get_m <- function(col) {
    if (is.null(mrow) || !(col %in% names(mrow))) return(NA_character_)
    as.character(mrow[[col]][1])
  }

  # 00工程のmanifestからsha256を取得できる場合はそれを使う。
  # ただし、manifest列名変更や照合失敗に備えて、10工程側でも実ファイルsha256を計算しておく。
  # これにより、少なくとも copy_manifest.csv には検証可能なsha256が必ず残る。
  manifest_sha256 <- get_m("sha256")
  actual_copied_sha256 <- sha256_file(dst)
  effective_copied_sha256 <- if (!is.na(manifest_sha256) && manifest_sha256 != "") manifest_sha256 else actual_copied_sha256
  sha256_source_label <- if (!is.na(manifest_sha256) && manifest_sha256 != "") "00_manifest_download_csv" else "computed_in_10_copy_audit"

  copy_rows[[i]] <- data.frame(
    source_snapshot_id = snapshot_id,
    source_abs_path = norm_path(src),
    source_rel_path = rel,
    copied_abs_path = norm_path(dst),
    copied_rel_path = rel_path(dst, run_root),
    file_name = basename(dst),
    file_size_bytes = file.info(dst)$size,
    source_url = get_m("url"),
    source_page = get_m("source_page"),
    downloaded_at = get_m("downloaded_at"),
    etag = get_m("etag"),
    last_modified = get_m("last_modified"),
    content_type = get_m("content_type"),
    source_file_sha256 = manifest_sha256,
    copied_file_sha256 = effective_copied_sha256,
    sha256_source = sha256_source_label,
    stringsAsFactors = FALSE
  )
}

copy_manifest <- do.call(rbind, copy_rows)
write_csv_utf8(copy_manifest, file.path(run_root, "copy_manifest.csv"))

# =========================
# ファイル名監査
# =========================

audit_rows <- vector("list", nrow(copy_manifest))

for (i in seq_len(nrow(copy_manifest))) {
  rel <- copy_manifest$copied_rel_path[i]
  parts <- strsplit(rel, "/|\\\\", perl = TRUE)[[1]]
  filename <- basename(rel)
  dir_rel <- dirname(rel)

  era_dir <- if (length(parts) >= 4) parts[1] else NA_character_
  district_dir <- if (length(parts) >= 4) parts[2] else NA_character_
  month_dir <- if (length(parts) >= 4) parts[3] else NA_character_
  leaf_folder <- dirname(rel)

  parsed <- parse_and_canonicalize(filename)

  expected_code <- expected_codes$expected_code[
    expected_codes$era_dir == era_dir & expected_codes$district_dir == district_dir
  ]
  if (length(expected_code) == 0) expected_code <- NA_character_

  canonical_name <- parsed$canonical_name

  # 1) 地区コードが、そもそも許可された正規コードまたは既知variantかを確認する。
  area_code_raw_is_known_code <- !is.na(parsed$area_code_raw) && parsed$area_code_raw %in% allowed_area_codes
  area_code_raw_is_known_variant <- !is.na(parsed$area_code_raw) && parsed$area_code_raw %in% names(known_area_code_variants)
  area_code_norm_is_known_code <- !is.na(parsed$area_code_norm) && parsed$area_code_norm %in% allowed_area_codes

  # 2) 地区コードが、そのフォルダで期待される地区コードと一致するかを確認する。
  # raw は「実ファイル名そのもの」、norm は「既知variantを補正した後」の値である。
  area_code_raw_expected_code_match <- if (is.na(expected_code) || is.na(parsed$area_code_raw)) {
    NA
  } else {
    identical(parsed$area_code_raw, expected_code)
  }
  area_code_norm_expected_code_match <- if (is.na(expected_code) || is.na(parsed$area_code_norm)) {
    NA
  } else {
    identical(parsed$area_code_norm, expected_code)
  }

  # 後方互換用。
  # 旧 expected_code_match は「正規化後コードが expected_code と一致するか」を意味する。
  expected_code_match <- area_code_norm_expected_code_match
  month_folder_match <- if (is.na(month_dir) || is.na(parsed$month)) NA else identical(parsed$month, month_dir)

  # canonical_filename_match は、実ファイル名が「生成された正規ファイル名」と完全一致するかを見る。
  #
  # 重要:
  #   expected_code_match は area_code_norm、つまり正規化後のコードで比較する。
  #   そのため、旧版では
  #     jinkousu_areaage_h20-04-01_tenryuuku.xls
  #   のようなファイルが、area_code_norm = tenryuku と評価され、
  #   expected_code_match = TRUE になってしまっていた。
  #
  #   しかし、実ファイル名には tenryuuku が残っているため、これは正規形ではない。
  #   したがって、strict_canonical には
  #     tolower(filename) == tolower(canonical_name)
  #   という完全一致条件を必ず入れる。
  canonical_filename_match <- !is.na(canonical_name) && identical(tolower(filename), tolower(canonical_name))

  issue_type <- classify_filename_issue(filename, canonical_name)
  strict_canonical <- parsed$parse_status == "parsed" &&
    canonical_filename_match &&
    is_strict_canonical_name(filename) &&
    !is.na(area_code_raw_expected_code_match) && area_code_raw_expected_code_match &&
    !is.na(month_folder_match) && month_folder_match

  irregular <- !strict_canonical
  new_rel_path <- if (!is.na(canonical_name)) file.path(dir_rel, canonical_name) else NA_character_

  audit_rows[[i]] <- data.frame(
    source_snapshot_id = copy_manifest$source_snapshot_id[i],
    source_rel_path = copy_manifest$source_rel_path[i],
    copied_rel_path = copy_manifest$copied_rel_path[i],
    leaf_folder = leaf_folder,
    era_dir = era_dir,
    district_dir = district_dir,
    month_dir = month_dir,
    file_name = filename,
    parse_status = parsed$parse_status,
    era_symbol = parsed$era_symbol,
    era_year = parsed$era_year,
    parsed_month = parsed$month,
    area_code_raw = parsed$area_code_raw,
    area_code_norm = parsed$area_code_norm,
    expected_code = expected_code,
    area_code_raw_is_known_code = area_code_raw_is_known_code,
    area_code_raw_is_known_variant = area_code_raw_is_known_variant,
    area_code_norm_is_known_code = area_code_norm_is_known_code,
    area_code_raw_expected_code_match = area_code_raw_expected_code_match,
    area_code_norm_expected_code_match = area_code_norm_expected_code_match,
    expected_code_match = expected_code_match,
    month_folder_match = month_folder_match,
    canonical_filename_match = canonical_filename_match,
    strict_canonical = strict_canonical,
    irregular = irregular,
    issue_type = issue_type,
    canonical_name = canonical_name,
    new_rel_path = new_rel_path,
    source_file_sha256 = copy_manifest$source_file_sha256[i],
    copied_file_sha256 = copy_manifest$copied_file_sha256[i],
    irregular_key = copy_manifest$source_rel_path[i],
    stringsAsFactors = FALSE
  )
}

audit_all <- do.call(rbind, audit_rows)
irregularities <- audit_all[audit_all$irregular, , drop = FALSE]

write_csv_utf8(audit_all, file.path(run_root, "filename_audit_all.csv"))
write_csv_utf8(irregularities, file.path(run_root, "filename_irregularities.csv"))

folder_total <- aggregate(file_name ~ leaf_folder, data = audit_all, FUN = length)
names(folder_total)[2] <- "total_files"
folder_irregular <- aggregate(irregular ~ leaf_folder, data = audit_all, FUN = sum)
names(folder_irregular)[2] <- "irregular_files"
folder_summary <- merge(folder_total, folder_irregular, by = "leaf_folder", all = TRUE)
folder_summary$irregular_files[is.na(folder_summary$irregular_files)] <- 0
folder_summary <- folder_summary[order(folder_summary$leaf_folder), ]
write_csv_utf8(folder_summary, file.path(run_root, "folder_summary.csv"))

# =========================
# ベースライン比較
# =========================

if (!file.exists(BASELINE_FILE)) {
  candidate_path <- file.path(run_root, paste0("candidate_baseline_filename_irregularities_", BASELINE_AS_OF, ".csv"))
  write_csv_utf8(irregularities, candidate_path)

  if (nrow(irregularities) != BASELINE_EXPECTED_IRREGULAR_COUNT) {
    stop(sprintf(
      "ベースライン未作成、かつ現在の表記揺れ数が固定想定値と違います。想定=%d / 現在=%d。候補CSVを確認してください: %s",
      BASELINE_EXPECTED_IRREGULAR_COUNT, nrow(irregularities), candidate_path
    ), call. = FALSE)
  }

  if (INITIALIZE_BASELINE_IF_MISSING) {
    write_csv_utf8(irregularities, BASELINE_FILE)
    message("ベースラインCSVを初期作成しました: ", BASELINE_FILE)
  } else {
    stop(sprintf("ベースラインCSVがありません。候補CSVを確認してから配置してください: %s", candidate_path), call. = FALSE)
  }
}

baseline <- read_csv_safe(BASELINE_FILE)
if (!"irregular_key" %in% names(baseline)) {
  stop("ベースラインCSVに irregular_key 列がありません。10スクリプトで作成したCSVを使用してください。", call. = FALSE)
}

current_keys <- irregularities$irregular_key
baseline_keys <- baseline$irregular_key
all_keys <- union(current_keys, baseline_keys)

comparison <- data.frame(
  irregular_key = all_keys,
  in_current = all_keys %in% current_keys,
  in_baseline = all_keys %in% baseline_keys,
  stringsAsFactors = FALSE
)
comparison$status <- ifelse(comparison$in_current & comparison$in_baseline, "present_in_current_and_baseline",
                            ifelse(comparison$in_current & !comparison$in_baseline, "new_current_irregularity",
                                   ifelse(!comparison$in_current & comparison$in_baseline, "missing_from_current", "unknown")))
write_csv_utf8(comparison, file.path(run_root, "baseline_comparison.csv"))

irregularities$in_baseline <- irregularities$irregular_key %in% baseline_keys
irregularities$is_fixable <- !is.na(irregularities$canonical_name)
irregularities$approved_for_rename <- irregularities$in_baseline & irregularities$is_fixable
irregularities$rename_action <- ifelse(irregularities$approved_for_rename, "rename", "manual_review")

rename_plan <- irregularities[, c(
  "source_snapshot_id", "source_rel_path", "copied_rel_path", "leaf_folder",
  "era_dir", "district_dir", "month_dir", "file_name", "issue_type",
  "canonical_name", "new_rel_path", "source_file_sha256", "copied_file_sha256", "irregular_key",
  "in_baseline", "is_fixable", "approved_for_rename", "rename_action"
), drop = FALSE]
write_csv_utf8(rename_plan, file.path(run_root, "rename_plan.csv"))

# rename_plan の自己検査。
# ここで new_rel_path に tenryuuku 等が残る場合、11工程で直すのではなく、
# 10工程の正規化ロジック自体が未完成であると判断する。
rename_plan_canonical_errors <- rename_plan[
  rename_plan$approved_for_rename &
    vapply(rename_plan$new_rel_path, has_forbidden_variant_after_canonicalize, logical(1)),
  , drop = FALSE
]
write_csv_utf8(rename_plan_canonical_errors, file.path(run_root, "rename_plan_canonical_errors.csv"))
if (nrow(rename_plan_canonical_errors) > 0) {
  stop(sprintf(
    "rename_plan の new_rel_path に正規化後も表記揺れが残っています。rename_plan_canonical_errors.csv を確認してください: %s",
    file.path(run_root, "rename_plan_canonical_errors.csv")
  ), call. = FALSE)
}

manual_review <- rename_plan[rename_plan$rename_action != "rename", , drop = FALSE]
missing_baseline <- comparison[comparison$status == "missing_from_current", , drop = FALSE]

if (nrow(missing_baseline) > 0) {
  missing_extra <- data.frame(
    source_snapshot_id = snapshot_id,
    source_rel_path = NA_character_, copied_rel_path = NA_character_, leaf_folder = NA_character_,
    era_dir = NA_character_, district_dir = NA_character_, month_dir = NA_character_, file_name = NA_character_,
    issue_type = "baseline_irregularity_missing_from_current",
    canonical_name = NA_character_, new_rel_path = NA_character_,
    source_file_sha256 = NA_character_, copied_file_sha256 = NA_character_,
    irregular_key = missing_baseline$irregular_key,
    in_baseline = TRUE, is_fixable = NA, approved_for_rename = FALSE,
    rename_action = "manual_review_missing_from_current",
    stringsAsFactors = FALSE
  )
  manual_review <- rbind(manual_review, missing_extra)
}
write_csv_utf8(manual_review, file.path(run_root, "manual_review_required.csv"))

# =========================
# process_manifest.json
# =========================

snapshot_zip_path <- file.path(snapshot_root, "snapshot.zip")
snapshot_zip_sha_path <- file.path(snapshot_root, "snapshot.zip.sha256")

process_manifest <- list(
  process = list(
    step_no = "10",
    step_name = "copy_audit_filename_variants",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    r_version = R.version.string,
    packages = list(
      digest = as.character(utils::packageVersion("digest")),
      jsonlite = as.character(utils::packageVersion("jsonlite"))
    )
  ),
  input = list(
    source_snapshot_id = snapshot_id,
    source_snapshot_root = norm_path(snapshot_root),
    source_manifest_download_csv = norm_path(file.path(snapshot_root, "_manifest_download.csv")),
    source_run_meta_json = norm_path(file.path(snapshot_root, "_run_meta.json")),
    source_readme = norm_path(file.path(snapshot_root, "_README.txt")),
    source_pages_csv = norm_path(file.path(snapshot_root, "_source_pages.csv")),
    source_snapshot_zip = if (file.exists(snapshot_zip_path)) norm_path(snapshot_zip_path) else NA_character_,
    source_snapshot_zip_sha256_file = if (file.exists(snapshot_zip_sha_path)) norm_path(snapshot_zip_sha_path) else NA_character_
  ),
  output = list(
    run_root = norm_path(run_root),
    copy_manifest_csv = norm_path(file.path(run_root, "copy_manifest.csv")),
    filename_audit_all_csv = norm_path(file.path(run_root, "filename_audit_all.csv")),
    filename_irregularities_csv = norm_path(file.path(run_root, "filename_irregularities.csv")),
    rename_plan_csv = norm_path(file.path(run_root, "rename_plan.csv")),
    manual_review_required_csv = norm_path(file.path(run_root, "manual_review_required.csv")),
    baseline_comparison_csv = norm_path(file.path(run_root, "baseline_comparison.csv")),
    folder_summary_csv = norm_path(file.path(run_root, "folder_summary.csv")),
    rename_plan_canonical_errors_csv = norm_path(file.path(run_root, "rename_plan_canonical_errors.csv"))
  ),
  checks = list(
    total_excel_files = nrow(audit_all),
    irregular_files = nrow(irregularities),
    baseline_as_of = BASELINE_AS_OF,
    baseline_version = BASELINE_VERSION,
    baseline_file = norm_path(BASELINE_FILE),
    baseline_expected_irregular_count = BASELINE_EXPECTED_IRREGULAR_COUNT,
    auto_rename_approved_files = sum(rename_plan$approved_for_rename, na.rm = TRUE),
    manual_review_required_files = nrow(manual_review),
    new_current_irregularities = sum(comparison$status == "new_current_irregularity"),
    missing_from_current_baseline_irregularities = sum(comparison$status == "missing_from_current"),
    rename_plan_canonical_error_files = nrow(rename_plan_canonical_errors)
  ),
  policy = list(
    archive_is_immutable = TRUE,
    raw_download_metadata_is_referenced_not_copied = TRUE,
    new_irregularities_require_human_review = TRUE,
    baseline_irregularities_are_fixed_as_of = BASELINE_AS_OF
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

readme <- c(
  "# 10 copy audit result",
  "",
  paste0("source_snapshot_id: ", snapshot_id),
  paste0("source_snapshot_root: ", norm_path(snapshot_root)),
  paste0("baseline_file: ", norm_path(BASELINE_FILE)),
  "",
  "## rule",
  "The archive snapshot under data/archive is immutable.",
  "This step copies only Excel files into the run root and audits filenames.",
  "Original download metadata is not physically copied forward; it is referenced from process_manifest.json.",
  "Only irregularities already present in the fixed baseline are approved for automatic rename.",
  "New irregularities or missing baseline irregularities require human review.",
  "",
  "## outputs",
  "copy_manifest.csv: copied files and sha256. sha256 is inherited from 00 manifest when possible, otherwise computed in 10",
  "filename_audit_all.csv: all copied Excel files and filename judgement",
  "filename_irregularities.csv: current irregular files",
  "rename_plan.csv: input for 11_rename_files_from_plan.R",
  "manual_review_required.csv: rows requiring human confirmation",
  "baseline_comparison.csv: comparison with fixed baseline",
  "folder_summary.csv: irregularity count by leaf folder",
  "rename_plan_canonical_errors.csv: should be empty; canonicalization safety check",
  "process_manifest.json: lineage reference to 00 download snapshot and this step outputs",
  ""
)
write_text_utf8(readme, file.path(run_root, "README_10_copy_audit.txt"))

# =========================
# 終了メッセージ
# =========================

manual_review_message <- if (nrow(manual_review) > 0) {
  "注意: manual_review_required.csv を確認してください。新規・消失した表記揺れが含まれる可能性があります。"
} else {
  "人手確認対象はありません。次工程 11_rename_files_from_plan.R に進めます。"
}

new_irregularity_message <- if (any(comparison$status == "new_current_irregularity")) {
  "注意: ベースラインにない新規表記揺れがあります。baseline_comparison.csv を確認してください。"
} else {
  "ベースラインにない新規表記揺れはありません。"
}

canonical_error_message <- if (nrow(rename_plan_canonical_errors) > 0) {
  "注意: rename_plan の正規化結果に問題があります。rename_plan_canonical_errors.csv を確認してください。"
} else {
  "rename_plan の正規化結果に残存揺れはありません。"
}

message("完了: 10 コピー + ファイル名監査")
message("プロジェクトルート: ", PROJECT_ROOT)
message("入力スナップショット: ", snapshot_root)
message("出力先: ", run_root)
message("総ファイル数: ", nrow(audit_all))
message("表記揺れ数: ", nrow(irregularities))
message("自動リネーム承認数: ", sum(rename_plan$approved_for_rename, na.rm = TRUE))
message("人手確認必要数: ", nrow(manual_review))
message("rename_plan正規化エラー数: ", nrow(rename_plan_canonical_errors))
message(manual_review_message)
message(new_irregularity_message)
message(canonical_error_message)
