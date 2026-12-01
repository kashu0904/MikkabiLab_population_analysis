# -*- coding: UTF-8 -*-
# v15: 10工程strict canonical修正版に対応 + rename_plan厳格検証 + CSV UTF-8 BOM
# 11_rename_files_from_plan.R
#
# 工程番号:
#   00 = Pythonダウンローダーによる取得・凍結
#   10 = 作業コピー作成 + ファイル名監査 + リネーム計画作成
#   11 = 承認済みリネーム計画に基づくリネーム
#
# 目的:
#   10_copy_audit_filename_variants.R が作成した10工程run直下のExcelファイル群をコピーし、
#   baselineで承認済みの既存表記揺れだけをリネームする。
#
# 重要:
#   data/archive/ の凍結スナップショットは変更しない。
#   10工程で新規揺れ・消失揺れ・未解析パターンが検出されている場合は停止する。
#   取得元URL・ETag等の原本メタ情報は複製せず、process_manifest.json から参照する。
#
# v15の重要変更:
#   - tenryuuku / tennryuuku の「残存クリーンアップ」は廃止。
#     10工程の rename_plan.csv の new_rel_path が完全正規形であることを前提にする。
#   - リネーム後に表記揺れが残る場合は、後処理で隠さず、11工程の失敗として停止する。
#   - dataset_file_lineage.csv は、削除・重複統合後の実在ファイルを基準に検証する。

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

has_audit_under_project <- function(root) {
  dir.exists(file.path(root, "data", "derived", "10_copy_audit")) ||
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
  candidates2 <- candidates2[vapply(candidates2, has_audit_under_project, logical(1))]
  if (length(candidates2) > 0) return(candidates2[1])

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

PROJECT_ROOT <- find_project_root()
DATA_ROOT <- file.path(PROJECT_ROOT, "data")
DERIVED_ROOT <- file.path(DATA_ROOT, "derived")
AUDIT_ROOT <- file.path(DERIVED_ROOT, "10_copy_audit")
RENAME_ROOT <- file.path(DERIVED_ROOT, "11_rename")

# NULLなら最新の10_copy_audit runを使用。
# 固定したい場合は、以下のように明示してください。
# AUDIT_RUN_DIR <- "data/derived/10_copy_audit/20260502_123456"
AUDIT_RUN_DIR <- NULL

# TRUE推奨。
# manual_review_required.csv に1行でもあれば、11工程を停止する。
STOP_IF_MANUAL_REVIEW_REQUIRED <- TRUE

# TRUE推奨。
# 11工程後に表記揺れが残った場合は、後処理で勝手に補正せず停止する。
STOP_IF_POST_RENAME_IRREGULAR <- TRUE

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

latest_audit_run_dir <- function(audit_root) {
  if (!dir.exists(audit_root)) stop(sprintf("AUDIT_ROOT が存在しません: %s", audit_root), call. = FALSE)

  # 11工程は 10工程の途中成果ではなく、完了済みrunだけを入力にする。
  # そのため rename_plan.csv だけでなく、手動確認CSV・コピー台帳・process_manifest も必須とする。
  required_files <- c(
    "rename_plan.csv",
    "manual_review_required.csv",
    "copy_manifest.csv",
    "process_manifest.json"
  )

  candidates <- list.dirs(audit_root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) {
    all(file.exists(file.path(d, required_files)))
  }, logical(1))
  candidates <- candidates[complete]

  if (length(candidates) == 0) {
    stop("完了済みの 10_copy_audit run が見つかりません。先に10を正常完了させてください。", call. = FALSE)
  }
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

copy_excel_tree <- function(from, to) {
  if (!dir.exists(from)) stop(sprintf("コピー元ディレクトリがありません: %s", from), call. = FALSE)
  mkdir_p(to)
  files <- list.files(from, recursive = TRUE, full.names = TRUE, pattern = "\\.(xls|xlsx)$", ignore.case = TRUE)
  files <- files[!grepl("/(tools|source_pages)/", norm_path(files), ignore.case = TRUE)]
  files <- files[!grepl("snapshot\\.zip", basename(files), ignore.case = TRUE)]
  if (length(files) == 0) stop(sprintf("コピー元にExcelファイルがありません: %s", from), call. = FALSE)
  for (src in files) {
    r <- rel_path(src, from)
    dst <- file.path(to, r)
    mkdir_p(dirname(dst))
    ok <- file.copy(src, dst, overwrite = FALSE, copy.date = TRUE)
    if (!ok) stop(sprintf("コピーに失敗しました: %s", src), call. = FALSE)
    try(Sys.chmod(dst, mode = "0666", use_umask = FALSE), silent = TRUE)
  }
}

# 10工程と同じ正規形の検査。
expected_codes <- data.frame(
  era_dir = c(rep("再編後", 4), rep("再編前", 8), rep("政令指定都市移行前", 3)),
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

is_strict_canonical_name <- function(filename) {
  grepl("^jinkousu_areaage_[rh][0-9]{2}-(04|10)-01_[a-z]+\\.xlsx?$", tolower(filename), perl = TRUE)
}

parse_canonical_parts <- function(filename) {
  filename_l <- tolower(filename)
  pattern <- "^jinkousu_areaage_([rh])([0-9]{2})-(04|10)-01_([a-z]+)\\.(xlsx?)$"
  m <- regexec(pattern, filename_l, perl = TRUE)
  x <- regmatches(filename_l, m)[[1]]
  if (length(x) == 0) {
    return(list(parse_status = "unparsed", month = NA_character_, area_code = NA_character_))
  }
  list(parse_status = "parsed", month = x[4], area_code = x[5])
}



has_forbidden_variant_after_canonicalize <- function(path) {
  # 10工程で生成された new_rel_path に残っていてはいけない表記揺れ。
  # これが TRUE になる場合、11工程で後処理するのではなく、10工程の正規化不備として止める。
  if (length(path) == 0 || is.na(path) || path == "") return(TRUE)
  x <- tolower(path)
  grepl("tennryuuku|tenryuuku", x) ||
    grepl("jinkousuu_", x) ||
    grepl("_[0-9]{1,2}_[0-9]{2}_01_", x) ||
    grepl("-[0-9]{1}-01_", x) ||
    grepl("01[a-z]+\\.xlsx?$", x)
}
post_rename_audit <- function(root) {
  files <- list.files(root, recursive = TRUE, full.names = TRUE, pattern = "\\.(xls|xlsx)$", ignore.case = TRUE)
  if (length(files) == 0) return(data.frame())

  rows <- vector("list", length(files))
  for (i in seq_along(files)) {
    r <- rel_path(files[i], root)
    parts <- strsplit(r, "/|\\\\", perl = TRUE)[[1]]
    era_dir <- if (length(parts) >= 4) parts[1] else NA_character_
    district_dir <- if (length(parts) >= 4) parts[2] else NA_character_
    month_dir <- if (length(parts) >= 4) parts[3] else NA_character_
    filename <- basename(files[i])
    p <- parse_canonical_parts(filename)

    expected_code <- expected_codes$expected_code[expected_codes$era_dir == era_dir & expected_codes$district_dir == district_dir]
    if (length(expected_code) == 0) expected_code <- NA_character_

    expected_code_match <- if (is.na(expected_code) || is.na(p$area_code)) NA else identical(expected_code, p$area_code)
    month_folder_match <- if (is.na(month_dir) || is.na(p$month)) NA else identical(month_dir, p$month)
    strict <- is_strict_canonical_name(filename) &&
      !is.na(expected_code_match) && expected_code_match &&
      !is.na(month_folder_match) && month_folder_match

    rows[[i]] <- data.frame(
      rel_path = r,
      file_name = filename,
      era_dir = era_dir,
      district_dir = district_dir,
      month_dir = month_dir,
      parse_status = p$parse_status,
      area_code = p$area_code,
      expected_code = expected_code,
      expected_code_match = expected_code_match,
      month_folder_match = month_folder_match,
      strict_canonical = strict,
      irregular = !strict,
      sha256 = sha256_file(files[i]),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

# =========================
# 実行開始
# =========================

message("PROJECT_ROOT: ", norm_path(PROJECT_ROOT))
message("AUDIT_ROOT: ", norm_path(AUDIT_ROOT))

if (is.null(AUDIT_RUN_DIR)) {
  AUDIT_RUN_DIR <- latest_audit_run_dir(AUDIT_ROOT)
}
AUDIT_RUN_DIR <- norm_path(AUDIT_RUN_DIR)

plan_path <- file.path(AUDIT_RUN_DIR, "rename_plan.csv")
manual_path <- file.path(AUDIT_RUN_DIR, "manual_review_required.csv")
audit_process_manifest_path <- file.path(AUDIT_RUN_DIR, "process_manifest.json")

if (!file.exists(plan_path)) stop(sprintf("rename_plan.csv が見つかりません: %s", plan_path), call. = FALSE)
if (!file.exists(manual_path)) stop(sprintf("manual_review_required.csv が見つかりません: %s", manual_path), call. = FALSE)
if (!file.exists(file.path(AUDIT_RUN_DIR, "copy_manifest.csv"))) stop(sprintf("copy_manifest.csv が見つかりません: %s", file.path(AUDIT_RUN_DIR, "copy_manifest.csv")), call. = FALSE)

plan <- read_csv_safe(plan_path)
manual_review <- read_csv_safe(manual_path)

if (STOP_IF_MANUAL_REVIEW_REQUIRED && nrow(manual_review) > 0) {
  stop(sprintf(
    "manual_review_required.csv に %d 行あります。新規・消失・未承認の表記揺れを人間が確認してから実行してください: %s",
    nrow(manual_review), manual_path
  ), call. = FALSE)
}

required_cols <- c("copied_rel_path", "new_rel_path", "approved_for_rename", "rename_action", "canonical_name")
missing_cols <- setdiff(required_cols, names(plan))
if (length(missing_cols) > 0) {
  stop(sprintf("rename_plan.csv に必要な列がありません: %s", paste(missing_cols, collapse = ", ")), call. = FALSE)
}

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
rename_run_root <- file.path(RENAME_ROOT, run_id)
mkdir_p(rename_run_root)

message("10_copy_audit 入力: ", AUDIT_RUN_DIR)
message("11_rename 出力先: ", rename_run_root)

copy_excel_tree(AUDIT_RUN_DIR, rename_run_root)

plan$approved_for_rename_logical <- tolower(as.character(plan$approved_for_rename)) %in% c("true", "t", "1", "yes")
to_rename <- plan[plan$rename_action == "rename" & plan$approved_for_rename_logical, , drop = FALSE]

# 10工程の正規化結果を11工程でも再検査する。
# ここで new_rel_path に tenryuuku 等が残っていれば、残存補正ではなく設計不備として停止する。
rename_plan_canonical_errors <- to_rename[
  vapply(to_rename$new_rel_path, has_forbidden_variant_after_canonicalize, logical(1)),
  , drop = FALSE
]
write_csv_utf8(rename_plan_canonical_errors, file.path(rename_run_root, "rename_plan_canonical_errors.csv"))
if (nrow(rename_plan_canonical_errors) > 0) {
  stop(sprintf(
    "rename_plan の new_rel_path に正規化後も表記揺れが残っています。rename_plan_canonical_errors.csv を確認してください: %s",
    file.path(rename_run_root, "rename_plan_canonical_errors.csv")
  ), call. = FALSE)
}

rename_log_rows <- vector("list", nrow(to_rename))

for (i in seq_len(nrow(to_rename))) {
  old_rel <- to_rename$copied_rel_path[i]
  new_rel <- to_rename$new_rel_path[i]
  old_abs <- file.path(rename_run_root, old_rel)
  new_abs <- file.path(rename_run_root, new_rel)

  status <- "renamed"
  note <- ""
  old_sha <- if (file.exists(old_abs)) sha256_file(old_abs) else NA_character_
  new_sha <- NA_character_

  if (!file.exists(old_abs)) {
    status <- "error_missing_source"
    note <- "source file not found in renamed copy"
  } else if (is.na(new_rel) || new_rel == "") {
    status <- "error_empty_target"
    note <- "new_rel_path is empty"
  } else if (file.exists(new_abs)) {
    new_sha <- sha256_file(new_abs)
    if (identical(old_sha, new_sha)) {
      # 重要:
      # すでに正規名ファイルが存在し、かつsha256が同一なら、これは重複コピーです。
      # 以前の版ではここでskipして旧名ファイルを残していたため、post_rename_irregularities.csvに
      # tenryuuku等が残ることがありました。11工程はderived配下だけを扱うため、旧名側を削除します。
      ok_remove <- unlink(old_abs)
      if (ok_remove == 0 && !file.exists(old_abs)) {
        status <- "deduplicated_target_same_sha256"
        note <- "target already existed with same sha256; old irregular filename was removed from derived copy"
      } else {
        status <- "error_duplicate_source_remove_failed"
        note <- "target exists with same sha256, but removing old irregular file failed"
      }
    } else {
      status <- "error_target_exists_different_sha256"
      note <- "target exists and sha256 differs"
    }
  } else {
    mkdir_p(dirname(new_abs))
    ok <- file.rename(old_abs, new_abs)
    if (!ok) {
      status <- "error_rename_failed"
      note <- "file.rename returned FALSE"
    } else {
      new_sha <- sha256_file(new_abs)
    }
  }

  rename_log_rows[[i]] <- data.frame(
    old_rel_path = old_rel,
    new_rel_path = new_rel,
    old_abs_path = norm_path(old_abs),
    new_abs_path = norm_path(new_abs),
    original_file_name = to_rename$file_name[i],
    canonical_name = to_rename$canonical_name[i],
    issue_type = to_rename$issue_type[i],
    source_file_sha256 = if ("source_file_sha256" %in% names(to_rename)) to_rename$source_file_sha256[i] else NA_character_,
    old_sha256_before_rename = old_sha,
    new_sha256_after_rename = if (!is.na(new_sha)) new_sha else if (file.exists(new_abs)) sha256_file(new_abs) else NA_character_,
    status = status,
    note = note,
    stringsAsFactors = FALSE
  )
}

rename_log <- if (length(rename_log_rows) == 0) data.frame() else do.call(rbind, rename_log_rows)
write_csv_utf8(rename_log, file.path(rename_run_root, "rename_log.csv"))

if (nrow(rename_log) > 0 && any(grepl("^error_", rename_log$status))) {
  write_csv_utf8(rename_log[grepl("^error_", rename_log$status), , drop = FALSE], file.path(rename_run_root, "rename_errors.csv"))
  stop(sprintf("リネームエラーがあります。rename_errors.csv を確認してください: %s", file.path(rename_run_root, "rename_errors.csv")), call. = FALSE)
}

post_audit <- post_rename_audit(rename_run_root)
write_csv_utf8(post_audit, file.path(rename_run_root, "post_rename_audit.csv"))
post_irregular <- post_audit[post_audit$irregular, , drop = FALSE]
write_csv_utf8(post_irregular, file.path(rename_run_root, "post_rename_irregularities.csv"))

if (STOP_IF_POST_RENAME_IRREGULAR && nrow(post_irregular) > 0) {
  stop(sprintf(
    "リネーム後も表記揺れが残っています。post_rename_irregularities.csv を確認してください: %s",
    file.path(rename_run_root, "post_rename_irregularities.csv")
  ), call. = FALSE)
}

lineage <- read_csv_safe(file.path(AUDIT_RUN_DIR, "copy_manifest.csv"))
if (nrow(lineage) > 0) {
  # dataset_file_lineage.csv は、00凍結スナップショットから10コピー、11リネーム後までをつなぐ台帳。
  #
  # copied_rel_path  : 10工程でコピーされた時点の相対パス
  # renamed_rel_path : 11工程で正規化された後の相対パス
  # renamed_sha256   : 11工程後の実ファイルsha256
  #
  # ここで重要なのは、rename_plan に従って「旧名行も新名パスへ接続する」こと。
  # これにより、元の表記揺れファイルがどの正規名へ移ったかを追跡できる。
  lineage$rename_run_id <- run_id
  lineage$rename_run_root <- norm_path(rename_run_root)
  lineage$renamed_rel_path <- lineage$copied_rel_path

  if (nrow(to_rename) > 0) {
    for (i in seq_len(nrow(to_rename))) {
      idx <- lineage$copied_rel_path == to_rename$copied_rel_path[i]
      lineage$renamed_rel_path[idx] <- to_rename$new_rel_path[i]
    }
  }

  lineage$renamed_abs_path <- norm_path(file.path(rename_run_root, lineage$renamed_rel_path))
  lineage$renamed_file_exists <- file.exists(lineage$renamed_abs_path)
  lineage$renamed_sha256 <- vapply(
    lineage$renamed_abs_path,
    function(p) if (file.exists(p)) sha256_file(p) else NA_character_,
    character(1)
  )

  write_csv_utf8(lineage, file.path(rename_run_root, "dataset_file_lineage.csv"))

  lineage_missing <- lineage[!lineage$renamed_file_exists, , drop = FALSE]
  write_csv_utf8(lineage_missing, file.path(rename_run_root, "dataset_file_lineage_missing_files.csv"))

  # 11工程の出口検証。
  # 20工程は dataset_file_lineage.csv を入口にするため、
  # 台帳上の一意な renamed_rel_path と、実際に11工程run配下に存在するExcelファイルを突合する。
  # ここでは lineage の行数ではなく unique(renamed_rel_path) を使う。
  # 同一sha256の重複統合では、複数の元ファイル行が1つの正規化後ファイルへ接続される可能性があるため。
  actual_excel_files <- list.files(
    rename_run_root,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "\\.(xls|xlsx)$",
    ignore.case = TRUE
  )
  actual_excel_files <- actual_excel_files[!grepl("/(tools|source_pages)/", norm_path(actual_excel_files), ignore.case = TRUE)]
  actual_excel_files <- actual_excel_files[!grepl("snapshot\\.zip", basename(actual_excel_files), ignore.case = TRUE)]

  normalize_rel_for_compare <- function(x) {
    gsub("\\\\", "/", as.character(x), perl = TRUE)
  }

  actual_rel_paths <- sort(normalize_rel_for_compare(vapply(actual_excel_files, rel_path, character(1), base = rename_run_root)))
  lineage_unique_rel_paths <- sort(unique(normalize_rel_for_compare(lineage$renamed_rel_path)))

  files_not_in_lineage <- setdiff(actual_rel_paths, lineage_unique_rel_paths)
  lineage_not_in_files <- setdiff(lineage_unique_rel_paths, actual_rel_paths)

  lineage_file_count_audit <- data.frame(
    check_name = c(
      "actual_excel_file_count",
      "lineage_row_count",
      "lineage_unique_renamed_rel_path_count",
      "files_not_in_lineage_count",
      "lineage_not_in_files_count"
    ),
    value = as.character(c(
      length(actual_rel_paths),
      nrow(lineage),
      length(lineage_unique_rel_paths),
      length(files_not_in_lineage),
      length(lineage_not_in_files)
    )),
    note = c(
      "11工程run配下に実在するExcelファイル数。",
      "dataset_file_lineage.csv の行数。重複統合がある場合、実ファイル数より多くなることがあります。",
      "dataset_file_lineage.csv の一意な renamed_rel_path 数。通常は実Excelファイル数と一致すべきです。",
      "実ファイルとして存在するが dataset_file_lineage.csv に載っていないExcelファイル数。0件であるべきです。",
      "dataset_file_lineage.csv に載っているが実ファイルとして存在しないExcelファイル数。0件であるべきです。"
    ),
    stringsAsFactors = FALSE
  )
  write_csv_utf8(lineage_file_count_audit, file.path(rename_run_root, "lineage_file_count_audit.csv"))

  lineage_extra_files <- data.frame(
    rel_path = files_not_in_lineage,
    issue_type = rep(
      "actual_file_not_listed_in_dataset_file_lineage",
      length(files_not_in_lineage)
    ),
    note = rep(
      "11工程run配下に実在しますが、dataset_file_lineage.csv の renamed_rel_path に存在しないExcelファイルです。20工程で読み飛ばされる可能性があります。",
      length(files_not_in_lineage)
    ),
    stringsAsFactors = FALSE
  )
  write_csv_utf8(lineage_extra_files, file.path(rename_run_root, "lineage_extra_files.csv"))

  lineage_missing_unique_files <- data.frame(
    rel_path = lineage_not_in_files,
    issue_type = rep(
      "dataset_file_lineage_path_not_found_in_actual_files",
      length(lineage_not_in_files)
    ),
    note = rep(
      "dataset_file_lineage.csv の renamed_rel_path に存在しますが、11工程run配下に実ファイルが存在しないExcelファイルです。",
      length(lineage_not_in_files)
    ),
    stringsAsFactors = FALSE
  )
  write_csv_utf8(lineage_missing_unique_files, file.path(rename_run_root, "lineage_missing_unique_files.csv"))

  if (nrow(lineage_missing) > 0 || length(files_not_in_lineage) > 0 || length(lineage_not_in_files) > 0) {
    stop(sprintf(
      "dataset_file_lineage.csv と実Excelファイルの突合に不一致があります。dataset_file_lineage_missing_files.csv / lineage_file_count_audit.csv / lineage_extra_files.csv / lineage_missing_unique_files.csv を確認してください: %s",
      rename_run_root
    ), call. = FALSE)
  }
} else {
  lineage_missing <- data.frame()
  lineage_file_count_audit <- data.frame()
  lineage_extra_files <- data.frame()
  lineage_missing_unique_files <- data.frame()
}

# 10工程のprocess_manifestを読み、00の凍結スナップショットへの参照を継承する。
audit_process_manifest <- NULL
if (file.exists(audit_process_manifest_path)) {
  audit_process_manifest <- jsonlite::read_json(audit_process_manifest_path, simplifyVector = FALSE)
}

process_manifest <- list(
  process = list(
    step_no = "11",
    step_name = "rename_files_from_plan",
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
    audit_run_dir = AUDIT_RUN_DIR,
    audit_process_manifest = if (file.exists(audit_process_manifest_path)) norm_path(audit_process_manifest_path) else NA_character_,
    rename_plan_csv = norm_path(plan_path),
    manual_review_required_csv = norm_path(manual_path),
    inherited_source_snapshot = if (!is.null(audit_process_manifest)) audit_process_manifest$input else NULL
  ),
  output = list(
    rename_run_root = norm_path(rename_run_root),
    rename_log_csv = norm_path(file.path(rename_run_root, "rename_log.csv")),
    post_rename_audit_csv = norm_path(file.path(rename_run_root, "post_rename_audit.csv")),
    post_rename_irregularities_csv = norm_path(file.path(rename_run_root, "post_rename_irregularities.csv")),
    rename_plan_canonical_errors_csv = norm_path(file.path(rename_run_root, "rename_plan_canonical_errors.csv")),
    dataset_file_lineage_csv = norm_path(file.path(rename_run_root, "dataset_file_lineage.csv")),
    dataset_file_lineage_missing_files_csv = norm_path(file.path(rename_run_root, "dataset_file_lineage_missing_files.csv")),
    lineage_file_count_audit_csv = norm_path(file.path(rename_run_root, "lineage_file_count_audit.csv")),
    lineage_extra_files_csv = norm_path(file.path(rename_run_root, "lineage_extra_files.csv")),
    lineage_missing_unique_files_csv = norm_path(file.path(rename_run_root, "lineage_missing_unique_files.csv"))
  ),
  checks = list(
    planned_rename_rows = nrow(to_rename),
    rename_log_rows = nrow(rename_log),
    rename_error_rows = if (nrow(rename_log) > 0) sum(grepl("^error_", rename_log$status)) else 0,
    post_rename_total_excel_files = nrow(post_audit),
    post_rename_irregular_files = nrow(post_irregular),
    rename_plan_canonical_error_files = nrow(rename_plan_canonical_errors),
    lineage_missing_files = if (exists("lineage_missing")) nrow(lineage_missing) else NA_integer_,
    lineage_actual_excel_files = if (exists("actual_rel_paths")) length(actual_rel_paths) else NA_integer_,
    lineage_unique_renamed_rel_paths = if (exists("lineage_unique_rel_paths")) length(lineage_unique_rel_paths) else NA_integer_,
    lineage_extra_files = if (exists("lineage_extra_files")) nrow(lineage_extra_files) else NA_integer_,
    lineage_missing_unique_files = if (exists("lineage_missing_unique_files")) nrow(lineage_missing_unique_files) else NA_integer_,
    stopped_if_manual_review_required = STOP_IF_MANUAL_REVIEW_REQUIRED,
    stopped_if_post_rename_irregular = STOP_IF_POST_RENAME_IRREGULAR,
    manual_review_rows_at_input = nrow(manual_review)
  ),
  policy = list(
    archive_is_immutable = TRUE,
    raw_download_metadata_is_referenced_not_copied = TRUE,
    only_baseline_approved_irregularities_are_renamed = TRUE,
    new_irregularities_require_human_review = TRUE
  )
)
write_json_pretty(process_manifest, file.path(rename_run_root, "process_manifest.json"))

readme <- c(
  "# 11 rename result",
  "",
  paste0("audit_run_dir: ", AUDIT_RUN_DIR),
  paste0("rename_run_root: ", norm_path(rename_run_root)),
  "",
  "## rule",
  "Only rows approved by baseline in rename_plan.csv were renamed.",
  "The original archive under data/archive was not modified.",
  "Original download metadata is not physically copied forward; it is inherited by reference through process_manifest.json.",
  "",
  "## outputs",
  "run root: canonicalized files for the next shaping/duckdb step",
  "rename_log.csv: old path -> new path and status",
  "post_rename_audit.csv: filename check after rename",
  "post_rename_irregularities.csv: should be empty; if not, this step stops",
  "rename_plan_canonical_errors.csv: should be empty; verifies new_rel_path before rename",
  "dataset_file_lineage.csv: source archive file -> copied file -> renamed file with sha256",
  "dataset_file_lineage_missing_files.csv: should be empty; verifies lineage paths",
  "lineage_file_count_audit.csv: compares unique renamed_rel_path count with actual Excel file count",
  "lineage_extra_files.csv: should be empty; actual Excel files not listed in dataset_file_lineage",
  "lineage_missing_unique_files.csv: should be empty; unique lineage paths missing from actual Excel files",
  "process_manifest.json: lineage reference to 10_copy_audit and inherited 00 download snapshot",
  ""
)
write_text_utf8(readme, file.path(rename_run_root, "README_11_rename.txt"))

# =========================
# 終了メッセージ
# =========================

post_irregular_message <- if (nrow(post_irregular) > 0) {
  "注意: post_rename_irregularities.csv を確認してください。"
} else {
  "リネーム後の表記揺れは0件です。次工程へ進めます。"
}

canonical_check_message <- if (nrow(rename_plan_canonical_errors) > 0) {
  "注意: rename_plan の正規化結果に問題があります。rename_plan_canonical_errors.csv を確認してください。"
} else {
  "rename_plan の正規化結果に残存揺れはありません。"
}

lineage_message <- if (exists("lineage_missing") && nrow(lineage_missing) > 0) {
  "注意: dataset_file_lineage に存在しない出力パスがあります。dataset_file_lineage_missing_files.csv を確認してください。"
} else {
  "dataset_file_lineage の出力パスはすべて存在します。"
}

lineage_count_message <- if ((exists("lineage_extra_files") && nrow(lineage_extra_files) > 0) ||
                             (exists("lineage_missing_unique_files") && nrow(lineage_missing_unique_files) > 0)) {
  "注意: dataset_file_lineage と実Excelファイルの突合に不一致があります。lineage_file_count_audit.csv を確認してください。"
} else if (exists("actual_rel_paths") && exists("lineage_unique_rel_paths")) {
  sprintf(
    "dataset_file_lineage と実Excelファイルの突合は一致しています。実Excel=%d件 / 一意なrenamed_rel_path=%d件。",
    length(actual_rel_paths),
    length(lineage_unique_rel_paths)
  )
} else {
  "dataset_file_lineage と実Excelファイルの突合対象はありません。"
}

message("完了: 11 ファイル名リネーム")
message("入力元10工程: ", AUDIT_RUN_DIR)
message("出力先: ", rename_run_root)
message("リネーム対象数: ", nrow(to_rename))
message("rename_plan正規化エラー数: ", nrow(rename_plan_canonical_errors))
message("リネーム後の表記揺れ数: ", nrow(post_irregular))
message("実Excelファイル数: ", if (exists("actual_rel_paths")) length(actual_rel_paths) else NA_integer_)
message("一意なrenamed_rel_path数: ", if (exists("lineage_unique_rel_paths")) length(lineage_unique_rel_paths) else NA_integer_)
message("台帳外の実Excelファイル数: ", if (exists("lineage_extra_files")) nrow(lineage_extra_files) else NA_integer_)
message("実ファイル未存在の一意な台帳パス数: ", if (exists("lineage_missing_unique_files")) nrow(lineage_missing_unique_files) else NA_integer_)
message(canonical_check_message)
message(lineage_message)
message(lineage_count_message)
message(post_irregular_message)
