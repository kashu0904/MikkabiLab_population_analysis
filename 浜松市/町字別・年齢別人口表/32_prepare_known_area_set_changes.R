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
#   metadata/<snapshot_id>/known_area_set_changes_draft_from_<run_id>.csv
#   metadata/<snapshot_id>/known_area_set_changes_draft_summary_from_<run_id>.csv
#   metadata/known_area_set_changes.csv が無ければ、空の管理表も作成する。
#   metadata/known_area_set_changes_archive.csv が無ければ、空の履歴管理表も作成する。
#   metadata/area_name_alias_rules.csv が無ければ、空のaliasルール表も作成する。
#
# 運用:
#   1) 31_build_population_duckdb_from_cache.R を実行する。
#   2) 本スクリプトを実行する。
#   3) metadata/<snapshot_id>/ 内の draft / summary を開く。
#   4) 目視確認した行だけ classification / action / note 等を記入する。
#   5) 確定行を metadata/known_area_set_changes.csv へ追記する。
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

find_31_root_under <- function(root) {
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, recursive = TRUE, full.names = TRUE)
  dirs <- normalizePath(dirs, winslash = "/", mustWork = FALSE)
  dirs[grepl("data/processed/31_build_population_duckdb$", dirs)]
}

project_root_from_31_root <- function(step_root) {
  # step_root は .../data/processed/31_build_population_duckdb を想定する。
  # 3階層戻すと、data/ を直下に持つプロジェクトルートになる。
  dirname(dirname(dirname(step_root)))
}

find_project_root <- function() {
  # 32工程は31工程の audit/area_set_changes_unclassified.csv を読む補助工程なので、
  # download script ではなく 31_build_population_duckdb を基準にPROJECT_ROOTを特定する。

  # 1. SCRIPT_DIR / getwd() から親方向に、31工程出力を持つルートを探す。
  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates <- candidates[vapply(candidates, has_31_root, logical(1))]
  if (length(candidates) > 0) return(candidates[1])

  # 2. 親方向で見つからない場合は、SCRIPT_DIR / getwd() 配下を下方向に探索する。
  #    これにより、親プロジェクト直下から実行しても
  #    浜松市/町字別・年齢別人口表/data/processed/31_build_population_duckdb を検出できる。
  search_roots <- unique(c(SCRIPT_DIR, getwd()))
  found <- character(0)
  for (sr in search_roots) {
    found <- c(found, find_31_root_under(sr))
  }
  found <- unique(normalizePath(found, winslash = "/", mustWork = FALSE))
  if (length(found) > 0) return(project_root_from_31_root(found[1]))

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "data/processed/31_build_population_duckdb を持つ31工程出力フォルダが見つかりません。\n",
    "先に31工程を実行したうえで、そのプロジェクト配下から32工程を実行してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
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

normalize_yyyy_mm <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- trimws(x)
  
  out <- x
  
  # すでに YYYY-MM ならそのまま
  ok <- grepl("^\\d{4}-(0[1-9]|1[0-2])$", out)
  out[ok] <- out[ok]
  
  # YYYY-M を YYYY-MM へ
  m1 <- regexec("^(\\d{4})-([1-9])$", out)
  r1 <- regmatches(out, m1)
  for (i in seq_along(r1)) {
    if (length(r1[[i]]) == 3L) {
      out[i] <- sprintf("%s-%02d", r1[[i]][2], as.integer(r1[[i]][3]))
    }
  }
  
  # Excel等で Oct-06 のように見える文字列へ変換されていた場合に YYYY-MM へ戻す
  month_map <- c(
    Jan = "01", Feb = "02", Mar = "03", Apr = "04",
    May = "05", Jun = "06", Jul = "07", Aug = "08",
    Sep = "09", Oct = "10", Nov = "11", Dec = "12"
  )
  
  m2 <- regexec("^([A-Za-z]{3})-(\\d{2})$", out)
  r2 <- regmatches(out, m2)
  for (i in seq_along(r2)) {
    if (length(r2[[i]]) == 3L) {
      mon <- r2[[i]][2]
      mon <- paste0(toupper(substr(mon, 1, 1)), tolower(substr(mon, 2, 3)))
      
      yy <- as.integer(r2[[i]][3])
      yyyy <- ifelse(yy >= 80, 1900 + yy, 2000 + yy)
      
      if (mon %in% names(month_map)) {
        out[i] <- sprintf("%04d-%s", yyyy, month_map[[mon]])
      }
    }
  }
  
  out
}

excel_text <- function(x) {
  x <- normalize_yyyy_mm(x)
  ifelse(x == "", "", paste0('="', x, '"'))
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

alias_rule_cols <- c(
  "raw_area_name", "canonical_area_name", "note"
)

PROJECT_ROOT <- find_project_root()
STEP_ROOT <- file.path(PROJECT_ROOT, "data", "processed", "31_build_population_duckdb")
METADATA_ROOT <- file.path(PROJECT_ROOT, "metadata")
mkdir_p(METADATA_ROOT)

RUN_DIR <- latest_31_run_dir(STEP_ROOT)
run_id <- basename(RUN_DIR)
input_path <- file.path(RUN_DIR, "audit", "area_set_changes_unclassified.csv")
known_path <- file.path(METADATA_ROOT, "known_area_set_changes.csv")
archive_path <- file.path(METADATA_ROOT, "known_area_set_changes_archive.csv")
alias_path <- file.path(METADATA_ROOT, "area_name_alias_rules.csv")
snapshot_id <- run_id
snapshot_dir <- file.path(METADATA_ROOT, snapshot_id)

if (dir.exists(snapshot_dir)) {
  suffix <- 1L
  repeat {
    candidate_snapshot_id <- paste0(snapshot_id, "_", sprintf("%02d", suffix))
    candidate_snapshot_dir <- file.path(METADATA_ROOT, candidate_snapshot_id)
    if (!dir.exists(candidate_snapshot_dir)) {
      snapshot_id <- candidate_snapshot_id
      snapshot_dir <- candidate_snapshot_dir
      break
    }
    suffix <- suffix + 1L
  }
}

mkdir_p(snapshot_dir)
draft_path <- file.path(snapshot_dir, paste0("known_area_set_changes_draft_from_", run_id, ".csv"))
summary_path <- file.path(snapshot_dir, paste0("known_area_set_changes_draft_summary_from_", run_id, ".csv"))

x <- read_csv_safe(input_path)
for (cc in c("source_workbook", "source_sheet", "reference_sheet", "change_type", "area_name", "area_level")) {
  if (!cc %in% names(x)) x[[cc]] <- character(nrow(x))
}

if (!file.exists(known_path)) {
  write_csv_utf8(empty_df(rule_cols), known_path)
}

if (!file.exists(archive_path)) {
  write_csv_utf8(empty_df(rule_cols), archive_path)
}

if (!file.exists(alias_path)) {
  write_csv_utf8(empty_df(alias_rule_cols), alias_path)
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
    source_sheets <- sort(unique(normalize_yyyy_mm(hit$source_sheet)))
    source_sheets <- source_sheets[source_sheets != ""]
    
    sum_rows[[i]] <- data.frame(
      source_workbook = first$source_workbook,
      area_name = first$area_name,
      change_type = first$change_type,
      area_level = first$area_level,
      n_rows = as.character(nrow(hit)),
      first_source_sheet = if (length(source_sheets) == 0) "" else excel_text(source_sheets[1]),
      last_source_sheet = if (length(source_sheets) == 0) "" else excel_text(tail(source_sheets, 1)),
      classification_hint = classification_hint,
      stringsAsFactors = FALSE
    )
  }
  draft <- do.call(rbind, rows)
  summary <- do.call(rbind, sum_rows)
}

write_csv_utf8(draft, draft_path)
write_csv_utf8(summary, summary_path)

completion_report <- c(
  "============================================================",
  "32工程 完了レポート",
  "31工程の未分類町字集合差分から、既知変遷登録用ドラフトを作成しました。",
  "============================================================",
  "",
  "【0. 入出力】",
  "  metadataフォルダは PROJECT_ROOT/metadata を使用します。",
  "  data/ 配下ではないため、data/ を再生成しても管理CSVは残ります。",
  paste0("  31工程run: ", RUN_DIR),
  paste0("  入力: ", input_path),
  paste0("  既知変遷管理表: ", known_path),
  paste0("  既知変遷archive管理表: ", archive_path),
  paste0("  地域名aliasルール表: ", alias_path),
  paste0("  snapshotフォルダ: ", snapshot_dir),
  paste0("  snapshot_id: ", snapshot_id),
  paste0("  ドラフト出力: ", draft_path),
  paste0("  要約出力: ", summary_path),
  paste0("  未分類差分グループ数: ", nrow(draft)),
  "",
  "【1. この工程の目的】",
  "  31工程で未分類だった町字集合差分を、確認・登録しやすい形に整理します。",
  "  32工程は人口データ本体を変更しません。",
  "  この工程で作るdraftは、確認作業用の下書きです。",
  "  確認済みの行だけ known_area_set_changes.csv へ転記してください。",
  "",
  "【2. 出力CSVの位置づけ】",
  "  known_area_set_changes.csv:",
  "    31工程が読む正式な既知差分管理表です。",
  "    ここに登録された差分は、次回31工程で classified として扱われます。",
  "    登録すると area_set_changes_unclassified.csv から外れます。",
  "    ただし、現状の31工程では population_long の area_name は変更しません。",
  "",
  "  known_area_set_changes_archive.csv:",
  "    known_area_set_changes.csv で確認した差分のうち、area_name_alias_rules.csv へ移行したもの、または現役ルールから外した判断履歴を残すための管理表です。",
  "    31工程はこのファイルを読みません。",
  "    このファイルが無い場合、32工程が空テンプレートを作成します。",
  "    例: spelling_variant として確認した行を area_name_alias_rules.csv へ昇格した後、その判断履歴を archive に移します。",
  "",
  "  area_name_alias_rules.csv:",
  "    31工程が読む正式な地域名aliasルール表です。",
  "    表記揺れ・旧字体・ケ/ヶなど、実際に population_long の area_name を正規化したいものだけを登録します。",
  "    このファイルが無い場合、32工程が空テンプレートを作成します。",
  "    住居表示・地区所属変更・町字新設廃止のような複雑な差分はここへ入れず、known_area_set_changes.csv 側で管理してください。",
  "",
  "  <snapshot_id>/known_area_set_changes_draft_from_<run_id>.csv:",
  "    未分類差分を、確認・記入しやすい単位にまとめた下書きです。",
  "    このファイル自体は31工程では読みません。",
  "    確認済みの行だけ known_area_set_changes.csv へ転記してください。",
  "    32工程を複数回実行してもファイルが散らからないよう、metadata直下のsnapshot_idフォルダへ保存します。",
  "",
  "  <snapshot_id>/known_area_set_changes_draft_summary_from_<run_id>.csv:",
  "    draftの要約表です。",
  "    どの町字差分が、どの期間に出ているかを確認するための一覧です。",
  "    原則として編集対象ではありません。",
  "    draftと同じsnapshot_idフォルダへ保存します。",
  "",
  "【3. known_area_set_changes.csv の使い方】",
  "  このCSVは、31工程が読む正式な既知差分管理表です。",
  "  31工程で検出された町字集合差分のうち、確認済みのものだけを登録します。",
  "",
  "  登録すると起きること:",
  "    - 次回31工程で area_set_changes_classified.csv 側に分類されます。",
  "    - area_set_changes_unclassified.csv から外れます。",
  "    - STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES=TRUE にした場合も、その差分では停止しなくなります。",
  "",
  "  登録しても起きないこと:",
  "    - population_long の area_name は変更されません。",
  "    - 地区名は自動で再割当されません。",
  "    - 旧町名と新町名は自動統合されません。",
  "",
  "  注意:",
  "    known_area_set_changes.csv は、町字集合差分を既知化する管理表です。",
  "    現状の31工程では、この表に登録しても population_long の area_name は変更されません。",
  "    データ本体の名寄せ・地区再割当は、別工程または別ルールで明示的に行います。",
  "",
  "【4. known_area_set_changes.csv の列説明】",
  "  source_workbook:",
  "    差分が出た地区ブック名を書きます。",
  "    例: 04_都田地区.xlsx",
  "    原則必須です。",
  "",
  "  source_sheet:",
  "    特定年月だけに限定する場合は YYYY-MM で書きます。",
  "    全期間に適用する場合は空欄にします。",
  "",
  "  reference_sheet:",
  "    比較基準になった最新シートです。",
  "    通常は空欄で構いません。",
  "    特定の最新基準シートに限定したい場合だけ書きます。",
  "",
  "  change_type:",
  "    差分の向きを書きます。",
  "    not_in_latest_reference または missing_from_sheet_vs_latest を書きます。",
  "    31工程の差分方向と一致させてください。",
  "",
  "  area_name:",
  "    差分対象の町字名を書きます。",
  "    draftに出ている名称を基本的にそのまま使います。",
  "",
  "  area_level:",
  "    地域階層を書きます。",
  "    町字レベルなら aza と書きます。",
  "",
  "  classification:",
  "    差分の理由分類を書きます。",
  "    例:",
  "      district_reassignment   地区所属・地区扱いの変更",
  "      spelling_variant        表記揺れ",
  "      ward_prefix_variant     区名接頭辞の有無",
  "      residential_addressing  住居表示・町名整理",
  "      new_area                町字新設",
  "      discontinued_area       町字廃止・消滅",
  "      unresolved              未解決",
  "",
  "  canonical_area_name:",
  "    代表名・正規名を書きます。",
  "    表記揺れなら統一後の名称を書きます。",
  "    地区所属変更や住居表示を既知化するだけなら、area_name と同じでも構いません。",
  "    未確認なら空欄にします。",
  "",
  "  action:",
  "    31工程・後続工程での扱いを書きます。",
  "    基本は mark_known です。",
  "    表記揺れとして同一視したい場合のみ alias を使います。",
  "    未確認なら manual_review のままにし、known_area_set_changes.csv へは転記しません。",
  "",
  "  valid_from:",
  "    その扱いが有効になる開始年月を書きます。",
  "    分かる場合は YYYY-MM で書きます。",
  "    不明なら空欄でも構いません。",
  "",
  "  valid_to:",
  "    その扱いが有効な終了年月を書きます。",
  "    分かる場合は YYYY-MM で書きます。",
  "    不明または現在まで続く場合は空欄でも構いません。",
  "",
  "  confidence:",
  "    判断根拠の強さを書きます。",
  "    推奨値:",
  "      official_confirmed  町字変更告示、行政資料、統計書などで確認済み",
  "      confirmed           公的資料ではないが、資料・時系列・地域事情から確認済み",
  "      inferred            推定。可能性は高いが未確認",
  "      unresolved          未解決。known_area_set_changes.csv には原則転記しない",
  "",
  "  note:",
  "    判断根拠を書きます。",
  "    例:",
  "      1993-04〜2002-10は都田地区に収録され、2003-04以降は新都田地区として分離したため、31工程では既知差分として扱う。",
  "",
  "【5. change_type の意味】",
  "  not_in_latest_reference:",
  "    過去シート側には存在するが、最新基準シートには存在しない町字です。",
  "    旧町名、旧所属、過去だけの表記、地区分離前の町字などが該当します。",
  "",
  "  missing_from_sheet_vs_latest:",
  "    最新基準シートには存在するが、過去シート側には存在しない町字です。",
  "    新町名、住居表示後の町名、後年追加された町字、地区分離後の町字などが該当します。",
  "",
  "【6. action の意味】",
  "  重要:",
  "    現状の31工程では、known_area_set_changes.csv の action は監査上の扱いを示すメタ情報です。",
  "    action = mark_known や action = alias と書いても、それだけで population_long の area_name は変更されません。",
  "",
  "  mark_known:",
  "    既知差分として扱います。",
  "    現状の31工程ではデータ本体を変更しません。",
  "    地区所属変更、住居表示、町字新設・廃止など、差分としては正しいが31工程では変換しない場合に使います。",
  "",
  "  alias:",
  "    同一地名・表記揺れとして扱う意図を示します。",
  "    現状の known_area_set_changes.csv ではデータ本体を変更しません。",
  "    表記だけが違い、同じ町字として扱ってよい場合に使います。",
  "    実際に area_name を正規化したい場合は、metadata/area_name_alias_rules.csv に登録してください。",
  "",
  "  manual_review:",
  "    要確認です。",
  "    draft段階で使います。",
  "    原則として、この状態の行は known_area_set_changes.csv へ転記しません。",
  "",
  "  ignore:",
  "    分析上は無視するという意味です。",
  "    明確に無視してよい監査差分だけに使います。",
  "    乱用すると本来確認すべき差分を見落とすため、原則非推奨です。",
  "",
  "  reassign_later:",
  "    後続工程で地区再割当する予定という意味です。",
  "    新都田のように、31工程では既知化し、後続工程で分析用地区名を変更する場合に使います。",
  "    ただし、通常は mark_known だけでも運用できます。",
  "",
  "【7. classification と action の組み合わせ方】",
  "  地区所属変更:",
  "    classification = district_reassignment",
  "    action = mark_known",
  "    意味: この町字差分は、地区所属の変化によって発生した既知差分です。",
  "    31工程では人口データ本体を変更せず、後続工程で必要なら analysis_district_name 等の分析用列を別途作ります。",
  "",
  "  表記揺れ:",
  "    classification = spelling_variant",
  "    action = alias",
  "    意味: 同じ場所・同じ町字なのに、文字だけが違うものです。",
  "    例: 西美園 -> 西美薗、東美園 -> 東美薗、富塚 -> 富塚、三ケ日 -> 三ヶ日",
  "    ただし、known_area_set_changes.csv の alias だけでは population_long の area_name は変更されません。",
  "",
  "  住居表示・町名整理:",
  "    classification = residential_addressing",
  "    action = mark_known",
  "    意味: 住居表示・町名整理によって発生した可能性が高い既知差分です。",
  "    旧町名と新町名を自動統合しません。",
  "    区域一致が確認できたものだけ、後続工程で別途統合してください。",
  "",
  "  区名接頭辞:",
  "    classification = ward_prefix_variant",
  "    action = mark_known または alias",
  "    意味: 中区法枝町 / 南区法枝町 / 法枝町 のように、区名接頭辞の有無が関係する差分です。",
  "    地区またぎ・分割計上を壊さないよう、必ず目視確認してください。",
  "",
  "  未確認:",
  "    classification = unresolved",
  "    action = manual_review",
  "    この状態の行は known_area_set_changes.csv へ転記しないでください。",
  "",
  "【8. known_area_set_changes_draft_from_<run_id>.csv の使い方】",
  "  このCSVは確認作業用の下書きです。",
  "  31工程はこのCSVを読みません。",
  "",
  "  使い方:",
  "    1) 各行を確認する。",
  "    2) 確認できた行だけ classification / action / confidence / note を埋める。",
  "    3) 確定行だけ known_area_set_changes.csv へ転記する。",
  "    4) unresolved の行は無理に known_area_set_changes.csv へ入れない。",
  "",
  "  注意:",
  "    draftにある行をすべて known_area_set_changes.csv へ転記してはいけません。",
  "    未確認のものまで known_area_set_changes.csv へ入れると、本来確認すべき差分が未分類から消えてしまいます。",
  "",
  "【9. known_area_set_changes_draft_summary_from_<run_id>.csv の使い方】",
  "  このCSVは、draftの要約表です。",
  "  どの町字差分が、どの期間に、どれだけ出ているかを確認するために使います。",
  "  原則として編集対象ではありません。",
  "",
  "  列の意味:",
  "    source_workbook       差分が出た地区ブック。",
  "    area_name             差分対象の町字名。",
  "    change_type           差分の向き。",
  "    area_level            地域階層。町字なら aza。",
  "    n_rows                元の area_set_changes_unclassified.csv に出ていた行数。人口行数ではなく、差分検出行数です。",
  "    first_source_sheet    その差分が最初に出た年月。",
  "    last_source_sheet     その差分が最後に出た年月。",
  "    classification_hint   32工程が付けた入力補助ヒント。自動確定ではありません。",
  "",
  "【10. 登録判断の原則】",
  "  known_area_set_changes.csv に入れてよいもの:",
  "    - 公的資料で確認済み",
  "    - 資料・時系列・地域事情から確認済み",
  "    - noteに判断根拠を書けるもの",
  "",
  "  known_area_set_changes.csv に入れない方がよいもの:",
  "    - 推定だけのもの",
  "    - 旧町名と新町名の対応が曖昧なもの",
  "    - 区域一致が確認できない住居表示差分",
  "    - classification が unresolved のもの",
  "",
  "  基本方針:",
  "    地区所属変更        -> classification=district_reassignment, action=mark_known",
  "    表記揺れ            -> classification=spelling_variant, action=alias",
  "    区名接頭辞          -> classification=ward_prefix_variant, action=mark_known または alias",
  "    住居表示・町名整理  -> classification=residential_addressing, action=mark_known",
  "    未確認              -> classification=unresolved, action=manual_review, knownへ転記しない",
  "",
  "【11. 次にやること】",
  "  1) metadata/<snapshot_id>/ 内のsummaryで差分の全体像を見る。",
  "  2) 同じsnapshot_idフォルダ内のdraftで1行ずつ確認する。",
  "  3) 確認済みの行だけ classification / action / confidence / note を埋める。",
  "  4) 確定行を known_area_set_changes.csv へ転記する。",
  "  5) 31工程を再実行する。",
  "  6) area_set_changes_unclassified.csv が減ったことを確認する。",
  "  7) 表記揺れとして安全なものだけ metadata/area_name_alias_rules.csv に昇格する。",
  "  8) area_name_alias_rules.csv へ昇格した行は、必要に応じて known_area_set_changes_archive.csv へ移し、判断履歴を残す。",
  "============================================================"
)

message(paste(completion_report, collapse = "\n"))
