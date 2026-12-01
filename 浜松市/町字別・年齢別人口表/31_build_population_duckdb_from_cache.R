# -*- coding: UTF-8 -*-
# 31_build_population_duckdb_from_cache.R
# v1.5-heavy-check-sql: 30工程RDSキャッシュから人口DuckDB候補を作成する。派生年齢列維持 + 名称ルール整理版。
#
# v1.5の変更点:
#   - ON/OFF切替設定を設定ブロック上部へ集約。
#   - 重い整合性検証時に population_observed_long / excel_control_totals をRメモリへ全量読み戻す処理を廃止。
#   - RUN_SINGLE_AGE_SEX_SUM_CHECK / RUN_CONTROL_TOTAL_CHECK は、STREAM運用時にはDuckDB SQLで実行する。
#   - それ以外の抽出・正規化・秘匿・町字集合監査ロジックは変更しない。
#
# 目的:
#   20_normalize_excel_structure_by_area_date.R が作成した非結合中間Excelから、
#   単歳×性別(total/male/female)×地域×年月の population_long を作成し、
#   candidate DuckDB を作成する。
#
# 重要設計:
#   - 30工程の正本データは「単歳・性別別人口」のみ。
#   - 5歳階級、年齢3区分、総人口は population_long へ混ぜない。
#   - ただし、Excel上の5歳階級・年齢3区分・総人口は検証専用の統制合計
#     excel_control_totals として別保存する。
#   - x / X / ｘ / Ｘ は人口秘匿値として扱う。0や通常NAにはしない。
#   - *番号 は秘匿された側、@番号 は合算を受けた側として扱う。
#   - *番号 / @番号 は表記揺れではなく、秘匿措置に関する重要情報として保存する。
#   - 秘匿人口の復元は30工程では行わない。後続工程で別表から総人口だけ補助的に取り込む。
#
# Excel構造の前提:
#   各45行ブロック内で、年齢帯は3つの横ブロックに分かれる。
#     0-34歳   : total_col=2, male_col=3,  female_col=4
#     35-69歳  : total_col=6, male_col=7,  female_col=8
#     70歳以上 : total_col=10, male_col=11, female_col=12
#   value_col は total_col + sex_offset で決める。
#     total=+0, male=+1, female=+2
#
# 入力:
#   data/normalized/20_excel_structure/<run_id>/
#
# 出力:
#   data/processed/31_build_population_duckdb/<run_id>/
#     candidate/hamamatsu_population_candidate.duckdb
#     exports/population_long.csv             ※EXPORT_LARGE_CSV=TRUEの場合のみ
#     exports/population_observed_long.csv    ※EXPORT_LARGE_CSV=TRUEの場合のみ
#     exports/excel_control_totals.csv         ※EXPORT_LARGE_CSV=TRUEの場合のみ
#     audit/*.csv

# =========================
# 設定
# =========================

DOWNLOAD_SCRIPT_NAME <- "00_download_町字別・年齢別人口表_浜松市.py"
CACHE_RUN_DIR <- NULL

# ===============================================================
# 最上位ON/OFF設定（通常はここだけ切り替える）
# ===============================================================
# 重要:
#   ここは31工程の実行負荷・監査範囲・出力量を決めるためのスイッチ群である。
#   下の詳細設定・関数本体・抽出ロジックは、原則として触らない。
#
# 初期調査:
#   RUN_SINGLE_AGE_SEX_SUM_CHECK <- FALSE
#   RUN_CONTROL_TOTAL_CHECK      <- FALSE
#   EXTRACT_EXCEL_CONTROL_TOTALS <- FALSE
#
# 本番検証:
#   RUN_SINGLE_AGE_SEX_SUM_CHECK <- TRUE
#   RUN_CONTROL_TOTAL_CHECK      <- TRUE
#   EXTRACT_EXCEL_CONTROL_TOTALS <- TRUE
#
# 注意:
#   RUN_CONTROL_TOTAL_CHECK を TRUE にする場合は、
#   Excel統制合計を抽出するため EXTRACT_EXCEL_CONTROL_TOTALS も TRUE にすること。
#   v1.5では、STREAM運用時の重い検証はDuckDB SQLで行い、巨大テーブルをRへ全量読み戻さない。

# 重い整合性検証
RUN_SINGLE_AGE_SEX_SUM_CHECK <- TRUE #FALSE
RUN_CONTROL_TOTAL_CHECK <- TRUE #FALSE
EXTRACT_EXCEL_CONTROL_TOTALS <- TRUE #FALSE

# 監査実行
RUN_SUPPRESSION_AUDIT <- TRUE
RUN_AREA_AUDIT <- TRUE
RUN_INVALID_POPULATION_VALUE_CHECK <- TRUE #FALSE
RUN_DUPLICATE_POPULATION_KEY_CHECK <- TRUE #FALSE

# 大容量CSV出力
EXPORT_LARGE_CSV <- FALSE

# 検証結果の返却方針
# TRUE: DuckDB側でNGだけ返す。高速・軽量。
# FALSE: OK/SKIPPED/NGを全件返す。重いが全件監査CSVを作れる。
RETURN_ONLY_VALIDATION_MISMATCHES <- TRUE

# メモリ・DuckDBストリーミング
STREAM_POPULATION_TABLES_TO_DUCKDB <- TRUE
KEEP_POPULATION_TABLES_IN_MEMORY <- FALSE
WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB <- FALSE

# partial監査・進捗
WRITE_PARTIAL_AUDIT <- TRUE
PARTIAL_AUDIT_FLUSH_EVERY_WORKBOOKS <- 1L

# デバッグ・性能確認
DEBUG_MAX_WORKBOOKS <- NULL
DEBUG_MAX_SHEETS_PER_WORKBOOK <- NULL
DEBUG_TARGET_WORKBOOK_AREAS <- character(0)
PROGRESS_EVERY_WORKBOOKS <- 1L
PROGRESS_LOG_ENABLED <- TRUE
PROGRESS_HEARTBEAT_ENABLED <- TRUE
PROGRESS_HEARTBEAT_SECONDS <- 60L
VERBOSE_SHEET_PROGRESS <- FALSE
SUPPRESSION_MESSAGE_MAX <- 50L

# STOP設定: 致命系
STOP_IF_INPUT_RUN_NOT_FOUND <- TRUE
STOP_IF_MANIFEST_MISSING <- TRUE
STOP_IF_PARSE_ERRORS <- FALSE
STOP_IF_DUPLICATE_POPULATION_KEYS <- FALSE
STOP_IF_INVALID_POPULATION_VALUES <- FALSE
STOP_IF_NO_OUTPUT_ROWS <- FALSE
STOP_IF_UNKNOWN_AREA_LEVEL <- FALSE
STOP_IF_BLOCK_HEADER_MISMATCH <- FALSE

# 30工程は初期調査・監査収集段階のため、抽出後の不一致では原則停止しない。
# 不一致・未知地域名・秘匿リンク不備などは audit/*.csv に記録し、後続で既知情報へ昇格する。

# STOP設定: 整合性検証
STOP_IF_SINGLE_AGE_SEX_SUM_MISMATCH <- FALSE
STOP_IF_CONTROL_TOTAL_MISMATCH <- FALSE

# STOP設定: 秘匿処理
# 初期調査では link broken は FALSE 推奨。実データのパターン確認後 TRUE に上げる。
STOP_IF_SUPPRESSION_LINK_BROKEN <- FALSE
STOP_IF_SUPPRESSED_MARKED_AREA_HAS_NON_X_VALUES <- FALSE
STOP_IF_RECEIVER_MARKED_AREA_HAS_SUPPRESSED_X <- FALSE
STOP_IF_UNKNOWN_SUPPRESSION_MARKER <- FALSE

# STOP設定: 町字集合・順序監査
# 初期はFALSE推奨。CSVを見て、既知変更として整理してから厳格化する。
STOP_IF_AREA_SET_CHANGED <- FALSE
STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES <- FALSE
STOP_IF_AREA_ORDER_CHANGED <- FALSE
STOP_IF_EMPTY_BLOCK_BETWEEN_PARSED_BLOCKS <- FALSE

# 既知の行政側誤記・注記矛盾の暫定除外。
#
# 重要:
#   ここに登録するのは「31工程で補正せず、監査警告だけから除外する」行政疑義である。
#   補正するものは KNOWN_POPULATION_CELL_CORRECTIONS または KNOWN_SUPPRESSION_ROLE_REVERSALS に分けて管理する。
#
# 現在の扱い:
#   - 39_江東地区.xlsx / 2021-04 / group 3 は、列7フォールバック追加により *3側の中島町を検出できるようになったため除外した。
#   - 47_春野地区.xlsx / 2022-10 / group 5 は、単なる監査除外ではなく KNOWN_SUPPRESSION_ROLE_REVERSALS で秘匿ロールを暫定反転する。
#   - 42_萩丘地区.xlsx / 2014-04 / 泉町*2 / 104歳以上女性の「0」は、KNOWN_POPULATION_CELL_CORRECTIONS で x へ補正する。
IGNORE_KNOWN_ADMIN_SUPPRESSION_ERRORS <- TRUE
KNOWN_ADMIN_SUPPRESSION_ISSUES <- data.frame(
  source_workbook = character(0),
  source_sheet = character(0),
  suppression_group_id = character(0),
  issue_type = character(0),
  note = character(0),
  stringsAsFactors = FALSE
)

# 既知の秘匿ロール反転。
# 重要:
#   原本の * / @ 表記は suppression_marker として保持し、消さない。
#   ここでは suppression_role だけを「31工程で有効に使う解釈」として暫定反転する。
#   浜松市の修正後、または解釈が誤りだった場合は APPLY_KNOWN_SUPPRESSION_ROLE_REVERSALS を FALSE にするか、該当行を削除する。
APPLY_KNOWN_SUPPRESSION_ROLE_REVERSALS <- TRUE
KNOWN_SUPPRESSION_ROLE_REVERSALS <- data.frame(
  source_workbook = "47_春野地区.xlsx",
  source_sheet = "2022-10",
  suppression_group_id = "5",
  reversal_type = "suspected_admin_marker_value_reversal",
  note = "*5側に数値、@5側にxが入っており、通常の*＝秘匿側/@＝合算先の値関係と逆に見える。行政修正・再確認に備え、ON/OFF可能な暫定処理として秘匿ロールのみ反転する。",
  stringsAsFactors = FALSE
)

# 既知の単一人口セル補正。
# 重要:
#   ここに登録するのは、原本目視確認により行政誤記と判断した単一セルだけである。
#   補正は population_long へ投入する直前に行い、適用実績は audit/known_population_cell_corrections_applied.csv に出す。
KNOWN_POPULATION_CELL_CORRECTIONS <- data.frame(
  source_workbook = "42_萩丘地区.xlsx",
  source_sheet = "2014-04",
  area_name = "泉町",
  suppression_marker = "*",
  suppression_group_id = "2",
  sex = "female",
  age = "104",
  age_label = "104歳以上",
  original_value = "0",
  corrected_value = "x",
  correction_type = "known_admin_misprint_zero_should_be_x",
  note = "原本目視確認により、泉町*2の104歳以上女性の0は行政誤記と判断し、31工程ではxとして扱う。",
  stringsAsFactors = FALSE
)

# 監査実行・大容量CSV・メモリ・途中監査のON/OFFは、設定ブロック上部の
# 「最上位ON/OFF設定（通常はここだけ切り替える）」に集約した。

# 抽出対象
BLOCK_HEIGHT <- 45L
HEADER_COL <- 11L
HEADER_SEARCH_COLS <- c(11L, 12L, 7L)
EXTRACT_MAX_COL <- max(12L, HEADER_SEARCH_COLS)
# EXTRACT_EXCEL_CONTROL_TOTALS は、設定ブロック上部の最上位ON/OFF設定で切り替える。

# 地域名エイリアスルール
# まずは監査CSVに不一致・表記揺れを出す。確定した既知揺れだけCSVに追加して変換する。
AREA_ALIAS_RULES_REL_PATH <- file.path("metadata", "area_name_alias_rules.csv")
USE_BUILTIN_AREA_ALIAS_RULES <- FALSE

# 町字集合差分（area_set_changes）管理表。
# 31工程は area_set_changes.csv を「エラー」として一括処理せず、
# 既知変遷・表記揺れ・区接頭辞・住居表示・未分類へ分ける。
# 外部CSVがあれば読み込み、なければ31工程のauditにレビュー用テンプレートを出す。
AREA_SET_CHANGE_RULES_REL_PATH <- file.path("metadata", "known_area_set_changes.csv")
AREA_SET_CHANGE_RULES_PATH <- NULL  # PROJECT_ROOT確定後に絶対パスへ展開する。
INIT_AREA_SET_CHANGE_RULE_TEMPLATE_IF_MISSING <- TRUE

# デバッグ・性能確認用のON/OFFは、設定ブロック上部の
# 「最上位ON/OFF設定（通常はここだけ切り替える）」に集約した。

# 高速化設定:
# DuckDBへの追記は「ブック単位」で行う。
# シート単位では追記回数が多すぎ、10シート/10ブック単位では巨大バッファ化して途中で極端に遅くなるため、
# 1ブック処理完了ごとにflushする。
POPULATION_DB_FLUSH_EVERY_WORKBOOKS <- 1L

# gc()は原則ブック単位で走らせる。
# 1ブックごとにRDSキャッシュ・人口バッファを解放し、メモリ使用量を平準化する。
GC_EVERY_WORKBOOKS <- 1L

# checkpointに行数を出すための COUNT(*) は巨大テーブルでは重い。
# FALSEの場合はR側で加算した概算ではなく正確な投入済み行数カウンタを使う。
CHECKPOINT_USE_DB_COUNT_QUERY <- FALSE

# =========================
# パッケージ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}

ensure_package("DBI")
ensure_package("duckdb")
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
PROCESSED_ROOT <- file.path(DATA_ROOT, "processed")
STEP_ROOT <- file.path(PROCESSED_ROOT, "31_build_population_duckdb")
AREA_ALIAS_RULES_PATH <- file.path(PROJECT_ROOT, AREA_ALIAS_RULES_REL_PATH)
AREA_SET_CHANGE_RULES_PATH <- file.path(PROJECT_ROOT, AREA_SET_CHANGE_RULES_REL_PATH)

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

  # 各要素に列不足があっても落とさず、指定colsへ揃えて結合する。
  # 監査収集段階では、途中の不一致を処理停止ではなくCSVへ出すことを優先する。
  x <- lapply(x, function(df) {
    missing <- setdiff(cols, names(df))
    for (m in missing) df[[m]] <- rep(NA_character_, nrow(df))
    df[, cols, drop = FALSE]
  })
  out <- do.call(rbind, x)
  rownames(out) <- NULL
  out
}

safe_rbind_union <- function(x) {
  x <- x[!vapply(x, is.null, logical(1))]
  if (length(x) == 0) return(data.frame(stringsAsFactors = FALSE))

  all_cols <- unique(unlist(lapply(x, names), use.names = FALSE))
  if (length(all_cols) == 0) return(data.frame(stringsAsFactors = FALSE))

  x <- lapply(x, function(df) {
    missing <- setdiff(all_cols, names(df))
    for (m in missing) df[[m]] <- rep(NA_character_, nrow(df))
    df[, all_cols, drop = FALSE]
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

append_csv_utf8 <- function(df, path) {
  # partial監査用。初回はBOM付きCSVとして作成し、2回目以降はヘッダーなしで追記する。
  if (is.null(df) || nrow(df) == 0) return(invisible(path))
  mkdir_p(dirname(path))
  path <- norm_path(path)
  if (!file.exists(path)) {
    write_csv_utf8(df, path)
  } else {
    utils::write.table(
      df,
      file = path,
      append = TRUE,
      sep = ",",
      row.names = FALSE,
      col.names = FALSE,
      na = "",
      qmethod = "double",
      fileEncoding = "UTF-8"
    )
  }
  invisible(path)
}

db_table_exists <- function(con, table_name) {
  table_name %in% DBI::dbListTables(con)
}

db_append_table <- function(con, table_name, df) {
  if (is.null(df) || nrow(df) == 0) return(invisible(FALSE))
  if (db_table_exists(con, table_name)) {
    DBI::dbWriteTable(con, table_name, df, append = TRUE)
  } else {
    DBI::dbWriteTable(con, table_name, df, overwrite = TRUE)
  }
  invisible(TRUE)
}

db_append_table_fast <- function(con, table_name, df) {
  # 高速追記用。事前に db_ensure_table() でテーブルを作成しておく前提。
  # dbListTables() を毎回呼ばないため、シート数が多い場合にかなり速くなる。
  if (is.null(df) || nrow(df) == 0) return(invisible(FALSE))
  DBI::dbWriteTable(con, table_name, df, append = TRUE)
  invisible(TRUE)
}

db_ensure_table <- function(con, table_name, template_df) {
  if (!db_table_exists(con, table_name)) {
    DBI::dbWriteTable(con, table_name, template_df[0, , drop = FALSE], overwrite = TRUE)
  }
  invisible(TRUE)
}

db_table_nrows <- function(con, table_name) {
  if (!db_table_exists(con, table_name)) return(0L)
  as.integer(DBI::dbGetQuery(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', table_name))$n[1])
}

db_read_invalid_population <- function(con, table_name, template_df) {
  cols <- c("table_name", names(template_df), "issue")
  if (!db_table_exists(con, table_name)) return(empty_df(cols))
  sql <- sprintf("
    SELECT '%s' AS table_name, *,
      CASE
        WHEN population_status = 'missing' THEN 'population_missing'
        WHEN population_status = 'non_numeric' THEN 'population_non_numeric'
        WHEN TRY_CAST(population AS DOUBLE) IS NULL THEN 'population_is_na'
        WHEN TRY_CAST(population AS DOUBLE) < 0 THEN 'population_negative'
        WHEN ABS(TRY_CAST(population AS DOUBLE) - ROUND(TRY_CAST(population AS DOUBLE))) > 1e-8 THEN 'population_not_integer'
        ELSE 'population_unknown'
      END AS issue
    FROM \"%s\"
    WHERE population_status IN ('missing', 'non_numeric')
       OR (population_status <> 'suppressed_x' AND (
            TRY_CAST(population AS DOUBLE) IS NULL
         OR TRY_CAST(population AS DOUBLE) < 0
         OR ABS(TRY_CAST(population AS DOUBLE) - ROUND(TRY_CAST(population AS DOUBLE))) > 1e-8
       ))
  ", table_name, table_name)
  out <- DBI::dbGetQuery(con, sql)
  if (nrow(out) == 0) return(empty_df(cols))
  out[, cols, drop = FALSE]
}

db_read_duplicate_population_keys <- function(con) {
  cols <- c("yyyy_mm", "source_era_dir", "source_admin_area_name", "area_name", "area_level", "district_name", "sex", "age", "n")
  if (!db_table_exists(con, "population_long")) return(empty_df(cols))
  sql <- "
    SELECT yyyy_mm, source_era_dir, source_admin_area_name, area_name, area_level, district_name, sex, age,
           CAST(COUNT(*) AS VARCHAR) AS n
    FROM \"population_long\"
    GROUP BY yyyy_mm, source_era_dir, source_admin_area_name, area_name, area_level, district_name, sex, age
    HAVING COUNT(*) > 1
  "
  out <- DBI::dbGetQuery(con, sql)
  if (nrow(out) == 0) return(empty_df(cols))
  out[, cols, drop = FALSE]
}

db_read_population_subset <- function(con, table_name, where_sql, template_df) {
  if (!db_table_exists(con, table_name)) return(template_df[0, , drop = FALSE])
  out <- DBI::dbGetQuery(con, sprintf('SELECT * FROM "%s" WHERE %s', table_name, where_sql))
  if (nrow(out) == 0) return(template_df[0, , drop = FALSE])
  out[, names(template_df), drop = FALSE]
}

write_checkpoint <- function(path, ...) {
  write_json_pretty(list(...), path)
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

norm_text <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- gsub("[[:space:]\u00A0\u3000]+", "", x, perl = TRUE)
  x <- chartr("０１２３４５６７８９", "0123456789", x)
  x <- chartr("＠＊", "@*", x)
  x <- gsub("[−—–‐]", "-", x, perl = TRUE)
  x <- gsub("〜", "~", x, fixed = TRUE)
  x
}

normalize_small_ke_variants <- function(x) {
  # 町字名レベルの「ケ/ヶ」表記揺れを吸収する。
  # すべての「ケ」を無条件に「ヶ」へ変えると、一般語や別系統の地名を壊す可能性があるため、
  # 浜松市町字別・年齢別人口表で実際に監査対象になった地名要素だけを明示的に変換する。
  x <- as.character(x)
  replacements <- c(
    "三ケ日" = "三ヶ日",
    "神ケ谷" = "神ヶ谷",
    "西ケ崎" = "西ヶ崎",
    "篠ケ瀬" = "篠ヶ瀬",
    "渡ケ島" = "渡ヶ島"
  )
  for (from in names(replacements)) {
    x <- gsub(from, replacements[[from]], x, fixed = TRUE)
  }
  x
}

normalize_old_kanji_variants <- function(x) {
  # 旧字体「塚」は町字名全体で新字体「塚」へ寄せる。
  # 富塚だけでなく、丸塚・海老塚なども同じ規則で吸収する。
  gsub("塚", "塚", as.character(x), fixed = TRUE)
}

normalize_area_header_text <- function(x) {
  # ブロック先頭の地域名セルを比較・正規化しやすい形へ寄せる。
  # 重要: 括弧内の地区名を消すと「(三ケ日地区)」のような本体名まで失うため、
  #       ここでは括弧文字そのものを除去し、中身は残す。
  x <- norm_text(x)
  x <- gsub("[][()（）［］【】「」『』]", "", x, perl = TRUE)
  x <- gsub("[[:space:]\u00A0\u3000]+", "", x, perl = TRUE)
  x <- normalize_old_kanji_variants(x)
  x <- normalize_small_ke_variants(x)

  # 旧市町村系ファイルでは、ブロックヘッダーに「○○総合事務所○○地区」と入ることがある。
  # これは地区名そのものではなく、当時の表記・管理単位名が前置されているだけなので、後半の地区名へ寄せる。
  # 既知例:
  #   舞阪総合事務所舞阪地区     -> 舞阪地区
  #   雄踏総合事務所雄踏地区     -> 雄踏地区
  #   天竜総合事務所天竜地区     -> 天竜地区
  #   春野総合事務所春野地区     -> 春野地区
  #   佐久間総合事務所佐久間地区 -> 佐久間地区
  #   水窪総合事務所水窪地区     -> 水窪地区
  #   龍山総合事務所龍山地区     -> 龍山地区
  #   三ヶ日総合事務所三ヶ日地区 -> 三ヶ日地区
  #   引佐総合事務所引佐地区     -> 引佐地区
  #   細江総合事務所細江地区     -> 細江地区
  x <- sub("^.+?総合事務所(.+地区)$", "\\1", x, perl = TRUE)
  x
}

strip_outer_brackets <- function(x) {
  # 旧互換用。以前は先頭・末尾の括弧だけを落としていたが、
  # 現在は途中の括弧も含めて normalize_area_header_text() 側で処理する。
  normalize_area_header_text(x)
}

canonicalize_area_name_builtin <- function(x) {
  x <- normalize_area_header_text(x)
  ifelse(x %in% c("東地区"), "アクト地区",
  ifelse(x %in% c("吉野地区"), "花川地区", x))
}

make_area_compare_key <- function(x) {
  # 比較キーでは、同義判定用に「ヶ」を「ケ」へ寄せる。
  # 表示・保存用の area_name は canonicalize_area_name() で小さい「ヶ」側へ正規化する。
  x <- canonicalize_area_name_builtin(x)
  x <- normalize_old_kanji_variants(x)
  x <- normalize_small_ke_variants(x)
  x <- chartr("ヶ", "ケ", x)
  x <- gsub("[][()（）［］【】「」『』]", "", x, perl = TRUE)
  x <- gsub("[[:space:]\u00A0\u3000]+", "", x, perl = TRUE)
  x <- sub("地区$", "", x)
  x
}

same_area_for_header <- function(a, b) {
  identical(make_area_compare_key(a), make_area_compare_key(b))
}

strip_area_header_date_note_col7 <- function(x) {
  # 列7を地域名候補として読む場合だけ、日付注記を除去する。
  # 対象は「令和/平成 + 数値年 + 数値月 + 数値日 + 現在」のみ。
  # ユーザー確認済み方針により、「令和元年」「平成元年」は対象外にする。
  x <- as.character(x)
  gsub("(令和|平成)[0-9０-９]+年[0-9０-９]+月[0-9０-９]+日[[:space:]\u00A0\u3000]*現在", "", x, perl = TRUE)
}

is_valid_area_header_candidate <- function(parsed) {
  # 11列目・12列目に人口値が入っている例外シートでは、数値やxを地域名として誤採用してはいけない。
  # 列7まで探索を進めるため、地域名として明らかに不正な候補はここで棄却する。
  clean <- parsed$area_name_clean[1]
  if (is.na(clean) || clean == "") return(FALSE)
  if (grepl("^[0-9]+$", clean, perl = TRUE)) return(FALSE)
  if (tolower(clean) %in% c("x", "ｘ")) return(FALSE)
  if (!grepl("[一-龯ぁ-んァ-ヶ]", clean, perl = TRUE)) return(FALSE)
  TRUE
}

filter_known_admin_suppression_issues <- function(df) {
  if (!isTRUE(IGNORE_KNOWN_ADMIN_SUPPRESSION_ERRORS)) return(df)
  if (is.null(df) || nrow(df) == 0 || nrow(KNOWN_ADMIN_SUPPRESSION_ISSUES) == 0) return(df)
  required <- c("source_workbook", "source_sheet", "suppression_group_id")
  if (!all(required %in% names(df))) return(df)
  keep <- rep(TRUE, nrow(df))
  for (i in seq_len(nrow(KNOWN_ADMIN_SUPPRESSION_ISSUES))) {
    hit <- !is.na(df$source_workbook) & !is.na(df$source_sheet) & !is.na(df$suppression_group_id) &
      df$source_workbook == KNOWN_ADMIN_SUPPRESSION_ISSUES$source_workbook[i] &
      df$source_sheet == KNOWN_ADMIN_SUPPRESSION_ISSUES$source_sheet[i] &
      df$suppression_group_id == KNOWN_ADMIN_SUPPRESSION_ISSUES$suppression_group_id[i]
    keep[hit] <- FALSE
  }
  df[keep, , drop = FALSE]
}

known_suppression_role_reversals_applied_cols <- c(
  "dataset_run_id", "yyyy_mm", "source_workbook", "source_sheet", "source_workbook_area",
  "block_index", "block_start_row", "area_name", "area_name_raw", "suppression_marker", "suppression_group_id",
  "suppression_role_original", "suppression_role_effective", "reversal_type", "note"
)
known_suppression_role_reversal_rows <- list()
known_suppression_role_reversal_n <- 0L

record_known_suppression_role_reversal <- function(row) {
  known_suppression_role_reversal_n <<- known_suppression_role_reversal_n + 1L
  known_suppression_role_reversal_rows[[known_suppression_role_reversal_n]] <<- row
  invisible(TRUE)
}

apply_known_suppression_role_reversals <- function(blocks_all) {
  if (!isTRUE(APPLY_KNOWN_SUPPRESSION_ROLE_REVERSALS)) return(blocks_all)
  if (is.null(blocks_all) || nrow(blocks_all) == 0 || nrow(KNOWN_SUPPRESSION_ROLE_REVERSALS) == 0) return(blocks_all)

  blocks_all$suppression_role_original <- blocks_all$suppression_role
  blocks_all$suppression_role_reversal_applied <- "FALSE"
  blocks_all$suppression_role_reversal_note <- NA_character_

  required <- c("source_workbook", "source_sheet", "suppression_group_id", "suppression_role")
  if (!all(required %in% names(blocks_all))) return(blocks_all)

  for (i in seq_len(nrow(KNOWN_SUPPRESSION_ROLE_REVERSALS))) {
    rule <- KNOWN_SUPPRESSION_ROLE_REVERSALS[i, , drop = FALSE]
    hit <- !is.na(blocks_all$source_workbook) & !is.na(blocks_all$source_sheet) & !is.na(blocks_all$suppression_group_id) &
      blocks_all$source_workbook == rule$source_workbook[1] &
      blocks_all$source_sheet == rule$source_sheet[1] &
      blocks_all$suppression_group_id == rule$suppression_group_id[1] &
      blocks_all$suppression_role %in% c("suppressed_source", "aggregation_receiver")
    if (!any(hit, na.rm = TRUE)) next

    idx <- which(hit)
    original <- blocks_all$suppression_role[idx]
    effective <- ifelse(original == "suppressed_source", "aggregation_receiver", "suppressed_source")
    blocks_all$suppression_role[idx] <- effective
    blocks_all$suppression_role_reversal_applied[idx] <- "TRUE"
    blocks_all$suppression_role_reversal_note[idx] <- rule$note[1]

    for (j in seq_along(idx)) {
      rr <- idx[j]
      record_known_suppression_role_reversal(data.frame(
        dataset_run_id = blocks_all$dataset_run_id[rr],
        yyyy_mm = blocks_all$yyyy_mm[rr],
        source_workbook = blocks_all$source_workbook[rr],
        source_sheet = blocks_all$source_sheet[rr],
        source_workbook_area = blocks_all$source_workbook_area[rr],
        block_index = blocks_all$block_index[rr],
        block_start_row = blocks_all$block_start_row[rr],
        area_name = blocks_all$area_name[rr],
        area_name_raw = blocks_all$area_name_raw[rr],
        suppression_marker = blocks_all$suppression_marker[rr],
        suppression_group_id = blocks_all$suppression_group_id[rr],
        suppression_role_original = original[j],
        suppression_role_effective = effective[j],
        reversal_type = rule$reversal_type[1],
        note = rule$note[1],
        stringsAsFactors = FALSE
      ))
    }
  }
  blocks_all
}

# =========================
# 地域名エイリアス
# =========================

load_area_alias_rules <- function(path) {
  # 20工程の AREA_NAME_RULES と、31工程で見つかった総合事務所付きブロックヘッダーを引き継ぐ。
  # USE_BUILTIN_AREA_ALIAS_RULES に関係なく、これらは31工程の既知名称ルールとして常時適用する。
  builtin <- data.frame(
    raw_area_name = c(
      "東地区",
      "三ケ日地区", 
      "三ケ日総合事務所三ケ日地区", "三ヶ日総合事務所三ヶ日地区", "三ケ日総合事務所三ヶ日地区", "三ヶ日総合事務所三ケ日地区",
      "引佐総合事務所引佐地区", "細江総合事務所細江地区",
      "舞阪総合事務所舞阪地区", "雄踏総合事務所雄踏地区", "天竜総合事務所天竜地区", "春野総合事務所春野地区",
      "佐久間総合事務所佐久間地区", "水窪総合事務所水窪地区", "龍山総合事務所龍山地区",
      "富塚", "富塚地区", "丸塚", "海老塚", "吉野地区"
    ),
    canonical_area_name = c(
      "アクト地区",
      "三ヶ日地区",
      "三ヶ日地区", "三ヶ日地区", "三ヶ日地区", "三ヶ日地区",
      "引佐地区", "細江地区",
      "舞阪地区", "雄踏地区", "天竜地区", "春野地区",
      "佐久間地区", "水窪地区", "龍山地区",
      "富塚", "富塚地区", "丸塚", "海老塚", "花川地区"
    ),
    note = c(
      "20工程: 東地区はアクト地区へ名称変更",
      rep("20工程: 「三ケ日地区」/「三ヶ日地区」表記を三ヶ日地区へ統一", 1),
      rep("31工程: 総合事務所付き三ケ日ヘッダーを三ヶ日地区へ統一", 4),
      "31工程: 総合事務所付き引佐ヘッダーを引佐地区へ統一",
      "31工程: 総合事務所付き細江ヘッダーを細江地区へ統一",
      "31工程: 総合事務所付き舞阪ヘッダーを舞阪地区へ統一",
      "31工程: 総合事務所付き雄踏ヘッダーを雄踏地区へ統一",
      "31工程: 総合事務所付き天竜ヘッダーを天竜地区へ統一",
      "31工程: 総合事務所付き春野ヘッダーを春野地区へ統一",
      "31工程: 総合事務所付き佐久間ヘッダーを佐久間地区へ統一",
      "31工程: 総合事務所付き水窪ヘッダーを水窪地区へ統一",
      "31工程: 総合事務所付き龍山ヘッダーを龍山地区へ統一",
      rep("20/31工程: 旧字体の塚を塚へ統一", 4),
      rep("20工程: 吉野地区は花川地区の改称前名称", 1)
    ),
    stringsAsFactors = FALSE
  )
  external <- if (file.exists(path)) read_csv_safe(path) else data.frame()
  if (nrow(external) > 0) {
    required <- c("raw_area_name", "canonical_area_name")
    miss <- setdiff(required, names(external))
    if (length(miss) > 0) stop("area_name_alias_rules.csv の列が不足しています: ", paste(miss, collapse = ", "), call. = FALSE)
    if (!"note" %in% names(external)) external$note <- NA_character_
    external <- external[, c("raw_area_name", "canonical_area_name", "note"), drop = FALSE]
  }
  out <- rbind(builtin, external)
  if (nrow(out) == 0) return(out)
  out$raw_area_name <- canonicalize_area_name_builtin(out$raw_area_name)
  out$canonical_area_name <- canonicalize_area_name_builtin(out$canonical_area_name)
  out <- out[out$raw_area_name != "" & out$canonical_area_name != "", , drop = FALSE]
  out[!duplicated(out$raw_area_name), , drop = FALSE]
}

AREA_ALIAS_RULES <- load_area_alias_rules(AREA_ALIAS_RULES_PATH)

canonicalize_area_name <- function(x) {
  x <- canonicalize_area_name_builtin(x)
  if (nrow(AREA_ALIAS_RULES) == 0) return(x)
  hit <- match(x, AREA_ALIAS_RULES$raw_area_name)
  out <- x
  ok <- !is.na(hit)
  out[ok] <- AREA_ALIAS_RULES$canonical_area_name[hit[ok]]
  out
}

# =========================
# 町字集合差分（area_set_changes）分類ルール
# =========================

area_set_change_rule_cols <- c(
  "source_workbook", "source_sheet", "reference_sheet", "change_type", "area_name", "area_level",
  "classification", "canonical_area_name", "action", "valid_from", "valid_to", "confidence", "note"
)

empty_area_set_change_rules <- function() {
  empty_df(area_set_change_rule_cols)
}

builtin_area_set_change_rules <- function() {
  # 31工程本体には、町字集合差分の確認済みルールを組み込まない。
  # 確認済みルールは metadata/known_area_set_changes.csv で管理する。
  empty_area_set_change_rules()
}

normalize_rule_df <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(empty_area_set_change_rules())
  for (cc in area_set_change_rule_cols) {
    if (!cc %in% names(df)) df[[cc]] <- NA_character_
  }
  out <- df[, area_set_change_rule_cols, drop = FALSE]
  for (cc in names(out)) out[[cc]] <- as.character(out[[cc]])
  out[is.na(out)] <- ""
  out$area_name <- canonicalize_area_name(out$area_name)
  out$canonical_area_name <- ifelse(out$canonical_area_name == "", "", canonicalize_area_name(out$canonical_area_name))
  out
}

load_area_set_change_rules <- function(path) {
  builtin <- normalize_rule_df(builtin_area_set_change_rules())
  external <- if (!is.na(path) && file.exists(path)) read_csv_safe(path) else data.frame()
  external <- normalize_rule_df(external)
  out <- rbind(builtin, external)
  if (nrow(out) == 0) return(out)
  # 完全重複は除去する。外部CSVの個別ルールはbuiltinより後ろに残る。
  out <- out[!duplicated(out[, area_set_change_rule_cols, drop = FALSE]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

AREA_SET_CHANGE_RULES <- load_area_set_change_rules(AREA_SET_CHANGE_RULES_PATH)

rule_field_matches <- function(rule_value, target_value) {
  rv <- as.character(rule_value)
  tv <- as.character(target_value)
  is.na(rv) | rv == "" | rv == "*" | rv == tv
}

classify_area_set_changes <- function(area_set_changes, rules) {
  out_cols <- c(names(area_set_changes), "classification", "canonical_area_name", "action", "valid_from", "valid_to", "confidence", "rule_note", "is_classified")
  if (nrow(area_set_changes) == 0) return(empty_df(out_cols))

  x <- area_set_changes
  for (cc in c("classification", "canonical_area_name", "action", "valid_from", "valid_to", "confidence", "rule_note", "is_classified")) x[[cc]] <- ""
  x$is_classified <- "FALSE"

  rules <- normalize_rule_df(rules)
  if (nrow(rules) == 0) return(x[, out_cols, drop = FALSE])

  for (i in seq_len(nrow(x))) {
    hit <- rep(TRUE, nrow(rules))
    for (cc in c("source_workbook", "source_sheet", "reference_sheet", "change_type", "area_name", "area_level")) {
      hit <- hit & rule_field_matches(rules[[cc]], x[[cc]][i])
    }
    if (any(hit, na.rm = TRUE)) {
      # 複数一致した場合は、外部CSVなどで後ろに書いたより具体的なルールを優先する。
      idx <- tail(which(hit), 1)
      x$classification[i] <- rules$classification[idx]
      x$canonical_area_name[i] <- rules$canonical_area_name[idx]
      x$action[i] <- rules$action[idx]
      x$valid_from[i] <- rules$valid_from[idx]
      x$valid_to[i] <- rules$valid_to[idx]
      x$confidence[i] <- rules$confidence[idx]
      x$rule_note[i] <- rules$note[idx]
      x$is_classified[i] <- "TRUE"
    }
  }
  x[, out_cols, drop = FALSE]
}

make_area_set_change_review_template <- function(area_set_changes_unclassified) {
  if (nrow(area_set_changes_unclassified) == 0) return(empty_area_set_change_rules())
  key_cols <- c("source_workbook", "change_type", "area_name", "area_level")
  x <- unique(area_set_changes_unclassified[, key_cols, drop = FALSE])
  x$source_sheet <- ""
  x$reference_sheet <- ""
  x$classification <- "unresolved"
  x$canonical_area_name <- ""
  x$action <- "manual_review"
  x$valid_from <- ""
  x$valid_to <- ""
  x$confidence <- "unresolved"
  x$note <- "目視確認後、classification/action/canonical_area_name/valid_from/valid_to/noteを記入して metadata/known_area_set_changes.csv へ転記"
  x[, area_set_change_rule_cols, drop = FALSE]
}

# =========================
# 秘匿・人口値パース
# =========================

parse_area_identity <- function(raw) {
  raw_chr <- as.character(raw)
  clean <- normalize_area_header_text(raw_chr)
  marker <- NA_character_
  group_id <- NA_character_
  role <- "none"
  marker_removed <- clean

  if (!is.na(clean) && clean != "") {
    m <- regexec("([*@])([0-9]+)$", clean, perl = TRUE)
    hit <- regmatches(clean, m)[[1]]
    if (length(hit) == 3) {
      marker <- hit[2]
      group_id <- hit[3]
      marker_removed <- sub("([*@])([0-9]+)$", "", clean, perl = TRUE)
      role <- if (identical(marker, "*")) "suppressed_source" else "aggregation_receiver"
    }
  }

  canonical <- canonicalize_area_name(marker_removed)
  data.frame(
    area_name_raw = raw_chr,
    area_name_clean = clean,
    area_name_marker_removed = marker_removed,
    area_name = canonical,
    area_compare_key = make_area_compare_key(marker_removed),
    suppression_marker = marker,
    suppression_group_id = group_id,
    suppression_role = role,
    is_suppression_marked = as.character(!is.na(marker)),
    stringsAsFactors = FALSE
  )
}

parse_population_cells <- function(x) {
  # 人口セルをまとめてパースする高速版。
  # 旧 parse_population_cell() と同じ判定規則を、ベクトル単位で適用する。
  raw <- as.character(x)
  clean <- trimws(raw)
  clean <- gsub(",", "", clean, fixed = TRUE)
  clean <- gsub("[[:space:]\u00A0\u3000]+", "", clean, perl = TRUE)
  clean <- chartr("０１２３４５６７８９", "0123456789", clean)
  clean_lower <- tolower(clean)

  n <- length(raw)
  population <- rep(NA_character_, n)
  population_status <- rep("published", n)
  is_cell_suppressed_x <- rep("FALSE", n)

  # 浜松市人口表では「-」系の表記は0人を意味するため、欠損ではなく0として扱う。
  zero_dash <- !is.na(clean) & clean %in% c("-", "－", "—", "–")
  missing <- is.na(clean) | clean %in% c("", "NA", "NaN")
  suppressed <- !missing & !zero_dash & clean_lower %in% c("x", "ｘ")

  num <- suppressWarnings(as.numeric(clean))
  non_numeric <- !missing & !zero_dash & !suppressed & is.na(num)
  published <- !missing & !zero_dash & !suppressed & !is.na(num)

  population[zero_dash] <- "0"
  population[published] <- as.character(num[published])
  population_status[zero_dash] <- "published"
  population_status[missing] <- "missing"
  population_status[suppressed] <- "suppressed_x"
  population_status[non_numeric] <- "non_numeric"
  is_cell_suppressed_x[suppressed] <- "TRUE"

  data.frame(
    population_raw = raw,
    population = population,
    population_status = population_status,
    is_cell_suppressed_x = is_cell_suppressed_x,
    stringsAsFactors = FALSE
  )
}

parse_population_cell <- function(x) {
  # 互換用の単一セル版。既存ロジックから呼ばれても同じ列構造を返す。
  parse_population_cells(x)[1, , drop = FALSE]
}

as_numeric_population <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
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

parse_yyyy_mm <- function(sheet_name) {
  x <- as.character(sheet_name)
  if (!grepl("^[0-9]{4}-(04|10)$", x)) return(NA_character_)
  x
}

parse_source_rel_path <- function(x) {
  parts <- strsplit(gsub("\\\\", "/", as.character(x)), "/", fixed = FALSE)[[1]]
  parts <- parts[parts != ""]
  list(
    source_era_dir = if (length(parts) >= 1) parts[1] else NA_character_,
    source_admin_area_name = if (length(parts) >= 2) parts[2] else NA_character_,
    source_month_dir = if (length(parts) >= 3) parts[3] else NA_character_,
    source_filename = if (length(parts) >= 4) parts[length(parts)] else NA_character_
  )
}

# =========================
# 年齢×行×列 対応表
# =========================

sex_offsets <- data.frame(
  sex = c("total", "male", "female"),
  offset = c(0L, 1L, 2L),
  stringsAsFactors = FALSE
)

expand_by_sex <- function(base) {
  rows <- vector("list", nrow(base) * nrow(sex_offsets))
  n <- 0L
  for (i in seq_len(nrow(base))) {
    for (j in seq_len(nrow(sex_offsets))) {
      n <- n + 1L
      x <- base[i, , drop = FALSE]
      x$sex <- sex_offsets$sex[j]
      x$col <- as.integer(x$total_col) + sex_offsets$offset[j]
      rows[[n]] <- x
    }
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# 旧コードの行番号は read_excel(col_names=TRUE) 後の行番号である。
# 30工程では openxlsx::read.xlsx(colNames=FALSE, skipEmptyRows=FALSE) で読むため、
# Excel実表上の相対行は old_row + 1 とする。
make_single_age_spec <- function() {
  pattern_0_34 <- c(3:7, 9:13, 15:19, 21:25, 27:31, 33:37, 39:43)
  pattern_70_104 <- c(3:7, 9:13, 15:19, 21:25, 27:31, 33:42)

  base <- rbind(
    data.frame(age = 0:34, old_row = pattern_0_34, total_col = 2L, stringsAsFactors = FALSE),
    data.frame(age = 35:69, old_row = pattern_0_34, total_col = 6L, stringsAsFactors = FALSE),
    data.frame(age = 70:104, old_row = pattern_70_104, total_col = 10L, stringsAsFactors = FALSE)
  )
  base$raw_row_offset <- base$old_row + 1L
  base$age_label <- ifelse(base$age == 104L, "104歳以上", paste0(base$age, "歳"))
  base$age_is_open_end <- base$age == 104L

  out <- expand_by_sex(base)
  out[, c("sex", "age", "age_label", "age_is_open_end", "raw_row_offset", "total_col", "col")]
}

make_excel_control_total_spec <- function() {
  five <- data.frame(
    control_type = "age5",
    age_min = c(0,5,10,15,20,25,30,35,40,45,50,55,60,65,70,75,80,85,90,95),
    age_max = c(4,9,14,19,24,29,34,39,44,49,54,59,64,69,74,79,84,89,94,NA),
    age_label = c("0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34",
                  "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69",
                  "70-74", "75-79", "80-84", "85-89", "90-94", "95歳以上"),
    old_row = c(2,8,14,20,26,32,38, 2,8,14,20,26,32,38, 2,8,14,20,26,32),
    total_col = c(rep(2L, 7), rep(6L, 7), rep(10L, 6)),
    stringsAsFactors = FALSE
  )

  three <- data.frame(
    control_type = "age3",
    age_min = c(0,15,65),
    age_max = c(14,64,NA),
    age_label = c("0-14", "15-64", "65歳以上"),
    old_row = c(44,44,44),
    total_col = c(2L, 6L, 10L),
    stringsAsFactors = FALSE
  )

  total <- data.frame(
    control_type = "all_total",
    age_min = NA_real_,
    age_max = NA_real_,
    age_label = "all",
    old_row = 43L,
    total_col = 10L,
    stringsAsFactors = FALSE
  )

  base <- rbind(five, three, total)
  base$raw_row_offset <- base$old_row + 1L
  out <- expand_by_sex(base)
  out[, c("control_type", "sex", "age_min", "age_max", "age_label", "raw_row_offset", "total_col", "col")]
}

SINGLE_AGE_SPEC <- make_single_age_spec()
EXCEL_CONTROL_TOTAL_SPEC <- make_excel_control_total_spec()

# =========================
# 地域階層判定
# =========================

ward_names <- c("中央区", "浜名区", "天竜区", "中区", "東区", "西区", "南区", "北区", "浜北区")
city_names <- c("浜松市")

classify_area_level <- function(area_name, workbook_area = NA_character_, output_category = NA_character_) {
  area_name <- as.character(area_name)
  workbook_area <- as.character(workbook_area)

  if (area_name %in% city_names) return("city")
  if (area_name %in% ward_names) return("ward")
  if (grepl("地区$", area_name)) return("district")
  if (!is.na(workbook_area) && grepl("地区$", workbook_area) && !identical(area_name, workbook_area)) return("aza")
  "unknown"
}

get_district_name <- function(area_name, area_level, workbook_area) {
  if (identical(area_level, "district")) return(area_name)
  if (identical(area_level, "aza")) return(workbook_area)
  NA_character_
}

is_canonical_population_row <- function(output_category, area_level) {
  if (identical(output_category, "districts") && area_level %in% c("district", "aza")) return(TRUE)
  if (identical(output_category, "admin_units") && area_level %in% c("city", "ward")) return(TRUE)
  FALSE
}

# =========================
# Excelブロック抽出
# =========================

KNOWN_EXTRA_ROW_AFTER_FIRST_HEADER_SHEETS <- data.frame(
  source_workbook = c("32_アクト地区.xlsx", "42_萩丘地区.xlsx"),
  source_sheet = c("2020-04", "2020-04"),
  extra_rows_after_first_header = c(1L, 1L),
  note = c(
    "原本目視確認により、行1と行2の間に余計な1行がある。第1ブロックの地域名は行1から読み、人口値だけ+1行して読む。第2ブロック以降の開始行は通常より+1行する。",
    "原本目視確認により、行1と行2の間に余計な1行がある。第1ブロックの地域名は行1から読み、人口値だけ+1行して読む。第2ブロック以降の開始行は通常より+1行する。"
  ),
  stringsAsFactors = FALSE
)

get_extra_row_after_first_header_rule <- function(source_workbook, sheet_name) {
  hit <- which(
    KNOWN_EXTRA_ROW_AFTER_FIRST_HEADER_SHEETS$source_workbook == as.character(source_workbook) &
      KNOWN_EXTRA_ROW_AFTER_FIRST_HEADER_SHEETS$source_sheet == as.character(sheet_name)
  )
  if (length(hit) == 0) return(NULL)
  KNOWN_EXTRA_ROW_AFTER_FIRST_HEADER_SHEETS[hit[1], , drop = FALSE]
}

make_block_start_plan <- function(n_rows, source_workbook, sheet_name) {
  # 通常は 1, 46, 91, ... の45行ブロックとして読む。
  # 既知例外シートでは、原本目視確認に基づき、行1と行2の間の余計行を考慮する。
  #   - 第1ブロック: ヘッダーは1行目のまま。人口値の参照だけ +1 行する。
  #   - 第2ブロック以降: ブロック開始行そのものを通常より +1 行する。
  rule <- get_extra_row_after_first_header_rule(source_workbook, sheet_name)
  if (is.null(rule)) {
    return(data.frame(
      block_start_row = seq(1L, n_rows, by = BLOCK_HEIGHT),
      data_row_shift = 0L,
      known_structure_exception = "FALSE",
      structure_exception_note = NA_character_,
      stringsAsFactors = FALSE
    ))
  }

  extra <- as.integer(rule$extra_rows_after_first_header[1])
  second_start <- 1L + BLOCK_HEIGHT + extra
  later_starts <- if (n_rows >= second_start) seq(second_start, n_rows, by = BLOCK_HEIGHT) else integer(0)
  starts <- c(1L, later_starts)
  data_shift <- c(extra, rep(0L, max(length(starts) - 1L, 0L)))
  data.frame(
    block_start_row = starts,
    data_row_shift = data_shift,
    known_structure_exception = "TRUE",
    structure_exception_note = rule$note[1],
    stringsAsFactors = FALSE
  )
}

load_population_workbook <- function(wb_path) {
  # 同じExcelブック内の年月シートを何度も読むため、
  # シートごとにファイルを開き直さず、ブック単位で一度だけロードする。
  openxlsx::loadWorkbook(wb_path)
}

read_population_sheet <- function(wb_obj, sheet_name) {
  openxlsx::read.xlsx(
    xlsxFile = wb_obj,
    sheet = sheet_name,
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE,
    cols = seq_len(EXTRACT_MAX_COL)
  )
}

find_area_header_candidate <- function(dat, row_index) {
  candidates <- HEADER_SEARCH_COLS[HEADER_SEARCH_COLS >= 1L & HEADER_SEARCH_COLS <= ncol(dat)]
  for (cc in candidates) {
    raw <- as.character(dat[row_index, cc, drop = TRUE])
    raw_for_parse <- raw
    if (identical(as.integer(cc), 7L)) {
      raw_for_parse <- strip_area_header_date_note_col7(raw_for_parse)
    }
    parsed <- parse_area_identity(raw_for_parse)
    if (is_valid_area_header_candidate(parsed)) {
      # 列7は日付注記を除去して判定するが、原セルの値も追跡できるよう area_name_raw には元値を残す。
      parsed$area_name_raw <- raw
      parsed$area_name_source_col <- as.character(cc)
      return(parsed)
    }
  }
  out <- parse_area_identity(NA_character_)
  out$area_name_source_col <- NA_character_
  out
}

block_candidate_cols <- c(
  "block_index", "block_start_row", "data_row_shift", "known_structure_exception", "structure_exception_note", "area_name_source_col",
  "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_name", "area_compare_key",
  "suppression_marker", "suppression_group_id", "suppression_role", "suppression_role_original", "suppression_role_reversal_applied", "suppression_role_reversal_note", "is_suppression_marked",
  "block_status", "warning"
)

discover_blocks_all <- function(dat, workbook_area, sheet_name, source_workbook = NA_character_) {
  if (nrow(dat) < 1 || ncol(dat) < min(HEADER_SEARCH_COLS)) {
    return(empty_df(block_candidate_cols))
  }

  block_plan <- make_block_start_plan(nrow(dat), source_workbook = source_workbook, sheet_name = sheet_name)
  rows <- vector("list", nrow(block_plan))

  for (i in seq_len(nrow(block_plan))) {
    r <- as.integer(block_plan$block_start_row[i])
    parsed <- find_area_header_candidate(dat, r)
    status <- if (is_valid_area_header_candidate(parsed)) "parsed" else "empty_header"
    rows[[i]] <- data.frame(
      block_index = as.character(i),
      block_start_row = as.character(r),
      data_row_shift = as.character(block_plan$data_row_shift[i]),
      known_structure_exception = block_plan$known_structure_exception[i],
      structure_exception_note = block_plan$structure_exception_note[i],
      area_name_source_col = parsed$area_name_source_col[1],
      area_name_raw = parsed$area_name_raw[1],
      area_name_clean = parsed$area_name_clean[1],
      area_name_marker_removed = parsed$area_name_marker_removed[1],
      area_name = parsed$area_name[1],
      area_compare_key = parsed$area_compare_key[1],
      suppression_marker = parsed$suppression_marker[1],
      suppression_group_id = parsed$suppression_group_id[1],
      suppression_role = parsed$suppression_role[1],
      suppression_role_original = parsed$suppression_role[1],
      suppression_role_reversal_applied = "FALSE",
      suppression_role_reversal_note = NA_character_,
      is_suppression_marked = parsed$is_suppression_marked[1],
      block_status = status,
      warning = NA_character_,
      stringsAsFactors = FALSE
    )
  }

  out <- do.call(rbind, rows)

  parsed_idx <- which(out$block_status == "parsed")
  if (length(parsed_idx) >= 2) {
    for (k in seq_len(length(parsed_idx) - 1L)) {
      between <- (parsed_idx[k] + 1L):(parsed_idx[k + 1L] - 1L)
      between <- between[between >= 1L & between <= nrow(out)]
      if (length(between) > 0 && any(out$block_status[between] == "empty_header")) {
        out$warning[between] <- "empty_block_between_parsed_blocks"
      }
    }
  }
  rownames(out) <- NULL
  out
}

population_cols <- c(
  "dataset_run_id", "yyyy_mm", "date", "source_workbook", "source_sheet", "source_workbook_area",
  "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name",
  "block_index", "block_start_row", "area_name", "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_compare_key",
  "area_level", "district_name", "suppression_marker", "suppression_group_id", "suppression_role", "is_suppression_marked",
  "sex", "age", "age_label", "age_is_open_end", "population_raw", "population", "population_status", "is_cell_suppressed_x",
  "source_row", "source_col", "is_canonical"
)

control_total_cols <- c(
  "dataset_run_id", "yyyy_mm", "date", "source_workbook", "source_sheet", "source_workbook_area",
  "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name",
  "block_index", "block_start_row", "area_name", "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_compare_key",
  "area_level", "district_name", "suppression_marker", "suppression_group_id", "suppression_role", "is_suppression_marked",
  "control_type", "sex", "age_min", "age_max", "age_label", "population_raw", "population", "population_status", "is_cell_suppressed_x",
  "source_row", "source_col", "is_canonical"
)

known_population_cell_corrections_applied_cols <- c(
  "dataset_run_id", "yyyy_mm", "date", "source_workbook", "source_sheet", "source_workbook_area",
  "block_index", "block_start_row", "area_name", "area_name_raw", "area_name_clean", "area_name_marker_removed",
  "suppression_marker", "suppression_group_id", "sex", "age", "age_label",
  "source_row", "source_col", "original_value", "corrected_value", "correction_type", "note"
)
known_population_cell_correction_rows <- list()
known_population_cell_correction_n <- 0L

record_known_population_cell_correction <- function(row) {
  known_population_cell_correction_n <<- known_population_cell_correction_n + 1L
  known_population_cell_correction_rows[[known_population_cell_correction_n]] <<- row
  invisible(TRUE)
}

apply_known_population_cell_corrections <- function(val, spec, rr, cc, block_row, meta, run_id) {
  if (nrow(KNOWN_POPULATION_CELL_CORRECTIONS) == 0 || length(val) == 0) return(val)

  corrected <- val
  for (i in seq_len(nrow(KNOWN_POPULATION_CELL_CORRECTIONS))) {
    rule <- KNOWN_POPULATION_CELL_CORRECTIONS[i, , drop = FALSE]
    area_key <- canonicalize_area_name(block_row$area_name_marker_removed[1])
    original_value_norm <- norm_text(val)
    hit <-
      meta$output_workbook == rule$source_workbook[1] &
      meta$output_sheet == rule$source_sheet[1] &
      area_key == canonicalize_area_name(rule$area_name[1]) &
      block_row$suppression_marker[1] == rule$suppression_marker[1] &
      block_row$suppression_group_id[1] == rule$suppression_group_id[1] &
      spec$sex == rule$sex[1] &
      as.character(spec$age) == rule$age[1] &
      original_value_norm == norm_text(rule$original_value[1])

    if (any(hit, na.rm = TRUE)) {
      idx <- which(hit)
      corrected[idx] <- rule$corrected_value[1]
      for (j in idx) {
        record_known_population_cell_correction(data.frame(
          dataset_run_id = run_id,
          yyyy_mm = meta$yyyy_mm,
          date = if (!is.na(meta$yyyy_mm)) paste0(meta$yyyy_mm, "-01") else NA_character_,
          source_workbook = meta$output_workbook,
          source_sheet = meta$output_sheet,
          source_workbook_area = meta$workbook_area,
          block_index = block_row$block_index[1],
          block_start_row = block_row$block_start_row[1],
          area_name = block_row$area_name[1],
          area_name_raw = block_row$area_name_raw[1],
          area_name_clean = block_row$area_name_clean[1],
          area_name_marker_removed = block_row$area_name_marker_removed[1],
          suppression_marker = block_row$suppression_marker[1],
          suppression_group_id = block_row$suppression_group_id[1],
          sex = spec$sex[j],
          age = as.character(spec$age[j]),
          age_label = spec$age_label[j],
          source_row = as.character(rr[j]),
          source_col = as.character(cc[j]),
          original_value = as.character(val[j]),
          corrected_value = rule$corrected_value[1],
          correction_type = rule$correction_type[1],
          note = rule$note[1],
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  corrected
}

extract_single_age_rows <- function(dat, blocks, meta, run_id) {
  if (nrow(blocks) == 0) return(empty_df(population_cols))

  # data.frame からセルを1つずつ読むと遅いため、シート全体を行列化してから
  # cbind(row, col) で必要セルをまとめて抜き出す。
  dat_mat <- as.matrix(dat)
  rows <- vector("list", nrow(blocks))

  for (b in seq_len(nrow(blocks))) {
    block_start <- as.integer(blocks$block_start_row[b])
    area <- blocks$area_name[b]
    area_level <- classify_area_level(area, meta$workbook_area, meta$output_category)
    district_name <- get_district_name(area, area_level, meta$workbook_area)
    is_canonical <- as.character(is_canonical_population_row(meta$output_category, area_level))

    spec <- SINGLE_AGE_SPEC
    data_row_shift <- suppressWarnings(as.integer(blocks$data_row_shift[b]))
    if (is.na(data_row_shift)) data_row_shift <- 0L
    rr <- block_start + as.integer(spec$raw_row_offset) - 1L + data_row_shift
    cc <- as.integer(spec$col)
    val <- rep(NA_character_, nrow(spec))
    ok_val <- rr >= 1L & rr <= nrow(dat_mat) & cc >= 1L & cc <= ncol(dat_mat)
    if (any(ok_val)) val[ok_val] <- dat_mat[cbind(rr[ok_val], cc[ok_val])]

    val <- apply_known_population_cell_corrections(val, spec, rr, cc, blocks[b, , drop = FALSE], meta, run_id)
    val_parsed <- parse_population_cells(val)

    rows[[b]] <- data.frame(
      dataset_run_id = rep(run_id, nrow(spec)),
      yyyy_mm = rep(meta$yyyy_mm, nrow(spec)),
      date = rep(if (!is.na(meta$yyyy_mm)) paste0(meta$yyyy_mm, "-01") else NA_character_, nrow(spec)),
      source_workbook = rep(meta$output_workbook, nrow(spec)),
      source_sheet = rep(meta$output_sheet, nrow(spec)),
      source_workbook_area = rep(meta$workbook_area, nrow(spec)),
      source_category = rep(meta$output_category, nrow(spec)),
      source_subcategory = rep(meta$output_subcategory, nrow(spec)),
      source_era_dir = rep(meta$source_era_dir, nrow(spec)),
      source_admin_area_name = rep(meta$source_admin_area_name, nrow(spec)),
      block_index = rep(blocks$block_index[b], nrow(spec)),
      block_start_row = rep(blocks$block_start_row[b], nrow(spec)),
      area_name = rep(area, nrow(spec)),
      area_name_raw = rep(blocks$area_name_raw[b], nrow(spec)),
      area_name_clean = rep(blocks$area_name_clean[b], nrow(spec)),
      area_name_marker_removed = rep(blocks$area_name_marker_removed[b], nrow(spec)),
      area_compare_key = rep(blocks$area_compare_key[b], nrow(spec)),
      area_level = rep(area_level, nrow(spec)),
      district_name = rep(district_name, nrow(spec)),
      suppression_marker = rep(blocks$suppression_marker[b], nrow(spec)),
      suppression_group_id = rep(blocks$suppression_group_id[b], nrow(spec)),
      suppression_role = rep(blocks$suppression_role[b], nrow(spec)),
      is_suppression_marked = rep(blocks$is_suppression_marked[b], nrow(spec)),
      sex = spec$sex,
      age = as.character(spec$age),
      age_label = spec$age_label,
      age_is_open_end = as.character(spec$age_is_open_end),
      population_raw = val_parsed$population_raw,
      population = val_parsed$population,
      population_status = val_parsed$population_status,
      is_cell_suppressed_x = val_parsed$is_cell_suppressed_x,
      source_row = as.character(rr),
      source_col = as.character(cc),
      is_canonical = rep(is_canonical, nrow(spec)),
      stringsAsFactors = FALSE
    )
  }

  safe_rbind(rows, population_cols)
}

extract_excel_control_totals <- function(dat, blocks, meta, run_id) {
  if (!EXTRACT_EXCEL_CONTROL_TOTALS || nrow(blocks) == 0) return(empty_df(control_total_cols))

  # 単歳行と同じく、1セルごとの data.frame 生成を避ける。
  dat_mat <- as.matrix(dat)
  rows <- vector("list", nrow(blocks))

  for (b in seq_len(nrow(blocks))) {
    block_start <- as.integer(blocks$block_start_row[b])
    area <- blocks$area_name[b]
    area_level <- classify_area_level(area, meta$workbook_area, meta$output_category)
    district_name <- get_district_name(area, area_level, meta$workbook_area)
    is_canonical <- as.character(is_canonical_population_row(meta$output_category, area_level))

    spec <- EXCEL_CONTROL_TOTAL_SPEC
    data_row_shift <- suppressWarnings(as.integer(blocks$data_row_shift[b]))
    if (is.na(data_row_shift)) data_row_shift <- 0L
    rr <- block_start + as.integer(spec$raw_row_offset) - 1L + data_row_shift
    cc <- as.integer(spec$col)
    val <- rep(NA_character_, nrow(spec))
    ok_val <- rr >= 1L & rr <= nrow(dat_mat) & cc >= 1L & cc <= ncol(dat_mat)
    if (any(ok_val)) val[ok_val] <- dat_mat[cbind(rr[ok_val], cc[ok_val])]

    val_parsed <- parse_population_cells(val)

    rows[[b]] <- data.frame(
      dataset_run_id = rep(run_id, nrow(spec)),
      yyyy_mm = rep(meta$yyyy_mm, nrow(spec)),
      date = rep(if (!is.na(meta$yyyy_mm)) paste0(meta$yyyy_mm, "-01") else NA_character_, nrow(spec)),
      source_workbook = rep(meta$output_workbook, nrow(spec)),
      source_sheet = rep(meta$output_sheet, nrow(spec)),
      source_workbook_area = rep(meta$workbook_area, nrow(spec)),
      source_category = rep(meta$output_category, nrow(spec)),
      source_subcategory = rep(meta$output_subcategory, nrow(spec)),
      source_era_dir = rep(meta$source_era_dir, nrow(spec)),
      source_admin_area_name = rep(meta$source_admin_area_name, nrow(spec)),
      block_index = rep(blocks$block_index[b], nrow(spec)),
      block_start_row = rep(blocks$block_start_row[b], nrow(spec)),
      area_name = rep(area, nrow(spec)),
      area_name_raw = rep(blocks$area_name_raw[b], nrow(spec)),
      area_name_clean = rep(blocks$area_name_clean[b], nrow(spec)),
      area_name_marker_removed = rep(blocks$area_name_marker_removed[b], nrow(spec)),
      area_compare_key = rep(blocks$area_compare_key[b], nrow(spec)),
      area_level = rep(area_level, nrow(spec)),
      district_name = rep(district_name, nrow(spec)),
      suppression_marker = rep(blocks$suppression_marker[b], nrow(spec)),
      suppression_group_id = rep(blocks$suppression_group_id[b], nrow(spec)),
      suppression_role = rep(blocks$suppression_role[b], nrow(spec)),
      is_suppression_marked = rep(blocks$is_suppression_marked[b], nrow(spec)),
      control_type = spec$control_type,
      sex = spec$sex,
      age_min = as.character(spec$age_min),
      age_max = as.character(spec$age_max),
      age_label = spec$age_label,
      population_raw = val_parsed$population_raw,
      population = val_parsed$population,
      population_status = val_parsed$population_status,
      is_cell_suppressed_x = val_parsed$is_cell_suppressed_x,
      source_row = as.character(rr),
      source_col = as.character(cc),
      is_canonical = rep(is_canonical, nrow(spec)),
      stringsAsFactors = FALSE
    )
  }

  safe_rbind(rows, control_total_cols)
}

# =========================
# 監査・検証
# =========================

find_duplicate_keys <- function(pop_long) {
  cols <- c("yyyy_mm", "source_era_dir", "source_admin_area_name", "area_name", "area_level", "district_name", "sex", "age", "n")
  if (nrow(pop_long) == 0) return(empty_df(cols))
  key_cols <- cols[cols != "n"]
  key <- do.call(paste, c(pop_long[key_cols], sep = "\r"))
  tab <- table(key)
  dup_keys <- names(tab)[tab > 1]
  if (length(dup_keys) == 0) return(empty_df(cols))
  bad <- pop_long[key %in% dup_keys, key_cols, drop = FALSE]
  bad$n <- as.character(as.integer(tab[match(do.call(paste, c(bad[key_cols], sep = "\r")), names(tab))]))
  bad[!duplicated(bad), cols, drop = FALSE]
}

find_invalid_population <- function(df, table_name) {
  cols <- c("table_name", names(df), "issue")
  if (nrow(df) == 0) return(empty_df(cols))
  pop <- suppressWarnings(as.numeric(df$population))
  status <- if ("population_status" %in% names(df)) df$population_status else rep("unknown", nrow(df))
  ok_suppressed <- status == "suppressed_x"
  bad <- (!ok_suppressed & (is.na(pop) | pop < 0 | abs(pop - round(pop)) > 1e-8)) | status %in% c("non_numeric", "missing")
  if (!any(bad)) return(empty_df(cols))
  out <- df[bad, , drop = FALSE]
  out$table_name <- table_name
  out$issue <- ifelse(status[bad] == "suppressed_x", "suppressed_x_allowed",
                      ifelse(status[bad] == "missing", "population_missing",
                             ifelse(status[bad] == "non_numeric", "population_non_numeric",
                                    ifelse(is.na(pop[bad]), "population_is_na", ifelse(pop[bad] < 0, "population_negative", "population_not_integer")))))
  out[, c("table_name", setdiff(names(out), "table_name")), drop = FALSE]
}

check_single_age_sex_sum <- function(pop_obs) {
  cols <- c(
    "yyyy_mm", "source_workbook", "source_sheet", "block_index", "area_name", "area_level", "district_name", "age",
    "population_total", "population_male", "population_female", "status_total", "status_male", "status_female",
    "male_plus_female", "diff", "status"
  )
  if (nrow(pop_obs) == 0) return(empty_df(cols))
  p <- pop_obs[pop_obs$is_canonical == "TRUE", , drop = FALSE]
  if (nrow(p) == 0) return(empty_df(cols))

  key_cols <- c("yyyy_mm", "source_workbook", "source_sheet", "block_index", "area_name", "area_level", "district_name", "age")
  make_part <- function(sex_value, suffix) {
    x <- p[p$sex == sex_value, c(key_cols, "population", "population_status"), drop = FALSE]
    names(x)[names(x) == "population"] <- paste0("population_", suffix)
    names(x)[names(x) == "population_status"] <- paste0("status_", suffix)
    x
  }
  out <- Reduce(function(a, b) merge(a, b, by = key_cols, all = TRUE), list(make_part("total", "total"), make_part("male", "male"), make_part("female", "female")))
  for (nm in c("population_total", "population_male", "population_female")) out[[nm]] <- suppressWarnings(as.numeric(out[[nm]]))
  out$male_plus_female <- out$population_male + out$population_female
  out$diff <- out$male_plus_female - out$population_total
  has_suppressed <- out$status_total == "suppressed_x" | out$status_male == "suppressed_x" | out$status_female == "suppressed_x"
  out$status <- ifelse(has_suppressed, "SKIPPED_SUPPRESSED_X", ifelse(is.na(out$diff) | abs(out$diff) > 1e-8, "NG", "OK"))
  out[, cols, drop = FALSE]
}

check_control_totals <- function(pop_obs, control_totals) {
  cols <- c(
    "control_type", "yyyy_mm", "source_workbook", "source_sheet", "block_index", "area_name", "area_level", "district_name",
    "sex", "age_label", "observed_control_population", "observed_control_status", "calculated_from_single_age", "single_age_has_suppressed_x", "diff", "status"
  )
  if (nrow(pop_obs) == 0 || nrow(control_totals) == 0) return(empty_df(cols))

  p <- pop_obs[pop_obs$is_canonical == "TRUE", , drop = FALSE]
  a <- control_totals[control_totals$is_canonical == "TRUE", , drop = FALSE]
  if (nrow(p) == 0 || nrow(a) == 0) return(empty_df(cols))

  p$population_num <- suppressWarnings(as.numeric(p$population))
  p$age_num <- suppressWarnings(as.integer(p$age))
  p$single_age_suppressed <- p$population_status == "suppressed_x"
  a$population_num <- suppressWarnings(as.numeric(a$population))

  key_cols <- c("yyyy_mm", "source_workbook", "source_sheet", "block_index", "area_name", "area_level", "district_name", "sex")
  rows <- list()
  n <- 0L
  spec_unique <- unique(a[, c("control_type", "age_min", "age_max", "age_label"), drop = FALSE])

  for (s in seq_len(nrow(spec_unique))) {
    sp <- spec_unique[s, , drop = FALSE]
    if (sp$control_type %in% c("age5", "age3")) {
      amin <- suppressWarnings(as.integer(sp$age_min))
      amax <- suppressWarnings(as.integer(sp$age_max))
      if (is.na(amax)) pp <- p[p$age_num >= amin, , drop = FALSE] else pp <- p[p$age_num >= amin & p$age_num <= amax, , drop = FALSE]
    } else if (identical(sp$control_type, "all_total")) {
      pp <- p
    } else {
      next
    }
    if (nrow(pp) == 0) next

    calc_sum <- aggregate(population_num ~ yyyy_mm + source_workbook + source_sheet + block_index + area_name + area_level + district_name + sex,
                          data = pp, FUN = sum, na.rm = TRUE)
    calc_supp <- aggregate(single_age_suppressed ~ yyyy_mm + source_workbook + source_sheet + block_index + area_name + area_level + district_name + sex,
                           data = pp, FUN = any)
    calc <- merge(calc_sum, calc_supp, by = key_cols, all = TRUE)
    names(calc)[names(calc) == "population_num"] <- "calculated_from_single_age"
    names(calc)[names(calc) == "single_age_suppressed"] <- "single_age_has_suppressed_x"
    calc$control_type <- sp$control_type
    calc$age_label <- sp$age_label

    aa <- a[a$control_type == sp$control_type & a$age_label == sp$age_label, , drop = FALSE]
    merged <- merge(
      aa[, c(key_cols, "control_type", "age_label", "population_num", "population_status"), drop = FALSE],
      calc,
      by = c(key_cols, "control_type", "age_label"),
      all = TRUE
    )
    names(merged)[names(merged) == "population_num"] <- "observed_control_population"
    names(merged)[names(merged) == "population_status"] <- "observed_control_status"
    merged$diff <- merged$calculated_from_single_age - merged$observed_control_population
    suppressed <- merged$single_age_has_suppressed_x == TRUE | merged$observed_control_status == "suppressed_x"
    merged$status <- ifelse(suppressed, "SKIPPED_SUPPRESSED_X", ifelse(is.na(merged$diff) | abs(merged$diff) > 1e-8, "NG", "OK"))
    n <- n + 1L
    rows[[n]] <- merged[, cols, drop = FALSE]
  }
  safe_rbind(rows, cols)
}

check_single_age_sex_sum_db <- function(con, table_name = "population_long", only_mismatches = TRUE) {
  cols <- c(
    "yyyy_mm", "source_workbook", "source_sheet", "block_index", "area_name", "area_level", "district_name", "age",
    "population_total", "population_male", "population_female", "status_total", "status_male", "status_female",
    "male_plus_female", "diff", "status"
  )
  if (!db_table_exists(con, table_name)) return(empty_df(cols))

  where_sql <- if (isTRUE(only_mismatches)) "WHERE status = 'NG'" else ""

  sql <- sprintf('
    WITH p AS (
      SELECT
        yyyy_mm,
        source_workbook,
        source_sheet,
        block_index,
        area_name,
        area_level,
        district_name,
        age,
        sex,
        TRY_CAST(population AS DOUBLE) AS population_num,
        population_status
      FROM "%s"
      WHERE is_canonical = \'TRUE\'
    ), wide AS (
      SELECT
        yyyy_mm,
        source_workbook,
        source_sheet,
        block_index,
        area_name,
        area_level,
        district_name,
        age,
        MAX(CASE WHEN sex = \'total\'  THEN population_num END) AS population_total,
        MAX(CASE WHEN sex = \'male\'   THEN population_num END) AS population_male,
        MAX(CASE WHEN sex = \'female\' THEN population_num END) AS population_female,
        MAX(CASE WHEN sex = \'total\'  THEN population_status END) AS status_total,
        MAX(CASE WHEN sex = \'male\'   THEN population_status END) AS status_male,
        MAX(CASE WHEN sex = \'female\' THEN population_status END) AS status_female
      FROM p
      GROUP BY yyyy_mm, source_workbook, source_sheet, block_index, area_name, area_level, district_name, age
    ), statused AS (
      SELECT
        yyyy_mm,
        source_workbook,
        source_sheet,
        block_index,
        area_name,
        area_level,
        district_name,
        age,
        population_total,
        population_male,
        population_female,
        status_total,
        status_male,
        status_female,
        population_male + population_female AS male_plus_female,
        (population_male + population_female) - population_total AS diff,
        CASE
          WHEN status_total = \'suppressed_x\' OR status_male = \'suppressed_x\' OR status_female = \'suppressed_x\' THEN \'SKIPPED_SUPPRESSED_X\'
          WHEN (population_male + population_female) - population_total IS NULL THEN \'NG\'
          WHEN ABS((population_male + population_female) - population_total) > 1e-8 THEN \'NG\'
          ELSE \'OK\'
        END AS status
      FROM wide
    )
    SELECT *
    FROM statused
    %s
  ', table_name, where_sql)

  if (exists("log_progress", mode = "function", inherits = TRUE)) {
    log_progress(
      "single_age_sex_sum_db_query_start",
      paste0("table=", table_name),
      paste0("only_mismatches=", only_mismatches)
    )
  }
  .progress_hb <- if (exists("start_progress_heartbeat", mode = "function", inherits = TRUE)) {
    start_progress_heartbeat(
      "single_age_sex_sum_db_query",
      target_paths = if (exists("progress_target_paths", mode = "function", inherits = TRUE)) progress_target_paths() else character(0)
    )
  } else {
    NULL
  }
  on.exit({
    if (exists("stop_progress_heartbeat", mode = "function", inherits = TRUE)) stop_progress_heartbeat(.progress_hb)
  }, add = TRUE)
  .progress_t0 <- proc.time()[["elapsed"]]
  out <- DBI::dbGetQuery(con, sql)
  if (exists("log_progress", mode = "function", inherits = TRUE)) {
    log_progress(
      "single_age_sex_sum_db_query_done",
      paste0("rows=", nrow(out)),
      paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - .progress_t0, 1))
    )
  }
  if (nrow(out) == 0) return(empty_df(cols))
  out[, cols, drop = FALSE]
}

check_control_totals_db <- function(con, population_table = "population_long", control_table = "excel_control_totals", only_mismatches = TRUE) {
  cols <- c(
    "control_type", "yyyy_mm", "source_workbook", "source_sheet", "block_index", "area_name", "area_level", "district_name",
    "sex", "age_label", "observed_control_population", "observed_control_status", "calculated_from_single_age", "single_age_has_suppressed_x", "diff", "status"
  )
  if (!db_table_exists(con, population_table) || !db_table_exists(con, control_table)) return(empty_df(cols))

  where_sql <- if (isTRUE(only_mismatches)) "WHERE status = 'NG'" else ""

  sql <- sprintf('
    WITH p AS (
      SELECT
        yyyy_mm,
        source_workbook,
        source_sheet,
        block_index,
        area_name,
        area_level,
        district_name,
        sex,
        TRY_CAST(age AS INTEGER) AS age_num,
        TRY_CAST(population AS DOUBLE) AS population_num,
        population_status
      FROM "%s"
      WHERE is_canonical = \'TRUE\'
    ), a AS (
      SELECT
        control_type,
        yyyy_mm,
        source_workbook,
        source_sheet,
        block_index,
        area_name,
        area_level,
        district_name,
        sex,
        age_label,
        TRY_CAST(age_min AS INTEGER) AS age_min_num,
        TRY_CAST(age_max AS INTEGER) AS age_max_num,
        TRY_CAST(population AS DOUBLE) AS observed_control_population,
        population_status AS observed_control_status
      FROM "%s"
      WHERE is_canonical = \'TRUE\'
    ), joined AS (
      SELECT
        a.control_type,
        a.yyyy_mm,
        a.source_workbook,
        a.source_sheet,
        a.block_index,
        a.area_name,
        a.area_level,
        a.district_name,
        a.sex,
        a.age_label,
        a.observed_control_population,
        a.observed_control_status,
        SUM(p.population_num) AS calculated_from_single_age,
        CASE WHEN MAX(CASE WHEN p.population_status = \'suppressed_x\' THEN 1 ELSE 0 END) = 1 THEN TRUE ELSE FALSE END AS single_age_has_suppressed_x
      FROM a
      LEFT JOIN p
        ON p.yyyy_mm = a.yyyy_mm
       AND p.source_workbook = a.source_workbook
       AND p.source_sheet = a.source_sheet
       AND p.block_index = a.block_index
       AND p.area_name = a.area_name
       AND p.area_level = a.area_level
       AND p.district_name IS NOT DISTINCT FROM a.district_name
       AND p.sex = a.sex
       AND (
            a.control_type = \'all_total\'
         OR (
              a.control_type IN (\'age5\', \'age3\')
              AND p.age_num >= a.age_min_num
              AND (a.age_max_num IS NULL OR p.age_num <= a.age_max_num)
            )
       )
      GROUP BY
        a.control_type, a.yyyy_mm, a.source_workbook, a.source_sheet, a.block_index,
        a.area_name, a.area_level, a.district_name, a.sex, a.age_label,
        a.observed_control_population, a.observed_control_status
    ), statused AS (
      SELECT
        control_type,
        yyyy_mm,
        source_workbook,
        source_sheet,
        block_index,
        area_name,
        area_level,
        district_name,
        sex,
        age_label,
        observed_control_population,
        observed_control_status,
        calculated_from_single_age,
        single_age_has_suppressed_x,
        calculated_from_single_age - observed_control_population AS diff,
        CASE
          WHEN single_age_has_suppressed_x = TRUE OR observed_control_status = \'suppressed_x\' THEN \'SKIPPED_SUPPRESSED_X\'
          WHEN calculated_from_single_age - observed_control_population IS NULL THEN \'NG\'
          WHEN ABS(calculated_from_single_age - observed_control_population) > 1e-8 THEN \'NG\'
          ELSE \'OK\'
        END AS status
      FROM joined
    )
    SELECT *
    FROM statused
    %s
  ', population_table, control_table, where_sql)

  if (exists("log_progress", mode = "function", inherits = TRUE)) {
    log_progress(
      "control_total_db_query_start",
      paste0("population_table=", population_table),
      paste0("control_table=", control_table),
      paste0("only_mismatches=", only_mismatches)
    )
  }
  .progress_hb <- if (exists("start_progress_heartbeat", mode = "function", inherits = TRUE)) {
    start_progress_heartbeat(
      "control_total_db_query",
      target_paths = if (exists("progress_target_paths", mode = "function", inherits = TRUE)) progress_target_paths() else character(0)
    )
  } else {
    NULL
  }
  on.exit({
    if (exists("stop_progress_heartbeat", mode = "function", inherits = TRUE)) stop_progress_heartbeat(.progress_hb)
  }, add = TRUE)
  .progress_t0 <- proc.time()[["elapsed"]]
  out <- DBI::dbGetQuery(con, sql)
  if (exists("log_progress", mode = "function", inherits = TRUE)) {
    log_progress(
      "control_total_db_query_done",
      paste0("rows=", nrow(out)),
      paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - .progress_t0, 1))
    )
  }
  if (nrow(out) == 0) return(empty_df(cols))
  out[, cols, drop = FALSE]
}

build_suppression_links <- function(block_manifest) {
  cols <- c(
    "yyyy_mm", "source_workbook", "source_sheet", "district_name", "suppression_group_id",
    "suppressed_area_names", "receiver_area_names", "n_suppressed_sources", "n_receivers", "link_status"
  )
  if (nrow(block_manifest) == 0) return(empty_df(cols))

  required_cols <- c("yyyy_mm", "source_workbook", "source_sheet", "district_name", "suppression_group_id", "suppression_role", "area_name")
  missing_cols <- setdiff(required_cols, names(block_manifest))
  if (length(missing_cols) > 0) {
    for (m in missing_cols) block_manifest[[m]] <- rep(NA_character_, nrow(block_manifest))
  }

  x <- block_manifest[block_manifest$suppression_role %in% c("suppressed_source", "aggregation_receiver"), , drop = FALSE]
  if (nrow(x) == 0) return(empty_df(cols))

  key_cols <- c("yyyy_mm", "source_workbook", "source_sheet", "district_name", "suppression_group_id")
  keys <- unique(x[, key_cols, drop = FALSE])
  rows <- vector("list", nrow(keys))
  for (i in seq_len(nrow(keys))) {
    k <- keys[i, , drop = FALSE]
    hit <- x
    for (kc in key_cols) hit <- hit[hit[[kc]] == k[[kc]], , drop = FALSE]
    src <- unique(hit$area_name[hit$suppression_role == "suppressed_source"])
    rcv <- unique(hit$area_name[hit$suppression_role == "aggregation_receiver"])
    n_src <- length(src)
    n_rcv <- length(rcv)
    status <- if (n_src == 0) "missing_suppressed_source" else if (n_rcv == 0) "missing_receiver" else if (n_src == 1 && n_rcv == 1) "paired" else if (n_src == 1 && n_rcv > 1) "split_receiver_check_required" else if (n_src > 1 && n_rcv == 1) "multiple_suppressed_sources_check_required" else "complex_check_required"
    rows[[i]] <- data.frame(
      yyyy_mm = k$yyyy_mm,
      source_workbook = k$source_workbook,
      source_sheet = k$source_sheet,
      district_name = k$district_name,
      suppression_group_id = k$suppression_group_id,
      suppressed_area_names = paste(src, collapse = " | "),
      receiver_area_names = paste(rcv, collapse = " | "),
      n_suppressed_sources = as.character(n_src),
      n_receivers = as.character(n_rcv),
      link_status = status,
      stringsAsFactors = FALSE
    )
  }
  safe_rbind(rows, cols)
}

build_area_audits <- function(block_manifest, block_candidate_manifest) {
  block_count_cols <- c("source_workbook", "source_sheet", "n_block_candidates", "n_parsed_blocks", "n_empty_headers", "n_district", "n_aza", "n_city", "n_ward", "n_unknown")
  presence_cols <- c("source_workbook", "source_sheet", "block_index", "area_name", "area_name_marker_removed", "area_compare_key", "area_level", "district_name", "suppression_role", "suppression_group_id")
  set_change_cols <- c("source_workbook", "reference_sheet", "source_sheet", "change_type", "area_name", "area_level")
  order_change_cols <- c("source_workbook", "reference_sheet", "source_sheet", "reference_order", "observed_order", "status")
  variants_cols <- c(
    "area_compare_key",
    "area_level",
    "observed_area_names",
    "n_variants",
    "example_raw_names"
  )
  if (nrow(block_candidate_manifest) == 0) {
    return(list(
      block_count_by_sheet = empty_df(block_count_cols),
      area_presence_by_sheet = empty_df(presence_cols),
      area_set_changes = empty_df(set_change_cols),
      area_order_changes = empty_df(order_change_cols),
      area_name_variants_by_key = empty_df(variants_cols)
    ))
  }

  required_candidate_cols <- c("source_workbook", "source_sheet", "block_status")
  missing_candidate_cols <- setdiff(required_candidate_cols, names(block_candidate_manifest))
  if (length(missing_candidate_cols) > 0) {
    for (m in missing_candidate_cols) block_candidate_manifest[[m]] <- rep(NA_character_, nrow(block_candidate_manifest))
  }

  required_manifest_cols <- c("source_workbook", "source_sheet", "area_name", "area_name_marker_removed", "area_compare_key", "area_level", "district_name", "suppression_role", "suppression_group_id", "block_index")
  missing_manifest_cols <- setdiff(required_manifest_cols, names(block_manifest))
  if (length(missing_manifest_cols) > 0) {
    for (m in missing_manifest_cols) block_manifest[[m]] <- rep(NA_character_, nrow(block_manifest))
  }

  # block count
  sheet_keys <- unique(block_candidate_manifest[, c("source_workbook", "source_sheet"), drop = FALSE])
  bc_rows <- vector("list", nrow(sheet_keys))
  for (i in seq_len(nrow(sheet_keys))) {
    k <- sheet_keys[i, , drop = FALSE]
    cand <- block_candidate_manifest[block_candidate_manifest$source_workbook == k$source_workbook & block_candidate_manifest$source_sheet == k$source_sheet, , drop = FALSE]
    bm <- block_manifest[block_manifest$source_workbook == k$source_workbook & block_manifest$source_sheet == k$source_sheet, , drop = FALSE]
    bc_rows[[i]] <- data.frame(
      source_workbook = k$source_workbook,
      source_sheet = k$source_sheet,
      n_block_candidates = as.character(nrow(cand)),
      n_parsed_blocks = as.character(nrow(bm)),
      n_empty_headers = as.character(sum(cand$block_status == "empty_header", na.rm = TRUE)),
      n_district = as.character(sum(bm$area_level == "district", na.rm = TRUE)),
      n_aza = as.character(sum(bm$area_level == "aza", na.rm = TRUE)),
      n_city = as.character(sum(bm$area_level == "city", na.rm = TRUE)),
      n_ward = as.character(sum(bm$area_level == "ward", na.rm = TRUE)),
      n_unknown = as.character(sum(bm$area_level == "unknown", na.rm = TRUE)),
      stringsAsFactors = FALSE
    )
  }

  presence <- if (nrow(block_manifest) == 0) empty_df(presence_cols) else block_manifest[, presence_cols, drop = FALSE]

  # latest sheet per workbook as reference
  set_rows <- list(); set_n <- 0L
  order_rows <- list(); order_n <- 0L
  workbooks <- unique(block_manifest$source_workbook)
  for (wb in workbooks) {
    bm_wb <- block_manifest[block_manifest$source_workbook == wb, , drop = FALSE]
    if (nrow(bm_wb) == 0) next
    ref_sheet <- sort(unique(bm_wb$source_sheet), decreasing = TRUE)[1]
    ref <- bm_wb[bm_wb$source_sheet == ref_sheet, , drop = FALSE]
    ref_names <- ref$area_name
    ref_set <- unique(ref_names)
    for (sh in sort(unique(bm_wb$source_sheet))) {
      cur <- bm_wb[bm_wb$source_sheet == sh, , drop = FALSE]
      cur_names <- cur$area_name
      cur_set <- unique(cur_names)
      for (nm in setdiff(cur_set, ref_set)) {
        set_n <- set_n + 1L
        set_rows[[set_n]] <- data.frame(source_workbook = wb, reference_sheet = ref_sheet, source_sheet = sh, change_type = "not_in_latest_reference", area_name = nm, area_level = cur$area_level[match(nm, cur$area_name)], stringsAsFactors = FALSE)
      }
      for (nm in setdiff(ref_set, cur_set)) {
        set_n <- set_n + 1L
        set_rows[[set_n]] <- data.frame(source_workbook = wb, reference_sheet = ref_sheet, source_sheet = sh, change_type = "missing_from_sheet_vs_latest", area_name = nm, area_level = ref$area_level[match(nm, ref$area_name)], stringsAsFactors = FALSE)
      }
      common <- intersect(ref_names, cur_names)
      ref_common <- ref_names[ref_names %in% common]
      cur_common <- cur_names[cur_names %in% common]
      if (!identical(ref_common, cur_common)) {
        order_n <- order_n + 1L
        order_rows[[order_n]] <- data.frame(source_workbook = wb, reference_sheet = ref_sheet, source_sheet = sh, reference_order = paste(ref_common, collapse = " | "), observed_order = paste(cur_common, collapse = " | "), status = "order_changed", stringsAsFactors = FALSE)
      }
    }
  }

  # variants by compare key + area_level
  #
  # 重要:
  #   area_compare_key だけで判定すると、
  #   「中瀬地区」(district) と「中瀬」(aza) のように、
  #   地区名と字名が同じ比較キーへ潰れる。
  #
  #   これは表記揺れではなく、階層違いの同名衝突である。
  #   したがって、表記揺れ候補は area_compare_key + area_level 単位で判定する。
  variant_rows <- list(); vn <- 0L
  if (nrow(block_manifest) > 0) {
    key_df <- unique(block_manifest[, c("area_compare_key", "area_level"), drop = FALSE])
    key_df <- key_df[order(key_df$area_compare_key, key_df$area_level), , drop = FALSE]
    
    for (ii in seq_len(nrow(key_df))) {
      k <- key_df$area_compare_key[ii]
      lv <- key_df$area_level[ii]
      
      hit <- block_manifest[
        block_manifest$area_compare_key == k &
          block_manifest$area_level == lv,
        ,
        drop = FALSE
      ]
      
      # 既知のケ/ヶ・旧字体・総合事務所付き表記などは area_name 側で正規化済み。
      # ここでは「同じ比較キー・同じ階層の中で、正規化後でも複数の area_name が残るか」を監査する。
      variants <- sort(unique(hit$area_name))
      
      if (length(variants) > 1L) {
        vn <- vn + 1L
        variant_rows[[vn]] <- data.frame(
          area_compare_key = k,
          area_level = lv,
          observed_area_names = paste(variants, collapse = " | "),
          n_variants = as.character(length(variants)),
          example_raw_names = paste(utils::head(unique(hit$area_name_raw), 10), collapse = " | "),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  list(
    block_count_by_sheet = safe_rbind(bc_rows, block_count_cols),
    area_presence_by_sheet = presence,
    area_set_changes = safe_rbind(set_rows, set_change_cols),
    area_order_changes = safe_rbind(order_rows, order_change_cols),
    area_name_variants_by_key = safe_rbind(variant_rows, variants_cols)
  )
}


latest_cache_run_dir <- function(cache_root) {
  if (!dir.exists(cache_root)) stop(sprintf("CACHE_ROOT が存在しません: %s", cache_root), call. = FALSE)
  required_files <- c(
    "process_manifest.json",
    file.path("audit", "input_workbook_inventory.csv"),
    file.path("audit", "workbook_cache_manifest.csv"),
    file.path("audit", "sheet_cache_manifest.csv")
  )
  candidates <- list.dirs(cache_root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) {
    stop("完了済みの30工程RDSキャッシュrunが見つかりません。先に30_cache_normalized_excel_sheets.Rを実行してください。", call. = FALSE)
  }
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

# =========================
# 実行開始
# =========================

run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_root <- file.path(STEP_ROOT, run_id)
candidate_dir <- file.path(run_root, "candidate")
exports_dir <- file.path(run_root, "exports")
audit_dir <- file.path(run_root, "audit")
mkdir_p(candidate_dir)
mkdir_p(exports_dir)
mkdir_p(audit_dir)

# 進捗ログ。
# 重要:
#   これはログ出力だけを追加するための仕組みであり、抽出・検証ロジックには影響させない。
#   run31.log には通常の message() が出る。
#   audit/progress_31.log には、長時間SQL実行中の heartbeat も出る。
progress_log_path <- file.path(audit_dir, "progress_31.log")

progress_now <- function() {
  format(Sys.time(), "%Y-%m-%d %H:%M:%S")
}

progress_target_paths <- function() {
  out <- character(0)
  if (exists("candidate_duckdb", inherits = TRUE)) {
    x <- get("candidate_duckdb", inherits = TRUE)
    if (!is.na(x) && nzchar(x)) out <- c(out, x)
  }
  unique(out)
}

log_progress <- function(stage, ...) {
  details <- as.character(unlist(list(...), use.names = FALSE))
  details <- details[!is.na(details) & nzchar(details)]
  msg <- paste0(
    "[", progress_now(), "] ",
    stage,
    if (length(details) > 0) paste0(" | ", paste(details, collapse = " | ")) else ""
  )
  if (isTRUE(PROGRESS_LOG_ENABLED)) {
    message(msg)
    cat(msg, "\n", file = progress_log_path, append = TRUE)
    flush.console()
  }
  invisible(msg)
}

start_progress_heartbeat <- function(stage, target_paths = character(0), every_sec = PROGRESS_HEARTBEAT_SECONDS) {
  if (!isTRUE(PROGRESS_LOG_ENABLED) || !isTRUE(PROGRESS_HEARTBEAT_ENABLED)) return(NULL)
  if (.Platform$OS.type == "windows") return(NULL)
  if (is.na(every_sec) || as.integer(every_sec) <= 0L) return(NULL)
  if (!dir.exists(audit_dir)) return(NULL)

  safe_stage <- gsub("[^A-Za-z0-9_]+", "_", as.character(stage))
  marker <- file.path(audit_dir, paste0(".progress_heartbeat_", safe_stage, "_", Sys.getpid(), ".running"))
  script <- file.path(audit_dir, paste0(".progress_heartbeat_", safe_stage, "_", Sys.getpid(), ".sh"))

  tracked_path <- character(0)
  if (length(target_paths) > 0) {
    target_paths <- target_paths[!is.na(target_paths) & nzchar(target_paths)]
    if (length(target_paths) > 0) tracked_path <- target_paths[1]
  }
  if (length(tracked_path) == 0) tracked_path <- ""

  writeLines("running", con = marker, useBytes = TRUE)

  script_lines <- c(
    "#!/bin/sh",
    paste0("marker=", shQuote(marker)),
    paste0("log_path=", shQuote(progress_log_path)),
    paste0("stage=", shQuote(stage)),
    paste0("tracked_path=", shQuote(tracked_path)),
    paste0("every_sec=", as.integer(every_sec)),
    paste0("parent_pid=", Sys.getpid()),
    "start_ts=$(date +%s)",
    "while [ -f \"$marker\" ]; do",
    "  sleep \"$every_sec\"",
    "  kill -0 \"$parent_pid\" 2>/dev/null || break",
    "  [ -f \"$marker\" ] || break",
    "  now_ts=$(date +%s)",
    "  elapsed=$((now_ts - start_ts))",
    "  size=\"NA\"",
    "  mtime=\"NA\"",
    "  if [ -n \"$tracked_path\" ] && [ -f \"$tracked_path\" ]; then",
    "    size=$(stat -c %s \"$tracked_path\" 2>/dev/null || echo NA)",
    "    mtime=$(stat -c %y \"$tracked_path\" 2>/dev/null || echo NA)",
    "  fi",
    "  printf '[%s] %s_heartbeat | elapsed_sec=%s | tracked_size_bytes=%s | tracked_mtime=%s\\n' \"$(date '+%Y-%m-%d %H:%M:%S')\" \"$stage\" \"$elapsed\" \"$size\" \"$mtime\" >> \"$log_path\"",
    "done",
    "rm -f \"$marker\""
  )
  writeLines(script_lines, con = script, useBytes = TRUE)
  Sys.chmod(script, mode = "0755")
  system2("sh", script, wait = FALSE, stdout = FALSE, stderr = FALSE)
  marker
}

stop_progress_heartbeat <- function(marker) {
  if (!is.null(marker) && length(marker) == 1L && !is.na(marker) && file.exists(marker)) {
    unlink(marker)
  }
  invisible(TRUE)
}

# DuckDBは処理の最後に一括作成するのではなく、人口テーブルを処理中に追記できるよう先に開く。
# これにより、巨大な population_observed_long / population_long をRメモリに抱え続ける必要がなくなる。
candidate_duckdb <- file.path(candidate_dir, "hamamatsu_population_candidate.duckdb")
if (file.exists(candidate_duckdb)) stop("candidate DuckDB が既に存在します。上書き防止のため停止します: ", candidate_duckdb, call. = FALSE)
db_con <- DBI::dbConnect(duckdb::duckdb(), dbdir = candidate_duckdb, read_only = FALSE)

if (is.null(CACHE_RUN_DIR)) {
  CACHE_RUN_DIR <- latest_cache_run_dir(CACHE_ROOT)
} else {
  if (!file.exists(CACHE_RUN_DIR)) CACHE_RUN_DIR <- file.path(PROJECT_ROOT, CACHE_RUN_DIR)
  CACHE_RUN_DIR <- norm_path(CACHE_RUN_DIR)
}

if (is.na(CACHE_RUN_DIR) || !dir.exists(CACHE_RUN_DIR)) {
  stop("30工程RDSキャッシュrunが見つかりません。", call. = FALSE)
}

message("検出したプロジェクトルート: ", PROJECT_ROOT)
message("入力30工程RDSキャッシュrun: ", CACHE_RUN_DIR)
message("31工程出力先: ", run_root)
message("地域名エイリアスルール: ", if (file.exists(AREA_ALIAS_RULES_PATH)) AREA_ALIAS_RULES_PATH else "未使用（ファイルなし）")
message("地域名エイリアス件数: ", nrow(AREA_ALIAS_RULES))
message("町字集合差分ルール: ", if (file.exists(AREA_SET_CHANGE_RULES_PATH)) AREA_SET_CHANGE_RULES_PATH else "未使用（外部CSVなし。組み込みルールのみ）")
message("町字集合差分ルール件数: ", nrow(AREA_SET_CHANGE_RULES))

log_progress(
  "run_start",
  paste0("run_id=", run_id),
  paste0("project_root=", PROJECT_ROOT),
  paste0("cache_run_dir=", CACHE_RUN_DIR),
  paste0("run_root=", run_root),
  paste0("candidate_duckdb=", candidate_duckdb)
)

input_workbook_inventory_path <- file.path(CACHE_RUN_DIR, "audit", "input_workbook_inventory.csv")
workbook_cache_manifest_path <- file.path(CACHE_RUN_DIR, "audit", "workbook_cache_manifest.csv")
sheet_cache_manifest_path <- file.path(CACHE_RUN_DIR, "audit", "sheet_cache_manifest.csv")

if (!file.exists(input_workbook_inventory_path)) stop("input_workbook_inventory.csv が見つかりません: ", input_workbook_inventory_path, call. = FALSE)
if (!file.exists(workbook_cache_manifest_path)) stop("workbook_cache_manifest.csv が見つかりません: ", workbook_cache_manifest_path, call. = FALSE)
if (!file.exists(sheet_cache_manifest_path)) stop("sheet_cache_manifest.csv が見つかりません: ", sheet_cache_manifest_path, call. = FALSE)

workbook_manifest <- read_csv_safe(input_workbook_inventory_path)
workbook_cache_manifest <- read_csv_safe(workbook_cache_manifest_path)
sheet_manifest <- read_csv_safe(sheet_cache_manifest_path)

required_wb_cols <- c("area_name", "output_category", "output_subcategory", "output_workbook", "output_rel_path")
missing_wb_cols <- setdiff(required_wb_cols, names(workbook_manifest))
if (length(missing_wb_cols) > 0) stop("input_workbook_inventory.csv の列が不足しています: ", paste(missing_wb_cols, collapse = ", "), call. = FALSE)

required_cache_cols <- c("output_workbook", "cache_workbook_rds_rel_path", "cache_status")
missing_cache_cols <- setdiff(required_cache_cols, names(workbook_cache_manifest))
if (length(missing_cache_cols) > 0) stop("workbook_cache_manifest.csv の列が不足しています: ", paste(missing_cache_cols, collapse = ", "), call. = FALSE)

required_sheet_cols <- c("output_workbook", "output_sheet", "cache_workbook_rds_rel_path", "read_status")
missing_sheet_cols <- setdiff(required_sheet_cols, names(sheet_manifest))
if (length(missing_sheet_cols) > 0) stop("sheet_cache_manifest.csv の列が不足しています: ", paste(missing_sheet_cols, collapse = ", "), call. = FALSE)

cache_hit <- match(workbook_manifest$output_workbook, workbook_cache_manifest$output_workbook)
workbook_manifest$cache_workbook_rds_rel_path <- workbook_cache_manifest$cache_workbook_rds_rel_path[cache_hit]
workbook_manifest$cache_status <- workbook_cache_manifest$cache_status[cache_hit]
workbook_manifest$cache_workbook_rds_abs_path <- norm_path(file.path(CACHE_RUN_DIR, workbook_manifest$cache_workbook_rds_rel_path))
workbook_manifest$cache_file_exists <- file.exists(workbook_manifest$cache_workbook_rds_abs_path)

if (length(DEBUG_TARGET_WORKBOOK_AREAS) > 0) {
  workbook_manifest <- workbook_manifest[workbook_manifest$area_name %in% DEBUG_TARGET_WORKBOOK_AREAS, , drop = FALSE]
}
if (!is.null(DEBUG_MAX_WORKBOOKS)) {
  workbook_manifest <- utils::head(workbook_manifest, DEBUG_MAX_WORKBOOKS)
}

sheet_manifest <- sheet_manifest[grepl("^[0-9]{4}-(04|10)$", sheet_manifest$output_sheet), , drop = FALSE]
sheet_manifest <- sheet_manifest[sheet_manifest$output_workbook %in% workbook_manifest$output_workbook, , drop = FALSE]
sheet_manifest <- sheet_manifest[sheet_manifest$read_status == "cached", , drop = FALSE]
sheets_by_workbook <- split(sheet_manifest, sheet_manifest$output_workbook)

write_csv_utf8(workbook_manifest, file.path(audit_dir, "input_workbook_inventory.csv"))
write_csv_utf8(workbook_cache_manifest, file.path(audit_dir, "input_workbook_cache_manifest.csv"))
write_csv_utf8(sheet_manifest, file.path(audit_dir, "input_sheet_cache_manifest.csv"))
if (nrow(AREA_ALIAS_RULES) > 0) write_csv_utf8(AREA_ALIAS_RULES, file.path(audit_dir, "area_name_alias_rules_used.csv"))
if (nrow(AREA_SET_CHANGE_RULES) > 0) write_csv_utf8(AREA_SET_CHANGE_RULES, file.path(audit_dir, "known_area_set_changes_used_pre.csv"))

# 人口系テーブルは処理前に空テーブルとして作成しておく。
# これにより、各append時に DBI::dbListTables() で存在確認する無駄を避ける。
if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) {
  # observed_long は高速運用では空テーブルだけ作る。必要な場合だけ後続でappendする。
  db_ensure_table(db_con, "population_observed_long", empty_df(population_cols))
  db_ensure_table(db_con, "population_long", empty_df(population_cols))
  db_ensure_table(db_con, "excel_control_totals", empty_df(control_total_cols))
}

parse_errors <- list()
block_candidate_rows <- list()
block_rows <- list()
observed_rows <- list()
control_rows <- list()
timing_rows <- list()
workbook_timing_rows <- list()
parse_n <- 0L
block_candidate_n <- 0L
block_n <- 0L
obs_n <- 0L
control_n <- 0L
timing_n <- 0L
workbook_timing_n <- 0L
processed_sheet_n <- 0L
population_long_rows_so_far <- 0L
population_observed_long_rows_so_far <- 0L
excel_control_totals_rows_so_far <- 0L

# DuckDB追記用バッファ。シートごとにappendせず、1ブック分をまとめて書き込む。
obs_db_buffer <- list()
obs_db_buffer_n <- 0L
pop_db_buffer <- list()
pop_db_buffer_n <- 0L
ctl_db_buffer <- list()
ctl_db_buffer_n <- 0L

# partial監査CSV用バッファ。CSV追記も1ブック分をまとめる。
partial_block_candidate_buffer <- list()
partial_block_candidate_buffer_n <- 0L
partial_block_manifest_buffer <- list()
partial_block_manifest_buffer_n <- 0L
partial_timing_buffer <- list()
partial_timing_buffer_n <- 0L

partial_parse_errors_path <- file.path(audit_dir, "parse_errors_partial.csv")
partial_block_candidate_path <- file.path(audit_dir, "block_candidate_manifest_partial.csv")
partial_block_manifest_path <- file.path(audit_dir, "block_manifest_partial.csv")
partial_timing_path <- file.path(audit_dir, "sheet_parse_timing_partial.csv")
partial_workbook_timing_path <- file.path(audit_dir, "workbook_parse_timing_partial.csv")
checkpoint_path <- file.path(audit_dir, "last_processed_checkpoint.json")

workbook_timing_cols <- c(
  "workbook_index", "output_workbook", "sheet_count", "processed_sheet_count",
  "rds_load_elapsed_sec", "parse_elapsed_sec", "duckdb_flush_elapsed_sec", "audit_flush_elapsed_sec", "gc_elapsed_sec", "total_elapsed_sec",
  "population_long_rows_added", "population_observed_long_rows_added", "excel_control_totals_rows_added",
  "status"
)

flush_population_db_buffers <- function() {
  if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) return(invisible(FALSE))
  if (obs_db_buffer_n == 0L && pop_db_buffer_n == 0L && ctl_db_buffer_n == 0L) return(invisible(FALSE))

  ok <- FALSE
  DBI::dbBegin(db_con)
  tryCatch({
    if (isTRUE(WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB) && obs_db_buffer_n > 0L) {
      df_obs <- safe_rbind(obs_db_buffer, population_cols)
      db_append_table_fast(db_con, "population_observed_long", df_obs)
    }
    if (pop_db_buffer_n > 0L) {
      df_pop <- safe_rbind(pop_db_buffer, population_cols)
      db_append_table_fast(db_con, "population_long", df_pop)
    }
    if (ctl_db_buffer_n > 0L) {
      df_ctl <- safe_rbind(ctl_db_buffer, control_total_cols)
      db_append_table_fast(db_con, "excel_control_totals", df_ctl)
    }
    DBI::dbCommit(db_con)
    ok <- TRUE
  }, error = function(e) {
    try(DBI::dbRollback(db_con), silent = TRUE)
    stop(e)
  })

  if (ok) {
    obs_db_buffer <<- list(); obs_db_buffer_n <<- 0L
    pop_db_buffer <<- list(); pop_db_buffer_n <<- 0L
    ctl_db_buffer <<- list(); ctl_db_buffer_n <<- 0L
  }
  invisible(TRUE)
}

flush_partial_audit_buffers <- function() {
  if (!isTRUE(WRITE_PARTIAL_AUDIT)) return(invisible(FALSE))

  if (partial_block_candidate_buffer_n > 0L) {
    df <- safe_rbind(partial_block_candidate_buffer, c(
      block_candidate_cols,
      "dataset_run_id", "yyyy_mm", "source_workbook", "source_sheet", "source_workbook_area", "source_category", "source_subcategory",
      "source_era_dir", "source_admin_area_name", "area_level", "district_name", "is_first_block", "first_block_matches_workbook_area"
    ))
    append_csv_utf8(df, partial_block_candidate_path)
    partial_block_candidate_buffer <<- list(); partial_block_candidate_buffer_n <<- 0L
  }

  if (partial_block_manifest_buffer_n > 0L) {
    df <- safe_rbind(partial_block_manifest_buffer, c(
      block_candidate_cols,
      "dataset_run_id", "yyyy_mm", "source_workbook", "source_sheet", "source_workbook_area", "source_category", "source_subcategory",
      "source_era_dir", "source_admin_area_name", "area_level", "district_name", "is_first_block", "first_block_matches_workbook_area"
    ))
    append_csv_utf8(df, partial_block_manifest_path)
    partial_block_manifest_buffer <<- list(); partial_block_manifest_buffer_n <<- 0L
  }

  if (partial_timing_buffer_n > 0L) {
    df <- safe_rbind(partial_timing_buffer, c(
      "output_workbook", "output_sheet", "rows", "cols", "blocks",
      "rds_load_elapsed_sec", "sheet_get_elapsed_sec", "block_discovery_elapsed_sec",
      "single_age_extract_elapsed_sec", "control_total_extract_elapsed_sec", "total_elapsed_sec"
    ))
    append_csv_utf8(df, partial_timing_path)
    partial_timing_buffer <<- list(); partial_timing_buffer_n <<- 0L
  }

  invisible(TRUE)
}

write_checkpoint(
  checkpoint_path,
  status = "started",
  run_id = run_id,
  started_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  total_workbooks = nrow(workbook_manifest),
  total_sheets = nrow(sheet_manifest)
)

for (i in seq_len(nrow(workbook_manifest))) {
  workbook_total_t0 <- proc.time()[["elapsed"]]
  workbook_parse_elapsed <- 0
  workbook_duckdb_flush_elapsed <- 0
  workbook_audit_flush_elapsed <- 0
  workbook_gc_elapsed <- 0
  workbook_status <- "processing"
  workbook_processed_sheet_before <- processed_sheet_n
  workbook_population_long_before <- population_long_rows_so_far
  workbook_population_observed_before <- population_observed_long_rows_so_far
  workbook_control_totals_before <- excel_control_totals_rows_so_far

  if (i %% PROGRESS_EVERY_WORKBOOKS == 0L || i == 1L || i == nrow(workbook_manifest)) {
    message(sprintf("31工程 ブック処理中: workbook %d / %d", i, nrow(workbook_manifest)))
    log_progress("workbook_start", paste0("workbook_index=", i), paste0("total_workbooks=", nrow(workbook_manifest)))
  }

  wb_row <- workbook_manifest[i, , drop = FALSE]
  output_workbook <- wb_row$output_workbook
  rds_path <- wb_row$cache_workbook_rds_abs_path

  if (!isTRUE(as.logical(wb_row$cache_file_exists)) || is.na(rds_path) || !file.exists(rds_path)) {
    parse_n <- parse_n + 1L
    parse_errors[[parse_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "workbook_cache_not_found", error_message = rds_path, stringsAsFactors = FALSE)
    if (isTRUE(WRITE_PARTIAL_AUDIT)) append_csv_utf8(parse_errors[[parse_n]], partial_parse_errors_path)
    write_checkpoint(checkpoint_path, status = "workbook_cache_not_found", workbook_index = i, output_workbook = output_workbook, rds_path = rds_path, updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
    next
  }

  sm_wb <- sheets_by_workbook[[output_workbook]]
  if (is.null(sm_wb) || nrow(sm_wb) == 0) {
    parse_n <- parse_n + 1L
    parse_errors[[parse_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "no_cached_sheet_manifest_rows", error_message = "sheet_cache_manifest.csv に対象YYYY-MMシートがありません。", stringsAsFactors = FALSE)
    if (isTRUE(WRITE_PARTIAL_AUDIT)) append_csv_utf8(parse_errors[[parse_n]], partial_parse_errors_path)
    write_checkpoint(checkpoint_path, status = "no_cached_sheet_manifest_rows", workbook_index = i, output_workbook = output_workbook, updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
    next
  }
  sm_wb <- sm_wb[order(sm_wb$output_sheet), , drop = FALSE]
  if (!is.null(DEBUG_MAX_SHEETS_PER_WORKBOOK)) sm_wb <- utils::head(sm_wb, DEBUG_MAX_SHEETS_PER_WORKBOOK)

  cache_load_t0 <- proc.time()[["elapsed"]]
  wb_cache <- tryCatch(readRDS(rds_path), error = function(e) e)
  cache_load_elapsed <- proc.time()[["elapsed"]] - cache_load_t0
  if (inherits(wb_cache, "error")) {
    parse_n <- parse_n + 1L
    parse_errors[[parse_n]] <- data.frame(output_workbook = output_workbook, output_sheet = NA_character_, error_type = "workbook_cache_read_failed", error_message = conditionMessage(wb_cache), stringsAsFactors = FALSE)
    if (isTRUE(WRITE_PARTIAL_AUDIT)) append_csv_utf8(parse_errors[[parse_n]], partial_parse_errors_path)
    write_checkpoint(checkpoint_path, status = "workbook_cache_read_failed", workbook_index = i, output_workbook = output_workbook, error_message = conditionMessage(wb_cache), updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
    message(sprintf("  workbook cache read failed: %s | %s", output_workbook, conditionMessage(wb_cache)))
    next
  }

  if (isTRUE(VERBOSE_SHEET_PROGRESS)) {
    message(sprintf("  workbook cache loaded: %s | sheets=%d | elapsed=%.2f sec", output_workbook, nrow(sm_wb), cache_load_elapsed))
  }

  cached_sheets <- wb_cache$sheets
  workbook_parse_t0 <- proc.time()[["elapsed"]]

  for (si in seq_len(nrow(sm_wb))) {
    sh <- sm_wb$output_sheet[si]
    if (isTRUE(VERBOSE_SHEET_PROGRESS)) message(sprintf("  sheet start: workbook=%s | sheet=%s | %d/%d", output_workbook, sh, si, nrow(sm_wb)))
    t0 <- proc.time()[["elapsed"]]

    sheet_get_t0 <- proc.time()[["elapsed"]]
    dat <- cached_sheets[[sh]]
    sheet_get_elapsed <- proc.time()[["elapsed"]] - sheet_get_t0
    if (is.null(dat)) {
      parse_n <- parse_n + 1L
      parse_errors[[parse_n]] <- data.frame(output_workbook = output_workbook, output_sheet = sh, error_type = "sheet_cache_missing", error_message = paste0("RDS内にシートがありません: ", sh), stringsAsFactors = FALSE)
      if (isTRUE(WRITE_PARTIAL_AUDIT)) append_csv_utf8(parse_errors[[parse_n]], partial_parse_errors_path)
      write_checkpoint(checkpoint_path, status = "sheet_cache_missing", workbook_index = i, sheet_index = si, output_workbook = output_workbook, output_sheet = sh, updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
      message(sprintf("  sheet cache missing: workbook=%s | sheet=%s", output_workbook, sh))
      next
    }

    source_rel_path <- if ("source_rel_path" %in% names(sm_wb)) sm_wb$source_rel_path[si] else NA_character_
    src <- parse_source_rel_path(source_rel_path)

    meta <- list(
      output_workbook = output_workbook,
      output_sheet = sh,
      workbook_area = wb_row$area_name,
      output_category = wb_row$output_category,
      output_subcategory = wb_row$output_subcategory,
      yyyy_mm = parse_yyyy_mm(sh),
      source_era_dir = src$source_era_dir,
      source_admin_area_name = src$source_admin_area_name
    )

    block_discovery_t0 <- proc.time()[["elapsed"]]
    blocks_all <- discover_blocks_all(dat, workbook_area = wb_row$area_name, sheet_name = sh, source_workbook = output_workbook)
    if (nrow(blocks_all) > 0) {
      blocks_all$dataset_run_id <- run_id
      blocks_all$yyyy_mm <- sh
      blocks_all$source_workbook <- output_workbook
      blocks_all$source_sheet <- sh
      blocks_all$source_workbook_area <- wb_row$area_name
      blocks_all$source_category <- wb_row$output_category
      blocks_all$source_subcategory <- wb_row$output_subcategory
      blocks_all$source_era_dir <- src$source_era_dir
      blocks_all$source_admin_area_name <- src$source_admin_area_name
      blocks_all$area_level <- vapply(blocks_all$area_name, classify_area_level, character(1), workbook_area = wb_row$area_name, output_category = wb_row$output_category)
      blocks_all$district_name <- mapply(get_district_name, blocks_all$area_name, blocks_all$area_level, MoreArgs = list(workbook_area = wb_row$area_name), USE.NAMES = FALSE)
      blocks_all$is_first_block <- as.character(seq_len(nrow(blocks_all)) == 1L)
      blocks_all$first_block_matches_workbook_area <- as.character(if (nrow(blocks_all) > 0) same_area_for_header(blocks_all$area_name[1], wb_row$area_name) else FALSE)
      blocks_all <- apply_known_suppression_role_reversals(blocks_all)
    }
    block_discovery_elapsed <- proc.time()[["elapsed"]] - block_discovery_t0

    block_candidate_n <- block_candidate_n + 1L
    block_candidate_rows[[block_candidate_n]] <- blocks_all
    if (isTRUE(WRITE_PARTIAL_AUDIT) && nrow(blocks_all) > 0) {
      partial_block_candidate_buffer_n <- partial_block_candidate_buffer_n + 1L
      partial_block_candidate_buffer[[partial_block_candidate_buffer_n]] <- blocks_all
    }

    blocks <- blocks_all[blocks_all$block_status == "parsed", , drop = FALSE]
    if (nrow(blocks) == 0) {
      parse_n <- parse_n + 1L
      parse_errors[[parse_n]] <- data.frame(output_workbook = output_workbook, output_sheet = sh, error_type = "no_blocks_found", error_message = "45行ブロックのヘッダーを検出できません。", stringsAsFactors = FALSE)
      if (isTRUE(WRITE_PARTIAL_AUDIT)) append_csv_utf8(parse_errors[[parse_n]], partial_parse_errors_path)
      write_checkpoint(checkpoint_path, status = "no_blocks_found", workbook_index = i, sheet_index = si, output_workbook = output_workbook, output_sheet = sh, updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
      next
    }

    block_n <- block_n + 1L
    block_rows[[block_n]] <- blocks
    if (isTRUE(WRITE_PARTIAL_AUDIT) && nrow(blocks) > 0) {
      partial_block_manifest_buffer_n <- partial_block_manifest_buffer_n + 1L
      partial_block_manifest_buffer[[partial_block_manifest_buffer_n]] <- blocks
    }

    single_age_extract_t0 <- proc.time()[["elapsed"]]
    obs <- extract_single_age_rows(dat, blocks, meta, run_id)
    single_age_extract_elapsed <- proc.time()[["elapsed"]] - single_age_extract_t0
    obs_canonical <- obs[obs$is_canonical == "TRUE", , drop = FALSE]

    if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) {
      if (isTRUE(WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB)) {
        obs_db_buffer_n <- obs_db_buffer_n + 1L
        obs_db_buffer[[obs_db_buffer_n]] <- obs
        population_observed_long_rows_so_far <- population_observed_long_rows_so_far + nrow(obs)
      }
      pop_db_buffer_n <- pop_db_buffer_n + 1L
      pop_db_buffer[[pop_db_buffer_n]] <- obs_canonical
      population_long_rows_so_far <- population_long_rows_so_far + nrow(obs_canonical)
      if (isTRUE(EXPORT_LARGE_CSV)) {
        if (isTRUE(WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB)) append_csv_utf8(obs, file.path(exports_dir, "population_observed_long.csv"))
        append_csv_utf8(obs_canonical, file.path(exports_dir, "population_long.csv"))
      }
    }
    if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) || isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
      obs_n <- obs_n + 1L
      observed_rows[[obs_n]] <- obs
    }

    control_total_extract_t0 <- proc.time()[["elapsed"]]
    ctl <- extract_excel_control_totals(dat, blocks, meta, run_id)
    control_total_extract_elapsed <- proc.time()[["elapsed"]] - control_total_extract_t0
    if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) {
      if (nrow(ctl) > 0) {
        ctl_db_buffer_n <- ctl_db_buffer_n + 1L
        ctl_db_buffer[[ctl_db_buffer_n]] <- ctl
        excel_control_totals_rows_so_far <- excel_control_totals_rows_so_far + nrow(ctl)
      }
      if (isTRUE(EXPORT_LARGE_CSV)) append_csv_utf8(ctl, file.path(exports_dir, "excel_control_totals.csv"))
    }
    if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) || isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
      control_n <- control_n + 1L
      control_rows[[control_n]] <- ctl
    }

    timing_n <- timing_n + 1L
    timing_rows[[timing_n]] <- data.frame(
      output_workbook = output_workbook,
      output_sheet = sh,
      rows = as.character(nrow(dat)),
      cols = as.character(ncol(dat)),
      blocks = as.character(nrow(blocks)),
      rds_load_elapsed_sec = as.character(cache_load_elapsed),
      sheet_get_elapsed_sec = as.character(sheet_get_elapsed),
      block_discovery_elapsed_sec = as.character(block_discovery_elapsed),
      single_age_extract_elapsed_sec = as.character(single_age_extract_elapsed),
      control_total_extract_elapsed_sec = as.character(control_total_extract_elapsed),
      total_elapsed_sec = as.character(proc.time()[["elapsed"]] - t0),
      stringsAsFactors = FALSE
    )
    processed_sheet_n <- processed_sheet_n + 1L
    if (isTRUE(WRITE_PARTIAL_AUDIT)) {
      partial_timing_buffer_n <- partial_timing_buffer_n + 1L
      partial_timing_buffer[[partial_timing_buffer_n]] <- timing_rows[[timing_n]]
    }

    # DuckDB追記・partial監査CSV追記は、シート単位ではなくブック処理完了時にまとめて行う。
    # 10シート/10ブック分を溜めると、途中で巨大なrbind/writeが発生し、処理時間が極端に偏るため。
    if (isTRUE(VERBOSE_SHEET_PROGRESS)) {
      message(sprintf("  sheet done : workbook=%s | sheet=%s | rows=%d | blocks=%d | get=%.2f sec | block=%.2f sec | single=%.2f sec | control=%.2f sec | total=%.2f sec",
                      output_workbook, sh, nrow(dat), nrow(blocks), sheet_get_elapsed, block_discovery_elapsed, single_age_extract_elapsed, control_total_extract_elapsed, proc.time()[["elapsed"]] - t0))
    }
    rm(dat, blocks_all, blocks, obs, obs_canonical, ctl)
  }

  workbook_parse_elapsed <- proc.time()[["elapsed"]] - workbook_parse_t0

  # RDSキャッシュ本体はDuckDB/CSV flush前に解放しておく。
  rm(wb_cache, cached_sheets)

  if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) && i %% POPULATION_DB_FLUSH_EVERY_WORKBOOKS == 0L) {
    duckdb_flush_t0 <- proc.time()[["elapsed"]]
    flush_population_db_buffers()
    workbook_duckdb_flush_elapsed <- proc.time()[["elapsed"]] - duckdb_flush_t0
  }

  if (isTRUE(WRITE_PARTIAL_AUDIT) && i %% PARTIAL_AUDIT_FLUSH_EVERY_WORKBOOKS == 0L) {
    audit_flush_t0 <- proc.time()[["elapsed"]]
    flush_partial_audit_buffers()
    workbook_audit_flush_elapsed <- proc.time()[["elapsed"]] - audit_flush_t0
  }

  if (!is.null(GC_EVERY_WORKBOOKS) && GC_EVERY_WORKBOOKS > 0L && i %% GC_EVERY_WORKBOOKS == 0L) {
    gc_t0 <- proc.time()[["elapsed"]]
    invisible(gc(FALSE))
    workbook_gc_elapsed <- proc.time()[["elapsed"]] - gc_t0
  }

  workbook_status <- "completed"
  workbook_timing_n <- workbook_timing_n + 1L
  workbook_timing_rows[[workbook_timing_n]] <- data.frame(
    workbook_index = as.character(i),
    output_workbook = output_workbook,
    sheet_count = as.character(nrow(sm_wb)),
    processed_sheet_count = as.character(processed_sheet_n - workbook_processed_sheet_before),
    rds_load_elapsed_sec = as.character(cache_load_elapsed),
    parse_elapsed_sec = as.character(workbook_parse_elapsed),
    duckdb_flush_elapsed_sec = as.character(workbook_duckdb_flush_elapsed),
    audit_flush_elapsed_sec = as.character(workbook_audit_flush_elapsed),
    gc_elapsed_sec = as.character(workbook_gc_elapsed),
    total_elapsed_sec = as.character(proc.time()[["elapsed"]] - workbook_total_t0),
    population_long_rows_added = as.character(population_long_rows_so_far - workbook_population_long_before),
    population_observed_long_rows_added = as.character(population_observed_long_rows_so_far - workbook_population_observed_before),
    excel_control_totals_rows_added = as.character(excel_control_totals_rows_so_far - workbook_control_totals_before),
    status = workbook_status,
    stringsAsFactors = FALSE
  )
  if (isTRUE(WRITE_PARTIAL_AUDIT)) {
    append_csv_utf8(workbook_timing_rows[[workbook_timing_n]], partial_workbook_timing_path)
  }

  write_checkpoint(
    checkpoint_path,
    status = "processing",
    workbook_index = i,
    output_workbook = output_workbook,
    processed_sheets = processed_sheet_n,
    population_long_rows = if (isTRUE(CHECKPOINT_USE_DB_COUNT_QUERY)) db_table_nrows(db_con, "population_long") else population_long_rows_so_far,
    population_observed_long_rows = if (isTRUE(CHECKPOINT_USE_DB_COUNT_QUERY)) db_table_nrows(db_con, "population_observed_long") else population_observed_long_rows_so_far,
    updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  )

  message(sprintf(
    "  workbook done: %s | sheets=%d | parse=%.2f sec | duckdb=%.2f sec | audit=%.2f sec | gc=%.2f sec | total=%.2f sec",
    output_workbook,
    nrow(sm_wb),
    workbook_parse_elapsed,
    workbook_duckdb_flush_elapsed,
    workbook_audit_flush_elapsed,
    workbook_gc_elapsed,
    proc.time()[["elapsed"]] - workbook_total_t0
  ))
  log_progress(
    "workbook_done",
    paste0("workbook_index=", i),
    paste0("total_workbooks=", nrow(workbook_manifest)),
    paste0("output_workbook=", output_workbook),
    paste0("sheets=", nrow(sm_wb)),
    paste0("population_long_rows_so_far=", population_long_rows_so_far),
    paste0("excel_control_totals_rows_so_far=", excel_control_totals_rows_so_far),
    paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - workbook_total_t0, 2))
  )
}

log_progress("workbook_loop_done", paste0("processed_workbooks=", nrow(workbook_manifest)), paste0("processed_sheets=", processed_sheet_n))

# 最後に残ったDuckDBバッファとpartial監査バッファを必ず吐き切る。
# 通常は1ブックごとに吐き切っているため、ここでは未処理分だけが対象になる。
log_progress("final_buffer_flush_start")
.final_flush_t0 <- proc.time()[["elapsed"]]
flush_population_db_buffers()
flush_partial_audit_buffers()
log_progress("final_buffer_flush_done", paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - .final_flush_t0, 1)))

parse_error_cols <- c("output_workbook", "output_sheet", "error_type", "error_message")
parse_errors_df <- safe_rbind(parse_errors, parse_error_cols)
block_candidate_manifest <- safe_rbind(block_candidate_rows, c(
  block_candidate_cols,
  "dataset_run_id", "yyyy_mm", "source_workbook", "source_sheet", "source_workbook_area", "source_category", "source_subcategory",
  "source_era_dir", "source_admin_area_name", "area_level", "district_name", "is_first_block", "first_block_matches_workbook_area"
))
block_manifest <- safe_rbind(block_rows, c(
  block_candidate_cols,
  "dataset_run_id", "yyyy_mm", "source_workbook", "source_sheet", "source_workbook_area", "source_category", "source_subcategory",
  "source_era_dir", "source_admin_area_name", "area_level", "district_name", "is_first_block", "first_block_matches_workbook_area"
))
if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) {
  db_ensure_table(db_con, "population_observed_long", empty_df(population_cols))
  db_ensure_table(db_con, "population_long", empty_df(population_cols))
  db_ensure_table(db_con, "excel_control_totals", empty_df(control_total_cols))
}

population_observed_long <- if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) || isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
  safe_rbind(observed_rows, population_cols)
} else {
  empty_df(population_cols)
}
excel_control_totals <- if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) || isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
  safe_rbind(control_rows, control_total_cols)
} else {
  empty_df(control_total_cols)
}
sheet_parse_timing <- safe_rbind(timing_rows, c("output_workbook", "output_sheet", "rows", "cols", "blocks", "rds_load_elapsed_sec", "sheet_get_elapsed_sec", "block_discovery_elapsed_sec", "single_age_extract_elapsed_sec", "control_total_extract_elapsed_sec", "total_elapsed_sec"))
workbook_parse_timing <- safe_rbind(workbook_timing_rows, workbook_timing_cols)
known_population_cell_corrections_applied <- safe_rbind(known_population_cell_correction_rows, known_population_cell_corrections_applied_cols)
known_suppression_role_reversals_applied <- safe_rbind(known_suppression_role_reversal_rows, known_suppression_role_reversals_applied_cols)

population_long <- if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) || isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
  population_observed_long[population_observed_long$is_canonical == "TRUE", , drop = FALSE]
} else {
  empty_df(population_cols)
}

population_long_row_count <- if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) db_table_nrows(db_con, "population_long") else nrow(population_long)
population_observed_long_row_count <- if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) db_table_nrows(db_con, "population_observed_long") else nrow(population_observed_long)
excel_control_totals_row_count <- if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) db_table_nrows(db_con, "excel_control_totals") else nrow(excel_control_totals)

log_progress(
  "population_tables_ready",
  paste0("population_long_rows=", population_long_row_count),
  paste0("population_observed_long_rows=", population_observed_long_row_count),
  paste0("excel_control_totals_rows=", excel_control_totals_row_count)
)

write_checkpoint(
  checkpoint_path,
  status = "extraction_finished",
  run_id = run_id,
  processed_sheets = processed_sheet_n,
  population_long_rows = population_long_row_count,
  population_observed_long_rows = population_observed_long_row_count,
  excel_control_totals_rows = excel_control_totals_row_count,
  updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
)

area_master <- if (nrow(block_manifest) == 0) empty_df(c(
  "area_name", "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_compare_key", "area_level", "district_name", "source_workbook_area", "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name", "suppression_role", "suppression_group_id"
)) else unique(block_manifest[, c(
  "area_name", "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_compare_key", "area_level", "district_name", "source_workbook_area", "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name", "suppression_role", "suppression_group_id"
), drop = FALSE])

# 監査
message("監査設定: RUN_SINGLE_AGE_SEX_SUM_CHECK=", RUN_SINGLE_AGE_SEX_SUM_CHECK, " / RUN_CONTROL_TOTAL_CHECK=", RUN_CONTROL_TOTAL_CHECK, " / RUN_SUPPRESSION_AUDIT=", RUN_SUPPRESSION_AUDIT, " / RUN_AREA_AUDIT=", RUN_AREA_AUDIT)

if (isTRUE(RUN_INVALID_POPULATION_VALUE_CHECK)) {
  if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) && !isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
    invalid_population_long <- db_read_invalid_population(db_con, "population_long", empty_df(population_cols))
    invalid_population_observed <- if (isTRUE(WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB)) db_read_invalid_population(db_con, "population_observed_long", empty_df(population_cols)) else empty_df(c("table_name", population_cols, "issue"))
    invalid_control_totals <- db_read_invalid_population(db_con, "excel_control_totals", empty_df(control_total_cols))
  } else {
    invalid_population_long <- find_invalid_population(population_long, "population_long")
    invalid_population_observed <- find_invalid_population(population_observed_long, "population_observed_long")
    invalid_control_totals <- find_invalid_population(excel_control_totals, "excel_control_totals")
  }
} else {
  invalid_population_long <- empty_df(c("table_name", population_cols, "issue"))
  invalid_population_observed <- empty_df(c("table_name", population_cols, "issue"))
  invalid_control_totals <- empty_df(c("table_name", control_total_cols, "issue"))
}

duplicate_population_keys <- if (isTRUE(RUN_DUPLICATE_POPULATION_KEY_CHECK)) {
  if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) && !isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) db_read_duplicate_population_keys(db_con) else find_duplicate_keys(population_long)
} else {
  empty_df(c("yyyy_mm", "source_era_dir", "source_admin_area_name", "area_name", "area_level", "district_name", "sex", "age", "n"))
}
invalid_population_values <- safe_rbind_union(list(invalid_population_long, invalid_population_observed, invalid_control_totals))

unknown_area_levels <- if (nrow(block_manifest) == 0) block_manifest else block_manifest[!is.na(block_manifest$area_level) & block_manifest$area_level == "unknown", , drop = FALSE]
block_header_mismatches <- if (nrow(block_manifest) == 0) block_manifest else block_manifest[
  !is.na(block_manifest$is_first_block) &
    block_manifest$is_first_block == "TRUE" &
    !is.na(block_manifest$first_block_matches_workbook_area) &
    block_manifest$first_block_matches_workbook_area != "TRUE",
  , drop = FALSE
]
empty_block_between_parsed_blocks <- if (nrow(block_candidate_manifest) == 0) block_candidate_manifest else block_candidate_manifest[
  !is.na(block_candidate_manifest$warning) &
    block_candidate_manifest$warning == "empty_block_between_parsed_blocks",
  , drop = FALSE
]

# 重い整合性検証
# v1.5:
#   STREAM_POPULATION_TABLES_TO_DUCKDB=TRUE かつ KEEP_POPULATION_TABLES_IN_MEMORY=FALSE の場合、
#   population_observed_long / excel_control_totals を dbReadTable() でRへ全量読み戻さない。
#   canonical行だけを保持する population_long と excel_control_totals をDuckDB SQLで照合する。
#   非STREAM運用・メモリ保持運用では、従来のR関数をそのまま使う。
log_progress(
  "validation_start",
  paste0("RUN_SINGLE_AGE_SEX_SUM_CHECK=", RUN_SINGLE_AGE_SEX_SUM_CHECK),
  paste0("RUN_CONTROL_TOTAL_CHECK=", RUN_CONTROL_TOTAL_CHECK),
  paste0("RETURN_ONLY_VALIDATION_MISMATCHES=", RETURN_ONLY_VALIDATION_MISMATCHES),
  paste0("STREAM_POPULATION_TABLES_TO_DUCKDB=", STREAM_POPULATION_TABLES_TO_DUCKDB),
  paste0("KEEP_POPULATION_TABLES_IN_MEMORY=", KEEP_POPULATION_TABLES_IN_MEMORY)
)

log_progress("single_age_sex_sum_check_start")
.single_age_t0 <- proc.time()[["elapsed"]]
single_age_sex_sum_check <- if (isTRUE(RUN_SINGLE_AGE_SEX_SUM_CHECK)) {
  if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) && !isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
    check_single_age_sex_sum_db(db_con, "population_long", only_mismatches = RETURN_ONLY_VALIDATION_MISMATCHES)
  } else {
    check_single_age_sex_sum(population_observed_long)
  }
} else {
  check_single_age_sex_sum(empty_df(population_cols))
}
single_age_sex_sum_mismatches <- if (nrow(single_age_sex_sum_check) == 0) single_age_sex_sum_check else single_age_sex_sum_check[
  !is.na(single_age_sex_sum_check$status) & single_age_sex_sum_check$status == "NG",
  , drop = FALSE
]
log_progress(
  "single_age_sex_sum_check_done",
  paste0("rows=", nrow(single_age_sex_sum_check)),
  paste0("mismatches=", nrow(single_age_sex_sum_mismatches)),
  paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - .single_age_t0, 1))
)

log_progress("control_total_check_start")
.control_total_t0 <- proc.time()[["elapsed"]]
control_total_check <- if (isTRUE(RUN_CONTROL_TOTAL_CHECK)) {
  if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) && !isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
    check_control_totals_db(db_con, "population_long", "excel_control_totals", only_mismatches = RETURN_ONLY_VALIDATION_MISMATCHES)
  } else {
    check_control_totals(population_observed_long, excel_control_totals)
  }
} else {
  check_control_totals(empty_df(population_cols), empty_df(control_total_cols))
}
control_total_mismatches <- if (nrow(control_total_check) == 0) control_total_check else control_total_check[
  !is.na(control_total_check$status) & control_total_check$status == "NG",
  , drop = FALSE
]
log_progress(
  "control_total_check_done",
  paste0("rows=", nrow(control_total_check)),
  paste0("mismatches=", nrow(control_total_mismatches)),
  paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - .control_total_t0, 1))
)

log_progress("validation_done")


if (isTRUE(RUN_SUPPRESSION_AUDIT)) {
  suppression_area_links <- build_suppression_links(block_manifest)
  suppression_link_warnings <- if (nrow(suppression_area_links) == 0) suppression_area_links else suppression_area_links[
    !is.na(suppression_area_links$link_status) & suppression_area_links$link_status != "paired",
    , drop = FALSE
  ]
  suppression_link_warnings <- filter_known_admin_suppression_issues(suppression_link_warnings)
  if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB) && !isTRUE(KEEP_POPULATION_TABLES_IN_MEMORY)) {
    suppression_value_table <- if (isTRUE(WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB)) "population_observed_long" else "population_long"
    suppressed_marked_non_x_values <- db_read_population_subset(db_con, suppression_value_table, "suppression_role = 'suppressed_source' AND population_status <> 'suppressed_x'", empty_df(population_cols))
    receiver_marked_suppressed_x_values <- db_read_population_subset(db_con, suppression_value_table, "suppression_role = 'aggregation_receiver' AND population_status = 'suppressed_x'", empty_df(population_cols))
  } else {
    suppressed_marked_non_x_values <- if (nrow(population_observed_long) == 0) population_observed_long else population_observed_long[
      !is.na(population_observed_long$suppression_role) &
        population_observed_long$suppression_role == "suppressed_source" &
        !is.na(population_observed_long$population_status) &
        population_observed_long$population_status != "suppressed_x",
      , drop = FALSE
    ]
    receiver_marked_suppressed_x_values <- if (nrow(population_observed_long) == 0) population_observed_long else population_observed_long[
      !is.na(population_observed_long$suppression_role) &
        population_observed_long$suppression_role == "aggregation_receiver" &
        !is.na(population_observed_long$population_status) &
        population_observed_long$population_status == "suppressed_x",
      , drop = FALSE
    ]
  }
  suppressed_marked_non_x_values <- filter_known_admin_suppression_issues(suppressed_marked_non_x_values)
  receiver_marked_suppressed_x_values <- filter_known_admin_suppression_issues(receiver_marked_suppressed_x_values)
  unknown_suppression_marker <- if (nrow(block_manifest) == 0) block_manifest else block_manifest[!is.na(block_manifest$suppression_marker) & !(block_manifest$suppression_marker %in% c("*", "@")), , drop = FALSE]
} else {
  suppression_area_links <- build_suppression_links(block_manifest[0, , drop = FALSE])
  suppression_link_warnings <- suppression_area_links
  suppressed_marked_non_x_values <- population_observed_long[0, , drop = FALSE]
  receiver_marked_suppressed_x_values <- population_observed_long[0, , drop = FALSE]
  unknown_suppression_marker <- block_manifest[0, , drop = FALSE]
}

if (isTRUE(RUN_AREA_AUDIT)) {
  area_audits <- build_area_audits(block_manifest, block_candidate_manifest)
} else {
  area_audits <- build_area_audits(block_manifest[0, , drop = FALSE], block_candidate_manifest[0, , drop = FALSE])
}
block_count_by_sheet <- area_audits$block_count_by_sheet
area_presence_by_sheet <- area_audits$area_presence_by_sheet
area_set_changes <- area_audits$area_set_changes
area_set_changes_classified <- classify_area_set_changes(area_set_changes, AREA_SET_CHANGE_RULES)
area_set_changes_unclassified <- if (nrow(area_set_changes_classified) == 0) area_set_changes_classified else area_set_changes_classified[area_set_changes_classified$is_classified != "TRUE", , drop = FALSE]
area_set_changes_review_template <- make_area_set_change_review_template(area_set_changes_unclassified)
area_order_changes <- area_audits$area_order_changes
area_name_variants_by_key <- area_audits$area_name_variants_by_key

# 秘匿処理は必ずmessageに残す。
if (nrow(suppression_area_links) > 0) {
  message("============================================================")
  message("秘匿措置を検出しました")
  message("秘匿グループ数: ", nrow(suppression_area_links))
  message("秘匿側エリア数合計: ", sum(as.integer(suppression_area_links$n_suppressed_sources), na.rm = TRUE))
  message("合算先エリア数合計: ", sum(as.integer(suppression_area_links$n_receivers), na.rm = TRUE))
  show_n <- if (is.finite(SUPPRESSION_MESSAGE_MAX)) min(nrow(suppression_area_links), SUPPRESSION_MESSAGE_MAX) else nrow(suppression_area_links)
  show_n <- as.integer(show_n)
  for (mi in seq_len(show_n)) {
    message(sprintf(
      "秘匿 %s %s group=%s | 秘匿側=%s | 合算先=%s | status=%s",
      suppression_area_links$source_workbook[mi],
      suppression_area_links$source_sheet[mi],
      suppression_area_links$suppression_group_id[mi],
      suppression_area_links$suppressed_area_names[mi],
      suppression_area_links$receiver_area_names[mi],
      suppression_area_links$link_status[mi]
    ))
  }
  if (show_n < nrow(suppression_area_links)) {
    message(sprintf("秘匿message表示は先頭%d件までです。全件は audit/suppression_area_links.csv を確認してください。", show_n))
  }
  message("============================================================")
} else {
  message("秘匿措置: 検出なし")
}

# CSV出力
log_progress("audit_write_start")
.audit_write_t0 <- proc.time()[["elapsed"]]
write_csv_utf8(parse_errors_df, file.path(audit_dir, "parse_errors.csv"))
write_csv_utf8(block_candidate_manifest, file.path(audit_dir, "block_candidate_manifest.csv"))
write_csv_utf8(block_manifest, file.path(audit_dir, "block_manifest.csv"))
write_csv_utf8(block_count_by_sheet, file.path(audit_dir, "block_count_by_sheet.csv"))
write_csv_utf8(area_presence_by_sheet, file.path(audit_dir, "area_presence_by_sheet.csv"))
write_csv_utf8(area_set_changes, file.path(audit_dir, "area_set_changes.csv"))
write_csv_utf8(AREA_SET_CHANGE_RULES, file.path(audit_dir, "known_area_set_changes_used.csv"))
write_csv_utf8(area_set_changes_classified, file.path(audit_dir, "area_set_changes_classified.csv"))
write_csv_utf8(area_set_changes_unclassified, file.path(audit_dir, "area_set_changes_unclassified.csv"))
write_csv_utf8(area_set_changes_review_template, file.path(audit_dir, "area_set_changes_review_template.csv"))
write_csv_utf8(area_order_changes, file.path(audit_dir, "area_order_changes.csv"))
write_csv_utf8(area_name_variants_by_key, file.path(audit_dir, "area_name_variants_by_key.csv"))
write_csv_utf8(empty_block_between_parsed_blocks, file.path(audit_dir, "empty_block_between_parsed_blocks.csv"))
write_csv_utf8(unknown_area_levels, file.path(audit_dir, "unknown_area_levels.csv"))
write_csv_utf8(block_header_mismatches, file.path(audit_dir, "block_header_mismatches.csv"))
write_csv_utf8(duplicate_population_keys, file.path(audit_dir, "duplicate_population_keys.csv"))
write_csv_utf8(invalid_population_values, file.path(audit_dir, "invalid_population_values.csv"))
if (!isTRUE(RETURN_ONLY_VALIDATION_MISMATCHES)) {
  write_csv_utf8(single_age_sex_sum_check, file.path(audit_dir, "single_age_sex_sum_check.csv"))
  write_csv_utf8(control_total_check, file.path(audit_dir, "control_total_check.csv"))
}
write_csv_utf8(single_age_sex_sum_mismatches, file.path(audit_dir, "single_age_sex_sum_mismatches.csv"))
write_csv_utf8(control_total_mismatches, file.path(audit_dir, "control_total_mismatches.csv"))
write_csv_utf8(suppression_area_links, file.path(audit_dir, "suppression_area_links.csv"))
write_csv_utf8(suppression_link_warnings, file.path(audit_dir, "suppression_link_warnings.csv"))
write_csv_utf8(suppressed_marked_non_x_values, file.path(audit_dir, "suppressed_marked_non_x_values.csv"))
write_csv_utf8(receiver_marked_suppressed_x_values, file.path(audit_dir, "receiver_marked_suppressed_x_values.csv"))
write_csv_utf8(unknown_suppression_marker, file.path(audit_dir, "unknown_suppression_marker.csv"))
write_csv_utf8(KNOWN_ADMIN_SUPPRESSION_ISSUES, file.path(audit_dir, "known_admin_suppression_issues.csv"))
write_csv_utf8(KNOWN_SUPPRESSION_ROLE_REVERSALS, file.path(audit_dir, "known_suppression_role_reversals.csv"))
write_csv_utf8(known_suppression_role_reversals_applied, file.path(audit_dir, "known_suppression_role_reversals_applied.csv"))
write_csv_utf8(KNOWN_POPULATION_CELL_CORRECTIONS, file.path(audit_dir, "known_population_cell_corrections.csv"))
write_csv_utf8(known_population_cell_corrections_applied, file.path(audit_dir, "known_population_cell_corrections_applied.csv"))
write_csv_utf8(KNOWN_EXTRA_ROW_AFTER_FIRST_HEADER_SHEETS, file.path(audit_dir, "known_structure_exceptions.csv"))
write_csv_utf8(sheet_parse_timing, file.path(audit_dir, "sheet_parse_timing.csv"))
write_csv_utf8(workbook_parse_timing, file.path(audit_dir, "workbook_parse_timing.csv"))
log_progress("audit_write_core_done", paste0("elapsed_sec=", round(proc.time()[["elapsed"]] - .audit_write_t0, 1)))

if (isTRUE(EXPORT_LARGE_CSV) && !isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) {
  write_csv_utf8(population_long, file.path(exports_dir, "population_long.csv"))
  write_csv_utf8(population_observed_long, file.path(exports_dir, "population_observed_long.csv"))
  write_csv_utf8(excel_control_totals, file.path(exports_dir, "excel_control_totals.csv"))
}
write_csv_utf8(area_master, file.path(exports_dir, "area_master.csv"))

# エイリアスルール雛形。
# area_name_variants_by_key.csv を確認し、必要なものだけ
# metadata/area_name_alias_rules.csv へ転記する。
#
# 重要:
#   area_name_variants_by_key.csv は area_compare_key + area_level 単位で作成している。
#   そのため、テンプレート側にも area_level を残す。
#   これにより、「中瀬地区」(district) と「中瀬」(aza) のような
#   階層違いの同名地域を、エイリアス候補として誤処理しにくくなる。
alias_template_cols <- c(
  "raw_area_name",
  "area_level",
  "area_compare_key",
  "canonical_area_name",
  "note"
)

alias_template <- if (nrow(area_name_variants_by_key) == 0) {
  empty_df(alias_template_cols)
} else {
  alias_rows <- list()
  alias_n <- 0L
  
  for (ii in seq_len(nrow(area_name_variants_by_key))) {
    names_i <- unlist(strsplit(area_name_variants_by_key$observed_area_names[ii], " \\| "))
    names_i <- trimws(names_i)
    names_i <- names_i[names_i != ""]
    
    for (nm in names_i) {
      alias_n <- alias_n + 1L
      alias_rows[[alias_n]] <- data.frame(
        raw_area_name = nm,
        area_level = area_name_variants_by_key$area_level[ii],
        area_compare_key = area_name_variants_by_key$area_compare_key[ii],
        canonical_area_name = "",
        note = "area_name_variants_by_key.csvを確認して手動入力。area_levelが異なるものは原則alias化しない。",
        stringsAsFactors = FALSE
      )
    }
  }
  
  tmp <- safe_rbind(alias_rows, alias_template_cols)
  
  # 同じ地域名でも district / aza が違えば別物として残す。
  # raw_area_name だけで重複除去しない。
  dup_key <- paste(tmp$raw_area_name, tmp$area_level, tmp$area_compare_key, sep = "\r")
  tmp <- tmp[!duplicated(dup_key), , drop = FALSE]
  
  tmp
}

write_csv_utf8(alias_template, file.path(audit_dir, "area_name_alias_rule_template.csv"))
# STOP判定
if (STOP_IF_PARSE_ERRORS && nrow(parse_errors_df) > 0) stop("31工程: parse_errors.csv に記録される読み取り・解析エラーが発生しました。", call. = FALSE)
if (STOP_IF_NO_OUTPUT_ROWS && population_long_row_count == 0) stop("31工程: population_long が0行です。抽出条件または20工程出力を確認してください。", call. = FALSE)
if (STOP_IF_DUPLICATE_POPULATION_KEYS && nrow(duplicate_population_keys) > 0) stop("31工程: duplicate_population_keys.csv に重複キーがあります。", call. = FALSE)
if (STOP_IF_INVALID_POPULATION_VALUES && nrow(invalid_population_values) > 0) stop("31工程: invalid_population_values.csv に人口値異常があります。x は秘匿として許容されますが、欠損・非数値・負数は止めます。", call. = FALSE)
if (STOP_IF_UNKNOWN_AREA_LEVEL && nrow(unknown_area_levels) > 0) stop("31工程: unknown_area_levels.csv に階層不明の地域があります。", call. = FALSE)
if (STOP_IF_BLOCK_HEADER_MISMATCH && nrow(block_header_mismatches) > 0) stop("31工程: block_header_mismatches.csv にブック名と先頭ブロック名の不一致があります。", call. = FALSE)
if (STOP_IF_EMPTY_BLOCK_BETWEEN_PARSED_BLOCKS && nrow(empty_block_between_parsed_blocks) > 0) stop("31工程: empty_block_between_parsed_blocks.csv にparsedブロック間の空ブロックがあります。表構造崩れの可能性があります。", call. = FALSE)
if (STOP_IF_SINGLE_AGE_SEX_SUM_MISMATCH && nrow(single_age_sex_sum_mismatches) > 0) stop("31工程: single_age_sex_sum_mismatches.csv に単歳 total と male+female の不一致があります。x秘匿行はSKIPPED扱いです。", call. = FALSE)
if (STOP_IF_CONTROL_TOTAL_MISMATCH && nrow(control_total_mismatches) > 0) stop("31工程: control_total_mismatches.csv に単歳合算とExcel統制合計の不一致があります。x秘匿を含むものはSKIPPED扱いです。", call. = FALSE)

if (STOP_IF_SUPPRESSION_LINK_BROKEN && nrow(suppression_link_warnings) > 0) stop("31工程: suppression_link_warnings.csv に秘匿リンクの確認事項があります。", call. = FALSE)
if (STOP_IF_SUPPRESSED_MARKED_AREA_HAS_NON_X_VALUES && nrow(suppressed_marked_non_x_values) > 0) stop("31工程: *番号の秘匿側エリアにx以外の人口値があります。suppressed_marked_non_x_values.csv を確認してください。", call. = FALSE)
if (STOP_IF_RECEIVER_MARKED_AREA_HAS_SUPPRESSED_X && nrow(receiver_marked_suppressed_x_values) > 0) stop("31工程: @番号の合算先エリアにx値があります。receiver_marked_suppressed_x_values.csv を確認してください。", call. = FALSE)
if (STOP_IF_UNKNOWN_SUPPRESSION_MARKER && nrow(unknown_suppression_marker) > 0) stop("31工程: unknown_suppression_marker.csv に想定外の秘匿マーカーがあります。", call. = FALSE)
if (STOP_IF_AREA_SET_CHANGED && nrow(area_set_changes) > 0) stop("31工程: area_set_changes.csv に最新シート基準との地域集合差分があります。", call. = FALSE)
if (STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES && nrow(area_set_changes_unclassified) > 0) stop("31工程: area_set_changes_unclassified.csv に未分類の町字集合差分があります。metadata/known_area_set_changes.csv へ既知変遷として登録してください。", call. = FALSE)
if (STOP_IF_AREA_ORDER_CHANGED && nrow(area_order_changes) > 0) stop("31工程: area_order_changes.csv に地域並び順の変化があります。", call. = FALSE)

# DuckDB最終化
# 人口3テーブルは STREAM_POPULATION_TABLES_TO_DUCKDB=TRUE の場合、処理中に追記済み。
# それ以外の監査テーブルはここで一括格納する。
if (!isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) {
  DBI::dbWriteTable(db_con, "population_long", population_long, overwrite = TRUE)
  DBI::dbWriteTable(db_con, "population_observed_long", population_observed_long, overwrite = TRUE)
  DBI::dbWriteTable(db_con, "excel_control_totals", excel_control_totals, overwrite = TRUE)
} else {
  db_ensure_table(db_con, "population_long", empty_df(population_cols))
  db_ensure_table(db_con, "population_observed_long", empty_df(population_cols))
  db_ensure_table(db_con, "excel_control_totals", empty_df(control_total_cols))
}

DBI::dbWriteTable(db_con, "area_master", area_master, overwrite = TRUE)
DBI::dbWriteTable(db_con, "input_workbook_inventory", workbook_manifest, overwrite = TRUE)
DBI::dbWriteTable(db_con, "block_candidate_manifest", block_candidate_manifest, overwrite = TRUE)
DBI::dbWriteTable(db_con, "block_manifest", block_manifest, overwrite = TRUE)
DBI::dbWriteTable(db_con, "single_age_sex_sum_check", single_age_sex_sum_check, overwrite = TRUE)
DBI::dbWriteTable(db_con, "control_total_check", control_total_check, overwrite = TRUE)
DBI::dbWriteTable(db_con, "suppression_area_links", suppression_area_links, overwrite = TRUE)
DBI::dbWriteTable(db_con, "area_set_changes", area_set_changes, overwrite = TRUE)
DBI::dbWriteTable(db_con, "known_area_set_changes_used", AREA_SET_CHANGE_RULES, overwrite = TRUE)
DBI::dbWriteTable(db_con, "area_set_changes_classified", area_set_changes_classified, overwrite = TRUE)
DBI::dbWriteTable(db_con, "area_set_changes_unclassified", area_set_changes_unclassified, overwrite = TRUE)
DBI::dbWriteTable(db_con, "area_order_changes", area_order_changes, overwrite = TRUE)
DBI::dbWriteTable(db_con, "duplicate_population_keys", duplicate_population_keys, overwrite = TRUE)
DBI::dbWriteTable(db_con, "invalid_population_values", invalid_population_values, overwrite = TRUE)
DBI::dbWriteTable(db_con, "known_suppression_role_reversals_applied", known_suppression_role_reversals_applied, overwrite = TRUE)
DBI::dbWriteTable(db_con, "known_population_cell_corrections_applied", known_population_cell_corrections_applied, overwrite = TRUE)
DBI::dbWriteTable(db_con, "sheet_parse_timing", sheet_parse_timing, overwrite = TRUE)
DBI::dbWriteTable(db_con, "workbook_parse_timing", workbook_parse_timing, overwrite = TRUE)

population_long_row_count <- db_table_nrows(db_con, "population_long")
population_observed_long_row_count <- db_table_nrows(db_con, "population_observed_long")
excel_control_totals_row_count <- db_table_nrows(db_con, "excel_control_totals")

try(DBI::dbDisconnect(db_con, shutdown = TRUE), silent = TRUE)

candidate_sha256 <- sha256_file(candidate_duckdb)

validation_summary <- data.frame(
  item = c(
    "input_workbooks", "population_long_rows", "population_observed_long_rows", "excel_control_total_rows",
    "parse_errors", "duplicate_population_keys", "invalid_population_values", "unknown_area_levels",
    "block_header_mismatches", "empty_block_between_parsed_blocks", "single_age_sex_sum_mismatches", "control_total_mismatches",
    "suppression_groups", "suppression_link_warnings", "suppressed_marked_non_x_values", "receiver_marked_suppressed_x_values", "known_admin_suppression_issues", "known_population_cell_corrections_applied",
    "area_set_changes", "area_set_changes_classified", "area_set_changes_unclassified", "area_order_changes", "area_name_variants_by_key"
  ),
  count = as.character(c(
    nrow(workbook_manifest), population_long_row_count, population_observed_long_row_count, excel_control_totals_row_count,
    nrow(parse_errors_df), nrow(duplicate_population_keys), nrow(invalid_population_values), nrow(unknown_area_levels),
    nrow(block_header_mismatches), nrow(empty_block_between_parsed_blocks), nrow(single_age_sex_sum_mismatches), nrow(control_total_mismatches),
    nrow(suppression_area_links), nrow(suppression_link_warnings), nrow(suppressed_marked_non_x_values), nrow(receiver_marked_suppressed_x_values), nrow(KNOWN_ADMIN_SUPPRESSION_ISSUES), nrow(known_population_cell_corrections_applied),
    nrow(area_set_changes), sum(area_set_changes_classified$is_classified == "TRUE", na.rm = TRUE), nrow(area_set_changes_unclassified), nrow(area_order_changes), nrow(area_name_variants_by_key)
  )),
  stringsAsFactors = FALSE
)
write_csv_utf8(validation_summary, file.path(audit_dir, "validation_summary.csv"))

process_manifest <- list(
  process = list(
    step_no = "31",
    step_name = "build_population_duckdb_from_cache",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_30_cache_run_dir = norm_path(CACHE_RUN_DIR),
    input_30_cache_process_manifest = norm_path(file.path(CACHE_RUN_DIR, "process_manifest.json")),
    input_30_cache_process_manifest_sha256 = sha256_file(file.path(CACHE_RUN_DIR, "process_manifest.json")),
    output_run_dir = norm_path(run_root),
    candidate_duckdb = norm_path(candidate_duckdb),
    candidate_duckdb_sha256 = candidate_sha256,
    status = "candidate_created"
  ),
  extraction_design = list(
    canonical_data = "population_long contains only single-age population rows, with sex in total/male/female.",
    control_totals = "Excel 5-year groups, age-3 groups, and all-total are extracted only when EXTRACT_EXCEL_CONTROL_TOTALS is TRUE; otherwise excel_control_totals remains an empty audit table.",
    sex_column_rule = "value_col = total_col + offset; total=0, male=1, female=2.",
    suppression_policy = "x/X/fullwidth x values are stored as suppressed_x, not zero. *N and @N are important disclosure-control markers, not mere name variations.",
    area_name_policy = "Known district/aza orthographic variants are normalized: ケ/ヶ for known place-name elements, 塚/塚, 東地区->アクト地区, 吉野地区->花川地区, and 総合事務所付き地区 headers. Raw strings remain in area_name_raw/area_name_clean.",
    header_search_cols = paste(HEADER_SEARCH_COLS, collapse = ","),
    col7_date_note_policy = "When column 7 is used as an area-name candidate, remove only numeric-year Heisei/Reiwa date notes like 令和2年4月1日 現在 or 平成31年4月1日 現在. 元年 is intentionally not removed.",
    known_structure_exception_policy = "32_アクト地区.xlsx/2020-04 and 42_萩丘地区.xlsx/2020-04 have one visually confirmed extra row between row 1 and row 2; handled by preserving first header row and shifting data rows/block starts as documented.",
    known_population_cell_correction_policy = "42_萩丘地区.xlsx/2014-04/泉町*2/104歳以上/female の0は原本目視確認に基づきxとして扱い、適用実績をCSVへ出力する。",
    max_col_read = EXTRACT_MAX_COL
  ),
  stop_settings = list(
    STOP_IF_INPUT_RUN_NOT_FOUND = STOP_IF_INPUT_RUN_NOT_FOUND,
    STOP_IF_MANIFEST_MISSING = STOP_IF_MANIFEST_MISSING,
    STOP_IF_PARSE_ERRORS = STOP_IF_PARSE_ERRORS,
    STOP_IF_DUPLICATE_POPULATION_KEYS = STOP_IF_DUPLICATE_POPULATION_KEYS,
    STOP_IF_INVALID_POPULATION_VALUES = STOP_IF_INVALID_POPULATION_VALUES,
    STOP_IF_NO_OUTPUT_ROWS = STOP_IF_NO_OUTPUT_ROWS,
    STOP_IF_UNKNOWN_AREA_LEVEL = STOP_IF_UNKNOWN_AREA_LEVEL,
    STOP_IF_BLOCK_HEADER_MISMATCH = STOP_IF_BLOCK_HEADER_MISMATCH,
    STOP_IF_SINGLE_AGE_SEX_SUM_MISMATCH = STOP_IF_SINGLE_AGE_SEX_SUM_MISMATCH,
    STOP_IF_CONTROL_TOTAL_MISMATCH = STOP_IF_CONTROL_TOTAL_MISMATCH,
    STOP_IF_EMPTY_BLOCK_BETWEEN_PARSED_BLOCKS = STOP_IF_EMPTY_BLOCK_BETWEEN_PARSED_BLOCKS,
    STOP_IF_SUPPRESSION_LINK_BROKEN = STOP_IF_SUPPRESSION_LINK_BROKEN,
    STOP_IF_SUPPRESSED_MARKED_AREA_HAS_NON_X_VALUES = STOP_IF_SUPPRESSED_MARKED_AREA_HAS_NON_X_VALUES,
    STOP_IF_RECEIVER_MARKED_AREA_HAS_SUPPRESSED_X = STOP_IF_RECEIVER_MARKED_AREA_HAS_SUPPRESSED_X,
    STOP_IF_UNKNOWN_SUPPRESSION_MARKER = STOP_IF_UNKNOWN_SUPPRESSION_MARKER,
    STOP_IF_AREA_SET_CHANGED = STOP_IF_AREA_SET_CHANGED,
    STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES = STOP_IF_UNCLASSIFIED_AREA_SET_CHANGES,
    STOP_IF_AREA_ORDER_CHANGED = STOP_IF_AREA_ORDER_CHANGED
  ),
  audit_run_settings = list(
    RUN_SINGLE_AGE_SEX_SUM_CHECK = RUN_SINGLE_AGE_SEX_SUM_CHECK,
    RUN_CONTROL_TOTAL_CHECK = RUN_CONTROL_TOTAL_CHECK,
    RUN_SUPPRESSION_AUDIT = RUN_SUPPRESSION_AUDIT,
    RUN_AREA_AUDIT = RUN_AREA_AUDIT,
    EXTRACT_EXCEL_CONTROL_TOTALS = EXTRACT_EXCEL_CONTROL_TOTALS,
    EXPORT_LARGE_CSV = EXPORT_LARGE_CSV,
    RETURN_ONLY_VALIDATION_MISMATCHES = RETURN_ONLY_VALIDATION_MISMATCHES,
    STREAM_POPULATION_TABLES_TO_DUCKDB = STREAM_POPULATION_TABLES_TO_DUCKDB,
    KEEP_POPULATION_TABLES_IN_MEMORY = KEEP_POPULATION_TABLES_IN_MEMORY,
    WRITE_PARTIAL_AUDIT = WRITE_PARTIAL_AUDIT,
    WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB = WRITE_POPULATION_OBSERVED_LONG_TO_DUCKDB,
    RUN_INVALID_POPULATION_VALUE_CHECK = RUN_INVALID_POPULATION_VALUE_CHECK,
    RUN_DUPLICATE_POPULATION_KEY_CHECK = RUN_DUPLICATE_POPULATION_KEY_CHECK
  ),
  performance_settings = list(
    workbook_read_strategy = "read one RDS cache per workbook created by step 30; each sheet is a character matrix",
    population_write_strategy = if (isTRUE(STREAM_POPULATION_TABLES_TO_DUCKDB)) paste0("buffer population tables and append to DuckDB every ", POPULATION_DB_FLUSH_EVERY_WORKBOOKS, " workbook(s)") else "build population tables in R memory and write at end",
    partial_audit_strategy = if (isTRUE(WRITE_PARTIAL_AUDIT)) paste0("append partial audit CSV every ", PARTIAL_AUDIT_FLUSH_EVERY_WORKBOOKS, " workbook(s) and update checkpoint after each workbook") else "write final audit only",
    PROGRESS_EVERY_WORKBOOKS = PROGRESS_EVERY_WORKBOOKS,
    VERBOSE_SHEET_PROGRESS = VERBOSE_SHEET_PROGRESS,
    SUPPRESSION_MESSAGE_MAX = SUPPRESSION_MESSAGE_MAX,
    timing_columns = "sheet_parse_timing: rds_load / sheet_get / block_discovery / single_age_extract / control_total_extract / total; workbook_parse_timing: rds_load / parse / duckdb_flush / audit_flush / gc / total"
  ),
  outputs = list(duckdb = norm_path(candidate_duckdb), exports_dir = norm_path(exports_dir), audit_dir = norm_path(audit_dir))
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))
log_progress("process_manifest_written", paste0("path=", file.path(run_root, "process_manifest.json")))

readme <- c(
  "31工程: build_population_duckdb_from_cache",
  "",
  "この工程は、30工程のRDSキャッシュから単歳・性別別人口を縦持ち化し、candidate DuckDBを作成します。",
  "このDBは最終成果物ではありません。32工程以降の外部検証・内部階層検証・指標検証を通過してからfinal化します。",
  "",
  "B案の採用:",
  "  population_long は単歳×sex(total/male/female)だけを正本データとして保持します。",
  "  Excel上の5歳階級・年齢3区分・総人口は、必要時のみ EXTRACT_EXCEL_CONTROL_TOTALS=TRUE で excel_control_totals として別保存します。",
  "  統制合計は population_long に混ぜません。",
  "",
  "秘匿処理:",
  "  x / X / ｘ / Ｘ は人口秘匿値として population_status=suppressed_x にします。0にはしません。",
  "  *番号 は秘匿側、@番号 は合算先です。全角＠・＊も半角へ正規化して扱います。",
  "  秘匿ペアは audit/suppression_area_links.csv に出力し、messageにも必ず表示します。",
  "  秘匿人口の復元は31工程では行いません。後続工程で別表から総人口だけ補助的に扱います。",
  "",
  "地域名監査:",
  "  既知の基本表記揺れ・旧字体・一部名称変更は31工程内の基本正規化で処理します。追加で確認済みの表記揺れは metadata/area_name_alias_rules.csv に登録し、31工程で canonical_area_name へ統一します。元表記は area_name_raw / area_name_clean に残します。",
  "  例: 三ケ日町○○ -> 三ヶ日町○○、神ケ谷 -> 神ヶ谷、西ケ崎 -> 西ヶ崎、篠ケ瀬 -> 篠ヶ瀬、渡ケ島 -> 渡ヶ島、塚 -> 塚、東地区 -> アクト地区、吉野地区 -> 花川地区。",
  "  西美園/西美薗、東美園/東美薗のような確認済み表記揺れは、metadata/area_name_alias_rules.csv に登録した場合に、31工程で canonical_area_name へ統一します。",
  "  旧市町村系の『○○総合事務所○○地区』ヘッダーは後半の○○地区として扱います。",
  "  未吸収の表記揺れ候補は area_name_variants_by_key.csv / area_set_changes.csv を確認し、必要に応じて metadata/area_name_alias_rules.csv に登録します。",
  "",
  "町字集合差分の管理:",
  "  area_set_changes.csv はエラーではなく、町字新設・廃止・住居表示・地区所属変更・表記揺れ・未分類差分が混ざる監査CSVです。",
  "  metadata/known_area_set_changes.csv に既知変遷を登録すると、31工程は area_set_changes_classified.csv と area_set_changes_unclassified.csv に分けて出力します。",
  "  まず audit/area_set_changes_review_template.csv を確認し、目視確認したものだけ known_area_set_changes.csv に転記してください。",
  "",
  "性能面:",
  "  STREAM_POPULATION_TABLES_TO_DUCKDB=TRUE の場合、人口テーブルは1ブック処理完了ごとにDuckDBへ追記します。",
  "  KEEP_POPULATION_TABLES_IN_MEMORY=FALSE の場合、巨大な population_observed_long / population_long をRメモリに全量保持しません。",
  "  処理途中でも audit/*_partial.csv、audit/workbook_parse_timing_partial.csv、audit/last_processed_checkpoint.json を確認できます。",
  "  output_sheet_manifest.csv をブック単位にsplitして参照し、毎シートごとのdata.frame全体検索を避けています。",
  "  getSheetNames() は原則使わず、20工程のsheet manifestを信頼します。",
  "  Excelは読みません。30工程で作成したブック単位RDSをreadRDS()で読み、各シートのcharacter matrixを処理します。",
  "  30工程のRDSキャッシュは先頭12列に限定しています。地域名ヘッダーは11列目・12列目・7列目の順でブロックごとに探索します。",
  "  audit/sheet_parse_timing.csv でシート単位、audit/workbook_parse_timing.csv でブック単位の rds_load / parse / duckdb_flush / audit_flush / gc / total を確認できます。",
  "",
  "監査優先運用:",
  "  31工程は初期調査段階では抽出後の不一致で原則停止しません。",
  "  不一致・未知地域名・秘匿リンクは audit/*.csv に記録し、既知情報として整理します。",
  "  男女計=男+女、単歳合算=Excel統制合計のような重い整合性検証は、",
  "  初期の全量抽出・地域名揺れ収集段階ではデフォルトOFFです。",
  "  必要な検証段階では RUN_SINGLE_AGE_SEX_SUM_CHECK / RUN_CONTROL_TOTAL_CHECK / EXTRACT_EXCEL_CONTROL_TOTALS を TRUE にしてください。",
  "  RUN_CONTROL_TOTAL_CHECK=TRUE の場合は、EXTRACT_EXCEL_CONTROL_TOTALS=TRUE も必要です。",
  "  v1.5ではSTREAM運用時の重い検証をDuckDB SQLで実行し、巨大テーブルをRへ全量読み戻しません。",
  "  DuckDBを主成果物にする再実行では、巨大CSV出力は EXPORT_LARGE_CSV=FALSE で省略します。"
)
write_text_utf8(readme, file.path(run_root, "README_31_build_population_duckdb_from_cache.txt"))

write_checkpoint(
  checkpoint_path,
  status = "finished",
  run_id = run_id,
  population_long_rows = population_long_row_count,
  population_observed_long_rows = population_observed_long_row_count,
  excel_control_totals_rows = excel_control_totals_row_count,
  candidate_duckdb = norm_path(candidate_duckdb),
  finished_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
)

build_completion_report <- function() {
  basic_ok <- nrow(parse_errors_df) == 0 &&
    nrow(duplicate_population_keys) == 0 &&
    nrow(invalid_population_values) == 0 &&
    nrow(unknown_area_levels) == 0

  needs_check <- character(0)
  if (nrow(block_header_mismatches) > 0) needs_check <- c(needs_check, "block_header_mismatches.csv")
  if (nrow(empty_block_between_parsed_blocks) > 0) needs_check <- c(needs_check, "empty_block_between_parsed_blocks.csv")
  if (nrow(suppression_link_warnings) > 0) needs_check <- c(needs_check, "suppression_link_warnings.csv")
  if (nrow(suppressed_marked_non_x_values) > 0) needs_check <- c(needs_check, "suppressed_marked_non_x_values.csv")
  if (nrow(receiver_marked_suppressed_x_values) > 0) needs_check <- c(needs_check, "receiver_marked_suppressed_x_values.csv")
  if (nrow(area_set_changes_unclassified) > 0) needs_check <- c(needs_check, "area_set_changes_unclassified.csv")
  if (nrow(area_name_variants_by_key) > 0) needs_check <- c(needs_check, "area_name_variants_by_key.csv")
  needs_check <- unique(needs_check)

  lines <- c(
    "============================================================",
    "31工程 完了レポート",
    "RDSキャッシュから人口DuckDB候補を作成しました。",
    "============================================================",
    "",
    "【0. 出力】",
    paste0("  candidate DuckDB: ", norm_path(candidate_duckdb)),
    paste0("  audit: ", norm_path(audit_dir)),
    paste0("  population_long: ", format(population_long_row_count, big.mark = ","), " 行"),
    "  → age / age_label / age_is_open_end はExcelから読まず、行位置から生成した派生列です。",
    "",
    "【1. 基本検査】",
    paste0("  parse_errors: ", nrow(parse_errors_df), "件"),
    paste0("  duplicate_population_keys: ", nrow(duplicate_population_keys), "件"),
    paste0("  invalid_population_values: ", nrow(invalid_population_values), "件"),
    paste0("  unknown_area_levels: ", nrow(unknown_area_levels), "件"),
    if (basic_ok) "  → 人口データの基本抽出は正常です。" else "  → 基本検査に確認対象があります。audit CSVを確認してください。",
    "",
    "【2. 構造・地域名監査】",
    paste0("  block_header_mismatches: ", nrow(block_header_mismatches), "件"),
    paste0("  empty_block_between_parsed_blocks: ", nrow(empty_block_between_parsed_blocks), "件"),
    paste0("  area_set_changes: ", nrow(area_set_changes), "件"),
    paste0("    - classified: ", sum(area_set_changes_classified$is_classified == "TRUE", na.rm = TRUE), "件"),
    paste0("    - unclassified: ", nrow(area_set_changes_unclassified), "件"),
    paste0("  area_order_changes: ", nrow(area_order_changes), "件"),
    paste0("  area_name_variants_by_key: ", nrow(area_name_variants_by_key), "件"),
    "  → 31工程の基本正規化および metadata/area_name_alias_rules.csv により、以下の名称処理を反映します。",
    "    - ケ/ヶ: 三ケ日→三ヶ日、神ケ谷→神ヶ谷、西ケ崎→西ヶ崎、篠ケ瀬→篠ヶ瀬、渡ケ島→渡ヶ島",
    "    - 旧字体: 塚→塚。富塚、丸塚、海老塚などを吸収",
    "    - 総合事務所付き地区名: ○○総合事務所○○地区→○○地区",
    "    - 名称変更・旧名称: 東地区→アクト地区、吉野地区→花川地区",
    "",
    "【3. 秘匿監査】",
    paste0("  suppression_groups: ", nrow(suppression_area_links), "件"),
    paste0("  suppression_link_warnings: ", nrow(suppression_link_warnings), "件"),
    paste0("  suppressed_marked_non_x_values: ", nrow(suppressed_marked_non_x_values), "件"),
    paste0("  receiver_marked_suppressed_x_values: ", nrow(receiver_marked_suppressed_x_values), "件"),
    paste0("  known_admin_suppression_issues: ", nrow(KNOWN_ADMIN_SUPPRESSION_ISSUES), "件"),
    paste0("  known_suppression_role_reversals_applied: ", nrow(known_suppression_role_reversals_applied), "件"),
    paste0("  known_population_cell_corrections_applied: ", nrow(known_population_cell_corrections_applied), "件"),
    "  → 既知行政疑義は known_admin_suppression_issues.csv に記録し、42_萩丘地区.xlsx / 2014-04 / 泉町*2 の単一セル補正は known_population_cell_corrections_applied.csv に記録しています。",
    "",
    "【4. 実行しなかった重い検証】",
    paste0("  RUN_SINGLE_AGE_SEX_SUM_CHECK: ", RUN_SINGLE_AGE_SEX_SUM_CHECK),
    paste0("  RUN_CONTROL_TOTAL_CHECK: ", RUN_CONTROL_TOTAL_CHECK),
    paste0("  EXTRACT_EXCEL_CONTROL_TOTALS: ", EXTRACT_EXCEL_CONTROL_TOTALS),
    "  → FALSEの場合、男女計=男+女や統制合計との照合は未実行です。0件という意味ではありません。",
    "",
    "【5. 確認が必要なCSV】",
    if (length(needs_check) == 0) "  追加確認が必要な監査CSVはありません。" else paste0("  - ", needs_check),
    "",
    "【6. 主な監査項目の意味】",
    "  parse_errors: RDSキャッシュ内のブック・シートを読み取れなかった件数。0でない場合、そのシートは人口抽出対象から外れている可能性があります。",
    "  duplicate_population_keys: 同じ年月・地域・性別・年齢の人口行が複数作られた件数。0でない場合、同一ブロックの二重読みに近い問題です。",
    "  invalid_population_values: x秘匿以外で、人口値が欠損・非数値・負数・小数などになった件数です。",
    "  unknown_area_levels: 地域名が city / ward / district / aza のどれにも分類できなかった件数です。",
    "  block_header_mismatches: ブック名から期待される地区・市区名と第1ブロックの地域名が一致しない件数です。",
    "  empty_block_between_parsed_blocks: 解析済みブロック間に空ヘッダーが挟まった件数です。末尾の空白ブロックではなく、地域ブロック取り逃がし疑いを示します。",
    "  area_set_changes: 最新シートを基準に、同一ブック内の町字集合が違う件数です。エラーとは限らず、町字新設・廃止・住居表示・表記揺れが混ざります。",
    "  area_set_changes_unclassified: known_area_set_changes.csv で既知化されていない町字集合差分です。今後の目視確認対象です。",
    "  suppression_link_warnings: *番号と@番号の対応が欠ける、または複雑な秘匿グループになっている件数です。",
    "  suppressed_marked_non_x_values: *番号側にxではなく数値が入っている件数です。行政表記ミスまたはロール解釈ミスの疑いです。",
    "  receiver_marked_suppressed_x_values: @番号側にxが入っている件数です。通常解釈と逆の可能性があります。",
    "",
    "============================================================"
  )
  unlist(lines, use.names = FALSE)
}

completion_report <- build_completion_report()
write_text_utf8(completion_report, file.path(audit_dir, "completion_report.txt"))
log_progress("completion_report_written", paste0("path=", file.path(audit_dir, "completion_report.txt")))
message(paste(completion_report, collapse = "\n"))
log_progress("run_done", paste0("run_root=", run_root), paste0("candidate_duckdb=", candidate_duckdb))
