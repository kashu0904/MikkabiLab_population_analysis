# -*- coding: UTF-8 -*-
# 41_地区・町字・行政単位の観測人口と指標をCSV・RDS出力.R
# v1.1.2-admin-units-export-fix
#
# v1.1.2の修正:
#   - city / ward 行は district_name が NULL になるため、41工程で出力単位名に area_name_canonical を使う。
#   - 浜松市・区は単独行政単位ファイルとして扱うため、area_role は district_total とする。
#
# 目的:
#   35工程の observed mart DuckDB から、地区別CSV/RDSを書き出す。
#
# 重要方針:
#   - 人口の生データ系ファイルと人口指標系ファイルは分ける。
#   - 人口の生データ系は、単歳人口と5歳階級人口を分けて出力する。
#   - 各ファイル内では「地区全体」と「地区内町字」を縦持ちで同居させる。
#   - 横持ち・ワイド形式への変換は行わない。
#   - 標準出力は 2007年以降、各年4月のみとする。
#   - 出力フォルダ構造とファイル名の先頭ナンバリングは20工程の考え方に寄せる。
#   - known_area_set_changes.csv 由来のマーキング対象は、export_area_treatment_rules.csv により書き出し時に制御する。
#   - 適用した処理は audit/export_area_treatment_applied.csv に残す。
#
# 設定変更の入口:
#   通常は、この直下の「41工程 出力設定」だけを変更する。
#   SQL生成・地区所属処理・監査処理は、出力仕様そのものを変える場合以外は変更しない。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_35_RUN_DIR <- .population$input("35")

# =========================
# 41工程 出力設定
# =========================

# 出力開始年月。
# 標準仕様では、分析対象を2007年以降にそろえるため "2007-04" とする。
# 例:
#   2006年10月から出したい場合: EXPORT_YYYY_MM_FROM <- "2006-10"
#   2010年4月から出したい場合: EXPORT_YYYY_MM_FROM <- "2010-04"
EXPORT_YYYY_MM_FROM <- .population$geography$export_from

# 出力対象月。
# 標準仕様では、各年4月のみを出す。
# 例:
#   4月だけ:      EXPORT_MONTHS <- c("04")
#   4月と10月:    EXPORT_MONTHS <- c("04", "10")
EXPORT_MONTHS <- .population$geography$export_months

# 出力対象地区。
# character(0) の場合は、出力対象を絞らず全地区・行政単位を出す。
# 三ヶ日地区だけを軽く確認したい場合は、次のように変更する。
#   EXPORT_TARGET_DISTRICTS <- c("三ヶ日地区")
# 複数地区だけ出したい場合は、次のように変更する。
#   EXPORT_TARGET_DISTRICTS <- c("三ヶ日地区", "細江地区", "引佐地区")
EXPORT_TARGET_DISTRICTS <-  character(0) #c("三ヶ日地区")

# 出力形式。
# 標準仕様ではCSVとRDSの両方を出す。
# CSVだけにしたい場合: EXPORT_OUTPUT_FORMATS <- c("csv")
# RDSだけにしたい場合: EXPORT_OUTPUT_FORMATS <- c("rds")
EXPORT_OUTPUT_FORMATS <- c("csv", "rds")

# 出力する行の種類。
# district_total は地区全体、member_area は地区内町字を意味する。
# 標準仕様では、同一ファイル内に地区全体と町字を縦持ちで同居させる。
# 地区全体だけ出したい場合: EXPORT_INCLUDE_ROWS <- c("district_total")
# 町字だけ出したい場合:     EXPORT_INCLUDE_ROWS <- c("member_area")
EXPORT_INCLUDE_ROWS <- c("district_total", "member_area")

# 出力する性別。
# 標準仕様では男女計 total のみを出す。
# 男女別も出したい場合は c("total", "male", "female") に変更する。
# ただし、人口指標 mart_population_indicators_observed は35工程の indicator_settings$indicator_sex に依存するため、
# 35工程側が total のみで作られている場合、male/female は存在しない。
EXPORT_INCLUDE_SEXES <- c("total", "male", "female")

# known_area_set_changes.csv 由来の判断対象に対する処理モード。
# apply_export_rules:
#   metadata/export_area_treatment_rules.csv に記載されたルールを適用して出力する。
# strict:
#   未解決の判断対象が残っている場合、EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE が TRUE なら停止する。
# 標準仕様では apply_export_rules とし、未解決は audit に記録して処理継続する。
EXPORT_KNOWN_AREA_CHANGE_MODE <- "apply_export_rules"
EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE <- FALSE

# 行政区再編前/再編後の出力先を分けるための境界年月。
# 中区・東区・西区・南区・北区・浜北区・天竜区は、この年月より前を「行政区再編前」として出す。
# 中央区・浜名区・天竜区は、この年月以降を「行政区再編後」として出す。
# 天竜区は再編前後で名称が同じため、年月で前後に分ける。
WARD_REORG_YYYY_MM <- .population$geography$ward_reorg

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
}
ensure_package("DBI"); ensure_package("duckdb"); ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_35_root <- function(root) dir.exists(file.path(root, "data", "processed", "35_build_derived_tables_observed"))
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
sha256_file <- function(path) {
  # SHA256は監査用メタデータであり、出力処理の正本性を左右しない。
  # Windowsでは、DuckDB接続中または直前の異常終了後に .duckdb がロックされ、
  # digest::digest(file=...) が Cannot open input file で落ちることがある。
  # そのため、ハッシュ取得に失敗しても処理は継続し、sha256 は NA として記録する。
  if (length(path) != 1 || is.na(path) || !nzchar(path)) return(NA_character_)
  if (!file.exists(path)) return(NA_character_)
  tryCatch(
    digest::digest(file = path, algo = "sha256", serialize = FALSE),
    error = function(e) {
      warning(
        paste0("SHA256取得に失敗しました。処理は継続します: ", path, " / ", conditionMessage(e)),
        call. = FALSE
      )
      NA_character_
    }
  )
}
script_sha256 <- function(path) if (is.na(path) || !file.exists(path)) NA_character_ else sha256_file(path)
`%||%` <- function(a, b) if (is.null(a)) b else a
write_json_pretty <- function(x, path) { mkdir_p(dirname(path)); jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null") }
write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path)); path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8"); ok <- FALSE
  tryCatch({ utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = ""); ok <- TRUE }, finally = try(close(con), silent = TRUE))
  if (!ok) stop("CSV一時ファイル作成に失敗しました。", call. = FALSE)
  size <- file.info(tmp)$size; bytes <- if (!is.na(size) && size > 0) readBin(tmp, "raw", n = size) else raw(0)
  out <- file(path, "wb")
  tryCatch({ writeBin(as.raw(c(0xEF,0xBB,0xBF)), out); if (length(bytes) > 0) writeBin(bytes, out) }, finally = { try(close(out), silent = TRUE); try(unlink(tmp), silent = TRUE) })
}
read_csv_safe <- function(path) {
  if (!file.exists(path)) return(data.frame(stringsAsFactors = FALSE))
  try_read <- function(enc) tryCatch(read.csv(path, stringsAsFactors = FALSE, fileEncoding = enc, check.names = FALSE, colClasses = "character"), error = function(e) NULL)
  x <- try_read("UTF-8-BOM"); if (!is.null(x)) return(x)
  x <- try_read("UTF-8"); if (!is.null(x)) return(x)
  x <- try_read("CP932"); if (!is.null(x)) return(x)
  stop("CSVを読み込めません: ", path, call. = FALSE)
}
latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}
table_exists <- function(con, table_name) nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0
sql_quote <- function(x) paste0("'", gsub("'", "''", as.character(x)), "'")
safe_file_name <- function(x) {
  x <- gsub("[\\/:*?\"<>|]", "_", x)
  x <- gsub("\\s+", "_", x)
  x
}
empty_df <- function(cols) as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)

# =========================
# 20工程に寄せた出力順・出力先定義
# =========================

# 地区のナンバリング順。
# 20工程の地区出力順に合わせるため、地区名の順序を固定する。
# ここはファイル名の先頭番号を決めるだけで、人口値や地区所属は変更しない。
source(file.path(.population$repo, "人口統計共通処理", "共通部品", "exports", "地域別人口データの出力区分・フォルダ順の共通処理.R"),
       local = environment(), encoding = "UTF-8")

# =========================
# 標準出力プロファイル
# =========================

# YAMLではなく、41工程の標準仕様としてR側に固定する。
# 出力対象を増減したい場合は、この profiles の enabled / columns を変更する。
# 通常運用では、ここは触らず、上部の「41工程 出力設定」だけを変更する。
profiles <- list(
  population_age1_by_district = list(
    enabled = TRUE,
    file_no = 1L,
    file_label = "population_age1",
    source_table = "mart_population_age1_observed",
    columns = c(
      "yyyy_mm", "export_district_name", "area_role", "area_level", "area_sort_order", "area_id",
      "area_name_canonical", "area_display_name", "sex", "age", "population", "population_status"
    )
  ),
  population_age5_by_district = list(
    enabled = TRUE,
    file_no = 2L,
    file_label = "population_age5",
    source_table = "mart_population_age5_observed",
    columns = c(
      "yyyy_mm", "export_district_name", "area_role", "area_level", "area_sort_order", "area_id",
      "area_name_canonical", "area_display_name", "sex", "age5_min", "age5_max", "age5_label", "population", "suppressed_cell_count"
    )
  ),
  indicators_by_district = list(
    enabled = TRUE,
    file_no = 3L,
    file_label = "population_indicators",
    source_table = "mart_population_indicators_observed",
    columns = c(
      "yyyy_mm", "export_district_name", "area_role", "area_level", "area_sort_order", "area_id",
      "area_name_canonical", "area_display_name",
      "total_population", "age_0_14_population", "age_15_64_population", "age_65_plus_population", "age_75_plus_population",
      "aging_rate", "child_rate", "working_age_rate", "late_stage_elderly_rate",
      "dependency_ratio", "child_dependency_ratio", "old_age_dependency_ratio", "average_age"
    )
  )
)

resolve_required_col <- function(col) {
  # 出力ファイル上は export_district_name としたいが、実際に出すべき値は
  # export_area_treatment_rules.csv 適用後の output_export_district_name である。
  # そのため、列存在チェックとSELECT時だけ output_export_district_name に差し替える。
  if (identical(col, "export_district_name")) return("output_export_district_name")
  col
}
select_expr_for_col <- function(col) {
  if (identical(col, "export_district_name")) return('"output_export_district_name" AS "export_district_name"')
  sprintf('"%s"', col)
}

make_order_by_sql <- function(columns) {
  order_cols <- c("yyyy_mm", "area_sort_order", "area_level", "area_name_canonical")
  if ("sex" %in% columns) order_cols <- c(order_cols, "sex")
  if ("age" %in% columns) order_cols <- c(order_cols, "age")
  if ("age5_min" %in% columns) order_cols <- c(order_cols, "age5_min")
  paste(unique(order_cols), collapse = ", ")
}

make_export_filter_sql <- function(table_alias = "adjusted") {
  filters <- character(0)

  if (!is.null(EXPORT_YYYY_MM_FROM) && nzchar(EXPORT_YYYY_MM_FROM)) {
    filters <- c(filters, sprintf("%s.yyyy_mm >= %s", table_alias, sql_quote(EXPORT_YYYY_MM_FROM)))
  }

  if (length(EXPORT_MONTHS) > 0) {
    filters <- c(filters, sprintf("SUBSTR(%s.yyyy_mm, 6, 2) IN (%s)", table_alias, paste(sql_quote(EXPORT_MONTHS), collapse = ",")))
  }

  if (length(EXPORT_TARGET_DISTRICTS) > 0) {
    filters <- c(filters, sprintf("%s.output_export_district_name IN (%s)", table_alias, paste(sql_quote(EXPORT_TARGET_DISTRICTS), collapse = ",")))
  }

  if (length(filters) == 0) return("")
  paste0("\n  AND ", paste(filters, collapse = "\n  AND "))
}

# =========================
# 実行準備
# =========================

PROJECT_ROOT <- .population$workspace
METADATA_ROOT <- file.path(PROJECT_ROOT, "metadata")
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP35_ROOT <- file.path(PROCESSED_ROOT, "35_build_derived_tables_observed")
EXPORT_ROOT <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")

if (is.null(INPUT_35_RUN_DIR)) INPUT_35_RUN_DIR <- latest_run_dir(STEP35_ROOT, c("process_manifest.json", file.path("duckdb", .population$db_name("_with_observed_marts"))))
input_run_id <- basename(INPUT_35_RUN_DIR)
input_duckdb <- file.path(INPUT_35_RUN_DIR, "duckdb", .population$db_name("_with_observed_marts"))
if (!file.exists(input_duckdb)) stop("35工程 DuckDB が見つかりません: ", input_duckdb, call. = FALSE)

# 入力DBのSHA256は監査用に取得する。
# 取得に失敗しても sha256_file() 側で NA を返して処理継続する。
input_duckdb_sha256_before_export <- sha256_file(input_duckdb)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(EXPORT_ROOT, run_id)
audit_dir <- file.path(run_root, "audit")
mkdir_p(audit_dir)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = input_duckdb, read_only = FALSE)
.population$track_connection(con)

# metadata CSVをDuckDBへ取り込む。
area_order_path <- file.path(METADATA_ROOT, "area_export_order.csv")
area_order <- read_csv_safe(area_order_path)
order_cols <- c("export_district_name", "area_role", "area_level", "area_name_canonical", "area_sort_order", "is_active", "note")
for (cc in order_cols) if (!cc %in% names(area_order)) area_order[[cc]] <- rep("", nrow(area_order))
area_order <- area_order[, order_cols, drop = FALSE]
DBI::dbWriteTable(con, "export_area_order_rules", area_order, overwrite = TRUE)

treatment_path_default <- file.path(METADATA_ROOT, "export_area_treatment_rules.csv")
treatment <- read_csv_safe(treatment_path_default)
treatment_cols <- c("rule_id", "is_active", "profile_name", "area_name_canonical", "observed_district_name", "area_level", "valid_from", "valid_to", "known_change_classification", "treatment_action", "target_export_district_name", "include_in_export", "confidence", "evidence", "note")
for (cc in treatment_cols) if (!cc %in% names(treatment)) treatment[[cc]] <- rep("", nrow(treatment))
treatment <- treatment[, treatment_cols, drop = FALSE]
DBI::dbWriteTable(con, "export_area_treatment_rules", treatment, overwrite = TRUE)

manifest_rows <- list(); manifest_n <- 0L
treatment_logs <- list(); treatment_log_n <- 0L
unresolved_logs <- list(); unresolved_log_n <- 0L

make_export_base_sql <- function(source_table, profile_name, include_rows, include_sexes, mode) {
  include_roles <- paste(sql_quote(include_rows), collapse = ",")
  include_sexes_sql <- paste(sql_quote(include_sexes), collapse = ",")
  extra_filters <- make_export_filter_sql("adjusted")
  sprintf("
CREATE TABLE export_base_%s AS
WITH src AS (
  SELECT
    *,
    CASE
      WHEN area_level IN ('prefecture', 'city', 'ward') THEN area_name_canonical
      ELSE district_name
    END AS original_export_district_name,
    CASE
      WHEN area_level IN ('prefecture', 'city', 'ward') THEN area_name_canonical
      ELSE district_name
    END AS export_district_name,
    CASE
      WHEN area_level IN ('district', 'prefecture', 'city', 'ward') THEN 'district_total'
      ELSE 'member_area'
    END AS area_role,
    CASE
      WHEN area_level = 'district' THEN 'district:' || area_name_canonical
      WHEN area_level IN ('prefecture', 'city', 'ward') THEN area_level || ':' || area_name_canonical
      ELSE area_level || ':' || district_name || ':' || area_name_canonical
    END AS area_id,
    CASE
      WHEN area_level IN ('district', 'prefecture', 'city', 'ward') THEN area_name_canonical || '全体'
      ELSE area_name_canonical
    END AS area_display_name
  FROM %s
), marked AS (
  SELECT
    s.*,
    COALESCE(m.requires_export_decision, 'FALSE') AS requires_export_decision,
    COALESCE(m.classification, '') AS known_change_classification
  FROM src s
  LEFT JOIN (
    SELECT DISTINCT yyyy_mm, area_name AS area_name_canonical, area_level, observed_district_name, requires_export_decision, classification
    FROM population_area_change_marks
  ) m
    ON s.yyyy_mm = m.yyyy_mm
   AND s.area_name_canonical = m.area_name_canonical
   AND s.area_level = m.area_level
   AND s.observed_district_name = m.observed_district_name
), ruled AS (
  SELECT
    marked.*,
    r.rule_id,
    r.treatment_action,
    r.target_export_district_name,
    r.include_in_export,
    r.evidence AS treatment_evidence,
    r.note AS treatment_note
  FROM marked
  LEFT JOIN export_area_treatment_rules r
    ON r.is_active = 'TRUE'
   AND (r.profile_name IN ('*', '', '%s'))
   AND (r.area_name_canonical IN ('*', '', marked.area_name_canonical))
   AND (r.observed_district_name IN ('*', '', marked.observed_district_name))
   AND (r.area_level IN ('*', '', marked.area_level))
   AND (r.known_change_classification IN ('*', '', marked.known_change_classification))
   AND (r.valid_from = '' OR marked.yyyy_mm >= r.valid_from)
   AND (r.valid_to = '' OR marked.yyyy_mm <= r.valid_to)
), adjusted AS (
  SELECT
    *,
    CASE
      WHEN '%s' = 'apply_export_rules' AND treatment_action = 'include_in_target_export_district' AND target_export_district_name <> '' THEN target_export_district_name
      ELSE export_district_name
    END AS output_export_district_name,
    CASE
      WHEN '%s' = 'apply_export_rules' AND treatment_action = 'exclude_from_export' THEN 'FALSE'
      WHEN '%s' = 'apply_export_rules' AND include_in_export IN ('FALSE', 'false', '0') THEN 'FALSE'
      ELSE 'TRUE'
    END AS output_include_flag
  FROM ruled
)
SELECT
  adjusted.*,
  COALESCE(TRY_CAST(o.area_sort_order AS INTEGER), CASE WHEN adjusted.area_role = 'district_total' THEN 0 ELSE 9999 END) AS area_sort_order
FROM adjusted
LEFT JOIN export_area_order_rules o
  ON o.is_active = 'TRUE'
 AND o.export_district_name = adjusted.output_export_district_name
 AND o.area_role = adjusted.area_role
 AND o.area_level = adjusted.area_level
 AND o.area_name_canonical = adjusted.area_name_canonical
WHERE adjusted.area_role IN (%s)
  AND adjusted.sex IN (%s)
  AND adjusted.output_include_flag = 'TRUE'%s
", profile_name, source_table, profile_name, mode, mode, mode, include_roles, include_sexes_sql, extra_filters)
}

for (profile_name in names(profiles)) {
  prof <- profiles[[profile_name]]
  if (!isTRUE(prof$enabled)) next

  source_table <- prof$source_table
  if (is.null(source_table) || !table_exists(con, source_table)) stop("source_table が存在しません: ", source_table, call. = FALSE)

  include_rows <- EXPORT_INCLUDE_ROWS
  include_sexes <- EXPORT_INCLUDE_SEXES
  columns <- unlist(prof$columns)
  output_formats <- EXPORT_OUTPUT_FORMATS
  mode <- EXPORT_KNOWN_AREA_CHANGE_MODE

  base_table <- paste0("export_base_", profile_name)
  DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", base_table))
  DBI::dbExecute(con, make_export_base_sql(source_table, profile_name, include_rows, include_sexes, mode))

  unresolved <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT '%s' AS profile_name, yyyy_mm, area_name_canonical, area_level, observed_district_name, known_change_classification FROM %s WHERE requires_export_decision = 'TRUE' AND (rule_id IS NULL OR rule_id = '')", profile_name, base_table))
  if (nrow(unresolved) > 0) {
    unresolved_log_n <- unresolved_log_n + 1L; unresolved_logs[[unresolved_log_n]] <- unresolved
    if (mode == "strict" && isTRUE(EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE)) {
      write_csv_utf8(unresolved, file.path(audit_dir, paste0("unresolved_", profile_name, ".csv")))
      stop("41工程: strict modeで未解決のexport判断対象があります: ", profile_name, call. = FALSE)
    }
  }

  applied <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT '%s' AS profile_name, rule_id, treatment_action, target_export_district_name, area_name_canonical, area_level, observed_district_name, known_change_classification, output_export_district_name, treatment_evidence, treatment_note FROM %s WHERE rule_id IS NOT NULL AND rule_id <> ''", profile_name, base_table))
  treatment_log_n <- treatment_log_n + 1L; treatment_logs[[treatment_log_n]] <- applied

  available_cols <- DBI::dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 0", base_table))
  required_cols <- vapply(columns, resolve_required_col, character(1))
  missing_cols <- setdiff(required_cols, names(available_cols))
  if (length(missing_cols) > 0) stop("profile ", profile_name, " のcolumnsに存在しない列があります: ", paste(missing_cols, collapse = ", "), call. = FALSE)

  districts <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT output_export_district_name AS export_district_name FROM %s WHERE output_export_district_name IS NOT NULL AND output_export_district_name <> '' ORDER BY output_export_district_name", base_table))

  for (i in seq_len(nrow(districts))) {
    d <- districts$export_district_name[i]
    slices <- get_output_slices(d)

    for (si in seq_len(nrow(slices))) {
      slice <- slices[si, , drop = FALSE]
      select_sql <- paste(vapply(columns, select_expr_for_col, character(1)), collapse = ", ")
      order_by_sql <- make_order_by_sql(columns)
      q <- sprintf(
        "SELECT %s FROM %s WHERE output_export_district_name = %s AND (%s) ORDER BY %s",
        select_sql,
        base_table,
        sql_quote(d),
        slice$date_filter_sql[1],
        order_by_sql
      )
      df <- DBI::dbGetQuery(con, q)
      if (nrow(df) == 0) next

      area_folder <- make_area_folder_name(slice$output_order_no[1], d)
      base_name <- paste0(area_folder, "_", sprintf("%02d", as.integer(prof$file_no)), "_", prof$file_label)
      output_base_dir <- get_output_base_dir(run_root, slice, d)
      csv_dir <- file.path(output_base_dir, "csv")
      rds_dir <- file.path(output_base_dir, "rds")

      # CSVは write_csv_utf8() 内でも親フォルダを作成するが、
      # RDSは saveRDS() が親フォルダを自動作成しない。
      # そのため、出力形式に応じてここで明示的にフォルダを作成する。
      if ("csv" %in% output_formats) mkdir_p(csv_dir)
      if ("rds" %in% output_formats) mkdir_p(rds_dir)

      if ("csv" %in% output_formats) {
        csv_path <- file.path(csv_dir, paste0(base_name, ".csv"))
        write_csv_utf8(df, csv_path)
        manifest_n <- manifest_n + 1L
        manifest_rows[[manifest_n]] <- data.frame(
          profile_name = profile_name,
          export_file_label = prof$file_label,
          export_district_name = d,
          output_category = slice$output_category[1],
          output_subcategory = slice$output_subcategory[1],
          output_order_no = as.character(slice$output_order_no[1]),
          file_type = "csv",
          path = norm_path(csv_path),
          n_rows = nrow(df),
          n_cols = ncol(df),
          sha256 = sha256_file(csv_path),
          stringsAsFactors = FALSE
        )
      }

      if ("rds" %in% output_formats) {
        rds_path <- file.path(rds_dir, paste0(base_name, ".rds"))
        saveRDS(df, rds_path, compress = FALSE)
        manifest_n <- manifest_n + 1L
        manifest_rows[[manifest_n]] <- data.frame(
          profile_name = profile_name,
          export_file_label = prof$file_label,
          export_district_name = d,
          output_category = slice$output_category[1],
          output_subcategory = slice$output_subcategory[1],
          output_order_no = as.character(slice$output_order_no[1]),
          file_type = "rds",
          path = norm_path(rds_path),
          n_rows = nrow(df),
          n_cols = ncol(df),
          sha256 = sha256_file(rds_path),
          stringsAsFactors = FALSE
        )
      }
    }
  }
}

manifest <- if (length(manifest_rows) == 0) data.frame() else do.call(rbind, manifest_rows)
write_csv_utf8(manifest, file.path(audit_dir, "export_manifest.csv"))
if (length(treatment_logs) > 0) write_csv_utf8(do.call(rbind, treatment_logs), file.path(audit_dir, "export_area_treatment_applied.csv")) else write_csv_utf8(data.frame(), file.path(audit_dir, "export_area_treatment_applied.csv"))
if (length(unresolved_logs) > 0) write_csv_utf8(do.call(rbind, unresolved_logs), file.path(audit_dir, "export_area_treatment_unresolved.csv")) else write_csv_utf8(data.frame(), file.path(audit_dir, "export_area_treatment_unresolved.csv"))

# 以後はDBを読まないため、明示的に接続を閉じる。
# これにより、Windows環境でのファイルロックを残しにくくする。
try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
con <- NULL

process_manifest <- list(
  process = list(
    step_no = "41",
    step_name = "export_area_csv_rds",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_35_run_dir = norm_path(INPUT_35_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    input_duckdb_sha256 = input_duckdb_sha256_before_export,
    output_dir = norm_path(run_root),
    status = "exports_created"
  ),
  export_settings = list(
    export_yyyy_mm_from = EXPORT_YYYY_MM_FROM,
    export_months = EXPORT_MONTHS,
    export_target_districts = EXPORT_TARGET_DISTRICTS,
    export_output_formats = EXPORT_OUTPUT_FORMATS,
    export_include_rows = EXPORT_INCLUDE_ROWS,
    export_include_sexes = EXPORT_INCLUDE_SEXES,
    known_area_change_mode = EXPORT_KNOWN_AREA_CHANGE_MODE,
    stop_if_unresolved_area_change = EXPORT_STOP_IF_UNRESOLVED_AREA_CHANGE,
    ward_reorg_yyyy_mm = WARD_REORG_YYYY_MM
  ),
  design = list(
    population_and_indicators_separated = TRUE,
    population_age1_and_age5_separated = TRUE,
    district_total_and_member_areas_same_file = TRUE,
    long_format_only = TRUE,
    wide_format_created = FALSE,
    output_layout_follows_step20 = TRUE,
    export_profiles_yml_required = FALSE,
    population_long_rewritten = FALSE
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

message("============================================================")
message("41工程 完了")
message("exports: ", run_root)
message("files: ", nrow(manifest))
message("audit: ", audit_dir)
message("============================================================")
