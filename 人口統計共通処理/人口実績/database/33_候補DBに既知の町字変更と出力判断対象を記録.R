# -*- coding: UTF-8 -*-
# 33_候補DBに既知の町字変更と出力判断対象を記録.R
# v1.0
#
# 工程番号:
#   31 = RDSキャッシュから人口DuckDB候補を作成
#   32 = known_area_set_changes.csv 整備用ドラフト作成
#   33 = known_area_set_changes.csv により既知化された町字集合差分を DuckDB 内で「マーキング」する
#
# 重要方針:
#   - population_long は書き換えない。
#   - 地区所属の再配置・町字の統合・除外はこの工程では行わない。
#   - 既知差分に該当する人口行を population_area_change_marks として記録する。
#   - 後続40代工程では、このマーキングを見て export_area_treatment_rules.csv により書き出し時の扱いを決める。
#
# 入力:
#   data/processed/31_build_population_duckdb/<run_id>/candidate/hamamatsu_population_candidate.duckdb
#
# 出力:
#   data/processed/33_mark_known_area_changes_in_duckdb/<run_id>/marked/hamamatsu_population_marked.duckdb
#   data/processed/33_mark_known_area_changes_in_duckdb/<run_id>/audit/*.csv
#   data/processed/33_mark_known_area_changes_in_duckdb/<run_id>/process_manifest.json

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_31_RUN_DIR <- .population$input("31")

STOP_IF_INPUT_RUN_NOT_FOUND <- TRUE
STOP_IF_CANDIDATE_DUCKDB_MISSING <- TRUE
STOP_IF_POPULATION_LONG_MISSING <- TRUE
STOP_IF_AREA_SET_CHANGES_CLASSIFIED_MISSING <- FALSE
STOP_IF_NO_MARK_TABLE_CREATED <- TRUE

# classification がこの集合に含まれる場合、書き出し時の判断が必要とみなす。
# spelling_variant は原則 area_name_alias_rules.csv に昇格してから31工程で正規化する想定なので、ここでは通常 false とする。
EXPORT_DECISION_CLASSIFICATIONS <- c(
  "district_reassignment",
  "residential_addressing",
  "boundary_change",
  "split_merge",
  "ward_prefix_variant",
  "municipal_reorganization",
  "known_area_set_change"
)

# =========================
# パッケージ・共通関数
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

SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()


has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_31_root <- function(root) dir.exists(file.path(root, "data", "processed", "31_build_population_duckdb"))


mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
rel_path <- function(path, base) {
  path <- norm_path(path); base <- sub("/$", "", norm_path(base)); prefix <- paste0(base, "/")
  if (startsWith(path, prefix)) substring(path, nchar(prefix) + 1L) else path
}
sha256_file <- function(path) digest::digest(file = path, algo = "sha256", serialize = FALSE)
script_sha256 <- function(path) if (is.na(path) || !file.exists(path)) NA_character_ else sha256_file(path)

empty_df <- function(cols) {
  as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols), stringsAsFactors = FALSE)
}

write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path)); path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, open = "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({ utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = ""); ok <- TRUE }, finally = { try(close(con), silent = TRUE) })
  if (!ok || !file.exists(tmp)) stop("CSV一時ファイルの作成に失敗しました: ", tmp, call. = FALSE)
  size <- file.info(tmp)$size
  bytes <- if (!is.na(size) && size > 0) readBin(tmp, what = "raw", n = size) else raw(0)
  out <- file(path, open = "wb")
  tryCatch({ writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out); if (length(bytes) > 0) writeBin(bytes, out) }, finally = { try(close(out), silent = TRUE); try(unlink(tmp), silent = TRUE) })
  invisible(path)
}

write_json_pretty <- function(x, path) {
  mkdir_p(dirname(path))
  jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
}

write_text_utf8 <- function(lines, path) {
  mkdir_p(dirname(path))
  con <- file(path, open = "w", encoding = "UTF-8")
  tryCatch(writeLines(lines, con, useBytes = TRUE), finally = try(close(con), silent = TRUE))
  invisible(path)
}

latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

table_exists <- function(con, table_name) {
  out <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))
  nrow(out) > 0
}

db_nrow <- function(con, table_name) {
  if (!table_exists(con, table_name)) return(NA_integer_)
  as.integer(DBI::dbGetQuery(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', table_name))$n[1])
}

ensure_cols <- function(df, cols) {
  for (cc in cols) if (!cc %in% names(df)) df[[cc]] <- ""
  df[, cols, drop = FALSE]
}

# =========================
# 入出力
# =========================
PROJECT_ROOT <- .population$workspace
DATA_ROOT <- file.path(PROJECT_ROOT, "data")
PROCESSED_ROOT <- file.path(DATA_ROOT, "processed")
STEP31_ROOT <- file.path(PROCESSED_ROOT, "31_build_population_duckdb")
STEP33_ROOT <- file.path(PROCESSED_ROOT, "33_mark_known_area_changes_in_duckdb")

if (is.null(INPUT_31_RUN_DIR)) {
  INPUT_31_RUN_DIR <- latest_run_dir(STEP31_ROOT, c("process_manifest.json", file.path("candidate", .population$db_name("_candidate"))))
} else {
  INPUT_31_RUN_DIR <- norm_path(INPUT_31_RUN_DIR)
}

input_run_id <- basename(INPUT_31_RUN_DIR)
run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP33_ROOT, run_id)
marked_dir <- file.path(run_root, "marked")
audit_dir <- file.path(run_root, "audit")
mkdir_p(marked_dir); mkdir_p(audit_dir)

input_duckdb <- file.path(INPUT_31_RUN_DIR, "candidate", .population$db_name("_candidate"))
if (STOP_IF_CANDIDATE_DUCKDB_MISSING && !file.exists(input_duckdb)) stop("31工程candidate DuckDBが見つかりません: ", input_duckdb, call. = FALSE)

output_duckdb <- file.path(marked_dir, .population$db_name("_marked"))
if (file.exists(output_duckdb)) stop("出力DuckDBが既に存在します。上書き防止で停止します: ", output_duckdb, call. = FALSE)
file.copy(input_duckdb, output_duckdb, overwrite = FALSE)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = output_duckdb, read_only = FALSE)
.population$track_connection(con)

if (STOP_IF_POPULATION_LONG_MISSING && !table_exists(con, "population_long")) stop("population_long テーブルがありません。", call. = FALSE)
if (STOP_IF_AREA_SET_CHANGES_CLASSIFIED_MISSING && !table_exists(con, "area_set_changes_classified")) stop("area_set_changes_classified テーブルがありません。", call. = FALSE)

# =========================
# area_set_changes_classified を正規化して、mark rule テーブルを作る
# =========================
rule_cols <- c(
  "source_workbook", "source_sheet", "reference_sheet", "change_type", "area_name", "area_level",
  "classification", "canonical_area_name", "action", "valid_from", "valid_to", "confidence", "rule_note", "is_classified"
)

if (table_exists(con, "area_set_changes_classified")) {
  rules <- DBI::dbReadTable(con, "area_set_changes_classified")
  rules <- ensure_cols(rules, rule_cols)
} else {
  rules <- empty_df(rule_cols)
}

rules <- rules[as.character(rules$is_classified) == "TRUE", , drop = FALSE]
for (cc in names(rules)) rules[[cc]] <- as.character(rules[[cc]])
rules[is.na(rules)] <- ""

if (nrow(rules) > 0) {
  rules$mark_rule_id <- sprintf("KAC_%06d", seq_len(nrow(rules)))
  rules$requires_export_decision <- ifelse(rules$classification %in% EXPORT_DECISION_CLASSIFICATIONS, "TRUE", "FALSE")
  rules$mark_note <- ifelse(
    rules$requires_export_decision == "TRUE",
    "known_area_set_changes.csvで既知化済み。ただし書き出し時の扱いをexport_area_treatment_rules.csvで判断する対象。",
    "known_area_set_changes.csvで既知化済み。通常は書き出し時の再配置判断を要しない。"
  )
  rules <- rules[, c("mark_rule_id", rule_cols, "requires_export_decision", "mark_note"), drop = FALSE]
} else {
  rules <- empty_df(c("mark_rule_id", rule_cols, "requires_export_decision", "mark_note"))
}

DBI::dbWriteTable(con, "area_change_mark_rules", rules, overwrite = TRUE)
write_csv_utf8(rules, file.path(audit_dir, "area_change_mark_rules.csv"))

# =========================
# population_long へは触れず、該当人口行を別テーブルとしてマーキング
# =========================
DBI::dbExecute(con, "DROP TABLE IF EXISTS population_area_change_marks")
DBI::dbExecute(con, "
CREATE TABLE population_area_change_marks AS
SELECT
  r.mark_rule_id,
  p.dataset_run_id,
  p.yyyy_mm,
  p.date,
  p.source_workbook,
  p.source_sheet,
  p.area_name,
  p.area_name_raw,
  p.area_level,
  p.district_name AS observed_district_name,
  r.reference_sheet,
  r.change_type,
  r.classification,
  r.canonical_area_name,
  r.action,
  r.valid_from,
  r.valid_to,
  r.confidence,
  r.rule_note,
  r.requires_export_decision,
  r.mark_note,
  p.sex,
  p.age,
  p.age_label,
  p.population_status
FROM population_long p
INNER JOIN area_change_mark_rules r
  ON p.source_workbook = r.source_workbook
 AND p.source_sheet = r.source_sheet
 AND p.area_level = r.area_level
 AND p.area_name = r.area_name
")

DBI::dbExecute(con, "DROP VIEW IF EXISTS population_long_with_change_marks")
DBI::dbExecute(con, "
CREATE VIEW population_long_with_change_marks AS
SELECT
  p.*,
  COALESCE(m.change_mark_count, 0) AS change_mark_count,
  COALESCE(m.requires_export_decision, 'FALSE') AS requires_export_decision
FROM population_long p
LEFT JOIN (
  SELECT
    dataset_run_id, yyyy_mm, source_workbook, source_sheet, area_level, area_name, sex, age,
    COUNT(*) AS change_mark_count,
    CASE WHEN SUM(CASE WHEN requires_export_decision = 'TRUE' THEN 1 ELSE 0 END) > 0 THEN 'TRUE' ELSE 'FALSE' END AS requires_export_decision
  FROM population_area_change_marks
  GROUP BY dataset_run_id, yyyy_mm, source_workbook, source_sheet, area_level, area_name, sex, age
) m
  ON p.dataset_run_id = m.dataset_run_id
 AND p.yyyy_mm = m.yyyy_mm
 AND p.source_workbook = m.source_workbook
 AND p.source_sheet = m.source_sheet
 AND p.area_level = m.area_level
 AND p.area_name = m.area_name
 AND p.sex = m.sex
 AND p.age = m.age
")

DBI::dbExecute(con, "DROP TABLE IF EXISTS area_change_mark_summary")
DBI::dbExecute(con, "
CREATE TABLE area_change_mark_summary AS
SELECT
  classification,
  action,
  requires_export_decision,
  COUNT(*) AS marked_population_rows,
  COUNT(DISTINCT area_name) AS marked_area_count,
  MIN(yyyy_mm) AS first_yyyy_mm,
  MAX(yyyy_mm) AS last_yyyy_mm
FROM population_area_change_marks
GROUP BY classification, action, requires_export_decision
ORDER BY classification, action, requires_export_decision
")

DBI::dbExecute(con, "DROP TABLE IF EXISTS export_decision_required_area_marks")
DBI::dbExecute(con, "
CREATE TABLE export_decision_required_area_marks AS
SELECT DISTINCT
  mark_rule_id,
  area_name,
  area_level,
  observed_district_name,
  classification,
  action,
  valid_from,
  valid_to,
  confidence,
  rule_note,
  MIN(yyyy_mm) OVER (PARTITION BY mark_rule_id) AS first_yyyy_mm,
  MAX(yyyy_mm) OVER (PARTITION BY mark_rule_id) AS last_yyyy_mm
FROM population_area_change_marks
WHERE requires_export_decision = 'TRUE'
")

mark_rows <- db_nrow(con, "population_area_change_marks")
summary <- DBI::dbReadTable(con, "area_change_mark_summary")
required <- DBI::dbReadTable(con, "export_decision_required_area_marks")
write_csv_utf8(summary, file.path(audit_dir, "area_change_mark_summary.csv"))
write_csv_utf8(required, file.path(audit_dir, "export_decision_required_area_marks.csv"))

if (STOP_IF_NO_MARK_TABLE_CREATED && !table_exists(con, "population_area_change_marks")) stop("population_area_change_marks の作成に失敗しました。", call. = FALSE)

# DB内にも工程メタを残す
step_status <- data.frame(
  item = c("input_31_run_id", "area_change_mark_rules", "population_area_change_marks", "export_decision_required_area_marks"),
  value = c(input_run_id, as.character(nrow(rules)), as.character(mark_rows), as.character(nrow(required))),
  stringsAsFactors = FALSE
)
DBI::dbWriteTable(con, "step33_status", step_status, overwrite = TRUE)
write_csv_utf8(step_status, file.path(audit_dir, "step33_status.csv"))

try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)

process_manifest <- list(
  process = list(
    step_no = "33",
    step_name = "mark_known_area_changes_in_duckdb",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    script_sha256 = script_sha256(SCRIPT_PATH),
    input_31_run_dir = norm_path(INPUT_31_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    input_duckdb_sha256 = sha256_file(input_duckdb),
    output_duckdb = norm_path(output_duckdb),
    output_duckdb_sha256 = sha256_file(output_duckdb),
    status = "marked_without_rewriting_population_long"
  ),
  design = list(
    population_long_rewritten = FALSE,
    export_decision_classifications = EXPORT_DECISION_CLASSIFICATIONS,
    note = "この工程はknown_area_set_changes.csv由来の既知差分をマーキングするだけで、地区所属の再配置・町字統合・除外は行わない。"
  ),
  outputs = list(
    marked_duckdb = norm_path(output_duckdb),
    audit_dir = norm_path(audit_dir),
    area_change_mark_rules = norm_path(file.path(audit_dir, "area_change_mark_rules.csv")),
    export_decision_required_area_marks = norm_path(file.path(audit_dir, "export_decision_required_area_marks.csv"))
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

readme <- c(
  "33工程: mark_known_area_changes_in_duckdb",
  "",
  "目的:",
  "  31工程candidate DuckDB内の area_set_changes_classified を使い、known_area_set_changes.csvで既知化された町字集合差分を人口行へマーキングします。",
  "",
  "重要方針:",
  "  population_long は書き換えません。",
  "  どの字をどの地区へ入れるか、除外するか、統合するかはこの工程では決めません。",
  "  その判断は40代の書き出し工程で export_area_treatment_rules.csv により制御します。",
  "",
  "主なDBテーブル:",
  "  area_change_mark_rules: known_area_set_changes.csv由来の分類済みルール。",
  "  population_area_change_marks: 既知差分に該当した人口行。",
  "  population_long_with_change_marks: population_longにマーキング有無を付けたVIEW。元データは変更しません。",
  "  export_decision_required_area_marks: 書き出し時判断が必要な町字・地区の一覧。",
  "",
  "確認先:",
  "  audit/area_change_mark_summary.csv",
  "  audit/export_decision_required_area_marks.csv"
)
write_text_utf8(readme, file.path(run_root, "README_33_mark_known_area_changes_in_duckdb.txt"))

message("============================================================")
message("33工程 完了")
message("marked DuckDB: ", output_duckdb)
message("population_area_change_marks: ", mark_rows)
message("export decision required rules: ", nrow(required))
message("audit: ", audit_dir)
message("============================================================")
