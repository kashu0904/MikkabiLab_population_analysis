# -*- coding: UTF-8 -*-
# 40_地域別の人口データ出力ルールと順序表の原案を作成.R
# v1.1-indicator-definitions-r
#
# 目的:
#   40代のCSV/RDS書き出し工程で使うmetadataテンプレートを作る。
#
# 作成するmetadata:
#   metadata/export_profiles.yml
#   metadata/export_area_treatment_rules.csv
#   metadata/area_export_order.csv
#   metadata/README_export_system.md
#
# 方針:
#   - 30代DuckDBでは人口データを書き換えない。
#   - known_area_set_changes.csv に該当するものは33工程でマーキング済み。
#   - 40代では export_profiles.yml と export_area_treatment_rules.csv により、書き出し時の扱いを制御する。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_35_RUN_DIR <- .population$input("35")
OVERWRITE_EXISTING_METADATA <- FALSE

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
}
ensure_package("DBI"); ensure_package("duckdb"); ensure_package("digest"); ensure_package("jsonlite")

SCRIPT_PATH <- .population$script; SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_35_root <- function(root) dir.exists(file.path(root, "data", "processed", "35_build_derived_tables_observed"))
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
write_text_utf8 <- function(lines, path) { mkdir_p(dirname(path)); con <- file(path, "w", encoding = "UTF-8"); tryCatch(writeLines(lines, con, useBytes = TRUE), finally = try(close(con), silent = TRUE)) }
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
latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) return(NA_character_)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) return(NA_character_)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}
table_exists <- function(con, table_name) nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0

PROJECT_ROOT <- .population$workspace
METADATA_ROOT <- file.path(PROJECT_ROOT, "metadata")
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP35_ROOT <- file.path(PROCESSED_ROOT, "35_build_derived_tables_observed")
STEP40_ROOT <- file.path(PROCESSED_ROOT, "40_prepare_export_profiles")
mkdir_p(METADATA_ROOT)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(STEP40_ROOT, run_id)
audit_dir <- file.path(run_root, "audit")
mkdir_p(audit_dir)

export_profiles_path <- file.path(METADATA_ROOT, "export_profiles.yml")
treatment_rules_path <- file.path(METADATA_ROOT, "export_area_treatment_rules.csv")
area_order_path <- file.path(METADATA_ROOT, "area_export_order.csv")
readme_path <- file.path(METADATA_ROOT, "README_export_system.md")

write_if_allowed <- function(lines, path) {
  if (file.exists(path) && !OVERWRITE_EXISTING_METADATA) return(FALSE)
  write_text_utf8(lines, path); TRUE
}

export_profiles_lines <- c(
"# ============================================================",
"# export_profiles.yml",
"# 40代工程でCSV/RDSを書き出すための設定ファイルです。",
"#",
"# 重要:",
"#   - 高齢化率・平均年齢などの計算方法はここではなく metadata/indicator_definitions.R で管理します。",
"#   - このファイルは『どのテーブルを、どの列で、どの形式で書き出すか』だけを決めます。",
"#   - known_area_set_changes.csv に該当する町字・地区の扱いは known_area_change_handling で制御します。",
"# ============================================================",
"",
"profiles:",
"",
"  # ------------------------------------------------------------",
"  # 人口: 単歳人口。地区全体と地区内町字を同じファイルに入れる。",
"  # ------------------------------------------------------------",
"  population_age1_by_district:",
"    enabled: true",
"    source_table: \"mart_population_age1_observed\"",
"    split_by: \"export_district_name\"",
"    output_formats: [\"csv\", \"rds\"]",
"",
"    # include_rows:",
"    #   district_total = 地区全体行。area_level が district の行。",
"    #   member_area    = 地区内町字行。area_level が aza 等の行。",
"    include_rows: [\"district_total\", \"member_area\"]",
"",
"    # include_sexes:",
"    #   totalだけなら軽量。male/femaleも入れれば人口ピラミッド等に使いやすい。",
"    include_sexes: [\"total\", \"male\", \"female\"]",
"",
"    known_area_change_handling:",
"      # mode:",
"      #   strict:",
"      #     33工程で書き出し判断が必要とされた町字・地区が含まれ、",
"      #     export_area_treatment_rules.csv に明示ルールがない場合は停止する。本番向き。",
"      #",
"      #   observed_only:",
"      #     元データ上の地区所属のまま出力する。マーキング対象はログに残す。確認・試作向き。",
"      #",
"      #   apply_export_rules:",
"      #     export_area_treatment_rules.csv に書いたルールだけを出力時に適用する。実運用向き。",
"      mode: \"strict\"",
"      treatment_rules_file: \"metadata/export_area_treatment_rules.csv\"",
"      stop_if_unresolved: true",
"      write_treatment_log: true",
"",
"    columns:",
"      - dataset_run_id",
"      - yyyy_mm",
"      - date",
"      - export_district_name",
"      - area_role",
"      - area_level",
"      - area_sort_order",
"      - area_id",
"      - area_name_canonical",
"      - area_display_name",
"      - observed_district_name",
"      - sex",
"      - age",
"      - age_label",
"      - age_is_open_end",
"      - population",
"      - population_status",
"",
"  # ------------------------------------------------------------",
"  # 指標: 高齢化率・平均年齢等。人口ファイルとは分離する。",
"  # ------------------------------------------------------------",
"  indicators_by_district:",
"    enabled: true",
"    source_table: \"mart_population_indicators_observed\"",
"    split_by: \"export_district_name\"",
"    output_formats: [\"csv\", \"rds\"]",
"    include_rows: [\"district_total\", \"member_area\"]",
"    include_sexes: [\"total\"]",
"",
"    known_area_change_handling:",
"      mode: \"strict\"",
"      treatment_rules_file: \"metadata/export_area_treatment_rules.csv\"",
"      stop_if_unresolved: true",
"      write_treatment_log: true",
"",
"    columns:",
"      - dataset_run_id",
"      - yyyy_mm",
"      - date",
"      - export_district_name",
"      - area_role",
"      - area_level",
"      - area_sort_order",
"      - area_id",
"      - area_name_canonical",
"      - area_display_name",
"      - observed_district_name",
"      - sex",
"      - total_population",
"      - age_0_14_population",
"      - age_15_64_population",
"      - age_65_plus_population",
"      - age_75_plus_population",
"      - aging_rate",
"      - child_rate",
"      - working_age_rate",
"      - late_stage_elderly_rate",
"      - dependency_ratio",
"      - child_dependency_ratio",
"      - old_age_dependency_ratio",
"      - average_age",
"      - average_age_method",
"      - open_end_age_assumption",
"      - suppressed_cell_count",
"      - indicator_definition_sha256"
)
created_profiles <- write_if_allowed(export_profiles_lines, export_profiles_path)

rule_cols <- c("rule_id", "is_active", "profile_name", "area_name_canonical", "observed_district_name", "area_level", "valid_from", "valid_to", "known_change_classification", "treatment_action", "target_export_district_name", "include_in_export", "confidence", "evidence", "note")
if (!file.exists(treatment_rules_path) || OVERWRITE_EXISTING_METADATA) {
  write_csv_utf8(as.data.frame(setNames(replicate(length(rule_cols), character(0), simplify = FALSE), rule_cols), stringsAsFactors = FALSE), treatment_rules_path)
  created_treatment <- TRUE
} else created_treatment <- FALSE

# area_export_order.csv は、35工程DBがあれば初期案を作る。なければ空テンプレート。
order_cols <- c("export_district_name", "area_role", "area_level", "area_name_canonical", "area_sort_order", "is_active", "note")
order_df <- as.data.frame(setNames(replicate(length(order_cols), character(0), simplify = FALSE), order_cols), stringsAsFactors = FALSE)
if (is.null(INPUT_35_RUN_DIR)) INPUT_35_RUN_DIR <- latest_run_dir(STEP35_ROOT, c("process_manifest.json", file.path("duckdb", "hamamatsu_population_with_observed_marts.duckdb")))
if (!is.na(INPUT_35_RUN_DIR)) {
  db_path <- file.path(INPUT_35_RUN_DIR, "duckdb", "hamamatsu_population_with_observed_marts.duckdb")
  if (file.exists(db_path)) {
    con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
    if (table_exists(con, "mart_population_age1_observed")) {
      order_df <- DBI::dbGetQuery(con, "
        WITH base AS (
          SELECT DISTINCT
            district_name AS export_district_name,
            CASE WHEN area_level = 'district' THEN 'district_total' ELSE 'member_area' END AS area_role,
            area_level,
            area_name_canonical,
            MIN(COALESCE(TRY_CAST(block_index AS INTEGER), 9999)) AS min_block_index
          FROM mart_population_age1_observed
          GROUP BY district_name, area_role, area_level, area_name_canonical
        ), ranked AS (
          SELECT
            export_district_name, area_role, area_level, area_name_canonical,
            CASE WHEN area_role = 'district_total' THEN 0 ELSE ROW_NUMBER() OVER (PARTITION BY export_district_name, area_role ORDER BY min_block_index, area_name_canonical) END AS area_sort_order,
            'TRUE' AS is_active,
            CASE WHEN area_role = 'district_total' THEN '地区全体' ELSE '' END AS note
          FROM base
        )
        SELECT * FROM ranked ORDER BY export_district_name, area_sort_order, area_name_canonical
      ")
      for (cc in order_cols) if (!cc %in% names(order_df)) order_df[[cc]] <- ""
      order_df <- order_df[, order_cols, drop = FALSE]
    }
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
  }
}
if (!file.exists(area_order_path) || OVERWRITE_EXISTING_METADATA) { write_csv_utf8(order_df, area_order_path); created_order <- TRUE } else created_order <- FALSE

readme_lines <- c(
"# 40代CSV/RDS書き出しシステムの運用メモ",
"",
"## 基本方針",
"",
"30代DuckDBでは、元データ由来の人口データを書き換えない。",
"known_area_set_changes.csv に登録された町字集合差分は、33工程でマーキングするだけにする。",
"地区所属の再配置、除外、別地区ファイルへの包含は、40代の書き出し時だけ export_area_treatment_rules.csv に基づいて行う。",
"",
"## export_profiles.yml",
"",
"どのDuckDBテーブルを、どの列で、CSV/RDSへ書き出すかを定義する。",
"高齢化率・平均年齢などの計算方法は metadata/indicator_definitions.R で管理するため、export_profiles.ymlには書かない。",
"",
"## export_area_treatment_rules.csv",
"",
"33工程で requires_export_decision=TRUE とされた町字・地区について、書き出し時にどう扱うかを明示する。",
"主な treatment_action は keep_observed / include_in_target_export_district / exclude_from_export / manual_stop / split_required。",
"",
"## area_export_order.csv",
"",
"地区別CSV/RDS内で、地区全体と町字の並び順を固定するためのファイル。",
"area_sort_order=0 は地区全体、1以降は地区内町字に使う。",
"三ヶ日地区のように町字順序を固定したい場合は、このCSVを手動で調整する。"
)
created_readme <- write_if_allowed(readme_lines, readme_path)

status <- data.frame(
  item = c("export_profiles.yml", "export_area_treatment_rules.csv", "area_export_order.csv", "README_export_system.md"),
  path = c(norm_path(export_profiles_path), norm_path(treatment_rules_path), norm_path(area_order_path), norm_path(readme_path)),
  created_or_overwritten = c(as.character(created_profiles), as.character(created_treatment), as.character(created_order), as.character(created_readme)),
  stringsAsFactors = FALSE
)
write_csv_utf8(status, file.path(audit_dir, "metadata_creation_status.csv"))
write_json_pretty(list(process = list(step_no = "40", step_name = "prepare_export_profiles", run_id = run_id, executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), project_root = norm_path(PROJECT_ROOT))), file.path(run_root, "process_manifest.json"))

message("============================================================")
message("40工程 完了")
message("metadata: ", METADATA_ROOT)
message("audit: ", audit_dir)
message("============================================================")
