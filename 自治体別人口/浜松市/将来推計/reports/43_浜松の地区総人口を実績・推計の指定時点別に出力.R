# -*- coding: UTF-8 -*-
# 43_浜松の地区総人口を実績・推計の指定時点別に出力.R
# v1.0
#
# 目的:
#   42工程とは別系統で、各地区の総人口だけを一覧化して書き出す。
#
# 出力:
#   - 2006年・2025年・2026年の実績人口 observed
#   - 将来推計人口 projected
#   - method / scenario を保持
#   - 縦持ちCSV/RDS、横持ちCSV/RDSを両方出力
#
# 前提:
#   - 36工程 DuckDB を読む。
#   - 42工程本体は改修しない。
#   - 地区単位 area_level = district、sex = total を基本とする。
#
# 使い方:
#   Rscript --vanilla scripts/43_浜松の地区総人口を実績・推計の指定時点別に出力.R

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
INPUT_36_RUN_DIR <- .population$input("36")

# =========================
# 43工程 出力設定
# =========================

TARGET_OBSERVED_YYYY_MM <- c("2006-04", "2025-04", "2026-04")

# NULL の場合は、36工程の projected table に存在する対象月をすべて出す。
TARGET_PROJECTED_YYYY_MM <- NULL

# TARGET_PROJECTED_YYYY_MM が NULL の場合だけ使う。
PROJECTED_YYYY_MM_FROM <- "2030-04"

# 4月人口だけ出す。10月も出したい場合は c("04", "10")。
TARGET_MONTHS <- c("04")

# 空なら全地区。例: c("三ヶ日地区", "引佐地区", "細江地区")
TARGET_DISTRICTS <- character(0)

# 空なら全method/scenario。
TARGET_METHODS <- c("weighted_recent", "simple_mean")
TARGET_SCENARIOS <- c("low", "mid", "high")

OUTPUT_FORMATS <- c("csv", "rds")

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("DBI")
ensure_package("duckdb")
ensure_package("jsonlite")


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()


has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_36_root <- function(root) dir.exists(file.path(root, "data", "processed", "36_build_population_projection_duckdb"))


project_root_from_36_root <- function(step_root) dirname(dirname(dirname(step_root)))


mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
sql_quote <- function(x) paste0("'", gsub("'", "''", as.character(x)), "'")
sql_in <- function(x) paste(sql_quote(x), collapse = ",")
sql_string_literal <- function(x) paste0("'", gsub("'", "''", as.character(x)), "'")

write_json_pretty <- function(x, path) {
  mkdir_p(dirname(path))
  jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
}

write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = try(close(con), silent = TRUE))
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

latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

table_exists <- function(con, table_name) {
  nrow(DBI::dbGetQuery(
    con,
    "SELECT table_name FROM information_schema.tables WHERE table_name = ?",
    params = list(table_name)
  )) > 0
}

table_cols <- function(con, table_name) {
  x <- DBI::dbGetQuery(con, sprintf("SELECT * FROM %s LIMIT 0", table_name))
  names(x)
}

safe_file_name <- function(x) {
  x <- gsub("[\\/:*?\"<>|]", "_", x)
  x <- gsub("\\s+", "_", x)
  x
}

# =========================
# 地区出力順
# =========================

DISTRICT_OUTPUT_AREAS <- c(
  "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区",
  "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区",
  "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区",
  "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区", "花川地区"
)

district_order_case_sql <- function(col = "district_name") {
  parts <- vapply(seq_along(DISTRICT_OUTPUT_AREAS), function(i) {
    sprintf("WHEN %s = %s THEN %d", col, sql_quote(DISTRICT_OUTPUT_AREAS[i]), i)
  }, character(1))
  paste("CASE", paste(parts, collapse = " "), "ELSE 9999 END")
}

# =========================
# 入力準備
# =========================

PROJECT_ROOT <- .population$workspace
PROCESSED_ROOT <- file.path(PROJECT_ROOT, "data", "processed")
STEP36_ROOT <- file.path(PROCESSED_ROOT, "36_build_population_projection_duckdb")
EXPORT_ROOT <- file.path(PROJECT_ROOT, "data", "exports", "43_district_total_population_summary")

if (is.null(INPUT_36_RUN_DIR)) {
  INPUT_36_RUN_DIR <- latest_run_dir(
    STEP36_ROOT,
    c("process_manifest.json", file.path("duckdb", "hamamatsu_population_with_projection.duckdb"))
  )
}

input_run_id <- basename(INPUT_36_RUN_DIR)
input_duckdb <- file.path(INPUT_36_RUN_DIR, "duckdb", "hamamatsu_population_with_projection.duckdb")
if (!file.exists(input_duckdb)) stop("36工程 DuckDB が見つかりません: ", input_duckdb, call. = FALSE)

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(EXPORT_ROOT, run_id)
csv_dir <- file.path(run_root, "csv")
rds_dir <- file.path(run_root, "rds")
audit_dir <- file.path(run_root, "audit")
mkdir_p(csv_dir)
mkdir_p(rds_dir)
mkdir_p(audit_dir)

con <- DBI::dbConnect(duckdb::duckdb(), dbdir = input_duckdb, read_only = TRUE)
.population$track_connection(con)

message("============================================================")
message("43工程 地区別総人口サマリー出力を開始")
message("INPUT_36_RUN_DIR: ", INPUT_36_RUN_DIR)
message("EXPORT_ROOT: ", run_root)
message("============================================================")

all_tables <- DBI::dbGetQuery(con, "
  SELECT table_name
  FROM information_schema.tables
  WHERE table_schema = 'main'
  ORDER BY table_name
")$table_name

write_csv_utf8(data.frame(table_name = all_tables, stringsAsFactors = FALSE), file.path(audit_dir, "duckdb_tables.csv"))

pick_first_existing <- function(candidates) {
  x <- candidates[candidates %in% all_tables]
  if (length(x) == 0) return(NA_character_)
  x[1]
}

projected_indicator_table <- pick_first_existing(c("mart_population_indicators_projected", "population_indicators_projected"))
projected_age3_table      <- pick_first_existing(c("mart_population_age3_projected", "population_age3_projected"))
projected_age5_table      <- pick_first_existing(c("mart_population_age5_projected", "population_age5_projected"))

observed_indicator_table <- pick_first_existing(c("mart_population_indicators_observed", "mart_population_indicators", "population_indicators_observed", "population_indicators"))
observed_age3_table      <- pick_first_existing(c("mart_population_age3_observed", "mart_population_age3", "population_age3_observed", "population_age3"))
observed_age5_table      <- pick_first_existing(c("mart_population_age5_observed", "mart_population_age5", "population_age5_observed", "population_age5"))

# =========================
# SQL生成
# =========================

make_projected_sql <- function() {
  if (!is.na(projected_indicator_table)) {
    cols <- table_cols(con, projected_indicator_table)
    pop_col <- if ("total_population_rounded" %in% cols) "total_population_rounded" else if ("total_population" %in% cols) "total_population" else NA_character_
    if (!is.na(pop_col)) {
      return(list(
        source_table = projected_indicator_table,
        source_type = "indicator_total_population",
        sql = sprintf("
          SELECT
            yyyy_mm,
            'projected' AS data_type,
            method,
            scenario,
            district_name,
            area_name_canonical AS area_name,
            %s AS district_order,
            CAST(%s AS DOUBLE) AS total_population,
            CAST(ROUND(CAST(%s AS DOUBLE)) AS BIGINT) AS total_population_rounded,
            %s AS source_table,
            'indicator_total_population' AS source_type
          FROM %s
          WHERE area_level = 'district'
            AND sex = 'total'
        ",
        district_order_case_sql("district_name"),
        pop_col,
        pop_col,
        sql_string_literal(projected_indicator_table),
        projected_indicator_table)
      ))
    }
  }

  if (!is.na(projected_age3_table)) {
    cols <- table_cols(con, projected_age3_table)
    pop_col <- if ("population_rounded" %in% cols) "population_rounded" else if ("population" %in% cols) "population" else NA_character_
    if (!is.na(pop_col)) {
      return(list(
        source_table = projected_age3_table,
        source_type = "sum_age3_population",
        sql = sprintf("
          SELECT
            yyyy_mm,
            'projected' AS data_type,
            method,
            scenario,
            district_name,
            area_name_canonical AS area_name,
            %s AS district_order,
            SUM(CAST(%s AS DOUBLE)) AS total_population,
            CAST(ROUND(SUM(CAST(%s AS DOUBLE))) AS BIGINT) AS total_population_rounded,
            %s AS source_table,
            'sum_age3_population' AS source_type
          FROM %s
          WHERE area_level = 'district'
            AND sex = 'total'
          GROUP BY yyyy_mm, method, scenario, district_name, area_name_canonical
        ",
        district_order_case_sql("district_name"),
        pop_col,
        pop_col,
        sql_string_literal(projected_age3_table),
        projected_age3_table)
      ))
    }
  }

  if (!is.na(projected_age5_table)) {
    cols <- table_cols(con, projected_age5_table)
    pop_col <- if ("population_rounded" %in% cols) "population_rounded" else if ("population" %in% cols) "population" else NA_character_
    if (!is.na(pop_col)) {
      return(list(
        source_table = projected_age5_table,
        source_type = "sum_age5_population",
        sql = sprintf("
          SELECT
            yyyy_mm,
            'projected' AS data_type,
            method,
            scenario,
            district_name,
            area_name_canonical AS area_name,
            %s AS district_order,
            SUM(CAST(%s AS DOUBLE)) AS total_population,
            CAST(ROUND(SUM(CAST(%s AS DOUBLE))) AS BIGINT) AS total_population_rounded,
            %s AS source_table,
            'sum_age5_population' AS source_type
          FROM %s
          WHERE area_level = 'district'
            AND sex = 'total'
          GROUP BY yyyy_mm, method, scenario, district_name, area_name_canonical
        ",
        district_order_case_sql("district_name"),
        pop_col,
        pop_col,
        sql_string_literal(projected_age5_table),
        projected_age5_table)
      ))
    }
  }

  stop("将来推計の総人口を取得できるテーブルが見つかりません。mart_population_indicators_projected / age3 / age5 を確認してください。", call. = FALSE)
}

make_observed_sql <- function() {
  if (!is.na(observed_indicator_table)) {
    cols <- table_cols(con, observed_indicator_table)
    pop_col <- if ("total_population_rounded" %in% cols) "total_population_rounded" else if ("total_population" %in% cols) "total_population" else NA_character_
    has_method <- "method" %in% cols
    has_scenario <- "scenario" %in% cols
    if (!is.na(pop_col)) {
      return(list(
        source_table = observed_indicator_table,
        source_type = "indicator_total_population",
        sql = sprintf("
          SELECT
            yyyy_mm,
            'observed' AS data_type,
            %s AS method,
            %s AS scenario,
            district_name,
            area_name_canonical AS area_name,
            %s AS district_order,
            CAST(%s AS DOUBLE) AS total_population,
            CAST(ROUND(CAST(%s AS DOUBLE)) AS BIGINT) AS total_population_rounded,
            %s AS source_table,
            'indicator_total_population' AS source_type
          FROM %s
          WHERE area_level = 'district'
            AND sex = 'total'
        ",
        if (has_method) "method" else "'observed'",
        if (has_scenario) "scenario" else "'observed'",
        district_order_case_sql("district_name"),
        pop_col,
        pop_col,
        sql_string_literal(observed_indicator_table),
        observed_indicator_table)
      ))
    }
  }

  if (!is.na(observed_age3_table)) {
    cols <- table_cols(con, observed_age3_table)
    pop_col <- if ("population_rounded" %in% cols) "population_rounded" else if ("population" %in% cols) "population" else NA_character_
    if (!is.na(pop_col)) {
      return(list(
        source_table = observed_age3_table,
        source_type = "sum_age3_population",
        sql = sprintf("
          SELECT
            yyyy_mm,
            'observed' AS data_type,
            'observed' AS method,
            'observed' AS scenario,
            district_name,
            area_name_canonical AS area_name,
            %s AS district_order,
            SUM(CAST(%s AS DOUBLE)) AS total_population,
            CAST(ROUND(SUM(CAST(%s AS DOUBLE))) AS BIGINT) AS total_population_rounded,
            %s AS source_table,
            'sum_age3_population' AS source_type
          FROM %s
          WHERE area_level = 'district'
            AND sex = 'total'
          GROUP BY yyyy_mm, district_name, area_name_canonical
        ",
        district_order_case_sql("district_name"),
        pop_col,
        pop_col,
        sql_string_literal(observed_age3_table),
        observed_age3_table)
      ))
    }
  }

  if (!is.na(observed_age5_table)) {
    cols <- table_cols(con, observed_age5_table)
    pop_col <- if ("population_rounded" %in% cols) "population_rounded" else if ("population" %in% cols) "population" else NA_character_
    if (!is.na(pop_col)) {
      return(list(
        source_table = observed_age5_table,
        source_type = "sum_age5_population",
        sql = sprintf("
          SELECT
            yyyy_mm,
            'observed' AS data_type,
            'observed' AS method,
            'observed' AS scenario,
            district_name,
            area_name_canonical AS area_name,
            %s AS district_order,
            SUM(CAST(%s AS DOUBLE)) AS total_population,
            CAST(ROUND(SUM(CAST(%s AS DOUBLE))) AS BIGINT) AS total_population_rounded,
            %s AS source_table,
            'sum_age5_population' AS source_type
          FROM %s
          WHERE area_level = 'district'
            AND sex = 'total'
          GROUP BY yyyy_mm, district_name, area_name_canonical
        ",
        district_order_case_sql("district_name"),
        pop_col,
        pop_col,
        sql_string_literal(observed_age5_table),
        observed_age5_table)
      ))
    }
  }

  warning("実績人口を取得できるテーブルが見つかりません。2006・2025・2026は出力されません。")
  list(
    source_table = NA_character_,
    source_type = NA_character_,
    sql = "
      SELECT
        CAST(NULL AS VARCHAR) AS yyyy_mm,
        CAST(NULL AS VARCHAR) AS data_type,
        CAST(NULL AS VARCHAR) AS method,
        CAST(NULL AS VARCHAR) AS scenario,
        CAST(NULL AS VARCHAR) AS district_name,
        CAST(NULL AS VARCHAR) AS area_name,
        CAST(NULL AS INTEGER) AS district_order,
        CAST(NULL AS DOUBLE) AS total_population,
        CAST(NULL AS BIGINT) AS total_population_rounded,
        CAST(NULL AS VARCHAR) AS source_table,
        CAST(NULL AS VARCHAR) AS source_type
      WHERE FALSE
    "
  )
}

projected_source <- make_projected_sql()
observed_source <- make_observed_sql()

all_sql <- sprintf("
  WITH observed AS (
    %s
  ),
  projected AS (
    %s
  )
  SELECT * FROM observed
  UNION ALL
  SELECT * FROM projected
", observed_source$sql, projected_source$sql)

long <- DBI::dbGetQuery(con, all_sql)

# =========================
# R側フィルタ
# =========================

if (nrow(long) > 0) {
  long$yyyy_mm <- as.character(long$yyyy_mm)
  long$data_type <- as.character(long$data_type)
  long$method <- as.character(long$method)
  long$scenario <- as.character(long$scenario)
  long$district_name <- as.character(long$district_name)
  long$area_name <- as.character(long$area_name)

  keep <- rep(TRUE, nrow(long))

  observed_keep <- long$data_type == "observed" & long$yyyy_mm %in% TARGET_OBSERVED_YYYY_MM

  if (is.null(TARGET_PROJECTED_YYYY_MM)) {
    projected_keep <- long$data_type == "projected" &
      long$yyyy_mm >= PROJECTED_YYYY_MM_FROM &
      substr(long$yyyy_mm, 6, 7) %in% TARGET_MONTHS
  } else {
    projected_keep <- long$data_type == "projected" & long$yyyy_mm %in% TARGET_PROJECTED_YYYY_MM
  }

  keep <- observed_keep | projected_keep

  if (length(TARGET_DISTRICTS) > 0) {
    keep <- keep & long$district_name %in% TARGET_DISTRICTS
  }

  if (length(TARGET_METHODS) > 0) {
    keep <- keep & (long$data_type == "observed" | long$method %in% TARGET_METHODS)
  }

  if (length(TARGET_SCENARIOS) > 0) {
    keep <- keep & (long$data_type == "observed" | long$scenario %in% TARGET_SCENARIOS)
  }

  long <- long[keep, , drop = FALSE]
}

if (nrow(long) > 0) {
  long <- long[order(long$district_order, long$district_name, long$yyyy_mm, long$data_type, long$method, long$scenario), , drop = FALSE]

  long$value_key <- ifelse(
    long$data_type == "observed",
    paste0("observed_", gsub("-", "_", long$yyyy_mm)),
    paste0("projected_", gsub("-", "_", long$yyyy_mm), "_", long$method, "_", long$scenario)
  )

  long <- long[, c(
    "yyyy_mm", "data_type", "method", "scenario",
    "district_order", "district_name", "area_name",
    "total_population", "total_population_rounded",
    "value_key", "source_table", "source_type"
  ), drop = FALSE]
}

# =========================
# 横持ち作成
# =========================

if (nrow(long) > 0) {
  wide_src <- long[, c("district_order", "district_name", "area_name", "value_key", "total_population_rounded"), drop = FALSE]
  wide <- stats::reshape(
    wide_src,
    idvar = c("district_order", "district_name", "area_name"),
    timevar = "value_key",
    direction = "wide"
  )
  names(wide) <- sub("^total_population_rounded\\.", "", names(wide))
  wide <- wide[order(wide$district_order, wide$district_name), , drop = FALSE]
} else {
  wide <- data.frame()
}

# =========================
# 欠損チェック
# =========================

missing_observed <- data.frame()
if (length(TARGET_OBSERVED_YYYY_MM) > 0) {
  observed_dates_found <- sort(unique(long$yyyy_mm[long$data_type == "observed"]))
  missing_dates <- setdiff(TARGET_OBSERVED_YYYY_MM, observed_dates_found)
  if (length(missing_dates) > 0) {
    missing_observed <- data.frame(
      missing_observed_yyyy_mm = missing_dates,
      note = "指定した実績年月がDuckDB内に見つからない、または地区単位・sex=totalで取得できません。",
      stringsAsFactors = FALSE
    )
    warning("指定した実績年月の一部が見つかりません: ", paste(missing_dates, collapse = ", "))
  }
}

# =========================
# 書き出し
# =========================

base_name <- "43_district_total_population_summary"

if ("csv" %in% OUTPUT_FORMATS) {
  write_csv_utf8(long, file.path(csv_dir, paste0(base_name, "_long.csv")))
  write_csv_utf8(wide, file.path(csv_dir, paste0(base_name, "_wide.csv")))
  write_csv_utf8(missing_observed, file.path(audit_dir, "missing_requested_observed_yyyy_mm.csv"))
}

if ("rds" %in% OUTPUT_FORMATS) {
  saveRDS(long, file.path(rds_dir, paste0(base_name, "_long.rds")), compress = FALSE)
  saveRDS(wide, file.path(rds_dir, paste0(base_name, "_wide.rds")), compress = FALSE)
}

manifest <- data.frame(
  file_label = c("long", "wide"),
  file_type = "csv",
  path = c(
    norm_path(file.path(csv_dir, paste0(base_name, "_long.csv"))),
    norm_path(file.path(csv_dir, paste0(base_name, "_wide.csv")))
  ),
  n_rows = c(nrow(long), nrow(wide)),
  n_cols = c(ncol(long), ncol(wide)),
  stringsAsFactors = FALSE
)
write_csv_utf8(manifest, file.path(audit_dir, "export_manifest.csv"))

process_manifest <- list(
  process = list(
    step_no = "43",
    step_name = "export_district_total_population_summary",
    run_id = run_id,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = norm_path(PROJECT_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) norm_path(SCRIPT_PATH) else NA_character_,
    input_36_run_dir = norm_path(INPUT_36_RUN_DIR),
    input_duckdb = norm_path(input_duckdb),
    output_dir = norm_path(run_root),
    status = "district_total_population_summary_created"
  ),
  input_tables = list(
    observed_source_table = observed_source$source_table,
    observed_source_type = observed_source$source_type,
    projected_source_table = projected_source$source_table,
    projected_source_type = projected_source$source_type
  ),
  export_settings = list(
    target_observed_yyyy_mm = TARGET_OBSERVED_YYYY_MM,
    target_projected_yyyy_mm = TARGET_PROJECTED_YYYY_MM,
    projected_yyyy_mm_from = PROJECTED_YYYY_MM_FROM,
    target_months = TARGET_MONTHS,
    target_districts = TARGET_DISTRICTS,
    target_methods = TARGET_METHODS,
    target_scenarios = TARGET_SCENARIOS,
    output_formats = OUTPUT_FORMATS
  ),
  design = list(
    step_42_unchanged = TRUE,
    separate_system = TRUE,
    district_total_only = TRUE,
    observed_and_projected_combined = TRUE,
    long_and_wide_created = TRUE,
    method_and_scenario_preserved_for_projected = TRUE
  )
)
write_json_pretty(process_manifest, file.path(run_root, "process_manifest.json"))

try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
con <- NULL

message("============================================================")
message("43工程 完了")
message("exports: ", run_root)
message("long rows: ", nrow(long))
message("wide rows: ", nrow(wide))
message("audit: ", audit_dir)
message("============================================================")
