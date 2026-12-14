# -*- coding: UTF-8 -*-
# 43_export_seminar_ai_population_csv_simple_low_sex.R
# v1.5.0-simple-low-sex
#
# 目的:
#   セミナー後半の公開デモ・参加者配布に使う、AI添付用の軽量人口CSVを作成する。
#
# この版の重要方針:
#   - 41工程・42工程のCSV出力を前提にしない。
#   - 36工程DBがある場合は、36工程DBを最優先で使う。
#     理由: 36工程は35工程DBをコピーして projected mart を追加するため、
#           36工程DBには observed mart と projected mart の両方が入っている。
#   - 36工程DBが無い場合は、35工程DBだけで実績値CSVを出す。
#   - data/processed/... の固定パスを前提にしない。
#   - getwd()、スクリプト所在フォルダ、その近い親階層を起点にDuckDBを探索する。
#   - 親階層のうち、data/metadata/工程スクリプト等の手がかりが無い巨大フォルダは再帰探索しない。
#
# 主な入力候補:
#   35工程: hamamatsu_population_with_observed_marts.duckdb
#   36工程: hamamatsu_population_with_projection.duckdb
#
# 主な出力:
#   <出力先>/43_seminar_ai_population_csv/<run_id>/csv/
#     00_csv_data_dictionary_simple.csv
#     01_population_summary_district_simple.csv
#     02_population_age5_district_simple.csv
#     03_population_summary_with_aza_simple.csv
#     04_population_age5_with_aza_simple.csv
#     README_使い方.txt
#
# 注意:
#   - 36工程の推計は地区単位なので、町字あり版でも推計値は地区全体行のみ。
#   - 35工程の率は小数比率、36工程の率はパーセント値なので、43工程では率をすべてパーセント値に統一する。

# =========================
# 43工程 出力設定
# =========================

# 直接指定したい場合だけ使う。通常はNULL。
INPUT_35_DUCKDB_PATH <- NULL
INPUT_36_DUCKDB_PATH <- NULL

# 出力先を直接指定したい場合だけ使う。通常はNULL。
# NULLなら、近い project root に data フォルダがあれば data/exports 配下、無ければ getwd() 配下へ出す。
OUTPUT_BASE_DIR <- NULL

# 将来推計を結合するか。
SEMINAR_INCLUDE_PROJECTION <- TRUE

# 36工程DBが無い場合に停止するか。
# FALSEなら実績値だけで出力する。
SEMINAR_STOP_IF_PROJECTION_MISSING <- FALSE

# 出力対象地域。
# character(0)なら入力DBにある全地域を対象にする。
SEMINAR_TARGET_AREAS <- c("三ヶ日地区", "引佐地区", "細江地区", "浜名区", "浜松市")

# 町字あり版も出すか。
SEMINAR_WRITE_WITH_AZA_VERSION <- TRUE

# 性別。配布用は total が軽く、AIにも読ませやすい。
SEMINAR_TARGET_SEXES <- c("total", "male", "female")

# 実績値の対象年月。
SEMINAR_OBSERVED_FROM <- "2006-04"
SEMINAR_OBSERVED_TO <- NULL
SEMINAR_OBSERVED_MONTHS <- c("04")

# 推計値の対象年月。
SEMINAR_PROJECTED_FROM <- "2030-04"
SEMINAR_PROJECTED_TO <- NULL
SEMINAR_PROJECTED_MONTHS <- c("04")

# 推計方法とシナリオ。
SEMINAR_TARGET_METHODS <- c("weighted_recent")
SEMINAR_TARGET_SCENARIOS <- c("low")

# CSV文字コード。Excelでも開きやすいUTF-8 BOM付き。
SEMINAR_WRITE_UTF8_BOM <- TRUE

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

`%||%` <- function(a, b) if (is.null(a)) b else a

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

sql_quote <- function(x) paste0("'", gsub("'", "''", as.character(x)), "'")
sql_in <- function(x) paste(sql_quote(x), collapse = ",")

safe_file_name <- function(x) {
  x <- gsub("[\\\\/:*?\"<>|]", "_", as.character(x))
  x <- gsub("\\s+", "_", x)
  x
}


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

parent_chain <- function(path, max_depth = 6L) {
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

has_project_hint <- function(root) {
  any(c(
    dir.exists(file.path(root, "data")),
    dir.exists(file.path(root, "metadata")),
    file.exists(file.path(root, "34_取込監査をまとめて観測人口の最終DuckDBを作成.R")),
    file.exists(file.path(root, "35_観測人口DBから年齢別人口と人口指標を集計.R")),
    file.exists(file.path(root, "36_コーホート変化率法で将来人口の推計DBを構築.R")),
    any(file.exists(file.path(root, c("00_浜松市の町字別・年齢別人口Excelを取得して保存.py", "00_download_町字別・年齢別人口表_浜松市.py"))))
  ))
}

build_search_roots <- function() {
  if (.population$managed_run) return(.population$workspace)
  close_roots <- unique(c(getwd(), .population$workspace))
  close_roots <- close_roots[!is.na(close_roots) & nzchar(close_roots)]
  close_roots <- unique(norm_path(close_roots))
  close_roots <- close_roots[dir.exists(close_roots)]

  parents <- unique(c(parent_chain(getwd(), 6L), parent_chain(.population$workspace, 6L)))
  parents <- parents[!is.na(parents) & nzchar(parents)]
  parents <- unique(norm_path(parents))
  parents <- parents[dir.exists(parents)]

  # getwd/SCRIPT_DIRは必ず探索する。親階層はプロジェクトの手がかりがある場所だけ探索する。
  hinted_parents <- parents[vapply(parents, has_project_hint, logical(1))]
  unique(c(close_roots, hinted_parents))
}

find_project_like_root <- function(search_roots) {
  hinted <- search_roots[vapply(search_roots, has_project_hint, logical(1))]
  if (length(hinted) > 0) return(hinted[1])
  norm_path(getwd())
}

find_output_base_dir <- function(search_roots) {
  if (!is.null(OUTPUT_BASE_DIR) && nzchar(OUTPUT_BASE_DIR)) return(norm_path(OUTPUT_BASE_DIR))
  project_root <- find_project_like_root(search_roots)
  if (dir.exists(file.path(project_root, "data"))) {
    return(file.path(project_root, "data", "exports", "43_seminar_ai_population_csv"))
  }
  file.path(norm_path(getwd()), "43_seminar_ai_population_csv")
}

score_duckdb_candidate <- function(path, kind = c("observed", "projection")) {
  kind <- match.arg(kind)
  p <- tolower(norm_path(path))
  score <- 0L
  if (kind == "projection") {
    if (grepl("36_build_population_projection_duckdb", p, fixed = TRUE)) score <- score + 100L
    if (grepl("36", p)) score <- score + 20L
    if (grepl("projection|projected", p)) score <- score + 30L
  } else {
    if (grepl("35_build_derived_tables_observed", p, fixed = TRUE)) score <- score + 100L
    if (grepl("35", p)) score <- score + 20L
    if (grepl("observed|derived|mart", p)) score <- score + 30L
  }
  score
}

find_duckdb_anywhere <- function(db_filename, label, kind, stop_if_missing = TRUE) {
  search_roots <- build_search_roots()
  candidates <- character(0)
  pattern <- paste0("^", gsub("\\.", "\\\\.", db_filename), "$")

  for (root in search_roots) {
    found <- tryCatch(
      list.files(root, pattern = pattern, recursive = TRUE, full.names = TRUE),
      error = function(e) character(0)
    )
    if (length(found) > 0) candidates <- c(candidates, found)
  }

  candidates <- unique(norm_path(candidates))
  candidates <- candidates[file.exists(candidates) & basename(candidates) == db_filename]

  if (length(candidates) == 0) {
    msg <- paste0(
      label, " のDuckDBが見つかりません。\n",
      "探したファイル名: ", db_filename, "\n",
      "探索起点:\n- ", paste(search_roots, collapse = "\n- "), "\n",
      "対象工程のDuckDBがある場所でこのスクリプトを実行するか、INPUT_35_DUCKDB_PATH / INPUT_36_DUCKDB_PATH にファイルを直接指定してください。"
    )
    if (isTRUE(stop_if_missing)) stop(msg, call. = FALSE)
    warning(msg, call. = FALSE)
    return(NULL)
  }

  info <- file.info(candidates)
  score <- vapply(candidates, score_duckdb_candidate, integer(1), kind = kind)
  ord <- order(score, info$mtime, decreasing = TRUE)
  candidates[ord][1]
}

run_dir_from_duckdb_path <- function(path) {
  if (is.null(path) || is.na(path) || !nzchar(path)) return("")
  # .../<run_id>/duckdb/file.duckdb を想定。違う構造でも落とさず親を返す。
  p <- norm_path(path)
  d1 <- dirname(p)
  if (basename(d1) == "duckdb") return(dirname(d1))
  d1
}

table_exists <- function(con, table_name) {
  nrow(DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables WHERE table_name = ?", params = list(table_name))) > 0
}

write_csv_utf8 <- function(df, path, bom = TRUE) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = try(close(con), silent = TRUE))
  if (!ok) stop("CSV一時ファイル作成に失敗しました: ", path, call. = FALSE)

  size <- file.info(tmp)$size
  bytes <- if (!is.na(size) && size > 0) readBin(tmp, "raw", n = size) else raw(0)
  out <- file(path, "wb")
  tryCatch({
    if (isTRUE(bom)) writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = {
    try(close(out), silent = TRUE)
    try(unlink(tmp), silent = TRUE)
  })
}

write_text_utf8 <- function(lines, path, bom = TRUE) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
  text <- paste(lines, collapse = "\n")
  bytes <- charToRaw(enc2utf8(text))
  out <- file(path, "wb")
  tryCatch({
    if (isTRUE(bom)) writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    writeBin(bytes, out)
  }, finally = try(close(out), silent = TRUE))
}

read_query_safe <- function(con, sql, table_label) {
  tryCatch(
    DBI::dbGetQuery(con, sql),
    error = function(e) stop(paste0("DuckDB読み込みに失敗しました: ", table_label, "\n", conditionMessage(e), "\nSQL:\n", sql), call. = FALSE)
  )
}

pick_col <- function(df, col, default = "") {
  if (col %in% names(df)) return(df[[col]])
  rep(default, nrow(df))
}

num_clean <- function(x) {
  x <- as.character(x)
  x <- gsub(",", "", x)
  suppressWarnings(as.numeric(x))
}

int_clean <- function(x) {
  y <- num_clean(x)
  ifelse(is.na(y), NA_integer_, as.integer(round(y)))
}

pct_clean <- function(x, multiplier = 1) {
  y <- num_clean(x)
  y <- y * multiplier
  ifelse(is.na(y), NA_real_, round(y, 2))
}

yyyy <- function(yyyy_mm) substr(as.character(yyyy_mm), 1, 4)
mm <- function(yyyy_mm) substr(as.character(yyyy_mm), 6, 7)

bind_rows_base <- function(lst) {
  lst <- lst[vapply(lst, function(x) !is.null(x) && is.data.frame(x) && nrow(x) > 0, logical(1))]
  if (length(lst) == 0) return(data.frame(stringsAsFactors = FALSE))
  all_names <- unique(unlist(lapply(lst, names)))
  lst2 <- lapply(lst, function(x) {
    missing <- setdiff(all_names, names(x))
    for (m in missing) x[[m]] <- ""
    x[, all_names, drop = FALSE]
  })
  do.call(rbind, lst2)
}

make_month_filter <- function(col, months) {
  if (length(months) == 0) return("TRUE")
  sprintf("SUBSTR(%s, 6, 2) IN (%s)", col, sql_in(months))
}

make_period_filter <- function(col, from = NULL, to = NULL) {
  filters <- character(0)
  if (!is.null(from) && nzchar(from)) filters <- c(filters, sprintf("%s >= %s", col, sql_quote(from)))
  if (!is.null(to) && nzchar(to)) filters <- c(filters, sprintf("%s <= %s", col, sql_quote(to)))
  if (length(filters) == 0) return("TRUE")
  paste(filters, collapse = " AND ")
}

make_area_filter <- function(col = "region_name") {
  if (length(SEMINAR_TARGET_AREAS) == 0) return("TRUE")
  sprintf("%s IN (%s)", col, sql_in(SEMINAR_TARGET_AREAS))
}

make_sex_filter <- function(col = "sex") {
  if (length(SEMINAR_TARGET_SEXES) == 0) return("TRUE")
  sprintf("%s IN (%s)", col, sql_in(SEMINAR_TARGET_SEXES))
}

make_method_filter <- function(col = "method") {
  if (length(SEMINAR_TARGET_METHODS) == 0) return("TRUE")
  sprintf("%s IN (%s)", col, sql_in(SEMINAR_TARGET_METHODS))
}

make_scenario_filter <- function(col = "scenario") {
  if (length(SEMINAR_TARGET_SCENARIOS) == 0) return("TRUE")
  sprintf("%s IN (%s)", col, sql_in(SEMINAR_TARGET_SCENARIOS))
}

# =========================
# DuckDBから必要データだけ読む
# =========================

load_observed_age5 <- function(con) {
  tbl <- "mart_population_age5_observed"
  if (!table_exists(con, tbl)) stop("observed mart に必要テーブルがありません: ", tbl, call. = FALSE)

  sql <- sprintf("\nWITH base AS (\n  SELECT\n    yyyy_mm,\n    CASE WHEN area_level IN ('city', 'ward') THEN area_name_canonical ELSE district_name END AS region_name,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN 'district_total' ELSE 'member_area' END AS area_role,\n    area_level,\n    area_name_canonical,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN area_name_canonical || '全体' ELSE area_name_canonical END AS area_display_name,\n    sex,\n    age5_min,\n    age5_max,\n    age5_label,\n    population\n  FROM %s\n)\nSELECT *\nFROM base\nWHERE %s\n  AND %s\n  AND %s\n  AND %s\n", tbl,
    make_period_filter("yyyy_mm", SEMINAR_OBSERVED_FROM, SEMINAR_OBSERVED_TO),
    make_month_filter("yyyy_mm", SEMINAR_OBSERVED_MONTHS),
    make_area_filter("region_name"),
    make_sex_filter("sex")
  )
  read_query_safe(con, sql, tbl)
}

load_observed_summary <- function(con) {
  tbl <- "mart_population_indicators_observed"
  if (!table_exists(con, tbl)) stop("observed mart に必要テーブルがありません: ", tbl, call. = FALSE)

  sql <- sprintf("\nWITH base AS (\n  SELECT\n    yyyy_mm,\n    CASE WHEN area_level IN ('city', 'ward') THEN area_name_canonical ELSE district_name END AS region_name,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN 'district_total' ELSE 'member_area' END AS area_role,\n    area_level,\n    area_name_canonical,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN area_name_canonical || '全体' ELSE area_name_canonical END AS area_display_name,\n    total_population,\n    age_0_14_population,\n    age_15_64_population,\n    age_65_plus_population,\n    age_75_plus_population,\n    child_rate,\n    working_age_rate,\n    aging_rate,\n    late_stage_elderly_rate,\n    dependency_ratio,\n    child_dependency_ratio,\n    old_age_dependency_ratio,\n    average_age\n  FROM %s\n)\nSELECT *\nFROM base\nWHERE %s\n  AND %s\n  AND %s\n", tbl,
    make_period_filter("yyyy_mm", SEMINAR_OBSERVED_FROM, SEMINAR_OBSERVED_TO),
    make_month_filter("yyyy_mm", SEMINAR_OBSERVED_MONTHS),
    make_area_filter("region_name")
  )
  read_query_safe(con, sql, tbl)
}

load_projected_age5 <- function(con) {
  tbl <- "mart_population_age5_projected"
  if (!table_exists(con, tbl)) stop("projection mart に必要テーブルがありません: ", tbl, call. = FALSE)

  sql <- sprintf("\nWITH base AS (\n  SELECT\n    yyyy_mm,\n    method,\n    scenario,\n    CASE WHEN area_level IN ('city', 'ward') THEN area_name_canonical ELSE district_name END AS region_name,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN 'district_total' ELSE 'member_area' END AS area_role,\n    area_level,\n    area_name_canonical,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN area_name_canonical || '全体' ELSE area_name_canonical END AS area_display_name,\n    sex,\n    age5_min,\n    age5_max,\n    age5_label,\n    population,\n    population_rounded,\n    projection_stage\n  FROM %s\n)\nSELECT *\nFROM base\nWHERE %s\n  AND %s\n  AND %s\n  AND %s\n  AND %s\n  AND %s\n", tbl,
    make_period_filter("yyyy_mm", SEMINAR_PROJECTED_FROM, SEMINAR_PROJECTED_TO),
    make_month_filter("yyyy_mm", SEMINAR_PROJECTED_MONTHS),
    make_area_filter("region_name"),
    make_sex_filter("sex"),
    make_method_filter("method"),
    make_scenario_filter("scenario")
  )
  read_query_safe(con, sql, tbl)
}

load_projected_summary <- function(con) {
  tbl <- "mart_population_indicators_projected"
  if (!table_exists(con, tbl)) stop("projection mart に必要テーブルがありません: ", tbl, call. = FALSE)

  sql <- sprintf("\nWITH base AS (\n  SELECT\n    yyyy_mm,\n    method,\n    scenario,\n    CASE WHEN area_level IN ('city', 'ward') THEN area_name_canonical ELSE district_name END AS region_name,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN 'district_total' ELSE 'member_area' END AS area_role,\n    area_level,\n    area_name_canonical,\n    CASE WHEN area_level IN ('district', 'city', 'ward') THEN area_name_canonical || '全体' ELSE area_name_canonical END AS area_display_name,\n    sex,\n    total_population,\n    total_population_rounded,\n    age_0_14_population,\n    age_15_64_population,\n    age_65_plus_population,\n    age_75_plus_population,\n    age_85_plus_population,\n    age_95_plus_population,\n    child_rate,\n    working_age_rate,\n    aging_rate,\n    late_stage_elderly_rate,\n    age_85_plus_rate,\n    age_95_plus_rate,\n    dependency_ratio,\n    child_dependency_ratio,\n    old_age_dependency_ratio,\n    average_age\n  FROM %s\n)\nSELECT *\nFROM base\nWHERE %s\n  AND %s\n  AND %s\n  AND %s\n  AND %s\n  AND %s\n", tbl,
    make_period_filter("yyyy_mm", SEMINAR_PROJECTED_FROM, SEMINAR_PROJECTED_TO),
    make_month_filter("yyyy_mm", SEMINAR_PROJECTED_MONTHS),
    make_area_filter("region_name"),
    make_sex_filter("sex"),
    make_method_filter("method"),
    make_scenario_filter("scenario")
  )
  read_query_safe(con, sql, tbl)
}


# =========================
# セミナー用・簡易列へ整形
# =========================

make_area_name_simple <- function(df) {
  role <- pick_col(df, "area_role", "district_total")
  region <- pick_col(df, "region_name", "")
  raw_area <- pick_col(df, "area_name_canonical", region)

  # 配布用CSVでは region_name / subregion_name / area_role / area_level を出さない。
  # 町字行は「親地区 / 町字名」として area_name に埋め込み、列を増やさない。
  ifelse(role == "district_total", region, paste0(region, " / ", raw_area))
}

filter_area_mode <- function(df, mode = c("district_only", "with_aza")) {
  mode <- match.arg(mode)
  if (nrow(df) == 0) return(df)
  role <- pick_col(df, "area_role", "district_total")
  if (mode == "district_only") return(df[role == "district_total", , drop = FALSE])
  df[role %in% c("district_total", "member_area"), , drop = FALSE]
}

standardize_age5_observed <- function(df) {
  if (nrow(df) == 0) return(data.frame(stringsAsFactors = FALSE))
  data.frame(
    area_name = make_area_name_simple(df),
    year = as.integer(yyyy(df$yyyy_mm)),
    record_type = "observed",
    sex = pick_col(df, "sex", "total"),
    age_min_internal = suppressWarnings(as.integer(pick_col(df, "age5_min", NA_character_))),
    age_group = pick_col(df, "age5_label", ""),
    population = int_clean(pick_col(df, "population", NA_character_)),
    stringsAsFactors = FALSE
  )
}

standardize_age5_projected <- function(df) {
  if (nrow(df) == 0) return(data.frame(stringsAsFactors = FALSE))
  pop_source <- pick_col(df, "population_rounded", "")
  fallback <- pick_col(df, "population", "")
  idx <- is.na(pop_source) | pop_source == ""
  pop_source[idx] <- fallback[idx]
  data.frame(
    area_name = make_area_name_simple(df),
    year = as.integer(yyyy(df$yyyy_mm)),
    record_type = "projected",
    sex = pick_col(df, "sex", "total"),
    age_min_internal = suppressWarnings(as.integer(pick_col(df, "age5_min", NA_character_))),
    age_group = pick_col(df, "age5_label", ""),
    population = int_clean(pop_source),
    stringsAsFactors = FALSE
  )
}

safe_rate_pct <- function(num, den) {
  out <- ifelse(!is.na(den) & den > 0, num / den * 100, NA_real_)
  round(out, 2)
}

build_summary_from_age5 <- function(age5) {
  if (nrow(age5) == 0) return(data.frame(stringsAsFactors = FALSE))

  x <- age5
  x$population_num <- suppressWarnings(as.numeric(x$population))
  x$population_num[is.na(x$population_num)] <- 0
  x$age_min_internal <- suppressWarnings(as.integer(x$age_min_internal))

  x$total_population <- x$population_num
  x$age_0_14_population <- ifelse(!is.na(x$age_min_internal) & x$age_min_internal >= 0 & x$age_min_internal <= 10, x$population_num, 0)
  x$age_15_64_population <- ifelse(!is.na(x$age_min_internal) & x$age_min_internal >= 15 & x$age_min_internal <= 60, x$population_num, 0)
  x$age_65_plus_population <- ifelse(!is.na(x$age_min_internal) & x$age_min_internal >= 65, x$population_num, 0)
  x$age_75_plus_population <- ifelse(!is.na(x$age_min_internal) & x$age_min_internal >= 75, x$population_num, 0)

  out <- aggregate(
    cbind(total_population, age_0_14_population, age_15_64_population, age_65_plus_population, age_75_plus_population) ~ area_name + year + record_type + sex,
    data = x,
    FUN = sum,
    na.rm = TRUE
  )

  out$total_population <- as.integer(round(out$total_population))
  out$age_0_14_population <- as.integer(round(out$age_0_14_population))
  out$age_15_64_population <- as.integer(round(out$age_15_64_population))
  out$age_65_plus_population <- as.integer(round(out$age_65_plus_population))
  out$age_75_plus_population <- as.integer(round(out$age_75_plus_population))

  out$child_rate_pct <- safe_rate_pct(out$age_0_14_population, out$total_population)
  out$working_age_rate_pct <- safe_rate_pct(out$age_15_64_population, out$total_population)
  out$aging_rate_pct <- safe_rate_pct(out$age_65_plus_population, out$total_population)
  out$late_stage_elderly_rate_pct <- safe_rate_pct(out$age_75_plus_population, out$total_population)

  out <- out[, c(
    "area_name", "year", "record_type", "sex",
    "total_population", "age_0_14_population", "age_15_64_population", "age_65_plus_population", "age_75_plus_population",
    "child_rate_pct", "working_age_rate_pct", "aging_rate_pct", "late_stage_elderly_rate_pct"
  ), drop = FALSE]

  out[order(out$area_name, out$year, out$record_type, out$sex), , drop = FALSE]
}

finalize_age5_simple <- function(age5) {
  if (nrow(age5) == 0) return(data.frame(stringsAsFactors = FALSE))
  out <- age5[, c("area_name", "year", "record_type", "sex", "age_group", "population", "age_min_internal"), drop = FALSE]
  out <- out[order(out$area_name, out$year, out$record_type, out$sex, out$age_min_internal), , drop = FALSE]
  out$age_min_internal <- NULL
  rownames(out) <- NULL
  out
}

make_dictionary_simple <- function() {
  data.frame(
    column_name = c(
      "area_name", "year", "record_type", "sex",
      "total_population", "age_0_14_population", "age_15_64_population", "age_65_plus_population", "age_75_plus_population",
      "child_rate_pct", "working_age_rate_pct", "aging_rate_pct", "late_stage_elderly_rate_pct",
      "age_group", "population"
    ),
    meaning = c(
      "地域名。町字あり版では『親地区 / 町字名』で表示する。",
      "年。元データは各年4月値だが、配布用CSVではmonth列を出さない。",
      "observed=実績値、projected=将来推計値。",
      "性別。total=男女計、male=男性、female=女性。",
      "総人口。summaryファイルのみ。",
      "0〜14歳人口。summaryファイルのみ。",
      "15〜64歳人口。summaryファイルのみ。",
      "65歳以上人口。summaryファイルのみ。",
      "75歳以上人口。summaryファイルのみ。",
      "年少人口割合。単位は%。",
      "生産年齢人口割合。単位は%。",
      "高齢化率。単位は%。",
      "後期高齢者割合。単位は%。",
      "5歳階級。age5ファイルのみ。",
      "5歳階級人口。age5ファイルのみ。"
    ),
    stringsAsFactors = FALSE
  )
}

write_readme_simple <- function(path, run_root, projection_used, observed_db, projection_db) {
  lines <- c(
    "# セミナー用AI人口CSV 使い方 簡易版",
    "",
    "このCSVは、AIに添付して人口構造と将来変化を壁打ちするための簡易版です。",
    "配布用として列数を減らし、month、projection_method、scenario、projection_stage、region_name、subregion_name、area_role、area_level は出していません。",
    "",
    "## 推計条件",
    "",
    "将来推計は weighted_recent × low のみを出力します。",
    "record_type が observed の行は実績値、projected の行は将来推計値です。",
    "year は各年4月時点を表します。",
    "sex は total / male / female を出します。",
    "",
    "## まず使うファイル",
    "",
    "- 01_population_summary_district_simple.csv",
    "  - 地区全体だけの総人口・年齢三区分・65歳以上・75歳以上・率。公開デモではまずこれを使う。",
    "- 02_population_age5_district_simple.csv",
    "  - 地区全体だけの5歳階級人口。顧客年齢層を細かく見るときに使う。",
    "",
    "## 町字まで見たい場合",
    "",
    "- 03_population_summary_with_aza_simple.csv",
    "- 04_population_age5_with_aza_simple.csv",
    "",
    "町字あり版では、area_name を『親地区 / 町字名』の形にしています。列を増やさず、AIが地域名として読めるようにするためです。",
    "なお、36工程の推計は地区単位なので、町字あり版でも将来推計は地区全体のみです。町字別の将来推計を勝手に作っているわけではありません。",
    "",
    "## AIに添付するときの説明例",
    "",
    "添付した人口CSVは、各年4月時点の地域人口データです。record_typeがobservedの行は実績値、projectedの行は将来推計値です。将来推計は低位推計のみです。sexはtotalが男女計、maleが男性、femaleが女性です。率の列は_pctで終わり、単位はパーセントです。",
    "",
    "## 入力DB",
    "",
    paste0("observed_db: ", observed_db),
    paste0("projection_db: ", projection_db),
    "",
    paste0("出力先: ", norm_path(run_root))
  )
  write_text_utf8(lines, path, bom = SEMINAR_WRITE_UTF8_BOM)
}

make_outputs_for_mode_simple <- function(mode, summary_path, age5_path, observed_age5_raw, projected_age5_raw) {
  obs_age5 <- standardize_age5_observed(filter_area_mode(observed_age5_raw, mode))
  pro_age5 <- standardize_age5_projected(filter_area_mode(projected_age5_raw, mode))
  age5_internal <- bind_rows_base(list(obs_age5, pro_age5))

  summary <- build_summary_from_age5(age5_internal)
  age5 <- finalize_age5_simple(age5_internal)

  write_csv_utf8(summary, summary_path, bom = SEMINAR_WRITE_UTF8_BOM)
  write_csv_utf8(age5, age5_path, bom = SEMINAR_WRITE_UTF8_BOM)

  data.frame(
    output_file = c(basename(summary_path), basename(age5_path)),
    path = c(norm_path(summary_path), norm_path(age5_path)),
    mode = mode,
    n_rows = c(nrow(summary), nrow(age5)),
    n_cols = c(ncol(summary), ncol(age5)),
    stringsAsFactors = FALSE
  )
}

# =========================
# 入力DB決定
# =========================

SEARCH_ROOTS <- build_search_roots()
EXPORT43_ROOT <- find_output_base_dir(SEARCH_ROOTS)

projection_used <- FALSE
input36_duckdb <- ""

if (isTRUE(SEMINAR_INCLUDE_PROJECTION)) {
  if (!is.null(INPUT_36_DUCKDB_PATH) && nzchar(INPUT_36_DUCKDB_PATH)) {
    input36_duckdb <- norm_path(INPUT_36_DUCKDB_PATH)
    if (!file.exists(input36_duckdb)) {
      msg <- paste0("INPUT_36_DUCKDB_PATH が存在しません: ", input36_duckdb)
      if (isTRUE(SEMINAR_STOP_IF_PROJECTION_MISSING)) stop(msg, call. = FALSE)
      warning(msg, call. = FALSE)
      input36_duckdb <- ""
    } else {
      projection_used <- TRUE
    }
  } else {
    tmp36 <- find_duckdb_anywhere(
      "hamamatsu_population_with_projection.duckdb",
      "36工程 projection mart",
      kind = "projection",
      stop_if_missing = SEMINAR_STOP_IF_PROJECTION_MISSING
    )
    if (!is.null(tmp36) && file.exists(tmp36)) {
      input36_duckdb <- tmp36
      projection_used <- TRUE
    }
  }
}

if (!is.null(INPUT_35_DUCKDB_PATH) && nzchar(INPUT_35_DUCKDB_PATH)) {
  observed_duckdb <- norm_path(INPUT_35_DUCKDB_PATH)
  if (!file.exists(observed_duckdb)) stop("INPUT_35_DUCKDB_PATH が存在しません: ", observed_duckdb, call. = FALSE)
} else if (isTRUE(projection_used) && nzchar(input36_duckdb)) {
  observed_duckdb <- input36_duckdb
} else {
  observed_duckdb <- find_duckdb_anywhere(
    "hamamatsu_population_with_observed_marts.duckdb",
    "35工程 observed mart",
    kind = "observed",
    stop_if_missing = TRUE
  )
}

projection_duckdb <- if (isTRUE(projection_used)) input36_duckdb else ""

# =========================
# 実行
# =========================

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
run_root <- file.path(EXPORT43_ROOT, run_id)
csv_dir <- file.path(run_root, "csv")
audit_dir <- file.path(run_root, "audit")
mkdir_p(csv_dir)
mkdir_p(audit_dir)

message("============================================================")
message("43工程 セミナー用AI人口CSV出力を開始 simple-low-sex版")
message("SCRIPT_DIR: ", SCRIPT_DIR)
message("getwd: ", norm_path(getwd()))
message("OBSERVED_DUCKDB: ", observed_duckdb)
message("PROJECTION_DUCKDB: ", if (isTRUE(projection_used)) projection_duckdb else "projection skipped")
message("EXPORT_ROOT: ", run_root)
message("TARGET_SEXES: ", paste(SEMINAR_TARGET_SEXES, collapse = ", "))
message("TARGET_SCENARIOS: ", paste(SEMINAR_TARGET_SCENARIOS, collapse = ", "))
message("============================================================")

con_obs <- DBI::dbConnect(duckdb::duckdb(), dbdir = observed_duckdb, read_only = TRUE)
.population$track_connection(con_obs)

observed_age5_raw <- load_observed_age5(con_obs)
projected_age5_raw <- data.frame(stringsAsFactors = FALSE)

if (isTRUE(projection_used)) {
  if (norm_path(projection_duckdb) == norm_path(observed_duckdb)) {
    con_proj <- con_obs
  } else {
    con_proj <- DBI::dbConnect(duckdb::duckdb(), dbdir = projection_duckdb, read_only = TRUE)
    .population$track_connection(con_proj)
  }
  projected_age5_raw <- load_projected_age5(con_proj)
}

if (nrow(observed_age5_raw) == 0) {
  stop("対象データを取得できませんでした。SEMINAR_TARGET_AREAS、SEMINAR_TARGET_SEXES、対象期間を確認してください。", call. = FALSE)
}

manifest_rows <- list()
manifest_rows[[1]] <- make_outputs_for_mode_simple(
  "district_only",
  file.path(csv_dir, "01_population_summary_district_simple.csv"),
  file.path(csv_dir, "02_population_age5_district_simple.csv"),
  observed_age5_raw,
  projected_age5_raw
)

if (isTRUE(SEMINAR_WRITE_WITH_AZA_VERSION)) {
  manifest_rows[[2]] <- make_outputs_for_mode_simple(
    "with_aza",
    file.path(csv_dir, "03_population_summary_with_aza_simple.csv"),
    file.path(csv_dir, "04_population_age5_with_aza_simple.csv"),
    observed_age5_raw,
    projected_age5_raw
  )
}

out_manifest <- bind_rows_base(manifest_rows)

dictionary <- make_dictionary_simple()
write_csv_utf8(dictionary, file.path(csv_dir, "00_csv_data_dictionary_simple.csv"), bom = SEMINAR_WRITE_UTF8_BOM)
out_manifest <- rbind(
  data.frame(output_file = "00_csv_data_dictionary_simple.csv", path = norm_path(file.path(csv_dir, "00_csv_data_dictionary_simple.csv")), mode = "dictionary", n_rows = nrow(dictionary), n_cols = ncol(dictionary), stringsAsFactors = FALSE),
  out_manifest
)

write_readme_simple(
  file.path(csv_dir, "README_使い方_simple.txt"),
  run_root,
  projection_used = projection_used,
  observed_db = norm_path(observed_duckdb),
  projection_db = if (isTRUE(projection_used)) norm_path(projection_duckdb) else ""
)
out_manifest <- rbind(
  out_manifest,
  data.frame(output_file = "README_使い方_simple.txt", path = norm_path(file.path(csv_dir, "README_使い方_simple.txt")), mode = "readme", n_rows = NA, n_cols = NA, stringsAsFactors = FALSE)
)

write_csv_utf8(out_manifest, file.path(audit_dir, "export_manifest.csv"), bom = SEMINAR_WRITE_UTF8_BOM)

settings <- data.frame(
  item = c(
    "script_dir", "working_dir", "search_roots", "observed_duckdb", "projection_duckdb", "projection_used", "target_areas", "target_sexes",
    "observed_from", "observed_to", "observed_months", "projected_from", "projected_to", "projected_months",
    "target_methods", "target_scenarios", "with_aza_version", "rate_unit", "simple_columns"
  ),
  value = c(
    SCRIPT_DIR,
    norm_path(getwd()),
    paste(SEARCH_ROOTS, collapse = " | "),
    norm_path(observed_duckdb),
    if (isTRUE(projection_used)) norm_path(projection_duckdb) else "",
    as.character(projection_used),
    paste(SEMINAR_TARGET_AREAS, collapse = " | "),
    paste(SEMINAR_TARGET_SEXES, collapse = " | "),
    SEMINAR_OBSERVED_FROM,
    SEMINAR_OBSERVED_TO %||% "",
    paste(SEMINAR_OBSERVED_MONTHS, collapse = " | "),
    SEMINAR_PROJECTED_FROM,
    SEMINAR_PROJECTED_TO %||% "",
    paste(SEMINAR_PROJECTED_MONTHS, collapse = " | "),
    paste(SEMINAR_TARGET_METHODS, collapse = " | "),
    paste(SEMINAR_TARGET_SCENARIOS, collapse = " | "),
    as.character(SEMINAR_WRITE_WITH_AZA_VERSION),
    "percent",
    "TRUE"
  ),
  stringsAsFactors = FALSE
)
write_csv_utf8(settings, file.path(audit_dir, "export_settings.csv"), bom = SEMINAR_WRITE_UTF8_BOM)

message("============================================================")
message("43工程 完了")
message("exports: ", run_root)
message("files: ", nrow(out_manifest))
message("projection_used: ", projection_used)
message("audit: ", audit_dir)
message("============================================================")
