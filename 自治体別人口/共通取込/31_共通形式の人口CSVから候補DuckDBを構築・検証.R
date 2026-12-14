# Build a candidate DuckDB from a municipality's normalized age-by-sex CSV.
build_candidate_duckdb <- function(context) {
  input <- context$input("20")
  if (is.null(input)) {
    root <- file.path(context$workspace, "data", "normalized", "20_population_long")
    candidates <- list.dirs(root, full.names = TRUE, recursive = FALSE)
    complete <- file.exists(file.path(candidates, "population_normalized.csv")) &
      file.exists(file.path(candidates, "process_manifest.json"))
    input <- sort(candidates[complete], decreasing = TRUE)[1L]
  }
  if (is.na(input) || !file.exists(file.path(input, "population_normalized.csv"))) {
    stop("20工程のpopulation_normalized.csvが見つかりません。--input 20=ディレクトリ で選択できます。", call. = FALSE)
  }
  csv <- file.path(input, "population_normalized.csv")
  # Verify data while building inside an unpublished folder. The manifest is
  # written only after DuckDB has checkpointed the completed candidate.
  run_id <- context$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
  run_dir <- file.path(context$workspace, "data", "processed", "31_build_population_duckdb", run_id)
  dir.create(dirname(run_dir), recursive = TRUE, showWarnings = FALSE)
  if (!dir.create(run_dir, showWarnings = FALSE)) stop("Cannot create run: ", run_dir, call. = FALSE)
  candidate_dir <- file.path(run_dir, "candidate")
  dir.create(candidate_dir)
  database <- file.path(candidate_dir, context$db_name("_candidate"))
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = database)
  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  csv_sql <- as.character(DBI::dbQuoteString(con, normalizePath(csv, winslash = "/", mustWork = TRUE)))
  DBI::dbExecute(con, paste0(
    "CREATE TEMP TABLE normalized AS SELECT * FROM read_csv(", csv_sql, ", header = true, all_varchar = true)"
  ))
  required <- c("yyyy_mm", "date", "area_name", "area_level", "district_name", "sex",
                "age_min", "age_max", "age_label", "population", "population_status",
                "source_file", "source_row", "source_col")
  missing <- setdiff(required, DBI::dbListFields(con, "normalized"))
  if (length(missing)) stop("Missing normalized columns: ", paste(missing, collapse = ", "), call. = FALSE)

  invalid <- DBI::dbGetQuery(con, "
    SELECT source_file, source_row, yyyy_mm, area_name, sex, age_label, population_status
    FROM normalized
    WHERE NOT COALESCE(
      regexp_full_match(yyyy_mm, '[0-9]{4}-(0[1-9]|1[0-2])')
      AND regexp_full_match(date, '[0-9]{4}-[0-9]{2}-[0-9]{2}')
      AND TRY_CAST(date AS DATE) IS NOT NULL AND substr(date, 1, 7) = yyyy_mm
      AND length(trim(area_name)) > 0
      AND area_level IN ('prefecture', 'city', 'ward', 'district', 'aza')
      AND (area_level NOT IN ('district', 'aza') OR length(trim(district_name)) > 0)
      AND sex IN ('total', 'male', 'female')
      AND regexp_full_match(age_min, '[0-9]+') AND TRY_CAST(age_min AS INTEGER) IS NOT NULL
      AND (NULLIF(age_max, '') IS NULL OR (
        regexp_full_match(age_max, '[0-9]+') AND TRY_CAST(age_max AS INTEGER) >= TRY_CAST(age_min AS INTEGER)
      ))
      AND length(trim(age_label)) > 0
      AND length(trim(source_file)) > 0
      AND (
        (population_status IN ('published', 'numeric') AND regexp_full_match(population, '[0-9]+')
          AND TRY_CAST(population AS BIGINT) IS NOT NULL)
        OR (population_status IN ('suppressed_x', 'missing') AND NULLIF(population, '') IS NULL)
      ), FALSE)
    LIMIT 10
  ")
  if (nrow(invalid)) {
    print(invalid)
    stop("Invalid rows in normalized population; see source positions above.", call. = FALSE)
  }

  # Keys identify disjoint age intervals within a date, area and sex.
  overlaps <- DBI::dbGetQuery(con, "
    WITH intervals AS (
      SELECT *, CAST(age_min AS INTEGER) AS lower_age,
        MAX(COALESCE(TRY_CAST(age_max AS INTEGER), 2147483647)) OVER (
          PARTITION BY yyyy_mm, area_level, area_name, COALESCE(district_name, ''), sex
          ORDER BY CAST(age_min AS INTEGER), TRY_CAST(age_max AS INTEGER)
          ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING
        ) AS previous_upper
      FROM normalized
    )
    SELECT source_file, source_row, yyyy_mm, area_name, sex, age_label
    FROM intervals WHERE lower_age <= previous_upper LIMIT 10
  ")
  if (nrow(overlaps)) {
    print(overlaps)
    stop("Duplicate or overlapping age intervals in normalized population.", call. = FALSE)
  }

  DBI::dbExecute(con, "
    CREATE TEMP VIEW prepared AS
    SELECT
      source_file AS source_workbook, yyyy_mm AS source_sheet, area_name AS source_workbook_area,
      '' AS source_category, '' AS source_subcategory, '' AS source_era_dir, '' AS source_admin_area_name,
      '' AS block_index, '' AS block_start_row, area_name, area_name AS area_name_raw,
      area_name AS area_name_clean, area_name AS area_name_marker_removed, area_name AS area_compare_key,
      area_level, COALESCE(district_name, '') AS district_name, '' AS suppression_marker,
      '' AS suppression_group_id, '' AS suppression_role, 'FALSE' AS is_suppression_marked,
      yyyy_mm, date, sex, CAST(age_min AS INTEGER) AS age_min, TRY_CAST(age_max AS INTEGER) AS age_max,
      CAST(CAST(age_min AS INTEGER) AS VARCHAR) AS age, age_label,
      CASE WHEN NULLIF(age_max, '') IS NULL THEN 'TRUE' ELSE 'FALSE' END AS age_is_open_end,
      CASE WHEN population_status = 'suppressed_x' THEN 'x' ELSE COALESCE(population, '') END AS population_raw,
      population, population_status,
      CASE WHEN population_status = 'suppressed_x' THEN 'TRUE' ELSE 'FALSE' END AS is_cell_suppressed_x,
      COALESCE(source_row, '') AS source_row, COALESCE(source_col, '') AS source_col, 'TRUE' AS is_canonical
    FROM normalized
  ")
  columns <- population_long_columns[-1L]
  band_columns <- sub("^age$", "age_min, age_max", columns)
  quoted_run <- as.character(DBI::dbQuoteString(con, run_id))
  DBI::dbExecute(con, paste0("CREATE TABLE population_long AS SELECT ", quoted_run,
    " AS dataset_run_id, ", paste(columns, collapse = ", "),
    " FROM prepared WHERE age_min = age_max"))
  DBI::dbExecute(con, paste0("CREATE TABLE population_reported_age_bands AS SELECT ", quoted_run,
    " AS dataset_run_id, ", paste(band_columns, collapse = ", "),
    " FROM prepared WHERE age_max IS NULL OR age_min <> age_max"))
  counts <- DBI::dbGetQuery(con, "
    SELECT (SELECT count(*) FROM population_long) AS single_age_rows,
           (SELECT count(*) FROM population_reported_age_bands) AS reported_band_rows
  ")
  if (sum(as.numeric(unlist(counts))) == 0) stop("Normalized population is empty.", call. = FALSE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  jsonlite::write_json(list(
    stage = "31", municipality = context$municipality, input = csv,
    input_sha256 = digest::digest(file = csv, algo = "sha256", serialize = FALSE),
    duckdb = database, counts = counts
  ), file.path(run_dir, "process_manifest.json"), pretty = TRUE, auto_unbox = TRUE)
  message("Candidate DuckDB: ", database)
  run_dir
}

source(file.path(.population$repo, "自治体別人口", "共通取込", "候補人口DuckDBのテーブル定義・初期化.R"),
       local = environment(), encoding = "UTF-8")
run_root <- build_candidate_duckdb(.population)
