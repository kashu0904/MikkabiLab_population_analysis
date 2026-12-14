# The single-age export keeps original ages. For grouped measures, a reported
# band can use its midpoint when every age in the band enters the same groups.
population_band_input <- function(con, age_sets, age3_groups, age5_bins) {
  ranges <- DBI::dbGetQuery(con, "SELECT DISTINCT age_min, age_max FROM population_reported_age_bands")
  upper <- ifelse(is.na(ranges$age_max), Inf, ranges$age_max)
  bounds <- unique(unlist(lapply(c(age_sets, age3_groups), function(group) {
    c(group$age_min, if (is.finite(group$age_max)) group$age_max + 1)
  })))
  crosses_indicator <- vapply(seq_len(nrow(ranges)), function(i) {
    any(ranges$age_min[i] < bounds & upper[i] >= bounds)
  }, logical(1))
  start <- age5_bins$open_end_min_age
  width <- age5_bins$bin_width
  lower_bin <- pmin(floor(ranges$age_min / width) * width, start)
  upper_bin <- pmin(floor(upper / width) * width, start)
  incompatible <- crosses_indicator | lower_bin != upper_bin
  if (any(incompatible)) {
    print(ranges[incompatible, , drop = FALSE])
    stop("Reported age bands cross aggregation boundaries; supply finer source ages or compatible indicator definitions.", call. = FALSE)
  }

  # Keep the same column forms expected by the existing observed SQL builders.
  DBI::dbExecute(con, "
    CREATE TEMP VIEW population_observed_measure_input AS
    SELECT dataset_run_id, yyyy_mm, date, area_name, area_name_canonical, area_level, district_name,
      observed_district_name, sex, age, age_is_open_end, population, population_status
    FROM mart_population_age1_observed
    UNION ALL
    SELECT dataset_run_id, yyyy_mm, date, area_name, area_name, area_level, district_name,
      district_name, sex,
      CASE WHEN age_max IS NULL THEN age_min ELSE (age_min + CAST(age_max AS DOUBLE)) / 2 END,
      age_is_open_end, TRY_CAST(population AS BIGINT), population_status
    FROM population_reported_age_bands
  ")
  "population_observed_measure_input"
}
