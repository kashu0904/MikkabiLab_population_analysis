# Toyohashi citywide projection using the common cohort method.
BASE_YYYY_MM <- "2025-04"
PROJECTION_TARGET_YYYY_MM <- c("2030-04", "2035-04", "2040-04", "2045-04", "2050-04")

# 変化率計算に使う過去3期間。すべて4月でそろえる。
CCR_PERIODS <- data.frame(
  period_id = c("p1_2010_2015", "p2_2015_2020", "p3_2020_2025"),
  yyyy_mm_from = c("2010-04", "2015-04", "2020-04"),
  yyyy_mm_to   = c("2015-04", "2020-04", "2025-04"),
  recent_weight = c(0.2, 0.3, 0.5),
  stringsAsFactors = FALSE
)

# 子ども女性比に使う観測時点。
CWR_YEARS <- data.frame(
  cwr_year_id = c("cwr_2015", "cwr_2020", "cwr_2025"),
  yyyy_mm = c("2015-04", "2020-04", "2025-04"),
  recent_weight = c(0.2, 0.3, 0.5),
  stringsAsFactors = FALSE
)

PROJECTION_TARGET_AREA_LEVELS <- "city"
PROJECTION_AREA_MERGE_RULES <- data.frame(
  area_level = character(), from_area_name_canonical = character(), to_area_name_canonical = character(),
  merge_scope = character(), note = character(), stringsAsFactors = FALSE
)

projection <- list(
  base_yyyy_mm = BASE_YYYY_MM,
  target_yyyy_mm = PROJECTION_TARGET_YYYY_MM,
  ccr_periods = CCR_PERIODS,
  cwr_years = CWR_YEARS,
  area_levels = PROJECTION_TARGET_AREA_LEVELS,
  area_merge_rules = PROJECTION_AREA_MERGE_RULES
)
