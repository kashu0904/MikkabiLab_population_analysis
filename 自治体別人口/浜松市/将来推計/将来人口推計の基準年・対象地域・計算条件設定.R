# Dates and geographic scope of the existing Hamamatsu projection.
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

PROJECTION_TARGET_AREA_LEVELS <- c("district")

# 地区定義補正。
# 萩丘地区は花川地区を吸収しているため、36工程では全期間で花川地区を萩丘地区へ合算する。
# これにより、2010・2015の51地区を、2020・2025と同じ50地区基準へ寄せてからCCR/CWRを算出する。
PROJECTION_AREA_MERGE_RULES <- data.frame(
  area_level = "district",
  from_area_name_canonical = "花川地区",
  to_area_name_canonical = "萩丘地区",
  merge_scope = "all_projection_input_years",
  note = "萩丘地区が花川地区を吸収したため、将来推計用の地区定義を2025年基準へそろえる。",
  stringsAsFactors = FALSE
)

projection <- list(
  base_yyyy_mm = BASE_YYYY_MM,
  target_yyyy_mm = PROJECTION_TARGET_YYYY_MM,
  ccr_periods = CCR_PERIODS,
  cwr_years = CWR_YEARS,
  area_levels = PROJECTION_TARGET_AREA_LEVELS,
  area_merge_rules = PROJECTION_AREA_MERGE_RULES
)
