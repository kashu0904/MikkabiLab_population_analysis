# Column order shared by the legacy Excel adapter and normalized CSV loader.
population_long_columns <- c(
  "dataset_run_id", "yyyy_mm", "date", "source_workbook", "source_sheet", "source_workbook_area",
  "source_category", "source_subcategory", "source_era_dir", "source_admin_area_name",
  "block_index", "block_start_row", "area_name", "area_name_raw", "area_name_clean", "area_name_marker_removed", "area_compare_key",
  "area_level", "district_name", "suppression_marker", "suppression_group_id", "suppression_role", "is_suppression_marked",
  "sex", "age", "age_label", "age_is_open_end", "population_raw", "population", "population_status", "is_cell_suppressed_x",
  "source_row", "source_col", "is_canonical"
)
