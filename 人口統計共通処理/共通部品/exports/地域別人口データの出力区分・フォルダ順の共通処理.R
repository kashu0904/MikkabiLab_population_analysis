# Shared export folder and geographic ordering.
DISTRICT_OUTPUT_AREAS <- .population$geography$districts
DISTRICT_OUTPUT_ORDER <- setNames(seq_along(DISTRICT_OUTPUT_AREAS), DISTRICT_OUTPUT_AREAS)

ADMIN_CITY_AREAS <- .population$geography$city
ADMIN_CITY_ORDER <- setNames(seq_along(ADMIN_CITY_AREAS), ADMIN_CITY_AREAS)

ADMIN_PRE_WARD_REORG_AREAS <- .population$geography$pre_wards
ADMIN_PRE_WARD_REORG_ORDER <- setNames(seq_along(ADMIN_PRE_WARD_REORG_AREAS), ADMIN_PRE_WARD_REORG_AREAS)

ADMIN_POST_WARD_REORG_AREAS <- .population$geography$post_wards
ADMIN_POST_WARD_REORG_ORDER <- setNames(seq_along(ADMIN_POST_WARD_REORG_AREAS), ADMIN_POST_WARD_REORG_AREAS)

lookup_order <- function(order_map, key, fallback = 9999L) {
  if (key %in% names(order_map)) return(as.integer(order_map[[key]]))
  fallback
}
make_area_folder_name <- function(order_no, area_name) {
  paste0(sprintf("%02d", as.integer(order_no)), "_", safe_file_name(area_name))
}

get_output_slices <- function(export_district_name) {
  d <- as.character(export_district_name)

  if (d %in% ADMIN_CITY_AREAS) {
    return(data.frame(
      output_category = "行政単位",
      output_subcategory = d,
      output_order_no = lookup_order(ADMIN_CITY_ORDER, d),
      date_filter_sql = "TRUE",
      stringsAsFactors = FALSE
    ))
  }

  # 天竜区は再編前後で名称が同じため、年月で行政区再編前/後に分けて出す。
  if (d %in% ADMIN_PRE_WARD_REORG_AREAS && d %in% ADMIN_POST_WARD_REORG_AREAS) {
    return(data.frame(
      output_category = c("行政単位", "行政単位"),
      output_subcategory = c("行政区再編前", "行政区再編後"),
      output_order_no = c(lookup_order(ADMIN_PRE_WARD_REORG_ORDER, d), lookup_order(ADMIN_POST_WARD_REORG_ORDER, d)),
      date_filter_sql = c(
        paste0("yyyy_mm < ", sql_quote(WARD_REORG_YYYY_MM)),
        paste0("yyyy_mm >= ", sql_quote(WARD_REORG_YYYY_MM))
      ),
      stringsAsFactors = FALSE
    ))
  }

  if (d %in% ADMIN_PRE_WARD_REORG_AREAS) {
    return(data.frame(
      output_category = "行政単位",
      output_subcategory = "行政区再編前",
      output_order_no = lookup_order(ADMIN_PRE_WARD_REORG_ORDER, d),
      date_filter_sql = paste0("yyyy_mm < ", sql_quote(WARD_REORG_YYYY_MM)),
      stringsAsFactors = FALSE
    ))
  }

  if (d %in% ADMIN_POST_WARD_REORG_AREAS) {
    return(data.frame(
      output_category = "行政単位",
      output_subcategory = "行政区再編後",
      output_order_no = lookup_order(ADMIN_POST_WARD_REORG_ORDER, d),
      date_filter_sql = paste0("yyyy_mm >= ", sql_quote(WARD_REORG_YYYY_MM)),
      stringsAsFactors = FALSE
    ))
  }

  # 上記に該当しないものは地区として扱う。
  # DISTRICT_OUTPUT_AREAS にない地区名が来た場合も、9999_地区名 として落とさず出力する。
  data.frame(
    output_category = "地区",
    output_subcategory = "地区",
    output_order_no = lookup_order(DISTRICT_OUTPUT_ORDER, d),
    date_filter_sql = "TRUE",
    stringsAsFactors = FALSE
  )
}

get_output_base_dir <- function(run_root, slice, export_district_name) {
  area_folder <- make_area_folder_name(slice$output_order_no, export_district_name)
  if (identical(slice$output_category, "地区")) {
    return(file.path(run_root, "地区", area_folder))
  }
  file.path(run_root, "行政単位", slice$output_subcategory, area_folder)
}

