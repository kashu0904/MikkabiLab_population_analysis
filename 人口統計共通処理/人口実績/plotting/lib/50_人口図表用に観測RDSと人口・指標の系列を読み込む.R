# -*- coding: UTF-8 -*-
# 50_人口図表用に観測RDSと人口・指標の系列を読み込む.R
# 50代工程: 41工程RDSの読込・対象グループ作成・描画用データ整形

pop50_read_41_manifest <- function(project_root, input_41_run_dir = NULL) {
  root <- file.path(project_root, "data", "exports", "41_area_csv_rds")
  run_dir <- input_41_run_dir
  if (is.null(run_dir) || !nzchar(as.character(run_dir))) {
    run_dir <- pop50_latest_run_dir(root, required_rel_files = file.path("audit", "export_manifest.csv"))
  }
  manifest_path <- file.path(run_dir, "audit", "export_manifest.csv")
  if (!file.exists(manifest_path)) stop("41工程 export_manifest.csv が見つかりません: ", manifest_path, call. = FALSE)
  mf <- read.csv(manifest_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  mf$path <- pop50_norm_path(mf$path)
  list(run_dir = pop50_norm_path(run_dir), manifest = mf, manifest_path = pop50_norm_path(manifest_path))
}

pop50_manifest_rds <- function(mf, label, export_districts = character(0), category = NULL, subcategory = NULL) {
  x <- mf[mf$file_type == "rds" & mf$export_file_label == label, , drop = FALSE]
  if (length(export_districts) > 0) x <- x[x$export_district_name %in% export_districts, , drop = FALSE]
  if (!is.null(category)) x <- x[x$output_category %in% category, , drop = FALSE]
  if (!is.null(subcategory)) x <- x[x$output_subcategory %in% subcategory, , drop = FALSE]
  x[order(x$output_category, x$output_subcategory, suppressWarnings(as.integer(x$output_order_no)), x$export_district_name), , drop = FALSE]
}

pop50_read_rds_rows <- function(mf_rows, label_for_error = "") {
  if (nrow(mf_rows) == 0) return(data.frame())
  out <- vector("list", nrow(mf_rows))
  for (i in seq_len(nrow(mf_rows))) {
    p <- mf_rows$path[i]
    if (!file.exists(p)) stop("RDSが見つかりません: ", p, call. = FALSE)
    df <- readRDS(p)
    df$.__source_rds <- p
    df$.__manifest_export_district_name <- mf_rows$export_district_name[i]
    df$.__manifest_output_category <- mf_rows$output_category[i]
    df$.__manifest_output_subcategory <- mf_rows$output_subcategory[i]
    df$.__manifest_output_order_no <- mf_rows$output_order_no[i]
    out[[i]] <- df
  }
  dplyr::bind_rows(out)
}

pop50_make_area_key <- function(df) {
  if (nrow(df) == 0) return(character(0))
  area_id <- if ("area_id" %in% names(df)) as.character(df$area_id) else ""
  area_name <- if ("area_name_canonical" %in% names(df)) as.character(df$area_name_canonical) else as.character(df$area_display_name)
  paste(area_id, area_name, sep = "__")
}

pop50_area_order <- function(df) {
  if (nrow(df) == 0) return(data.frame())
  df$.__area_key <- pop50_make_area_key(df)
  d <- df |>
    dplyr::group_by(.__area_key) |>
    dplyr::summarise(
      area_display_name = dplyr::first(area_display_name),
      area_name_canonical = dplyr::first(area_name_canonical),
      area_role = dplyr::first(area_role),
      area_level = dplyr::first(area_level),
      area_sort_order = suppressWarnings(min(as.numeric(area_sort_order), na.rm = TRUE)),
      .groups = "drop"
    ) |>
    dplyr::arrange(area_sort_order, area_display_name)
  d
}

pop50_filter_total_sex <- function(df) {
  if (nrow(df) == 0) return(df)
  if ("sex" %in% names(df)) df <- df[df$sex == "total", , drop = FALSE]
  df
}

pop50_prepare_timeseries <- function(ind_df, age5_df = data.frame()) {
  if (nrow(ind_df) == 0) return(data.frame())
  ind <- ind_df
  ind$.__area_key <- pop50_make_area_key(ind)
  ind$year <- substr(ind$yyyy_mm, 1, 4)
  ind$total_population_calc <- suppressWarnings(as.numeric(ind$age_0_14_population)) + suppressWarnings(as.numeric(ind$age_15_64_population)) + suppressWarnings(as.numeric(ind$age_65_plus_population))
  if (!"total_population" %in% names(ind)) ind$total_population <- ind$total_population_calc
  ind$total_population <- ind$total_population_calc

  if (nrow(age5_df) > 0) {
    a5 <- pop50_filter_total_sex(age5_df)
    a5$.__area_key <- pop50_make_area_key(a5)
    a5$age5_min <- suppressWarnings(as.integer(a5$age5_min))
    a5$population <- suppressWarnings(as.numeric(a5$population))
    a5_wide <- a5 |>
      dplyr::mutate(age_key = paste0("age5_", sprintf("%02d", age5_min))) |>
      dplyr::select(yyyy_mm, .__area_key, age_key, population) |>
      tidyr::pivot_wider(names_from = age_key, values_from = population, values_fill = NA_real_)
    ind <- dplyr::left_join(ind, a5_wide, by = c("yyyy_mm", ".__area_key"))
  }

  ind$pop_00_04 <- if ("age5_00" %in% names(ind)) suppressWarnings(as.numeric(ind$age5_00)) else NA_real_
  ind$pop_00_14 <- suppressWarnings(as.numeric(ind$age_0_14_population))
  ind$pop_15_64 <- suppressWarnings(as.numeric(ind$age_15_64_population))
  ind$pop_65_plus <- suppressWarnings(as.numeric(ind$age_65_plus_population))
  ind$pop_75_plus <- suppressWarnings(as.numeric(ind$age_75_plus_population))
  ind$ratio_ageing <- suppressWarnings(as.numeric(ind$aging_rate))
  ind$ratio_late <- suppressWarnings(as.numeric(ind$late_stage_elderly_rate))
  ind$ratio_dep <- suppressWarnings(as.numeric(ind$dependency_ratio))
  ind$ratio_dep_youth <- suppressWarnings(as.numeric(ind$child_dependency_ratio))
  ind$ratio_dep_old <- suppressWarnings(as.numeric(ind$old_age_dependency_ratio))

  # 指標が存在しない/空の場合の補完。35/41工程側で作成済みならそちらを優先する。
  missing_late <- is.na(ind$ratio_late) & !is.na(ind$pop_75_plus) & !is.na(ind$total_population) & ind$total_population > 0
  ind$ratio_late[missing_late] <- ind$pop_75_plus[missing_late] / ind$total_population[missing_late] * 100
  missing_dep <- is.na(ind$ratio_dep) & !is.na(ind$pop_00_14) & !is.na(ind$pop_65_plus) & !is.na(ind$pop_15_64) & ind$pop_15_64 > 0
  ind$ratio_dep[missing_dep] <- (ind$pop_00_14[missing_dep] + ind$pop_65_plus[missing_dep]) / ind$pop_15_64[missing_dep] * 100
  missing_ydep <- is.na(ind$ratio_dep_youth) & !is.na(ind$pop_00_14) & !is.na(ind$pop_15_64) & ind$pop_15_64 > 0
  ind$ratio_dep_youth[missing_ydep] <- ind$pop_00_14[missing_ydep] / ind$pop_15_64[missing_ydep] * 100
  missing_odep <- is.na(ind$ratio_dep_old) & !is.na(ind$pop_65_plus) & !is.na(ind$pop_15_64) & ind$pop_15_64 > 0
  ind$ratio_dep_old[missing_odep] <- ind$pop_65_plus[missing_odep] / ind$pop_15_64[missing_odep] * 100

  ind
}

pop50_available_yyyy_mm <- function(df, months = character(0), mode = "all", explicit_yyyy_mm = character(0)) {
  vals <- sort(unique(as.character(df$yyyy_mm)))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(months) > 0) vals <- vals[substr(vals, 6, 7) %in% months]
  if (length(explicit_yyyy_mm) > 0) vals <- intersect(vals, explicit_yyyy_mm)
  if (identical(mode, "latest")) return(tail(vals, 1))
  if (identical(mode, "all")) return(vals)
  if (identical(mode, "explicit")) return(intersect(vals, explicit_yyyy_mm))
  stop("未知のyyyy_mm mode: ", mode, call. = FALSE)
}

pop50_build_group_district_with_member_areas <- function(mf, target_district, log = NULL) {
  ind_m <- pop50_manifest_rds(mf, "population_indicators", export_districts = target_district, category = "地区")
  a5_m <- pop50_manifest_rds(mf, "population_age5", export_districts = target_district, category = "地区")
  if (nrow(ind_m) == 0) return(NULL)
  list(
    group_profile = "district_with_member_areas",
    group_name = target_district,
    indicators = pop50_read_rds_rows(ind_m),
    age5 = pop50_read_rds_rows(a5_m),
    source_manifest = dplyr::bind_rows(ind_m, a5_m)
  )
}

pop50_first_total_rows <- function(df) {
  if (nrow(df) == 0) return(df)
  if ("area_role" %in% names(df)) {
    x <- df[df$area_role == "district_total", , drop = FALSE]
    if (nrow(x) > 0) return(x)
  }
  df$.__area_key <- pop50_make_area_key(df)
  first_key <- pop50_area_order(df)$.__area_key[1]
  df[df$.__area_key == first_key, , drop = FALSE]
}

pop50_ward_districts_for_name <- function(ward_name, cfg) {
  # 区グループは、41工程に「区全体+各地区」というセットRDSが存在しないため、
  # 50工程側で「行政単位の区RDS」+「各地区RDSの地区全体行」を合成する。
  # 公式時系列を優先し、現行3区ベースへの過去遡及再集計はここでは行わない。
  maps <- cfg$order$official_ward_districts %||% NULL
  if (!is.null(maps) && !is.null(maps[[ward_name]])) return(maps[[ward_name]])
  maps <- cfg$order$post_reorg_ward_districts %||% NULL
  if (!is.null(maps) && !is.null(maps[[ward_name]])) return(maps[[ward_name]])
  maps <- cfg$order$pre_reorg_ward_districts %||% NULL
  if (!is.null(maps) && !is.null(maps[[ward_name]])) return(maps[[ward_name]])
  character(0)
}

pop50_filter_child_to_parent_dates <- function(parent_df, child_df) {
  if (nrow(parent_df) == 0 || nrow(child_df) == 0 || !"yyyy_mm" %in% names(parent_df) || !"yyyy_mm" %in% names(child_df)) return(child_df[0, , drop = FALSE])
  parent_dates <- unique(as.character(parent_df$yyyy_mm))
  child_df[as.character(child_df$yyyy_mm) %in% parent_dates, , drop = FALSE]
}

pop50_bind_parent_and_children <- function(parent_df, child_df, child_order_names) {
  if (nrow(parent_df) > 0) parent_df$area_sort_order <- 0
  if (nrow(child_df) > 0) {
    child_df$.__child_order <- match(child_df$.__manifest_export_district_name, child_order_names)
    child_df$area_sort_order <- child_df$.__child_order
  }
  dplyr::bind_rows(parent_df, child_df)
}

pop50_build_group_ward_with_district_totals <- function(mf, ward_name, cfg, log = NULL) {
  districts <- pop50_ward_districts_for_name(ward_name, cfg)

  unit_ind_m <- pop50_manifest_rds(mf, "population_indicators", export_districts = ward_name, category = "行政単位")
  unit_a5_m <- pop50_manifest_rds(mf, "population_age5", export_districts = ward_name, category = "行政単位")
  if (nrow(unit_ind_m) == 0) return(NULL)

  unit_ind <- pop50_first_total_rows(pop50_read_rds_rows(unit_ind_m))
  unit_a5 <- pop50_first_total_rows(pop50_read_rds_rows(unit_a5_m))

  child_ind <- data.frame()
  child_a5 <- data.frame()
  child_ind_m <- data.frame()
  child_a5_m <- data.frame()
  if (length(districts) > 0) {
    child_ind_m <- pop50_manifest_rds(mf, "population_indicators", export_districts = districts, category = "地区")
    child_a5_m <- pop50_manifest_rds(mf, "population_age5", export_districts = districts, category = "地区")
    child_ind <- pop50_filter_child_to_parent_dates(unit_ind, pop50_first_total_rows(pop50_read_rds_rows(child_ind_m)))
    child_a5 <- pop50_filter_child_to_parent_dates(unit_a5, pop50_first_total_rows(pop50_read_rds_rows(child_a5_m)))
  }

  ind <- pop50_bind_parent_and_children(unit_ind, child_ind, districts)
  a5 <- pop50_bind_parent_and_children(unit_a5, child_a5, districts)

  list(
    group_profile = "ward_with_district_totals",
    group_name = ward_name,
    indicators = ind,
    age5 = a5,
    source_manifest = dplyr::bind_rows(unit_ind_m, unit_a5_m, child_ind_m, child_a5_m)
  )
}

pop50_city_admin_units <- function(cfg) {
  # 浜松市セットも公式時系列を優先する。
  # 2023-10までは旧7区、2024-04以降は新3区がRDS側に存在するため、
  # ここでは浜松市+旧区+新区を読み、各年月に存在する行政単位をそのまま使う。
  unique(c(cfg$order$city_name %||% "浜松市", cfg$order$pre_reorg_ward_units %||% character(0), cfg$order$post_reorg_ward_units %||% character(0)))
}

pop50_city_unit_order <- function(df, cfg) {
  n <- nrow(df)
  if (n == 0) return(numeric(0))
  name <- as.character(df$.__manifest_export_district_name %||% "")
  ym <- if ("yyyy_mm" %in% names(df)) as.character(df$yyyy_mm) else rep("", n)
  pre_units <- cfg$order$pre_reorg_ward_units %||% character(0)
  post_units <- cfg$order$post_reorg_ward_units %||% character(0)
  out <- rep(999L, n)
  out[name == (cfg$order$city_name %||% "浜松市")] <- 0L
  pre_idx <- match(name, pre_units)
  post_idx <- match(name, post_units)
  is_post_period <- !is.na(ym) & nzchar(ym) & ym >= (cfg$order$ward_reorg %||% "2024-01")
  out[!is_post_period & !is.na(pre_idx)] <- pre_idx[!is_post_period & !is.na(pre_idx)]
  out[is_post_period & !is.na(post_idx)] <- post_idx[is_post_period & !is.na(post_idx)]
  # 年月が判定できない行は、公式順のフォールバックで安定させる。
  official <- cfg$order$official_ward_units %||% unique(c(pre_units, post_units))
  fallback_idx <- match(name, official)
  needs_fb <- out == 999L & !is.na(fallback_idx)
  out[needs_fb] <- fallback_idx[needs_fb]
  out
}

pop50_build_group_city_with_ward_totals <- function(mf, cfg, log = NULL) {
  units <- pop50_city_admin_units(cfg)
  ind_m <- pop50_manifest_rds(mf, "population_indicators", export_districts = units, category = "行政単位")
  a5_m <- pop50_manifest_rds(mf, "population_age5", export_districts = units, category = "行政単位")
  if (nrow(ind_m) == 0) return(NULL)
  ind <- pop50_first_total_rows(pop50_read_rds_rows(ind_m))
  a5 <- pop50_first_total_rows(pop50_read_rds_rows(a5_m))
  ind$area_sort_order <- pop50_city_unit_order(ind, cfg)
  a5$area_sort_order <- pop50_city_unit_order(a5, cfg)
  list(
    group_profile = "city_with_ward_totals",
    group_name = cfg$order$city_name %||% "浜松市",
    indicators = ind,
    age5 = a5,
    source_manifest = dplyr::bind_rows(ind_m, a5_m)
  )
}

pop50_write_input_files <- function(log, source_manifest) {
  if (is.null(source_manifest) || nrow(source_manifest) == 0) return(invisible(FALSE))
  for (i in seq_len(nrow(source_manifest))) {
    pop50_append_csv_row(
      log$input_csv,
      header = c("timestamp", "profile_name", "export_file_label", "export_district_name", "file_type", "path", "sha256"),
      row = c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), source_manifest$profile_name[i] %||% "", source_manifest$export_file_label[i], source_manifest$export_district_name[i], source_manifest$file_type[i], source_manifest$path[i], source_manifest$sha256[i] %||% "")
    )
  }
  invisible(TRUE)
}
