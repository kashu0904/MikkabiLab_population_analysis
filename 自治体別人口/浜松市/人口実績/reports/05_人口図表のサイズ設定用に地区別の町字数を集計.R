# -*- coding: UTF-8 -*-
# 05_人口図表のサイズ設定用に地区別の町字数を集計.R
# 50代工程 補助: 41工程RDSから地区別の町字数サマリーを出力する。
#
# 目的:
#   50工程の latest_total_bar / latest_arate_bar / latest_total_pie で使う
#   町字数連動デザイン調整のため、地区ごとの町字数を一覧化する。
#
# 方針:
#   - 入力正本は50工程と同じ 41工程RDS / audit/export_manifest.csv。
#   - ExcelやDuckDBは読まない。
#   - 地区全体 district_total と町字 member_area を分けて数える。
#   - 現行50工程の area_count_controls に渡される町字数と、最新年月で実際に描かれる町字数を両方出す。

# =========================
# 設定
# =========================

if (!exists("INPUT_41_RUN_DIR")) INPUT_41_RUN_DIR <- NULL
INPUT_41_RUN_DIR <- .population$input("41", INPUT_41_RUN_DIR)

# character(0) なら41工程manifestに存在する全地区を対象にする。
# 例: AREA_COUNT_TARGET_DISTRICTS <- c("三ヶ日地区", "細江地区")
if (!exists("AREA_COUNT_TARGET_DISTRICTS")) AREA_COUNT_TARGET_DISTRICTS <- character(0)

# 50工程の PLOT_TREND_MONTHS とそろえる。標準は4月のみ。
# character(0) にすると全月を対象にする。
if (!exists("AREA_COUNT_MONTHS")) AREA_COUNT_MONTHS <- c("04")

# TRUEなら、地区ごとの町字一覧も別CSVで出す。
if (!exists("AREA_COUNT_WRITE_AREA_LIST")) AREA_COUNT_WRITE_AREA_LIST <- TRUE

# TRUEならコンソールにも主要結果を出す。
if (!exists("AREA_COUNT_PRINT_CONSOLE")) AREA_COUNT_PRINT_CONSOLE <- TRUE

# NULLなら figures/浜松市/50_population_area_counts/<run_id> に出す。
# 直接指定する場合は絶対パスまたはプロジェクトルートからの相対パス。
if (!exists("AREA_COUNT_OUTPUT_DIR")) AREA_COUNT_OUTPUT_DIR <- NULL

# =========================
# bootstrap
# =========================


pop50_area_count_required_libs <- c(
  "50_人口図表の保存形式・出力パス・実行ログ処理.R",
  "50_人口図表の配色・文字・レイアウト設定.R",
  "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R"
)

pop50_area_count_norm_candidates <- function(x) {
  x <- x[!is.na(x) & nzchar(x)]
  unique(normalizePath(x, winslash = "/", mustWork = FALSE))
}

pop50_area_count_is_code_root <- function(root) {
  if (length(root) != 1 || is.na(root) || !nzchar(root)) return(FALSE)
  file.exists(file.path(root, "50_観測人口の推移・年齢構成・人口ピラミッドを出力.R")) &&
    dir.exists(file.path(root, "lib")) &&
    all(file.exists(file.path(root, "lib", pop50_area_count_required_libs)))
}


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
CODE_ROOT <- .population$figure_code

source(file.path(CODE_ROOT, "lib", "50_人口図表の保存形式・出力パス・実行ログ処理.R"), encoding = "UTF-8", local = environment())
pop50_ensure_package("jsonlite")
pop50_ensure_package("ggplot2")
pop50_ensure_package("dplyr")
pop50_ensure_package("tidyr")

source(file.path(CODE_ROOT, "lib", "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R"), encoding = "UTF-8", local = environment())

cfg <- POP50_CFG_V1
cfg <- pop50_ensure_cfg_defaults_v1(cfg)
pop50_validate_cfg_v1(cfg)

PROJECT_ROOT <- .population$workspace
RUN_ID <- .population$run_id(pop50_make_run_id("pop50_area_counts"))

if (is.null(AREA_COUNT_OUTPUT_DIR) || !nzchar(as.character(AREA_COUNT_OUTPUT_DIR))) {
  RUN_ROOT <- .population$figure_path("50_population_area_counts", RUN_ID)
} else {
  out0 <- as.character(AREA_COUNT_OUTPUT_DIR)[1]
  if (grepl("^([A-Za-z]:)?[\\/]", out0)) {
    RUN_ROOT <- out0
  } else {
    RUN_ROOT <- file.path(PROJECT_ROOT, out0)
  }
}
RUN_ROOT <- pop50_norm_path(RUN_ROOT)
pop50_mkdir_p(RUN_ROOT)
pop50_mkdir_p(file.path(RUN_ROOT, "audit"))

# =========================
# 小ユーティリティ
# =========================

pop50_area_count_write_csv_utf8_bom <- function(df, path) {
  pop50_mkdir_p(dirname(path))
  path <- pop50_norm_path(path)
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
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = {
    try(close(out), silent = TRUE)
    try(unlink(tmp), silent = TRUE)
  })
  invisible(path)
}

pop50_area_count_collapse <- function(x) {
  x <- unique(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  paste(x, collapse = ";")
}

pop50_area_count_latest_like <- function(df) {
  order <- pop50_area_order(df)
  if (nrow(order) == 0) return(0L)
  base_area <- order$area_display_name[1]
  as.integer(sum(order$area_display_name != base_area))
}

pop50_area_count_member_rows <- function(df) {
  if (nrow(df) == 0) return(df)
  if ("area_role" %in% names(df)) {
    return(df[df$area_role == "member_area", , drop = FALSE])
  }
  # area_role が無い古いRDSに対する保険。先頭areaを地区全体とみなし、それ以外を町字扱いにする。
  df$.__area_key <- pop50_make_area_key(df)
  ord <- pop50_area_order(df)
  if (nrow(ord) == 0) return(df[FALSE, , drop = FALSE])
  df[df$.__area_key != ord$.__area_key[1], , drop = FALSE]
}

pop50_area_count_total_rows <- function(df) {
  if (nrow(df) == 0) return(df)
  if ("area_role" %in% names(df)) {
    return(df[df$area_role == "district_total", , drop = FALSE])
  }
  df$.__area_key <- pop50_make_area_key(df)
  ord <- pop50_area_order(df)
  if (nrow(ord) == 0) return(df[FALSE, , drop = FALSE])
  df[df$.__area_key == ord$.__area_key[1], , drop = FALSE]
}

pop50_area_count_period_counts <- function(df) {
  yms <- sort(unique(as.character(df$yyyy_mm)))
  yms <- yms[!is.na(yms) & nzchar(yms)]
  if (length(yms) == 0) return(data.frame())

  out <- vector("list", length(yms))
  for (i in seq_along(yms)) {
    ym <- yms[i]
    d <- df[df$yyyy_mm == ym, , drop = FALSE]
    d$.__area_key <- pop50_make_area_key(d)
    mem <- pop50_area_count_member_rows(d)
    tot <- pop50_area_count_total_rows(d)
    out[[i]] <- data.frame(
      yyyy_mm = ym,
      district_total_count = length(unique(pop50_make_area_key(tot))),
      member_area_count = length(unique(pop50_make_area_key(mem))),
      all_area_count = length(unique(pop50_make_area_key(d))),
      area_count_used_by_50_latest_design_if_this_period = pop50_area_count_latest_like(d),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out)
}

pop50_area_count_selected_band <- function(cfg, plot_type, n) {
  ac <- cfg$gg$area_count_controls[[plot_type]] %||% NULL
  if (is.null(ac) || !isTRUE(ac$enabled)) {
    return(data.frame(
      plot_type = plot_type,
      area_count = n,
      area_count_band = NA_character_,
      width_in = NA_real_,
      height_in = NA_real_,
      panel_width_in = NA_real_,
      panel_height_in = NA_real_,
      axis_b_height_in = NA_real_,
      axis_text_x_size = NA_real_,
      label_top_n = NA_integer_,
      stringsAsFactors = FALSE
    ))
  }
  br <- ac$breaks %||% NULL
  idx <- which(n <= br)[1]
  if (is.na(idx)) idx <- length(br)
  lower <- if (idx <= 1) 0 else br[[idx - 1]]
  upper <- br[[idx]]
  band <- if (is.infinite(upper)) paste0(">", lower) else paste0(lower + 1, "-", upper)
  pick <- function(x) {
    if (is.null(x) || length(x) == 0) return(NA)
    x[[min(idx, length(x))]]
  }
  data.frame(
    plot_type = plot_type,
    area_count = n,
    area_count_band = band,
    width_in = suppressWarnings(as.numeric(pick(ac$width_in))),
    height_in = suppressWarnings(as.numeric(pick(ac$height_in))),
    panel_width_in = suppressWarnings(as.numeric(pick(ac$panel_width_in))),
    panel_height_in = suppressWarnings(as.numeric(pick(ac$panel_height_in))),
    axis_b_height_in = suppressWarnings(as.numeric(pick(ac$axis_b_height_in))),
    axis_text_x_size = suppressWarnings(as.numeric(pick(ac$axis_text_x_size))),
    label_top_n = suppressWarnings(as.integer(pick(ac$label_top_n))),
    stringsAsFactors = FALSE
  )
}

# =========================
# 入力読込
# =========================

input41 <- pop50_read_41_manifest(PROJECT_ROOT, INPUT_41_RUN_DIR)
mf <- input41$manifest

available_districts <- unique(mf$export_district_name[
  mf$file_type == "rds" &
    mf$export_file_label == "population_indicators" &
    mf$output_category == "地区"
])
available_districts <- available_districts[!is.na(available_districts) & nzchar(available_districts)]

if (length(AREA_COUNT_TARGET_DISTRICTS) == 0) {
  target_districts <- available_districts
} else {
  missing <- setdiff(AREA_COUNT_TARGET_DISTRICTS, available_districts)
  if (length(missing) > 0) warning("41工程manifestに存在しない地区があります: ", paste(missing, collapse = ", "))
  target_districts <- intersect(AREA_COUNT_TARGET_DISTRICTS, available_districts)
}

if (length(target_districts) == 0) {
  stop("対象地区がありません。INPUT_41_RUN_DIR または AREA_COUNT_TARGET_DISTRICTS を確認してください。", call. = FALSE)
}

# cfg$order$district_output_areas の順を優先し、manifestにしかない地区は後ろへ回す。
district_order <- cfg$order$district_output_areas %||% character(0)
target_districts <- c(intersect(district_order, target_districts), setdiff(target_districts, district_order))

# =========================
# 集計
# =========================

summary_list <- list()
period_list <- list()
area_list <- list()
design_list <- list()

for (d in target_districts) {
  ind_m <- pop50_manifest_rds(mf, "population_indicators", export_districts = d, category = "地区")
  if (nrow(ind_m) == 0) next

  ind <- pop50_read_rds_rows(ind_m)
  if (nrow(ind) == 0) next
  if (length(AREA_COUNT_MONTHS) > 0 && "yyyy_mm" %in% names(ind)) {
    ind <- ind[substr(as.character(ind$yyyy_mm), 6, 7) %in% AREA_COUNT_MONTHS, , drop = FALSE]
  }
  if (nrow(ind) == 0) next

  ind$.__area_key <- pop50_make_area_key(ind)
  period_counts <- pop50_area_count_period_counts(ind)
  if (nrow(period_counts) == 0) next
  period_counts$export_district_name <- d
  period_counts <- period_counts[, c("export_district_name", setdiff(names(period_counts), "export_district_name")), drop = FALSE]
  period_list[[length(period_list) + 1L]] <- period_counts

  latest_yyyy_mm <- max(period_counts$yyyy_mm, na.rm = TRUE)
  latest_count <- period_counts$member_area_count[period_counts$yyyy_mm == latest_yyyy_mm][1]
  min_count <- min(period_counts$member_area_count, na.rm = TRUE)
  max_count <- max(period_counts$member_area_count, na.rm = TRUE)
  min_yms <- period_counts$yyyy_mm[period_counts$member_area_count == min_count]
  max_yms <- period_counts$yyyy_mm[period_counts$member_area_count == max_count]

  mem_all <- pop50_area_count_member_rows(ind)
  tot_all <- pop50_area_count_total_rows(ind)
  unique_member_count <- length(unique(pop50_make_area_key(mem_all)))
  unique_total_count <- length(unique(pop50_make_area_key(tot_all)))
  unique_all_count <- length(unique(pop50_make_area_key(ind)))
  area_count_used_by_current_50 <- pop50_area_count_latest_like(ind)

  summary_list[[length(summary_list) + 1L]] <- data.frame(
    export_district_name = d,
    latest_yyyy_mm = latest_yyyy_mm,
    latest_member_area_count = as.integer(latest_count),
    min_member_area_count_by_yyyy_mm = as.integer(min_count),
    min_member_area_count_yyyy_mm = pop50_area_count_collapse(min_yms),
    max_member_area_count_by_yyyy_mm = as.integer(max_count),
    max_member_area_count_yyyy_mm = pop50_area_count_collapse(max_yms),
    member_area_count_unique_in_target_months = as.integer(unique_member_count),
    district_total_count_unique_in_target_months = as.integer(unique_total_count),
    all_area_count_unique_in_target_months = as.integer(unique_all_count),
    area_count_used_by_current_50_area_count_controls = as.integer(area_count_used_by_current_50),
    latest_count_differs_from_current_50_design_count = as.character(as.integer(latest_count) != as.integer(area_count_used_by_current_50)),
    has_member_area_count_change_by_yyyy_mm = as.character(min_count != max_count),
    input_rds_count = nrow(ind_m),
    source_rds = pop50_area_count_collapse(ind_m$path),
    stringsAsFactors = FALSE
  )

  for (pt in c("latest_total_bar", "latest_arate_bar", "latest_total_pie")) {
    one <- pop50_area_count_selected_band(cfg, pt, area_count_used_by_current_50)
    one$export_district_name <- d
    design_list[[length(design_list) + 1L]] <- one[, c("export_district_name", setdiff(names(one), "export_district_name")), drop = FALSE]
  }

  if (isTRUE(AREA_COUNT_WRITE_AREA_LIST)) {
    mem_all$.__area_key <- pop50_make_area_key(mem_all)
    if (nrow(mem_all) > 0) {
      # aggregateにlist列を作らせないため、明示的に再集計する。
      keys <- unique(mem_all$.__area_key)
      rows <- vector("list", length(keys))
      for (i in seq_along(keys)) {
        k <- keys[i]
        z <- mem_all[mem_all$.__area_key == k, , drop = FALSE]
        rows[[i]] <- data.frame(
          export_district_name = d,
          area_key = k,
          area_display_name = as.character(z$area_display_name[1]),
          area_name_canonical = as.character(z$area_name_canonical[1]),
          area_level = as.character(z$area_level[1]),
          area_sort_order_min = suppressWarnings(min(as.numeric(z$area_sort_order), na.rm = TRUE)),
          first_yyyy_mm = min(as.character(z$yyyy_mm), na.rm = TRUE),
          last_yyyy_mm = max(as.character(z$yyyy_mm), na.rm = TRUE),
          period_count = length(unique(as.character(z$yyyy_mm))),
          stringsAsFactors = FALSE
        )
      }
      area_list[[length(area_list) + 1L]] <- do.call(rbind, rows)
    }
  }
}

summary_df <- if (length(summary_list) > 0) do.call(rbind, summary_list) else data.frame()
period_df <- if (length(period_list) > 0) do.call(rbind, period_list) else data.frame()
design_df <- if (length(design_list) > 0) do.call(rbind, design_list) else data.frame()
area_df <- if (length(area_list) > 0) do.call(rbind, area_list) else data.frame()

if (nrow(summary_df) == 0) stop("町字数サマリーを作成できませんでした。41工程RDSの内容を確認してください。", call. = FALSE)

summary_df$district_order_no <- match(summary_df$export_district_name, district_order)
summary_df$district_order_no[is.na(summary_df$district_order_no)] <- 9999L
summary_df <- summary_df[order(summary_df$district_order_no, summary_df$export_district_name), , drop = FALSE]
summary_df <- summary_df[, c("district_order_no", setdiff(names(summary_df), "district_order_no")), drop = FALSE]

period_df$district_order_no <- match(period_df$export_district_name, district_order)
period_df$district_order_no[is.na(period_df$district_order_no)] <- 9999L
period_df <- period_df[order(period_df$district_order_no, period_df$export_district_name, period_df$yyyy_mm), , drop = FALSE]
period_df <- period_df[, c("district_order_no", setdiff(names(period_df), "district_order_no")), drop = FALSE]

if (nrow(design_df) > 0) {
  design_df$district_order_no <- match(design_df$export_district_name, district_order)
  design_df$district_order_no[is.na(design_df$district_order_no)] <- 9999L
  design_df <- design_df[order(design_df$district_order_no, design_df$export_district_name, design_df$plot_type), , drop = FALSE]
  design_df <- design_df[, c("district_order_no", setdiff(names(design_df), "district_order_no")), drop = FALSE]
}

if (nrow(area_df) > 0) {
  area_df$district_order_no <- match(area_df$export_district_name, district_order)
  area_df$district_order_no[is.na(area_df$district_order_no)] <- 9999L
  area_df <- area_df[order(area_df$district_order_no, area_df$export_district_name, area_df$area_sort_order_min, area_df$area_display_name), , drop = FALSE]
  area_df <- area_df[, c("district_order_no", setdiff(names(area_df), "district_order_no")), drop = FALSE]
}

# 全地区内での最小・最大を明示する。
latest_min <- min(summary_df$latest_member_area_count, na.rm = TRUE)
latest_max <- max(summary_df$latest_member_area_count, na.rm = TRUE)
design_min <- min(summary_df$area_count_used_by_current_50_area_count_controls, na.rm = TRUE)
design_max <- max(summary_df$area_count_used_by_current_50_area_count_controls, na.rm = TRUE)
unique_min <- min(summary_df$member_area_count_unique_in_target_months, na.rm = TRUE)
unique_max <- max(summary_df$member_area_count_unique_in_target_months, na.rm = TRUE)

global_extremes_df <- rbind(
  data.frame(metric = "latest_member_area_count", extreme = "min", value = latest_min, districts = pop50_area_count_collapse(summary_df$export_district_name[summary_df$latest_member_area_count == latest_min]), stringsAsFactors = FALSE),
  data.frame(metric = "latest_member_area_count", extreme = "max", value = latest_max, districts = pop50_area_count_collapse(summary_df$export_district_name[summary_df$latest_member_area_count == latest_max]), stringsAsFactors = FALSE),
  data.frame(metric = "area_count_used_by_current_50_area_count_controls", extreme = "min", value = design_min, districts = pop50_area_count_collapse(summary_df$export_district_name[summary_df$area_count_used_by_current_50_area_count_controls == design_min]), stringsAsFactors = FALSE),
  data.frame(metric = "area_count_used_by_current_50_area_count_controls", extreme = "max", value = design_max, districts = pop50_area_count_collapse(summary_df$export_district_name[summary_df$area_count_used_by_current_50_area_count_controls == design_max]), stringsAsFactors = FALSE),
  data.frame(metric = "member_area_count_unique_in_target_months", extreme = "min", value = unique_min, districts = pop50_area_count_collapse(summary_df$export_district_name[summary_df$member_area_count_unique_in_target_months == unique_min]), stringsAsFactors = FALSE),
  data.frame(metric = "member_area_count_unique_in_target_months", extreme = "max", value = unique_max, districts = pop50_area_count_collapse(summary_df$export_district_name[summary_df$member_area_count_unique_in_target_months == unique_max]), stringsAsFactors = FALSE)
)

summary_path <- file.path(RUN_ROOT, "area_count_summary_by_district.csv")
period_path <- file.path(RUN_ROOT, "area_count_by_district_yyyy_mm.csv")
extreme_path <- file.path(RUN_ROOT, "area_count_global_extremes.csv")
design_path <- file.path(RUN_ROOT, "area_count_design_band_by_district.csv")
area_path <- file.path(RUN_ROOT, "area_count_member_area_list.csv")

pop50_area_count_write_csv_utf8_bom(summary_df, summary_path)
pop50_area_count_write_csv_utf8_bom(period_df, period_path)
pop50_area_count_write_csv_utf8_bom(global_extremes_df, extreme_path)
if (nrow(design_df) > 0) pop50_area_count_write_csv_utf8_bom(design_df, design_path)
if (isTRUE(AREA_COUNT_WRITE_AREA_LIST) && nrow(area_df) > 0) pop50_area_count_write_csv_utf8_bom(area_df, area_path)

manifest <- list(
  process = list(
    step_no = "50_aux",
    step_name = "export_area_count_summary_from_41_rds",
    run_id = RUN_ID,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = pop50_norm_path(PROJECT_ROOT),
    code_root = pop50_norm_path(CODE_ROOT),
    script_path = if (!is.na(SCRIPT_PATH)) pop50_norm_path(SCRIPT_PATH) else NA_character_,
    input_41_run_dir = pop50_norm_path(input41$run_dir),
    input_41_manifest = pop50_norm_path(input41$manifest_path),
    output_dir = pop50_norm_path(RUN_ROOT),
    status = "area_count_summary_created"
  ),
  settings = list(
    area_count_target_districts = AREA_COUNT_TARGET_DISTRICTS,
    area_count_months = AREA_COUNT_MONTHS,
    area_count_write_area_list = AREA_COUNT_WRITE_AREA_LIST
  ),
  outputs = list(
    summary_by_district = pop50_norm_path(summary_path),
    by_district_yyyy_mm = pop50_norm_path(period_path),
    global_extremes = pop50_norm_path(extreme_path),
    design_band_by_district = if (nrow(design_df) > 0) pop50_norm_path(design_path) else NA_character_,
    member_area_list = if (isTRUE(AREA_COUNT_WRITE_AREA_LIST) && nrow(area_df) > 0) pop50_norm_path(area_path) else NA_character_
  )
)

pop50_write_json_pretty(manifest, file.path(RUN_ROOT, "process_manifest.json"))

if (isTRUE(AREA_COUNT_PRINT_CONSOLE)) {
  cat("============================================================\n")
  cat("50工程 補助: 地区別町字数サマリー 完了\n")
  cat("INPUT_41_RUN_DIR: ", pop50_norm_path(input41$run_dir), "\n", sep = "")
  cat("OUTPUT_DIR: ", pop50_norm_path(RUN_ROOT), "\n", sep = "")
  cat("対象月: ", if (length(AREA_COUNT_MONTHS) == 0) "全月" else paste(AREA_COUNT_MONTHS, collapse = ","), "\n", sep = "")
  cat("------------------------------------------------------------\n")
  cat("最新年月ベース 最小町字数: ", latest_min, " / ", global_extremes_df$districts[global_extremes_df$metric == "latest_member_area_count" & global_extremes_df$extreme == "min"], "\n", sep = "")
  cat("最新年月ベース 最大町字数: ", latest_max, " / ", global_extremes_df$districts[global_extremes_df$metric == "latest_member_area_count" & global_extremes_df$extreme == "max"], "\n", sep = "")
  cat("現行50工程デザイン判定ベース 最小町字数: ", design_min, " / ", global_extremes_df$districts[global_extremes_df$metric == "area_count_used_by_current_50_area_count_controls" & global_extremes_df$extreme == "min"], "\n", sep = "")
  cat("現行50工程デザイン判定ベース 最大町字数: ", design_max, " / ", global_extremes_df$districts[global_extremes_df$metric == "area_count_used_by_current_50_area_count_controls" & global_extremes_df$extreme == "max"], "\n", sep = "")
  cat("------------------------------------------------------------\n")
  print(summary_df[, c(
    "district_order_no",
    "export_district_name",
    "latest_yyyy_mm",
    "latest_member_area_count",
    "min_member_area_count_by_yyyy_mm",
    "max_member_area_count_by_yyyy_mm",
    "member_area_count_unique_in_target_months",
    "area_count_used_by_current_50_area_count_controls",
    "latest_count_differs_from_current_50_design_count"
  ), drop = FALSE], row.names = FALSE)
  cat("============================================================\n")
}

message("area_count_summary_by_district: ", summary_path)
message("area_count_by_district_yyyy_mm: ", period_path)
message("area_count_global_extremes: ", extreme_path)
if (nrow(design_df) > 0) message("area_count_design_band_by_district: ", design_path)
if (isTRUE(AREA_COUNT_WRITE_AREA_LIST) && nrow(area_df) > 0) message("area_count_member_area_list: ", area_path)
