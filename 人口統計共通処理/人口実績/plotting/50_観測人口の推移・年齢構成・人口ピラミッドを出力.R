# -*- coding: UTF-8 -*-
# 50_観測人口の推移・年齢構成・人口ピラミッドを出力.R
# v1.7.1-png-white-transparent
#
# 目的:
#   41工程が出力した地区別RDSから、人口図表を PDF/SVG/PNG で出力する。
#
# 重要方針:
#   - 入力正本は 41工程RDS。Excel再読込は行わない。
#   - 人口ピラミッドは既存完成形を踏襲し、pyramid::pyramids() で描画する。ggplot2再実装はしない。
#   - 人口ピラミッド割合版の横軸は仕様として 0〜5% 固定。超過警告は出さない。
#   - PDFは同一図種だけを複数ページで束ねる。1ページ1図。
#   - SVG/PNGはPDF各ページ相当を1ファイルずつ出す。

# =========================
# 50工程 出力設定
# =========================

if (!exists("INPUT_41_RUN_DIR")) INPUT_41_RUN_DIR <- NULL
INPUT_41_RUN_DIR <- .population$input("41", INPUT_41_RUN_DIR)

# 対象group profile。
# district_with_member_areas: 地区全体 + 全町字
# ward_with_district_totals : 指定区に属する各地区の「地区全体」
# city_with_ward_totals    : 浜松市（全体） + 中央区 + 浜名区 + 天竜区
if (!exists("PLOT_GROUP_PROFILES")) {
  PLOT_GROUP_PROFILES <- if (.population$municipality == "hamamatsu") "district_with_member_areas" else
    c("city_with_ward_totals", "district_with_member_areas")
}

# character(0) の場合、41工程manifestに存在する全地区を対象にする。
# 単発テストでは c("三ヶ日地区") などにする。
if (!exists("PLOT_TARGET_DISTRICTS")) PLOT_TARGET_DISTRICTS <- character(0)

# ward_with_district_totals の対象区。
if (!exists("PLOT_TARGET_WARDS")) PLOT_TARGET_WARDS <- character(0)

# 推移図の対象月。41工程RDSに含まれていない月は出ない。
if (!exists("PLOT_TREND_MONTHS")) PLOT_TREND_MONTHS <- c("04")

# ggplot2系図表。
if (!exists("PLOT_GG_TYPES")) PLOT_GG_TYPES <- c(
  "pop_00_04",
  "pop_00_14",
  "pop_15_64",
  "pop_65_plus",
  "pop_age3_count",
  "pop_age3_share",
  "pop_age20_count",
  "pop_age20_share",
  "ratio_ageing",
  "ratio_late",
  "ratio_dep",
  "ratio_dep_youth",
  "ratio_dep_old",
  "ratio_all",
  "latest_arate_bar",
  "latest_total_bar",
  "latest_total_pie",
  "latest_age3_pie"
)

# 人口ピラミッド出力。
if (!exists("PLOT_PYRAMID_ENABLED")) PLOT_PYRAMID_ENABLED <- TRUE
if (!exists("PYRAMID_VALUE_MODES")) PYRAMID_VALUE_MODES <- c("percent")
# latest / all / explicit
if (!exists("PYRAMID_YYYY_MM_MODE")) PYRAMID_YYYY_MM_MODE <- "latest"
if (!exists("PYRAMID_EXPLICIT_YYYY_MM")) PYRAMID_EXPLICIT_YYYY_MM <- character(0)
if (!exists("PYRAMID_MONTHS")) PYRAMID_MONTHS <- c("04")

# PDF/SVG/PNG。PDFは複数ページ、SVG/PNGは1図1ファイル。
if (!exists("PLOT_OUTPUT_FORMATS")) PLOT_OUTPUT_FORMATS <- c("pdf", "svg", "png")

# PNG背景の出力種別。
# c("white", "transparent") にすると、同じ図を *_white.png / *_transparent.png の2枚で出力する。
# 従来どおり1枚だけにしたい場合は c("white") または c("transparent") にする。
if (!exists("PLOT_PNG_BACKGROUNDS")) PLOT_PNG_BACKGROUNDS <- c("white", "transparent")
if (!exists("PLOT_PNG_WHITE_SUFFIX")) PLOT_PNG_WHITE_SUFFIX <- "_white"
if (!exists("PLOT_PNG_TRANSPARENT_SUFFIX")) PLOT_PNG_TRANSPARENT_SUFFIX <- "_transparent"

# SVG高速化設定。
# character(0) の場合は、SVGも他形式と同様に全図種を出力する。
# 例: c("pop_age3_count", "ratio_ageing", "latest_arate_bar")
if (!exists("PLOT_SVG_TYPES")) PLOT_SVG_TYPES <- character(0)

# TRUE の場合、人口ピラミッドも SVG 出力する。
# SVGが重い場合は FALSE にする。PDF/PNG は通常どおり出力される。
if (!exists("PLOT_SVG_PYRAMID_ENABLED")) PLOT_SVG_PYRAMID_ENABLED <- TRUE

# =========================
# bootstrap
# =========================


pop50_code_root_required_libs <- c(
  "50_人口図表の保存形式・出力パス・実行ログ処理.R",
  "50_人口図表の配色・文字・レイアウト設定.R",
  "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R",
  "50_人口推移・年齢構成・人口指標のグラフ作成.R",
  "50_男女別・年齢別の人数と割合の人口ピラミッド作成.R"
)




SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
CODE_ROOT <- .population$figure_code
source(file.path(CODE_ROOT, "lib", "50_人口図表の保存形式・出力パス・実行ログ処理.R"), encoding = "UTF-8", local = environment())

pop50_ensure_package("jsonlite")
pop50_ensure_package("dplyr")
pop50_ensure_package("tidyr")
pop50_ensure_package("ggplot2")
pop50_ensure_package("scales")
pop50_ensure_package("svglite")
pop50_ensure_package("pyramid")

source(file.path(CODE_ROOT, "lib", "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_男女別・年齢別の人数と割合の人口ピラミッド作成.R"), encoding = "UTF-8", local = environment())

PLOT_PNG_BACKGROUNDS <- pop50_normalize_png_backgrounds(PLOT_PNG_BACKGROUNDS)

# ------------------------------------------------------------
# 人口ピラミッドPDFのRmd準拠 + 日本語フォント対策
# ------------------------------------------------------------
# 50_人口図表の保存形式・出力パス・実行ログ処理.R の base graphics 出力関数をここで上書きする。
# 理由:
#   - Rmd版は pdf(width=5, height=5.2) の1ページ1ピラミッドで連続出力している。
#   - base graphics の日本語タイトルは pdf() 既定では「・・・・」化しやすい。
#   - cairo_pdf + Meiryo 等を優先し、文字情報をPDF内に残す。
#   - 町字順HTML監査はこの50工程には混ぜない。別スクリプト 51_地区・町字の掲載順・重複・欠けをHTMLとCSVで点検.R で行う。
pop50_export_base_plotset <- function(draw_rows, run_root, group_profile, group_name, plot_type, value_mode, yyyy_mm, cfg, log, draw_fun) {
  if (length(draw_rows) == 0) {
    pop50_record_skip(log, group_profile, group_name, plot_type, "all", "draw_rows が空です")
    return(invisible(FALSE))
  }

  export_group_name <- pop50_format_group_export_name(group_profile, group_name, cfg)
  safe_group <- pop50_safe_filename(export_group_name)
  safe_category <- pop50_safe_filename(pop50_group_profile_category(group_profile, cfg))
  type_label <- pop50_plot_type_label(plot_type)
  safe_type_folder <- pop50_pyramid_type_folder(type_label, yyyy_mm, cfg)
  safe_type <- pop50_safe_filename(type_label)
  safe_ym <- pop50_safe_filename(yyyy_mm)
  mode_label <- pop50_pyramid_value_mode_label(value_mode, cfg)
  safe_mode <- pop50_safe_filename(mode_label)
  pcfg <- cfg$export$pyramid_output %||% list()
  multi_year <- isTRUE(pcfg$multi_year %||% FALSE)
  w <- cfg$export$pyramid_width_in
  h <- cfg$export$pyramid_height_in

  for (fmt in cfg$export$formats) {
    if (fmt == "pdf") {
      pdf_dir <- file.path(run_root, fmt, safe_type_folder, safe_mode, safe_category)
      if (multi_year) pdf_dir <- file.path(pdf_dir, safe_ym)
      if (isTRUE(pcfg$pdf_target_folder %||% FALSE)) pdf_dir <- file.path(pdf_dir, safe_group)
      pdf_path <- file.path(pdf_dir, paste0(pop50_pyramid_file_stem(safe_group, safe_type, safe_mode, safe_ym), ".pdf"))
      pop50_mkdir_p(dirname(pdf_path))
      ok <- TRUE
      tryCatch({
        # Rmd版のサイズ・1ページ1ピラミッドは維持しつつ、日本語フォントはPDFデバイス側で明示する。
        # cairo_pdfを優先し、タイトルを画像化せずPDF内の文字情報として残す。
        if (exists("pop50_open_pyramid_pdf_device", mode = "function")) {
          pop50_open_pyramid_pdf_device(pdf_path, w, h, cfg, log, paste(group_profile, group_name, plot_type, value_mode, yyyy_mm, sep = "/"))
        } else {
          grDevices::pdf(pdf_path, width = w, height = h, family = cfg$export$pdf_family %||% "Japan1GothicBBB", onefile = TRUE, paper = "special")
        }
        op <- graphics::par(no.readonly = TRUE)
        on.exit(graphics::par(op), add = TRUE)
        if (exists("pop50_setup_pyramid_page", mode = "function")) {
          pop50_setup_pyramid_page(list(draw_rows[[1]]), cfg, single = TRUE)
        }
        for (i in seq_along(draw_rows)) draw_fun(draw_rows[[i]], cfg)
        grDevices::dev.off()
      }, error = function(e) {
        ok <<- FALSE
        try(grDevices::dev.off(), silent = TRUE)
        pop50_log(log, "WARN", paste0("base PDF save failed: group=", group_name, " type=", plot_type, " msg=", conditionMessage(e)))
      })
      if (ok) {
        # cairo_pdfは文字情報を保持しやすい。embedFontsは失敗しても継続する既存方針を維持する。
        pop50_apply_embed_fonts(pdf_path, fmt, cfg, log, paste(group_profile, group_name, plot_type, value_mode, yyyy_mm, sep = "/"))
        for (i in seq_along(draw_rows)) pop50_record_export(log, fmt, group_profile, group_name, plot_type, value_mode, yyyy_mm, i - 1L, draw_rows[[i]]$title, pdf_path, w, h)
      }
    } else {
      out_dir <- file.path(run_root, fmt, safe_type_folder, safe_mode, safe_category)
      if (isTRUE(pcfg$image_target_folder %||% TRUE)) out_dir <- file.path(out_dir, safe_group)
      if (multi_year) out_dir <- file.path(out_dir, safe_ym)
      pop50_mkdir_p(out_dir)

      index_start <- as.integer(pcfg$image_file_index_start %||% 0L)
      index_width <- as.integer(pcfg$image_file_index_width %||% 2L)
      if (!is.finite(index_start)) index_start <- 0L
      if (!is.finite(index_width) || index_width < 1L) index_width <- 2L
      index_fmt <- paste0("%0", index_width, "d")

      for (i in seq_along(draw_rows)) {
        area_safe <- pop50_safe_filename(draw_rows[[i]]$title)
        file_no <- index_start + i - 1L
        stem <- pop50_pyramid_file_stem(area_safe, safe_type, safe_mode, safe_ym)
        png_backgrounds <- if (identical(fmt, "png")) PLOT_PNG_BACKGROUNDS else NA_character_
        for (png_bg in png_backgrounds) {
          suffix <- if (identical(fmt, "png")) pop50_png_suffix(png_bg) else ""
          out_path <- file.path(out_dir, paste0(sprintf(index_fmt, file_no), "_", stem, suffix, ".", fmt))
          ok <- TRUE
          tryCatch({
            if (fmt == "svg") {
              grDevices::svg(out_path, width = w, height = h, onefile = FALSE)
            } else if (fmt == "png") {
              grDevices::png(
                out_path,
                width = w,
                height = h,
                units = "in",
                res = cfg$export$png_dpi %||% 300,
                bg = pop50_png_device_bg(png_bg)
              )
            } else {
              stop("未対応format: ", fmt)
            }
            op <- graphics::par(no.readonly = TRUE)
            on.exit(graphics::par(op), add = TRUE)
            if (exists("pop50_setup_pyramid_page", mode = "function")) {
              pop50_setup_pyramid_page(list(draw_rows[[i]]), cfg, single = TRUE)
            }
            if (identical(fmt, "png")) graphics::par(bg = pop50_png_device_bg(png_bg))
            draw_fun(draw_rows[[i]], cfg)
            grDevices::dev.off()
          }, error = function(e) {
            ok <<- FALSE
            try(grDevices::dev.off(), silent = TRUE)
            pop50_log(log, "WARN", paste0("base save failed: fmt=", fmt, " path=", out_path, " msg=", conditionMessage(e)))
          })
          if (ok) pop50_record_export(log, fmt, group_profile, group_name, plot_type, value_mode, yyyy_mm, file_no, draw_rows[[i]]$title, out_path, w, h)
        }
      }
    }
  }
  invisible(TRUE)
}


cfg <- POP50_CFG_V1
cfg$export$formats <- PLOT_OUTPUT_FORMATS
cfg <- pop50_ensure_cfg_defaults_v1(cfg)
if (.population$municipality != "hamamatsu") {
  geography <- .population$geography
  cfg$order$city_name <- geography$city
  cfg$order$ward_reorg <- geography$ward_reorg
  cfg$order$district_output_areas <- geography$districts
  cfg$order$pre_reorg_ward_units <- geography$pre_wards
  cfg$order$post_reorg_ward_units <- geography$post_wards
  cfg$order$official_ward_units <- unique(c(geography$pre_wards, geography$post_wards))
  cfg$order$official_ward_districts <- geography$ward_districts
  cfg$order$pre_reorg_ward_districts <- NULL
  cfg$order$post_reorg_ward_districts <- NULL
}
pop50_validate_cfg_v1(cfg)

PROJECT_ROOT <- .population$workspace
RUN_ID <- .population$run_id(pop50_make_run_id("pop50"))
RUN_ROOT <- pop50_init_run_root(PROJECT_ROOT, RUN_ID, .population$figure_path("50_population_plots"))
log <- pop50_init_logger(RUN_ROOT)

pop50_log(log, "INFO", paste0("script=50_観測人口の推移・年齢構成・人口ピラミッドを出力.R"))
pop50_log(log, "INFO", paste0("CODE_ROOT=", CODE_ROOT))
pop50_log(log, "INFO", paste0("PROJECT_ROOT=", PROJECT_ROOT))
pop50_log(log, "INFO", paste0("RUN_ROOT=", RUN_ROOT))

# =========================
# 入力読込
# =========================

input41 <- pop50_read_41_manifest(PROJECT_ROOT, INPUT_41_RUN_DIR)
mf <- input41$manifest
pop50_log(log, "INFO", paste0("INPUT_41_RUN_DIR=", input41$run_dir))

available_districts <- unique(mf$export_district_name[mf$file_type == "rds" & mf$export_file_label == "population_indicators" & mf$output_category == "地区"])
available_districts <- available_districts[!is.na(available_districts) & nzchar(available_districts)]

target_districts <- if (length(PLOT_TARGET_DISTRICTS) == 0) available_districts else PLOT_TARGET_DISTRICTS

# =========================
# group作成
# =========================

groups <- list()
add_group <- function(g) {
  if (is.null(g)) return(invisible(FALSE))
  groups[[length(groups) + 1L]] <<- g
  invisible(TRUE)
}

if ("district_with_member_areas" %in% PLOT_GROUP_PROFILES) {
  for (d in target_districts) {
    g <- pop50_build_group_district_with_member_areas(mf, d, log)
    if (is.null(g)) {
      pop50_record_skip(log, "district_with_member_areas", d, "all", "all", "41工程RDSが見つかりません")
    } else {
      add_group(g)
    }
  }
}

if ("ward_with_district_totals" %in% PLOT_GROUP_PROFILES) {
  for (w in PLOT_TARGET_WARDS) {
    g <- pop50_build_group_ward_with_district_totals(mf, w, cfg, log)
    if (is.null(g)) {
      pop50_record_skip(log, "ward_with_district_totals", w, "all", "all", "対象区の地区RDSが見つかりません")
    } else {
      add_group(g)
    }
  }
}

if ("city_with_ward_totals" %in% PLOT_GROUP_PROFILES) {
  g <- pop50_build_group_city_with_ward_totals(mf, cfg, log)
  if (is.null(g)) {
    if (.population$municipality == "hamamatsu") {
      pop50_record_skip(log, "city_with_ward_totals", "浜松市3区__区全体", "all", "all", "浜松市/3区の行政単位RDSが見つかりません")
    } else {
      city <- cfg$order$city_name
      pop50_record_skip(log, "city_with_ward_totals", city, "all", "all", paste0(city, "の行政単位RDSが見つかりません"))
    }
  } else {
    add_group(g)
  }
}

if (length(groups) == 0) stop("出力対象groupがありません。41工程の出力対象・PLOT_GROUP_PROFILES・PLOT_TARGET_DISTRICTSを確認してください。", call. = FALSE)

# =========================
# 出力実行
# =========================

latest_plot_types <- c("latest_arate_bar", "latest_total_bar", "latest_total_pie", "latest_age3_pie")
regular_gg_types <- setdiff(PLOT_GG_TYPES, latest_plot_types)
latest_gg_types <- intersect(PLOT_GG_TYPES, latest_plot_types)

pop50_formats_for_plot_type <- function(plot_type, is_pyramid = FALSE) {
  fmts <- PLOT_OUTPUT_FORMATS
  if ("svg" %in% fmts) {
    if (length(PLOT_SVG_TYPES) > 0 && !plot_type %in% PLOT_SVG_TYPES) {
      fmts <- setdiff(fmts, "svg")
    }
    if (isTRUE(is_pyramid) && !isTRUE(PLOT_SVG_PYRAMID_ENABLED)) {
      fmts <- setdiff(fmts, "svg")
    }
  }
  fmts
}

for (g in groups) {
  pop50_log(log, "INFO", paste0("group=", g$group_profile, " / ", g$group_name))
  pop50_write_input_files(log, g$source_manifest)

  ts <- pop50_prepare_timeseries(g$indicators, g$age5)
  if (length(PLOT_TREND_MONTHS) > 0) ts <- ts[substr(ts$yyyy_mm, 6, 7) %in% PLOT_TREND_MONTHS, , drop = FALSE]
  if (nrow(ts) == 0) {
    pop50_record_skip(log, g$group_profile, g$group_name, "ggplot", "all", "推移図用データが空です")
  } else {
    for (pt in regular_gg_types) {
      tryCatch({
        cfg_plot <- pop50_cfg_for_plot_type(cfg, pt)
        rows <- pop50_make_plot_rows_for_type(ts, pt, cfg_plot)
        cfg_pt <- cfg_plot
        cfg_pt$export$formats <- pop50_formats_for_plot_type(pt, is_pyramid = FALSE)
        if (length(cfg_pt$export$formats) == 0) {
          pop50_record_skip(log, g$group_profile, g$group_name, pt, "all", "出力形式が空のためスキップしました")
        } else {
          pop50_export_gg_plotset(rows, RUN_ROOT, g$group_profile, g$group_name, pt, cfg_pt, log)
        }
      }, error = function(e) {
        pop50_log(log, "WARN", paste0("gg plot failed: group=", g$group_name, " plot_type=", pt, " msg=", conditionMessage(e)))
        pop50_record_skip(log, g$group_profile, g$group_name, pt, "all", conditionMessage(e))
      })
    }

    # latest系は「地区全体+町字」グループで主に使う。
    # ward/cityグループでも技術的には動くが、意味が変わるため必要に応じて設定で制御する。
    for (pt in latest_gg_types) {
      tryCatch({
        cfg_plot <- pop50_cfg_for_plot_type(cfg, pt)
        area_count <- pop50_area_count_for_plot_type(ts, pt)
        cfg_plot <- pop50_cfg_apply_area_count(cfg_plot, pt, area_count)
        rows <- pop50_make_latest_plot_rows(ts, pt, cfg_plot)
        cfg_pt <- cfg_plot
        cfg_pt$export$formats <- pop50_formats_for_plot_type(pt, is_pyramid = FALSE)
        if (length(cfg_pt$export$formats) == 0) {
          pop50_record_skip(log, g$group_profile, g$group_name, pt, "all", "出力形式が空のためスキップしました")
        } else {
          pop50_export_gg_plotset(rows, RUN_ROOT, g$group_profile, g$group_name, pt, cfg_pt, log)
        }
      }, error = function(e) {
        pop50_log(log, "WARN", paste0("latest plot failed: group=", g$group_name, " plot_type=", pt, " msg=", conditionMessage(e)))
        pop50_record_skip(log, g$group_profile, g$group_name, pt, "all", conditionMessage(e))
      })
    }
  }

  if (isTRUE(PLOT_PYRAMID_ENABLED)) {
    yms <- tryCatch(
      pop50_available_yyyy_mm(g$age5, months = PYRAMID_MONTHS, mode = PYRAMID_YYYY_MM_MODE, explicit_yyyy_mm = PYRAMID_EXPLICIT_YYYY_MM),
      error = function(e) {
        pop50_log(log, "WARN", paste0("pyramid yyyy_mm selection failed: group=", g$group_name, " msg=", conditionMessage(e)))
        character(0)
      }
    )
    if (length(yms) == 0) {
      pop50_record_skip(log, g$group_profile, g$group_name, "population_pyramid", "all", "対象年月がありません")
    }
    for (ym in yms) {
      for (vm in PYRAMID_VALUE_MODES) {
        pt <- if (identical(vm, "percent")) "population_pyramid_percent" else "population_pyramid_count"
        tryCatch({
          rows <- pop50_prepare_pyramid_rows(g$age5, ym, value_mode = vm, cfg = cfg)
          cfg_pt <- cfg
          cfg_pt$export$formats <- pop50_formats_for_plot_type(pt, is_pyramid = TRUE)
          if (length(cfg_pt$export$formats) == 0) {
            pop50_record_skip(log, g$group_profile, g$group_name, pt, ym, "出力形式が空のためスキップしました")
          } else {
            pop50_export_base_plotset(rows, RUN_ROOT, g$group_profile, g$group_name, pt, vm, ym, cfg_pt, log, pop50_draw_pyramid_one)
          }
        }, error = function(e) {
          pop50_log(log, "WARN", paste0("pyramid failed: group=", g$group_name, " yyyy_mm=", ym, " mode=", vm, " msg=", conditionMessage(e)))
          pop50_record_skip(log, g$group_profile, g$group_name, pt, "all", conditionMessage(e))
        })
      }
    }
  }
}

# =========================
# manifest
# =========================

process_manifest <- list(
  process = list(
    step_no = "50",
    step_name = "export_population_plots_from_41_rds",
    run_id = RUN_ID,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = pop50_norm_path(PROJECT_ROOT),
    code_root = pop50_norm_path(CODE_ROOT),
    input_41_run_dir = input41$run_dir,
    output_dir = pop50_norm_path(RUN_ROOT),
    status = "plots_created"
  ),
  settings = list(
    plot_group_profiles = PLOT_GROUP_PROFILES,
    plot_target_districts = PLOT_TARGET_DISTRICTS,
    plot_target_wards = PLOT_TARGET_WARDS,
    plot_trend_months = PLOT_TREND_MONTHS,
    plot_gg_types = PLOT_GG_TYPES,
    plot_svg_types = PLOT_SVG_TYPES,
    plot_pyramid_enabled = PLOT_PYRAMID_ENABLED,
    plot_svg_pyramid_enabled = PLOT_SVG_PYRAMID_ENABLED,
    pyramid_value_modes = PYRAMID_VALUE_MODES,
    pyramid_yyyy_mm_mode = PYRAMID_YYYY_MM_MODE,
    pyramid_explicit_yyyy_mm = PYRAMID_EXPLICIT_YYYY_MM,
    pyramid_months = PYRAMID_MONTHS,
    output_formats = PLOT_OUTPUT_FORMATS,
    png_backgrounds = PLOT_PNG_BACKGROUNDS,
    png_white_suffix = PLOT_PNG_WHITE_SUFFIX,
    png_transparent_suffix = PLOT_PNG_TRANSPARENT_SUFFIX
  ),
  design_notes = list(
    pyramid_uses_pyramid_package = TRUE,
    pyramid_percent_axis_fixed_0_to_5 = TRUE,
    pyramid_percent_axis_warning_disabled_by_spec = TRUE,
    pyramid_colors_fixed_as_existing_final_design = TRUE,
    pyramid_pdf_one_plot_per_page_like_rmd = TRUE,
    pyramid_pdf_artboard_inches = paste0(cfg$export$pyramid_width_in, "x", cfg$export$pyramid_height_in),
    pyramid_pdf_cairo_font_preserve_text = TRUE,
    pyramid_pdf_family = cfg$export$pyramid_pdf_family %||% cfg$pyramid$font_family,
    pyramid_pdf_rmd_par_cex_main = cfg$pyramid$draw$cex_main,
    pyramid_pdf_rmd_par_cex_lab = cfg$pyramid$draw$cex_lab,
    pyramid_pdf_rmd_par_cex_axis = cfg$pyramid$draw$cex_axis,
    pyramid_pdf_rmd_lwd = cfg$pyramid$draw$lwd,
    pdf_embed_fonts_try_continue_on_failure = TRUE,
    selective_svg_export_supported = TRUE,
    gg_legends_removed_except_pyramid = TRUE,
    gg_fixed_panel_supported = TRUE,
    gg_plot_type_controls_supported = TRUE,
    gg_area_count_controls_supported = TRUE,
    latest_total_bar_population_share_rank_labels = TRUE,
    latest_arate_bar_rate_rank_labels = TRUE,
    age3_count_total_population_labels = TRUE,
    ratio_value_labels_all_points = TRUE,
    ratio_point_shapes_customizable = TRUE,
    title_base_area_remove_zentai = TRUE,
    latest_labels_fixed_outside_panel = TRUE,
    latest_area_prefix_removed_in_comparison_labels = TRUE,
    latest_total_pie_jichikai_style_clockwise_desc = TRUE,
    latest_total_pie_no_gray_background_no_slice_border = TRUE,
    latest_age3_pie_district_total_only = TRUE,
    latest_age3_pie_labels_population_and_share = TRUE,
    png_white_and_transparent_export = TRUE
  )
)
pop50_write_json_pretty(process_manifest, file.path(RUN_ROOT, "audit", "process_manifest.json"))

message("DONE: ", RUN_ROOT)
message("export_manifest: ", log$export_csv)
message("skipped: ", log$skipped_csv)
message("warnings: ", log$warnings_txt)
