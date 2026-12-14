# -*- coding: UTF-8 -*-
# 50_人口図表の保存形式・出力パス・実行ログ処理.R
# 50代工程: 共通ユーティリティ・出力・ログ
# PNGは PLOT_PNG_BACKGROUNDS の指定に従い、白背景版と透明背景版を個別出力できる。

pop50_ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}

pop50_mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

pop50_norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

pop50_safe_filename <- function(x) {
  x <- as.character(x)
  x <- gsub("[\\/:*?\"<>|]", "_", x)
  x <- gsub("[[:space:]\u00A0\u3000]+", "_", x, perl = TRUE)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}


pop50_group_profile_category <- function(group_profile, cfg = NULL) {
  gp <- as.character(group_profile %||% "")
  if (identical(gp, "district_with_member_areas")) return("地区")
  if (identical(gp, "ward_with_district_totals")) return("区")
  if (identical(gp, "city_with_ward_totals")) return(cfg$order$city_name %||% "浜松市")
  gp
}

pop50_clean_group_base_name <- function(group_name) {
  # 50工程の内部 group_name は、ward/city 系で "浜名区__地区全体" のような
  # 説明サフィックスを持つ場合がある。フォルダ名では対象本体だけを使う。
  x <- as.character(group_name %||% "")
  x <- sub("__.*$", "", x)
  x
}

pop50_format_ordered_name <- function(order_vec, name, start_index = 1L, width = 2L) {
  idx <- match(name, order_vec)
  if (is.na(idx)) return(pop50_safe_filename(name))
  paste0(sprintf(paste0("%0", as.integer(width), "d"), as.integer(start_index) + idx - 1L), "_", pop50_safe_filename(name))
}

pop50_format_group_export_name <- function(group_profile, group_name, cfg) {
  # 50工程では「形式 -> 図表 -> 地区/区/浜松市 -> 対象」の構造を維持する。
  # ここでは対象名だけを41工程系の番号付き名称にする。
  #
  # district_with_member_areas: 01_三ヶ日地区, 02_引佐地区, ...
  # ward_with_district_totals : 01_中央区, 02_浜名区, 03_天竜区
  # city_with_ward_totals     : 01_浜松市
  gp <- as.character(group_profile %||% "")
  nm <- pop50_clean_group_base_name(group_name)
  dcfg <- cfg$export$target_file_naming %||% list(enabled = TRUE, start_index = 1L, width = 2L)
  if (!isTRUE(dcfg$enabled %||% TRUE)) return(pop50_safe_filename(nm))
  start_index <- as.integer(dcfg$start_index %||% 1L)
  width <- as.integer(dcfg$width %||% 2L)

  if (identical(gp, "district_with_member_areas")) {
    order_vec <- cfg$order$district_output_areas %||% character(0)
    return(pop50_format_ordered_name(order_vec, nm, start_index = start_index, width = width))
  }

  if (identical(gp, "ward_with_district_totals")) {
    # 区は公式時系列を優先する。旧7区・新3区のどちらも番号付け対象にできるよう、
    # official_ward_units があればそれを使い、無ければ従来の post_reorg_ward_units に戻す。
    order_vec <- cfg$order$official_ward_units %||% cfg$order$post_reorg_ward_units %||% c("中央区", "浜名区", "天竜区")
    return(pop50_format_ordered_name(order_vec, nm, start_index = start_index, width = width))
  }

  if (identical(gp, "city_with_ward_totals")) {
    city <- cfg$order$city_name %||% "浜松市"
    return(pop50_format_ordered_name(city, city, start_index = start_index, width = width))
  }

  pop50_safe_filename(nm)
}

pop50_append_text <- function(path, line) {
  pop50_mkdir_p(dirname(path))
  cat(paste0(line, "\n"), file = path, append = TRUE, sep = "", fileEncoding = "UTF-8")
}

pop50_append_csv_row <- function(path, header, row) {
  pop50_mkdir_p(dirname(path))
  new_file <- !file.exists(path)
  con <- file(path, open = if (new_file) "w" else "a", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  if (new_file) writeLines(paste(header, collapse = ","), con, useBytes = TRUE)
  esc <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x <- gsub('"', '""', x, fixed = TRUE)
    paste0('"', x, '"')
  }
  writeLines(paste(esc(row), collapse = ","), con, useBytes = TRUE)
}


pop50_plot_type_label <- function(plot_type) {
  labels <- c(
    population_pyramid_percent = "人口ピラミッド",
    population_pyramid_count = "人口ピラミッド",
    pop_00_04 = "0〜4歳人口推移",
    pop_00_14 = "0〜14歳人口推移",
    pop_15_64 = "15〜64歳人口推移",
    pop_65_plus = "65歳以上人口推移",
    pop_age3_count = "年齢3区分総人口推移",
    pop_age3_share = "年齢3区分構成比推移",
    pop_age20_count = "年齢20区分総人口推移",
    pop_age20_share = "年齢20区分構成比推移",
    ratio_ageing = "高齢化率推移",
    ratio_late = "後期高齢化率推移",
    ratio_dep = "従属人口比率推移",
    ratio_dep_youth = "年少人口従属比率推移",
    ratio_dep_old = "老年人口従属比率推移",
    ratio_all = "主要人口比率まとめ",
    latest_arate_bar = "最新年各町字高齢化率比較",
    latest_total_bar = "最新年各町字人口比較",
    latest_total_pie = "最新年各町字人口構成比",
    latest_age3_pie = "最新年年齢3区分人口構成比"
  )
  unname(labels[[plot_type]] %||% plot_type)
}

pop50_pyramid_value_mode_label <- function(value_mode, cfg) {
  mode_labels <- cfg$export$pyramid_output$mode_labels %||% c(percent = "割合", count = "実数")
  lab <- unname(mode_labels[as.character(value_mode)])
  if (is.null(lab) || length(lab) == 0 || is.na(lab) || !nzchar(lab)) return(as.character(value_mode))
  as.character(lab)
}

pop50_pyramid_period_label_auto <- function(yyyy_mm_values) {
  vals <- sort(unique(as.character(yyyy_mm_values)))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0) return("")
  if (length(vals) == 1) return(vals[1])
  months <- sort(unique(substr(vals, 6, 7)))
  month_label <- if (identical(months, "04")) {
    "毎年4月"
  } else if (identical(months, "10")) {
    "毎年10月"
  } else if (all(months %in% c("04", "10")) && length(months) == 2) {
    "毎年4月10月"
  } else {
    paste0("対象月", paste(months, collapse = "-"))
  }
  paste0(vals[1], "~", vals[length(vals)], "__", month_label)
}

pop50_pyramid_type_folder <- function(type_label, yyyy_mm, cfg) {
  pcfg <- cfg$export$pyramid_output %||% list()
  period_label <- pcfg$period_label %||% NULL
  if (is.null(period_label) || length(period_label) == 0 || is.na(period_label) || !nzchar(as.character(period_label))) {
    if (isTRUE(pcfg$multi_year %||% FALSE)) {
      auto_label <- pop50_pyramid_period_label_auto(pcfg$yyyy_mm_values %||% character(0))
      period_label <- if (nzchar(auto_label)) auto_label else as.character(yyyy_mm)
    } else {
      period_label <- as.character(yyyy_mm)
    }
  }
  pop50_safe_filename(paste0(type_label, "__", period_label))
}

pop50_pyramid_file_stem <- function(name, type_label, mode_label, yyyy_mm) {
  pop50_safe_filename(paste0(name, "__", type_label, "__", mode_label, "__", yyyy_mm))
}

pop50_make_run_id <- function(prefix = "pop50") {
  paste0(prefix, "_", base::format(Sys.time(), "%Y%m%d_%H%M%S"))
}

pop50_init_run_root <- function(project_root, run_id, output_root = file.path(project_root, "data", "exports", "50_population_plots")) {
  run_root <- file.path(output_root, run_id)
  pop50_mkdir_p(file.path(run_root, "audit"))
  run_root
}

pop50_init_logger <- function(run_root) {
  list(
    run_root = run_root,
    audit_dir = file.path(run_root, "audit"),
    export_csv = file.path(run_root, "audit", "plot_export_manifest.csv"),
    skipped_csv = file.path(run_root, "audit", "plot_skipped.csv"),
    warnings_txt = file.path(run_root, "audit", "warnings.txt"),
    input_csv = file.path(run_root, "audit", "plot_input_files.csv")
  )
}

pop50_log <- function(log, level, msg) {
  pop50_append_text(log$warnings_txt, paste0("[", level, "] ", base::format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " ", msg))
}

pop50_record_skip <- function(log, group_profile, group_name, plot_type, format, reason) {
  pop50_append_csv_row(
    log$skipped_csv,
    header = c("timestamp", "group_profile", "group_name", "plot_type", "format", "reason"),
    row = c(base::format(Sys.time(), "%Y-%m-%d %H:%M:%S"), group_profile, group_name, plot_type, format, reason)
  )
}

pop50_record_export <- function(log, format, group_profile, group_name, plot_type, value_mode, yyyy_mm, page_or_file_no, area_name, path, w_in, h_in) {
  pop50_append_csv_row(
    log$export_csv,
    header = c("timestamp", "format", "group_profile", "group_name", "plot_type", "value_mode", "yyyy_mm", "page_or_file_no", "area_name", "path", "w_in", "h_in"),
    row = c(base::format(Sys.time(), "%Y-%m-%d %H:%M:%S"), format, group_profile, group_name, plot_type, value_mode, yyyy_mm, page_or_file_no, area_name, pop50_norm_path(path), w_in, h_in)
  )
}

pop50_write_json_pretty <- function(x, path) {
  pop50_mkdir_p(dirname(path))
  jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
}

pop50_parent_chain <- function(path, max_depth = 12L) {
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

pop50_find_project_root <- function(start = getwd()) {
  script_name <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"
  candidates <- unique(c(pop50_parent_chain(start), pop50_parent_chain(getwd())))
  hit <- candidates[file.exists(file.path(candidates, script_name)) |
                    file.exists(file.path(candidates, "00_download_町字別・年齢別人口表_浜松市.py"))]
  if (length(hit) > 0) return(hit[1])

  hit2 <- candidates[dir.exists(file.path(candidates, "data", "exports", "41_area_csv_rds"))]
  if (length(hit2) > 0) return(hit2[1])

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "00_浜松市の町字別・年齢別人口Excelを取得して保存.py または data/exports/41_area_csv_rds を持つ階層から実行してください。\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}



pop50_span_indices <- function(layout_df, rows) {
  rows <- rows[!is.na(rows)]
  if (length(rows) == 0) return(integer(0))
  unique(unlist(lapply(rows, function(i) seq(layout_df$l[i], layout_df$r[i]))))
}

pop50_span_indices_h <- function(layout_df, rows) {
  rows <- rows[!is.na(rows)]
  if (length(rows) == 0) return(integer(0))
  unique(unlist(lapply(rows, function(i) seq(layout_df$t[i], layout_df$b[i]))))
}

pop50_set_total_unit <- function(units_vec, idx, total_in) {
  if (is.null(total_in) || length(total_in) == 0 || is.na(total_in)) return(units_vec)
  idx <- unique(idx[!is.na(idx)])
  if (length(idx) == 0) return(units_vec)
  units_vec[idx] <- grid::unit(rep(as.numeric(total_in) / length(idx), length(idx)), "in")
  units_vec
}

pop50_fix_gg_grob_layout <- function(g, cfg) {
  fp <- cfg$gg$fixed_panel %||% list(enabled = FALSE)
  if (!isTRUE(fp$enabled)) return(g)
  if (is.null(g$layout) || is.null(g$widths) || is.null(g$heights)) return(g)

  panel_rows <- which(grepl("^panel", g$layout$name))
  if (length(panel_rows) > 0) {
    panel_cols <- pop50_span_indices(g$layout, panel_rows)
    panel_heights <- pop50_span_indices_h(g$layout, panel_rows)
    g$widths <- pop50_set_total_unit(g$widths, panel_cols, fp$panel_width_in)
    g$heights <- pop50_set_total_unit(g$heights, panel_heights, fp$panel_height_in)
  }

  axis_l_rows <- which(grepl("^(axis-l|ylab-l)", g$layout$name))
  axis_r_rows <- which(grepl("^(axis-r|ylab-r)", g$layout$name))
  axis_b_rows <- which(grepl("^(axis-b|xlab-b)", g$layout$name))
  axis_t_rows <- which(grepl("^(axis-t|xlab-t)", g$layout$name))
  title_rows  <- which(g$layout$name %in% c("title", "subtitle"))

  g$widths  <- pop50_set_total_unit(g$widths,  pop50_span_indices(g$layout, axis_l_rows), fp$axis_l_width_in)
  g$widths  <- pop50_set_total_unit(g$widths,  pop50_span_indices(g$layout, axis_r_rows), fp$axis_r_width_in)
  g$heights <- pop50_set_total_unit(g$heights, pop50_span_indices_h(g$layout, axis_b_rows), fp$axis_b_height_in)
  g$heights <- pop50_set_total_unit(g$heights, pop50_span_indices_h(g$layout, axis_t_rows), fp$axis_t_height_in)
  g$heights <- pop50_set_total_unit(g$heights, pop50_span_indices_h(g$layout, title_rows), fp$title_height_in)
  g
}

pop50_prepare_gg_grob <- function(p, cfg) {
  if (inherits(p, "ggplot")) {
    p <- p + ggplot2::theme(legend.position = "none")
    g <- ggplot2::ggplotGrob(p)
  } else {
    g <- p
  }
  pop50_fix_gg_grob_layout(g, cfg)
}

pop50_draw_gg_page <- function(p, cfg) {
  grid::grid.newpage()
  grid::grid.draw(pop50_prepare_gg_grob(p, cfg))
  invisible(TRUE)
}

pop50_latest_run_dir <- function(root, required_rel_files = character(0)) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  if (length(required_rel_files) > 0) {
    ok <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
    candidates <- candidates[ok]
  }
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

pop50_normalize_png_backgrounds <- function(x) {
  x <- unique(tolower(trimws(as.character(x))))
  x <- x[!is.na(x) & nzchar(x)]
  x[x %in% c("w", "opaque")] <- "white"
  x[x %in% c("trans", "clear", "alpha")] <- "transparent"
  bad <- setdiff(x, c("white", "transparent"))
  if (length(bad) > 0) {
    stop(
      "PLOT_PNG_BACKGROUNDS は white / transparent のみ指定できます: ",
      paste(bad, collapse = ", "),
      call. = FALSE
    )
  }
  if (length(x) == 0) x <- "white"
  x
}

pop50_png_backgrounds <- function() {
  pop50_normalize_png_backgrounds(
    get0("PLOT_PNG_BACKGROUNDS", envir = .GlobalEnv, ifnotfound = "white")
  )
}

pop50_png_suffix <- function(bg) {
  if (identical(bg, "white")) {
    return(as.character(get0("PLOT_PNG_WHITE_SUFFIX", envir = .GlobalEnv, ifnotfound = "_white")))
  }
  if (identical(bg, "transparent")) {
    return(as.character(get0("PLOT_PNG_TRANSPARENT_SUFFIX", envir = .GlobalEnv, ifnotfound = "_transparent")))
  }
  paste0("_", pop50_safe_filename(bg))
}

pop50_png_device_bg <- function(bg) {
  if (identical(bg, "transparent")) "transparent" else "white"
}

pop50_apply_png_background <- function(p, bg) {
  if (!inherits(p, "ggplot")) return(p)
  fill <- pop50_png_device_bg(bg)
  p + ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = fill, colour = NA),
    legend.background = ggplot2::element_rect(fill = fill, colour = NA),
    legend.box.background = ggplot2::element_rect(fill = fill, colour = NA)
  )
}

pop50_save_gg_one <- function(p, path, fmt, w, h, cfg, log, ctx = "") {
  pop50_mkdir_p(dirname(path))
  bg <- cfg$export$bg %||% "white"
  if (fmt == "svg") {
    pop50_ensure_package("svglite")
    svglite::svglite(path, width = w, height = h, bg = bg)
    on.exit(grDevices::dev.off(), add = TRUE)
    pop50_draw_gg_page(p, cfg)
  } else if (fmt == "png") {
    grDevices::png(path, width = w, height = h, units = "in", res = cfg$export$png_dpi %||% 300, bg = bg)
    on.exit(grDevices::dev.off(), add = TRUE)
    pop50_draw_gg_page(p, cfg)
  } else if (fmt == "pdf") {
    grDevices::pdf(path, width = w, height = h, family = cfg$export$pdf_family %||% "Japan1GothicBBB", onefile = TRUE, bg = bg)
    on.exit(grDevices::dev.off(), add = TRUE)
    pop50_draw_gg_page(p, cfg)
  } else {
    stop("未対応format: ", fmt, call. = FALSE)
  }
  invisible(TRUE)
}

pop50_apply_embed_fonts <- function(path, fmt, cfg, log, ctx = "") {
  if (!isTRUE(cfg$export$try_embed_fonts)) return(invisible(FALSE))
  if (!fmt %in% c("pdf", "eps")) return(invisible(FALSE))
  ok <- TRUE
  tryCatch({
    grDevices::embedFonts(path, outfile = path)
  }, error = function(e) {
    ok <<- FALSE
    pop50_log(log, "WARN", paste0("embedFonts failed: ", ctx, " path=", path, " msg=", conditionMessage(e)))
  }, warning = function(w) {
    pop50_log(log, "WARN", paste0("embedFonts warning: ", ctx, " path=", path, " msg=", conditionMessage(w)))
  })
  invisible(ok)
}

pop50_export_gg_plotset <- function(plot_rows, run_root, group_profile, group_name, plot_type, cfg, log) {
  if (length(plot_rows) == 0) {
    pop50_record_skip(log, group_profile, group_name, plot_type, "all", "plot_rows が空です")
    return(invisible(FALSE))
  }
  export_group_name <- pop50_format_group_export_name(group_profile, group_name, cfg)
  safe_group <- pop50_safe_filename(export_group_name)
  safe_category <- pop50_safe_filename(pop50_group_profile_category(group_profile, cfg))
  type_label <- pop50_plot_type_label(plot_type)
  safe_type <- pop50_safe_filename(type_label)
  w <- cfg$export$gg_width_in
  h <- cfg$export$gg_height_in
  for (fmt in cfg$export$formats) {
    if (fmt == "pdf") {
      pdf_path <- file.path(run_root, fmt, safe_type, safe_category, paste0(safe_group, "__", safe_type, ".pdf"))
      pop50_mkdir_p(dirname(pdf_path))
      ok <- TRUE
      tryCatch({
        grDevices::pdf(pdf_path, width = w, height = h, family = cfg$export$pdf_family %||% "Japan1GothicBBB", onefile = TRUE, bg = cfg$export$bg %||% "white")
        for (i in seq_along(plot_rows)) pop50_draw_gg_page(plot_rows[[i]]$plot, cfg)
        grDevices::dev.off()
      }, error = function(e) {
        ok <<- FALSE
        try(grDevices::dev.off(), silent = TRUE)
        pop50_log(log, "WARN", paste0("PDF save failed: group=", group_name, " type=", plot_type, " msg=", conditionMessage(e)))
      })
      if (ok) {
        pop50_apply_embed_fonts(pdf_path, fmt, cfg, log, paste(group_profile, group_name, plot_type, sep = "/"))
        for (i in seq_along(plot_rows)) pop50_record_export(log, fmt, group_profile, group_name, plot_type, "", "", i, plot_rows[[i]]$area_name, pdf_path, w, h)
      }
    } else {
      out_dir <- file.path(run_root, fmt, safe_type, safe_category, safe_group)
      pop50_mkdir_p(out_dir)
      for (i in seq_along(plot_rows)) {
        area_safe <- pop50_safe_filename(plot_rows[[i]]$area_name)
        png_backgrounds <- if (identical(fmt, "png")) pop50_png_backgrounds() else NA_character_
        for (png_bg in png_backgrounds) {
          suffix <- if (identical(fmt, "png")) pop50_png_suffix(png_bg) else ""
          out_path <- file.path(out_dir, paste0(sprintf("%02d", i - 1L), "_", area_safe, suffix, ".", fmt))
          ok <- TRUE
          tryCatch({
            cfg_out <- cfg
            plot_out <- plot_rows[[i]]$plot
            if (identical(fmt, "png")) {
              cfg_out$export$bg <- pop50_png_device_bg(png_bg)
              plot_out <- pop50_apply_png_background(plot_out, png_bg)
            }
            pop50_save_gg_one(plot_out, out_path, fmt, w, h, cfg_out, log)
          }, error = function(e) {
            ok <<- FALSE
            pop50_log(log, "WARN", paste0("save gg failed: fmt=", fmt, " path=", out_path, " msg=", conditionMessage(e)))
          })
          if (ok) pop50_record_export(log, fmt, group_profile, group_name, plot_type, "", "", i - 1L, plot_rows[[i]]$area_name, out_path, w, h)
        }
      }
    }
  }
  invisible(TRUE)
}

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
        grDevices::pdf(pdf_path, width = w, height = h, family = cfg$export$pdf_family %||% "Japan1GothicBBB", onefile = TRUE)
        op <- graphics::par(no.readonly = TRUE)
        on.exit(graphics::par(op), add = TRUE)
        for (i in seq_along(draw_rows)) draw_fun(draw_rows[[i]], cfg)
        grDevices::dev.off()
      }, error = function(e) {
        ok <<- FALSE
        try(grDevices::dev.off(), silent = TRUE)
        pop50_log(log, "WARN", paste0("base PDF save failed: group=", group_name, " type=", plot_type, " msg=", conditionMessage(e)))
      })
      if (ok) {
        pop50_apply_embed_fonts(pdf_path, fmt, cfg, log, paste(group_profile, group_name, plot_type, value_mode, yyyy_mm, sep = "/"))
        for (i in seq_along(draw_rows)) pop50_record_export(log, fmt, group_profile, group_name, plot_type, value_mode, yyyy_mm, i, draw_rows[[i]]$title, pdf_path, w, h)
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
        png_backgrounds <- if (identical(fmt, "png")) pop50_png_backgrounds() else NA_character_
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
