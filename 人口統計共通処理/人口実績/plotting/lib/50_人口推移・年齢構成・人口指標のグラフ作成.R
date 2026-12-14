# -*- coding: UTF-8 -*-
# 50_人口推移・年齢構成・人口指標のグラフ作成.R
# 50代工程: ggplot2系図表
#
# v1.7.0-latest-age3-pie
#   - 各図表のx軸年月ラベルを設定で year / yyyy_mm に切替。
#   - タイトル末尾の基準地区名から「全体」を表示上削除。
#   - 最新年人口比較・高齢化率比較・年齢3区分総人口推移・比率系に固定外出しラベルを追加。
#   - ratio_all は全系列・全年に値ラベルを出す。cfgで非表示化可能。
#   - 最新年人口比較・円グラフは自治会シリーズ式の多色を使い、町字名の町名冠を削除する。

pop50_named_num <- function(x, name, default) {
  if (is.null(x)) return(default)
  v <- tryCatch(x[[name]], error = function(e) NULL)
  if (is.null(v) || length(v) == 0 || is.na(v)) return(default)
  as.numeric(v[1])
}

pop50_ratio_shape <- function(cfg, metric) {
  pop50_named_num(cfg$gg$ratio_shapes, metric, 21)
}

pop50_ratio_color_values <- function(cfg) {
  labels <- cfg$gg$ratio_labels %||% c(
    ratio_ageing = "高齢化率",
    ratio_late = "後期高齢化率",
    ratio_dep = "従属人口比率",
    ratio_dep_youth = "年少人口従属比率",
    ratio_dep_old = "老年人口従属比率"
  )
  vals <- c(
    ratio_ageing = cfg$gg$colors$ratio_ageing,
    ratio_late = cfg$gg$colors$ratio_late,
    ratio_dep = cfg$gg$colors$ratio_dep,
    ratio_dep_youth = cfg$gg$colors$ratio_dep_youth,
    ratio_dep_old = cfg$gg$colors$ratio_dep_old
  )
  vals[names(labels)]
}

pop50_clean_base_area_label <- function(x, cfg) {
  x <- as.character(x %||% "")
  tb <- cfg$gg$title_base_area %||% list()
  remove_words <- tb$remove_words %||% character(0)
  for (w in remove_words) {
    if (!is.na(w) && nzchar(w)) x <- gsub(w, "", x, fixed = TRUE)
  }
  if (isTRUE(tb$trim_spaces %||% TRUE)) {
    x <- gsub("[[:space:]\u3000]+", "", x, perl = TRUE)
  }
  x
}


pop50_clean_area_display_label <- function(x, cfg) {
  # 町字別比較図の表示ラベル専用。
  # 「三ヶ日町宇志」などから、設定された町名冠だけを削除する。
  # データ本体やファイル名は変更せず、x軸・円グラフラベルだけ短縮する。
  x <- as.character(x %||% "")
  ap <- cfg$gg$area_label_prefix %||% list(enabled = FALSE)
  if (!isTRUE(ap$enabled %||% FALSE)) return(x)
  remove_words <- ap$remove_words %||% character(0)
  for (w in remove_words) {
    if (!is.na(w) && nzchar(w)) x <- gsub(w, "", x, fixed = TRUE)
  }
  if (isTRUE(ap$trim_spaces %||% TRUE)) {
    x <- gsub("[[:space:]\u3000]+", "", x, perl = TRUE)
  }
  x
}

pop50_make_plot_id <- function(n, prefix = "area") {
  paste0(prefix, "_", sprintf("%03d", seq_len(as.integer(n))))
}

pop50_latest_scale_x_labels <- function(plot_id, label) {
  stats::setNames(as.character(label), as.character(plot_id))
}

pop50_fixed_y <- function(axis_top, ratio, fallback = 1.05) {
  axis_top <- suppressWarnings(as.numeric(axis_top[1]))
  ratio <- suppressWarnings(as.numeric((ratio %||% fallback)[1]))
  if (!is.finite(axis_top) || axis_top <= 0) axis_top <- 1
  if (!is.finite(ratio)) ratio <- fallback
  axis_top * ratio
}

pop50_period_label_values <- function(yyyy_mm, cfg) {
  yyyy_mm <- as.character(yyyy_mm)
  mode <- cfg$gg$x_period_label$mode %||% "year_if_single_month"
  months <- unique(substr(yyyy_mm[!is.na(yyyy_mm) & nzchar(yyyy_mm)], 6, 7))
  if (identical(mode, "year") || (identical(mode, "year_if_single_month") && length(months) <= 1)) {
    substr(yyyy_mm, 1, 4)
  } else {
    yyyy_mm
  }
}

pop50_add_period_factor <- function(d, cfg) {
  lab <- pop50_period_label_values(d$yyyy_mm, cfg)
  d$period <- factor(lab, levels = unique(lab))
  d
}

pop50_margin_pt <- function(x) {
  if (is.null(x) || length(x) != 4) return(NULL)
  ggplot2::margin(t = x[[1]], r = x[[2]], b = x[[3]], l = x[[4]], unit = "pt")
}

pop50_theme_std <- function(cfg) {
  tc <- cfg$gg$theme_control %||% list()
  m <- pop50_margin_pt(tc$plot_margin_pt)
  title_margin <- pop50_margin_pt(tc$title_margin_pt)
  th <- ggplot2::theme(
    legend.position = "none",
    plot.title = ggplot2::element_text(
      size = tc$title_size %||% 20,
      hjust = tc$title_hjust %||% 0.5,
      vjust = tc$title_vjust %||% 0.5,
      margin = title_margin %||% ggplot2::margin()
    ),
    axis.text.x = ggplot2::element_text(
      size = tc$axis_text_x_size %||% 20,
      angle = tc$axis_text_x_angle %||% 50,
      hjust = tc$axis_text_x_hjust %||% 1,
      vjust = tc$axis_text_x_vjust %||% 1,
      color = "#000000"
    ),
    axis.text.y = ggplot2::element_text(
      size = tc$axis_text_y_size %||% 15,
      hjust = tc$axis_text_y_hjust %||% 1,
      vjust = tc$axis_text_y_vjust %||% 0.5,
      color = "#000000"
    ),
    axis.text.y.left = ggplot2::element_text(
      size = tc$axis_text_y_size %||% 15,
      hjust = tc$axis_text_y_hjust %||% 1,
      vjust = tc$axis_text_y_vjust %||% 0.5,
      margin = ggplot2::margin(
        r = tc$axis_text_y_margin_r_pt %||% 0,
        unit = "pt"
      ),
      color = "#000000"
    ),
    axis.text.y.right = ggplot2::element_text(
      size = tc$axis_text_y_size %||% 15,
      hjust = tc$axis_text_y_hjust %||% 0,
      vjust = tc$axis_text_y_vjust %||% 0.5,
      margin = ggplot2::margin(
        l = tc$axis_text_y_margin_l_pt %||% 0,
        unit = "pt"
      ),
      color = "#000000"
    )
  )
  if (!is.null(m)) th <- th + ggplot2::theme(plot.margin = m)
  cfg$gg$theme_std + th
}


pop50_ratio_grid_theme <- function(cfg) {
  grid_cfg <- cfg$gg$ratio$grid %||% list()

  major_enabled <- isTRUE(grid_cfg$major_enabled %||% TRUE)
  minor_enabled <- isTRUE(grid_cfg$minor_enabled %||% FALSE)

  major_linewidth <- suppressWarnings(as.numeric(grid_cfg$major_linewidth %||% 0.20))
  minor_linewidth <- suppressWarnings(as.numeric(grid_cfg$minor_linewidth %||% 0.13))
  if (!is.finite(major_linewidth) || major_linewidth < 0) major_linewidth <- 0.20
  if (!is.finite(minor_linewidth) || minor_linewidth < 0) minor_linewidth <- 0.13

  major_color <- as.character(grid_cfg$major_color %||% "white")
  minor_color <- as.character(grid_cfg$minor_color %||% "white")
  if (length(major_color) == 0 || is.na(major_color[1]) || !nzchar(major_color[1])) major_color <- "white"
  if (length(minor_color) == 0 || is.na(minor_color[1]) || !nzchar(minor_color[1])) minor_color <- "white"

  major_element <- if (major_enabled) {
    ggplot2::element_line(linewidth = major_linewidth, colour = major_color[1])
  } else {
    ggplot2::element_blank()
  }

  minor_element <- if (minor_enabled) {
    ggplot2::element_line(linewidth = minor_linewidth, colour = minor_color[1])
  } else {
    ggplot2::element_blank()
  }

  ggplot2::theme(
    panel.grid.major = major_element,
    panel.grid.minor = minor_element
  )
}

pop50_add_bar_top_ticks <- function(p, d, x_col, axis_top, cfg) {
  tick_cfg <- cfg$gg$bar_top_ticks %||% list(enabled = FALSE)
  if (!isTRUE(tick_cfg$enabled %||% FALSE)) return(p)
  if (is.null(d) || nrow(d) == 0 || !x_col %in% names(d)) return(p)

  axis_top <- suppressWarnings(as.numeric(axis_top[1]))
  if (!is.finite(axis_top) || axis_top <= 0) return(p)

  # ------------------------------------------------------------
  # panel上下端を推定する
  # ------------------------------------------------------------
  # axis_top は「一番上の目盛り値」。
  # 実際のグレーpanelは expand_y_std / latest$expand_y の分だけ
  # 上下に伸びているため、panel端を別途推定してtickを置く。
  panel_expand_bottom_ratio <- suppressWarnings(
    as.numeric(tick_cfg$panel_expand_bottom_ratio %||% 0.04)
  )
  panel_expand_top_ratio <- suppressWarnings(
    as.numeric(tick_cfg$panel_expand_top_ratio %||% 0.04)
  )
  if (!is.finite(panel_expand_bottom_ratio) || panel_expand_bottom_ratio < 0) {
    panel_expand_bottom_ratio <- 0
  }
  if (!is.finite(panel_expand_top_ratio) || panel_expand_top_ratio < 0) {
    panel_expand_top_ratio <- 0
  }

  panel_bottom <- -axis_top * panel_expand_bottom_ratio
  panel_top <- axis_top * (1 + panel_expand_top_ratio)
  panel_range <- panel_top - panel_bottom
  if (!is.finite(panel_range) || panel_range <= 0) return(p)

  # ------------------------------------------------------------
  # 下部tickと同じ mm 長さを、y軸データ単位へ換算する
  # ------------------------------------------------------------
  # 下部tick:
  #   axis.ticks.length = grid::unit(1.0, "mm")
  # 上部tick:
  #   geom_segment() で描くため、panel高さから mm → データ単位へ換算する。
  tick_length_mm <- suppressWarnings(as.numeric(tick_cfg$length_mm %||% 1.0))
  if (!is.finite(tick_length_mm) || tick_length_mm <= 0) tick_length_mm <- 1.0

  panel_height_in <- suppressWarnings(as.numeric(cfg$gg$fixed_panel$panel_height_in %||% 4.8))
  if (!is.finite(panel_height_in) || panel_height_in <= 0) panel_height_in <- 4.8

  panel_height_mm <- panel_height_in * 25.4
  tick_len <- panel_range * (tick_length_mm / panel_height_mm)
  if (!is.finite(tick_len) || tick_len <= 0) return(p)

  # ------------------------------------------------------------
  # グレーpanel外側への追加オフセット
  # ------------------------------------------------------------
  # 下部tickと同じようにpanel端から直接出す場合は 0。
  outside_gap_ratio <- suppressWarnings(as.numeric(tick_cfg$outside_gap_ratio %||% 0))
  if (!is.finite(outside_gap_ratio) || outside_gap_ratio < 0) outside_gap_ratio <- 0
  gap_len <- panel_range * outside_gap_ratio

  tick_df <- unique(data.frame(
    x = d[[x_col]],
    y0 = panel_top + gap_len,
    y1 = panel_top + gap_len + tick_len
  ))

  p + ggplot2::geom_segment(
    data = tick_df,
    ggplot2::aes(x = x, xend = x, y = y0, yend = y1),
    inherit.aes = FALSE,
    linewidth = tick_cfg$linewidth %||% 0.33,
    colour = tick_cfg$color %||% "#000000"
  )
}

pop50_fmt_integer <- function(x, suffix = "") {
  paste0(scales::comma(round(suppressWarnings(as.numeric(x)), 0), accuracy = 1), suffix)
}

pop50_fmt_percent_fixed <- function(x, digits = 2, suffix = "%") {
  x <- suppressWarnings(as.numeric(x))
  paste0(formatC(x, format = "f", digits = as.integer(digits %||% 2), big.mark = ","), suffix)
}

pop50_make_palette <- function(n, cfg, palette_cfg = NULL) {
  n <- as.integer(n)
  if (is.na(n) || n <= 0) return(character(0))
  pc <- palette_cfg %||% cfg$gg$latest_area_palette %||% list()
  # 明示的に palette_cfg を渡した場合（例: 年齢20区分）は、fill_mode未指定なら手動パレット扱いにする。
  # latest_area_palette を使う場合だけ、自治会シリーズ準拠の legacy を既定にする。
  fill_mode <- pc$fill_mode %||% if (!is.null(palette_cfg)) "palette" else "legacy"

  # 自治会シリーズの legacy は ggplot2 の標準離散色をそのまま使う方式。
  # bar と pie で同じ色を再現するため、ここでは明示的に hue_pal() で取得する。
  if (identical(fill_mode, "legacy")) {
    return(scales::hue_pal()(n))
  }

  base <- pc$values %||% cfg$gg$age20_palette %||% c("#005686", "#0072B2", "#009E73", "#E69F00", "#D55E00")
  if (length(base) >= n) return(base[seq_len(n)])
  if (isTRUE(pc$palette_extend %||% TRUE)) return(grDevices::colorRampPalette(base)(n))
  rep(base, length.out = n)
}

pop50_scale_with_label_room <- function(scale, max_data, offsets, extra = 1.40) {
  offsets <- suppressWarnings(as.numeric(unlist(offsets)))
  offsets <- offsets[is.finite(offsets) & offsets > 0]
  if (length(offsets) == 0) return(scale)
  top0 <- max(scale$limits, na.rm = TRUE)
  if (!is.finite(top0) || top0 <= 0) top0 <- max_data %||% 1
  need <- suppressWarnings(as.numeric(max_data)) + top0 * max(offsets, na.rm = TRUE) * extra
  if (is.finite(need)) scale$limits[2] <- max(scale$limits[2], need, na.rm = TRUE)
  scale
}

pop50_area_count_for_plot_type <- function(ts, plot_type) {
  order <- pop50_area_order(ts)
  if (nrow(order) == 0) return(0L)
  base_area <- order$area_display_name[1]
  if (plot_type %in% c("latest_total_bar", "latest_total_pie", "latest_arate_bar", "latest_age3_pie")) {
    sum(order$area_display_name != base_area)
  } else {
    nrow(order)
  }
}

pop50_metric_labels <- list(
  pop_00_04 = list(title = "0〜4歳の人口の推移", y = "人口（人）", fill = "pop_00_04"),
  pop_00_14 = list(title = "0〜14歳の人口の推移", y = "人口（人）", fill = "pop_00_14"),
  pop_15_64 = list(title = "15〜64歳の人口の推移", y = "人口（人）", fill = "pop_15_64"),
  pop_65_plus = list(title = "65歳以上の人口の推移", y = "人口（人）", fill = "pop_65_plus")
)

pop50_plot_metric_bar <- function(ts, area_key, metric, base_area, cfg) {
  d <- ts[ts$.__area_key == area_key, , drop = FALSE]
  d <- d[order(d$yyyy_mm), , drop = FALSE]
  d <- pop50_add_period_factor(d, cfg)
  area_name <- d$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  start_year <- substr(min(d$yyyy_mm, na.rm = TRUE), 1, 4)
  end_year <- substr(max(d$yyyy_mm, na.rm = TRUE), 1, 4)
  meta <- pop50_metric_labels[[metric]]

  label_cfg <- cfg$gg$metric_bar$value_label %||% list(enabled = FALSE)
  scale <- pop50_auto_scale(d[[metric]], n = 9)
  axis_top <- max(scale$limits, na.rm = TRUE)
  if (isTRUE(label_cfg$enabled)) {
    d$value_label <- pop50_fmt_integer(d[[metric]], suffix = label_cfg$suffix %||% "人")
    d$value_label_y <- pop50_fixed_y(axis_top, label_cfg$fixed_y_ratio, fallback = 1.075)
  }

  p <- ggplot2::ggplot(d, ggplot2::aes(x = period, y = .data[[metric]])) +
    ggplot2::geom_bar(
      stat = "identity",
      colour = cfg$gg$trend_bar_border$color %||% "#000000",
      linewidth = cfg$gg$trend_bar_border$linewidth %||% cfg$gg$linewidth_std,
      fill = cfg$gg$colors[[meta$fill]],
      width = cfg$gg$width_std
    ) +
    ggplot2::labs(title = paste0(area_name, "：", meta$title, " ", start_year, "〜", end_year, "（", base_area_label, "）"), y = meta$y) +
    ggplot2::scale_x_discrete(expand = cfg$gg$expand_x_std) +
    ggplot2::scale_y_continuous(breaks = scale$breaks, labels = scales::comma, expand = cfg$gg$expand_y_std) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    pop50_theme_std(cfg)

  p <- pop50_add_bar_top_ticks(p, d, "period", axis_top, cfg)

  if (isTRUE(label_cfg$enabled)) {
    p <- p + ggplot2::geom_text(
      data = d,
      ggplot2::aes(x = period, y = value_label_y, label = value_label),
      inherit.aes = FALSE,
      size = label_cfg$size %||% 3.0,
      angle = label_cfg$angle %||% 0,
      hjust = label_cfg$hjust %||% 0.5,
      vjust = label_cfg$vjust %||% 0,
      check_overlap = isTRUE(label_cfg$check_overlap %||% FALSE)
    )
  }
  p
}

pop50_plot_age3_count <- function(ts, area_key, base_area, cfg) {
  d <- ts[ts$.__area_key == area_key, , drop = FALSE]
  d <- d[order(d$yyyy_mm), , drop = FALSE]
  d <- pop50_add_period_factor(d, cfg)
  area_name <- d$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  start_year <- substr(min(d$yyyy_mm, na.rm = TRUE), 1, 4)
  end_year <- substr(max(d$yyyy_mm, na.rm = TRUE), 1, 4)
  dl <- d |>
    dplyr::select(period, pop_00_14, pop_15_64, pop_65_plus) |>
    tidyr::pivot_longer(-period, names_to = "group", values_to = "value") |>
    dplyr::mutate(group = factor(group, levels = c("pop_00_14", "pop_15_64", "pop_65_plus"), labels = c("0〜14歳", "15〜64歳", "65歳以上")))
  label_cfg <- cfg$gg$pop_age3_count$total_label %||% list(enabled = FALSE)
  scale <- pop50_auto_scale(d$total_population, n = 9)
  axis_top <- max(scale$limits, na.rm = TRUE)
  if (isTRUE(label_cfg$enabled)) {
    d$total_label <- pop50_fmt_integer(d$total_population, suffix = label_cfg$suffix %||% "人")
    d$total_label_y <- pop50_fixed_y(axis_top, label_cfg$fixed_y_ratio, fallback = 1.055)
  }
  p <- ggplot2::ggplot(dl, ggplot2::aes(x = period, y = value, fill = group)) +
    ggplot2::geom_bar(
      stat = "identity",
      colour = cfg$gg$trend_bar_border$color %||% "#000000",
      linewidth = cfg$gg$trend_bar_border$linewidth %||% cfg$gg$linewidth_std,
      width = cfg$gg$width_std
    ) +
    ggplot2::labs(title = paste0(area_name, "：総人口の推移 ", start_year, "〜", end_year, "（", base_area_label, "）"), y = "人口（人）") +
    ggplot2::scale_x_discrete(expand = cfg$gg$expand_x_std) +
    ggplot2::scale_y_continuous(breaks = scale$breaks, labels = scales::comma, expand = cfg$gg$expand_y_std) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    ggplot2::scale_fill_manual(values = c("0〜14歳" = cfg$gg$colors$pop_00_14, "15〜64歳" = cfg$gg$colors$pop_15_64, "65歳以上" = cfg$gg$colors$pop_65_plus)) +
    pop50_theme_std(cfg)

  p <- pop50_add_bar_top_ticks(p, d, "period", axis_top, cfg)

  if (isTRUE(label_cfg$enabled)) {
    p <- p + ggplot2::geom_text(
      data = d,
      ggplot2::aes(x = period, y = total_label_y, label = total_label),
      inherit.aes = FALSE,
      size = label_cfg$size %||% 3.0,
      angle = label_cfg$angle %||% 0,
      hjust = label_cfg$hjust %||% 0.5,
      vjust = label_cfg$vjust %||% 0,
      check_overlap = isTRUE(label_cfg$check_overlap %||% FALSE)
    )
  }
  p
}

pop50_plot_age3_share <- function(ts, area_key, base_area, cfg) {
  d <- ts[ts$.__area_key == area_key, , drop = FALSE]
  d <- d[order(d$yyyy_mm), , drop = FALSE]
  d <- pop50_add_period_factor(d, cfg)
  area_name <- d$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  start_year <- substr(min(d$yyyy_mm, na.rm = TRUE), 1, 4)
  end_year <- substr(max(d$yyyy_mm, na.rm = TRUE), 1, 4)
  dl <- d |>
    dplyr::select(period, pop_00_14, pop_15_64, pop_65_plus) |>
    tidyr::pivot_longer(-period, names_to = "group", values_to = "value") |>
    dplyr::mutate(group = factor(group, levels = c("pop_00_14", "pop_15_64", "pop_65_plus"), labels = c("0〜14歳", "15〜64歳", "65歳以上")))
  p <- ggplot2::ggplot(dl, ggplot2::aes(x = period, y = value, fill = group)) +
    ggplot2::geom_bar(
      stat = "identity",
      position = "fill",
      colour = cfg$gg$trend_bar_border$color %||% "#000000",
      linewidth = cfg$gg$trend_bar_border$linewidth %||% cfg$gg$linewidth_std,
      width = cfg$gg$width_std
    ) +
    ggplot2::labs(
      title = paste0(area_name, "：年齢3区分の構成比推移 ", start_year, "〜", end_year, "（", base_area_label, "）"),
      y = "構成比（%）"
    ) +
    ggplot2::scale_x_discrete(expand = cfg$gg$expand_x_std) +
    ggplot2::scale_y_continuous(labels = scales::percent, expand = cfg$gg$expand_y_std) +
    ggplot2::coord_cartesian(ylim = c(0, 1), clip = "off") +
    ggplot2::scale_fill_manual(
      values = c(
        "0〜14歳" = cfg$gg$colors$pop_00_14,
        "15〜64歳" = cfg$gg$colors$pop_15_64,
        "65歳以上" = cfg$gg$colors$pop_65_plus
      ),
      guide = "none"
    ) +
    pop50_theme_std(cfg)
  
  p <- pop50_add_bar_top_ticks(p, d, "period", 1, cfg)
  
  p
}

pop50_age20_cols <- function(ts) {
  cols <- paste0("age5_", sprintf("%02d", c(0, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95)))
  cols[cols %in% names(ts)]
}

pop50_age20_labels <- function(cols) {
  labs <- c("0〜4", "5〜9", "10〜14", "15〜19", "20〜24", "25〜29", "30〜34", "35〜39", "40〜44", "45〜49", "50〜54", "55〜59", "60〜64", "65〜69", "70〜74", "75〜79", "80〜84", "85〜89", "90〜94", "95+")
  names(labs) <- paste0("age5_", sprintf("%02d", c(0, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95)))
  labs[cols]
}

pop50_plot_age20 <- function(ts, area_key, base_area, cfg, share = FALSE) {
  d <- ts[ts$.__area_key == area_key, , drop = FALSE]
  d <- d[order(d$yyyy_mm), , drop = FALSE]
  d <- pop50_add_period_factor(d, cfg)
  area_name <- d$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  start_year <- substr(min(d$yyyy_mm, na.rm = TRUE), 1, 4)
  end_year <- substr(max(d$yyyy_mm, na.rm = TRUE), 1, 4)
  cols <- pop50_age20_cols(d)
  if (length(cols) == 0) stop("年齢20区分用の age5_* 列がありません。", call. = FALSE)
  dl <- d |>
    dplyr::select(period, dplyr::all_of(cols)) |>
    tidyr::pivot_longer(-period, names_to = "age_bin", values_to = "value")
  dl$age_bin <- factor(dl$age_bin, levels = cols)
  labs <- pop50_age20_labels(cols)
  pal <- setNames(pop50_make_palette(length(cols), cfg, list(values = cfg$gg$age20_palette, palette_extend = TRUE)), cols)
  p <- ggplot2::ggplot(dl, ggplot2::aes(x = period, y = value, fill = age_bin)) +
    ggplot2::geom_bar(
      stat = "identity",
      position = if (share) "fill" else "stack",
      colour = cfg$gg$trend_bar_border$color %||% "#000000",
      linewidth = cfg$gg$trend_bar_border$linewidth %||% cfg$gg$linewidth_std,
      width = cfg$gg$width_std
    ) +
    ggplot2::labs(title = paste0(area_name, "：年齢20区分の", if (share) "構成比推移" else "総人口推移", " ", start_year, "〜", end_year, "（", base_area_label, "）"), y = if (share) "構成比（%）" else "人口（人）") +
    ggplot2::scale_x_discrete(expand = cfg$gg$expand_x_std) +
    ggplot2::scale_fill_manual(values = pal, breaks = cols, labels = labs, guide = "none") +
    pop50_theme_std(cfg)
  if (share) {
    p <- p +
      ggplot2::scale_y_continuous(
        labels = scales::percent,
        expand = cfg$gg$expand_y_std
      ) +
      ggplot2::coord_cartesian(ylim = c(0, 1), clip = "off")
    
    p <- pop50_add_bar_top_ticks(p, d, "period", 1, cfg)
    return(p)
    
  } else {
    total_by_period <- dl |>
      dplyr::group_by(period) |>
      dplyr::summarise(total = sum(value, na.rm = TRUE), .groups = "drop")
    
    axis_top <- max(total_by_period$total, na.rm = TRUE) * 1.05
    
    p <- p +
      ggplot2::scale_y_continuous(
        labels = scales::comma,
        expand = cfg$gg$expand_y_std
      ) +
      ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off")
    
    p <- pop50_add_bar_top_ticks(p, d, "period", axis_top, cfg)
    return(p)
  }
}

pop50_build_rate_plot <- function(ts, area_key, metric, base_area, cfg, title_label, ylab, color_key) {
  d <- ts[ts$.__area_key == area_key, , drop = FALSE]
  d <- d[order(d$yyyy_mm), , drop = FALSE]
  d <- pop50_add_period_factor(d, cfg)
  d$y <- suppressWarnings(as.numeric(d[[metric]]))
  area_name <- d$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  start_year <- substr(min(d$yyyy_mm, na.rm = TRUE), 1, 4)
  end_year <- substr(max(d$yyyy_mm, na.rm = TRUE), 1, 4)
  label_cfg <- cfg$gg$ratio$value_label %||% list(enabled = FALSE)
  y_axis_cfg <- cfg$gg$ratio$y_axis %||% list()
  y_step <- suppressWarnings(as.numeric(y_axis_cfg$step %||% 5))
  y_min_limit <- suppressWarnings(as.numeric(y_axis_cfg$min_limit %||% 0))
  y_max_limit <- suppressWarnings(as.numeric(y_axis_cfg$max_limit %||% 120))
  y_force_zero <- isTRUE(y_axis_cfg$force_zero %||% FALSE) || identical(y_axis_cfg$mode %||% "auto_focus", "zero")

  if (isTRUE(y_force_zero)) {
    scale <- pop50_auto_rate_scale(
      d$y,
      step = y_step,
      pad = 1.10,
      min_limit = y_min_limit,
      max_limit = y_max_limit
    )
  } else {
    scale <- pop50_auto_rate_scale_focused(
      d$y,
      step = y_step,
      lower_pad_steps = y_axis_cfg$lower_pad_steps %||% 2,
      upper_pad_steps = y_axis_cfg$upper_pad_steps %||% 2,
      min_limit = y_min_limit,
      max_limit = y_max_limit,
      force_zero = FALSE
    )
  }

  axis_bottom <- min(scale$limits, na.rm = TRUE)
  axis_top <- max(scale$limits, na.rm = TRUE)
  y_axis_position <- as.character(y_axis_cfg$position %||% "left")
  if (!y_axis_position %in% c("left", "right")) y_axis_position <- "left"

  if (isTRUE(label_cfg$enabled)) {
    d$label <- pop50_fmt_percent_fixed(d$y, digits = label_cfg$digits %||% 2, suffix = label_cfg$suffix %||% "%")
    d$label_y <- pop50_fixed_y(axis_top, label_cfg$fixed_y_ratio, fallback = 1.060)
  }

  shape_use <- pop50_ratio_shape(cfg, metric)
  color_use <- cfg$gg$colors[[color_key]]

  p <- ggplot2::ggplot(d, ggplot2::aes(x = period, y = y, group = 1)) +
    ggplot2::geom_line(linewidth = cfg$gg$ratio$line_width %||% 1.5, color = color_use) +
    ggplot2::geom_point(
      size = cfg$gg$ratio$point_size %||% 3.0,
      shape = shape_use,
      stroke = cfg$gg$ratio$point_stroke %||% 1.0,
      color = cfg$gg$ratio$point_color %||% "#000000",
      fill = cfg$gg$ratio$point_fill %||% color_use
    ) +
    ggplot2::labs(title = paste0(area_name, "：", title_label, " ", start_year, "〜", end_year, "（", base_area_label, "）"), y = ylab) +
    ggplot2::scale_x_discrete(expand = cfg$gg$expand_x_std) +
    ggplot2::scale_y_continuous(breaks = scale$breaks, expand = cfg$gg$expand_y_std, position = y_axis_position) +
    ggplot2::coord_cartesian(ylim = c(axis_bottom, axis_top), clip = "off") +
    pop50_theme_std(cfg) +
    pop50_ratio_grid_theme(cfg)
  if (isTRUE(label_cfg$enabled)) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(y = label_y, label = label),
      size = label_cfg$size %||% 3.0,
      angle = label_cfg$angle %||% 0,
      hjust = label_cfg$hjust %||% 0.5,
      vjust = label_cfg$vjust %||% 0,
      check_overlap = isTRUE(label_cfg$check_overlap %||% FALSE)
    )
  }
  p
}

pop50_plot_ratio_all <- function(ts, area_key, base_area, cfg) {
  d <- ts[ts$.__area_key == area_key, , drop = FALSE]
  d <- d[order(d$yyyy_mm), , drop = FALSE]
  d <- pop50_add_period_factor(d, cfg)
  area_name <- d$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  start_year <- substr(min(d$yyyy_mm, na.rm = TRUE), 1, 4)
  end_year <- substr(max(d$yyyy_mm, na.rm = TRUE), 1, 4)

  metric_cols <- names(cfg$gg$ratio_labels %||% c(
    ratio_ageing = "高齢化率",
    ratio_late = "後期高齢化率",
    ratio_dep = "従属人口比率",
    ratio_dep_youth = "年少人口従属比率",
    ratio_dep_old = "老年人口従属比率"
  ))
  metric_cols <- metric_cols[metric_cols %in% names(d)]
  if (length(metric_cols) == 0) stop("主要人口比率まとめ用の比率列がありません。", call. = FALSE)

  dl <- d |>
    dplyr::select(period, dplyr::all_of(metric_cols)) |>
    tidyr::pivot_longer(-period, names_to = "metric", values_to = "value")
  dl$metric <- factor(dl$metric, levels = metric_cols)

  label_cfg <- cfg$gg$ratio_all$value_label %||% list(enabled = FALSE)
  scale <- pop50_auto_rate_scale(dl$value, step = 5, pad = 1.10, min_limit = 0, max_limit = 120)
  axis_top <- max(scale$limits, na.rm = TRUE)
  if (isTRUE(label_cfg$enabled)) {
    dl$label <- pop50_fmt_percent_fixed(dl$value, digits = label_cfg$digits %||% 2, suffix = label_cfg$suffix %||% "%")
    metric_index <- as.integer(factor(as.character(dl$metric), levels = metric_cols))
    base_ratio <- suppressWarnings(as.numeric(label_cfg$fixed_y_ratio_base %||% 1.040))
    gap_ratio <- suppressWarnings(as.numeric(label_cfg$fixed_y_ratio_gap %||% 0.045))
    if (!is.finite(base_ratio)) base_ratio <- 1.040
    if (!is.finite(gap_ratio)) gap_ratio <- 0.045
    dl$label_y <- axis_top * (base_ratio + (metric_index - 1) * gap_ratio)
  }
  color_values <- pop50_ratio_color_values(cfg)[metric_cols]
  shape_values <- cfg$gg$ratio_shapes[metric_cols]
  shape_values <- as.numeric(shape_values)
  shape_values[!is.finite(shape_values)] <- 21
  names(shape_values) <- metric_cols

  p <- ggplot2::ggplot(dl, ggplot2::aes(x = period, y = value, color = metric, fill = metric, shape = metric, group = metric)) +
    ggplot2::geom_line(linewidth = cfg$gg$ratio_all$line_width %||% 1.3) +
    ggplot2::geom_point(size = cfg$gg$ratio_all$point_size %||% 3.0, stroke = cfg$gg$ratio_all$point_stroke %||% 0.9) +
    ggplot2::scale_color_manual(values = color_values, breaks = metric_cols, labels = (cfg$gg$ratio_labels %||% character(0))[metric_cols], guide = "none") +
    ggplot2::scale_fill_manual(values = color_values, breaks = metric_cols, labels = (cfg$gg$ratio_labels %||% character(0))[metric_cols], guide = "none") +
    ggplot2::scale_shape_manual(values = shape_values, breaks = metric_cols, labels = (cfg$gg$ratio_labels %||% character(0))[metric_cols], guide = "none") +
    ggplot2::labs(title = paste0(area_name, "：主要人口比率の推移（まとめ） ", start_year, "〜", end_year, "（", base_area_label, "）"), y = "比率（%）") +
    ggplot2::scale_x_discrete(expand = cfg$gg$expand_x_std) +
    ggplot2::scale_y_continuous(breaks = scale$breaks, expand = cfg$gg$expand_y_std) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    pop50_theme_std(cfg)
  if (isTRUE(label_cfg$enabled)) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(y = label_y, label = label),
      size = label_cfg$size %||% 2.4,
      angle = label_cfg$angle %||% 0,
      hjust = label_cfg$hjust %||% 0.5,
      vjust = label_cfg$vjust %||% 0,
      check_overlap = isTRUE(label_cfg$check_overlap %||% FALSE),
      show.legend = FALSE
    )
  }
  p
}

pop50_make_plot_rows_for_type <- function(ts, plot_type, cfg) {
  order <- pop50_area_order(ts)
  if (nrow(order) == 0) return(list())
  base_area <- order$area_display_name[1]
  rows <- vector("list", nrow(order))
  for (i in seq_len(nrow(order))) {
    key <- order$.__area_key[i]
    area_name <- order$area_display_name[i]
    p <- switch(
      plot_type,
      pop_00_04 = pop50_plot_metric_bar(ts, key, "pop_00_04", base_area, cfg),
      pop_00_14 = pop50_plot_metric_bar(ts, key, "pop_00_14", base_area, cfg),
      pop_15_64 = pop50_plot_metric_bar(ts, key, "pop_15_64", base_area, cfg),
      pop_65_plus = pop50_plot_metric_bar(ts, key, "pop_65_plus", base_area, cfg),
      pop_age3_count = pop50_plot_age3_count(ts, key, base_area, cfg),
      pop_age3_share = pop50_plot_age3_share(ts, key, base_area, cfg),
      pop_age20_count = pop50_plot_age20(ts, key, base_area, cfg, share = FALSE),
      pop_age20_share = pop50_plot_age20(ts, key, base_area, cfg, share = TRUE),
      ratio_ageing = pop50_build_rate_plot(ts, key, "ratio_ageing", base_area, cfg, "高齢化率の推移", "高齢化率（%）", "ratio_ageing"),
      ratio_late = pop50_build_rate_plot(ts, key, "ratio_late", base_area, cfg, "後期高齢化率（75歳以上/総人口）", "後期高齢化率（%）", "ratio_late"),
      ratio_dep = pop50_build_rate_plot(ts, key, "ratio_dep", base_area, cfg, "従属人口比率（年少+老年）/生産年齢", "従属人口比率（%）", "ratio_dep"),
      ratio_dep_youth = pop50_build_rate_plot(ts, key, "ratio_dep_youth", base_area, cfg, "年少人口従属比率（0〜14歳/15〜64歳）", "年少人口従属比率（%）", "ratio_dep_youth"),
      ratio_dep_old = pop50_build_rate_plot(ts, key, "ratio_dep_old", base_area, cfg, "老年人口従属比率（65歳以上/15〜64歳）", "老年人口従属比率（%）", "ratio_dep_old"),
      ratio_all = pop50_plot_ratio_all(ts, key, base_area, cfg),
      stop("未知のplot_type: ", plot_type, call. = FALSE)
    )
    rows[[i]] <- list(area_name = area_name, plot = p)
  }
  rows
}

pop50_latest_arate_bar <- function(ts, cfg) {
  ym <- max(ts$yyyy_mm, na.rm = TRUE)
  d <- ts[ts$yyyy_mm == ym, , drop = FALSE]
  order <- pop50_area_order(d)
  if (nrow(order) == 0) stop("対象areaがありません。", call. = FALSE)
  base_area <- order$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  latest <- d |>
    dplyr::group_by(.__area_key) |>
    dplyr::summarise(area_raw = dplyr::first(area_display_name), area_sort_order = dplyr::first(area_sort_order), Arate = dplyr::first(ratio_ageing), .groups = "drop")
  special <- latest[latest$area_raw == base_area, , drop = FALSE]
  main <- latest[latest$area_raw != base_area, , drop = FALSE]
  main <- main[order(-main$Arate), , drop = FALSE]
  main$rank <- seq_len(nrow(main))
  special$rank <- NA_integer_
  out <- rbind(main, special)
  # 右端に置く基準エリアだけは「引佐地区全体」などの「全体」を落とす。
  # 町字ラベルの冠名削除とは別系統にし、町字名側を不用意に変えない。
  out$area_label <- ifelse(
    out$area_raw == base_area,
    pop50_clean_base_area_label(out$area_raw, cfg),
    pop50_clean_area_display_label(out$area_raw, cfg)
  )
  out$plot_id <- pop50_make_plot_id(nrow(out), prefix = "arate")
  out$plot_id <- factor(out$plot_id, levels = out$plot_id)
  out$fill_color <- ifelse(out$Arate > 50, cfg$gg$colors$latest_arate_over50, cfg$gg$colors$latest_arate_under50)

  label_cfg <- cfg$gg$latest_arate_bar$label %||% list()
  out$rate_label <- pop50_fmt_percent_fixed(out$Arate, digits = label_cfg$rate_digits %||% 2, suffix = label_cfg$rate_suffix %||% "%")
  out$rank_label <- ifelse(is.na(out$rank), NA_character_, paste0(out$rank, label_cfg$rank_suffix %||% ""))

  y_top_data <- max(out$Arate, na.rm = TRUE)
  y_top_cfg <- max(cfg$gg$latest$arate_limits, na.rm = TRUE)
  axis_top <- max(y_top_cfg, y_top_data, na.rm = TRUE)
  breaks <- cfg$gg$latest$arate_breaks
  if (max(breaks, na.rm = TRUE) < axis_top) breaks <- pretty(c(0, axis_top), n = 8)
  axis_top <- max(axis_top, max(breaks, na.rm = TRUE), na.rm = TRUE)
  out$rate_label_y <- pop50_fixed_y(axis_top, label_cfg$rate_fixed_y_ratio, fallback = 1.045)
  out$rank_label_y <- pop50_fixed_y(axis_top, label_cfg$rank_fixed_y_ratio, fallback = 1.105)

  p <- ggplot2::ggplot(out, ggplot2::aes(x = plot_id, y = Arate, fill = fill_color)) +
    ggplot2::geom_bar(
      stat = "identity",
      colour = cfg$gg$latest_arate_bar$bar_border$color %||% "#FFFFFF",
      linewidth = cfg$gg$latest_arate_bar$bar_border$linewidth %||% cfg$gg$linewidth_std,
      width = cfg$gg$latest$width_std
    ) +
    ggplot2::labs(title = paste0("各町字の高齢化率 ", substr(ym, 1, 4), "（", base_area_label, "）"), y = "高齢化率（%）") +
    ggplot2::scale_x_discrete(labels = pop50_latest_scale_x_labels(out$plot_id, out$area_label), expand = cfg$gg$latest$expand_x) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_y_continuous(breaks = breaks, labels = scales::comma, expand = cfg$gg$latest$expand_y) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    pop50_theme_std(cfg)

  p <- pop50_add_bar_top_ticks(p, out, "plot_id", axis_top, cfg)

  if (isTRUE(label_cfg$show_rate %||% TRUE)) {
    p <- p + ggplot2::geom_text(
      data = out,
      ggplot2::aes(x = plot_id, y = rate_label_y, label = rate_label),
      inherit.aes = FALSE,
      size = label_cfg$rate_size %||% 2.8,
      angle = label_cfg$rate_angle %||% 0,
      hjust = label_cfg$rate_hjust %||% 0.5,
      vjust = label_cfg$rate_vjust %||% 0
    )
  }
  if (isTRUE(label_cfg$show_rank %||% TRUE)) {
    p <- p + ggplot2::geom_text(
      data = out[!is.na(out$rank_label), , drop = FALSE],
      ggplot2::aes(x = plot_id, y = rank_label_y, label = rank_label),
      inherit.aes = FALSE,
      size = label_cfg$rank_size %||% 3.0,
      angle = label_cfg$rank_angle %||% 0,
      hjust = label_cfg$rank_hjust %||% 0.5,
      vjust = label_cfg$rank_vjust %||% 0
    )
  }
  p
}

pop50_latest_total_bar <- function(ts, cfg) {
  ym <- max(ts$yyyy_mm, na.rm = TRUE)
  d <- ts[ts$yyyy_mm == ym, , drop = FALSE]
  order <- pop50_area_order(d)
  if (nrow(order) == 0) stop("対象areaがありません。", call. = FALSE)
  base_area <- order$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  latest <- d |>
    dplyr::group_by(.__area_key) |>
    dplyr::summarise(area_raw = dplyr::first(area_display_name), area_sort_order = dplyr::first(area_sort_order), total = dplyr::first(total_population), .groups = "drop")
  latest <- latest[latest$area_raw != base_area, , drop = FALSE]
  latest <- latest[!is.na(latest$total), , drop = FALSE]
  latest <- latest[order(-latest$total), , drop = FALSE]
  latest$rank <- seq_len(nrow(latest))
  latest$share <- latest$total / sum(latest$total, na.rm = TRUE) * 100
  latest$area_label <- pop50_clean_area_display_label(latest$area_raw, cfg)
  latest$plot_id <- pop50_make_plot_id(nrow(latest), prefix = "total")
  latest$plot_id <- factor(latest$plot_id, levels = latest$plot_id)
  latest$fill_color <- pop50_make_palette(nrow(latest), cfg)

  label_cfg <- cfg$gg$latest_total_bar$label %||% list()
  latest$population_label <- pop50_fmt_integer(latest$total, suffix = label_cfg$population_suffix %||% "人")
  latest$share_label <- pop50_fmt_percent_fixed(latest$share, digits = label_cfg$share_digits %||% 2, suffix = label_cfg$share_suffix %||% "%")
  latest$rank_label <- paste0(latest$rank, label_cfg$rank_suffix %||% "")

  max_total <- max(latest$total, na.rm = TRUE)
  brks <- pretty(c(0, max_total), n = 6)
  axis_top <- max(brks, max_total, na.rm = TRUE)
  latest$population_label_y <- pop50_fixed_y(axis_top, label_cfg$population_fixed_y_ratio, fallback = 1.035)
  latest$share_label_y <- pop50_fixed_y(axis_top, label_cfg$share_fixed_y_ratio, fallback = 1.095)
  latest$rank_label_y <- pop50_fixed_y(axis_top, label_cfg$rank_fixed_y_ratio, fallback = 1.155)

  p <- ggplot2::ggplot(latest, ggplot2::aes(x = plot_id, y = total, fill = fill_color)) +
    ggplot2::geom_bar(stat = "identity", colour = (cfg$gg$latest_total_bar$bar_border$color %||% "#FFFFFF"), linewidth = (cfg$gg$latest_total_bar$bar_border$linewidth %||% cfg$gg$linewidth_std), width = cfg$gg$latest$width_std) +
    ggplot2::labs(title = paste0("各町字の人口 ", substr(ym, 1, 4), "（", base_area_label, "）"), y = "人口（人）") +
    ggplot2::scale_x_discrete(labels = pop50_latest_scale_x_labels(latest$plot_id, latest$area_label), expand = cfg$gg$latest$expand_x) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_y_continuous(breaks = brks, labels = scales::comma, expand = cfg$gg$latest$expand_y) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    pop50_theme_std(cfg)

  p <- pop50_add_bar_top_ticks(p, latest, "plot_id", axis_top, cfg)

  if (isTRUE(label_cfg$show_population %||% TRUE)) {
    p <- p + ggplot2::geom_text(
      data = latest,
      ggplot2::aes(x = plot_id, y = population_label_y, label = population_label),
      inherit.aes = FALSE,
      size = label_cfg$population_size %||% 2.8,
      angle = label_cfg$population_angle %||% 0,
      hjust = label_cfg$population_hjust %||% 0.5,
      vjust = label_cfg$population_vjust %||% 0
    )
  }
  if (isTRUE(label_cfg$show_share %||% TRUE)) {
    p <- p + ggplot2::geom_text(
      data = latest,
      ggplot2::aes(x = plot_id, y = share_label_y, label = share_label),
      inherit.aes = FALSE,
      size = label_cfg$share_size %||% 2.8,
      angle = label_cfg$share_angle %||% 0,
      hjust = label_cfg$share_hjust %||% 0.5,
      vjust = label_cfg$share_vjust %||% 0
    )
  }
  if (isTRUE(label_cfg$show_rank %||% TRUE)) {
    p <- p + ggplot2::geom_text(
      data = latest,
      ggplot2::aes(x = plot_id, y = rank_label_y, label = rank_label),
      inherit.aes = FALSE,
      size = label_cfg$rank_size %||% 3.0,
      angle = label_cfg$rank_angle %||% 0,
      hjust = label_cfg$rank_hjust %||% 0.5,
      vjust = label_cfg$rank_vjust %||% 0
    )
  }
  p
}

pop50_latest_total_pie <- function(ts, cfg) {
  ym <- max(ts$yyyy_mm, na.rm = TRUE)
  d <- ts[ts$yyyy_mm == ym, , drop = FALSE]
  order <- pop50_area_order(d)
  if (nrow(order) == 0) stop("対象areaがありません。", call. = FALSE)
  base_area <- order$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  latest <- d |>
    dplyr::group_by(.__area_key) |>
    dplyr::summarise(area_raw = dplyr::first(area_display_name), area_sort_order = dplyr::first(area_sort_order), total = dplyr::first(total_population), .groups = "drop")
  latest <- latest[latest$area_raw != base_area, , drop = FALSE]
  latest <- latest[!is.na(latest$total), , drop = FALSE]

  # 自治会シリーズ準拠の考え方:
  #   - 結果として「時計回りに降順」に見えるように、元データは小→大で積む。
  #   - coord_polar(theta='y', direction=-1) を使う。
  #   - ラベル用データは円本体とは別に作り、同じラベルが全件に複製される事故を防ぐ。
  latest <- latest[order(latest$total, latest$area_raw), , drop = FALSE]
  latest$share <- latest$total / sum(latest$total, na.rm = TRUE)
  latest$area_label <- pop50_clean_area_display_label(latest$area_raw, cfg)
  latest$ymax <- cumsum(latest$share)
  latest$ymin <- dplyr::lag(latest$ymax, default = 0)
  latest$mid <- (latest$ymax + latest$ymin) / 2

  pc <- cfg$gg$latest_area_palette %||% list()
  area_levels <- if (isTRUE(pc$reverse_levels %||% TRUE)) rev(unique(latest$area_label)) else unique(latest$area_label)
  latest$area_color <- factor(latest$area_label, levels = area_levels)
  pal <- pop50_make_palette(length(area_levels), cfg)
  names(pal) <- area_levels

  label_cfg <- cfg$gg$latest_total_pie$label %||% list(enabled = TRUE, label_top_n = 5)
  top_n <- as.integer(label_cfg$label_top_n %||% 5)
  if (!is.finite(top_n) || top_n < 1) top_n <- 0L

  tmpl <- label_cfg$text_template %||% "{area}\n{share}"
  label_data <- latest |>
    dplyr::arrange(dplyr::desc(.data$total), .data$area_label) |>
    dplyr::slice_head(n = top_n) |>
    dplyr::mutate(
      share_label = pop50_fmt_percent_fixed(.data$share * 100, digits = label_cfg$share_digits %||% 2, suffix = label_cfg$share_suffix %||% "%"),
      label = mapply(
        function(area_value, share_value) {
          x <- tmpl
          x <- gsub("{area}", area_value, x, fixed = TRUE)
          x <- gsub("{share}", share_value, x, fixed = TRUE)
          x
        },
        .data$area_label,
        .data$share_label,
        USE.NAMES = FALSE
      )
    ) |>
    dplyr::select(.data$.__area_key, .data$area_label, .data$mid, .data$label)

  n_area <- nrow(latest)
  label_x_used <- label_cfg$label_x %||% 0.77
  if (n_area <= 5) {
    label_x_used <- label_cfg$label_x_01_05 %||% label_x_used
  } else if (n_area <= 10) {
    label_x_used <- label_cfg$label_x_06_10 %||% label_x_used
  }

  border_cfg <- cfg$gg$latest_total_pie$slice_border %||% list(enabled = FALSE)
  border_enabled <- isTRUE(border_cfg$enabled %||% FALSE)
  border_color <- if (border_enabled) (border_cfg$color %||% "#FFFFFF") else NA
  border_lwd <- border_cfg$linewidth %||% 0.8
  by_count <- border_cfg$linewidth_by_area_count %||% list(enabled = FALSE)
  if (isTRUE(by_count$enabled %||% FALSE)) {
    picked <- pop50_pick_by_count(by_count$values, by_count$breaks, n_area, default = border_lwd)
    if (!is.null(picked) && length(picked) > 0 && !is.na(picked[1])) border_lwd <- as.numeric(picked[1])
  }
  if (!border_enabled) border_lwd <- 0
  border_arg <- if ("linewidth" %in% names(formals(ggplot2::geom_rect))) "linewidth" else "size"

  p <- ggplot2::ggplot(latest) +
    do.call(ggplot2::geom_rect, c(
      list(
        mapping = ggplot2::aes(ymax = ymax, ymin = ymin, xmax = 1, xmin = 0, fill = area_color),
        color = border_color
      ),
      stats::setNames(list(border_lwd), border_arg)
    )) +
    ggplot2::coord_polar(theta = "y", direction = -1, clip = "off") +
    ggplot2::scale_fill_manual(values = pal, guide = "none") +
    ggplot2::labs(title = paste0("各町字の人口構成比 ", substr(ym, 1, 4), "（", base_area_label, "）")) +
    ggplot2::theme_void(base_size = cfg$gg$latest$area_label_size) +
    ggplot2::theme(
      legend.position = "none",
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(
        size = (cfg$gg$theme_control$title_size %||% 20),
        hjust = (cfg$gg$theme_control$title_hjust %||% 0.5),
        vjust = (cfg$gg$theme_control$title_vjust %||% 0.5),
        margin = pop50_margin_pt(cfg$gg$theme_control$title_margin_pt) %||% ggplot2::margin()
      ),
      plot.margin = pop50_margin_pt(cfg$gg$theme_control$plot_margin_pt) %||% ggplot2::margin(t = 20, r = 20, b = 20, l = 20, unit = "pt")
    )
  if (isTRUE(label_cfg$enabled %||% TRUE) && nrow(label_data) > 0) {
    p <- p + ggplot2::geom_text(
      data = label_data,
      ggplot2::aes(x = label_x_used, y = mid, label = label),
      size = label_cfg$size %||% 3.0,
      lineheight = label_cfg$lineheight %||% 0.98,
      show.legend = FALSE
    )
  }
  p
}


pop50_latest_age3_pie <- function(ts, cfg) {
  ym <- max(ts$yyyy_mm, na.rm = TRUE)
  d <- ts[ts$yyyy_mm == ym, , drop = FALSE]
  order <- pop50_area_order(d)
  if (nrow(order) == 0) stop("対象areaがありません。", call. = FALSE)

  # この図は地区全体だけを対象にする。
  # district_with_member_areas では pop50_area_order() の先頭が地区全体になる。
  base_key <- order$.__area_key[1]
  base_area <- order$area_display_name[1]
  base_area_label <- pop50_clean_base_area_label(base_area, cfg)
  one <- d[d$.__area_key == base_key, , drop = FALSE]
  if (nrow(one) == 0) stop("地区全体行が見つかりません。", call. = FALSE)
  one <- one[1, , drop = FALSE]

  required_cols <- c("pop_00_14", "pop_15_64", "pop_65_plus")
  missing_cols <- setdiff(required_cols, names(one))
  if (length(missing_cols) > 0) {
    stop("年齢3区分人口列が不足しています: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  age_cfg <- cfg$gg$latest_age3_pie %||% list()
  label_cfg <- age_cfg$label %||% list()
  age_labels <- age_cfg$age_labels %||% c(
    pop_00_14 = "年少者",
    pop_15_64 = "生産年齢人口",
    pop_65_plus = "高齢者"
  )

  # 表示したい時計回り順:
  #   年少者(0〜14歳) -> 生産年齢人口(15〜64歳) -> 高齢者(65歳以上)
  # ただし、coord_polar(theta = "y", direction = -1) では
  # 「見た目を時計回りにこの順で見せる」ために、円本体へ渡す積み順は逆順にする。
  display_metrics <- required_cols
  stack_metrics <- rev(display_metrics)

  latest <- data.frame(
    metric = stack_metrics,
    age_group = unname(age_labels[stack_metrics]),
    age_range = c(
      pop_65_plus = "65歳以上",
      pop_15_64 = "15〜64歳",
      pop_00_14 = "0〜14歳"
    )[stack_metrics],
    population = as.numeric(one[1, stack_metrics]),
    stringsAsFactors = FALSE
  )
  latest$population[is.na(latest$population)] <- 0

  denominator <- sum(latest$population, na.rm = TRUE)
  if (!is.finite(denominator) || denominator <= 0) {
    stop("年齢3区分人口の合計が0または不正です。", call. = FALSE)
  }

  latest$share <- latest$population / denominator
  latest$ymax <- cumsum(latest$share)
  latest$ymin <- dplyr::lag(latest$ymax, default = 0)
  latest$mid <- (latest$ymax + latest$ymin) / 2
  latest$age_group <- factor(latest$age_group, levels = unname(age_labels[display_metrics]))

  latest$population_label <- pop50_fmt_integer(latest$population, suffix = label_cfg$population_suffix %||% "人")
  latest$share_label <- pop50_fmt_percent_fixed(latest$share * 100, digits = label_cfg$share_digits %||% 2, suffix = label_cfg$share_suffix %||% "%")

  tmpl <- if (isTRUE(label_cfg$show_age_group %||% FALSE)) {
    label_cfg$text_template_with_age %||% "{age_group}\n{population}\n{share}"
  } else {
    label_cfg$text_template %||% "{population}\n{share}"
  }
  latest$label <- mapply(
    function(age_group_value, population_value, share_value) {
      x <- tmpl
      x <- gsub("{age_group}", age_group_value, x, fixed = TRUE)
      x <- gsub("{population}", population_value, x, fixed = TRUE)
      x <- gsub("{share}", share_value, x, fixed = TRUE)
      x
    },
    as.character(latest$age_group),
    latest$population_label,
    latest$share_label,
    USE.NAMES = FALSE
  )

  pal_by_metric <- c(
    pop_00_14 = cfg$gg$colors$pop_00_14 %||% "#6BC7F1",
    pop_15_64 = cfg$gg$colors$pop_15_64 %||% "#00AD7A",
    pop_65_plus = cfg$gg$colors$pop_65_plus %||% "#006EBB"
  )
  pal <- unname(pal_by_metric[latest$metric])
  names(pal) <- levels(latest$age_group)

  border_cfg <- age_cfg$slice_border %||% list(enabled = TRUE)
  border_enabled <- isTRUE(border_cfg$enabled %||% TRUE)
  border_color <- if (border_enabled) (border_cfg$color %||% "#FFFFFF") else NA
  border_lwd <- if (border_enabled) (border_cfg$linewidth %||% 0.148) else 0
  border_arg <- if ("linewidth" %in% names(formals(ggplot2::geom_rect))) "linewidth" else "size"

  p <- ggplot2::ggplot(latest) +
    do.call(ggplot2::geom_rect, c(
      list(
        mapping = ggplot2::aes(ymax = ymax, ymin = ymin, xmax = 1, xmin = 0, fill = age_group),
        color = border_color
      ),
      stats::setNames(list(border_lwd), border_arg)
    )) +
    ggplot2::coord_polar(theta = "y", direction = -1, clip = "off") +
    ggplot2::scale_fill_manual(values = pal, guide = "none") +
    ggplot2::labs(title = paste0("年齢3区分人口構成比 ", substr(ym, 1, 4), "（", base_area_label, "）")) +
    ggplot2::theme_void(base_size = cfg$gg$latest$area_label_size) +
    ggplot2::theme(
      legend.position = "none",
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(
        size = (cfg$gg$theme_control$title_size %||% 20),
        hjust = (cfg$gg$theme_control$title_hjust %||% 0.5),
        vjust = (cfg$gg$theme_control$title_vjust %||% 0.5),
        margin = pop50_margin_pt(cfg$gg$theme_control$title_margin_pt) %||% ggplot2::margin()
      ),
      plot.margin = pop50_margin_pt(cfg$gg$theme_control$plot_margin_pt) %||% ggplot2::margin(t = 20, r = 20, b = 20, l = 20, unit = "pt")
    )

  if (isTRUE(label_cfg$enabled %||% TRUE)) {
    label_x_used <- label_cfg$label_x %||% 0.68
    p <- p + ggplot2::geom_text(
      data = latest,
      ggplot2::aes(x = label_x_used, y = mid, label = label),
      size = label_cfg$size %||% 3.0,
      lineheight = label_cfg$lineheight %||% 0.98,
      hjust = label_cfg$hjust %||% 0.5,
      vjust = label_cfg$vjust %||% 0.5,
      show.legend = FALSE
    )
  }
  p
}

pop50_make_latest_plot_rows <- function(ts, plot_type, cfg) {
  p <- switch(
    plot_type,
    latest_arate_bar = pop50_latest_arate_bar(ts, cfg),
    latest_total_bar = pop50_latest_total_bar(ts, cfg),
    latest_total_pie = pop50_latest_total_pie(ts, cfg),
    latest_age3_pie = pop50_latest_age3_pie(ts, cfg),
    stop("未知のlatest plot_type: ", plot_type, call. = FALSE)
  )
  list(list(area_name = plot_type, plot = p))
}
