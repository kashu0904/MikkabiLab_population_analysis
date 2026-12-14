if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) invisible(Sys.setlocale("LC_CTYPE", "Japanese_Japan.utf8"))
# UTF-8
# 旧区の集計CSVから、50工程の人口図表と同じテーマで推移を作図する。
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 2L && endsWith(args[1L], ".R")) args <- args[-1L]
if (length(args) != 1L) stop("旧3区の集計CSVがある出力フォルダを指定してください。")
out <- normalizePath(args[1], mustWork = TRUE)
plot_lib <- "人口統計共通処理/人口実績/plotting/lib"
source(file.path(plot_lib, "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8")
source(file.path(plot_lib, "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8")
cfg <- pop50_cfg_for_plot_type(POP50_CFG_V1, "metric_bar")

# 共有テーマを使い、21年分のラベルの大きさや余白をここで調整する。
font <- "Meiryo"
width <- 15
height <- 6.1
value_size <- 3.25
count_value_size <- 2.70
year_size <- 10
years <- 2006:2026
palette <- c("#315D85", "#237762", "#A7552D")

read_export <- function(path) read.csv(path, fileEncoding = "UTF-8-BOM", check.names = FALSE)

read_wards <- function() {
  d <- read_export(file.path(out, "旧3区の世帯数・人口・平均世帯人員.csv"))
  data.frame(
    year = d$年,
    area = factor(d$旧区, levels = c("旧北区", "旧浜北区", "旧中区")),
    households = d$世帯数,
    population = d$総人口,
    estimate = startsWith(d$区域の扱い, "参考値")
  )
}

plot_trend <- function(d, metric, title, unit, format_values) {
  d$value <- d[[metric]]
  stopifnot(
    nrow(d) == length(years) * nlevels(d$area),
    !anyNA(d$area), !anyNA(d$value), all(table(d$area, d$year) == 1),
    identical(sort(unique(d$year)), years)
  )
  d <- d[order(d$area, d$year), ]
  d$label <- paste0(format_values(d$value), ifelse(d$estimate, "*", ""))
  label_rows <- data.frame(area = levels(d$area), year = 2003.72)
  label_rows$area <- factor(label_rows$area, levels = levels(d$area))

  x_scale <- function() scale_x_continuous(
    breaks = years, limits = c(2003.62, 2026.55), expand = expansion(mult = 0)
  )
  area_colors <- function() scale_colour_manual(values = setNames(palette, levels(d$area)))
  values <- ggplot(d, aes(year, area, colour = area)) +
    geom_text(aes(label = label), family = font, size = if (metric == "average") value_size else count_value_size, show.legend = FALSE) +
    geom_text(data = label_rows, aes(label = area), hjust = 0, fontface = "bold",
              family = font, size = value_size, show.legend = FALSE) +
    scale_y_discrete(limits = rev(levels(d$area)), expand = expansion(add = 0.65)) +
    area_colors() + x_scale() +
    theme_void(base_family = font) +
    theme(plot.margin = margin(0, 14, 0, 14))

  segments <- do.call(rbind, lapply(split(d, d$area), function(one) {
    next_row <- seq_len(nrow(one) - 1L) + 1L
    data.frame(
      area = one$area[-nrow(one)], year = one$year[-nrow(one)], value = one$value[-nrow(one)],
      next_year = one$year[next_row], next_value = one$value[next_row],
      estimate = one$estimate[-nrow(one)] | one$estimate[next_row]
    )
  }))
  chart <- ggplot(d, aes(year, value, colour = area)) +
    geom_vline(xintercept = 2012.5, color = "#6B6B6B", linetype = "dotted", linewidth = 0.5) +
    geom_segment(
      data = segments, aes(xend = next_year, yend = next_value, linetype = estimate),
      linewidth = 0.95, show.legend = FALSE
    ) +
    geom_point(aes(shape = estimate), size = 2.35, stroke = 0.8, show.legend = FALSE) +
    scale_linetype_manual(values = c("FALSE" = "solid", "TRUE" = "dashed")) +
    scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 1)) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0.08, 0.13))) +
    area_colors() + x_scale() + labs(y = unit) +
    pop50_theme_std(cfg) +
    theme(
      text = element_text(family = font),
      axis.title.y = element_text(size = 11, margin = margin(r = 8)),
      axis.text.x = element_text(size = year_size, angle = 0, hjust = 0.5, vjust = 0.5),
      axis.text.y = element_text(size = 11),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.margin = margin(0, 14, 0, 14)
    )

  notes <- paste(
    "2006〜2008年は3月末値。2012年4月まで日本人住民、2013年4月から外国人住民を含む。出典　浜松市「区別・町字別世帯数人口一覧表」",
    if (any(d$estimate)) "* 旧中区の2006年・2024年は瓜内町と法枝町の旧中区分を除く参考値。" else NULL,
    sep = "\n"
  )
  patchwork::wrap_plots(values, chart, ncol = 1, heights = c(1, 4.1)) +
    patchwork::plot_annotation(
      title = title,
      subtitle = "2006〜2026年　各年4月1日時点相当",
      caption = notes,
      theme = theme(
        text = element_text(family = font),
        plot.title = element_text(size = 19, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, hjust = 0.5),
        plot.caption = element_text(size = 9, hjust = 0, lineheight = 1.2),
        plot.margin = margin(14, 15, 14, 15)
      )
    )
}

save_plot <- function(p, stem) {
  ggsave(file.path(out, paste0(stem, ".png")), p, device = ragg::agg_png,
         width = width, height = height, dpi = 180, bg = "white")
  ggsave(file.path(out, paste0(stem, ".svg")), p, device = svglite::svglite,
         width = width, height = height, bg = "white")
}

wards <- read_wards()
wards$average <- wards$population / wards$households
save_plot(plot_trend(wards, "average", "旧北区・旧浜北区・旧中区の平均世帯人員", "人／世帯",
                     function(x) sprintf("%.2f", x)), "旧3区の平均世帯人員の推移")
save_plot(plot_trend(wards, "households", "旧北区・旧浜北区・旧中区の世帯数", "世帯",
                     scales::label_comma()), "旧3区の世帯数の推移")
save_plot(plot_trend(wards, "population", "旧北区・旧浜北区・旧中区の総人口", "人",
                     scales::label_comma()), "旧3区の総人口の推移")

district_path <- "data/exports/hamamatsu_household_size_april/2006-2026/地区別の世帯数・人口・平均世帯人員.csv"
if (file.exists(district_path)) {
  d <- read_export(district_path)
  districts <- data.frame(
    year = as.integer(substr(d$比較対象日, 1, 4)),
    area = factor(d$地区, levels = c("三ヶ日地区", "引佐地区", "細江地区")),
    average = d$総人口 / d$世帯数,
    estimate = FALSE
  )
  save_plot(plot_trend(districts, "average", "三ヶ日・引佐・細江の平均世帯人員", "人／世帯",
                       function(x) sprintf("%.2f", x)), "三地区の平均世帯人員の推移")
}
