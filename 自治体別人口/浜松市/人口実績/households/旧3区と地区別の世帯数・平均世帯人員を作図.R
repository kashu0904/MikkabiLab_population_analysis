# UTF-8
# 旧区と構成地区の世帯数・平均世帯人員を同じ集計表から描く。
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 2L && endsWith(args[1L], ".R")) args <- args[-1L]
if (length(args) != 1L) stop("旧3区の集計CSVがあるフォルダを指定してください。")
input <- normalizePath(args[1L], mustWork = TRUE)
out <- file.path(input, "世帯数・平均世帯人員")
plot_lib <- "人口統計共通処理/人口実績/plotting/lib"
source(file.path(plot_lib, "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8")
source(file.path(plot_lib, "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8")
cfg <- pop50_cfg_for_plot_type(POP50_CFG_V1, "metric_bar")
source("自治体別人口/浜松市/人口実績/households/世帯数・平均世帯人員の作図設定.R", local = TRUE, encoding = "UTF-8")

font <- "Meiryo"
years <- 2006:2026
width <- 14.5
panel_height <- household_panel_height
value_size <- 3
ward_colors <- c(旧北区 = "#315D85", 旧浜北区 = "#237762", 旧中区 = "#A7552D")
three_districts <- c("三ヶ日地区", "引佐地区", "細江地区")
partial_status <- "参考値（瓜内町・法枝町の旧中区分を除く）"

load_csv <- function(name) read.csv(file.path(input, name), fileEncoding = "UTF-8-BOM", check.names = FALSE)

prepare_data <- function() {
  totals <- load_csv("旧3区の世帯数・人口・平均世帯人員.csv")
  district_totals <- load_csv("地区別の明細・小計照合.csv")
  towns <- load_csv("町字別の世帯数明細.csv")
  if (!"総人口" %in% names(towns)) stop("町字明細に総人口がありません。旧3区の集計を再出力してください。")

  wards <- data.frame(
    year = totals$年, ward = totals$旧区, area = totals$旧区, households = totals$世帯数,
    population = totals$総人口, status = totals$区域の扱い
  )
  districts <- data.frame(
    year = district_totals$年, ward = district_totals$旧区, area = district_totals$地区,
    households = district_totals$世帯数, population = district_totals$総人口, status = "公表地区小計"
  )
  districts$status[districts$area == "江西地区" & districts$year %in% c(2006L, 2024L)] <- partial_status

  # 町字明細を使って統合前の花川・萩丘の範囲を維持する。分子と分母を同じ範囲にそろえる。
  flowers <- towns[towns$年 >= 2020L & towns$地区 == "萩丘地区" & towns$町字 %in% c("花川町", "西丘町"), ]
  stopifnot(
    nrow(flowers) == 2L * length(2020:2026), !anyDuplicated(flowers[c("年", "町字")]),
    setequal(flowers$年, 2020:2026)
  )
  flower <- aggregate(cbind(世帯数, 総人口) ~ 年, flowers, sum)
  hagigaoka <- districts$area == "萩丘地区" & districts$year >= 2020L
  flower_rows <- match(districts$year[hagigaoka], flower$年)
  districts$households[hagigaoka] <- districts$households[hagigaoka] - flower$世帯数[flower_rows]
  districts$population[hagigaoka] <- districts$population[hagigaoka] - flower$総人口[flower_rows]
  districts$status[hagigaoka] <- "花川町・西丘町を除いた旧萩丘地区の範囲"
  districts <- rbind(districts, data.frame(
    year = flower$年, ward = "旧中区", area = "花川地区", households = flower$世帯数,
    population = flower$総人口, status = "萩丘地区の花川町・西丘町の明細を合計"
  ))

  by_ward <- aggregate(cbind(households, population) ~ year + ward, districts, sum)
  check <- merge(wards, by_ward, by = c("year", "ward"))
  stopifnot(
    nrow(wards) == 63L, nrow(districts) == 525L, nrow(check) == nrow(wards),
    !anyDuplicated(wards[c("year", "ward")]), !anyDuplicated(districts[c("year", "area")]),
    setequal(districts$year, years), setequal(wards$year, years),
    all(table(districts$area, districts$year) == 1L), all(table(wards$ward, wards$year) == 1L),
    all(check$households.x == check$households.y), all(check$population.x == check$population.y),
    all(districts$households > 0), all(districts$population > 0)
  )
  combined <- rbind(transform(wards, level = "旧区"), transform(districts, level = "地区"))
  combined$average <- combined$population / combined$households
  combined$reference <- startsWith(combined$status, "参考値")
  combined
}

caption_for <- function(d) {
  notes <- c(
    "2006〜2008年は3月末値。2012年4月まで日本人住民、2013年4月から外国人住民を含む。",
    "出典　浜松市「区別・町字別世帯数人口一覧表」"
  )
  if (any(d$reference)) notes <- c(notes, "* 2006年・2024年は瓜内町と法枝町の旧中区分を除く参考値。")
  if (any(d$area %in% c("花川地区", "萩丘地区"))) {
    notes <- c(notes, "2020年以降は花川町・西丘町を町字明細から集計し、花川・萩丘を合流前の範囲にそろえた。")
  }
  paste(notes, collapse = "\n")
}

chart_theme <- function() {
  pop50_theme_std(cfg) +
    theme(
      text = element_text(family = font),
      axis.title.y = element_text(size = 11, margin = margin(r = 8)),
      axis.text.x = element_text(size = 10, angle = 0, hjust = 0.5, vjust = 0.5),
      axis.text.y.left = element_text(size = 11),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(colour = "white", linewidth = 0.28),
      plot.margin = margin(0, 14, 0, 14)
    )
}

make_plot <- function(d, metric, label) {
  areas <- unique(d$area)
  compare <- length(areas) > 1L
  bars <- metric == "households" && !compare
  d$area <- factor(d$area, levels = areas)
  d <- d[order(d$area, d$year), ]
  d$value <- d[[metric]]
  format_values <- if (metric == "households") scales::label_comma() else function(x) sprintf("%.2f", x)
  d$value_label <- paste0(format_values(d$value), ifelse(d$reference, "*", ""))
  colors <- if (!compare) {
    setNames(ward_colors[d$ward[1L]], areas)
  } else if (all(areas %in% names(ward_colors))) {
    ward_colors[areas]
  } else {
    setNames(grDevices::hcl(15 + 360 * (seq_along(areas) - 1) / length(areas), c = 64, l = 43), areas)
  }
  left <- if (compare) 2003.35 else 2005.5
  x_scale <- function() scale_x_continuous(
    breaks = years, limits = c(left, 2026.55), expand = expansion(mult = 0)
  )
  color_scale <- function() scale_colour_manual(values = colors)
  label_size <- if (metric == "households" && max(d$value) >= 100000) 2.65 else value_size

  values <- ggplot(d, aes(year, area, colour = area)) +
    geom_text(aes(label = value_label), family = font, size = label_size, show.legend = FALSE) +
    scale_y_discrete(limits = rev(areas), expand = expansion(add = 0.65)) +
    x_scale() + color_scale() + theme_void(base_family = font) +
    theme(plot.margin = margin(0, 14, 0, 14))
  if (compare) {
    legend_rows <- data.frame(area = factor(areas, levels = areas), year = left + 0.25)
    values <- values +
      geom_point(data = legend_rows, aes(shape = area, fill = area),
                 size = 2.7, stroke = 0.8, show.legend = FALSE) +
      geom_text(data = legend_rows, aes(label = area), nudge_x = 0.32,
                family = font, hjust = 0, fontface = "bold", size = label_size, show.legend = FALSE) +
      scale_shape_manual(values = household_point_shapes) +
      scale_fill_manual(values = colors)
  }

  main <- ggplot(d, aes(year, value, colour = area)) +
    geom_vline(xintercept = 2012.5, linetype = "dotted", colour = "#666666", linewidth = 0.45) +
    x_scale() + chart_theme() + labs(y = if (metric == "households") "世帯" else "人／世帯")
  if (metric == "average" && compare) {
    main <- main + scale_y_continuous(
      labels = scales::label_comma(),
      expand = expansion(mult = c(0.09, 0.10))
    )
  } else {
    main <- main +
      geom_hline(yintercept = 0, colour = "#666666", linewidth = 0.34) +
      scale_y_continuous(
        labels = scales::label_comma(),
        limits = c(0, NA),
        breaks = function(limits) sort(unique(c(0, scales::breaks_extended(n = 5)(limits)))),
        expand = expansion(mult = c(0, 0.08))
      )
  }
  if (bars) {
    main <- main +
      geom_col(aes(fill = area, alpha = reference), width = 0.69, colour = "#303030", linewidth = 0.23) +
      scale_fill_manual(values = colors) +
      scale_alpha_manual(values = c("FALSE" = 1, "TRUE" = 0.35))
  } else {
    # 参考値を含む区間には破線を使い、点は同じ形にして色を薄くする。
    seg <- do.call(rbind, lapply(split(d, d$area), function(one) {
      n <- nrow(one)
      data.frame(
        year = one$year[-n], value = one$value[-n], area = one$area[-n],
        end_year = one$year[-1L], end_value = one$value[-1L],
        reference = one$reference[-n] | one$reference[-1L]
      )
    }))
    main <- main +
      color_scale() + geom_segment(data = seg, aes(xend = end_year, yend = end_value, linetype = reference), linewidth = 0.8) +
      geom_point(aes(shape = area, fill = area, alpha = reference),
                 size = if (length(areas) > 6L) 1.8 else 2.35, stroke = 0.78) +
      scale_linetype_manual(values = c("FALSE" = "solid", "TRUE" = "dashed")) +
      scale_shape_manual(values = household_point_shapes) +
      scale_fill_manual(values = colors) +
      scale_alpha_manual(values = c("FALSE" = 1, "TRUE" = 0.5))
  }
  height <- 0.32 * length(areas)
  patchwork::wrap_plots(values, main, ncol = 1, heights = c(height, panel_height)) +
    patchwork::plot_annotation(
      title = paste0(label, "の", if (metric == "households") "世帯数" else "平均世帯人員", "の推移"),
      subtitle = "2006〜2026年　各年4月1日時点相当",
      caption = caption_for(d),
      theme = theme(
        text = element_text(family = font),
        plot.title = element_text(size = 19, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 11, hjust = 0.5, margin = margin(b = 6)),
        plot.caption = element_text(size = 9, hjust = 0, lineheight = 1.25),
        plot.margin = margin(14, 15, 14, 15)
      )
    )
}

save_pair <- function(d, label, folder, metrics = c("households", "average")) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  heights <- panel_height + 0.32 * length(unique(d$area)) + 1.27
  for (metric in metrics) {
    stem <- paste0(label, if (metric == "households") "_世帯数" else "_平均世帯人員")
    p <- make_plot(d, metric, label)
    ggsave(file.path(folder, paste0(stem, ".png")), p, device = ragg::agg_png,
           width = width, height = heights, dpi = 150, bg = "white")
    ggsave(file.path(folder, paste0(stem, ".svg")), p, device = svglite::svglite,
           width = width, height = heights, bg = "white")
  }
}

series <- prepare_data()
if (!is.numeric(household_point_shapes) || anyDuplicated(names(household_point_shapes)) ||
    any(!household_point_shapes %in% 0:25)) {
  stop("作図設定の点番号は、区・地区ごとに0〜25の整数を一つ指定してください。")
}
missing_shapes <- setdiff(unique(series$area), names(household_point_shapes))
if (length(missing_shapes)) stop("点番号の未設定: ", paste(missing_shapes, collapse = "、"))
wards <- series[series$level == "旧区", ]
districts <- series[series$level == "地区", ]
comparison <- file.path(out, "比較")
save_pair(wards, "旧3区", comparison)
save_pair(wards[wards$ward %in% c("旧北区", "旧浜北区"), ], "旧北区・旧浜北区", comparison)
three <- districts[districts$area %in% three_districts, ]
save_pair(three[order(match(three$area, three_districts), three$year), ], "三ヶ日・引佐・細江", comparison)
for (ward in names(ward_colors)) {
  ward_folder <- file.path(out, ward)
  local <- districts[districts$ward == ward, ]
  save_pair(local, paste0(ward, "の構成地区"), comparison)
  save_pair(wards[wards$ward == ward, ], ward, ward_folder)
  for (district in unique(local$area)) {
    save_pair(local[local$area == district, ], district, file.path(ward_folder, "地区別"))
  }
}

series <- series[order(series$level, series$ward, series$area, series$year), ]
export <- data.frame(
  年 = series$year, 旧区 = series$ward, 対象 = series$area, 集計単位 = series$level,
  世帯数 = series$households, 総人口 = series$population,
  平均世帯人員 = round(series$average, 3), 集計の扱い = series$status
)
readr::write_excel_csv(export, file.path(out, "世帯数・平均世帯人員の年次表.csv"))
ggsave(file.path(out, "点の形と番号の早見表.png"), household_shape_guide(font),
       device = ragg::agg_png, width = 11, height = 6.2, dpi = 150, bg = "white")
message("単体28対象・比較6組の図と点の形の早見表を出力しました。")
