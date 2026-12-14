# UTF-8
# 旧3区とその構成地区の世帯数を、既存の人口図表のテーマで描く。
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 2L && endsWith(args[1L], ".R")) args <- args[-1L]
if (length(args) != 1L) stop("旧3区の集計CSVがあるフォルダを指定してください。")
input <- normalizePath(args[1L], mustWork = TRUE)
out <- file.path(input, "世帯数の棒グラフ")
plot_lib <- "人口統計共通処理/人口実績/plotting/lib"
source(file.path(plot_lib, "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8")
source(file.path(plot_lib, "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8")
cfg <- pop50_cfg_for_plot_type(POP50_CFG_V1, "metric_bar")

font <- "Meiryo"
years <- 2006:2026
width <- 13.5
height <- 4.9
value_size <- 3.2
year_size <- 10
ward_colors <- c(旧北区 = "#315D85", 旧浜北区 = "#237762", 旧中区 = "#A7552D")
load_csv <- function(name) read.csv(file.path(input, name), fileEncoding = "UTF-8-BOM", check.names = FALSE)

prepare_data <- function() {
  totals <- load_csv("旧3区の世帯数・人口・平均世帯人員.csv")
  districts <- load_csv("地区別の明細・小計照合.csv")
  towns <- load_csv("町字別の世帯数明細.csv")
  wards <- data.frame(
    year = totals$年, ward = totals$旧区, area = totals$旧区, households = totals$世帯数,
    status = totals$区域の扱い
  )
  detail <- data.frame(
    year = districts$年, ward = districts$旧区, area = districts$地区, households = districts$世帯数,
    status = "公表地区小計"
  )
  partial <- detail$area == "江西地区" & detail$year %in% c(2006L, 2024L)
  detail$status[partial] <- "参考値（瓜内町・法枝町の旧中区分を除く）"

  # 2020年以降は萩丘の明細から花川町・西丘町を取り出し、合流前と同じ区域で比較する。
  flower_towns <- c("花川町", "西丘町")
  flowers <- towns[towns$年 >= 2020L & towns$地区 == "萩丘地区" & towns$町字 %in% flower_towns, ]
  stopifnot(
    nrow(flowers) == 2L * length(2020:2026),
    !anyDuplicated(flowers[c("年", "町字")]),
    setequal(flowers$年, 2020:2026)
  )
  flower_total <- aggregate(世帯数 ~ 年, flowers, sum)
  hagigaoka <- detail$area == "萩丘地区" & detail$year >= 2020L
  detail$households[hagigaoka] <- detail$households[hagigaoka] -
    flower_total$世帯数[match(detail$year[hagigaoka], flower_total$年)]
  detail$status[hagigaoka] <- "花川町・西丘町を除いた旧萩丘地区の範囲"
  detail <- rbind(detail, data.frame(
    year = flower_total$年, ward = "旧中区", area = "花川地区",
    households = flower_total$世帯数, status = "萩丘地区の花川町・西丘町の明細を合計"
  ))

  by_ward <- aggregate(households ~ year + ward, detail, sum)
  check <- merge(wards, by_ward, by = c("year", "ward"))
  stopifnot(
    nrow(wards) == 63L, nrow(detail) == 525L, nrow(check) == nrow(wards),
    !anyDuplicated(wards[c("year", "ward")]), !anyDuplicated(detail[c("year", "area")]),
    all(table(detail$area, detail$year) == 1L), setequal(detail$year, years),
    all(check$households.x == check$households.y), all(detail$households >= 0)
  )
  list(wards = wards, detail = detail)
}

make_plot <- function(d, title, compare = FALSE) {
  d$area <- factor(d$area, levels = unique(d$area))
  d$reference <- startsWith(d$status, "参考値")
  d$top <- ave(d$households, d$area, FUN = max) * 1.06
  d$label <- paste0(scales::label_comma()(d$households), ifelse(d$reference, "*", ""))
  note <- "2006〜2008年は3月末値。2012年4月まで日本人住民、2013年4月から外国人住民を含む。\n出典　浜松市「区別・町字別世帯数人口一覧表」"
  if (any(d$reference)) note <- paste0(note, "\n* 2006年・2024年は瓜内町と法枝町の旧中区分を除く参考値。")
  if (any(d$area == "花川地区")) note <- paste0(note, "\n2020年以降は萩丘地区の明細から花川町・西丘町を合計。")
  if (any(d$area == "萩丘地区")) note <- paste0(note, "\n2020年以降は萩丘地区の公表小計から花川町・西丘町を除き、合流前の範囲に統一。")
  if (compare) note <- paste0(note, "\n縦軸の目盛りは区ごとに異なります。")
  p <- ggplot(d, aes(year, households)) +
    geom_vline(xintercept = 2012.5, linetype = "dotted", colour = "#666666", linewidth = 0.45) +
    geom_col(aes(fill = ward, alpha = reference), width = 0.69, colour = "#303030", linewidth = 0.23) +
    geom_text(aes(y = top, label = label), family = font, size = if (max(d$households) >= 100000) 2.7 else value_size, vjust = 0.1) +
    scale_fill_manual(values = ward_colors) +
    scale_alpha_manual(values = c("FALSE" = 1, "TRUE" = 0.35)) +
    scale_x_continuous(breaks = years, limits = c(2005.5, 2026.5), expand = expansion(mult = 0)) +
    scale_y_continuous(labels = scales::label_comma(), limits = c(0, NA), expand = expansion(mult = c(0, 0.04))) +
    labs(title = title, subtitle = "2006〜2026年　各年4月1日時点相当", y = "世帯", caption = note) +
    pop50_theme_std(cfg) +
    theme(
      text = element_text(family = font),
      plot.title = element_text(size = 19, face = "bold", hjust = 0.5, margin = margin(b = 4)),
      plot.subtitle = element_text(size = 11, hjust = 0.5, margin = margin(b = 9)),
      plot.caption = element_text(size = 9, hjust = 0, lineheight = 1.25),
      plot.margin = margin(14, 14, 12, 14),
      axis.title.y = element_text(size = 11, margin = margin(r = 8)),
      axis.text.x = element_text(size = year_size, angle = 0, hjust = 0.5, vjust = 0.5),
      axis.text.y.left = element_text(size = 11),
      panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
      strip.text = element_text(size = 12, face = "bold", margin = margin(4, 0, 4, 0))
    )
  if (compare) p <- p + facet_wrap(vars(area), ncol = 1L, scales = "free_y")
  p
}

save_bar <- function(d, title, folder, stem, compare = FALSE) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  p <- make_plot(d, title, compare)
  plot_height <- if (compare) 9.8 else height
  ggsave(file.path(folder, paste0(stem, ".png")), p, device = ragg::agg_png,
         width = width, height = plot_height, dpi = 155, bg = "white")
  ggsave(file.path(folder, paste0(stem, ".svg")), p, device = svglite::svglite,
         width = width, height = plot_height, bg = "white")
}

series <- prepare_data()
save_bar(series$wards, "旧北区・旧浜北区・旧中区の世帯数の推移", out, "旧3区の世帯数の比較", compare = TRUE)
for (ward in names(ward_colors)) {
  folder <- file.path(out, ward)
  stem <- paste0(ward, "の世帯数の推移")
  save_bar(series$wards[series$wards$ward == ward, ], stem, folder, stem)
  districts <- series$detail[series$detail$ward == ward, ]
  for (district in unique(districts$area)) {
    stem <- paste0(district, "の世帯数の推移")
    save_bar(districts[districts$area == district, ], stem, file.path(folder, "地区別"), stem)
  }
}

combined <- rbind(
  transform(series$wards, level = "旧区"),
  transform(series$detail, level = "地区")
)
combined <- combined[order(combined$level, combined$ward, combined$area, combined$year), ]
colnames(combined) <- c("年", "旧区", "対象", "世帯数", "集計の扱い", "集計単位")
readr::write_excel_csv(combined, file.path(out, "棒グラフに使用した世帯数.csv"))
message("旧区3件、地区25件、旧3区比較1件を出力しました。")
