# -*- coding: UTF-8 -*-
# 豊橋市の2026年9月の人口指標と人口ピラミッドを出力.R
#
# 豊橋市・令和8年9月1日現在
# 人口ピラミッド + 人口指標
#
# 既存50工程の人口ピラミッド仕様に合わせ、
# pyramid::pyramids() を使用する。
#
# 必要パッケージ:
# install.packages(c("pyramid", "svglite"))

# =========================
# 基本設定
# =========================

AREA_NAME <- "豊橋市"
REFERENCE_DATE <- "2026-09-01"
REFERENCE_DATE_JP <- "令和8年9月1日現在"
HOUSEHOLDS <- 167998

# 単歳データに記載された総人口平均年齢
MEAN_AGE_OFFICIAL <- 47.0

OUTPUT_DIR <- .population$figure_path("toyohashi_population_output_2026_09_01",
                                      .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S")))
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# =========================
# 入力データ
# =========================

pop <- data.frame(
  age_group = c(
    "0～4歳", "5～9歳", "10～14歳", "15～19歳",
    "20～24歳", "25～29歳", "30～34歳", "35～39歳",
    "40～44歳", "45～49歳", "50～54歳", "55～59歳",
    "60～64歳", "65～69歳", "70～74歳", "75～79歳",
    "80～84歳", "85～89歳", "90～94歳", "95～99歳",
    "100歳以上"
  ),
  age_min = c(
    0, 5, 10, 15, 20, 25, 30, 35, 40, 45,
    50, 55, 60, 65, 70, 75, 80, 85, 90, 95, 100
  ),
  total = c(
    11344, 14351, 16976, 17916,
    19013, 19054, 18889, 19894,
    22701, 25163, 29876, 25903,
    22818, 20446, 20415, 24286,
    15833, 10357, 5096, 1416, 232
  ),
  male = c(
    5779, 7265, 8678, 9144,
    10318, 10264, 10050, 10563,
    11938, 13040, 15760, 13481,
    11503, 10177, 9764, 11161,
    6660, 3987, 1532, 305, 31
  ),
  female = c(
    5565, 7086, 8298, 8772,
    8695, 8790, 8839, 9331,
    10763, 12123, 14116, 12422,
    11315, 10269, 10651, 13125,
    9173, 6370, 3564, 1111, 201
  ),
  stringsAsFactors = FALSE
)

TOTAL_POPULATION <- 361979
TOTAL_MALE <- 181400
TOTAL_FEMALE <- 180579

# =========================
# 検算
# =========================

stopifnot(sum(pop$total) == TOTAL_POPULATION)
stopifnot(sum(pop$male) == TOTAL_MALE)
stopifnot(sum(pop$female) == TOTAL_FEMALE)
stopifnot(all(pop$total == pop$male + pop$female))

# =========================
# 人口指標
# =========================

age_0_14 <- sum(pop$total[pop$age_min %in% c(0, 5, 10)])
age_15_64 <- sum(pop$total[pop$age_min >= 15 & pop$age_min <= 60])
age_65_plus <- sum(pop$total[pop$age_min >= 65])
age_75_plus <- sum(pop$total[pop$age_min >= 75])

aging_rate <- age_65_plus / TOTAL_POPULATION * 100

dependency_ratio <- (
  age_0_14 + age_65_plus
) / age_15_64 * 100

youth_dependency_ratio <- age_0_14 / age_15_64 * 100
old_age_dependency_ratio <- age_65_plus / age_15_64 * 100

average_household_size <- TOTAL_POPULATION / HOUSEHOLDS

# 5歳階級からの参考近似値。
# 100歳以上は便宜上102歳を代表値とする。
age_midpoint <- c(
  2, 7, 12, 17, 22, 27, 32, 37, 42, 47,
  52, 57, 62, 67, 72, 77, 82, 87, 92, 97, 102
)
mean_age_approx <- weighted.mean(age_midpoint, pop$total)

indicators <- data.frame(
  地域 = AREA_NAME,
  基準日 = REFERENCE_DATE,
  総人口 = TOTAL_POPULATION,
  男 = TOTAL_MALE,
  女 = TOTAL_FEMALE,
  世帯数 = HOUSEHOLDS,
  `0～14歳人口` = age_0_14,
  `15～64歳人口` = age_15_64,
  `65歳以上人口` = age_65_plus,
  `75歳以上人口` = age_75_plus,
  `高齢化率（％）` = round(aging_rate, 1),
  `平均年齢（歳）` = MEAN_AGE_OFFICIAL,
  `従属人口比率（％）` = round(dependency_ratio, 1),
  `年少人口指数（％）` = round(youth_dependency_ratio, 1),
  `老年人口指数（％）` = round(old_age_dependency_ratio, 1),
  `平均世帯員（人／世帯）` = round(average_household_size, 2),
  `5歳階級による平均年齢近似値（歳）` = round(mean_age_approx, 2),
  check.names = FALSE
)

write.csv(
  indicators,
  file.path(OUTPUT_DIR, "toyohashi_population_indicators.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  pop,
  file.path(OUTPUT_DIR, "toyohashi_population_age5_input.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

print(indicators)

# =========================
# 人口ピラミッド用データ
# =========================
#
# 既存50工程と同様、20階級:
# 0,5,...,90,95
#
# そのため95～99歳と100歳以上を「95歳以上」に合算する。

pyramid_pop <- pop[pop$age_min < 95, ]

pyramid_pop <- rbind(
  pyramid_pop,
  data.frame(
    age_group = "95歳以上",
    age_min = 95,
    total = sum(pop$total[pop$age_min >= 95]),
    male = sum(pop$male[pop$age_min >= 95]),
    female = sum(pop$female[pop$age_min >= 95]),
    stringsAsFactors = FALSE
  )
)

age_labels <- pyramid_pop$age_group

# 割合版は男女とも「総人口」に対する割合
male_percent <- pyramid_pop$male / TOTAL_POPULATION * 100
female_percent <- pyramid_pop$female / TOTAL_POPULATION * 100

# =========================
# デザイン設定
# =========================
#
# 既存50工程の思想:
# - pyramid::pyramids()
# - 割合版 0～5% 固定
# - 左: 男、右: 女
# - 1ページ1図
#
# 色は既存50工程に合わせて固定。
# 必要なら元テンプレのカラー値へ差し替える。

MALE_COLORS <- rep("#6BAED6", length(age_labels))
FEMALE_COLORS <- rep("#FB6A4A", length(age_labels))

PERCENT_AXIS <- seq(0, 5, by = 1)

PYRAMID_WIDTH_IN <- 8
PYRAMID_HEIGHT_IN <- 7

FONT_FAMILY <- if (.Platform$OS.type == "windows") "Meiryo" else "sans"

# =========================
# 描画関数
# =========================

ensure_pyramid <- function() {
  if (!requireNamespace("pyramid", quietly = TRUE)) {
    stop(
      "pyramid パッケージが必要です。install.packages('pyramid') を実行してください。",
      call. = FALSE
    )
  }
}

draw_pyramid <- function(value_mode = c("percent", "count")) {
  ensure_pyramid()
  value_mode <- match.arg(value_mode)

  if (value_mode == "percent") {
    left <- male_percent
    right <- female_percent
    axis <- PERCENT_AXIS
    title <- AREA_NAME
    llab <- "男（％）"
    rlab <- "女（％）"
  } else {
    left <- pyramid_pop$male
    right <- pyramid_pop$female
    mx <- max(c(left, right))
    axis <- pretty(c(0, mx), n = 5)
    title <- AREA_NAME
    llab <- "男（人）"
    rlab <- "女（人）"
  }

  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar), add = TRUE)

  par(
    family = FONT_FAMILY,
    mar = c(5, 4, 4, 2) + 0.1,
    cex.main = 1.2,
    cex.lab = 1.0,
    cex.axis = 0.9,
    xpd = NA
  )

  pyramid::pyramids(
    Left = left,
    Right = right,
    Lcol = MALE_COLORS,
    Rcol = FEMALE_COLORS,
    Center = age_labels,
    Laxis = axis,
    Clab = "年齢",
    Llab = llab,
    Rlab = rlab,
    Cstep = 1,
    main = title,
    lwd = 10
  )

  mtext(
    paste0("（", REFERENCE_DATE_JP, "）"),
    side = 1,
    line = 3.5,
    cex = 0.8
  )
}

# =========================
# PDF出力
# =========================

open_pdf <- function(path) {
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(
      filename = path,
      width = PYRAMID_WIDTH_IN,
      height = PYRAMID_HEIGHT_IN,
      family = FONT_FAMILY,
      onefile = TRUE
    )
  } else {
    grDevices::pdf(
      file = path,
      width = PYRAMID_WIDTH_IN,
      height = PYRAMID_HEIGHT_IN,
      onefile = TRUE,
      paper = "special"
    )
  }
}

pdf_percent <- file.path(
  OUTPUT_DIR,
  "toyohashi_population_pyramid_percent_2026_09_01.pdf"
)
open_pdf(pdf_percent)
draw_pyramid("percent")
dev.off()

pdf_count <- file.path(
  OUTPUT_DIR,
  "toyohashi_population_pyramid_count_2026_09_01.pdf"
)
open_pdf(pdf_count)
draw_pyramid("count")
dev.off()

# =========================
# PNG出力
# =========================

png_percent <- file.path(
  OUTPUT_DIR,
  "toyohashi_population_pyramid_percent_2026_09_01.png"
)

png(
  filename = png_percent,
  width = PYRAMID_WIDTH_IN,
  height = PYRAMID_HEIGHT_IN,
  units = "in",
  res = 300,
  bg = "white",
  type = if (.Platform$OS.type == "windows") "windows" else "cairo"
)
draw_pyramid("percent")
dev.off()

png_count <- file.path(
  OUTPUT_DIR,
  "toyohashi_population_pyramid_count_2026_09_01.png"
)

png(
  filename = png_count,
  width = PYRAMID_WIDTH_IN,
  height = PYRAMID_HEIGHT_IN,
  units = "in",
  res = 300,
  bg = "white",
  type = if (.Platform$OS.type == "windows") "windows" else "cairo"
)
draw_pyramid("count")
dev.off()

# =========================
# SVG出力
# =========================

if (requireNamespace("svglite", quietly = TRUE)) {
  svg_percent <- file.path(
    OUTPUT_DIR,
    "toyohashi_population_pyramid_percent_2026_09_01.svg"
  )
  svglite::svglite(
    svg_percent,
    width = PYRAMID_WIDTH_IN,
    height = PYRAMID_HEIGHT_IN
  )
  draw_pyramid("percent")
  dev.off()

  svg_count <- file.path(
    OUTPUT_DIR,
    "toyohashi_population_pyramid_count_2026_09_01.svg"
  )
  svglite::svglite(
    svg_count,
    width = PYRAMID_WIDTH_IN,
    height = PYRAMID_HEIGHT_IN
  )
  draw_pyramid("count")
  dev.off()
}

# =========================
# 完了表示
# =========================

cat("\n========================================\n")
cat("豊橋市 人口図表の出力が完了しました。\n")
cat("基準日:", REFERENCE_DATE_JP, "\n")
cat("出力先:", normalizePath(OUTPUT_DIR, winslash = "/", mustWork = FALSE), "\n")
cat("========================================\n\n")

cat(sprintf("総人口       : %s 人\n", format(TOTAL_POPULATION, big.mark = ",")))
cat(sprintf("世帯数       : %s 世帯\n", format(HOUSEHOLDS, big.mark = ",")))
cat(sprintf("高齢化率     : %.1f %%\n", aging_rate))
cat(sprintf("平均年齢     : %.1f 歳\n", MEAN_AGE_OFFICIAL))
cat(sprintf("従属人口比率 : %.1f %%\n", dependency_ratio))
cat(sprintf("平均世帯員   : %.2f 人/世帯\n", average_household_size))
