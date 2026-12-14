# -*- coding: UTF-8 -*-
# 04_全地区・区・市の人口推移・年齢構成・ピラミッドを一括出力.R
#   - 全地区・主要group profileを一括出力する本番寄り入口。
#   - 重いので、先に 02/03 で単発確認してから使う。
#   - 本ファイルは「全部出したい」運用向けに、従来OFFだった図種・SVG・人口ピラミッド人数版もONにしている。

INPUT_41_RUN_DIR <- .population$input("41")
PLOT_GROUP_PROFILES <- c("district_with_member_areas", "ward_with_district_totals", "city_with_ward_totals")
PLOT_TARGET_DISTRICTS <- character(0)  # 全地区
PLOT_TARGET_WARDS <- c("中央区", "浜名区", "天竜区")
PLOT_OUTPUT_FORMATS <- c("pdf", "svg", "png")
PLOT_TREND_MONTHS <- c("04")

PLOT_GG_TYPES <- c(
  "pop_00_04", "pop_00_14", "pop_15_64", "pop_65_plus",
  "pop_age3_count", "pop_age3_share", "pop_age20_count", "pop_age20_share",
  "ratio_ageing", "ratio_late", "ratio_dep", "ratio_dep_youth", "ratio_dep_old", "ratio_all",
  "latest_arate_bar", "latest_total_bar", "latest_total_pie", "latest_age3_pie"
)

# SVGも全図種を出す。PLOT_GG_TYPES と同じ集合を明示列挙しておく。
PLOT_SVG_TYPES <- c(
  "pop_00_04", "pop_00_14", "pop_15_64", "pop_65_plus",
  "pop_age3_count", "pop_age3_share", "pop_age20_count", "pop_age20_share",
  "ratio_ageing", "ratio_late", "ratio_dep", "ratio_dep_youth", "ratio_dep_old", "ratio_all",
  "latest_arate_bar", "latest_total_bar", "latest_total_pie", "latest_age3_pie"
)
PLOT_SVG_PYRAMID_ENABLED <- TRUE

PLOT_PYRAMID_ENABLED <- TRUE
PYRAMID_VALUE_MODES <- c("percent", "count")
PYRAMID_YYYY_MM_MODE <- "latest"
PYRAMID_MONTHS <- c("04")
PYRAMID_EXPLICIT_YYYY_MM <- character(0)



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
source(file.path(CODE_ROOT, "50_観測人口の推移・年齢構成・人口ピラミッドを出力.R"), encoding = "UTF-8", local = environment())

