# -*- coding: UTF-8 -*-
# 01_指定地区の人口図表をRStudioの画面で確認.R
#   - 50代工程の単地区Plot pane確認用
#   - 出力しない。ggplot系1図だけを print() する。
#   - 人口ピラミッドは base graphics なので、本スクリプトでは描画確認のみ可能。
#   - SVG高速化設定は不要だが、50本体と同じコードルート探索改善は適用する。

TARGET_DISTRICT <- "三ヶ日地区"
TARGET_PLOT_TYPE <- "pop_age3_count"  # 例: pop_00_04, pop_age20_share, ratio_all, latest_arate_bar, latest_age3_pie
INPUT_41_RUN_DIR <- .population$input("41")
PLOT_TREND_MONTHS <- c("04")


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
for (pkg in c("jsonlite", "dplyr", "tidyr", "ggplot2", "scales", "svglite", "pyramid")) pop50_ensure_package(pkg)
source(file.path(CODE_ROOT, "lib", "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_男女別・年齢別の人数と割合の人口ピラミッド作成.R"), encoding = "UTF-8", local = environment())

cfg <- POP50_CFG_V1
PROJECT_ROOT <- .population$workspace
input41 <- pop50_read_41_manifest(PROJECT_ROOT, INPUT_41_RUN_DIR)
g <- pop50_build_group_district_with_member_areas(input41$manifest, TARGET_DISTRICT)
if (is.null(g)) stop("対象地区の41工程RDSが見つかりません: ", TARGET_DISTRICT, call. = FALSE)

ts <- pop50_prepare_timeseries(g$indicators, g$age5)
ts <- ts[substr(ts$yyyy_mm, 6, 7) %in% PLOT_TREND_MONTHS, , drop = FALSE]

if (TARGET_PLOT_TYPE %in% c("latest_arate_bar", "latest_total_bar", "latest_total_pie", "latest_age3_pie")) {
  rows <- pop50_make_latest_plot_rows(ts, TARGET_PLOT_TYPE, cfg)
} else {
  rows <- pop50_make_plot_rows_for_type(ts, TARGET_PLOT_TYPE, cfg)
}

print(rows[[1]]$plot)
message("Plot pane確認: ", TARGET_DISTRICT, " / ", TARGET_PLOT_TYPE)
