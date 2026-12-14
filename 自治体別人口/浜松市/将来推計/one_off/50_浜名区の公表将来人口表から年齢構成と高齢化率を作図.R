# -*- coding: UTF-8 -*-
# 50_浜名区の公表将来人口表から年齢構成と高齢化率を作図.R
# v2.0.0-reuse-pop50
#
# 目的:
#   国立社会保障・人口問題研究所の浜名区将来人口表から、
#   50工程の既存ライブラリ・配色・テーマ・固定panel・ラベル・出力階層をそのまま再利用して、
#   次のSVGを出力する。
#     1) 年齢3区分総人口推移
#     2) 高齢化率推移
#
# 重要:
#   - 独自の配色・テーマは定義しない。
#   - 50_人口図表の配色・文字・レイアウト設定.R の POP50_CFG_V1 をそのまま使う。
#   - 50_人口推移・年齢構成・人口指標のグラフ作成.R の既存描画関数をそのまま使う。
#   - 50_人口図表の保存形式・出力パス・実行ログ処理.R の相対出力先・ファイル階層をそのまま使う。
#   - 出力先はプロジェクトルート基準で、
#       data/exports/50_population_plots/<run_id>/
#     となる。
#
# 配置:
#   原則として 50_観測人口の推移・年齢構成・人口ピラミッドを出力.R と同じコードルートに置く。
#   同コードルートの lib/ に次の正式名ファイルが必要。
#     50_人口図表の保存形式・出力パス・実行ログ処理.R
#     50_人口図表の配色・文字・レイアウト設定.R
#     50_人口図表用に観測RDSと人口・指標の系列を読み込む.R
#     50_人口推移・年齢構成・人口指標のグラフ作成.R
#
# 実行:
#   Rscript 50_浜名区の公表将来人口表から年齢構成と高齢化率を作図.R

# =========================
# 実行設定
# =========================

if (!exists("PROJECT_ROOT")) PROJECT_ROOT <- NULL
if (!exists("CODE_ROOT")) CODE_ROOT <- NULL
if (!exists("PLOT_OUTPUT_FORMATS")) PLOT_OUTPUT_FORMATS <- c("svg")
if (!exists("AREA_NAME")) AREA_NAME <- "浜名区"
if (!exists("GROUP_PROFILE")) GROUP_PROFILE <- "ward_with_district_totals"

# =========================
# 公式将来推計データ
# =========================

HAMANA_PROJECTION_TSV <- "男女計\t2020年\t2025年\t2030年\t2035年\t2040年\t2045年\t2050年
総数\t156069\t151656\t149026\t145943\t142576\t138788\t134766
0～4歳\t6031\t5135\t4955\t4954\t4938\t4787\t4463
5～9歳\t7639\t6337\t5541\t5372\t5383\t5372\t5198
10～14歳\t7726\t7724\t6458\t5661\t5494\t5510\t5495
15～19歳\t7124\t7010\t7092\t5953\t5250\t5114\t5142
20～24歳\t6006\t5740\t5952\t5965\t5068\t4533\t4433
25～29歳\t6512\t6547\t6645\t6701\t6618\t5665\t5093
30～34歳\t7978\t6628\t6956\t7121\t7077\t6942\t6006
35～39歳\t9619\t8182\t6981\t7397\t7585\t7505\t7343
40～44歳\t10559\t9532\t8300\t7095\t7560\t7724\t7626
45～49歳\t11357\t10422\t9563\t8351\t7170\t7662\t7801
50～54歳\t9707\t11311\t10433\t9565\t8364\t7207\t7712
55～59歳\t9566\t9602\t11325\t10416\t9551\t8357\t7220
60～64歳\t9963\t9471\t9576\t11291\t10363\t9511\t8328
65～69歳\t10946\t9771\t9358\t9491\t11192\t10262\t9428
70～74歳\t11423\t10547\t9464\t9113\t9276\t10923\t10017
75～79歳\t8428\t10745\t10009\t9030\t8751\t8954\t10520
80～84歳\t6766\t7467\t9728\t9065\t8268\t8100\t8373
85～89歳\t5021\t5218\t5934\t7925\t7384\t6863\t6858
90～94歳\t2741\t2997\t3265\t3786\t5280\t4945\t4747
95歳～\t957\t1270\t1491\t1691\t2004\t2852\t2963
（再掲）0～14歳\t21396\t19196\t16954\t15987\t15815\t15669\t15156
（再掲）15～64歳\t88391\t84445\t82823\t79855\t74606\t70220\t66704
（再掲）65歳以上\t46282\t48015\t49249\t50101\t52155\t52899\t52906
　（再掲）65～74歳\t22369\t20318\t18822\t18604\t20468\t21185\t19445
　（再掲）75歳以上\t23913\t27697\t30427\t31497\t31687\t31714\t33461"

# =========================
# bootstrap
# =========================


hamana50_required_libs <- c(
  "50_人口図表の保存形式・出力パス・実行ログ処理.R",
  "50_人口図表の配色・文字・レイアウト設定.R",
  "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R",
  "50_人口推移・年齢構成・人口指標のグラフ作成.R"
)




SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
CODE_ROOT <- if (is.null(CODE_ROOT)) .population$figure_code else normalizePath(CODE_ROOT, winslash = "/", mustWork = TRUE)

source(file.path(CODE_ROOT, "lib", "50_人口図表の保存形式・出力パス・実行ログ処理.R"), encoding = "UTF-8", local = environment())

pop50_ensure_package("jsonlite")
pop50_ensure_package("dplyr")
pop50_ensure_package("tidyr")
pop50_ensure_package("ggplot2")
pop50_ensure_package("scales")
pop50_ensure_package("svglite")

source(file.path(CODE_ROOT, "lib", "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8", local = environment())

# =========================
# 入力整形
# =========================

hamana50_read_projection_table <- function() {
  con <- textConnection(HAMANA_PROJECTION_TSV)
  on.exit(close(con), add = TRUE)
  x <- utils::read.delim(
    con,
    header = TRUE,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    strip.white = FALSE
  )
  names(x)[1] <- "age_class"
  x$age_class <- trimws(as.character(x$age_class))
  for (nm in names(x)[-1]) x[[nm]] <- suppressWarnings(as.numeric(x[[nm]]))
  x
}

hamana50_pick_row <- function(x, age_class) {
  hit <- x[x$age_class == age_class, , drop = FALSE]
  if (nrow(hit) != 1) {
    stop("入力表の対象行が一意ではありません: ", age_class, call. = FALSE)
  }
  hit
}

hamana50_build_timeseries <- function(input_wide) {
  total_row <- hamana50_pick_row(input_wide, "総数")
  child_row <- hamana50_pick_row(input_wide, "（再掲）0～14歳")
  working_row <- hamana50_pick_row(input_wide, "（再掲）15～64歳")
  elderly_row <- hamana50_pick_row(input_wide, "（再掲）65歳以上")

  year_cols <- names(input_wide)[-1]
  years <- suppressWarnings(as.integer(gsub("[^0-9]", "", year_cols)))

  total_population <- as.numeric(total_row[1, year_cols])
  pop_00_14 <- as.numeric(child_row[1, year_cols])
  pop_15_64 <- as.numeric(working_row[1, year_cols])
  pop_65_plus <- as.numeric(elderly_row[1, year_cols])

  age3_sum <- pop_00_14 + pop_15_64 + pop_65_plus
  if (any(age3_sum != total_population, na.rm = TRUE)) {
    bad <- years[age3_sum != total_population]
    stop(
      "年齢3区分合計と総数が一致しません。対象年: ",
      paste(bad, collapse = ", "),
      call. = FALSE
    )
  }

  d <- data.frame(
    area_id = "ward_hamana_official_projection",
    area_display_name = AREA_NAME,
    area_name_canonical = AREA_NAME,
    area_role = "district_total",
    area_level = "ward",
    area_sort_order = 1,
    yyyy_mm = sprintf("%04d-04", years),
    year = as.character(years),
    total_population = total_population,
    pop_00_14 = pop_00_14,
    pop_15_64 = pop_15_64,
    pop_65_plus = pop_65_plus,
    ratio_ageing = pop_65_plus / total_population * 100,
    stringsAsFactors = FALSE
  )
  d$.__area_key <- pop50_make_area_key(d)
  d
}

hamana50_write_csv_utf8_bom <- function(df, path) {
  pop50_mkdir_p(dirname(path))
  tmp <- tempfile(pattern = "hamana50_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, open = "w", encoding = "UTF-8")
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  utils::write.csv(df, con, row.names = FALSE, na = "")
  close(con)

  raw_data <- readBin(tmp, what = "raw", n = file.info(tmp)$size)
  out <- file(path, open = "wb")
  on.exit(try(close(out), silent = TRUE), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
  writeBin(raw_data, out)
  close(out)
  unlink(tmp)
  invisible(path)
}

# =========================
# 50工程設定・相対出力先
# =========================

cfg <- POP50_CFG_V1
cfg$export$formats <- PLOT_OUTPUT_FORMATS
cfg <- pop50_ensure_cfg_defaults_v1(cfg)
pop50_validate_cfg_v1(cfg)

if (!is.null(PROJECT_ROOT) && length(PROJECT_ROOT) == 1 &&
    nzchar(as.character(PROJECT_ROOT)) && dir.exists(PROJECT_ROOT)) {
  PROJECT_ROOT <- normalizePath(PROJECT_ROOT, winslash = "/", mustWork = FALSE)
} else {
  PROJECT_ROOT <- .population$workspace
}

RUN_ID <- .population$run_id(pop50_make_run_id("pop50_hamana_projection"))
RUN_ROOT <- pop50_init_run_root(PROJECT_ROOT, RUN_ID, .population$figure_path("50_hamana_official_projection"))
log <- pop50_init_logger(RUN_ROOT)

pop50_log(log, "INFO", "script=50_浜名区の公表将来人口表から年齢構成と高齢化率を作図.R")
pop50_log(log, "INFO", paste0("CODE_ROOT=", CODE_ROOT))
pop50_log(log, "INFO", paste0("PROJECT_ROOT=", PROJECT_ROOT))
pop50_log(log, "INFO", paste0("RUN_ROOT=", RUN_ROOT))

# =========================
# 描画・出力
# =========================

input_wide <- hamana50_read_projection_table()
ts <- hamana50_build_timeseries(input_wide)

hamana50_write_csv_utf8_bom(
  input_wide,
  file.path(RUN_ROOT, "audit", "hamana_official_projection_input.csv")
)
hamana50_write_csv_utf8_bom(
  ts[, setdiff(names(ts), ".__area_key"), drop = FALSE],
  file.path(RUN_ROOT, "audit", "hamana_official_projection_plot_data.csv")
)

plot_types <- c("pop_age3_count", "ratio_ageing")

for (pt in plot_types) {
  tryCatch({
    # ここで50工程のplot_type別設定をそのまま適用する。
    cfg_plot <- pop50_cfg_for_plot_type(cfg, pt)
    rows <- pop50_make_plot_rows_for_type(ts, pt, cfg_plot)
    pop50_export_gg_plotset(
      plot_rows = rows,
      run_root = RUN_ROOT,
      group_profile = GROUP_PROFILE,
      group_name = AREA_NAME,
      plot_type = pt,
      cfg = cfg_plot,
      log = log
    )
  }, error = function(e) {
    pop50_log(log, "WARN", paste0("plot failed: plot_type=", pt, " msg=", conditionMessage(e)))
    pop50_record_skip(log, GROUP_PROFILE, AREA_NAME, pt, "all", conditionMessage(e))
    stop(e)
  })
}

export_group_name <- pop50_format_group_export_name(GROUP_PROFILE, AREA_NAME, cfg)
expected_age3_svg <- file.path(
  RUN_ROOT,
  "svg",
  pop50_safe_filename(pop50_plot_type_label("pop_age3_count")),
  pop50_safe_filename(pop50_group_profile_category(GROUP_PROFILE)),
  pop50_safe_filename(export_group_name),
  paste0("00_", pop50_safe_filename(AREA_NAME), ".svg")
)
expected_aging_svg <- file.path(
  RUN_ROOT,
  "svg",
  pop50_safe_filename(pop50_plot_type_label("ratio_ageing")),
  pop50_safe_filename(pop50_group_profile_category(GROUP_PROFILE)),
  pop50_safe_filename(export_group_name),
  paste0("00_", pop50_safe_filename(AREA_NAME), ".svg")
)

metadata <- list(
  script = "50_浜名区の公表将来人口表から年齢構成と高齢化率を作図.R",
  version = "2.0.0-reuse-pop50",
  generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  code_root = pop50_norm_path(CODE_ROOT),
  project_root = pop50_norm_path(PROJECT_ROOT),
  run_root = pop50_norm_path(RUN_ROOT),
  area_name = AREA_NAME,
  output_formats = PLOT_OUTPUT_FORMATS,
  plot_types = plot_types,
  expected_outputs = c(
    age3_population_svg = pop50_norm_path(expected_age3_svg),
    aging_rate_svg = pop50_norm_path(expected_aging_svg)
  )
)
pop50_write_json_pretty(metadata, file.path(RUN_ROOT, "audit", "run_metadata.json"))

message("============================================================")
message("50工程設定再利用版 完了")
message("PROJECT_ROOT: ", PROJECT_ROOT)
message("RUN_ROOT: ", RUN_ROOT)
message("年齢3区分SVG: ", expected_age3_svg)
message("高齢化率SVG: ", expected_aging_svg)
message("============================================================")
