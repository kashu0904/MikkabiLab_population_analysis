# -*- coding: UTF-8 -*-
# 52_観測人口と将来推計を比較図・人口ピラミッドで出力.R
# v1.4.7-png-white-transparent
#
# 目的:
#   41工程(observed) + 42工程(projected) のRDSを入力に、
#   地区全体について「観測値 + 将来推計値」を1枚にまとめた図表を出力する。
#
# v1.4.0 の主な変更:
#   - 0〜4歳人口(age_0_4_population)を population_age5 / projection_age5 から作成し、線・重ね棒を出力する。
#   - 人口ピラミッドは、2025-04 / 2026-04 の観測値も出力する。
#   - 絶対数ピラミッドの横軸は、地区ごとに2025-04観測値の最大階級人口から決め、その後の2026・2030〜2050でも固定する。
#   - PROJECT_ROOT は明示値を標準にし、浅い階層から実行しても止まりにくくする。
#
# v1.4.1 の修正:
#   - safe_ascii() の正規表現で R が解釈できない "\-" を使っていた問題を修正。
#   - PROJECT_ROOT は既存方式に戻し、未指定時は自動探索する。明示指定した場合だけその値を使う。
#
# v1.4.2 の修正:
#   - 出力先の地区フォルダを mikkabi などのASCII名ではなく、41工程と同じ「01_三ヶ日地区」形式に変更。
#
# v1.4.3 の修正:
#   - 0〜4歳人口を、sex=total行が無い5歳階級RDSでも male+female から作成する。
#   - 線グラフ・重ね棒グラフに、50工程 metric_bar と同じ固定外出し数値ラベルを既定表示する。
#
# v1.4.4 の修正:
#   - PLOT52_SHOW_VALUE_LABELS を本当のON/OFFスイッチにする。
#   - 既定の対象地区を character(0) に戻し、42工程manifest上の全地区を対象にする。
#   - 対象地区診断CSVを出力し、41/42工程のどちらに地区データが無いか確認できるようにする。
#
# v1.4.7 の修正:
#   - PNGを白背景版と透明背景版の2種類で出力できるようにした。
#   - 透明PNGではggplotのplot背景を透明化し、pyramidのPNG deviceもtransparentで開く。
#
# v1.4.6 の修正:
#   - 75歳以上・85歳以上・95歳以上人口を age5 由来列として安全に補完する。
#   - projection_indicators 側に同名列がある場合の left_join .x/.y 衝突で、
#     推計値が NA になり棒・折れ線が消える問題を修正する。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"

# =========================
# 52工程 出力設定
# =========================

# ここは必要なら手で変更する。
# PROJECT_ROOT を外部で指定した場合はその値を使う。
# 未指定なら後段の resolve_project_root() が、スクリプト位置・作業ディレクトリ・既定の浅い親フォルダから自動探索する。
if (!exists("PROJECT_ROOT")) PROJECT_ROOT <- NULL

if (!exists("INPUT_41_RUN_DIR")) INPUT_41_RUN_DIR <- NULL
INPUT_41_RUN_DIR <- .population$input("41", INPUT_41_RUN_DIR)
if (!exists("INPUT_42_RUN_DIR")) INPUT_42_RUN_DIR <- NULL
INPUT_42_RUN_DIR <- .population$input("42-project", INPUT_42_RUN_DIR)

# character(0) の場合は 42工程manifest上の全地区を対象にする。
if (!exists("PLOT52_TARGET_DISTRICTS")) PLOT52_TARGET_DISTRICTS <- character(0)
if (!exists("PLOT52_TARGET_METHODS")) PLOT52_TARGET_METHODS <- c("weighted_recent", "simple_mean")
if (!exists("PLOT52_TARGET_METRICS")) PLOT52_TARGET_METRICS <- c(
  "total_population",
  "age_0_4_population",
  "age_0_14_population",
  "age_15_64_population",
  "age_65_plus_population",
  "age_75_plus_population",
  "age_85_plus_population",
  "age_95_plus_population",
  "child_rate",
  "working_age_rate",
  "aging_rate",
  "late_stage_elderly_rate",
  "age_85_plus_rate",
  "age_95_plus_rate",
  "dependency_ratio",
  "child_dependency_ratio",
  "old_age_dependency_ratio",
  "average_age"
)
# RStudioで同じセッションに旧版の PLOT52_TARGET_METRICS が残っていても、
# 5歳階級から補完する主要人口指標を必ず出力対象に加える。
plot52_ensure_metric_after <- function(metrics, metric, after_metric = "total_population") {
  if (metric %in% metrics) return(metrics)
  pos <- match(after_metric, metrics)
  if (is.na(pos)) pos <- length(metrics)
  append(metrics, metric, after = pos)
}
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "age_0_4_population", "total_population")
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "age_75_plus_population", "age_65_plus_population")
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "age_85_plus_population", "age_75_plus_population")
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "age_95_plus_population", "age_85_plus_population")
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "late_stage_elderly_rate", "aging_rate")
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "age_85_plus_rate", "late_stage_elderly_rate")
PLOT52_TARGET_METRICS <- plot52_ensure_metric_after(PLOT52_TARGET_METRICS, "age_95_plus_rate", "age_85_plus_rate")

if (!exists("PLOT52_PLOT_TYPES")) PLOT52_PLOT_TYPES <- c("line", "layered_bar")
if (!exists("PLOT52_OUTPUT_FORMATS")) PLOT52_OUTPUT_FORMATS <- c("pdf", "png", "svg")

# PNG背景の出力種別。
# c("white", "transparent") にすると、同じ図を *_white.png / *_transparent.png の2枚で出力する。
# 従来通り1枚だけにしたい場合は c("white") または c("transparent") にする。
if (!exists("PLOT52_PNG_BACKGROUNDS")) PLOT52_PNG_BACKGROUNDS <- c("white", "transparent")
if (!exists("PLOT52_PNG_WHITE_SUFFIX")) PLOT52_PNG_WHITE_SUFFIX <- "_white"
if (!exists("PLOT52_PNG_TRANSPARENT_SUFFIX")) PLOT52_PNG_TRANSPARENT_SUFFIX <- "_transparent"

# 観測値側は 4月のこの年を表示。
# 2026-04 が41工程に無い場合は自動でスキップされる。
if (!exists("PLOT52_OBSERVED_YYYY_MM")) {
  PLOT52_OBSERVED_YYYY_MM <- c("2010-04", "2015-04", "2020-04", "2025-04")
}
# 推計値側は 5年刻みの4月を表示。
if (!exists("PLOT52_PROJECTED_YYYY_MM")) PLOT52_PROJECTED_YYYY_MM <- c("2030-04", "2035-04", "2040-04", "2045-04", "2050-04")

# 線グラフの推計線を観測値の最新点から開始させる。
# 2026-04があれば2026から、無ければ2025から接続する。
if (!exists("PLOT52_CONNECT_FROM_OBSERVED")) PLOT52_CONNECT_FROM_OBSERVED <- TRUE

# 観測値の表示色。
if (!exists("PLOT52_OBSERVED_COLOR")) PLOT52_OBSERVED_COLOR <- "#444444"
# シナリオ色。高位=赤、中位=緑、低位=青。
if (!exists("PLOT52_SCENARIO_COLORS")) {
  PLOT52_SCENARIO_COLORS <- c(
    high = "#D73027",
    mid  = "#1A9850",
    low  = "#2C7BB6"
  )
}

# レイヤー棒の透明度・幅。
# low/mid/high は構成要素ではなく代替シナリオなので、積み上げではなく重ね棒にする。
if (!exists("PLOT52_LAYERED_BAR_EQUAL_WIDTH")) PLOT52_LAYERED_BAR_EQUAL_WIDTH <- TRUE
if (!exists("PLOT52_LAYERED_BAR_USE_ALPHA")) PLOT52_LAYERED_BAR_USE_ALPHA <- FALSE
if (!exists("PLOT52_BAR_ALPHA")) PLOT52_BAR_ALPHA <- c(high = 0.28, mid = 0.45, low = 0.62)
if (!exists("PLOT52_BAR_WIDTH")) PLOT52_BAR_WIDTH <- c(high = 0.82, mid = 0.62, low = 0.42)
if (!exists("PLOT52_BAR_WIDTH_EQUAL")) PLOT52_BAR_WIDTH_EQUAL <- 0.62
# 数値ラベルの表示モード。
#   none  : 数値ラベルなし
#   fixed : 従来通り、panel上端外側に固定表示
#   auto  : ggrepel による自動配置表示
# 互換性のため、PLOT52_VALUE_LABEL_MODE が未指定で PLOT52_SHOW_VALUE_LABELS だけある場合は、
# TRUE -> fixed / FALSE -> none と解釈する。
if (!exists("PLOT52_VALUE_LABEL_MODE")) {
  if (exists("PLOT52_SHOW_VALUE_LABELS")) {
    PLOT52_VALUE_LABEL_MODE <- if (isTRUE(PLOT52_SHOW_VALUE_LABELS)) "fixed" else "none"
  } else {
    PLOT52_VALUE_LABEL_MODE <- "auto"
  }
}
if (!exists("PLOT52_SHOW_VALUE_LABELS")) PLOT52_SHOW_VALUE_LABELS <- !identical(as.character(PLOT52_VALUE_LABEL_MODE), "none")
# 50工程の metric_bar$value_label と同じ思想：棒/点の高さではなく、panel上端外側に固定配置する。
if (!exists("PLOT52_VALUE_LABEL_FIXED_Y_RATIO")) PLOT52_VALUE_LABEL_FIXED_Y_RATIO <- 1.075
if (!exists("PLOT52_VALUE_LABEL_SIZE")) PLOT52_VALUE_LABEL_SIZE <- 2.7
if (!exists("PLOT52_VALUE_LABEL_ANGLE")) PLOT52_VALUE_LABEL_ANGLE <- 45
if (!exists("PLOT52_VALUE_LABEL_HJUST")) PLOT52_VALUE_LABEL_HJUST <- 0
if (!exists("PLOT52_VALUE_LABEL_VJUST")) PLOT52_VALUE_LABEL_VJUST <- 0
if (!exists("PLOT52_VALUE_LABEL_CHECK_OVERLAP")) PLOT52_VALUE_LABEL_CHECK_OVERLAP <- FALSE
# auto モード用の見やすさ調整。既定は角度なし。
if (!exists("PLOT52_VALUE_LABEL_AUTO_DIRECTION")) PLOT52_VALUE_LABEL_AUTO_DIRECTION <- "y"
if (!exists("PLOT52_VALUE_LABEL_AUTO_NUDGE_Y_RATIO")) PLOT52_VALUE_LABEL_AUTO_NUDGE_Y_RATIO <- 0.03
if (!exists("PLOT52_VALUE_LABEL_AUTO_BOX_PADDING")) PLOT52_VALUE_LABEL_AUTO_BOX_PADDING <- 0.22
if (!exists("PLOT52_VALUE_LABEL_AUTO_POINT_PADDING")) PLOT52_VALUE_LABEL_AUTO_POINT_PADDING <- 0.18
if (!exists("PLOT52_VALUE_LABEL_AUTO_SEGMENT_SIZE")) PLOT52_VALUE_LABEL_AUTO_SEGMENT_SIZE <- 0.20
if (!exists("PLOT52_VALUE_LABEL_AUTO_MIN_SEGMENT_LENGTH")) PLOT52_VALUE_LABEL_AUTO_MIN_SEGMENT_LENGTH <- 0
if (!exists("PLOT52_VALUE_LABEL_AUTO_FORCE")) PLOT52_VALUE_LABEL_AUTO_FORCE <- 0.80
if (!exists("PLOT52_VALUE_LABEL_AUTO_MAX_OVERLAPS")) PLOT52_VALUE_LABEL_AUTO_MAX_OVERLAPS <- Inf
if (!exists("PLOT52_VALUE_LABEL_AUTO_SEED")) PLOT52_VALUE_LABEL_AUTO_SEED <- 52
if (!exists("PLOT52_VALUE_LABEL_AUTO_ANGLE")) PLOT52_VALUE_LABEL_AUTO_ANGLE <- 0
# low/mid/high を全部ラベル化すると同じ年で重なるため、推計値ラベルは中位推計だけを代表表示する。
if (!exists("PLOT52_VALUE_LABEL_PROJECTED_SCENARIO")) PLOT52_VALUE_LABEL_PROJECTED_SCENARIO <- "mid"

# 人口ピラミッド。
if (!exists("PLOT52_PYRAMID_ENABLED")) PLOT52_PYRAMID_ENABLED <- TRUE
if (!exists("PLOT52_PYRAMID_OBSERVED_YYYY_MM")) PLOT52_PYRAMID_OBSERVED_YYYY_MM <- c("2025-04", "2026-04")
if (!exists("PLOT52_PYRAMID_PROJECTED_YYYY_MM")) PLOT52_PYRAMID_PROJECTED_YYYY_MM <- PLOT52_PROJECTED_YYYY_MM
if (!exists("PLOT52_PYRAMID_METHODS")) PLOT52_PYRAMID_METHODS <- PLOT52_TARGET_METHODS
if (!exists("PLOT52_PYRAMID_SCENARIOS")) PLOT52_PYRAMID_SCENARIOS <- c("low", "mid", "high")
if (!exists("PLOT52_PYRAMID_VALUE_MODES")) PLOT52_PYRAMID_VALUE_MODES <- c("percent", "count")
if (!exists("PLOT52_PYRAMID_PERCENT_X_LIMIT")) PLOT52_PYRAMID_PERCENT_X_LIMIT <- 5
if (!exists("PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM")) PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM <- "2025-04"

# 出力サイズ。既存50工程のA4横寄りを踏襲。
if (!exists("PLOT52_WIDTH_IN")) PLOT52_WIDTH_IN <- 10.0
if (!exists("PLOT52_HEIGHT_IN")) PLOT52_HEIGHT_IN <- 8.0
if (!exists("PLOT52_PNG_DPI")) PLOT52_PNG_DPI <- 300

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("digest")
ensure_package("jsonlite")
ensure_package("dplyr")
ensure_package("tidyr")
ensure_package("ggplot2")
ensure_package("scales")
ensure_package("svglite")
ensure_package("pyramid")
ensure_package("ggrepel")

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

plot52_normalize_value_label_mode <- function(x) {
  x <- tolower(trimws(as.character(x)[1]))
  if (!nzchar(x) || is.na(x)) return("fixed")
  if (x %in% c("none", "off", "false", "0", "hide", "no")) return("none")
  if (x %in% c("fixed", "on", "true", "1", "traditional", "legacy", "current")) return("fixed")
  if (x %in% c("auto", "repel", "smart", "adaptive")) return("auto")
  warning("未知の PLOT52_VALUE_LABEL_MODE が指定されました: ", x, " / fixed として扱います。")
  "fixed"
}

PLOT52_VALUE_LABEL_MODE <- plot52_normalize_value_label_mode(
  if (exists("PLOT52_VALUE_LABEL_MODE")) PLOT52_VALUE_LABEL_MODE else if (exists("PLOT52_SHOW_VALUE_LABELS")) {
    if (isTRUE(PLOT52_SHOW_VALUE_LABELS)) "fixed" else "none"
  } else {
    "fixed"
  }
)
PLOT52_SHOW_VALUE_LABELS <- !identical(PLOT52_VALUE_LABEL_MODE, "none")

norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)

console_box <- function(title, lines = character(0), status = c("info", "ok", "warn", "error")) {
  status <- match.arg(status)
  prefix <- switch(status, ok = "OK", warn = "WARN", error = "ERROR", info = "INFO")
  message("------------------------------------------------------------")
  message(prefix, " | ", title)
  message("------------------------------------------------------------")
  if (length(lines) > 0) for (ln in lines) message(ln)
  message("------------------------------------------------------------")
}


SCRIPT_PATH <- .population$script
SCRIPT_DIR  <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

parent_chain <- function(path, max_depth = 8L) {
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

has_download_script <- function(root) any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py"))))
has_41_root <- function(root) dir.exists(file.path(root, "data", "exports", "41_area_csv_rds"))
has_42_root <- function(root) dir.exists(file.path(root, "data", "exports", "42_projection_area_csv_rds"))

find_project_root <- function() {
  # まず上方向を探す。
  cands <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  cands <- cands[vapply(cands, function(x) has_download_script(x) || has_41_root(x) || has_42_root(x), logical(1))]
  if (length(cands) > 0) return(cands[1])

  # 次に、よくある浅い作業フォルダの下を限定的に探す。
  shallow <- unique(c(SCRIPT_DIR, getwd(), "C:/Users/pirat/Documents/MikkabiLab_population_analysis"))
  for (sr in shallow) {
    if (!dir.exists(sr)) next
    found <- list.dirs(sr, recursive = TRUE, full.names = TRUE)
    found <- found[vapply(found, function(x) has_41_root(x) || has_42_root(x) || has_download_script(x), logical(1))]
    if (length(found) > 0) return(norm_path(found[1]))
  }

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "PROJECT_ROOT を明示するか、", DOWNLOAD_SCRIPT_NAME, " または data/exports/41_area_csv_rds を持つプロジェクト配下から実行してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

resolve_project_root <- function(project_root) {
  pr <- as.character(project_root %||% "")
  if (nzchar(pr) && dir.exists(pr) && (has_41_root(pr) || has_42_root(pr) || has_download_script(pr))) {
    return(norm_path(pr))
  }
  find_project_root()
}

latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

sha256_file <- function(path) {
  if (length(path) != 1 || is.na(path) || !nzchar(path) || !file.exists(path)) return(NA_character_)
  tryCatch(digest::digest(file = path, algo = "sha256", serialize = FALSE), error = function(e) NA_character_)
}

write_json_pretty <- function(x, path) {
  mkdir_p(dirname(path))
  jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE, null = "null")
}

write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path)); path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({ utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = ""); ok <- TRUE }, finally = try(close(con), silent = TRUE))
  if (!ok) stop("CSV一時ファイル作成に失敗しました。", call. = FALSE)
  size <- file.info(tmp)$size
  bytes <- if (!is.na(size) && size > 0) readBin(tmp, "raw", n = size) else raw(0)
  out <- file(path, "wb")
  tryCatch({
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = { try(close(out), silent = TRUE); try(unlink(tmp), silent = TRUE) })
}

safe_file_name <- function(x) {
  x <- as.character(x)
  x <- gsub("[\\\\/:*?\"<>|]", "_", x)
  x <- gsub("[[:space:]\u00A0\u3000]+", "_", x, perl = TRUE)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

safe_ascii <- function(x) {
  x <- as.character(x)
  map <- c(
    "三ヶ日地区" = "mikkabi", "引佐地区" = "inasa", "細江地区" = "hosoe", "都田地区" = "miyakoda", "新都田地区" = "shin_miyakoda",
    "中央区" = "chuo", "浜名区" = "hamana", "天竜区" = "tenryu"
  )
  y <- unname(map[x])
  y[is.na(y) | !nzchar(y)] <- safe_file_name(x[is.na(y) | !nzchar(y)])
  y <- iconv(y, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "_")
  y <- gsub("[^A-Za-z0-9_-]+", "_", y)
  y <- gsub("_+", "_", y)
  y <- gsub("^_|_$", "", y)
  ifelse(nzchar(y), y, "area")
}

# 41工程と同じ地区順・地区フォルダ名を使う。
# 例: 三ヶ日地区 -> 01_三ヶ日地区
# 注意: ここは出力フォルダ/ファイル名用であり、図中表示名は変更しない。
PLOT52_DISTRICT_OUTPUT_AREAS <- .population$geography$districts
PLOT52_DISTRICT_OUTPUT_ORDER <- setNames(seq_along(PLOT52_DISTRICT_OUTPUT_AREAS), PLOT52_DISTRICT_OUTPUT_AREAS)
if (.population$municipality != "hamamatsu") {
  PLOT52_DISTRICT_OUTPUT_ORDER <- c(PLOT52_DISTRICT_OUTPUT_ORDER, setNames(1L, .population$geography$city))
}

plot52_ordered_area_folder <- function(area_name) {
  area_name <- as.character(area_name)
  no <- unname(PLOT52_DISTRICT_OUTPUT_ORDER[area_name])
  if (length(no) == 1 && !is.na(no)) {
    return(paste0(sprintf("%02d", as.integer(no)), "_", safe_file_name(area_name)))
  }
  safe_file_name(area_name)
}

plot52_sort_districts <- function(x) {
  x <- unique(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) return(character(0))
  ord <- unname(PLOT52_DISTRICT_OUTPUT_ORDER[x])
  ord[is.na(ord)] <- 9999L
  x[order(ord, x)]
}

plot52_manifest_available_districts <- function(mf, label_candidates) {
  rows <- manifest_rds(mf, label_candidates)
  if (nrow(rows) == 0 || !"export_district_name" %in% names(rows)) return(character(0))
  plot52_sort_districts(rows$export_district_name)
}

plot52_write_target_diagnostics <- function(path, target_districts, available41_ind, available41_age5, available42_ind, available42_age5) {
  all_areas <- plot52_sort_districts(unique(c(target_districts, available41_ind, available41_age5, available42_ind, available42_age5)))
  if (length(all_areas) == 0) {
    diag <- data.frame(stringsAsFactors = FALSE)
  } else {
    diag <- data.frame(
      area_name = all_areas,
      in_target = all_areas %in% target_districts,
      has_41_indicators = all_areas %in% available41_ind,
      has_41_age5 = all_areas %in% available41_age5,
      has_42_indicators = all_areas %in% available42_ind,
      has_42_age5 = all_areas %in% available42_age5,
      will_plot_indicator = all_areas %in% target_districts & all_areas %in% available41_ind & all_areas %in% available42_ind,
      will_plot_pyramid = all_areas %in% target_districts & all_areas %in% available41_age5 & all_areas %in% available42_age5,
      stringsAsFactors = FALSE
    )
  }
  write_csv_utf8(diag, path)
  diag
}

read_manifest <- function(run_dir) {
  p <- file.path(run_dir, "audit", "export_manifest.csv")
  if (!file.exists(p)) stop("export_manifest.csv が見つかりません: ", p, call. = FALSE)
  mf <- read.csv(p, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE)
  if (!"path" %in% names(mf)) {
    path_col <- intersect(c("file_path", "output_path", "full_path"), names(mf))[1]
    if (is.na(path_col)) stop("manifestに path 列がありません: ", p, call. = FALSE)
    mf$path <- mf[[path_col]]
  }
  mf$path <- norm_path(mf$path)
  mf
}

manifest_rds <- function(mf, label_candidates, export_districts = character(0), category = NULL, subcategory = NULL) {
  labs <- as.character(label_candidates)
  x <- mf[mf$file_type == "rds" & mf$export_file_label %in% labs, , drop = FALSE]
  if (nrow(x) == 0) {
    pattern <- paste(labs, collapse = "|")
    x <- mf[mf$file_type == "rds" & grepl(pattern, mf$export_file_label, ignore.case = TRUE), , drop = FALSE]
  }
  if (length(export_districts) > 0 && "export_district_name" %in% names(x)) {
    x <- x[x$export_district_name %in% export_districts, , drop = FALSE]
  }
  if (!is.null(category) && "output_category" %in% names(x)) x <- x[x$output_category %in% category, , drop = FALSE]
  if (!is.null(subcategory) && "output_subcategory" %in% names(x)) x <- x[x$output_subcategory %in% subcategory, , drop = FALSE]
  ord <- seq_len(nrow(x))
  if ("output_order_no" %in% names(x)) ord <- suppressWarnings(as.integer(x$output_order_no))
  x[order(ord, x$export_district_name %||% ""), , drop = FALSE]
}

read_rds_rows <- function(mf_rows) {
  if (nrow(mf_rows) == 0) return(data.frame(stringsAsFactors = FALSE))
  out <- vector("list", nrow(mf_rows))
  for (i in seq_len(nrow(mf_rows))) {
    p <- mf_rows$path[i]
    if (!file.exists(p)) stop("RDSが見つかりません: ", p, call. = FALSE)
    df <- readRDS(p)
    df$.__source_rds <- p
    if ("export_district_name" %in% names(mf_rows)) df$.__manifest_export_district_name <- mf_rows$export_district_name[i]
    if ("output_order_no" %in% names(mf_rows)) df$.__manifest_output_order_no <- suppressWarnings(as.integer(mf_rows$output_order_no[i]))
    out[[i]] <- df
  }
  dplyr::bind_rows(out)
}

plot52_col_or_default <- function(df, col, default = NA_character_) {
  if (col %in% names(df)) out <- df[[col]] else out <- rep(default, nrow(df))
  if (length(out) == 0 && nrow(df) > 0) out <- rep(default, nrow(df))
  out
}

plot52_first_available_col <- function(df, cols, default = NA_character_) {
  for (col in cols) if (col %in% names(df)) return(plot52_col_or_default(df, col, default))
  rep(default, nrow(df))
}

metric_specs <- function() {
  list(
    total_population = list(label = "総人口", y_label = "人口（人）", title_suffix = "総人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_0_4_population = list(label = "0〜4歳人口", y_label = "人口（人）", title_suffix = "0〜4歳人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_0_14_population = list(label = "0〜14歳人口", y_label = "人口（人）", title_suffix = "0〜14歳人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_15_64_population = list(label = "15〜64歳人口", y_label = "人口（人）", title_suffix = "15〜64歳人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_65_plus_population = list(label = "65歳以上人口", y_label = "人口（人）", title_suffix = "65歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_75_plus_population = list(label = "75歳以上人口", y_label = "人口（人）", title_suffix = "75歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_85_plus_population = list(label = "85歳以上人口", y_label = "人口（人）", title_suffix = "85歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_95_plus_population = list(label = "95歳以上人口", y_label = "人口（人）", title_suffix = "95歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    child_rate = list(label = "年少人口割合", y_label = "割合（%）", title_suffix = "年少人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    working_age_rate = list(label = "生産年齢人口割合", y_label = "割合（%）", title_suffix = "生産年齢人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    aging_rate = list(label = "高齢化率", y_label = "高齢化率（%）", title_suffix = "高齢化率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    late_stage_elderly_rate = list(label = "後期高齢化率", y_label = "後期高齢化率（%）", title_suffix = "後期高齢化率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    age_85_plus_rate = list(label = "85歳以上人口割合", y_label = "割合（%）", title_suffix = "85歳以上人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    age_95_plus_rate = list(label = "95歳以上人口割合", y_label = "割合（%）", title_suffix = "95歳以上人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    dependency_ratio = list(label = "従属人口比率", y_label = "比率（%）", title_suffix = "従属人口比率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    child_dependency_ratio = list(label = "年少従属人口比率", y_label = "比率（%）", title_suffix = "年少従属人口比率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    old_age_dependency_ratio = list(label = "老年従属人口比率", y_label = "比率（%）", title_suffix = "老年従属人口比率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    average_age = list(label = "平均年齢", y_label = "平均年齢（歳）", title_suffix = "平均年齢の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = FALSE, is_count = FALSE)
  )
}

method_label <- function(x) {
  dplyr::case_when(
    x == "weighted_recent" ~ "直近重視平均",
    x == "simple_mean" ~ "単純平均",
    TRUE ~ x
  )
}

scenario_label <- function(x) {
  dplyr::case_when(
    x == "high" ~ "高位推計",
    x == "mid"  ~ "中位推計",
    x == "low"  ~ "低位推計",
    TRUE ~ x
  )
}

plot52_short_metric <- function(x) {
  map <- c(
    total_population = "total",
    age_0_4_population = "p0004",
    age_0_14_population = "p0014",
    age_15_64_population = "p1564",
    age_65_plus_population = "p65",
    age_75_plus_population = "p75",
    age_85_plus_population = "p85",
    age_95_plus_population = "p95",
    child_rate = "childrate",
    working_age_rate = "workrate",
    aging_rate = "arate",
    late_stage_elderly_rate = "late",
    age_85_plus_rate = "r85",
    age_95_plus_rate = "r95",
    dependency_ratio = "dep",
    child_dependency_ratio = "depchild",
    old_age_dependency_ratio = "depold",
    average_age = "avgage",
    projection_pyramid = "pyr"
  )
  out <- unname(map[as.character(x)])
  ifelse(is.na(out) | !nzchar(out), safe_ascii(x), out)
}

plot52_short_plot_type <- function(x) ifelse(x == "layered_bar", "bar", ifelse(x == "line", "line", safe_ascii(x)))
plot52_short_method <- function(x) ifelse(x == "weighted_recent", "wr", ifelse(x == "simple_mean", "sm", safe_ascii(x)))
plot52_short_value_mode <- function(x) ifelse(x == "percent", "pct", ifelse(x == "count", "cnt", safe_ascii(x)))

# =========================
# データ整形
# =========================

build_observed_indicator_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  if (!"yyyy_mm" %in% names(d)) stop("41工程 population_indicators RDS に yyyy_mm 列がありません。", call. = FALSE)
  d$yyyy_mm <- as.character(d$yyyy_mm)
  d$sex <- as.character(plot52_col_or_default(d, "sex", "total"))
  d$area_role <- as.character(plot52_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(plot52_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d <- d[d$sex == "total", , drop = FALSE]
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$yyyy_mm %in% PLOT52_OBSERVED_YYYY_MM, , drop = FALSE]
  d$year <- substr(d$yyyy_mm, 1, 4)
  d$method <- NA_character_
  d$scenario <- "observed"
  d
}

build_projected_indicator_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  if (!"yyyy_mm" %in% names(d)) stop("42工程 projection_indicators RDS に yyyy_mm 列がありません。", call. = FALSE)
  d$yyyy_mm <- as.character(d$yyyy_mm)
  d$sex <- as.character(plot52_col_or_default(d, "sex", "total"))
  d$area_role <- as.character(plot52_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(plot52_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$method <- as.character(plot52_col_or_default(d, "method", NA_character_))
  d$scenario <- as.character(plot52_col_or_default(d, "scenario", NA_character_))
  d <- d[d$sex == "total", , drop = FALSE]
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$yyyy_mm %in% PLOT52_PROJECTED_YYYY_MM, , drop = FALSE]
  if (length(PLOT52_TARGET_METHODS) > 0) d <- d[d$method %in% PLOT52_TARGET_METHODS, , drop = FALSE]
  d$year <- substr(d$yyyy_mm, 1, 4)
  d
}

build_age5_indicator_additions <- function(age5_df, source_kind = "observed") {
  if (nrow(age5_df) == 0) return(data.frame(stringsAsFactors = FALSE))
  d <- age5_df
  d$yyyy_mm <- as.character(plot52_col_or_default(d, "yyyy_mm", NA_character_))
  d$sex <- as.character(plot52_col_or_default(d, "sex", "total"))
  d$area_role <- as.character(plot52_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(plot52_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$age5_min <- suppressWarnings(as.integer(plot52_col_or_default(d, "age5_min", NA_integer_)))
  d$population <- suppressWarnings(as.numeric(plot52_col_or_default(d, "population", NA_real_)))
  d <- d[d$area_role == "district_total", , drop = FALSE]

  if (identical(source_kind, "projected")) {
    d$method <- as.character(plot52_col_or_default(d, "method", NA_character_))
    d$scenario <- as.character(plot52_col_or_default(d, "scenario", NA_character_))
    d <- d[d$yyyy_mm %in% PLOT52_PROJECTED_YYYY_MM, , drop = FALSE]
    d <- d[d$method %in% PLOT52_TARGET_METHODS, , drop = FALSE]
    group_cols <- c("export_district_name", "yyyy_mm", "method", "scenario")
  } else {
    d <- d[d$yyyy_mm %in% unique(c(PLOT52_OBSERVED_YYYY_MM, PLOT52_PYRAMID_OBSERVED_YYYY_MM, PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM)), , drop = FALSE]
    group_cols <- c("export_district_name", "yyyy_mm")
  }

  if (nrow(d) == 0) return(data.frame(stringsAsFactors = FALSE))

  # 42工程の projection_age5 は、runや設定によって sex=total 行を持たない場合がある。
  # その場合でも 0〜4歳人口などを落とさないよう、5歳階級ごとに
  # total行があれば total を優先、無ければ male + female で男女計を作る。
  age_group_cols <- c(group_cols, "age5_min")
  d_age <- d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(age_group_cols))) |>
    dplyr::summarise(
      population = {
        sx <- as.character(sex)
        pop <- suppressWarnings(as.numeric(population))
        if (any(sx == "total", na.rm = TRUE)) {
          sum(pop[sx == "total"], na.rm = TRUE)
        } else {
          sum(pop[sx %in% c("male", "female")], na.rm = TRUE)
        }
      },
      .groups = "drop"
    )

  out <- d_age |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
    dplyr::summarise(
      total_population_from_age5 = sum(population, na.rm = TRUE),
      age_0_4_population_from_age5 = sum(dplyr::if_else(age5_min == 0L, population, 0), na.rm = TRUE),
      age_0_14_population_from_age5 = sum(dplyr::if_else(age5_min >= 0L & age5_min <= 10L, population, 0), na.rm = TRUE),
      age_15_64_population_from_age5 = sum(dplyr::if_else(age5_min >= 15L & age5_min <= 60L, population, 0), na.rm = TRUE),
      age_65_plus_population_from_age5 = sum(dplyr::if_else(age5_min >= 65L, population, 0), na.rm = TRUE),
      age_75_plus_population_from_age5 = sum(dplyr::if_else(age5_min >= 75L, population, 0), na.rm = TRUE),
      age_85_plus_population_from_age5 = sum(dplyr::if_else(age5_min >= 85L, population, 0), na.rm = TRUE),
      age_95_plus_population_from_age5 = sum(dplyr::if_else(age5_min >= 95L, population, 0), na.rm = TRUE),
      .groups = "drop"
    )
  out
}

fill_numeric_from <- function(df, target, source) {
  if (!source %in% names(df)) return(df)
  if (!target %in% names(df)) df[[target]] <- NA_real_
  a <- suppressWarnings(as.numeric(df[[target]]))
  b <- suppressWarnings(as.numeric(df[[source]]))
  idx <- is.na(a) & !is.na(b)
  a[idx] <- b[idx]
  df[[target]] <- a
  df
}

augment_indicators_with_age5 <- function(ind_df, age5_additions, source_kind = "observed") {
  if (nrow(ind_df) == 0 || nrow(age5_additions) == 0) return(ind_df)
  by_cols <- if (identical(source_kind, "projected")) c("export_district_name", "yyyy_mm", "method", "scenario") else c("export_district_name", "yyyy_mm")
  out <- dplyr::left_join(ind_df, age5_additions, by = by_cols)

  # population_indicators に列があればそちらを優先し、無い/NAなら age5 由来で補完する。
  out <- fill_numeric_from(out, "total_population", "total_population_from_age5")
  out <- fill_numeric_from(out, "age_0_4_population", "age_0_4_population_from_age5")
  out <- fill_numeric_from(out, "age_0_14_population", "age_0_14_population_from_age5")
  out <- fill_numeric_from(out, "age_15_64_population", "age_15_64_population_from_age5")
  out <- fill_numeric_from(out, "age_65_plus_population", "age_65_plus_population_from_age5")
  out <- fill_numeric_from(out, "age_75_plus_population", "age_75_plus_population_from_age5")
  out <- fill_numeric_from(out, "age_85_plus_population", "age_85_plus_population_from_age5")
  out <- fill_numeric_from(out, "age_95_plus_population", "age_95_plus_population_from_age5")

  # 割合系を補完・再計算。既存列があっても、age5由来列がある場合は整合性重視で計算できるものを埋める。
  for (col in c("total_population", "age_0_14_population", "age_15_64_population", "age_65_plus_population", "age_75_plus_population", "age_85_plus_population", "age_95_plus_population")) {
    if (!col %in% names(out)) out[[col]] <- NA_real_
    out[[col]] <- suppressWarnings(as.numeric(out[[col]]))
  }
  total <- out$total_population
  denom_work <- out$age_15_64_population

  if (!"child_rate" %in% names(out)) out$child_rate <- NA_real_
  if (!"working_age_rate" %in% names(out)) out$working_age_rate <- NA_real_
  if (!"aging_rate" %in% names(out)) out$aging_rate <- NA_real_
  if (!"late_stage_elderly_rate" %in% names(out)) out$late_stage_elderly_rate <- NA_real_
  if (!"age_85_plus_rate" %in% names(out)) out$age_85_plus_rate <- NA_real_
  if (!"age_95_plus_rate" %in% names(out)) out$age_95_plus_rate <- NA_real_
  if (!"dependency_ratio" %in% names(out)) out$dependency_ratio <- NA_real_
  if (!"child_dependency_ratio" %in% names(out)) out$child_dependency_ratio <- NA_real_
  if (!"old_age_dependency_ratio" %in% names(out)) out$old_age_dependency_ratio <- NA_real_

  ok_total <- is.finite(total) & total > 0
  out$child_rate[ok_total] <- out$age_0_14_population[ok_total] / total[ok_total] * 100
  out$working_age_rate[ok_total] <- out$age_15_64_population[ok_total] / total[ok_total] * 100
  out$aging_rate[ok_total] <- out$age_65_plus_population[ok_total] / total[ok_total] * 100
  out$late_stage_elderly_rate[ok_total] <- out$age_75_plus_population[ok_total] / total[ok_total] * 100
  out$age_85_plus_rate[ok_total] <- out$age_85_plus_population[ok_total] / total[ok_total] * 100
  out$age_95_plus_rate[ok_total] <- out$age_95_plus_population[ok_total] / total[ok_total] * 100

  ok_work <- is.finite(denom_work) & denom_work > 0
  out$dependency_ratio[ok_work] <- (out$age_0_14_population[ok_work] + out$age_65_plus_population[ok_work]) / denom_work[ok_work] * 100
  out$child_dependency_ratio[ok_work] <- out$age_0_14_population[ok_work] / denom_work[ok_work] * 100
  out$old_age_dependency_ratio[ok_work] <- out$age_65_plus_population[ok_work] / denom_work[ok_work] * 100

  drop_cols <- grep("_from_age5$", names(out), value = TRUE)
  if (length(drop_cols) > 0) out <- out[, setdiff(names(out), drop_cols), drop = FALSE]
  out
}

build_projected_age5_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  d$yyyy_mm <- as.character(plot52_col_or_default(d, "yyyy_mm", NA_character_))
  d$sex <- as.character(plot52_col_or_default(d, "sex", NA_character_))
  d$area_role <- as.character(plot52_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(plot52_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$method <- as.character(plot52_col_or_default(d, "method", NA_character_))
  d$scenario <- as.character(plot52_col_or_default(d, "scenario", NA_character_))
  d$age5_min <- suppressWarnings(as.integer(plot52_col_or_default(d, "age5_min", NA_integer_)))
  d$age5_label <- as.character(plot52_col_or_default(d, "age5_label", NA_character_))
  d$population <- suppressWarnings(as.numeric(plot52_col_or_default(d, "population", NA_real_)))
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$yyyy_mm %in% PLOT52_PYRAMID_PROJECTED_YYYY_MM, , drop = FALSE]
  d <- d[d$method %in% PLOT52_PYRAMID_METHODS, , drop = FALSE]
  d <- d[d$scenario %in% PLOT52_PYRAMID_SCENARIOS, , drop = FALSE]
  d
}

build_observed_age5_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  d$yyyy_mm <- as.character(plot52_col_or_default(d, "yyyy_mm", NA_character_))
  d$sex <- as.character(plot52_col_or_default(d, "sex", NA_character_))
  d$area_role <- as.character(plot52_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(plot52_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$age5_min <- suppressWarnings(as.integer(plot52_col_or_default(d, "age5_min", NA_integer_)))
  d$age5_label <- as.character(plot52_col_or_default(d, "age5_label", NA_character_))
  d$population <- suppressWarnings(as.numeric(plot52_col_or_default(d, "population", NA_real_)))
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$yyyy_mm %in% unique(c(PLOT52_PYRAMID_OBSERVED_YYYY_MM, PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM)), , drop = FALSE]
  d
}

# =========================
# テーマ・描画補助
# =========================

plot52_pyramid_cfg <- list(
  width_in = 5.0,
  height_in = 5.2,
  age_groups = c("0~4", "5~9", "10~14", "15~19", "20~24", "25~29", "30~34", "35~39", "40~44", "45~49", "50~54", "55~59", "60~64", "65~69", "70~74", "75~79", "80~84", "85~89", "90~94", "95~"),
  male_colors = c(rep("#00A0CD", 3), rep("#71C7D5", 10), rep("#00A0CD", 10)),
  female_colors = c(rep("#EE86A7", 3), rep("#F6BBC6", 10), rep("#EE86A7", 10)),
  percent_axis = seq(0, 5, length.out = 6),
  cstep = 1,
  clab = "Age (years)",
  llab = "Male",
  rlab = "Female",
  font_family = "Meiryo",
  pdf_family = "Japan1GothicBBB",
  draw = list(cex_main = 1.5, cex_lab = 0.5, cex_axis = 0.5, cex = 0.5, lwd = 10),
  par = list(single_mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1, oma = c(0, 0, 0, 0), xpd = NA)
)

plot52_theme <- function() {
  ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = "#CCCCCC"),
    panel.grid.major = ggplot2::element_line(linewidth = 0.20, colour = "white"),
    panel.grid.minor = ggplot2::element_line(linewidth = 0.13, colour = "white"),
    plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
    plot.margin = ggplot2::margin(t = 42, r = 22, b = 10, l = 12, unit = "pt"),
    plot.title = ggplot2::element_text(size = 16, hjust = 0.5, face = "plain"),
    plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5),
    axis.title = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5, size = 11, color = "#000000"),
    axis.text.y = ggplot2::element_text(size = 10, color = "#000000"),
    axis.ticks = ggplot2::element_line(linewidth = 0.30, colour = "#000000"),
    axis.ticks.length = grid::unit(1.0, "mm"),
    legend.position = "bottom",
    legend.title = ggplot2::element_blank(),
    legend.text = ggplot2::element_text(size = 10)
  )
}

plot52_normalize_png_backgrounds <- function(x) {
  x <- unique(tolower(trimws(as.character(x))))
  x <- x[nzchar(x) & !is.na(x)]
  x <- dplyr::case_when(
    x %in% c("white", "w", "opaque") ~ "white",
    x %in% c("transparent", "trans", "clear", "alpha") ~ "transparent",
    TRUE ~ x
  )
  bad <- setdiff(x, c("white", "transparent"))
  if (length(bad) > 0) stop("PLOT52_PNG_BACKGROUNDS は white / transparent のみ指定できます: ", paste(bad, collapse = ", "), call. = FALSE)
  if (length(x) == 0) x <- "white"
  x
}

plot52_png_suffix <- function(bg) {
  if (identical(bg, "white")) return(as.character(PLOT52_PNG_WHITE_SUFFIX))
  if (identical(bg, "transparent")) return(as.character(PLOT52_PNG_TRANSPARENT_SUFFIX))
  paste0("_", safe_ascii(bg))
}

plot52_png_device_bg <- function(bg) {
  if (identical(bg, "transparent")) "transparent" else "white"
}

plot52_apply_png_background <- function(plot_obj, bg) {
  if (identical(bg, "transparent")) {
    plot_obj + ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.box.background = ggplot2::element_rect(fill = "transparent", colour = NA)
    )
  } else {
    plot_obj + ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.box.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
  }
}

PLOT52_PNG_BACKGROUNDS <- plot52_normalize_png_backgrounds(PLOT52_PNG_BACKGROUNDS)

plot52_axis_top <- function(values, n = 9L) {
  values <- suppressWarnings(as.numeric(values))
  values <- values[is.finite(values)]
  if (length(values) == 0) return(1)
  mx <- max(values, na.rm = TRUE)
  if (!is.finite(mx) || mx <= 0) mx <- 1
  br <- pretty(c(0, mx), n = n)
  top <- max(br, na.rm = TRUE)
  if (!is.finite(top) || top <= 0) top <- mx
  top
}

plot52_value_label_text <- function(value, spec) {
  value <- suppressWarnings(as.numeric(value))
  if (isTRUE(spec$is_count %||% FALSE)) return(paste0(scales::comma(round(value, 0), accuracy = 1), "人"))
  if (isTRUE(spec$is_percent %||% FALSE)) return(paste0(formatC(value, format = "f", digits = spec$digits %||% 1, big.mark = ","), "%"))
  if (identical(spec$label %||% "", "平均年齢")) return(paste0(formatC(value, format = "f", digits = spec$digits %||% 1, big.mark = ","), "歳"))
  spec$formatter(value)
}

plot52_add_value_labels <- function(p, label_df, x_col, axis_top, spec, y_col = "value") {
  mode <- plot52_normalize_value_label_mode(PLOT52_VALUE_LABEL_MODE)
  if (identical(mode, "none")) return(p)
  if (is.null(label_df) || nrow(label_df) == 0 || !x_col %in% names(label_df) || !y_col %in% names(label_df)) return(p)

  label_df$value_label <- plot52_value_label_text(label_df$value, spec)

  if (identical(mode, "fixed")) {
    label_df$value_label_y <- axis_top * suppressWarnings(as.numeric(PLOT52_VALUE_LABEL_FIXED_Y_RATIO %||% 1.075))
    return(
      p + ggplot2::geom_text(
        data = label_df,
        ggplot2::aes(x = .data[[x_col]], y = value_label_y, label = value_label),
        inherit.aes = FALSE,
        size = PLOT52_VALUE_LABEL_SIZE %||% 2.7,
        angle = PLOT52_VALUE_LABEL_ANGLE %||% 45,
        hjust = PLOT52_VALUE_LABEL_HJUST %||% 0,
        vjust = PLOT52_VALUE_LABEL_VJUST %||% 0,
        check_overlap = isTRUE(PLOT52_VALUE_LABEL_CHECK_OVERLAP %||% FALSE),
        color = "#222222"
      )
    )
  }

  label_df[[y_col]] <- suppressWarnings(as.numeric(label_df[[y_col]]))
  nudge_y <- axis_top * suppressWarnings(as.numeric(PLOT52_VALUE_LABEL_AUTO_NUDGE_Y_RATIO %||% 0.03))
  p + ggrepel::geom_text_repel(
    data = label_df,
    ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]], label = value_label),
    inherit.aes = FALSE,
    size = PLOT52_VALUE_LABEL_SIZE %||% 2.7,
    angle = PLOT52_VALUE_LABEL_AUTO_ANGLE %||% 0,
    direction = PLOT52_VALUE_LABEL_AUTO_DIRECTION %||% "y",
    nudge_y = nudge_y,
    box.padding = PLOT52_VALUE_LABEL_AUTO_BOX_PADDING %||% 0.22,
    point.padding = PLOT52_VALUE_LABEL_AUTO_POINT_PADDING %||% 0.18,
    segment.size = PLOT52_VALUE_LABEL_AUTO_SEGMENT_SIZE %||% 0.20,
    min.segment.length = PLOT52_VALUE_LABEL_AUTO_MIN_SEGMENT_LENGTH %||% 0,
    force = PLOT52_VALUE_LABEL_AUTO_FORCE %||% 0.80,
    max.overlaps = PLOT52_VALUE_LABEL_AUTO_MAX_OVERLAPS %||% Inf,
    seed = PLOT52_VALUE_LABEL_AUTO_SEED %||% 52,
    color = "#222222",
    show.legend = FALSE
  )
}

plot52_bar_width_for <- function(scenario) {
  if (isTRUE(PLOT52_LAYERED_BAR_EQUAL_WIDTH)) return(PLOT52_BAR_WIDTH_EQUAL)
  unname(PLOT52_BAR_WIDTH[scenario])
}
plot52_bar_alpha_for <- function(scenario) {
  if (!isTRUE(PLOT52_LAYERED_BAR_USE_ALPHA)) return(1)
  unname(PLOT52_BAR_ALPHA[scenario])
}

extract_metric_df <- function(obs_df, proj_df, metric, area_name, method) {
  obs <- obs_df[obs_df$export_district_name == area_name, , drop = FALSE]
  if (nrow(obs) == 0) return(NULL)
  if (!metric %in% names(obs)) obs[[metric]] <- NA_real_
  obs$value <- suppressWarnings(as.numeric(obs[[metric]]))
  obs <- obs[, c("yyyy_mm", "year", "export_district_name", "value"), drop = FALSE]
  obs$source <- "observed"
  obs$method <- method
  obs$scenario <- "observed"

  proj <- proj_df[proj_df$export_district_name == area_name & proj_df$method == method, , drop = FALSE]
  if (nrow(proj) == 0) return(NULL)
  if (!metric %in% names(proj)) proj[[metric]] <- NA_real_
  proj$value <- suppressWarnings(as.numeric(proj[[metric]]))
  proj <- proj[, c("yyyy_mm", "year", "export_district_name", "method", "scenario", "value"), drop = FALSE]
  proj$source <- "projected"

  all_years <- c(PLOT52_OBSERVED_YYYY_MM, PLOT52_PROJECTED_YYYY_MM)
  out <- dplyr::bind_rows(obs, proj)
  out$year_factor <- factor(substr(out$yyyy_mm, 1, 4), levels = substr(all_years, 1, 4), ordered = TRUE)
  out <- out[!is.na(out$value), , drop = FALSE]
  if (nrow(out) == 0) return(NULL)
  out
}

make_projection_line_data <- function(metric_df) {
  obs <- metric_df[metric_df$source == "observed", , drop = FALSE]
  proj <- metric_df[metric_df$source == "projected", , drop = FALSE]
  if (isTRUE(PLOT52_CONNECT_FROM_OBSERVED) && nrow(obs) > 0 && nrow(proj) > 0) {
    obs_anchor <- obs[order(obs$yyyy_mm, decreasing = TRUE), , drop = FALSE][1, c("yyyy_mm", "year", "export_district_name", "method", "value"), drop = FALSE]
    scen <- sort(unique(proj$scenario))
    add <- lapply(scen, function(sc) {
      x <- obs_anchor
      x$scenario <- sc
      x$source <- "projected_anchor"
      x$year_factor <- factor(substr(x$yyyy_mm, 1, 4), levels = levels(metric_df$year_factor), ordered = TRUE)
      x
    })
    proj <- dplyr::bind_rows(dplyr::bind_rows(add), proj)
  }
  list(observed = obs, projected = proj)
}

plot_metric_line <- function(metric_df, area_name, method, spec) {
  x <- make_projection_line_data(metric_df)
  obs <- x$observed
  proj <- x$projected

  p <- ggplot2::ggplot() +
    ggplot2::geom_line(data = obs, ggplot2::aes(x = year_factor, y = value, group = 1), linewidth = 1.1, color = PLOT52_OBSERVED_COLOR) +
    ggplot2::geom_point(data = obs, ggplot2::aes(x = year_factor, y = value), size = 2.8, color = PLOT52_OBSERVED_COLOR)

  if (nrow(proj) > 0) {
    proj$scenario <- factor(proj$scenario, levels = c("high", "mid", "low"))
    p <- p +
      ggplot2::geom_line(data = proj, ggplot2::aes(x = factor(substr(yyyy_mm,1,4), levels = levels(metric_df$year_factor), ordered = TRUE), y = value, color = scenario, group = scenario), linewidth = 1.1) +
      ggplot2::geom_point(data = proj[proj$source == "projected", , drop = FALSE], ggplot2::aes(x = factor(substr(yyyy_mm,1,4), levels = levels(metric_df$year_factor), ordered = TRUE), y = value, color = scenario), size = 2.6)
  }

  sep_year <- max(suppressWarnings(as.integer(substr(obs$yyyy_mm, 1, 4))), na.rm = TRUE)
  vline_x <- which(levels(metric_df$year_factor) == as.character(sep_year)) + 0.5
  if (!is.finite(vline_x) || length(vline_x) == 0) vline_x <- NA_real_

  axis_top <- plot52_axis_top(metric_df$value, n = 9L)

  p <- p +
    { if (!is.na(vline_x)) ggplot2::geom_vline(xintercept = vline_x, linetype = "dashed", linewidth = 0.35, color = "#666666") } +
    ggplot2::scale_color_manual(values = PLOT52_SCENARIO_COLORS, breaks = c("high", "mid", "low"), labels = scenario_label(c("high", "mid", "low"))) +
    ggplot2::scale_y_continuous(breaks = pretty(c(0, axis_top), n = 9), labels = spec$formatter, expand = ggplot2::expansion(mult = c(0.04, 0.04))) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    ggplot2::labs(title = paste0(area_name, "：", spec$title_suffix, "（", method_label(method), "）"), subtitle = "観測値: 2010・2015・2020・2025 / 推計値: 2030〜2050") +
    plot52_theme()

  # 低位・中位・高位をすべて数値化すると同一年で重なるため、推計値は代表として中位推計だけを外出し表示する。
  lab <- metric_df[metric_df$source == "observed" | (metric_df$source == "projected" & metric_df$scenario == PLOT52_VALUE_LABEL_PROJECTED_SCENARIO), , drop = FALSE]
  p <- plot52_add_value_labels(p, lab, "year_factor", axis_top, spec, y_col = "value")
  p
}

plot_metric_layered_bar <- function(metric_df, area_name, method, spec) {
  obs <- metric_df[metric_df$source == "observed", , drop = FALSE]
  proj <- metric_df[metric_df$source == "projected", , drop = FALSE]
  proj$scenario <- factor(proj$scenario, levels = c("high", "mid", "low"))
  x_levels <- levels(metric_df$year_factor)
  obs$xf <- factor(obs$year, levels = x_levels, ordered = TRUE)
  proj$xf <- factor(proj$year, levels = x_levels, ordered = TRUE)

  p <- ggplot2::ggplot()
  if (nrow(obs) > 0) {
    p <- p + ggplot2::geom_col(data = obs, ggplot2::aes(x = xf, y = value, fill = "observed"), width = 0.56, color = "#333333", linewidth = 0.22, alpha = 0.85)
  }
  if (nrow(proj) > 0) {
    for (sc in c("high", "mid", "low")) {
      dd <- proj[proj$scenario == sc, , drop = FALSE]
      if (nrow(dd) == 0) next
      p <- p + ggplot2::geom_col(data = dd, ggplot2::aes(x = xf, y = value, fill = scenario), width = plot52_bar_width_for(sc), color = unname(PLOT52_SCENARIO_COLORS[sc]), linewidth = 0.25, alpha = plot52_bar_alpha_for(sc))
    }
  }

  fill_values <- c(observed = "#7F7F7F", high = PLOT52_SCENARIO_COLORS[["high"]], mid = PLOT52_SCENARIO_COLORS[["mid"]], low = PLOT52_SCENARIO_COLORS[["low"]])
  fill_labels <- c(observed = "観測値", high = "高位推計", mid = "中位推計", low = "低位推計")
  axis_top <- plot52_axis_top(metric_df$value, n = 9L)

  p <- p +
    ggplot2::scale_fill_manual(values = fill_values, breaks = c("observed", "high", "mid", "low"), labels = fill_labels) +
    ggplot2::scale_y_continuous(breaks = pretty(c(0, axis_top), n = 9), labels = spec$formatter, expand = ggplot2::expansion(mult = c(0.04, 0.04))) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::coord_cartesian(ylim = c(0, axis_top), clip = "off") +
    ggplot2::labs(title = paste0(area_name, "：", spec$title_suffix, "（", method_label(method), "・重ね棒）"), subtitle = "観測値は灰色。推計値は high→mid→low の順で後ろから重ねて表示。") +
    plot52_theme()

  label_obs <- obs
  label_proj <- proj[proj$scenario == PLOT52_VALUE_LABEL_PROJECTED_SCENARIO, , drop = FALSE]
  label_df <- dplyr::bind_rows(label_obs, label_proj)
  p <- plot52_add_value_labels(p, label_df, "xf", axis_top, spec, y_col = "value")
  p
}

# =========================
# ピラミッド
# =========================

plot52_count_axis_by_area <- function(observed_age5_df, target_areas) {
  d <- observed_age5_df
  d <- d[d$yyyy_mm == PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM & d$sex %in% c("male", "female") & d$export_district_name %in% target_areas, , drop = FALSE]
  if (nrow(d) == 0) return(stats::setNames(rep(list(pretty(c(0, 1), n = 5)), length(target_areas)), target_areas))
  res <- lapply(target_areas, function(area) {
    one <- d[d$export_district_name == area, , drop = FALSE]
    mx <- max(suppressWarnings(as.numeric(one$population)), na.rm = TRUE)
    if (!is.finite(mx) || mx <= 0) mx <- 1
    br <- pretty(c(0, mx), n = 5)
    br[br >= 0]
  })
  names(res) <- target_areas
  res
}

plot52_prepare_pyramid_row <- function(age5_df, area_name, yyyy_mm, value_mode = "percent", method = NA_character_, scenario = NA_character_, source_kind = "observed", count_axis = NULL) {
  d <- age5_df[age5_df$export_district_name == area_name & age5_df$yyyy_mm == yyyy_mm & age5_df$sex %in% c("male", "female", "total"), , drop = FALSE]
  if (identical(source_kind, "projected")) {
    d <- d[d$method == method & d$scenario == scenario, , drop = FALSE]
  }
  if (nrow(d) == 0) return(NULL)
  d$age5_min <- suppressWarnings(as.integer(d$age5_min))
  d$population <- suppressWarnings(as.numeric(d$population))
  male <- d[d$sex == "male", , drop = FALSE]
  female <- d[d$sex == "female", , drop = FALSE]
  total <- d[d$sex == "total", , drop = FALSE]
  if (nrow(male) == 0 || nrow(female) == 0) return(NULL)

  age_order <- c(0, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95)
  male_vec <- setNames(male$population, male$age5_min)
  female_vec <- setNames(female$population, female$age5_min)
  total_vec <- setNames(total$population, total$age5_min)
  m <- as.numeric(male_vec[as.character(age_order)])
  f <- as.numeric(female_vec[as.character(age_order)])
  t <- as.numeric(total_vec[as.character(age_order)])
  total_population <- sum(t, na.rm = TRUE)
  if (!is.finite(total_population) || total_population <= 0) total_population <- sum(m, na.rm = TRUE) + sum(f, na.rm = TRUE)
  if (!is.finite(total_population) || total_population <= 0) return(NULL)

  if (identical(value_mode, "percent")) {
    left <- m / total_population * 100
    right <- f / total_population * 100
    axis <- seq(0, PLOT52_PYRAMID_PERCENT_X_LIMIT, length.out = PLOT52_PYRAMID_PERCENT_X_LIMIT + 1)
  } else {
    left <- m
    right <- f
    axis <- count_axis %||% pretty(c(0, max(c(left, right), na.rm = TRUE)), n = 5)
  }
  title_tail <- if (identical(source_kind, "projected")) paste0(method_label(method), " ", scenario_label(scenario)) else "観測値"
  list(title = paste0(area_name, " ", yyyy_mm, " ", title_tail), yyyy_mm = yyyy_mm, value_mode = value_mode, left = left, right = right, axis = axis)
}

plot52_setup_pyramid_page <- function(cfg) {
  graphics::par(mfrow = cfg$par$single_mfrow, mar = cfg$par$mar, oma = cfg$par$oma, xpd = cfg$par$xpd, family = cfg$font_family, cex.main = cfg$draw$cex_main, cex.lab = cfg$draw$cex_lab, cex.axis = cfg$draw$cex_axis, cex = cfg$draw$cex)
  invisible(TRUE)
}

plot52_draw_pyramid <- function(row, cfg) {
  pyramid::pyramids(Left = row$left, Right = row$right, Lcol = cfg$male_colors, Rcol = cfg$female_colors, Center = cfg$age_groups, Laxis = row$axis, Clab = cfg$clab, Llab = cfg$llab, Rlab = cfg$rlab, Cstep = cfg$cstep, main = row$title, lwd = cfg$draw$lwd)
}

plot52_open_pyramid_pdf_device <- function(pdf_path, cfg) {
  opened <- FALSE
  if (isTRUE(capabilities("cairo"))) {
    opened <- tryCatch({ grDevices::cairo_pdf(filename = pdf_path, width = cfg$width_in, height = cfg$height_in, family = cfg$font_family, onefile = TRUE); TRUE }, error = function(e) FALSE)
  }
  if (!isTRUE(opened)) grDevices::pdf(file = pdf_path, width = cfg$width_in, height = cfg$height_in, family = cfg$pdf_family, onefile = TRUE, paper = "special")
  invisible(TRUE)
}

plot52_export_pyramid <- function(row, output_base_noext, formats, cfg) {
  manifest <- vector("list", length(formats) * max(1L, length(PLOT52_PNG_BACKGROUNDS))); n <- 0L
  for (fmt in formats) {
    if (fmt == "png") {
      for (png_bg in PLOT52_PNG_BACKGROUNDS) {
        path <- paste0(output_base_noext, plot52_png_suffix(png_bg), ".png"); mkdir_p(dirname(path))
        grDevices::png(filename = path, width = cfg$width_in, height = cfg$height_in, units = "in", res = PLOT52_PNG_DPI, bg = plot52_png_device_bg(png_bg))
        plot52_setup_pyramid_page(cfg)
        if (identical(png_bg, "transparent")) graphics::par(bg = "transparent")
        plot52_draw_pyramid(row, cfg)
        grDevices::dev.off()
        n <- n + 1L
        manifest[[n]] <- data.frame(file_type = "png", png_background = png_bg, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
      }
    } else {
      path <- paste0(output_base_noext, ".", fmt); mkdir_p(dirname(path))
      if (fmt == "pdf") {
        plot52_open_pyramid_pdf_device(path, cfg); plot52_setup_pyramid_page(cfg); plot52_draw_pyramid(row, cfg); grDevices::dev.off()
      } else if (fmt == "svg") {
        svglite::svglite(file = path, width = cfg$width_in, height = cfg$height_in, bg = "white"); plot52_setup_pyramid_page(cfg); plot52_draw_pyramid(row, cfg); grDevices::dev.off()
      } else stop("未知の出力format: ", fmt, call. = FALSE)
      n <- n + 1L
      manifest[[n]] <- data.frame(file_type = fmt, png_background = NA_character_, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
    }
  }
  dplyr::bind_rows(manifest[seq_len(n)])
}

# =========================
# 出力
# =========================

plot52_write_pdf_fallback <- function(plot_obj, path, width, height) {
  ok <- FALSE; err1 <- NULL
  if (isTRUE(capabilities("cairo"))) {
    ok <- tryCatch({ grDevices::cairo_pdf(filename = path, width = width, height = height, onefile = TRUE); print(plot_obj); grDevices::dev.off(); TRUE }, error = function(e) { err1 <<- conditionMessage(e); try(grDevices::dev.off(), silent = TRUE); FALSE })
  }
  if (!isTRUE(ok)) {
    tryCatch({ grDevices::pdf(file = path, width = width, height = height, onefile = TRUE, paper = "special", family = "Japan1GothicBBB"); print(plot_obj); grDevices::dev.off(); TRUE }, error = function(e) { try(grDevices::dev.off(), silent = TRUE); stop(paste0("PDF出力に失敗しました: ", path, "\n cairo_pdf error: ", err1 %||% "", "\n pdf error: ", conditionMessage(e)), call. = FALSE) })
  }
  invisible(TRUE)
}

save_plot_files <- function(plot_obj, output_base_noext, formats) {
  manifest <- vector("list", length(formats) * max(1L, length(PLOT52_PNG_BACKGROUNDS))); n <- 0L
  for (fmt in formats) {
    if (fmt == "png") {
      for (png_bg in PLOT52_PNG_BACKGROUNDS) {
        path <- paste0(output_base_noext, plot52_png_suffix(png_bg), ".png"); mkdir_p(dirname(path))
        plot_for_png <- plot52_apply_png_background(plot_obj, png_bg)
        ggplot2::ggsave(
          filename = path,
          plot = plot_for_png,
          width = PLOT52_WIDTH_IN,
          height = PLOT52_HEIGHT_IN,
          dpi = PLOT52_PNG_DPI,
          units = "in",
          bg = plot52_png_device_bg(png_bg)
        )
        n <- n + 1L
        manifest[[n]] <- data.frame(file_type = "png", png_background = png_bg, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
      }
    } else {
      path <- paste0(output_base_noext, ".", fmt); mkdir_p(dirname(path))
      if (fmt == "pdf") {
        plot52_write_pdf_fallback(plot_obj, path, PLOT52_WIDTH_IN, PLOT52_HEIGHT_IN)
      } else if (fmt == "svg") {
        ggplot2::ggsave(filename = path, plot = plot_obj, width = PLOT52_WIDTH_IN, height = PLOT52_HEIGHT_IN, units = "in", device = svglite::svglite, bg = "white")
      } else stop("未知の出力format: ", fmt, call. = FALSE)
      n <- n + 1L
      manifest[[n]] <- data.frame(file_type = fmt, png_background = NA_character_, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
    }
  }
  dplyr::bind_rows(manifest[seq_len(n)])
}

# =========================
# メイン処理
# =========================

PROJECT_ROOT <- if (is.null(PROJECT_ROOT)) .population$workspace else resolve_project_root(PROJECT_ROOT)
RUN_ID <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
RUN_ROOT <- .population$figure_path("52_projection_plots_from_41_42_rds", RUN_ID)
mkdir_p(RUN_ROOT)

console_box("52工程 観測値＋将来推計図表の作成を開始", c(
  paste0("PROJECT_ROOT: ", PROJECT_ROOT),
  paste0("RUN_ROOT: ", RUN_ROOT),
  paste0("PLOT52_TARGET_DISTRICTS: ", paste(PLOT52_TARGET_DISTRICTS, collapse = ", ")),
  paste0("observed: ", paste(PLOT52_OBSERVED_YYYY_MM, collapse = ", ")),
  paste0("projected: ", paste(PLOT52_PROJECTED_YYYY_MM, collapse = ", "))
), status = "info")

root41 <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")
root42 <- file.path(PROJECT_ROOT, "data", "exports", "42_projection_area_csv_rds")
run41 <- INPUT_41_RUN_DIR %||% latest_run_dir(root41, file.path("audit", "export_manifest.csv"))
run42 <- INPUT_42_RUN_DIR %||% latest_run_dir(root42, file.path("audit", "export_manifest.csv"))
run41 <- norm_path(run41); run42 <- norm_path(run42)

mf41 <- read_manifest(run41)
mf42 <- read_manifest(run42)

available41_ind <- plot52_manifest_available_districts(mf41, c("population_indicators", "observed_population_indicators"))
available41_age5 <- plot52_manifest_available_districts(mf41, c("population_age5", "age5", "observed_age5"))
available42_ind <- plot52_manifest_available_districts(mf42, c("projection_indicators", "projected_indicators", "population_indicators_projected"))
available42_age5 <- plot52_manifest_available_districts(mf42, c("projection_age5", "projected_age5", "population_age5_projected", "age5"))

# 対象地区を42工程manifestから自動補完する。
# PLOT52_TARGET_DISTRICTS <- character(0) のときは、42工程で推計済みの全地区を対象にする。
if (length(PLOT52_TARGET_DISTRICTS) == 0) {
  PLOT52_TARGET_DISTRICTS <- available42_ind
} else {
  PLOT52_TARGET_DISTRICTS <- plot52_sort_districts(PLOT52_TARGET_DISTRICTS)
}

if (length(PLOT52_TARGET_DISTRICTS) == 0) {
  stop("対象地区が0件です。42工程 projection_indicators のmanifestに地区がありません。INPUT_42_RUN_DIR が正しいか確認してください。", call. = FALSE)
}

target_diag <- plot52_write_target_diagnostics(
  file.path(RUN_ROOT, "audit", "target_district_diagnostics.csv"),
  PLOT52_TARGET_DISTRICTS, available41_ind, available41_age5, available42_ind, available42_age5
)
missing42 <- PLOT52_TARGET_DISTRICTS[!PLOT52_TARGET_DISTRICTS %in% available42_ind]
if (length(missing42) > 0) {
  warning("42工程 projection_indicators に無い対象地区があります: ", paste(missing42, collapse = ", "))
}

console_box("52工程 対象地区の確定", c(
  paste0("resolved_target_districts: ", paste(PLOT52_TARGET_DISTRICTS, collapse = ", ")),
  paste0("available_42_indicator_districts: ", paste(available42_ind, collapse = ", ")),
  paste0("target_diagnostics: ", norm_path(file.path(RUN_ROOT, "audit", "target_district_diagnostics.csv"))),
  paste0("value_label_mode: ", PLOT52_VALUE_LABEL_MODE)
), status = "info")

obs_ind_rows <- manifest_rds(mf41, c("population_indicators", "observed_population_indicators"), PLOT52_TARGET_DISTRICTS)
obs_age5_rows <- manifest_rds(mf41, c("population_age5", "age5", "observed_age5"), PLOT52_TARGET_DISTRICTS)
proj_ind_rows <- manifest_rds(mf42, c("projection_indicators", "projected_indicators", "population_indicators_projected"), PLOT52_TARGET_DISTRICTS)
proj_age5_rows <- manifest_rds(mf42, c("projection_age5", "projected_age5", "population_age5_projected", "age5"), PLOT52_TARGET_DISTRICTS)

if (nrow(obs_ind_rows) == 0) stop("41工程 population_indicators RDS が見つかりません。", call. = FALSE)
if (nrow(obs_age5_rows) == 0) stop("41工程 population_age5 RDS が見つかりません。0〜4歳人口と観測ピラミッドに必要です。", call. = FALSE)
if (nrow(proj_ind_rows) == 0) stop("42工程 projection_indicators RDS が見つかりません。", call. = FALSE)
if (nrow(proj_age5_rows) == 0) stop("42工程 projection_age5 RDS が見つかりません。0〜4歳人口と推計ピラミッドに必要です。", call. = FALSE)

obs_ind_raw <- read_rds_rows(obs_ind_rows)
obs_age5_raw <- read_rds_rows(obs_age5_rows)
proj_ind_raw <- read_rds_rows(proj_ind_rows)
proj_age5_raw <- read_rds_rows(proj_age5_rows)

obs_ind <- build_observed_indicator_df(obs_ind_raw)
proj_ind <- build_projected_indicator_df(proj_ind_raw)
obs_age5_add <- build_age5_indicator_additions(obs_age5_raw, "observed")
proj_age5_add <- build_age5_indicator_additions(proj_age5_raw, "projected")
obs_ind <- augment_indicators_with_age5(obs_ind, obs_age5_add, "observed")
proj_ind <- augment_indicators_with_age5(proj_ind, proj_age5_add, "projected")

obs_age5_pyr <- build_observed_age5_df(obs_age5_raw)
proj_age5_pyr <- build_projected_age5_df(proj_age5_raw)
count_axis_by_area <- plot52_count_axis_by_area(obs_age5_pyr, PLOT52_TARGET_DISTRICTS)

write_csv_utf8(obs_ind, file.path(RUN_ROOT, "csv", "observed_indicators_for_plot.csv"))
write_csv_utf8(proj_ind, file.path(RUN_ROOT, "csv", "projected_indicators_for_plot.csv"))
write_csv_utf8(obs_age5_add, file.path(RUN_ROOT, "csv", "observed_age5_additions.csv"))
write_csv_utf8(proj_age5_add, file.path(RUN_ROOT, "csv", "projected_age5_additions.csv"))

specs <- metric_specs()
manifest_list <- list()
mi <- 0L

for (area_name in PLOT52_TARGET_DISTRICTS) {
  area_folder <- plot52_ordered_area_folder(area_name)
  for (method in PLOT52_TARGET_METHODS) {
    for (metric in PLOT52_TARGET_METRICS) {
      if (!metric %in% names(specs)) {
        warning("未知のmetricをスキップ: ", metric)
        next
      }
      md <- extract_metric_df(obs_ind, proj_ind, metric, area_name, method)
      if (is.null(md) || nrow(md) == 0) {
        warning("描画データなし: area=", area_name, " method=", method, " metric=", metric)
        next
      }
      for (plot_type in PLOT52_PLOT_TYPES) {
        p <- if (identical(plot_type, "line")) plot_metric_line(md, area_name, method, specs[[metric]]) else if (identical(plot_type, "layered_bar")) plot_metric_layered_bar(md, area_name, method, specs[[metric]]) else NULL
        if (is.null(p)) next
        base <- file.path(RUN_ROOT, "plots", plot52_short_plot_type(plot_type), plot52_short_metric(metric), area_folder, paste0(area_folder, "_", plot52_short_metric(metric), "_", plot52_short_method(method), "_", plot52_short_plot_type(plot_type)))
        mf_out <- save_plot_files(p, base, PLOT52_OUTPUT_FORMATS)
        mf_out$area_name <- area_name; mf_out$method <- method; mf_out$metric <- metric; mf_out$plot_type <- plot_type; mf_out$source_kind <- "indicator"
        mi <- mi + 1L; manifest_list[[mi]] <- mf_out
      }
    }
  }
}

if (isTRUE(PLOT52_PYRAMID_ENABLED)) {
  for (area_name in PLOT52_TARGET_DISTRICTS) {
    area_folder <- plot52_ordered_area_folder(area_name)
    count_axis <- count_axis_by_area[[area_name]] %||% pretty(c(0, 1), n = 5)
    # 観測値 2025/2026
    for (yyyy_mm in PLOT52_PYRAMID_OBSERVED_YYYY_MM) {
      for (value_mode in PLOT52_PYRAMID_VALUE_MODES) {
        row <- plot52_prepare_pyramid_row(obs_age5_pyr, area_name, yyyy_mm, value_mode = value_mode, source_kind = "observed", count_axis = if (value_mode == "count") count_axis else NULL)
        if (is.null(row)) next
        base <- file.path(RUN_ROOT, "plots", "pyramid", "observed", plot52_short_value_mode(value_mode), area_folder, paste0(area_folder, "_pyr_observed_", plot52_short_value_mode(value_mode), "_", gsub("-", "", yyyy_mm)))
        mf_out <- plot52_export_pyramid(row, base, PLOT52_OUTPUT_FORMATS, plot52_pyramid_cfg)
        mf_out$area_name <- area_name; mf_out$method <- NA_character_; mf_out$scenario <- "observed"; mf_out$metric <- "projection_pyramid"; mf_out$plot_type <- "pyramid"; mf_out$value_mode <- value_mode; mf_out$yyyy_mm <- yyyy_mm; mf_out$source_kind <- "observed_age5"
        mi <- mi + 1L; manifest_list[[mi]] <- mf_out
      }
    }
    # 推計値 2030〜2050
    for (method in PLOT52_PYRAMID_METHODS) {
      for (scenario in PLOT52_PYRAMID_SCENARIOS) {
        for (yyyy_mm in PLOT52_PYRAMID_PROJECTED_YYYY_MM) {
          for (value_mode in PLOT52_PYRAMID_VALUE_MODES) {
            row <- plot52_prepare_pyramid_row(proj_age5_pyr, area_name, yyyy_mm, value_mode = value_mode, method = method, scenario = scenario, source_kind = "projected", count_axis = if (value_mode == "count") count_axis else NULL)
            if (is.null(row)) next
            base <- file.path(RUN_ROOT, "plots", "pyramid", "projected", plot52_short_value_mode(value_mode), plot52_short_method(method), scenario, area_folder, paste0(area_folder, "_pyr_", plot52_short_value_mode(value_mode), "_", plot52_short_method(method), "_", scenario, "_", gsub("-", "", yyyy_mm)))
            mf_out <- plot52_export_pyramid(row, base, PLOT52_OUTPUT_FORMATS, plot52_pyramid_cfg)
            mf_out$area_name <- area_name; mf_out$method <- method; mf_out$scenario <- scenario; mf_out$metric <- "projection_pyramid"; mf_out$plot_type <- "pyramid"; mf_out$value_mode <- value_mode; mf_out$yyyy_mm <- yyyy_mm; mf_out$source_kind <- "projected_age5"
            mi <- mi + 1L; manifest_list[[mi]] <- mf_out
          }
        }
      }
    }
  }
}

manifest_out <- if (length(manifest_list) > 0) dplyr::bind_rows(manifest_list) else data.frame()
write_csv_utf8(manifest_out, file.path(RUN_ROOT, "audit", "plot_export_manifest.csv"))
write_json_pretty(list(
  script = "52_観測人口と将来推計を比較図・人口ピラミッドで出力.R",
  version = "v1.4.7-png-white-transparent",
  project_root = PROJECT_ROOT,
  input_41_run_dir = run41,
  input_42_run_dir = run42,
  run_root = norm_path(RUN_ROOT),
  target_districts = PLOT52_TARGET_DISTRICTS,
  target_methods = PLOT52_TARGET_METHODS,
  target_metrics = PLOT52_TARGET_METRICS,
  show_value_labels = isTRUE(PLOT52_SHOW_VALUE_LABELS),
  value_label_mode = PLOT52_VALUE_LABEL_MODE,
  target_diagnostics_path = norm_path(file.path(RUN_ROOT, "audit", "target_district_diagnostics.csv")),
  observed_yyyy_mm = PLOT52_OBSERVED_YYYY_MM,
  projected_yyyy_mm = PLOT52_PROJECTED_YYYY_MM,
  pyramid_observed_yyyy_mm = PLOT52_PYRAMID_OBSERVED_YYYY_MM,
  pyramid_count_axis_base_yyyy_mm = PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM,
  output_formats = PLOT52_OUTPUT_FORMATS,
  png_backgrounds = PLOT52_PNG_BACKGROUNDS,
  created_files = nrow(manifest_out)
), file.path(RUN_ROOT, "audit", "process_manifest.json"))

console_box("52工程 完了", c(
  paste0("RUN_ROOT: ", norm_path(RUN_ROOT)),
  paste0("created_files: ", nrow(manifest_out)),
  paste0("manifest: ", norm_path(file.path(RUN_ROOT, "audit", "plot_export_manifest.csv")))
), status = "ok")
