# -*- coding: UTF-8 -*-
# 52_export_ward_district_latest_change_plots_v1.R
# v1.1.5-central-order-circled-labels
#
# 目的:
#   41工程の population_indicators と、42工程の latest_households_by_area を使い、
#   現行3区（中央区・浜名区・天竜区）ごとに、地区別の最新図表と
#   2006-04 -> 2026-04 の人口増減率図表を、総人口・年齢区分別に出力する。
#
# 重要:
#   - 2006年時点には中央区・浜名区は存在しない。
#   - 本スクリプトの区分類は「2026年現在の現行3区に属する地区リスト」で固定する。
#   - 2006-04側の人口は、現行3区の地区構成に合わせるため、補正ルール表を適用できる。
#   - 初期ルールでは、中央区・萩丘地区の2006-04人口に花川地区の2006-04人口を加算する。
#
# 出力:
#   data/exports/52_ward_district_latest_change_plots/<run_id>/
#     pdf/...
#     png/...
#     svg/...
#     csv/latest_ward_district_metrics.csv
#     csv/population_change_2006_2026.csv
#     csv/population_change_adjustment_applied.csv
#     csv/join_check_households.csv
#     audit/process_manifest.json
#
# 実行例:
#   Rscript --vanilla "scripts/52_export_ward_district_latest_change_plots_v1.R"

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"

# =========================
# 設定
# =========================

if (!exists("PROJECT_ROOT")) PROJECT_ROOT <- NULL
if (!exists("INPUT_41_RUN_DIR")) INPUT_41_RUN_DIR <- NULL
INPUT_41_RUN_DIR <- .population$input("41", INPUT_41_RUN_DIR)
if (!exists("INPUT_HOUSEHOLD_RUN_DIR")) INPUT_HOUSEHOLD_RUN_DIR <- NULL
INPUT_HOUSEHOLD_RUN_DIR <- .population$input("households", INPUT_HOUSEHOLD_RUN_DIR)

# 比較年月。ユーザー指定により固定。
BASE_YYYY_MM <- "2006-04"
COMPARE_YYYY_MM <- "2026-04"
LATEST_YYYY_MM <- "2026-04"

TARGET_WARDS <- c("中央区", "浜名区", "天竜区")

# 増減率図のバリエーション。
# total_population は population_indicators、pop_00_04 は population_age5、
# それ以外は population_indicators の年齢3区分・75歳以上人口から取得する。
CHANGE_METRICS <- data.frame(
  metric_key = c("total_population", "pop_00_04", "pop_00_14", "pop_15_64", "pop_65_plus", "pop_75_plus"),
  metric_label = c("総人口", "0〜4歳人口", "0〜14歳人口", "15〜64歳人口", "65歳以上人口", "75歳以上人口"),
  file_slug = c("total_population", "pop_00_04", "pop_00_14", "pop_15_64", "pop_65_plus", "pop_75_plus"),
  stringsAsFactors = FALSE
)

# 増減率図のy軸は固定する。天竜区のように大きく減少する地区でも0線と棒を必ず見せる。
CHANGE_RATE_Y_LIMITS <- c(-100, 250)
CHANGE_RATE_Y_BREAKS <- seq(-100, 250, by = 50)
CHANGE_RATE_Y_MINOR_BREAKS <- seq(-100, 250, by = 25)
CHANGE_RATE_POSITIVE_FILL <- "#a31f24"
CHANGE_RATE_NEGATIVE_FILL <- "#133476"

# 円グラフの交互配色。ここだけ変更すれば全ての円グラフに反映される。
# 例: PIE_ALTERNATING_COLOR_1 <- "#0072B2"
#     PIE_ALTERNATING_COLOR_2 <- "#E69F00"
PIE_ALTERNATING_COLOR_1 <- "#0072B2"
PIE_ALTERNATING_COLOR_2 <- "#E69F00"

# =========================
# 基準線（中央値 / 地域全体値）の設定
# =========================
# 色はここだけ変更すれば全図表に反映される。
REFERENCE_MEDIAN_COLOR <- "#333333"
REFERENCE_OVERALL_COLOR <- "#D55E00"
REFERENCE_MEDIAN_LINEWIDTH <- 0.65
REFERENCE_OVERALL_LINEWIDTH <- 0.65
# 中央値は実線。地域全体値は見分けやすいよう破線。
REFERENCE_MEDIAN_LINETYPE <- "solid"
REFERENCE_OVERALL_LINETYPE <- "dashed"

# =========================
# 中央区：地域ブロック間隔 / 地域別基準線の設定
# =========================
# 中央区の横軸だけ、地域ごとのまとまりが見えるように地域境界へ空白を追加する。
# 値は「通常の地区間隔 (=1) に対して、境界の後ろへ追加する空白量」。
# 例: 1.50 なら、その境界だけ通常より 1.5地区分広く空く。
# 0 にすると、その境界には追加の空白を入れない。
# 各境界を個別に調整できるよう、前の地域名をキーにしている。
CENTRAL_REGION_GAPS <- c(
  "中地域" = 0.70,  # 中地域 → 東地域 の間
  "東地域" = 0.70,  # 東地域 → 西地域 の間
  "西地域" = 0.70   # 西地域 → 南地域 の間
)

# 地域別の中央値 / 地域全体値の短い横線を表示する。
SHOW_CENTRAL_REGION_REFERENCE_LINES <- TRUE
# 地域線を各ブロックの左右端から少し内側へ入れる量（x軸の地区間隔を1とする）。
# 0なら各地域の最初・最後の地区中心まで、0.30ならそこから0.30内側にして描く。
CENTRAL_REGION_REFERENCE_X_PADDING <- 0.30
# 地域線は全体線より少し細くして、重なった場合でも判別しやすくする。
CENTRAL_REGION_REFERENCE_LINEWIDTH_FACTOR <- 0.80

# 地域全体値の手動入力欄。
# NA の項目は、再計算可能な指標なら自動計算する。
# 自動計算が難しい指標（現状は主に average_age）は、ここへ数値を入力する。
# 例: 中央区の平均年齢が 48.25 歳なら average_age = 48.25
MANUAL_OVERALL_VALUES <- list(
  "中央区" = c(
    total_population = NA_real_,
    average_age = NA_real_,
    average_household_members = NA_real_,
    ratio_ageing = NA_real_,
    ratio_late = NA_real_,
    ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_,
    ratio_dep_old = NA_real_
  ),
  "浜名区" = c(
    total_population = NA_real_,
    average_age = NA_real_,
    average_household_members = NA_real_,
    ratio_ageing = NA_real_,
    ratio_late = NA_real_,
    ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_,
    ratio_dep_old = NA_real_
  ),
  "天竜区" = c(
    total_population = NA_real_,
    average_age = NA_real_,
    average_household_members = NA_real_,
    ratio_ageing = NA_real_,
    ratio_late = NA_real_,
    ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_,
    ratio_dep_old = NA_real_
  )
)

# 中央区の「地域別」地域全体値の手動入力欄。
# 中地域・東地域・西地域・南地域の短い基準線に使う。
# NA の項目は再計算可能なら自動計算する。
# average_age は元の個票年齢データから再計算しないため、必要ならここへ手入力する。
# 例: 中地域の全体平均年齢を 47.80 としたい場合は average_age = 47.80
MANUAL_CENTRAL_REGION_VALUES <- list(
  "中地域" = c(
    total_population = NA_real_, average_age = NA_real_, average_household_members = NA_real_,
    ratio_ageing = NA_real_, ratio_late = NA_real_, ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_, ratio_dep_old = NA_real_
  ),
  "東地域" = c(
    total_population = NA_real_, average_age = NA_real_, average_household_members = NA_real_,
    ratio_ageing = NA_real_, ratio_late = NA_real_, ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_, ratio_dep_old = NA_real_
  ),
  "西地域" = c(
    total_population = NA_real_, average_age = NA_real_, average_household_members = NA_real_,
    ratio_ageing = NA_real_, ratio_late = NA_real_, ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_, ratio_dep_old = NA_real_
  ),
  "南地域" = c(
    total_population = NA_real_, average_age = NA_real_, average_household_members = NA_real_,
    ratio_ageing = NA_real_, ratio_late = NA_real_, ratio_dep = NA_real_,
    ratio_dep_youth = NA_real_, ratio_dep_old = NA_real_
  )
)


# 添付 population50_design_v1 の fixed_y_ratio 系と同じ考え方で、
# 値ラベルは点・棒の高さに追随させず、panel上端側の固定行へ置く。
TOP_VALUE_LABEL_ANGLE <- 45
TOP_VALUE_LABEL_SIZE <- 2.6

# 現行3区の地区構成。
# 注意: 花川地区は現在は萩丘地区へ吸収された扱いのため、最新図表の地区リストからは除外する。
# 中央区は、利用者指定の ①中央地区 ～ ㉟可美地区 の順で固定する。
CENTRAL_DISTRICT_ORDER <- c(
  # 中地域 ①～⑭
  "中央地区", "アクト地区", "西地区", "県居地区", "城北地区", "駅南地区", "江西地区",
  "北地区", "江東地区", "萩丘地区", "曳馬地区", "富塚地区", "佐鳴台地区", "三方原地区",
  # 東地域 ⑮～⑳
  "蒲地区", "笠井地区", "長上地区", "和田地区", "中ノ町地区", "積志地区",
  # 西地域 ㉑～㉘
  "神久呂地区", "入野地区", "伊佐見地区", "和地地区", "篠原地区", "庄内地区", "舞阪地区", "雄踏地区",
  # 南地域 ㉙～㉟
  "白脇地区", "新津地区", "五島地区", "河輪地区", "芳川地区", "飯田地区", "可美地区"
)

# Unicodeの丸数字。Meiryoで表示可能な ①～㊵ を明示して、図表ラベルの先頭に付ける。
CENTRAL_DISTRICT_CIRCLED_NUMBERS <- c(
  "①", "②", "③", "④", "⑤", "⑥", "⑦", "⑧", "⑨", "⑩",
  "⑪", "⑫", "⑬", "⑭", "⑮", "⑯", "⑰", "⑱", "⑲", "⑳",
  "㉑", "㉒", "㉓", "㉔", "㉕", "㉖", "㉗", "㉘", "㉙", "㉚",
  "㉛", "㉜", "㉝", "㉞", "㉟"
)
HAMANA_NORTH_DISTRICT_ORDER <- c("都田地区", "新都田地区", "細江地区", "引佐地区", "三ヶ日地区")
HAMANA_NORTH_CIRCLED_NUMBERS <- c("㊱", "㊲", "㊳", "㊴", "㊵")
stopifnot(length(CENTRAL_DISTRICT_ORDER) == length(CENTRAL_DISTRICT_CIRCLED_NUMBERS))
stopifnot(length(HAMANA_NORTH_DISTRICT_ORDER) == length(HAMANA_NORTH_CIRCLED_NUMBERS))

DISTRICT_DISPLAY_LABEL_MAP <- stats::setNames(
  c(
    paste0(CENTRAL_DISTRICT_CIRCLED_NUMBERS, CENTRAL_DISTRICT_ORDER),
    paste0(HAMANA_NORTH_CIRCLED_NUMBERS, HAMANA_NORTH_DISTRICT_ORDER)
  ),
  c(CENTRAL_DISTRICT_ORDER, HAMANA_NORTH_DISTRICT_ORDER)
)

# 中央区の横軸ブロック・地域別基準線に使う4地域。
CENTRAL_REGION_GROUPS <- list(
  "中地域" = CENTRAL_DISTRICT_ORDER[1:14],
  "東地域" = CENTRAL_DISTRICT_ORDER[15:20],
  "西地域" = CENTRAL_DISTRICT_ORDER[21:28],
  "南地域" = CENTRAL_DISTRICT_ORDER[29:35]
)

REGIONAL_PIE_GROUPS <- list(
  "中地域" = CENTRAL_DISTRICT_ORDER[1:14],
  "東地域" = CENTRAL_DISTRICT_ORDER[15:20],
  "西地域" = CENTRAL_DISTRICT_ORDER[21:28],
  "南地域" = CENTRAL_DISTRICT_ORDER[29:35],
  "北地域" = HAMANA_NORTH_DISTRICT_ORDER
)

CURRENT_WARD_DISTRICTS <- list(
  "中央区" = CENTRAL_DISTRICT_ORDER,
  "浜名区" = c(
    "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区",
    "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区"
  ),
  "天竜区" = c("天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")
)

# 補正にだけ必要な旧/例外地区。最新図表の地区としては出さない。
ADDITIONAL_SOURCE_DISTRICTS_FOR_ADJUSTMENT <- c("花川地区")

# 補正ルール表。存在しない場合は、このスクリプトが初期CSVを作成する。
ADJUSTMENT_RULES_REL_PATH <- file.path("metadata", "pop50_population_change_adjustment_rules.csv")

OUTPUT_ROOT_NAME <- "52_ward_district_change_by_region"
# SVGはWindows上で日本語パス・長いパスに弱いことがあるため、
# 本版では作図デバイスはいったん短い一時パスへ出力してから目的地へコピーする。
PLOT_OUTPUT_FORMATS <- c("pdf", "svg", "png")
PNG_DPI <- 300
PLOT_WIDTH_IN <- 11.69
PLOT_HEIGHT_IN <- 8.27
PIE_WIDTH_IN <- 10.5
PIE_HEIGHT_IN <- 8.27
PDF_FAMILY <- "Meiryo"

OPEN_OUTPUT_DIR_AFTER_EXPORT <- FALSE
STOP_IF_MISSING_REQUIRED_DATA <- TRUE

# =========================
# パッケージ・基本関数
# =========================

ensure_package <- function(pkg, stop_if_missing = TRUE) {
  ok <- requireNamespace(pkg, quietly = TRUE)
  if (!ok && isTRUE(stop_if_missing)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
  ok
}
ensure_package("ggplot2")
ensure_package("dplyr")
ensure_package("tidyr")
ensure_package("jsonlite")
ensure_package("scales")

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x

mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

parent_chain <- function(path, max_depth = 8L) {
  path <- norm_path(path)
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

has_project_markers <- function(root) {
  any(file.exists(file.path(root, c(DOWNLOAD_SCRIPT_NAME, "00_download_町字別・年齢別人口表_浜松市.py")))) ||
    dir.exists(file.path(root, "data", "exports", "41_area_csv_rds"))
}

find_project_root <- function() {
  if (!is.null(PROJECT_ROOT) && nzchar(as.character(PROJECT_ROOT))) return(norm_path(PROJECT_ROOT))
  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates <- candidates[vapply(candidates, has_project_markers, logical(1))]
  if (length(candidates) > 0) return(candidates[1])
  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "PROJECT_ROOT を明示するか、", DOWNLOAD_SCRIPT_NAME, " または data/exports/41_area_csv_rds を持つプロジェクト配下から実行してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

PROJECT_ROOT <- if (is.null(PROJECT_ROOT)) .population$workspace else find_project_root()

safe_filename <- function(x) {
  x <- as.character(x)
  x <- gsub("[\\/:*?\"<>|]", "_", x)
  x <- gsub("[[:space:]\u00A0\u3000]+", "_", x, perl = TRUE)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

# Windows + R + svglite の組み合わせでは、日本語を含む長い保存パスで
# "cannot open stream" が出ることがある。
# 図中の日本語は維持し、出力フォルダ名・ファイル名だけASCII寄りにする。
ascii_slug <- function(x) {
  x <- as.character(x %||% "")
  dict <- c(
    "中央区" = "chuo",
    "浜名区" = "hamana",
    "天竜区" = "tenryu",
    "中地域" = "naka_region",
    "東地域" = "higashi_region",
    "西地域" = "nishi_region",
    "南地域" = "minami_region",
    "北地域" = "kita_region",
    "01_地区別総人口棒" = "01_total_population_bar",
    "02_地区別平均年齢折れ線" = "02_average_age_line",
    "03_地区別平均世帯員折れ線" = "03_average_household_members_line",
    "04_地区別主要人口比率まとめ" = "04_population_ratio_all_line",
    "05_地区別人口構成比円" = "05_population_share_pie",
    "05_地域別人口構成比円" = "05_population_share_pie_by_region",
    "06_地区別人口増減率_2006-2026" = "06_population_change_2006_2026_bar"
  )
  if (x %in% names(dict)) return(unname(dict[[x]]))

  y <- x
  y <- gsub("中央区", "chuo", y, fixed = TRUE)
  y <- gsub("浜名区", "hamana", y, fixed = TRUE)
  y <- gsub("天竜区", "tenryu", y, fixed = TRUE)
  y <- gsub("中地域", "naka_region", y, fixed = TRUE)
  y <- gsub("東地域", "higashi_region", y, fixed = TRUE)
  y <- gsub("西地域", "nishi_region", y, fixed = TRUE)
  y <- gsub("南地域", "minami_region", y, fixed = TRUE)
  y <- gsub("北地域", "kita_region", y, fixed = TRUE)
  y <- gsub("地区別総人口棒", "total_population_bar", y, fixed = TRUE)
  y <- gsub("地区別平均年齢折れ線", "average_age_line", y, fixed = TRUE)
  y <- gsub("地区別平均世帯員折れ線", "average_household_members_line", y, fixed = TRUE)
  y <- gsub("地区別主要人口比率まとめ", "population_ratio_all_line", y, fixed = TRUE)
  y <- gsub("地域別人口構成比円", "population_share_pie_by_region", y, fixed = TRUE)
  y <- gsub("地区別人口構成比円", "population_share_pie", y, fixed = TRUE)
  y <- gsub("地区別人口増減率", "population_change", y, fixed = TRUE)
  y <- gsub("__+", "_", y)
  y <- gsub("[^A-Za-z0-9._=-]+", "_", y, perl = TRUE)
  y <- gsub("_+", "_", y)
  y <- gsub("^_|_$", "", y)
  if (!nzchar(y)) y <- "plot"
  y
}

copy_from_temp <- function(tmp_path, final_path) {
  mkdir_p(dirname(final_path))
  ok <- file.copy(tmp_path, final_path, overwrite = TRUE)
  if (!isTRUE(ok)) stop("一時ファイルから出力先へのコピーに失敗しました: ", final_path, call. = FALSE)
  final_path
}

console_box <- function(title, lines = character(0), status = c("info", "ok", "warn", "error")) {
  status <- match.arg(status)
  prefix <- switch(status, ok = "OK", warn = "WARN", error = "ERROR", info = "INFO")
  message("------------------------------------------------------------")
  message(prefix, " | ", title)
  message("------------------------------------------------------------")
  if (length(lines) > 0) for (ln in lines) message(ln)
  message("------------------------------------------------------------")
}

parse_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- gsub(",", "", as.character(x))
  x <- trimws(x)
  x[x == ""] <- NA_character_
  suppressWarnings(as.numeric(x))
}

fmt_int <- function(x, suffix = "") {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "NA", paste0(format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE), suffix))
}

fmt_num <- function(x, digits = 2, suffix = "") {
  x <- suppressWarnings(as.numeric(x))
  ifelse(is.na(x), "NA", paste0(formatC(x, format = "f", digits = digits, big.mark = ","), suffix))
}

fmt_pct <- function(x, digits = 2) fmt_num(x, digits = digits, suffix = "%")

read_csv_auto <- function(path) {
  if (!file.exists(path)) stop("CSVが見つかりません: ", path, call. = FALSE)
  try_read <- function(enc) {
    tryCatch(
      utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = enc),
      error = function(e) NULL
    )
  }
  x <- try_read("UTF-8-BOM")
  if (!is.null(x)) return(x)
  x <- try_read("UTF-8")
  if (!is.null(x)) return(x)
  x <- try_read("CP932")
  if (!is.null(x)) return(x)
  stop("CSVを読み込めません: ", path, call. = FALSE)
}

read_table_auto <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (identical(ext, "rds")) return(readRDS(path))
  if (identical(ext, "csv")) return(read_csv_auto(path))
  stop("未対応の入力形式です: ", path, call. = FALSE)
}

write_csv_utf8_bom <- function(df, path) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
  tmp <- tempfile(pattern = "csv_utf8_", tmpdir = dirname(path), fileext = ".csv")
  con <- file(tmp, "w", encoding = "UTF-8")
  ok <- FALSE
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = {
    try(close(con), silent = TRUE)
  })
  if (!ok) stop("CSV一時ファイル作成に失敗しました。", call. = FALSE)
  size <- file.info(tmp)$size
  bytes <- if (!is.na(size) && size > 0) readBin(tmp, "raw", n = size) else raw(0)
  out <- file(path, "wb")
  tryCatch({
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
    if (length(bytes) > 0) writeBin(bytes, out)
  }, finally = {
    try(close(out), silent = TRUE)
    try(unlink(tmp), silent = TRUE)
  })
}

latest_run_dir <- function(root, required_rel_files = character(0), either_rel_files = character(0)) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  candidates <- candidates[dir.exists(candidates)]
  if (length(required_rel_files) > 0) {
    candidates <- candidates[vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))]
  }
  if (length(either_rel_files) > 0) {
    candidates <- candidates[vapply(candidates, function(d) any(file.exists(file.path(d, either_rel_files))), logical(1))]
  }
  if (length(candidates) == 0) stop("条件に合うrunフォルダがありません: ", root, call. = FALSE)
  candidates <- candidates[order(file.info(candidates)$mtime, decreasing = TRUE)]
  norm_path(candidates[1])
}

# =========================
# 入力読込
# =========================

read_41_manifest <- function(input_41_run_dir = NULL) {
  root <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")
  run_dir <- input_41_run_dir
  if (is.null(run_dir) || !nzchar(as.character(run_dir))) {
    run_dir <- latest_run_dir(root, required_rel_files = file.path("audit", "export_manifest.csv"))
  }
  manifest_path <- file.path(run_dir, "audit", "export_manifest.csv")
  if (!file.exists(manifest_path)) stop("41工程 export_manifest.csv が見つかりません: ", manifest_path, call. = FALSE)
  mf <- read_csv_auto(manifest_path)
  if (!"path" %in% names(mf)) stop("41工程 manifest に path 列がありません。", call. = FALSE)
  mf$path <- norm_path(mf$path)
  list(run_dir = norm_path(run_dir), manifest = mf, manifest_path = norm_path(manifest_path))
}

read_population_indicators <- function(mf, districts) {
  rows <- mf[
    mf$file_type == "rds" &
      mf$export_file_label == "population_indicators" &
      mf$output_category == "地区" &
      mf$export_district_name %in% districts,
    , drop = FALSE
  ]
  if (nrow(rows) == 0) stop("41工程 manifest から対象地区の population_indicators RDS が見つかりません。", call. = FALSE)

  out <- lapply(seq_len(nrow(rows)), function(i) {
    p <- as.character(rows$path[i])
    if (!file.exists(p)) stop("RDSが見つかりません: ", p, call. = FALSE)
    x <- readRDS(p)
    x$.__source_rds <- p
    x$.__manifest_export_district_name <- rows$export_district_name[i]
    x
  })
  pop <- dplyr::bind_rows(out)

  if ("sex" %in% names(pop)) pop <- pop[is.na(pop$sex) | pop$sex == "total", , drop = FALSE]
  pop <- pop[pop$area_role == "district_total" & pop$area_level == "district", , drop = FALSE]

  required <- c("yyyy_mm", "area_name_canonical", "area_display_name", "total_population", "average_age")
  missing <- setdiff(required, names(pop))
  if (length(missing) > 0) stop("population_indicators に必要列がありません: ", paste(missing, collapse = ", "), call. = FALSE)

  # 数値化と列名正規化。
  pop$total_population <- parse_num(pop$total_population)
  if (all(is.na(pop$total_population)) && all(c("age_0_14_population", "age_15_64_population", "age_65_plus_population") %in% names(pop))) {
    pop$total_population <- parse_num(pop$age_0_14_population) + parse_num(pop$age_15_64_population) + parse_num(pop$age_65_plus_population)
  }
  pop$average_age <- parse_num(pop$average_age)
  for (nm in c("age_0_14_population", "age_15_64_population", "age_65_plus_population", "age_75_plus_population")) {
    if (nm %in% names(pop)) {
      pop[[nm]] <- parse_num(pop[[nm]])
    } else {
      pop[[nm]] <- NA_real_
    }
  }

  metric_map <- c(
    ratio_ageing = "aging_rate",
    ratio_late = "late_stage_elderly_rate",
    ratio_dep = "dependency_ratio",
    ratio_dep_youth = "child_dependency_ratio",
    ratio_dep_old = "old_age_dependency_ratio"
  )
  for (nm in names(metric_map)) {
    src <- unname(metric_map[nm])
    pop[[nm]] <- if (src %in% names(pop)) parse_num(pop[[src]]) else NA_real_
  }

  # late_stage_elderly_rate や従属系が欠ける場合の最低限の補完。
  if ("age_75_plus_population" %in% names(pop)) {
    pop$age_75_plus_population <- parse_num(pop$age_75_plus_population)
    idx <- is.na(pop$ratio_late) & !is.na(pop$age_75_plus_population) & !is.na(pop$total_population) & pop$total_population > 0
    pop$ratio_late[idx] <- pop$age_75_plus_population[idx] / pop$total_population[idx] * 100
  }
  if (all(c("age_0_14_population", "age_15_64_population", "age_65_plus_population") %in% names(pop))) {
    pop$age_0_14_population <- parse_num(pop$age_0_14_population)
    pop$age_15_64_population <- parse_num(pop$age_15_64_population)
    pop$age_65_plus_population <- parse_num(pop$age_65_plus_population)
    idx <- is.na(pop$ratio_dep) & !is.na(pop$age_0_14_population) & !is.na(pop$age_65_plus_population) & !is.na(pop$age_15_64_population) & pop$age_15_64_population > 0
    pop$ratio_dep[idx] <- (pop$age_0_14_population[idx] + pop$age_65_plus_population[idx]) / pop$age_15_64_population[idx] * 100
    idx <- is.na(pop$ratio_dep_youth) & !is.na(pop$age_0_14_population) & !is.na(pop$age_15_64_population) & pop$age_15_64_population > 0
    pop$ratio_dep_youth[idx] <- pop$age_0_14_population[idx] / pop$age_15_64_population[idx] * 100
    idx <- is.na(pop$ratio_dep_old) & !is.na(pop$age_65_plus_population) & !is.na(pop$age_15_64_population) & pop$age_15_64_population > 0
    pop$ratio_dep_old[idx] <- pop$age_65_plus_population[idx] / pop$age_15_64_population[idx] * 100
  }

  pop
}

read_population_age5 <- function(mf, districts) {
  rows <- mf[
    mf$file_type == "rds" &
      mf$export_file_label == "population_age5" &
      mf$output_category == "地区" &
      mf$export_district_name %in% districts,
    , drop = FALSE
  ]
  if (nrow(rows) == 0) {
    warning("41工程 manifest から対象地区の population_age5 RDS が見つかりません。0〜4歳人口の増減率はNAになります。")
    return(data.frame())
  }

  out <- lapply(seq_len(nrow(rows)), function(i) {
    p <- as.character(rows$path[i])
    if (!file.exists(p)) stop("RDSが見つかりません: ", p, call. = FALSE)
    x <- readRDS(p)
    x$.__source_rds <- p
    x$.__manifest_export_district_name <- rows$export_district_name[i]
    x
  })
  a5 <- dplyr::bind_rows(out)
  if (nrow(a5) == 0) return(a5)
  if ("sex" %in% names(a5)) a5 <- a5[is.na(a5$sex) | a5$sex == "total", , drop = FALSE]
  a5 <- a5[a5$area_role == "district_total" & a5$area_level == "district", , drop = FALSE]
  if ("age5_min" %in% names(a5)) a5$age5_min <- suppressWarnings(as.integer(a5$age5_min))
  if ("population" %in% names(a5)) a5$population <- parse_num(a5$population)
  a5
}

read_households_from_42 <- function(input_household_run_dir = NULL) {
  root <- file.path(PROJECT_ROOT, "data", "exports", "42_latest_households_from_excel")
  run_dir <- input_household_run_dir
  if (is.null(run_dir) || !nzchar(as.character(run_dir))) {
    run_dir <- latest_run_dir(root, either_rel_files = c("latest_households_by_area.rds", "latest_households_by_area.csv"))
  }
  rds_path <- file.path(run_dir, "latest_households_by_area.rds")
  csv_path <- file.path(run_dir, "latest_households_by_area.csv")
  path <- if (file.exists(rds_path)) rds_path else csv_path
  if (!file.exists(path)) stop("42工程 latest_households_by_area が見つかりません: ", run_dir, call. = FALSE)

  hh <- read_table_auto(path)
  required <- c("area_level", "area_name", "source_yyyy_mm", "households_total", "extraction_status")
  missing <- setdiff(required, names(hh))
  if (length(missing) > 0) stop("latest_households_by_area に必要列がありません: ", paste(missing, collapse = ", "), call. = FALSE)
  hh$households_total <- parse_num(hh$households_total)
  hh$.__household_run_dir <- norm_path(run_dir)
  hh$.__household_file <- norm_path(path)
  list(run_dir = norm_path(run_dir), path = norm_path(path), data = hh)
}

# =========================
# 補正ルール
# =========================

create_default_adjustment_rules <- function(path) {
  mkdir_p(dirname(path))
  rules <- data.frame(
    enabled = "TRUE",
    target_ward = "中央区",
    target_district = "萩丘地区",
    base_yyyy_mm = BASE_YYYY_MM,
    compare_yyyy_mm = COMPARE_YYYY_MM,
    operation = "add_base_population",
    source_district = "花川地区",
    manual_base_population = "",
    note = "萩丘地区の2006-04人口に花川地区の2006-04人口を加算して、現行地区構成に合わせる。",
    stringsAsFactors = FALSE
  )
  write_csv_utf8_bom(rules, path)
  invisible(path)
}

read_adjustment_rules <- function() {
  path <- file.path(PROJECT_ROOT, ADJUSTMENT_RULES_REL_PATH)
  if (!file.exists(path)) create_default_adjustment_rules(path)
  rules <- read_csv_auto(path)
  required <- c("enabled", "target_ward", "target_district", "base_yyyy_mm", "compare_yyyy_mm", "operation", "source_district", "manual_base_population", "note")
  missing <- setdiff(required, names(rules))
  if (length(missing) > 0) stop("補正ルール表に必要列がありません: ", paste(missing, collapse = ", "), call. = FALSE)
  rules$enabled <- toupper(trimws(as.character(rules$enabled))) %in% c("TRUE", "T", "1", "YES", "Y")
  rules$manual_base_population <- parse_num(rules$manual_base_population)
  rules <- rules[rules$enabled, , drop = FALSE]
  list(path = norm_path(path), data = rules)
}

# =========================
# データ作成
# =========================

ward_master <- function() {
  dplyr::bind_rows(lapply(names(CURRENT_WARD_DISTRICTS), function(w) {
    data.frame(
      ward_name = w,
      district_name = CURRENT_WARD_DISTRICTS[[w]],
      district_order = seq_along(CURRENT_WARD_DISTRICTS[[w]]),
      stringsAsFactors = FALSE
    )
  }))
}

make_latest_metrics <- function(pop, hh) {
  wm <- ward_master()
  latest <- pop[pop$yyyy_mm == LATEST_YYYY_MM, , drop = FALSE]
  latest <- latest[latest$area_name_canonical %in% wm$district_name, , drop = FALSE]

  # 地区名重複対策: 最新年月・地区名で1行にする。
  latest <- latest[order(latest$area_name_canonical, latest$yyyy_mm), , drop = FALSE]
  latest <- latest[!duplicated(latest$area_name_canonical), , drop = FALSE]

  hh_d <- hh[hh$area_level == "district", , drop = FALSE]
  hh_d <- hh_d[hh_d$area_name %in% wm$district_name, , drop = FALSE]
  hh_d <- hh_d[order(hh_d$area_name, hh_d$source_yyyy_mm, decreasing = TRUE), , drop = FALSE]
  hh_d <- hh_d[!duplicated(hh_d$area_name), , drop = FALSE]
  hh_key <- data.frame(
    district_name = hh_d$area_name,
    source_yyyy_mm_household = hh_d$source_yyyy_mm,
    households_total = hh_d$households_total,
    household_extraction_status = hh_d$extraction_status,
    stringsAsFactors = FALSE
  )

  out <- merge(wm, latest, by.x = "district_name", by.y = "area_name_canonical", all.x = TRUE, sort = FALSE)
  out <- merge(out, hh_key, by = "district_name", all.x = TRUE, sort = FALSE)
  out <- out[order(match(out$ward_name, TARGET_WARDS), out$district_order), , drop = FALSE]
  out$average_household_members <- ifelse(
    is.na(out$households_total) | out$households_total <= 0,
    NA_real_,
    out$total_population / out$households_total
  )

  # 区内総人口に対する各地区の構成比。
  # 最新の地区別総人口棒グラフのラベルと CSV の両方で使う。
  out$ward_total_population <- ave(out$total_population, out$ward_name, FUN = function(x) sum(x, na.rm = TRUE))
  out$total_population_share_pct <- ifelse(
    is.na(out$total_population) | is.na(out$ward_total_population) | out$ward_total_population <= 0,
    NA_real_,
    out$total_population / out$ward_total_population * 100
  )

  required_numeric <- c("total_population", "ward_total_population", "total_population_share_pct", "average_age", "average_household_members", "ratio_ageing", "ratio_late", "ratio_dep", "ratio_dep_youth", "ratio_dep_old")
  missing_required <- out[is.na(out$total_population) | is.na(out$average_age), c("ward_name", "district_name"), drop = FALSE]
  if (nrow(missing_required) > 0 && isTRUE(STOP_IF_MISSING_REQUIRED_DATA)) {
    stop("最新人口・平均年齢が欠けている地区があります: ", paste(paste(missing_required$ward_name, missing_required$district_name, sep = "/"), collapse = ", "), call. = FALSE)
  }
  for (nm in required_numeric) out[[nm]] <- parse_num(out[[nm]])
  out
}

make_join_check_households <- function(latest_metrics) {
  data.frame(
    ward_name = latest_metrics$ward_name,
    district_name = latest_metrics$district_name,
    latest_yyyy_mm_population = latest_metrics$yyyy_mm,
    source_yyyy_mm_household = latest_metrics$source_yyyy_mm_household,
    total_population_found = !is.na(latest_metrics$total_population),
    households_found = !is.na(latest_metrics$households_total),
    household_extraction_status = latest_metrics$household_extraction_status,
    average_household_members = round(latest_metrics$average_household_members, 4),
    note = ifelse(
      is.na(latest_metrics$households_total),
      "世帯数が結合できませんでした",
      ifelse(latest_metrics$household_extraction_status != "ok", "世帯数抽出ステータスがokではありません", "")
    ),
    stringsAsFactors = FALSE
  )
}

lookup_population_metric <- function(pop, age5, district, yyyy_mm, metric_key) {
  metric_key <- as.character(metric_key %||% "")

  if (identical(metric_key, "pop_00_04")) {
    if (nrow(age5) == 0) return(NA_real_)
    x <- age5[age5$area_name_canonical == district & age5$yyyy_mm == yyyy_mm & age5$age5_min == 0, , drop = FALSE]
    if (nrow(x) == 0) return(NA_real_)
    return(suppressWarnings(as.numeric(x$population[1])))
  }

  x <- pop[pop$area_name_canonical == district & pop$yyyy_mm == yyyy_mm, , drop = FALSE]
  if (nrow(x) == 0) return(NA_real_)

  if (identical(metric_key, "total_population")) return(suppressWarnings(as.numeric(x$total_population[1])))
  if (identical(metric_key, "pop_00_14")) return(suppressWarnings(as.numeric(x$age_0_14_population[1])))
  if (identical(metric_key, "pop_15_64")) return(suppressWarnings(as.numeric(x$age_15_64_population[1])))
  if (identical(metric_key, "pop_65_plus")) return(suppressWarnings(as.numeric(x$age_65_plus_population[1])))
  if (identical(metric_key, "pop_75_plus")) return(suppressWarnings(as.numeric(x$age_75_plus_population[1])))

  NA_real_
}

apply_change_adjustment <- function(row, pop, age5, rules) {
  base_raw <- row$base_population_raw
  base_adj <- base_raw
  source_population <- NA_real_
  adjustment_type <- "none"
  adjustment_note <- ""

  r <- rules[
    rules$target_ward == row$ward_name &
      rules$target_district == row$district_name &
      rules$base_yyyy_mm == BASE_YYYY_MM &
      rules$compare_yyyy_mm == COMPARE_YYYY_MM,
    , drop = FALSE
  ]
  if (nrow(r) == 0) {
    return(list(base_population_adjusted = base_adj, adjustment_source_population = source_population, adjustment_type = adjustment_type, adjustment_note = adjustment_note))
  }
  r <- r[1, , drop = FALSE]

  # manual_base_population は従来互換のため残す。ただし、これは総人口専用の上書きとみなし、
  # 年齢区分別の増減率では add_base_population を優先する。
  if (!is.na(r$manual_base_population[1]) && identical(as.character(row$metric_key), "total_population")) {
    base_adj <- r$manual_base_population[1]
    adjustment_type <- "manual_base_population"
    adjustment_note <- r$note[1]
  } else if (identical(as.character(r$operation[1]), "add_base_population")) {
    source_population <- lookup_population_metric(pop, age5, as.character(r$source_district[1]), BASE_YYYY_MM, as.character(row$metric_key))
    if (is.na(base_raw) || is.na(source_population)) {
      base_adj <- NA_real_
      adjustment_type <- "add_base_population_failed"
      adjustment_note <- paste0(r$note[1], " / source_district=", r$source_district[1], " / metric=", row$metric_label, " の人口取得に失敗")
    } else {
      base_adj <- base_raw + source_population
      adjustment_type <- "add_base_population"
      adjustment_note <- r$note[1]
    }
  } else if (identical(as.character(r$operation[1]), "none")) {
    adjustment_type <- "rule_none"
    adjustment_note <- r$note[1]
  } else {
    adjustment_type <- paste0("unknown_operation:", as.character(r$operation[1]))
    adjustment_note <- r$note[1]
  }

  list(base_population_adjusted = base_adj, adjustment_source_population = source_population, adjustment_type = adjustment_type, adjustment_note = adjustment_note)
}

make_population_change <- function(pop, age5, rules) {
  wm <- ward_master()
  out <- dplyr::bind_rows(lapply(seq_len(nrow(CHANGE_METRICS)), function(i) {
    metric_row <- CHANGE_METRICS[i, , drop = FALSE]
    metric_rows <- metric_row[rep(1L, nrow(wm)), , drop = FALSE]
    cbind(wm, metric_rows)
  }))
  out <- out[order(match(out$ward_name, TARGET_WARDS), out$district_order, match(out$metric_key, CHANGE_METRICS$metric_key)), , drop = FALSE]

  out$base_yyyy_mm <- BASE_YYYY_MM
  out$compare_yyyy_mm <- COMPARE_YYYY_MM
  out$base_population_raw <- mapply(
    function(district, metric) lookup_population_metric(pop, age5, district, BASE_YYYY_MM, metric),
    out$district_name, out$metric_key
  )
  out$compare_population <- mapply(
    function(district, metric) lookup_population_metric(pop, age5, district, COMPARE_YYYY_MM, metric),
    out$district_name, out$metric_key
  )

  adj <- lapply(seq_len(nrow(out)), function(i) apply_change_adjustment(out[i, , drop = FALSE], pop, age5, rules))
  out$base_population_adjusted <- vapply(adj, function(x) x$base_population_adjusted, numeric(1))
  out$adjustment_source_population <- vapply(adj, function(x) x$adjustment_source_population, numeric(1))
  out$adjustment_type <- vapply(adj, function(x) x$adjustment_type, character(1))
  out$adjustment_note <- vapply(adj, function(x) x$adjustment_note, character(1))

  out$population_change <- out$compare_population - out$base_population_adjusted
  out$population_change_rate <- ifelse(
    is.na(out$base_population_adjusted) | out$base_population_adjusted <= 0,
    NA_real_,
    out$population_change / out$base_population_adjusted * 100
  )

  missing_required <- out[is.na(out$base_population_adjusted) | is.na(out$compare_population), c("ward_name", "district_name", "metric_label", "base_population_raw", "compare_population", "adjustment_type"), drop = FALSE]
  if (nrow(missing_required) > 0 && isTRUE(STOP_IF_MISSING_REQUIRED_DATA)) {
    stop("2006-04または2026-04人口が欠けている地区・指標があります: ", paste(paste(missing_required$ward_name, missing_required$district_name, missing_required$metric_label, sep = "/"), collapse = ", "), call. = FALSE)
  }
  out
}

# =========================
# 基準線用集計
# =========================

manual_overall_value <- function(group_name, metric) {
  group_name <- as.character(group_name)
  x <- MANUAL_OVERALL_VALUES[[group_name]]
  if (is.null(x)) x <- MANUAL_CENTRAL_REGION_VALUES[[group_name]]
  if (is.null(x) || !metric %in% names(x)) return(NA_real_)
  v <- suppressWarnings(as.numeric(x[[metric]]))
  if (length(v) == 0 || !is.finite(v[1])) return(NA_real_)
  v[1]
}

safe_sum <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || all(is.na(x))) return(NA_real_)
  sum(x, na.rm = TRUE)
}

calc_latest_overall_value <- function(one, group_name, metric) {
  manual <- manual_overall_value(group_name, metric)
  if (is.finite(manual)) return(manual)

  total <- safe_sum(one$total_population)
  child <- safe_sum(one$age_0_14_population)
  working <- safe_sum(one$age_15_64_population)
  elderly <- safe_sum(one$age_65_plus_population)
  late <- safe_sum(one$age_75_plus_population)
  households <- safe_sum(one$households_total)

  if (identical(metric, "total_population")) {
    x <- suppressWarnings(as.numeric(one$total_population))
    return(if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
  }
  if (identical(metric, "average_age")) return(NA_real_)
  if (identical(metric, "average_household_members")) {
    return(if (!is.finite(total) || !is.finite(households) || households <= 0) NA_real_ else total / households)
  }
  if (identical(metric, "ratio_ageing")) {
    return(if (!is.finite(total) || total <= 0 || !is.finite(elderly)) NA_real_ else elderly / total * 100)
  }
  if (identical(metric, "ratio_late")) {
    return(if (!is.finite(total) || total <= 0 || !is.finite(late)) NA_real_ else late / total * 100)
  }
  if (identical(metric, "ratio_dep")) {
    return(if (!is.finite(working) || working <= 0 || !is.finite(child) || !is.finite(elderly)) NA_real_ else (child + elderly) / working * 100)
  }
  if (identical(metric, "ratio_dep_youth")) {
    return(if (!is.finite(working) || working <= 0 || !is.finite(child)) NA_real_ else child / working * 100)
  }
  if (identical(metric, "ratio_dep_old")) {
    return(if (!is.finite(working) || working <= 0 || !is.finite(elderly)) NA_real_ else elderly / working * 100)
  }
  NA_real_
}

# 中央区だけ、地域境界に手動設定した追加間隔を入れた数値x座標を作る。
# 中央区以外は 1,2,3,... の等間隔なので従来表示と同じになる。
add_plot_x_positions <- function(one, ward) {
  one <- one[order(one$district_order), , drop = FALSE]
  n <- nrow(one)
  x <- seq_len(n)
  if (identical(as.character(ward), "中央区") && n > 0) {
    extra <- 0
    for (i in seq_len(n)) {
      x[i] <- i + extra
      district <- as.character(one$district_name[i])
      # 地域の最終地区を通過した直後から、設定した追加空白を累積する。
      for (region_name in names(CENTRAL_REGION_GROUPS)) {
        members <- CENTRAL_REGION_GROUPS[[region_name]]
        if (length(members) > 0 && identical(district, tail(members, 1))) {
          gap <- if (region_name %in% names(CENTRAL_REGION_GAPS)) suppressWarnings(as.numeric(CENTRAL_REGION_GAPS[[region_name]])) else 0
          if (is.finite(gap) && gap > 0) extra <- extra + gap
        }
      }
    }
  }
  one$x_pos <- as.numeric(x)
  one
}

x_scale_for_districts <- function(one) {
  ggplot2::scale_x_continuous(
    breaks = one$x_pos,
    labels = district_axis_labels(as.character(one$district_name)),
    expand = ggplot2::expansion(mult = c(0.01, 0.01))
  )
}

# 中央区の地域別短線用に、地域名・x範囲・中央値・地域全体値を作る。
# 地域全体値は calc_latest_overall_value() を使うため、人口・率などは自動再計算、
# average_age 等は上部 MANUAL_CENTRAL_REGION_VALUES の手入力を優先する。
build_central_region_reference_segments <- function(one, metric, value_col = metric) {
  if (!isTRUE(SHOW_CENTRAL_REGION_REFERENCE_LINES)) return(data.frame())
  if (!"x_pos" %in% names(one) || !identical(unique(as.character(one$ward_name))[1], "中央区")) return(data.frame())
  out <- lapply(names(CENTRAL_REGION_GROUPS), function(region_name) {
    members <- CENTRAL_REGION_GROUPS[[region_name]]
    r <- one[as.character(one$district_name) %in% members, , drop = FALSE]
    if (nrow(r) == 0) return(NULL)
    vals <- suppressWarnings(as.numeric(r[[value_col]]))
    median_value <- if (length(vals) == 0 || all(is.na(vals))) NA_real_ else stats::median(vals, na.rm = TRUE)
    overall_value <- calc_latest_overall_value(r, region_name, metric)
    xmin <- min(r$x_pos, na.rm = TRUE) - 0.42 + CENTRAL_REGION_REFERENCE_X_PADDING
    xmax <- max(r$x_pos, na.rm = TRUE) + 0.42 - CENTRAL_REGION_REFERENCE_X_PADDING
    data.frame(region_name = region_name, xmin = xmin, xmax = xmax,
               median_value = median_value, overall_value = overall_value,
               stringsAsFactors = FALSE)
  })
  out <- dplyr::bind_rows(out)
  out
}

regional_reference_layers <- function(seg) {
  layers <- list()
  if (is.null(seg) || nrow(seg) == 0) return(layers)
  med <- seg[is.finite(seg$median_value), , drop = FALSE]
  ov <- seg[is.finite(seg$overall_value), , drop = FALSE]
  if (nrow(med) > 0) {
    layers <- c(layers, list(ggplot2::geom_segment(
      data = med,
      ggplot2::aes(x = xmin, xend = xmax, y = median_value, yend = median_value),
      inherit.aes = FALSE,
      colour = REFERENCE_MEDIAN_COLOR,
      linewidth = REFERENCE_MEDIAN_LINEWIDTH * CENTRAL_REGION_REFERENCE_LINEWIDTH_FACTOR,
      linetype = REFERENCE_MEDIAN_LINETYPE
    )))
  }
  if (nrow(ov) > 0) {
    layers <- c(layers, list(ggplot2::geom_segment(
      data = ov,
      ggplot2::aes(x = xmin, xend = xmax, y = overall_value, yend = overall_value),
      inherit.aes = FALSE,
      colour = REFERENCE_OVERALL_COLOR,
      linewidth = REFERENCE_OVERALL_LINEWIDTH * CENTRAL_REGION_REFERENCE_LINEWIDTH_FACTOR,
      linetype = REFERENCE_OVERALL_LINETYPE
    )))
  }
  layers
}

reference_line_layers <- function(median_value, overall_value) {
  layers <- list()
  if (is.finite(median_value)) {
    layers <- c(layers, list(ggplot2::geom_hline(
      yintercept = median_value,
      colour = REFERENCE_MEDIAN_COLOR,
      linewidth = REFERENCE_MEDIAN_LINEWIDTH,
      linetype = REFERENCE_MEDIAN_LINETYPE
    )))
  }
  if (is.finite(overall_value)) {
    layers <- c(layers, list(ggplot2::geom_hline(
      yintercept = overall_value,
      colour = REFERENCE_OVERALL_COLOR,
      linewidth = REFERENCE_OVERALL_LINEWIDTH,
      linetype = REFERENCE_OVERALL_LINETYPE
    )))
  }
  layers
}

reference_caption <- function(overall_label = "地域全体値") {
  paste0("基準線：実線＝中央値／破線＝", overall_label)
}

# =========================
# 作図
# =========================

plot_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = PDF_FAMILY) +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "#E6E6E6", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.major = ggplot2::element_line(colour = "white", linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.35),
      axis.ticks.length = grid::unit(1.0, "mm"),
      axis.text.x = ggplot2::element_text(angle = 50, hjust = 1, vjust = 1, colour = "black"),
      axis.text.y = ggplot2::element_text(colour = "black"),
      plot.title = ggplot2::element_text(hjust = 0.5, face = "plain"),
      legend.position = "bottom"
    )
}

scale_y_with_room <- function(values, room = 0.18, include_zero = TRUE) {
  values <- suppressWarnings(as.numeric(values))
  values <- values[is.finite(values)]
  if (length(values) == 0) return(c(0, 1))
  lo <- min(values)
  hi <- max(values)
  if (isTRUE(include_zero)) lo <- min(0, lo)
  span <- hi - lo
  if (!is.finite(span) || span <= 0) span <- max(abs(hi), 1)
  c(lo - span * 0.05, hi + span * room)
}

fixed_top_y <- function(limits, ratio = 0.955) {
  limits <- suppressWarnings(as.numeric(limits))
  if (length(limits) != 2 || any(!is.finite(limits))) return(NA_real_)
  limits[1] + diff(limits) * ratio
}

district_axis_labels <- function(x) {
  x <- as.character(x)
  out <- sub("地区$", "", x)

  hit <- x %in% names(DISTRICT_DISPLAY_LABEL_MAP)
  out[hit] <- sub("地区$", "", unname(DISTRICT_DISPLAY_LABEL_MAP[x[hit]]))
  out
}

make_alternating_cud_palette <- function(n) {
  if (n <= 0) return(character(0))
  rep(c(PIE_ALTERNATING_COLOR_1, PIE_ALTERNATING_COLOR_2), length.out = n)
}

plot_latest_total_bar <- function(d, ward) {
  one <- d[d$ward_name == ward, , drop = FALSE]
  one <- add_plot_x_positions(one, ward)
  y_lim <- scale_y_with_room(one$total_population, room = 0.42, include_zero = TRUE)
  if (!"total_population_share_pct" %in% names(one)) {
    ward_total <- sum(one$total_population, na.rm = TRUE)
    one$total_population_share_pct <- ifelse(
      is.na(one$total_population) | !is.finite(ward_total) | ward_total <= 0,
      NA_real_, one$total_population / ward_total * 100
    )
  }
  one$label_population <- fmt_int(one$total_population, "人")
  one$label_share <- fmt_pct(one$total_population_share_pct, 2)
  top_y <- fixed_top_y(y_lim, 0.955)
  row_gap <- diff(y_lim) * 0.055
  one$label_share_y <- top_y
  one$label_population_y <- top_y - row_gap
  median_value <- stats::median(one$total_population, na.rm = TRUE)
  overall_value <- calc_latest_overall_value(one, ward, "total_population")
  region_seg <- build_central_region_reference_segments(one, "total_population", "total_population")
  ggplot2::ggplot(one, ggplot2::aes(x = x_pos, y = total_population)) +
    ggplot2::geom_col(width = 0.65, fill = "#4C78A8", colour = "#000000", linewidth = 0.25) +
    reference_line_layers(median_value, overall_value) +
    regional_reference_layers(region_seg) +
    ggplot2::geom_text(ggplot2::aes(y = label_share_y, label = label_share), size = TOP_VALUE_LABEL_SIZE, angle = TOP_VALUE_LABEL_ANGLE, hjust = 0, vjust = 0) +
    ggplot2::geom_text(ggplot2::aes(y = label_population_y, label = label_population), size = TOP_VALUE_LABEL_SIZE, angle = TOP_VALUE_LABEL_ANGLE, hjust = 0, vjust = 0) +
    x_scale_for_districts(one) +
    ggplot2::scale_y_continuous(labels = scales::comma, limits = y_lim, expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::labs(title = paste0(ward, "：地区別総人口 ", LATEST_YYYY_MM), x = NULL, y = "総人口（人）", caption = reference_caption("地区平均")) +
    plot_theme()
}

plot_latest_single_line <- function(d, ward, metric, title, ylab, shape_value, digits = 2, suffix = "") {
  one <- d[d$ward_name == ward, , drop = FALSE]
  one <- add_plot_x_positions(one, ward)
  one$value <- parse_num(one[[metric]])
  one$label <- fmt_num(one$value, digits = digits, suffix = suffix)
  y_lim <- scale_y_with_room(one$value, room = 0.34, include_zero = FALSE)
  one$label_y <- fixed_top_y(y_lim, 0.945)
  median_value <- stats::median(one$value, na.rm = TRUE)
  overall_value <- calc_latest_overall_value(one, ward, metric)
  region_seg <- build_central_region_reference_segments(one, metric, "value")
  ggplot2::ggplot(one, ggplot2::aes(x = x_pos, y = value, group = 1)) +
    reference_line_layers(median_value, overall_value) +
    regional_reference_layers(region_seg) +
    ggplot2::geom_line(linewidth = 0.8, colour = "#000000") +
    ggplot2::geom_point(shape = shape_value, size = 3.2, stroke = 1.0, colour = "#000000") +
    ggplot2::geom_text(ggplot2::aes(y = label_y, label = label), size = TOP_VALUE_LABEL_SIZE, angle = TOP_VALUE_LABEL_ANGLE, hjust = 0, vjust = 0) +
    x_scale_for_districts(one) +
    ggplot2::scale_y_continuous(limits = y_lim, expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::labs(title = paste0(ward, "：", title, " ", LATEST_YYYY_MM), x = NULL, y = ylab, caption = reference_caption()) +
    plot_theme()
}

plot_latest_ratio_all <- function(d, ward) {
  one <- d[d$ward_name == ward, , drop = FALSE]
  one <- add_plot_x_positions(one, ward)
  metric_cols <- c("ratio_ageing", "ratio_late", "ratio_dep", "ratio_dep_youth", "ratio_dep_old")
  labels <- c(
    ratio_ageing = "高齢化率", ratio_late = "後期高齢化率", ratio_dep = "従属人口比率",
    ratio_dep_youth = "年少従属人口比率", ratio_dep_old = "老年従属人口比率"
  )
  shape_values <- c(ratio_ageing = 21, ratio_late = 22, ratio_dep = 23, ratio_dep_youth = 24, ratio_dep_old = 25)
  dl <- one |>
    dplyr::select(district_name, x_pos, dplyr::all_of(metric_cols)) |>
    tidyr::pivot_longer(-c(district_name, x_pos), names_to = "metric", values_to = "value")
  dl$value <- parse_num(dl$value)
  dl$metric <- factor(dl$metric, levels = metric_cols, labels = labels[metric_cols])
  dl$metric_key <- factor(as.character(dl$metric), levels = labels[metric_cols])
  dl$label <- fmt_pct(dl$value, digits = 2)

  y_lim <- scale_y_with_room(dl$value, room = 0.46, include_zero = TRUE)
  row_gap <- diff(y_lim) * 0.050
  top <- fixed_top_y(y_lim, 0.955)
  dl$label_y <- top - (as.integer(dl$metric_key) - 1L) * row_gap

  median_refs <- data.frame(metric = metric_cols,
    value = vapply(metric_cols, function(m) stats::median(parse_num(one[[m]]), na.rm = TRUE), numeric(1)), stringsAsFactors = FALSE)
  overall_refs <- data.frame(metric = metric_cols,
    value = vapply(metric_cols, function(m) calc_latest_overall_value(one, ward, m), numeric(1)), stringsAsFactors = FALSE)
  median_refs <- median_refs[is.finite(median_refs$value), , drop = FALSE]
  overall_refs <- overall_refs[is.finite(overall_refs$value), , drop = FALSE]

  region_seg <- dplyr::bind_rows(lapply(metric_cols, function(m) {
    z <- build_central_region_reference_segments(one, m, m)
    if (nrow(z) > 0) z$metric <- m
    z
  }))
  ggplot2::ggplot(dl, ggplot2::aes(x = x_pos, y = value, group = metric_key, colour = metric_key, fill = metric_key, shape = metric_key)) +
    ggplot2::geom_hline(data = median_refs, ggplot2::aes(yintercept = value), inherit.aes = FALSE, colour = REFERENCE_MEDIAN_COLOR, linewidth = REFERENCE_MEDIAN_LINEWIDTH, linetype = REFERENCE_MEDIAN_LINETYPE) +
    ggplot2::geom_hline(data = overall_refs, ggplot2::aes(yintercept = value), inherit.aes = FALSE, colour = REFERENCE_OVERALL_COLOR, linewidth = REFERENCE_OVERALL_LINEWIDTH, linetype = REFERENCE_OVERALL_LINETYPE) +
    regional_reference_layers(region_seg) +
    ggplot2::geom_line(linewidth = 0.75) +
    ggplot2::geom_point(size = 3.0, stroke = 0.85) +
    ggplot2::geom_text(ggplot2::aes(y = label_y, label = label), size = 2.25, angle = TOP_VALUE_LABEL_ANGLE, hjust = 0, vjust = 0, show.legend = FALSE) +
    x_scale_for_districts(one) +
    ggplot2::scale_shape_manual(values = stats::setNames(unname(shape_values), labels[metric_cols])) +
    ggplot2::scale_y_continuous(limits = y_lim, expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::labs(title = paste0(ward, "：地区別主要人口比率 ", LATEST_YYYY_MM), x = NULL, y = "比率（%）", colour = NULL, fill = NULL, shape = NULL, caption = reference_caption()) +
    plot_theme(base_size = 10)
}

plot_population_share_pie_group <- function(d, group_name, district_names) {
  one <- d[d$district_name %in% district_names, , drop = FALSE]
  if (nrow(one) == 0) stop("円グラフ用データがありません: ", group_name, call. = FALSE)
  one$district_order_group <- match(one$district_name, district_names)
  one <- one[order(one$district_order_group), , drop = FALSE]
  denom <- sum(one$total_population, na.rm = TRUE)
  if (!is.finite(denom) || denom <= 0) stop("円グラフ用の総人口合計が不正です: ", group_name, call. = FALSE)
  one$share <- one$total_population / denom
  one$ymax <- cumsum(one$share)
  one$ymin <- dplyr::lag(one$ymax, default = 0)
  one$mid <- (one$ymax + one$ymin) / 2
  one$district_name <- factor(one$district_name, levels = district_names)
  one$district_label <- district_axis_labels(as.character(one$district_name))
  one$label <- paste0(one$district_label, "\n", fmt_int(one$total_population, "人"), "\n", fmt_pct(one$share * 100, 2))
  pal <- make_alternating_cud_palette(nrow(one))
  names(pal) <- levels(one$district_name)
  label_size <- if (nrow(one) >= 30) 1.75 else if (nrow(one) >= 15) 2.0 else 2.45
  label_x <- if (nrow(one) >= 30) 1.16 else if (nrow(one) >= 15) 1.03 else 0.84

  ggplot2::ggplot(one) +
    ggplot2::geom_rect(ggplot2::aes(ymax = ymax, ymin = ymin, xmax = 1, xmin = 0, fill = district_name), colour = "white", linewidth = 0.18) +
    # 円周上の地区・ラベルは反時計回りに展開する。
    ggplot2::coord_polar(theta = "y", direction = 1, clip = "off") +
    ggplot2::scale_fill_manual(values = pal, guide = "none") +
    ggplot2::geom_text(ggplot2::aes(x = label_x, y = mid, label = label), size = label_size, lineheight = 0.90, check_overlap = FALSE) +
    ggplot2::labs(title = paste0(group_name, "：地区別人口構成比 ", LATEST_YYYY_MM)) +
    ggplot2::theme_void(base_family = PDF_FAMILY) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.title = ggplot2::element_text(hjust = 0.5, size = 14),
      plot.margin = ggplot2::margin(t = 15, r = 60, b = 15, l = 60, unit = "pt")
    )
}

plot_latest_population_share_pie <- function(d, ward) {
  one <- d[d$ward_name == ward, , drop = FALSE]
  district_names <- as.character(one$district_name[order(one$district_order)])
  plot_population_share_pie_group(d, ward, district_names)
}

plot_population_change_bar <- function(d, ward, metric_key) {
  one <- d[d$ward_name == ward & d$metric_key == metric_key, , drop = FALSE]
  if (nrow(one) == 0) stop("増減率データがありません: ", ward, " / ", metric_key, call. = FALSE)
  one <- one[order(one$district_order), , drop = FALSE]
  one$x_pos <- add_plot_x_positions(one, ward)$x_pos
  metric_label <- one$metric_label[1]
  one$label <- ifelse(is.na(one$population_change_rate), "NA", ifelse(one$population_change_rate >= 0, paste0("+", fmt_pct(one$population_change_rate, 2)), fmt_pct(one$population_change_rate, 2)))
  one$label_y <- fixed_top_y(CHANGE_RATE_Y_LIMITS, 0.955)
  one$change_direction <- ifelse(is.na(one$population_change_rate), "missing", ifelse(one$population_change_rate >= 0, "plus", "minus"))
  one$change_direction <- factor(one$change_direction, levels = c("plus", "minus", "missing"))
  median_value <- stats::median(one$population_change_rate, na.rm = TRUE)
  base_total <- safe_sum(one$base_population_adjusted)
  compare_total <- safe_sum(one$compare_population)
  overall_value <- if (!is.finite(base_total) || base_total <= 0 || !is.finite(compare_total)) NA_real_ else (compare_total - base_total) / base_total * 100

  region_seg <- data.frame()
  if (identical(as.character(ward), "中央区") && isTRUE(SHOW_CENTRAL_REGION_REFERENCE_LINES)) {
    region_seg <- dplyr::bind_rows(lapply(names(CENTRAL_REGION_GROUPS), function(region_name) {
      r <- one[as.character(one$district_name) %in% CENTRAL_REGION_GROUPS[[region_name]], , drop = FALSE]
      if (nrow(r) == 0) return(NULL)
      vals <- r$population_change_rate
      med <- if (all(is.na(vals))) NA_real_ else stats::median(vals, na.rm = TRUE)
      b <- safe_sum(r$base_population_adjusted); c <- safe_sum(r$compare_population)
      ov <- if (!is.finite(b) || b <= 0 || !is.finite(c)) NA_real_ else (c - b) / b * 100
      data.frame(region_name = region_name,
        xmin = min(r$x_pos) - 0.42 + CENTRAL_REGION_REFERENCE_X_PADDING,
        xmax = max(r$x_pos) + 0.42 - CENTRAL_REGION_REFERENCE_X_PADDING,
        median_value = med, overall_value = ov, stringsAsFactors = FALSE)
    }))
  }

  ggplot2::ggplot(one, ggplot2::aes(x = x_pos, y = population_change_rate)) +
    reference_line_layers(median_value, overall_value) +
    regional_reference_layers(region_seg) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.55, colour = "#000000") +
    ggplot2::geom_col(ggplot2::aes(fill = change_direction), width = 0.65, colour = "#000000", linewidth = 0.25) +
    ggplot2::scale_fill_manual(values = c(plus = CHANGE_RATE_POSITIVE_FILL, minus = CHANGE_RATE_NEGATIVE_FILL, missing = "#999999"), guide = "none", drop = FALSE) +
    ggplot2::geom_text(ggplot2::aes(y = label_y, label = label), size = TOP_VALUE_LABEL_SIZE, angle = TOP_VALUE_LABEL_ANGLE, hjust = 0, vjust = 0) +
    x_scale_for_districts(one) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%"), limits = CHANGE_RATE_Y_LIMITS,
      breaks = CHANGE_RATE_Y_BREAKS, minor_breaks = CHANGE_RATE_Y_MINOR_BREAKS, expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::labs(title = paste0(ward, "：地区別", metric_label, "増減率 ", BASE_YYYY_MM, "→", COMPARE_YYYY_MM),
      subtitle = "現行3区の地区構成に基づく比較。萩丘地区の2006-04人口は補正ルールにより花川地区を加算。",
      x = NULL, y = "増減率（%）", caption = reference_caption("地域全体の増減率")) +
    plot_theme() +
    ggplot2::theme(panel.grid.minor.y = ggplot2::element_line(colour = "white", linewidth = 0.22), panel.grid.minor.x = ggplot2::element_blank())
}

save_plot_all_formats <- function(p, run_root, chart_dir, ward, file_stem, width = PLOT_WIDTH_IN, height = PLOT_HEIGHT_IN) {
  out_paths <- character(0)
  chart_dir_out <- ascii_slug(chart_dir)
  ward_dir_out <- ascii_slug(ward)
  file_stem_out <- ascii_slug(file_stem)

  for (fmt in PLOT_OUTPUT_FORMATS) {
    if (fmt == "svg" && !ensure_package("svglite", stop_if_missing = FALSE)) {
      warning("svglite がないため SVG をスキップします。install.packages('svglite') で有効化できます。")
      next
    }

    out_dir <- file.path(run_root, fmt, chart_dir_out, ward_dir_out)
    mkdir_p(out_dir)
    path <- file.path(out_dir, paste0(file_stem_out, ".", fmt))

    # ggsave/svglite/cairo が日本語・長大パスを直接開けないことがあるため、
    # ASCIIだけの短い一時ファイルへ保存してから、最終出力先へコピーする。
    tmp_path <- file.path(tempdir(), paste0("pop52_", format(Sys.time(), "%Y%m%d%H%M%OS3"), "_", sample.int(999999L, 1L), ".", fmt))
    tmp_path <- normalizePath(tmp_path, winslash = "/", mustWork = FALSE)

    if (fmt == "pdf") {
      device_fun <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
      ggplot2::ggsave(filename = tmp_path, plot = p, width = width, height = height, units = "in", device = device_fun, family = PDF_FAMILY, bg = "white")
    } else if (fmt == "png") {
      ggplot2::ggsave(filename = tmp_path, plot = p, width = width, height = height, units = "in", dpi = PNG_DPI, bg = "white")
    } else if (fmt == "svg") {
      ggplot2::ggsave(filename = tmp_path, plot = p, width = width, height = height, units = "in", device = "svg", bg = "white")
    } else {
      warning("未対応形式のためスキップします: ", fmt)
      next
    }

    copy_from_temp(tmp_path, path)
    try(unlink(tmp_path), silent = TRUE)
    out_paths <- c(out_paths, norm_path(path))
  }
  out_paths
}

# =========================
# 実行
# =========================

RUN_ID <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
RUN_ROOT <- .population$figure_path(OUTPUT_ROOT_NAME, RUN_ID)
mkdir_p(RUN_ROOT)
mkdir_p(file.path(RUN_ROOT, "csv"))
mkdir_p(file.path(RUN_ROOT, "audit"))

console_box("52工程 区別・地区別最新図表と2006-2026増減率図表の作成を開始", c(
  paste0("PROJECT_ROOT: ", PROJECT_ROOT),
  paste0("BASE_YYYY_MM: ", BASE_YYYY_MM),
  paste0("COMPARE_YYYY_MM: ", COMPARE_YYYY_MM),
  paste0("LATEST_YYYY_MM: ", LATEST_YYYY_MM),
  paste0("RUN_ROOT: ", RUN_ROOT),
  "plot path mode: ASCII chart folders + temporary device save"
))

input41 <- read_41_manifest(INPUT_41_RUN_DIR)
all_needed_districts <- unique(c(unlist(CURRENT_WARD_DISTRICTS, use.names = FALSE), ADDITIONAL_SOURCE_DISTRICTS_FOR_ADJUSTMENT))
pop <- read_population_indicators(input41$manifest, all_needed_districts)
age5 <- read_population_age5(input41$manifest, all_needed_districts)
hh_info <- read_households_from_42(INPUT_HOUSEHOLD_RUN_DIR)
rules_info <- read_adjustment_rules()

latest_metrics <- make_latest_metrics(pop, hh_info$data)
join_check <- make_join_check_households(latest_metrics)
change_df <- make_population_change(pop, age5, rules_info$data)
adjustment_applied <- change_df[change_df$adjustment_type != "none", , drop = FALSE]

write_csv_utf8_bom(latest_metrics, file.path(RUN_ROOT, "csv", "latest_ward_district_metrics.csv"))
write_csv_utf8_bom(join_check, file.path(RUN_ROOT, "csv", "join_check_households.csv"))
write_csv_utf8_bom(change_df, file.path(RUN_ROOT, "csv", "population_change_2006_2026.csv"))
write_csv_utf8_bom(adjustment_applied, file.path(RUN_ROOT, "csv", "population_change_adjustment_applied.csv"))

created_files <- character(0)
for (ward in TARGET_WARDS) {
  console_box("作図", c(paste0("ward: ", ward)), status = "info")

  created_files <- c(created_files, save_plot_all_formats(
    plot_latest_total_bar(latest_metrics, ward), RUN_ROOT,
    "01_地区別総人口棒", ward,
    paste0("01_", safe_filename(ward), "__地区別総人口棒__", LATEST_YYYY_MM)
  ))
  created_files <- c(created_files, save_plot_all_formats(
    plot_latest_single_line(latest_metrics, ward, "average_age", "地区別平均年齢", "平均年齢（歳）", shape_value = 3, digits = 2, suffix = "歳"), RUN_ROOT,
    "02_地区別平均年齢折れ線", ward,
    paste0("02_", safe_filename(ward), "__地区別平均年齢折れ線__", LATEST_YYYY_MM)
  ))
  created_files <- c(created_files, save_plot_all_formats(
    plot_latest_single_line(latest_metrics, ward, "average_household_members", "地区別平均世帯員", "平均世帯員（人/世帯）", shape_value = 4, digits = 2, suffix = "人"), RUN_ROOT,
    "03_地区別平均世帯員折れ線", ward,
    paste0("03_", safe_filename(ward), "__地区別平均世帯員折れ線__", LATEST_YYYY_MM)
  ))
  created_files <- c(created_files, save_plot_all_formats(
    plot_latest_ratio_all(latest_metrics, ward), RUN_ROOT,
    "04_地区別主要人口比率まとめ", ward,
    paste0("04_", safe_filename(ward), "__地区別主要人口比率まとめ__", LATEST_YYYY_MM)
  ))
  created_files <- c(created_files, save_plot_all_formats(
    plot_latest_population_share_pie(latest_metrics, ward), RUN_ROOT,
    "05_地区別人口構成比円", ward,
    paste0("05_", safe_filename(ward), "__地区別人口構成比円__", LATEST_YYYY_MM),
    width = PIE_WIDTH_IN, height = PIE_HEIGHT_IN
  ))
  for (i in seq_len(nrow(CHANGE_METRICS))) {
    metric_key <- CHANGE_METRICS$metric_key[i]
    file_slug <- CHANGE_METRICS$file_slug[i]
    created_files <- c(created_files, save_plot_all_formats(
      plot_population_change_bar(change_df, ward, metric_key), RUN_ROOT,
      paste0("06_地区別人口増減率_2006-2026_", file_slug), ward,
      paste0("06_", safe_filename(ward), "__", file_slug, "_change_rate__", BASE_YYYY_MM, "_to_", COMPARE_YYYY_MM)
    ))
  }
}

for (region_name in names(REGIONAL_PIE_GROUPS)) {
  created_files <- c(created_files, save_plot_all_formats(
    plot_population_share_pie_group(latest_metrics, region_name, REGIONAL_PIE_GROUPS[[region_name]]), RUN_ROOT,
    "05_地域別人口構成比円", region_name,
    paste0("05_", safe_filename(region_name), "__地域別人口構成比円__", LATEST_YYYY_MM),
    width = PIE_WIDTH_IN, height = PIE_HEIGHT_IN
  ))
}

manifest <- list(
  script = basename(SCRIPT_PATH %||% "52_export_ward_district_latest_change_plots_v1.R"),
  version = "v1.2.1-central-region-spacing-and-reference-segments",
  created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
  project_root = PROJECT_ROOT,
  run_root = norm_path(RUN_ROOT),
  input_41_run_dir = input41$run_dir,
  input_41_manifest = input41$manifest_path,
  input_age5_rows = nrow(age5),
  input_household_run_dir = hh_info$run_dir,
  input_household_file = hh_info$path,
  adjustment_rules_path = rules_info$path,
  base_yyyy_mm = BASE_YYYY_MM,
  compare_yyyy_mm = COMPARE_YYYY_MM,
  latest_yyyy_mm = LATEST_YYYY_MM,
  target_wards = TARGET_WARDS,
  current_ward_districts = CURRENT_WARD_DISTRICTS,
  regional_pie_groups = REGIONAL_PIE_GROUPS,
  central_region_groups = CENTRAL_REGION_GROUPS,
  central_region_gaps = CENTRAL_REGION_GAPS,
  central_district_display_labels = stats::setNames(paste0(CENTRAL_DISTRICT_CIRCLED_NUMBERS, CENTRAL_DISTRICT_ORDER), CENTRAL_DISTRICT_ORDER),
  note = c(
    "2006年時点には中央区・浜名区は存在しないため、現行3区の地区構成に基づき地区単位で比較する。",
    "初期補正ルールでは、中央区・萩丘地区の2006-04人口に花川地区の2006-04人口を加算する。",
    "中央区35地区は利用者指定順（①中央地区～㉟可美地区）で固定し、図表ラベルにも丸数字を付与する。",
    "増減率図は総人口・0〜4歳人口・0〜14歳人口・15〜64歳人口・65歳以上人口・75歳以上人口を出力する。",
    "増減率図のy軸は -100〜250% に固定し、主目盛は50%刻み、補助グリッドは25%刻みとする。",
    "値ラベルは棒・点に追随させず、panel上端側の固定行へ配置する。",
    "地区別総人口棒では、人口値に加えて区内総人口に対する構成比を小数第2位まで併記する。"
  ),
  created_files_count = length(created_files),
  created_files = created_files
)
jsonlite::write_json(manifest, file.path(RUN_ROOT, "audit", "process_manifest.json"), pretty = TRUE, auto_unbox = TRUE, null = "null")

console_box("52工程 完了", c(
  paste0("created_files: ", length(created_files)),
  paste0("csv: ", norm_path(file.path(RUN_ROOT, "csv"))),
  paste0("manifest: ", norm_path(file.path(RUN_ROOT, "audit", "process_manifest.json")))
), status = "ok")

if (isTRUE(OPEN_OUTPUT_DIR_AFTER_EXPORT)) {
  try(utils::browseURL(norm_path(RUN_ROOT)), silent = TRUE)
}
