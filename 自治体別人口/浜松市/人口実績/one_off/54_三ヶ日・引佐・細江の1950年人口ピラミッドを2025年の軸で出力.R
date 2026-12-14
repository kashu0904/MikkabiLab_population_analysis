# -*- coding: UTF-8 -*-
# 54_三ヶ日・引佐・細江の1950年人口ピラミッドを2025年の軸で出力.R
# v1.0.0
#
# 目的:
#   1950年の三ヶ日町・引佐町・細江町の男女別5歳階級人口を直接入力し、
#   41工程の2025-04人口ピラミッドと同じ横軸目盛で、1950年人口ピラミッドを出力する。
#
# 方針:
#   - 描画設定、地区フォルダ名、manifest出力は53工程に寄せる。
#   - 1950年データはこのスクリプト内に直書きする。
#   - 横軸は、41工程 population_age5 RDS から取得した2025-04の各地区男女別5歳階級人口で決める。
#   - 標準出力は絶対数(count)のみ。
#   - PNGは白背景・透明背景の両方を出す。
#
# 出力先:
#   data/exports/54_1950_district_population_pyramids_count_2025_axis/<RUN_ID>/
#
# 前提:
#   data/exports/41_area_csv_rds/<run>/audit/export_manifest.csv
#   が存在し、population_age5 のRDSがmanifestに登録されていること。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"

# =========================
# 設定
# =========================

if (!exists("PROJECT_ROOT")) PROJECT_ROOT <- NULL
if (!exists("INPUT_41_RUN_DIR")) INPUT_41_RUN_DIR <- NULL
INPUT_41_RUN_DIR <- .population$input("41", INPUT_41_RUN_DIR)

# この3地区だけ出す。1950年の町名は、現行の地区名に合わせる。
P54_TARGET_DISTRICTS <- c("三ヶ日地区", "引佐地区", "細江地区")

# 横軸の基準。通常は2025年4月で固定。
P54_AXIS_BASE_YYYY_MM <- "2025-04"

# 横軸モード。
# "base_2025" = 2025年人口ピラミッドと同じ横軸目盛にする。
# "common_1950_2025" = 1950と2025の最大値を含む共通横軸にする。バーがはみ出す場合はこちら。
P54_COUNT_AXIS_MODE <- "base_2025"

# 出力形式。
P54_OUTPUT_FORMATS <- c("pdf")

# PNG背景。"white" と "transparent" の両方を標準出力。
P54_PNG_BACKGROUNDS <- c("white", "transparent")

# 標準は絶対数のみ。割合も必要なら c("count", "percent") にする。
P54_VALUE_MODES <- c("count")

# 図のサイズ・解像度。53工程と同じ思想で固定する。
P54_WIDTH_IN <- 5.0
P54_HEIGHT_IN <- 5.2
P54_PNG_DPI <- 300

# フォント。Windows想定ならMeiryo。
P54_FONT_FAMILY <- "Meiryo"
P54_PDF_FAMILY <- "Japan1GothicBBB"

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
ensure_package("svglite")
ensure_package("pyramid")

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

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
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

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

find_project_root <- function() {
  cands <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  cands <- cands[vapply(cands, function(x) has_download_script(x) || has_41_root(x), logical(1))]
  if (length(cands) > 0) return(cands[1])

  shallow <- unique(c(SCRIPT_DIR, getwd(), "C:/Users/pirat/Documents/MikkabiLab_population_analysis"))
  for (sr in shallow) {
    if (!dir.exists(sr)) next
    found <- list.dirs(sr, recursive = TRUE, full.names = TRUE)
    found <- found[vapply(found, function(x) has_41_root(x) || has_download_script(x), logical(1))]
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
  if (nzchar(pr) && dir.exists(pr) && (has_41_root(pr) || has_download_script(pr))) {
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
  tryCatch({
    utils::write.csv(df, con, row.names = FALSE, na = "", fileEncoding = "")
    ok <- TRUE
  }, finally = try(close(con), silent = TRUE))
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
    "三ヶ日地区" = "mikkabi",
    "引佐地区" = "inasa",
    "細江地区" = "hosoe"
  )
  y <- unname(map[x])
  miss <- is.na(y) | !nzchar(y)
  y[miss] <- safe_file_name(x[miss])
  y <- iconv(y, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "_")
  y <- gsub("[^A-Za-z0-9_-]+", "_", y)
  y <- gsub("_+", "_", y)
  y <- gsub("^_|_$", "", y)
  ifelse(nzchar(y), y, "area")
}

# 53工程と同じ地区順・地区フォルダ名を使う。
P54_DISTRICT_OUTPUT_AREAS <- c(
  "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区",
  "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区",
  "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区",
  "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区", "花川地区"
)
P54_DISTRICT_OUTPUT_ORDER <- setNames(seq_along(P54_DISTRICT_OUTPUT_AREAS), P54_DISTRICT_OUTPUT_AREAS)

p54_ordered_area_folder <- function(area_name) {
  area_name <- as.character(area_name)
  no <- unname(P54_DISTRICT_OUTPUT_ORDER[area_name])
  if (length(no) == 1 && !is.na(no)) {
    return(paste0(sprintf("%02d", as.integer(no)), "_", safe_file_name(area_name)))
  }
  safe_file_name(area_name)
}

p54_sort_districts <- function(x) {
  x <- unique(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) return(character(0))
  ord <- unname(P54_DISTRICT_OUTPUT_ORDER[x])
  ord[is.na(ord)] <- 9999L
  x[order(ord, x)]
}

# =========================
# 41工程 manifest / RDS 読み込み
# =========================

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

manifest_rds <- function(mf, label_candidates, export_districts = character(0)) {
  labs <- as.character(label_candidates)
  x <- mf[mf$file_type == "rds" & mf$export_file_label %in% labs, , drop = FALSE]
  if (nrow(x) == 0) {
    pattern <- paste(labs, collapse = "|")
    x <- mf[mf$file_type == "rds" & grepl(pattern, mf$export_file_label, ignore.case = TRUE), , drop = FALSE]
  }
  if (length(export_districts) > 0 && "export_district_name" %in% names(x)) {
    x <- x[x$export_district_name %in% export_districts, , drop = FALSE]
  }
  if (nrow(x) == 0) return(x)
  ord <- seq_len(nrow(x))
  if ("output_order_no" %in% names(x)) ord <- suppressWarnings(as.integer(x$output_order_no))
  name_ord <- if ("export_district_name" %in% names(x)) x$export_district_name else rep("", nrow(x))
  x[order(ord, name_ord), , drop = FALSE]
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

p54_col_or_default <- function(df, col, default = NA_character_) {
  if (col %in% names(df)) out <- df[[col]] else out <- rep(default, nrow(df))
  if (length(out) == 0 && nrow(df) > 0) out <- rep(default, nrow(df))
  out
}

p54_first_available_col <- function(df, cols, default = NA_character_) {
  for (col in cols) if (col %in% names(df)) return(p54_col_or_default(df, col, default))
  rep(default, nrow(df))
}

p54_manifest_available_districts <- function(mf, label_candidates) {
  rows <- manifest_rds(mf, label_candidates)
  if (nrow(rows) == 0 || !"export_district_name" %in% names(rows)) return(character(0))
  p54_sort_districts(rows$export_district_name)
}

build_axis_base_age5_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  d$yyyy_mm <- as.character(p54_col_or_default(d, "yyyy_mm", NA_character_))
  d$sex <- as.character(p54_col_or_default(d, "sex", NA_character_))
  d$area_role <- as.character(p54_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(p54_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$age5_min <- suppressWarnings(as.integer(p54_col_or_default(d, "age5_min", NA_integer_)))
  d$age5_label <- as.character(p54_col_or_default(d, "age5_label", NA_character_))
  d$population <- suppressWarnings(as.numeric(p54_col_or_default(d, "population", NA_real_)))
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$export_district_name %in% P54_TARGET_DISTRICTS, , drop = FALSE]
  d <- d[d$yyyy_mm == P54_AXIS_BASE_YYYY_MM, , drop = FALSE]
  d <- d[d$sex %in% c("male", "female", "total"), , drop = FALSE]
  d
}

# =========================
# 1950年データ直入力
# =========================

P54_AGE5_MIN <- c(0, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95)
P54_AGE5_LABEL <- c("0~4", "5~9", "10~14", "15~19", "20~24", "25~29", "30~34", "35~39", "40~44", "45~49", "50~54", "55~59", "60~64", "65~69", "70~74", "75~79", "80~84", "85~89", "90~94", "95~")

p54_sex_rows_1950 <- function(area_name, source_town_name, sex, reported_total, values) {
  values <- suppressWarnings(as.numeric(values))
  if (length(values) > length(P54_AGE5_MIN)) {
    extra <- values[(length(P54_AGE5_MIN) + 1):length(values)]
    if (all(is.na(extra) | extra == 0)) {
      warning(sprintf("%s %s は年齢階級値が%d個あります。末尾の余分な0を削って20階級として処理します。", source_town_name, sex, length(values)))
      values <- values[seq_along(P54_AGE5_MIN)]
    } else {
      stop(sprintf("%s %s の年齢階級値が%d個あります。20階級にしてください。", source_town_name, sex, length(values)), call. = FALSE)
    }
  }
  if (length(values) < length(P54_AGE5_MIN)) {
    stop(sprintf("%s %s の年齢階級値が%d個しかありません。20階級にしてください。", source_town_name, sex, length(values)), call. = FALSE)
  }
  reported_total <- suppressWarnings(as.numeric(reported_total))
  calculated_total <- sum(values, na.rm = TRUE)
  if (is.finite(reported_total) && abs(calculated_total - reported_total) > 0.5) {
    warning(sprintf("%s %s の総数が一致しません。記載総数=%s、階級合計=%s。階級合計を描画に使います。", source_town_name, sex, reported_total, calculated_total))
  }
  data.frame(
    yyyy_mm = "1950-10",
    year = 1950L,
    sex = sex,
    area_role = "district_total",
    export_district_name = area_name,
    source_town_name_1950 = source_town_name,
    age5_min = P54_AGE5_MIN,
    age5_label = P54_AGE5_LABEL,
    population = values,
    reported_sex_total = reported_total,
    calculated_sex_total = calculated_total,
    stringsAsFactors = FALSE
  )
}

build_1950_age5_df <- function() {
  sex_rows <- dplyr::bind_rows(
    p54_sex_rows_1950("引佐地区", "引佐町", "male", 9010, c(1144, 1277, 1046, 651, 663, 755, 517, 388, 419, 458, 391, 390, 260, 245, 186, 137, 65, 13, 4, 1)),
    # 貼付データでは引佐町・女のみ末尾0が1個多い。上の関数で20階級に丸める。
    p54_sex_rows_1950("引佐地区", "引佐町", "female", 9147, c(1069, 1233, 1019, 571, 696, 670, 617, 504, 501, 432, 425, 346, 271, 264, 222, 182, 87, 28, 10, 0, 0)),
    p54_sex_rows_1950("三ヶ日地区", "三ヶ日町", "male", 8879, c(973, 1245, 1134, 740, 605, 663, 525, 410, 455, 439, 421, 344, 325, 246, 195, 102, 41, 12, 4, 0)),
    p54_sex_rows_1950("三ヶ日地区", "三ヶ日町", "female", 9384, c(912, 1207, 1139, 650, 744, 637, 586, 569, 561, 476, 442, 393, 322, 285, 213, 130, 70, 33, 13, 2)),
    p54_sex_rows_1950("細江地区", "細江町", "male", 7410, c(849, 1032, 901, 701, 539, 509, 410, 362, 375, 388, 320, 281, 244, 220, 151, 96, 22, 9, 1, 0)),
    p54_sex_rows_1950("細江地区", "細江町", "female", 7855, c(805, 1016, 899, 625, 619, 578, 541, 459, 459, 385, 330, 292, 254, 242, 171, 111, 48, 16, 3, 2))
  )

  total_rows <- dplyr::group_by(
    sex_rows,
    .data$yyyy_mm, .data$year, .data$area_role, .data$export_district_name,
    .data$source_town_name_1950, .data$age5_min, .data$age5_label
  )
  total_rows <- dplyr::summarise(
    total_rows,
    population = sum(.data$population, na.rm = TRUE),
    reported_sex_total = NA_real_,
    calculated_sex_total = NA_real_,
    .groups = "drop"
  )
  total_rows <- dplyr::mutate(total_rows, sex = "total")
  total_rows <- dplyr::select(total_rows, dplyr::all_of(names(sex_rows)))

  dplyr::bind_rows(sex_rows, total_rows)
}

# =========================
# 人口ピラミッド描画
# =========================

p54_pyramid_cfg <- list(
  width_in = P54_WIDTH_IN,
  height_in = P54_HEIGHT_IN,
  age_groups = P54_AGE5_LABEL,
  male_colors = c(rep("#00A0CD", 3), rep("#71C7D5", 10), rep("#00A0CD", 10)),
  female_colors = c(rep("#EE86A7", 3), rep("#F6BBC6", 10), rep("#EE86A7", 10)),
  cstep = 1,
  clab = "Age (years)",
  llab = "Male",
  rlab = "Female",
  font_family = P54_FONT_FAMILY,
  pdf_family = P54_PDF_FAMILY,
  percent_axis = 0:5,
  draw = list(cex_main = 1.5, cex_lab = 0.5, cex_axis = 0.5, cex = 0.5, lwd = 10),
  par = list(single_mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1, oma = c(0, 0, 0, 0), xpd = NA)
)

p54_make_count_axis_by_area <- function(axis_base_age5, age5_1950, target_areas) {
  res <- lapply(target_areas, function(area) {
    d_axis <- axis_base_age5[axis_base_age5$export_district_name == area & axis_base_age5$sex %in% c("male", "female"), , drop = FALSE]
    if (identical(P54_COUNT_AXIS_MODE, "common_1950_2025")) {
      d_1950 <- age5_1950[age5_1950$export_district_name == area & age5_1950$sex %in% c("male", "female"), , drop = FALSE]
      d_axis <- dplyr::bind_rows(d_axis, d_1950)
    }
    mx <- suppressWarnings(max(as.numeric(d_axis$population), na.rm = TRUE))
    if (!is.finite(mx) || mx <= 0) mx <- 1
    br <- pretty(c(0, mx), n = 5)
    br[br >= 0]
  })
  names(res) <- target_areas
  res
}

p54_axis_diagnostics <- function(axis_base_age5, age5_1950, count_axis_by_area, target_areas) {
  out <- lapply(target_areas, function(area) {
    d_2025 <- axis_base_age5[axis_base_age5$export_district_name == area & axis_base_age5$sex %in% c("male", "female"), , drop = FALSE]
    d_1950 <- age5_1950[age5_1950$export_district_name == area & age5_1950$sex %in% c("male", "female"), , drop = FALSE]
    axis <- count_axis_by_area[[area]] %||% numeric(0)
    max_2025 <- suppressWarnings(max(as.numeric(d_2025$population), na.rm = TRUE))
    max_1950 <- suppressWarnings(max(as.numeric(d_1950$population), na.rm = TRUE))
    axis_max <- suppressWarnings(max(axis, na.rm = TRUE))
    data.frame(
      area_name = area,
      axis_base_yyyy_mm = P54_AXIS_BASE_YYYY_MM,
      count_axis_mode = P54_COUNT_AXIS_MODE,
      max_age5_sex_population_2025 = ifelse(is.finite(max_2025), max_2025, NA_real_),
      max_age5_sex_population_1950 = ifelse(is.finite(max_1950), max_1950, NA_real_),
      axis_max = ifelse(is.finite(axis_max), axis_max, NA_real_),
      axis_ticks = paste(axis, collapse = ";"),
      max_1950_exceeds_axis_max = is.finite(max_1950) && is.finite(axis_max) && max_1950 > axis_max,
      stringsAsFactors = FALSE
    )
  })
  dplyr::bind_rows(out)
}

p54_prepare_pyramid_row <- function(age5_df, area_name, yyyy_mm = "1950-10", value_mode = c("count", "percent"), count_axis = NULL, percent_axis = 0:5) {
  value_mode <- match.arg(value_mode)
  d <- age5_df[age5_df$export_district_name == area_name & age5_df$yyyy_mm == yyyy_mm & age5_df$sex %in% c("male", "female", "total"), , drop = FALSE]
  if (nrow(d) == 0) return(NULL)

  d$age5_min <- suppressWarnings(as.integer(d$age5_min))
  d$population <- suppressWarnings(as.numeric(d$population))
  male <- d[d$sex == "male", , drop = FALSE]
  female <- d[d$sex == "female", , drop = FALSE]
  total <- d[d$sex == "total", , drop = FALSE]
  if (nrow(male) == 0 || nrow(female) == 0) return(NULL)

  male_vec <- setNames(male$population, male$age5_min)
  female_vec <- setNames(female$population, female$age5_min)
  total_vec <- setNames(total$population, total$age5_min)

  m <- as.numeric(male_vec[as.character(P54_AGE5_MIN)])
  f <- as.numeric(female_vec[as.character(P54_AGE5_MIN)])
  t <- as.numeric(total_vec[as.character(P54_AGE5_MIN)])
  m[is.na(m)] <- 0
  f[is.na(f)] <- 0
  t[is.na(t)] <- 0

  total_population <- sum(t, na.rm = TRUE)
  if (!is.finite(total_population) || total_population <= 0) {
    total_population <- sum(m, na.rm = TRUE) + sum(f, na.rm = TRUE)
  }

  if (identical(value_mode, "percent")) {
    left <- m / total_population * 100
    right <- f / total_population * 100
    axis <- percent_axis
  } else {
    left <- m
    right <- f
    axis <- count_axis %||% pretty(c(0, max(c(m, f), na.rm = TRUE)), n = 5)
  }

  list(
    title = area_name,
    yyyy_mm = yyyy_mm,
    source_kind = "direct_1950",
    value_mode = value_mode,
    total_population = total_population,
    left = left,
    right = right,
    axis = axis,
    max_left_right = max(c(left, right), na.rm = TRUE)
  )
}

p54_setup_pyramid_page <- function(cfg) {
  graphics::par(
    mfrow = cfg$par$single_mfrow,
    mar = cfg$par$mar,
    oma = cfg$par$oma,
    xpd = cfg$par$xpd,
    family = cfg$font_family,
    cex.main = cfg$draw$cex_main,
    cex.lab = cfg$draw$cex_lab,
    cex.axis = cfg$draw$cex_axis,
    cex = cfg$draw$cex
  )
  invisible(TRUE)
}

p54_draw_pyramid <- function(row, cfg) {
  pyramid::pyramids(
    Left = row$left,
    Right = row$right,
    Lcol = cfg$male_colors,
    Rcol = cfg$female_colors,
    Center = cfg$age_groups,
    Laxis = row$axis,
    Clab = cfg$clab,
    Llab = cfg$llab,
    Rlab = cfg$rlab,
    Cstep = cfg$cstep,
    main = row$title,
    lwd = cfg$draw$lwd
  )
}

p54_open_pdf_device <- function(pdf_path, cfg) {
  opened <- FALSE
  if (isTRUE(capabilities("cairo"))) {
    opened <- tryCatch({
      grDevices::cairo_pdf(filename = pdf_path, width = cfg$width_in, height = cfg$height_in, family = cfg$font_family, onefile = TRUE)
      TRUE
    }, error = function(e) FALSE)
  }
  if (!isTRUE(opened)) {
    grDevices::pdf(file = pdf_path, width = cfg$width_in, height = cfg$height_in, family = cfg$pdf_family, onefile = TRUE, paper = "special")
  }
  invisible(TRUE)
}

p54_export_pyramid <- function(row, output_base_noext, formats, cfg) {
  manifest <- list()
  n <- 0L
  for (fmt in formats) {
    if (fmt == "pdf") {
      path <- paste0(output_base_noext, ".pdf")
      mkdir_p(dirname(path))
      p54_open_pdf_device(path, cfg)
      p54_setup_pyramid_page(cfg)
      p54_draw_pyramid(row, cfg)
      grDevices::dev.off()
      n <- n + 1L
      manifest[[n]] <- data.frame(file_type = "pdf", png_background = NA_character_, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
    } else if (fmt == "png") {
      for (bg_name in P54_PNG_BACKGROUNDS) {
        bg <- if (identical(bg_name, "transparent")) "transparent" else "white"
        suffix <- if (identical(bg_name, "transparent")) "_transparent" else "_white"
        path <- paste0(output_base_noext, suffix, ".png")
        mkdir_p(dirname(path))
        grDevices::png(filename = path, width = cfg$width_in, height = cfg$height_in, units = "in", res = P54_PNG_DPI, bg = bg)
        p54_setup_pyramid_page(cfg)
        p54_draw_pyramid(row, cfg)
        grDevices::dev.off()
        n <- n + 1L
        manifest[[n]] <- data.frame(file_type = "png", png_background = bg_name, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
      }
    } else if (fmt == "svg") {
      path <- paste0(output_base_noext, ".svg")
      mkdir_p(dirname(path))
      svglite::svglite(file = path, width = cfg$width_in, height = cfg$height_in, bg = "white")
      p54_setup_pyramid_page(cfg)
      p54_draw_pyramid(row, cfg)
      grDevices::dev.off()
      n <- n + 1L
      manifest[[n]] <- data.frame(file_type = "svg", png_background = NA_character_, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
    } else {
      stop("未知の出力format: ", fmt, call. = FALSE)
    }
  }
  dplyr::bind_rows(manifest)
}

# =========================
# メイン処理
# =========================

PROJECT_ROOT <- if (is.null(PROJECT_ROOT)) .population$workspace else resolve_project_root(PROJECT_ROOT)
RUN_ID <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
RUN_ROOT <- .population$figure_path("54_1950_district_population_pyramids_count_2025_axis", RUN_ID)
mkdir_p(RUN_ROOT)
mkdir_p(file.path(RUN_ROOT, "audit"))
mkdir_p(file.path(RUN_ROOT, "csv"))
mkdir_p(file.path(RUN_ROOT, "plots"))

P54_TARGET_DISTRICTS <- p54_sort_districts(P54_TARGET_DISTRICTS)

console_box("54工程 1950年地区別人口ピラミッドの作成を開始", c(
  paste0("PROJECT_ROOT: ", PROJECT_ROOT),
  paste0("RUN_ROOT: ", RUN_ROOT),
  paste0("target_districts: ", paste(P54_TARGET_DISTRICTS, collapse = ", ")),
  paste0("axis_base_yyyy_mm: ", P54_AXIS_BASE_YYYY_MM),
  paste0("count_axis_mode: ", P54_COUNT_AXIS_MODE),
  paste0("output_formats: ", paste(P54_OUTPUT_FORMATS, collapse = ", ")),
  paste0("png_backgrounds: ", paste(P54_PNG_BACKGROUNDS, collapse = ", "))
), status = "info")

root41 <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")
run41 <- INPUT_41_RUN_DIR %||% latest_run_dir(root41, file.path("audit", "export_manifest.csv"))
run41 <- norm_path(run41)

mf41 <- read_manifest(run41)
available41_age5 <- p54_manifest_available_districts(mf41, c("population_age5", "age5", "observed_age5"))

target_diag <- data.frame(
  area_name = P54_TARGET_DISTRICTS,
  has_41_age5 = P54_TARGET_DISTRICTS %in% available41_age5,
  stringsAsFactors = FALSE
)
write_csv_utf8(target_diag, file.path(RUN_ROOT, "audit", "target_district_diagnostics.csv"))

missing41 <- P54_TARGET_DISTRICTS[!P54_TARGET_DISTRICTS %in% available41_age5]
if (length(missing41) > 0) warning("41工程 population_age5 に無い対象地区があります: ", paste(missing41, collapse = ", "))

age5_rows_41 <- manifest_rds(mf41, c("population_age5", "age5", "observed_age5"), P54_TARGET_DISTRICTS)
if (nrow(age5_rows_41) == 0) stop("41工程 population_age5 RDS が見つかりません。", call. = FALSE)

age5_raw_41 <- read_rds_rows(age5_rows_41)
axis_base_age5 <- build_axis_base_age5_df(age5_raw_41)
age5_1950 <- build_1950_age5_df()

write_csv_utf8(axis_base_age5, file.path(RUN_ROOT, "csv", "axis_base_2025_age5_for_pyramid.csv"))
write_csv_utf8(age5_1950, file.path(RUN_ROOT, "csv", "direct_input_1950_age5_for_pyramid.csv"))

count_axis_by_area <- p54_make_count_axis_by_area(axis_base_age5, age5_1950, P54_TARGET_DISTRICTS)
axis_diag <- p54_axis_diagnostics(axis_base_age5, age5_1950, count_axis_by_area, P54_TARGET_DISTRICTS)
write_csv_utf8(axis_diag, file.path(RUN_ROOT, "audit", "axis_diagnostics.csv"))

if (any(axis_diag$max_1950_exceeds_axis_max, na.rm = TRUE) && identical(P54_COUNT_AXIS_MODE, "base_2025")) {
  warning(paste0(
    "1950年の一部階級人口が2025年基準の横軸最大値を超えています。",
    "2025年の横軸を維持する指定なので、そのまま出力します。",
    "はみ出しが気になる場合は P54_COUNT_AXIS_MODE <- \"common_1950_2025\" に変更してください。"
  ))
}

manifest_list <- list()
skipped_list <- list()
mi <- 0L
si <- 0L

record_skip <- function(area_name, yyyy_mm, reason = "data_not_found") {
  data.frame(
    area_name = area_name,
    yyyy_mm = yyyy_mm,
    source_kind = "direct_1950",
    reason = reason,
    stringsAsFactors = FALSE
  )
}

for (area_name in P54_TARGET_DISTRICTS) {
  area_folder <- p54_ordered_area_folder(area_name)
  area_dir <- file.path(RUN_ROOT, "plots", area_folder)
  mkdir_p(area_dir)
  count_axis <- count_axis_by_area[[area_name]] %||% pretty(c(0, 1), n = 5)

  for (value_mode in P54_VALUE_MODES) {
    value_dir <- file.path(area_dir, value_mode)
    mkdir_p(value_dir)

    row <- p54_prepare_pyramid_row(
      age5_1950, area_name, "1950-10",
      value_mode = value_mode,
      count_axis = count_axis,
      percent_axis = p54_pyramid_cfg$percent_axis
    )
    if (is.null(row)) {
      si <- si + 1L
      skipped_list[[si]] <- record_skip(area_name, "1950-10", reason = paste0("direct_1950_age5_not_found_or_no_male_female_", value_mode))
      next
    }

    base <- file.path(value_dir, paste0(area_folder, "_pyramid_", value_mode, "_1950_axis", gsub("-", "", P54_AXIS_BASE_YYYY_MM)))
    mf_out <- p54_export_pyramid(row, base, P54_OUTPUT_FORMATS, p54_pyramid_cfg)
    mf_out$area_name <- area_name
    mf_out$yyyy_mm <- "1950-10"
    mf_out$source_kind <- "direct_input_1950"
    mf_out$axis_base_yyyy_mm <- P54_AXIS_BASE_YYYY_MM
    mf_out$count_axis_mode <- P54_COUNT_AXIS_MODE
    mf_out$plot_type <- "population_pyramid"
    mf_out$value_mode <- value_mode
    mf_out$total_population <- row$total_population
    mf_out$max_left_right <- row$max_left_right
    mf_out$axis_max <- max(row$axis, na.rm = TRUE)
    mi <- mi + 1L
    manifest_list[[mi]] <- mf_out
  }
}

manifest_out <- if (length(manifest_list) > 0) dplyr::bind_rows(manifest_list) else data.frame()
skipped_out <- if (length(skipped_list) > 0) dplyr::bind_rows(skipped_list) else data.frame()

write_csv_utf8(manifest_out, file.path(RUN_ROOT, "audit", "plot_export_manifest.csv"))
write_csv_utf8(skipped_out, file.path(RUN_ROOT, "audit", "skipped_pyramids.csv"))

write_json_pretty(list(
  script = "54_三ヶ日・引佐・細江の1950年人口ピラミッドを2025年の軸で出力.R",
  version = "v1.0.0",
  project_root = PROJECT_ROOT,
  input_41_run_dir = run41,
  run_root = norm_path(RUN_ROOT),
  target_districts = P54_TARGET_DISTRICTS,
  direct_input_yyyy_mm = "1950-10",
  axis_base_yyyy_mm = P54_AXIS_BASE_YYYY_MM,
  count_axis_mode = P54_COUNT_AXIS_MODE,
  value_modes = P54_VALUE_MODES,
  output_formats = P54_OUTPUT_FORMATS,
  png_backgrounds = P54_PNG_BACKGROUNDS,
  percent_axis = p54_pyramid_cfg$percent_axis,
  created_files = nrow(manifest_out),
  skipped_rows = nrow(skipped_out),
  manifest = norm_path(file.path(RUN_ROOT, "audit", "plot_export_manifest.csv")),
  skipped = norm_path(file.path(RUN_ROOT, "audit", "skipped_pyramids.csv")),
  axis_diagnostics = norm_path(file.path(RUN_ROOT, "audit", "axis_diagnostics.csv"))
), file.path(RUN_ROOT, "audit", "process_manifest.json"))

console_box("54工程 完了", c(
  paste0("RUN_ROOT: ", norm_path(RUN_ROOT)),
  paste0("created_files: ", nrow(manifest_out)),
  paste0("skipped_rows: ", nrow(skipped_out)),
  paste0("manifest: ", norm_path(file.path(RUN_ROOT, "audit", "plot_export_manifest.csv"))),
  paste0("axis_diagnostics: ", norm_path(file.path(RUN_ROOT, "audit", "axis_diagnostics.csv")))
), status = "ok")
