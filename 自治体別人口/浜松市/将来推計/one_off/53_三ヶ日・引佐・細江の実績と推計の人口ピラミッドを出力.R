# -*- coding: UTF-8 -*-
# 53_三ヶ日・引佐・細江の実績と推計の人口ピラミッドを出力.R
# v1.0.0
#
# 目的:
#   41工程(observed) + 42工程(projected) の age5 RDS を入力に、
#   指定した地区だけ、男女別5歳階級の人口ピラミッドを「絶対数のみ」で出力する。
#
# 標準設定:
#   - 対象地区: 三ヶ日地区・引佐地区・細江地区
#   - 観測値: 2006〜2026年の4月データ。存在しない年は自動スキップ。
#   - 推計値: 2030〜2050年の4月データ。
#   - 推計系列: weighted_recent / mid を標準。必要なら low/high や simple_mean も追加可能。
#   - 出力: PNGのみ。P53_OUTPUT_FORMATS を c("png", "pdf", "svg") にすれば追加出力可能。
#   - 出力先: data/exports/53_selected_district_population_pyramids_count/<RUN_ID>/plots/<地区フォルダ>/
#
# 前提:
#   data/exports/41_area_csv_rds/<run>/audit/export_manifest.csv
#   data/exports/42_projection_area_csv_rds/<run>/audit/export_manifest.csv
#   が存在し、それぞれ population_age5 / projection_age5 の RDS がmanifestに登録されていること。

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"

# =========================
# 設定
# =========================

if (!exists("PROJECT_ROOT")) PROJECT_ROOT <- NULL
if (!exists("INPUT_41_RUN_DIR")) INPUT_41_RUN_DIR <- NULL
INPUT_41_RUN_DIR <- .population$input("41", INPUT_41_RUN_DIR)
if (!exists("INPUT_42_RUN_DIR")) INPUT_42_RUN_DIR <- NULL
INPUT_42_RUN_DIR <- .population$input("42-project", INPUT_42_RUN_DIR)

# この3地区だけ出す。
if (!exists("P53_TARGET_DISTRICTS")) {
  P53_TARGET_DISTRICTS <- c("三ヶ日地区", "引佐地区", "細江地区")
}

# 観測値は年単位で4月を採用。41工程側に無い年月はスキップして audit/skipped_pyramids.csv に記録する。
# 提出用固定設定。RStudio環境に残った古い変数を使わないため、毎回強制上書きする。
P53_OBSERVED_YEARS <- 2025:2026
P53_OBSERVED_MONTH <- "04"
P53_OBSERVED_YYYY_MM <- sprintf("%04d-%s", P53_OBSERVED_YEARS, P53_OBSERVED_MONTH)

# 推計値は5年刻みを標準にする。
P53_PROJECTED_YYYY_MM <- sprintf("%04d-04", c(2030, 2035, 2040, 2045, 2050))

# 将来推計の系列。
# 標準は「直近重視平均・中位推計」だけにして、1地区1年あたり1枚にする。
# すべて出す場合は、例: P53_PROJECTED_METHODS <- c("weighted_recent", "simple_mean")
#                       P53_PROJECTED_SCENARIOS <- c("low", "mid", "high")
P53_PROJECTED_METHODS <- c("weighted_recent")
P53_PROJECTED_SCENARIOS <- c("low")

# PNG以外も必要ならここを変更する。
P53_OUTPUT_FORMATS <- c("png", "pdf")
# 実数版と割合版の両方を出す。割合版は50工程仕様に合わせて横軸0〜5%固定。
P53_VALUE_MODES <- c("count", "percent")

# 絶対数ピラミッドの横軸。
# "area_all_years" = 各地区について、出力対象の観測値・推計値すべての最大階級人口から固定。
# "observed_base" = P53_COUNT_AXIS_BASE_YYYY_MM の観測値から固定。
P53_COUNT_AXIS_MODE <- "area_all_years"
P53_COUNT_AXIS_BASE_YYYY_MM <- "2025-04"

# 図のサイズ・解像度。
P53_WIDTH_IN <- 5.0
P53_HEIGHT_IN <- 5.2
P53_PNG_DPI <- 300

# フォント。Windows想定ならMeiryoでよい。環境により文字化けする場合はここを変更する。
P53_FONT_FAMILY <- "Meiryo"
P53_PDF_FAMILY <- "Japan1GothicBBB"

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
has_42_root <- function(root) dir.exists(file.path(root, "data", "exports", "42_projection_area_csv_rds"))

find_project_root <- function() {
  cands <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  cands <- cands[vapply(cands, function(x) has_download_script(x) || has_41_root(x) || has_42_root(x), logical(1))]
  if (length(cands) > 0) return(cands[1])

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
    "細江地区" = "hosoe",
    "都田地区" = "miyakoda",
    "新都田地区" = "shin_miyakoda"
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

# 41工程と同じ地区順・地区フォルダ名を使う。
P53_DISTRICT_OUTPUT_AREAS <- c(
  "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区",
  "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区",
  "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区",
  "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区", "花川地区"
)
P53_DISTRICT_OUTPUT_ORDER <- setNames(seq_along(P53_DISTRICT_OUTPUT_AREAS), P53_DISTRICT_OUTPUT_AREAS)

p53_ordered_area_folder <- function(area_name) {
  area_name <- as.character(area_name)
  no <- unname(P53_DISTRICT_OUTPUT_ORDER[area_name])
  if (length(no) == 1 && !is.na(no)) {
    return(paste0(sprintf("%02d", as.integer(no)), "_", safe_file_name(area_name)))
  }
  safe_file_name(area_name)
}

p53_sort_districts <- function(x) {
  x <- unique(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) return(character(0))
  ord <- unname(P53_DISTRICT_OUTPUT_ORDER[x])
  ord[is.na(ord)] <- 9999L
  x[order(ord, x)]
}

# =========================
# manifest / RDS 読み込み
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

p53_col_or_default <- function(df, col, default = NA_character_) {
  if (col %in% names(df)) out <- df[[col]] else out <- rep(default, nrow(df))
  if (length(out) == 0 && nrow(df) > 0) out <- rep(default, nrow(df))
  out
}

p53_first_available_col <- function(df, cols, default = NA_character_) {
  for (col in cols) if (col %in% names(df)) return(p53_col_or_default(df, col, default))
  rep(default, nrow(df))
}

p53_manifest_available_districts <- function(mf, label_candidates) {
  rows <- manifest_rds(mf, label_candidates)
  if (nrow(rows) == 0 || !"export_district_name" %in% names(rows)) return(character(0))
  p53_sort_districts(rows$export_district_name)
}

# =========================
# age5 整形
# =========================

build_observed_age5_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  d$yyyy_mm <- as.character(p53_col_or_default(d, "yyyy_mm", NA_character_))
  d$sex <- as.character(p53_col_or_default(d, "sex", NA_character_))
  d$area_role <- as.character(p53_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(p53_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$age5_min <- suppressWarnings(as.integer(p53_col_or_default(d, "age5_min", NA_integer_)))
  d$age5_label <- as.character(p53_col_or_default(d, "age5_label", NA_character_))
  d$population <- suppressWarnings(as.numeric(p53_col_or_default(d, "population", NA_real_)))
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$export_district_name %in% P53_TARGET_DISTRICTS, , drop = FALSE]
  d <- d[d$yyyy_mm %in% P53_OBSERVED_YYYY_MM, , drop = FALSE]
  d <- d[d$sex %in% c("male", "female", "total"), , drop = FALSE]
  d
}

build_projected_age5_df <- function(df) {
  if (nrow(df) == 0) return(df)
  d <- df
  d$yyyy_mm <- as.character(p53_col_or_default(d, "yyyy_mm", NA_character_))
  d$sex <- as.character(p53_col_or_default(d, "sex", NA_character_))
  d$area_role <- as.character(p53_col_or_default(d, "area_role", "district_total"))
  d$export_district_name <- as.character(p53_first_available_col(d, c("export_district_name", ".__manifest_export_district_name", "output_export_district_name"), default = NA_character_))
  d$method <- as.character(p53_col_or_default(d, "method", NA_character_))
  d$scenario <- as.character(p53_col_or_default(d, "scenario", NA_character_))
  d$age5_min <- suppressWarnings(as.integer(p53_col_or_default(d, "age5_min", NA_integer_)))
  d$age5_label <- as.character(p53_col_or_default(d, "age5_label", NA_character_))
  d$population <- suppressWarnings(as.numeric(p53_col_or_default(d, "population", NA_real_)))
  d <- d[d$area_role == "district_total", , drop = FALSE]
  d <- d[d$export_district_name %in% P53_TARGET_DISTRICTS, , drop = FALSE]
  d <- d[d$yyyy_mm %in% P53_PROJECTED_YYYY_MM, , drop = FALSE]
  d <- d[d$method %in% P53_PROJECTED_METHODS, , drop = FALSE]
  d <- d[d$scenario %in% P53_PROJECTED_SCENARIOS, , drop = FALSE]
  d <- d[d$sex %in% c("male", "female", "total"), , drop = FALSE]
  d
}

method_label <- function(x) {
  dplyr::case_when(
    x == "weighted_recent" ~ "直近重視平均",
    x == "simple_mean" ~ "単純平均",
    TRUE ~ as.character(x)
  )
}

scenario_label <- function(x) {
  dplyr::case_when(
    x == "high" ~ "高位推計",
    x == "mid" ~ "中位推計",
    x == "low" ~ "低位推計",
    TRUE ~ as.character(x)
  )
}

p53_short_method <- function(x) ifelse(x == "weighted_recent", "wr", ifelse(x == "simple_mean", "sm", safe_ascii(x)))

# =========================
# 人口ピラミッド描画
# =========================

p53_pyramid_cfg <- list(
  width_in = P53_WIDTH_IN,
  height_in = P53_HEIGHT_IN,
  age_groups = c("0~4", "5~9", "10~14", "15~19", "20~24", "25~29", "30~34", "35~39", "40~44", "45~49", "50~54", "55~59", "60~64", "65~69", "70~74", "75~79", "80~84", "85~89", "90~94", "95~"),
  male_colors = c(rep("#00A0CD", 3), rep("#71C7D5", 10), rep("#00A0CD", 10)),
  female_colors = c(rep("#EE86A7", 3), rep("#F6BBC6", 10), rep("#EE86A7", 10)),
  cstep = 1,
  clab = "Age (years)",
  llab = "Male",
  rlab = "Female",
  font_family = P53_FONT_FAMILY,
  pdf_family = P53_PDF_FAMILY,
  # 50工程 50_男女別・年齢別の人数と割合の人口ピラミッド作成.R の描画既定値に合わせる。
  # ここを変えると、アートボードが同じでもピラミッドの形・描画領域がズレる。
  percent_axis = 0:5,
  draw = list(cex_main = 1.5, cex_lab = 0.5, cex_axis = 0.5, cex = 0.5, lwd = 10),
  par = list(single_mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1, oma = c(0, 0, 0, 0), xpd = NA)
)

p53_make_count_axis_by_area <- function(obs_age5, proj_age5, target_areas) {
  res <- lapply(target_areas, function(area) {
    if (identical(P53_COUNT_AXIS_MODE, "observed_base")) {
      d <- obs_age5[obs_age5$export_district_name == area & obs_age5$yyyy_mm == P53_COUNT_AXIS_BASE_YYYY_MM & obs_age5$sex %in% c("male", "female"), , drop = FALSE]
    } else {
      d_obs <- obs_age5[obs_age5$export_district_name == area & obs_age5$sex %in% c("male", "female"), , drop = FALSE]
      d_prj <- proj_age5[proj_age5$export_district_name == area & proj_age5$sex %in% c("male", "female"), , drop = FALSE]
      d <- dplyr::bind_rows(d_obs, d_prj)
    }
    mx <- suppressWarnings(max(as.numeric(d$population), na.rm = TRUE))
    if (!is.finite(mx) || mx <= 0) mx <- 1
    br <- pretty(c(0, mx), n = 5)
    br[br >= 0]
  })
  names(res) <- target_areas
  res
}

p53_prepare_pyramid_row <- function(age5_df, area_name, yyyy_mm, source_kind = c("observed", "projected"), method = NA_character_, scenario = NA_character_, value_mode = c("count", "percent"), count_axis = NULL, percent_axis = 0:5) {
  source_kind <- match.arg(source_kind)
  value_mode <- match.arg(value_mode)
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

  # 50工程と同じ考え方で、タイトルは地区名だけにする。
  # 年月・観測/推計・低位推計などをタイトルに混ぜると上余白が変わり、ピラミッドの形が一致しない。
  list(
    title = area_name,
    yyyy_mm = yyyy_mm,
    source_kind = source_kind,
    method = method,
    scenario = scenario,
    value_mode = value_mode,
    total_population = total_population,
    left = left,
    right = right,
    axis = axis
  )
}

p53_setup_pyramid_page <- function(cfg) {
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

p53_draw_pyramid <- function(row, cfg) {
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

p53_open_pdf_device <- function(pdf_path, cfg) {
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

p53_export_pyramid <- function(row, output_base_noext, formats, cfg) {
  manifest <- vector("list", length(formats)); n <- 0L
  for (fmt in formats) {
    path <- paste0(output_base_noext, ".", fmt)
    mkdir_p(dirname(path))
    if (fmt == "pdf") {
      p53_open_pdf_device(path, cfg)
      p53_setup_pyramid_page(cfg)
      p53_draw_pyramid(row, cfg)
      grDevices::dev.off()
    } else if (fmt == "png") {
      grDevices::png(filename = path, width = cfg$width_in, height = cfg$height_in, units = "in", res = P53_PNG_DPI, bg = "white")
      p53_setup_pyramid_page(cfg)
      p53_draw_pyramid(row, cfg)
      grDevices::dev.off()
    } else if (fmt == "svg") {
      svglite::svglite(file = path, width = cfg$width_in, height = cfg$height_in, bg = "white")
      p53_setup_pyramid_page(cfg)
      p53_draw_pyramid(row, cfg)
      grDevices::dev.off()
    } else {
      stop("未知の出力format: ", fmt, call. = FALSE)
    }
    n <- n + 1L
    manifest[[n]] <- data.frame(file_type = fmt, path = norm_path(path), sha256 = sha256_file(path), stringsAsFactors = FALSE)
  }
  dplyr::bind_rows(manifest)
}

# =========================
# メイン処理
# =========================

PROJECT_ROOT <- if (is.null(PROJECT_ROOT)) .population$workspace else resolve_project_root(PROJECT_ROOT)
RUN_ID <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
RUN_ROOT <- .population$figure_path("53_selected_district_population_pyramids_count", RUN_ID)
mkdir_p(RUN_ROOT)
mkdir_p(file.path(RUN_ROOT, "audit"))
mkdir_p(file.path(RUN_ROOT, "csv"))
mkdir_p(file.path(RUN_ROOT, "plots"))

P53_TARGET_DISTRICTS <- p53_sort_districts(P53_TARGET_DISTRICTS)

console_box("53工程 地区別・絶対数人口ピラミッドの作成を開始", c(
  paste0("PROJECT_ROOT: ", PROJECT_ROOT),
  paste0("RUN_ROOT: ", RUN_ROOT),
  paste0("target_districts: ", paste(P53_TARGET_DISTRICTS, collapse = ", ")),
  paste0("observed_yyyy_mm: ", paste(P53_OBSERVED_YYYY_MM, collapse = ", ")),
  paste0("projected_yyyy_mm: ", paste(P53_PROJECTED_YYYY_MM, collapse = ", ")),
  paste0("projected_methods: ", paste(P53_PROJECTED_METHODS, collapse = ", ")),
  paste0("projected_scenarios: ", paste(P53_PROJECTED_SCENARIOS, collapse = ", ")),
  paste0("output_formats: ", paste(P53_OUTPUT_FORMATS, collapse = ", "))
), status = "info")

root41 <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")
root42 <- file.path(PROJECT_ROOT, "data", "exports", "42_projection_area_csv_rds")
run41 <- INPUT_41_RUN_DIR %||% latest_run_dir(root41, file.path("audit", "export_manifest.csv"))
run42 <- INPUT_42_RUN_DIR %||% latest_run_dir(root42, file.path("audit", "export_manifest.csv"))
run41 <- norm_path(run41)
run42 <- norm_path(run42)

mf41 <- read_manifest(run41)
mf42 <- read_manifest(run42)

available41_age5 <- p53_manifest_available_districts(mf41, c("population_age5", "age5", "observed_age5"))
available42_age5 <- p53_manifest_available_districts(mf42, c("projection_age5", "projected_age5", "population_age5_projected", "age5"))

target_diag <- data.frame(
  area_name = P53_TARGET_DISTRICTS,
  has_41_age5 = P53_TARGET_DISTRICTS %in% available41_age5,
  has_42_age5 = P53_TARGET_DISTRICTS %in% available42_age5,
  stringsAsFactors = FALSE
)
write_csv_utf8(target_diag, file.path(RUN_ROOT, "audit", "target_district_diagnostics.csv"))

missing41 <- P53_TARGET_DISTRICTS[!P53_TARGET_DISTRICTS %in% available41_age5]
missing42 <- P53_TARGET_DISTRICTS[!P53_TARGET_DISTRICTS %in% available42_age5]
if (length(missing41) > 0) warning("41工程 population_age5 に無い対象地区があります: ", paste(missing41, collapse = ", "))
if (length(missing42) > 0) warning("42工程 projection_age5 に無い対象地区があります: ", paste(missing42, collapse = ", "))

obs_age5_rows <- manifest_rds(mf41, c("population_age5", "age5", "observed_age5"), P53_TARGET_DISTRICTS)
proj_age5_rows <- manifest_rds(mf42, c("projection_age5", "projected_age5", "population_age5_projected", "age5"), P53_TARGET_DISTRICTS)

if (nrow(obs_age5_rows) == 0) stop("41工程 population_age5 RDS が見つかりません。", call. = FALSE)
if (nrow(proj_age5_rows) == 0) stop("42工程 projection_age5 RDS が見つかりません。", call. = FALSE)

obs_age5_raw <- read_rds_rows(obs_age5_rows)
proj_age5_raw <- read_rds_rows(proj_age5_rows)

obs_age5 <- build_observed_age5_df(obs_age5_raw)
proj_age5 <- build_projected_age5_df(proj_age5_raw)

write_csv_utf8(obs_age5, file.path(RUN_ROOT, "csv", "observed_age5_for_pyramid.csv"))
write_csv_utf8(proj_age5, file.path(RUN_ROOT, "csv", "projected_age5_for_pyramid.csv"))

count_axis_by_area <- p53_make_count_axis_by_area(obs_age5, proj_age5, P53_TARGET_DISTRICTS)

manifest_list <- list()
skipped_list <- list()
mi <- 0L
si <- 0L

record_skip <- function(area_name, yyyy_mm, source_kind, method = NA_character_, scenario = NA_character_, reason = "data_not_found") {
  data.frame(
    area_name = area_name,
    yyyy_mm = yyyy_mm,
    source_kind = source_kind,
    method = method,
    scenario = scenario,
    reason = reason,
    stringsAsFactors = FALSE
  )
}

for (area_name in P53_TARGET_DISTRICTS) {
  area_folder <- p53_ordered_area_folder(area_name)
  area_dir <- file.path(RUN_ROOT, "plots", area_folder)
  mkdir_p(area_dir)
  count_axis <- count_axis_by_area[[area_name]] %||% pretty(c(0, 1), n = 5)

  # 観測値: 2025〜2026（存在する年月だけ出力）
  for (value_mode in P53_VALUE_MODES) {
    value_dir <- file.path(area_dir, value_mode)
    mkdir_p(value_dir)

    for (yyyy_mm in P53_OBSERVED_YYYY_MM) {
      row <- p53_prepare_pyramid_row(
        obs_age5, area_name, yyyy_mm,
        source_kind = "observed",
        value_mode = value_mode,
        count_axis = count_axis,
        percent_axis = p53_pyramid_cfg$percent_axis
      )
      if (is.null(row)) {
        si <- si + 1L
        skipped_list[[si]] <- record_skip(area_name, yyyy_mm, "observed", reason = paste0("observed_age5_not_found_or_no_male_female_", value_mode))
        next
      }
      base <- file.path(value_dir, paste0(area_folder, "_pyramid_", value_mode, "_observed_", gsub("-", "", yyyy_mm)))
      mf_out <- p53_export_pyramid(row, base, P53_OUTPUT_FORMATS, p53_pyramid_cfg)
      mf_out$area_name <- area_name
      mf_out$yyyy_mm <- yyyy_mm
      mf_out$source_kind <- "observed_age5"
      mf_out$method <- NA_character_
      mf_out$scenario <- "observed"
      mf_out$plot_type <- "population_pyramid"
      mf_out$value_mode <- value_mode
      mf_out$total_population <- row$total_population
      mi <- mi + 1L
      manifest_list[[mi]] <- mf_out
    }
  }

  # 推計値: 2030〜2050（標準は weighted_recent / low のみ）
  for (value_mode in P53_VALUE_MODES) {
    value_dir <- file.path(area_dir, value_mode)
    mkdir_p(value_dir)

    for (method in P53_PROJECTED_METHODS) {
      for (scenario in P53_PROJECTED_SCENARIOS) {
        for (yyyy_mm in P53_PROJECTED_YYYY_MM) {
          row <- p53_prepare_pyramid_row(
            proj_age5, area_name, yyyy_mm,
            source_kind = "projected",
            method = method,
            scenario = scenario,
            value_mode = value_mode,
            count_axis = count_axis,
            percent_axis = p53_pyramid_cfg$percent_axis
          )
          if (is.null(row)) {
            si <- si + 1L
            skipped_list[[si]] <- record_skip(area_name, yyyy_mm, "projected", method = method, scenario = scenario, reason = paste0("projected_age5_not_found_or_no_male_female_", value_mode))
            next
          }
          base <- file.path(value_dir, paste0(area_folder, "_pyramid_", value_mode, "_projected_", p53_short_method(method), "_", scenario, "_", gsub("-", "", yyyy_mm)))
          mf_out <- p53_export_pyramid(row, base, P53_OUTPUT_FORMATS, p53_pyramid_cfg)
          mf_out$area_name <- area_name
          mf_out$yyyy_mm <- yyyy_mm
          mf_out$source_kind <- "projected_age5"
          mf_out$method <- method
          mf_out$scenario <- scenario
          mf_out$plot_type <- "population_pyramid"
          mf_out$value_mode <- value_mode
          mf_out$total_population <- row$total_population
          mi <- mi + 1L
          manifest_list[[mi]] <- mf_out
        }
      }
    }
  }
}

manifest_out <- if (length(manifest_list) > 0) dplyr::bind_rows(manifest_list) else data.frame()
skipped_out <- if (length(skipped_list) > 0) dplyr::bind_rows(skipped_list) else data.frame()

write_csv_utf8(manifest_out, file.path(RUN_ROOT, "audit", "plot_export_manifest.csv"))
write_csv_utf8(skipped_out, file.path(RUN_ROOT, "audit", "skipped_pyramids.csv"))

write_json_pretty(list(
  script = "53_三ヶ日・引佐・細江の実績と推計の人口ピラミッドを出力.R",
  version = "v1.0.0",
  project_root = PROJECT_ROOT,
  input_41_run_dir = run41,
  input_42_run_dir = run42,
  run_root = norm_path(RUN_ROOT),
  target_districts = P53_TARGET_DISTRICTS,
  observed_yyyy_mm = P53_OBSERVED_YYYY_MM,
  projected_yyyy_mm = P53_PROJECTED_YYYY_MM,
  projected_methods = P53_PROJECTED_METHODS,
  projected_scenarios = P53_PROJECTED_SCENARIOS,
  value_modes = P53_VALUE_MODES,
  count_axis_mode = P53_COUNT_AXIS_MODE,
  percent_axis = p53_pyramid_cfg$percent_axis,
  output_formats = P53_OUTPUT_FORMATS,
  created_files = nrow(manifest_out),
  skipped_rows = nrow(skipped_out),
  manifest = norm_path(file.path(RUN_ROOT, "audit", "plot_export_manifest.csv")),
  skipped = norm_path(file.path(RUN_ROOT, "audit", "skipped_pyramids.csv"))
), file.path(RUN_ROOT, "audit", "process_manifest.json"))

console_box("53工程 完了", c(
  paste0("RUN_ROOT: ", norm_path(RUN_ROOT)),
  paste0("created_files: ", nrow(manifest_out)),
  paste0("skipped_rows: ", nrow(skipped_out)),
  paste0("manifest: ", norm_path(file.path(RUN_ROOT, "audit", "plot_export_manifest.csv"))),
  paste0("skipped: ", norm_path(file.path(RUN_ROOT, "audit", "skipped_pyramids.csv")))
), status = "ok")
