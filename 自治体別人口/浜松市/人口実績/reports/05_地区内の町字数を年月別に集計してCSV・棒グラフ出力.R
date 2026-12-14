# -*- coding: UTF-8 -*-
# 05_地区内の町字数を年月別に集計してCSV・棒グラフ出力.R
#
# 目的:
#   41工程が吐き出した地区別CSV/RDSから、各地区に含まれる町字数を数え、
#   一覧CSVと降順の棒グラフを出力する。
#
# 数え方:
#   area_role == "member_area" の行だけを対象にし、
#   yyyy_mm × export_district_name ごとに area_id のユニーク件数を町字数として数える。
#   area_id がない場合は area_name_canonical のユニーク件数で代替する。
#
# 出力:
#   data/exports/41_area_member_count_summary/<run_id>/
#     csv/area_member_count_latest_summary.csv
#     csv/area_member_count_by_yyyy_mm.csv
#     png/area_member_count_latest_desc.png
#     svg/area_member_count_latest_desc.svg  ※ svglite がある場合のみ
#
# 使い方:
#   1) 41工程を実行して data/exports/41_area_csv_rds/<run_id>/ を作る。
#   2) このスクリプトを Rscript --vanilla で実行する。
#      例:
#      Rscript --vanilla "C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/scripts/05_地区内の町字数を年月別に集計してCSV・棒グラフ出力.R"

# =========================
# 設定
# =========================

DOWNLOAD_SCRIPT_NAME <- "00_浜松市の町字別・年齢別人口Excelを取得して保存.py"

# 自動探索でプロジェクトルートを拾えない場合だけ、ここに明示指定する。
# 例: PROJECT_ROOT_OVERRIDE <- "C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表"
PROJECT_ROOT_OVERRIDE <- NULL

# 読み込む41工程run。NULLなら最新runを自動採用。
# 例: INPUT_41_RUN_DIR <- "C:/.../data/exports/41_area_csv_rds/20260620_123456"
INPUT_41_RUN_DIR <- .population$input("41")

# 棒グラフに使う年月。
# NULLなら各地区の最新年月を使う。
# 全地区を特定年月でそろえたい場合: TARGET_YYYY_MM_FOR_BAR <- "2025-04"
TARGET_YYYY_MM_FOR_BAR <- NULL

# 町字数の算定に使う41工程プロファイルの優先順位。
# population_indicators は年齢・性別の反復が少ないため最優先。
PROFILE_PRIORITY <- c(
  "indicators_by_district",
  "population_age5_by_district",
  "population_age1_by_district"
)

# 読み込むファイル形式の優先順位。RDSの方が文字化け・型崩れしにくい。
FILE_TYPE_PRIORITY <- c("rds", "csv")

# 行政単位を含めるか。通常は地区別町字数なので FALSE。
INCLUDE_ADMIN_UNITS <- FALSE

# PNGのサイズ調整。
PLOT_WIDTH_IN <- 13
PLOT_HEIGHT_MIN_IN <- 7
PLOT_HEIGHT_PER_DISTRICT_IN <- 0.23
PLOT_DPI <- 300

# =========================
# パッケージ・ユーティリティ
# =========================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("R package '%s' が必要です。install.packages('%s') を実行してください。", pkg, pkg), call. = FALSE)
  }
}
ensure_package("ggplot2")


SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()

norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)
mkdir_p <- function(path) if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)

parent_chain <- function(path, max_depth = 10L) {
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
  if (!is.null(PROJECT_ROOT_OVERRIDE) && nzchar(PROJECT_ROOT_OVERRIDE)) {
    return(norm_path(PROJECT_ROOT_OVERRIDE))
  }

  candidates <- unique(c(parent_chain(SCRIPT_DIR), parent_chain(getwd())))
  candidates1 <- candidates[vapply(candidates, has_download_script, logical(1))]
  if (length(candidates1) > 0) return(candidates1[1])

  candidates2 <- candidates[vapply(candidates, has_41_root, logical(1))]
  if (length(candidates2) > 0) return(candidates2[1])

  search_roots <- unique(c(SCRIPT_DIR, getwd()))
  found_41 <- character(0)
  for (sr in search_roots) {
    if (!dir.exists(sr)) next
    dirs <- list.dirs(sr, recursive = TRUE, full.names = TRUE)
    dirs <- normalizePath(dirs, winslash = "/", mustWork = FALSE)
    found_41 <- c(found_41, dirs[grepl("data/exports/41_area_csv_rds$", dirs)])
  }
  found_41 <- unique(found_41)
  if (length(found_41) > 0) return(dirname(dirname(dirname(found_41[1]))))

  stop(paste0(
    "プロジェクトルートを特定できません。\n",
    "PROJECT_ROOT_OVERRIDE にプロジェクトルートを明示してください。\n",
    "SCRIPT_DIR=", SCRIPT_DIR, "\n",
    "getwd()=", getwd()
  ), call. = FALSE)
}

latest_run_dir <- function(root, required_rel_files) {
  if (!dir.exists(root)) stop("41工程export rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  complete <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  candidates <- candidates[complete]
  if (length(candidates) == 0) {
    stop("必要ファイルを持つ41工程runが見つかりません: ", root, call. = FALSE)
  }
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

read_csv_safe <- function(path, col_classes = "character") {
  if (!file.exists(path)) stop("CSVが存在しません: ", path, call. = FALSE)
  try_read <- function(enc) {
    tryCatch(
      utils::read.csv(
        path,
        stringsAsFactors = FALSE,
        fileEncoding = enc,
        check.names = FALSE,
        colClasses = col_classes
      ),
      error = function(e) NULL
    )
  }
  x <- try_read("UTF-8-BOM"); if (!is.null(x)) return(x)
  x <- try_read("UTF-8");     if (!is.null(x)) return(x)
  x <- try_read("CP932");      if (!is.null(x)) return(x)
  stop("CSVを読み込めません: ", path, call. = FALSE)
}

write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path))
  path <- norm_path(path)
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

read_export_file <- function(path, file_type) {
  if (!file.exists(path)) stop("出力ファイルが存在しません: ", path, call. = FALSE)
  if (identical(file_type, "rds")) return(readRDS(path))
  if (identical(file_type, "csv")) return(read_csv_safe(path, col_classes = NA))
  stop("未対応のfile_typeです: ", file_type, call. = FALSE)
}

n_unique_nonempty <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x)]
  length(unique(x))
}

first_nonempty <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0) return(NA_character_)
  x[1]
}

# =========================
# 入力runとmanifestの決定
# =========================

PROJECT_ROOT <- if (is.null(PROJECT_ROOT_OVERRIDE)) .population$workspace else find_project_root()
EXPORT_41_ROOT <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")

if (is.null(INPUT_41_RUN_DIR) || !nzchar(INPUT_41_RUN_DIR)) {
  INPUT_41_RUN_DIR <- latest_run_dir(EXPORT_41_ROOT, c(file.path("audit", "export_manifest.csv")))
}
INPUT_41_RUN_DIR <- norm_path(INPUT_41_RUN_DIR)
INPUT_41_RUN_ID <- basename(INPUT_41_RUN_DIR)

manifest_path <- file.path(INPUT_41_RUN_DIR, "audit", "export_manifest.csv")
manifest <- read_csv_safe(manifest_path)

required_manifest_cols <- c("profile_name", "export_file_label", "export_district_name", "file_type", "path")
missing_manifest_cols <- setdiff(required_manifest_cols, names(manifest))
if (length(missing_manifest_cols) > 0) {
  stop("export_manifest.csv に必要列がありません: ", paste(missing_manifest_cols, collapse = ", "), call. = FALSE)
}

if (!INCLUDE_ADMIN_UNITS && "output_category" %in% names(manifest)) {
  manifest <- manifest[manifest$output_category == "地区", , drop = FALSE]
}
if (nrow(manifest) == 0) stop("対象となる地区ファイルがmanifest内にありません。", call. = FALSE)

# プロファイルとファイル形式を優先順位に従って1種類に絞る。
profile_found <- PROFILE_PRIORITY[PROFILE_PRIORITY %in% unique(manifest$profile_name)]
if (length(profile_found) == 0) {
  stop("町字数算定に使えるprofileがmanifest内にありません。profile_nameを確認してください。", call. = FALSE)
}
selected_profile <- profile_found[1]
manifest2 <- manifest[manifest$profile_name == selected_profile, , drop = FALSE]

file_type_found <- FILE_TYPE_PRIORITY[FILE_TYPE_PRIORITY %in% unique(manifest2$file_type)]
if (length(file_type_found) == 0) {
  stop("町字数算定に使えるfile_typeがmanifest内にありません。", call. = FALSE)
}
selected_file_type <- file_type_found[1]
manifest2 <- manifest2[manifest2$file_type == selected_file_type, , drop = FALSE]

# 同じ地区・同じ形式で複数ファイルがある場合に備え、pathで重複排除。
manifest2 <- manifest2[!duplicated(manifest2$path), , drop = FALSE]

# =========================
# 町字数の集計
# =========================

message("============================================================")
message("41工程 町字数集計")
message("project_root: ", PROJECT_ROOT)
message("input_41_run: ", INPUT_41_RUN_DIR)
message("selected_profile: ", selected_profile)
message("selected_file_type: ", selected_file_type)
message("files_to_read: ", nrow(manifest2))
message("============================================================")

count_rows <- list()
count_n <- 0L

for (i in seq_len(nrow(manifest2))) {
  fpath <- manifest2$path[i]
  ftype <- manifest2$file_type[i]
  district_from_manifest <- manifest2$export_district_name[i]

  df <- read_export_file(fpath, ftype)
  required_cols <- c("yyyy_mm", "export_district_name", "area_role", "area_name_canonical")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop("出力ファイルに必要列がありません: ", fpath, " / ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  member <- df[df$area_role == "member_area", , drop = FALSE]
  if (nrow(member) == 0) next

  id_col <- if ("area_id" %in% names(member)) "area_id" else "area_name_canonical"

  keys <- unique(member[, c("export_district_name", "yyyy_mm"), drop = FALSE])
  keys <- keys[order(keys$export_district_name, keys$yyyy_mm), , drop = FALSE]

  for (k in seq_len(nrow(keys))) {
    d <- keys$export_district_name[k]
    ym <- keys$yyyy_mm[k]
    sub <- member[member$export_district_name == d & member$yyyy_mm == ym, , drop = FALSE]

    count_n <- count_n + 1L
    count_rows[[count_n]] <- data.frame(
      export_district_name = d,
      yyyy_mm = ym,
      member_area_count = n_unique_nonempty(sub[[id_col]]),
      id_column_used = id_col,
      source_profile_name = selected_profile,
      source_file_type = selected_file_type,
      source_file = norm_path(fpath),
      manifest_export_district_name = district_from_manifest,
      stringsAsFactors = FALSE
    )
  }
}

if (length(count_rows) == 0) {
  stop("member_area行が見つからないため、町字数を集計できませんでした。", call. = FALSE)
}

counts_by_ym <- do.call(rbind, count_rows)
counts_by_ym$member_area_count <- as.integer(counts_by_ym$member_area_count)
counts_by_ym <- counts_by_ym[order(counts_by_ym$export_district_name, counts_by_ym$yyyy_mm), , drop = FALSE]

# district × yyyy_mm が重複した場合は最大値で統合する。
counts_by_ym <- aggregate(
  member_area_count ~ export_district_name + yyyy_mm,
  data = counts_by_ym,
  FUN = max
)
counts_by_ym <- counts_by_ym[order(counts_by_ym$export_district_name, counts_by_ym$yyyy_mm), , drop = FALSE]

# 最新・最小・最大の一覧を作る。
districts <- sort(unique(counts_by_ym$export_district_name))
summary_rows <- vector("list", length(districts))

for (i in seq_along(districts)) {
  d <- districts[i]
  sub <- counts_by_ym[counts_by_ym$export_district_name == d, , drop = FALSE]
  sub <- sub[order(sub$yyyy_mm), , drop = FALSE]

  if (!is.null(TARGET_YYYY_MM_FOR_BAR) && nzchar(TARGET_YYYY_MM_FOR_BAR)) {
    target <- sub[sub$yyyy_mm == TARGET_YYYY_MM_FOR_BAR, , drop = FALSE]
    latest_yyyy_mm <- TARGET_YYYY_MM_FOR_BAR
    latest_count <- if (nrow(target) == 0) NA_integer_ else as.integer(target$member_area_count[1])
  } else {
    latest_yyyy_mm <- sub$yyyy_mm[nrow(sub)]
    latest_count <- as.integer(sub$member_area_count[nrow(sub)])
  }

  summary_rows[[i]] <- data.frame(
    export_district_name = d,
    latest_yyyy_mm = latest_yyyy_mm,
    latest_member_area_count = latest_count,
    min_member_area_count = min(sub$member_area_count, na.rm = TRUE),
    max_member_area_count = max(sub$member_area_count, na.rm = TRUE),
    first_yyyy_mm = sub$yyyy_mm[1],
    last_yyyy_mm = sub$yyyy_mm[nrow(sub)],
    n_yyyy_mm = nrow(sub),
    count_changed_over_time = min(sub$member_area_count, na.rm = TRUE) != max(sub$member_area_count, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}

summary_df <- do.call(rbind, summary_rows)
summary_df <- summary_df[order(-summary_df$latest_member_area_count, summary_df$export_district_name), , drop = FALSE]
summary_df$rank_desc <- seq_len(nrow(summary_df))
summary_df <- summary_df[, c(
  "rank_desc",
  "export_district_name",
  "latest_yyyy_mm",
  "latest_member_area_count",
  "min_member_area_count",
  "max_member_area_count",
  "count_changed_over_time",
  "first_yyyy_mm",
  "last_yyyy_mm",
  "n_yyyy_mm"
), drop = FALSE]

# =========================
# 出力
# =========================

run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
out_root <- .population$figure_path("41_area_member_count_summary", run_id)
csv_dir <- file.path(out_root, "csv")
png_dir <- file.path(out_root, "png")
svg_dir <- file.path(out_root, "svg")
mkdir_p(csv_dir); mkdir_p(png_dir); mkdir_p(svg_dir)

summary_csv <- file.path(csv_dir, "area_member_count_latest_summary.csv")
n_by_ym_csv <- file.path(csv_dir, "area_member_count_by_yyyy_mm.csv")
write_csv_utf8(summary_df, summary_csv)
write_csv_utf8(counts_by_ym, n_by_ym_csv)

plot_df <- summary_df[!is.na(summary_df$latest_member_area_count), , drop = FALSE]
plot_df <- plot_df[order(plot_df$latest_member_area_count, decreasing = TRUE), , drop = FALSE]
plot_df$export_district_name <- factor(plot_df$export_district_name, levels = rev(plot_df$export_district_name))
plot_label_ym <- if (!is.null(TARGET_YYYY_MM_FOR_BAR) && nzchar(TARGET_YYYY_MM_FOR_BAR)) TARGET_YYYY_MM_FOR_BAR else "各地区の最新年月"

p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = export_district_name, y = latest_member_area_count)) +
  ggplot2::geom_col(width = 0.72) +
  ggplot2::geom_text(
    ggplot2::aes(label = latest_member_area_count),
    hjust = -0.15,
    size = 3.2
  ) +
  ggplot2::coord_flip(clip = "off") +
  ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
  ggplot2::labs(
    title = "地区別の町字数（降順）",
    subtitle = paste0("集計対象: area_role == 'member_area' / ", plot_label_ym),
    x = NULL,
    y = "町字数"
  ) +
  ggplot2::theme_minimal(base_family = "sans") +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold"),
    panel.grid.major.y = ggplot2::element_blank(),
    plot.margin = ggplot2::margin(10, 35, 10, 10)
  )

plot_height <- max(PLOT_HEIGHT_MIN_IN, PLOT_HEIGHT_PER_DISTRICT_IN * nrow(plot_df) + 2)
png_path <- file.path(png_dir, "area_member_count_latest_desc.png")
ggplot2::ggsave(
  filename = png_path,
  plot = p,
  width = PLOT_WIDTH_IN,
  height = plot_height,
  dpi = PLOT_DPI,
  bg = "white"
)

svg_path <- file.path(svg_dir, "area_member_count_latest_desc.svg")
if (requireNamespace("svglite", quietly = TRUE)) {
  ggplot2::ggsave(
    filename = svg_path,
    plot = p,
    width = PLOT_WIDTH_IN,
    height = plot_height,
    device = svglite::svglite,
    bg = "white"
  )
} else {
  svg_path <- NA_character_
}

message("============================================================")
message("町字数集計 完了")
message("input_41_run: ", INPUT_41_RUN_DIR)
message("output_dir: ", norm_path(out_root))
message("summary_csv: ", norm_path(summary_csv))
message("by_yyyy_mm_csv: ", norm_path(n_by_ym_csv))
message("png: ", norm_path(png_path))
if (!is.na(svg_path)) message("svg: ", norm_path(svg_path))
message("districts: ", nrow(summary_df))
message("============================================================")

print(summary_df, row.names = FALSE)
