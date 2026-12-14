# -*- coding: UTF-8 -*-
# 99_浜松市・現行3区・地区の最新人口と世帯数をHTML・CSV出力.R
# v0.6-current-admin-only-total-sex
#
# 目的:
#   41工程の population_indicators と、42工程の latest_households_by_area を結合し、
#   浜松市・各区・各地区の最新概況を目視用HTML/CSVとして出力する。
#
# 出力項目:
#   地域、エリア、総人口、平均年齢、世帯数、平均世帯員、従属人口比率、高齢化率
#
# 位置づけ:
#   正規工程ではなく、目視確認用の簡易スクリプト。
#   人口指標は再計算せず、41工程の出力値を読む。
#   新規に計算するのは「平均世帯員 = 総人口 / 世帯数」だけ。

# =========================
# 設定
# =========================

PROJECT_ROOT <- .population$workspace

INPUT_41_RUN_DIR <- .population$input("41")
INPUT_HOUSEHOLD_RUN_DIR <- .population$input("households")

EXCLUDE_AREAS <- c("花川地区")

# 地区の表示カテゴリ。
# ここでは現在の行政区ではなく、指定された region（概ね旧区・地域単位）で地区を並べる。
ORDER_BY_REGION <- list(
  kita = c("三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区"),
  higashi = c("中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区"),
  nishi = c("伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区"),
  minami = c("五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区"),
  naka = c("アクト地区", "三方原地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区"),
  hamakita = c("麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区"),
  tenryu = c("天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")
)

REGION_LABELS <- c(
  kita = "旧北区系",
  higashi = "旧東区系",
  nishi = "旧西区系",
  minami = "旧南区系",
  naka = "旧中区系",
  hamakita = "旧浜北区系",
  tenryu = "天竜区系"
)

OUTPUT_ROOT <- .population$figure_path("99_current_admin_overview")
OUTPUT_CSV_NAME <- "latest_area_overview.csv"
OUTPUT_HTML_NAME <- "latest_area_overview.html"
OUTPUT_JOIN_CHECK_NAME <- "join_check.csv"
SCRIPT_VERSION <- "v0.6-current-admin-only-total-sex"

REQUIRED_ADMIN_AREAS <- c("浜松市", "中央区", "浜名区", "天竜区")
CURRENT_ADMIN_AREAS <- REQUIRED_ADMIN_AREAS
FILTER_TO_TOTAL_SEX_IF_AVAILABLE <- TRUE
EXPECTED_OUTPUT_ROWS <- 54L  # 浜松市1 + 現行3区 + 地区50（花川地区除外後）
STOP_IF_REQUIRED_ADMIN_MISSING <- TRUE
OPEN_HTML_AFTER_EXPORT <- TRUE

# =========================
# 基本関数
# =========================

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

console_box <- function(title, lines = character(0), status = c("info", "ok", "warn", "error")) {
  status <- match.arg(status)
  prefix <- switch(status, ok = "OK", warn = "WARN", error = "ERROR", info = "INFO")
  message("------------------------------------------------------------")
  message(prefix, " | ", title)
  message("------------------------------------------------------------")
  if (length(lines) > 0) for (ln in lines) message(ln)
  message("------------------------------------------------------------")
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

parse_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- gsub(",", "", as.character(x))
  x <- trimws(x)
  x[x == ""] <- NA_character_
  suppressWarnings(as.numeric(x))
}

latest_run_dir <- function(root, required_rel_files = character(0), either_rel_files = character(0)) {
  if (!dir.exists(root)) stop("入力rootが存在しません: ", root, call. = FALSE)
  candidates <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  if (length(candidates) == 0) stop("runフォルダが見つかりません: ", root, call. = FALSE)

  ok_required <- rep(TRUE, length(candidates))
  if (length(required_rel_files) > 0) {
    ok_required <- vapply(candidates, function(d) all(file.exists(file.path(d, required_rel_files))), logical(1))
  }

  ok_either <- rep(TRUE, length(candidates))
  if (length(either_rel_files) > 0) {
    ok_either <- vapply(candidates, function(d) any(file.exists(file.path(d, either_rel_files))), logical(1))
  }

  candidates <- candidates[ok_required & ok_either]
  if (length(candidates) == 0) stop("必要ファイルを持つrunが見つかりません: ", root, call. = FALSE)
  candidates[order(basename(candidates), decreasing = TRUE)][1]
}

html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

fmt_int <- function(x) {
  if (length(x) == 0 || is.na(x)) return("")
  format(as.integer(round(as.numeric(x))), big.mark = ",", scientific = FALSE, trim = TRUE)
}

fmt_num <- function(x, digits = 2) {
  # round() だけだと 45.10 が 45.1 と表示されるため、表示用は文字列として小数桁を固定する。
  if (length(x) == 0 || is.na(x)) return("")
  formatC(as.numeric(x), format = "f", digits = digits, big.mark = ",")
}

fmt_num_plain <- function(x, digits = 2) {
  # CSV用。桁区切りを入れず、小数第2位までを文字列として固定する。
  if (length(x) == 0 || is.na(x)) return("")
  formatC(as.numeric(x), format = "f", digits = digits)
}

fmt_pct <- function(x, digits = 2) {
  if (length(x) == 0 || is.na(x)) return("")
  paste0(fmt_num(x, digits), "%")
}

# =========================
# 入力読込
# =========================

read_population_indicators_from_41 <- function(run_dir) {
  manifest_path <- file.path(run_dir, "audit", "export_manifest.csv")
  manifest <- read_csv_auto(manifest_path)

  required_manifest_cols <- c("profile_name", "export_file_label", "file_type", "path")
  missing_manifest_cols <- setdiff(required_manifest_cols, names(manifest))
  if (length(missing_manifest_cols) > 0) {
    stop("41工程 manifest に必要列がありません: ", paste(missing_manifest_cols, collapse = ", "), call. = FALSE)
  }

  mf <- manifest[
    manifest$export_file_label == "population_indicators" &
      manifest$profile_name == "indicators_by_district" &
      manifest$file_type %in% c("rds", "csv"),
    , drop = FALSE
  ]

  if (nrow(mf) == 0) stop("41工程 manifest から population_indicators が見つかりません。", call. = FALSE)

  # 同じ内容がCSV/RDSで両方ある場合はRDSを優先する。
  if (any(mf$file_type == "rds")) mf <- mf[mf$file_type == "rds", , drop = FALSE]

  paths <- as.character(mf$path)
  paths <- paths[file.exists(paths)]
  if (length(paths) == 0) stop("41工程 population_indicators の実ファイルが見つかりません。manifestのpathを確認してください。", call. = FALSE)

  dfs <- lapply(paths, function(p) {
    x <- read_table_auto(p)
    x$source_file_path_41 <- norm_path(p)
    x
  })
  pop <- do.call(rbind, dfs)

  required_cols <- c(
    "yyyy_mm", "area_role", "area_level", "area_sort_order", "area_name_canonical", "area_display_name",
    "total_population", "average_age", "dependency_ratio", "aging_rate"
  )
  missing_cols <- setdiff(required_cols, names(pop))
  if (length(missing_cols) > 0) {
    stop("41工程 population_indicators に必要列がありません: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  # 41工程は sex = total / male / female を出す設定の場合がある。
  # この目視表は男女計だけを見るため、sex列があれば total に絞る。
  if (isTRUE(FILTER_TO_TOTAL_SEX_IF_AVAILABLE) && "sex" %in% names(pop)) {
    pop <- pop[is.na(pop$sex) | pop$sex == "total", , drop = FALSE]
  }

  pop <- pop[pop$area_role == "district_total" & pop$area_level %in% c("city", "ward", "district"), , drop = FALSE]
  pop <- pop[!pop$area_name_canonical %in% EXCLUDE_AREAS, , drop = FALSE]

  # 最新の概況表なので、行政単位は現行の「浜松市・中央区・浜名区・天竜区」だけにする。
  # 旧中区・旧東区・旧西区・旧南区・旧北区・旧浜北区などは、
  # 2023-04等の古い年月として混ざるため除外する。
  pop <- pop[
    (pop$area_level == "city" & pop$area_name_canonical == "浜松市") |
      (pop$area_level == "ward" & pop$area_name_canonical %in% CURRENT_ADMIN_AREAS) |
      (pop$area_level == "district"),
    , drop = FALSE
  ]

  pop$total_population <- parse_num(pop$total_population)
  pop$average_age <- parse_num(pop$average_age)
  pop$dependency_ratio <- parse_num(pop$dependency_ratio)
  pop$aging_rate <- parse_num(pop$aging_rate)
  pop$area_sort_order <- parse_num(pop$area_sort_order)

  key <- paste(pop$area_level, pop$area_name_canonical, sep = "\r")
  pop$key <- key
  pop <- pop[order(pop$key, pop$yyyy_mm, decreasing = TRUE), , drop = FALSE]
  pop <- pop[!duplicated(pop$key), , drop = FALSE]
  pop$key <- NULL

  pop
}

read_households_from_42 <- function(run_dir) {
  rds_path <- file.path(run_dir, "latest_households_by_area.rds")
  csv_path <- file.path(run_dir, "latest_households_by_area.csv")
  path <- if (file.exists(rds_path)) rds_path else csv_path
  if (!file.exists(path)) stop("世帯数出力が見つかりません: ", run_dir, call. = FALSE)

  hh <- read_table_auto(path)
  required_cols <- c("area_level", "area_name", "source_yyyy_mm", "households_total", "extraction_status")
  missing_cols <- setdiff(required_cols, names(hh))
  if (length(missing_cols) > 0) {
    stop("latest_households_by_area に必要列がありません: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  hh <- hh[hh$area_level %in% c("city", "ward", "district"), , drop = FALSE]
  hh <- hh[!hh$area_name %in% EXCLUDE_AREAS, , drop = FALSE]
  hh$households_total <- parse_num(hh$households_total)

  hh$household_source_file <- norm_path(path)
  hh
}

# =========================
# 結合・出力
# =========================

make_join_check <- function(pop, hh) {
  pop_key <- paste(pop$area_level, pop$area_name_canonical, sep = "\r")
  hh_key <- paste(hh$area_level, hh$area_name, sep = "\r")
  keys <- sort(unique(c(pop_key, hh_key)))

  out <- data.frame(
    area_level = sub("\r.*$", "", keys),
    area_name = sub("^.*\r", "", keys),
    in_population = keys %in% pop_key,
    in_households = keys %in% hh_key,
    joined = keys %in% pop_key & keys %in% hh_key,
    stringsAsFactors = FALSE
  )

  bad_hh <- hh[is.na(hh$extraction_status) | hh$extraction_status != "ok", c("area_level", "area_name", "extraction_status"), drop = FALSE]
  out$note <- ""
  out$note[!out$in_population] <- "人口側にありません"
  out$note[!out$in_households] <- "世帯数側にありません"
  if (nrow(bad_hh) > 0) {
    bad_key <- paste(bad_hh$area_level, bad_hh$area_name, sep = "\r")
    out$note[keys %in% bad_key] <- paste0(out$note[keys %in% bad_key], ifelse(nzchar(out$note[keys %in% bad_key]), " / ", ""), "世帯数抽出ステータスがokではありません")
  }

  out
}

build_region_master <- function() {
  dfs <- lapply(seq_along(ORDER_BY_REGION), function(i) {
    region_code <- names(ORDER_BY_REGION)[i]
    data.frame(
      area_name_canonical = ORDER_BY_REGION[[i]],
      region_code = region_code,
      region_label = unname(REGION_LABELS[region_code]),
      region_order = i,
      region_area_order = seq_along(ORDER_BY_REGION[[i]]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, dfs)
}

add_region_columns <- function(df) {
  region_master <- build_region_master()
  out <- merge(df, region_master, by = "area_name_canonical", all.x = TRUE, sort = FALSE)
  out$region_code[out$area_level != "district"] <- NA_character_
  out$region_label[out$area_level != "district"] <- "行政単位"
  out$region_order[out$area_level != "district"] <- NA_integer_
  out$region_area_order[out$area_level != "district"] <- NA_integer_

  unknown <- out$area_level == "district" & is.na(out$region_code)
  if (any(unknown)) {
    out$region_code[unknown] <- "unknown"
    out$region_label[unknown] <- "未分類"
    out$region_order[unknown] <- 999L
    out$region_area_order[unknown] <- ifelse(is.na(out$area_sort_order[unknown]), 9999L, as.integer(out$area_sort_order[unknown]))
  }

  out
}

make_sort_key <- function(area_level, area_name, area_sort_order, region_order, region_area_order) {
  explicit_admin <- c("浜松市" = 0L, "中央区" = 10L, "浜名区" = 11L, "天竜区" = 12L)
  ifelse(
    area_name %in% names(explicit_admin),
    unname(explicit_admin[area_name]),
    ifelse(
      area_level == "district",
      1000L + ifelse(is.na(region_order), 999L, as.integer(region_order)) * 100L +
        ifelse(is.na(region_area_order), 99L, as.integer(region_area_order)),
      900L + ifelse(is.na(area_sort_order), 99L, as.integer(area_sort_order))
    )
  )
}

make_html <- function(display_df, meta, output_path) {
  rows <- character(0)
  last_region <- NA_character_
  for (i in seq_len(nrow(display_df))) {
    is_district <- identical(display_df$area_level_internal[i], "district")
    if (is_district && !identical(display_df$地域[i], last_region)) {
      rows <- c(rows, paste0(
        '<tr class="region"><td colspan="8">', html_escape(display_df$地域[i]), '</td></tr>'
      ))
      last_region <- display_df$地域[i]
    }

    cls <- if (display_df$area_level_internal[i] %in% c("city", "ward")) "admin" else "district"
    vals <- c(
      display_df$地域[i], display_df$エリア[i], display_df$総人口[i], display_df$平均年齢[i], display_df$世帯数[i],
      display_df$平均世帯員[i], display_df$従属人口比率[i], display_df$高齢化率[i]
    )
    rows <- c(rows, paste0(
      '<tr class="', cls, '">',
      paste0('<td>', html_escape(vals), '</td>', collapse = ""),
      '</tr>'
    ))
  }

  html <- c(
    '<!doctype html>',
    '<html lang="ja">',
    '<head>',
    '<meta charset="UTF-8">',
    '<title>最新エリア概況</title>',
    '<style>',
    'body { font-family: "Yu Gothic", "Meiryo", sans-serif; margin: 24px; color: #222; }',
    'h1 { font-size: 22px; margin: 0 0 12px 0; }',
    '.meta { background: #f2f2f2; border: 1px solid #d0d0d0; padding: 12px 14px; margin-bottom: 18px; line-height: 1.7; }',
    'table { border-collapse: collapse; width: 100%; font-size: 13px; }',
    'th { position: sticky; top: 0; background: #333; color: white; padding: 8px; border: 1px solid #555; text-align: right; }',
    'th:first-child, th:nth-child(2) { text-align: left; }',
    'td { padding: 7px 8px; border: 1px solid #d8d8d8; text-align: right; }',
    'td:first-child, td:nth-child(2) { text-align: left; white-space: nowrap; }',
    'tr.admin { font-weight: 700; background: #f7f7f7; }',
    'tr.region td { background: #e9e9e9; font-weight: 700; text-align: left; border-top: 2px solid #999; }',
    'tr.district:nth-child(even) { background: #fbfbfb; }',
    '.warn { color: #8a4b00; font-weight: 700; }',
    '</style>',
    '</head>',
    '<body>',
    '<h1>最新エリア概況</h1>',
    '<div class="meta">',
    paste0('出力日時: ', html_escape(meta$executed_at), '<br>'),
    paste0('人口データ年月: ', html_escape(meta$population_yyyy_mm), '<br>'),
    paste0('世帯数データ年月: ', html_escape(meta$household_yyyy_mm), '<br>'),
    paste0('除外エリア: ', html_escape(meta$exclude_areas), '<br>'),
    if (!identical(meta$population_yyyy_mm, meta$household_yyyy_mm)) {
      '<span class="warn">※人口データ年月と世帯数データ年月が異なります。平均世帯員は目視確認用です。</span>'
    } else {
      '人口データ年月と世帯数データ年月は一致しています。'
    },
    '</div>',
    '<table>',
    '<thead><tr><th>地域</th><th>エリア</th><th>総人口</th><th>平均年齢</th><th>世帯数</th><th>平均世帯員</th><th>従属人口比率</th><th>高齢化率</th></tr></thead>',
    '<tbody>',
    rows,
    '</tbody>',
    '</table>',
    '</body>',
    '</html>'
  )

  mkdir_p(dirname(output_path))
  con <- file(output_path, "w", encoding = "UTF-8")
  tryCatch(writeLines(html, con, useBytes = TRUE), finally = close(con))
}

run_export <- function() {
  step41_root <- file.path(PROJECT_ROOT, "data", "exports", "41_area_csv_rds")
  household_root <- file.path(PROJECT_ROOT, "data", "exports", "42_latest_households_from_excel")

  if (is.null(INPUT_41_RUN_DIR)) {
    INPUT_41_RUN_DIR <<- latest_run_dir(step41_root, required_rel_files = file.path("audit", "export_manifest.csv"))
  }
  if (is.null(INPUT_HOUSEHOLD_RUN_DIR)) {
    INPUT_HOUSEHOLD_RUN_DIR <<- latest_run_dir(
      household_root,
      either_rel_files = c("latest_households_by_area.rds", "latest_households_by_area.csv")
    )
  }

  console_box(
    title = "最新エリア概況の作成を開始",
    lines = c(
      paste0("PROJECT_ROOT: ", norm_path(PROJECT_ROOT)),
      paste0("41工程run: ", norm_path(INPUT_41_RUN_DIR)),
      paste0("世帯数run: ", norm_path(INPUT_HOUSEHOLD_RUN_DIR)),
      paste0("script_version: ", SCRIPT_VERSION),
      paste0("除外エリア: ", paste(EXCLUDE_AREAS, collapse = ", ")),
      paste0("地区カテゴリ: ", paste(unname(REGION_LABELS), collapse = " / "))
    ),
    status = "info"
  )

  pop <- read_population_indicators_from_41(INPUT_41_RUN_DIR)
  hh <- read_households_from_42(INPUT_HOUSEHOLD_RUN_DIR)
  join_check <- make_join_check(pop, hh)

  hh_ok <- hh[hh$extraction_status == "ok", , drop = FALSE]
  hh_key <- data.frame(
    area_level = hh_ok$area_level,
    area_name_canonical = hh_ok$area_name,
    source_yyyy_mm_household = hh_ok$source_yyyy_mm,
    households_total = hh_ok$households_total,
    stringsAsFactors = FALSE
  )

  pop$join_order <- seq_len(nrow(pop))
  joined <- merge(pop, hh_key, by = c("area_level", "area_name_canonical"), all.x = TRUE, sort = FALSE)
  joined <- add_region_columns(joined)
  joined$sort_key <- make_sort_key(
    joined$area_level,
    joined$area_name_canonical,
    joined$area_sort_order,
    joined$region_order,
    joined$region_area_order
  )
  joined <- joined[order(joined$sort_key, joined$area_name_canonical), , drop = FALSE]

  joined$average_household_members <- ifelse(
    is.na(joined$households_total) | joined$households_total <= 0,
    NA_real_,
    round(joined$total_population / joined$households_total, 2)
  )

  out_numeric <- data.frame(
    地域 = joined$region_label,
    エリア = joined$area_name_canonical,
    総人口 = as.integer(round(joined$total_population)),
    平均年齢 = round(joined$average_age, 2),
    世帯数 = as.integer(round(joined$households_total)),
    平均世帯員 = round(joined$average_household_members, 2),
    従属人口比率 = round(joined$dependency_ratio, 2),
    高齢化率 = round(joined$aging_rate, 2),
    stringsAsFactors = FALSE
  )

  # CSVも目視用途なので、小数列は数値ではなく文字列として小数第2位まで固定する。
  # CSVには % を付けない。Excelで直接開くと末尾0が落ちることがあるため、厳密な表示確認はHTMLを見る。
  out <- data.frame(
    地域 = out_numeric$地域,
    エリア = out_numeric$エリア,
    総人口 = out_numeric$総人口,
    平均年齢 = vapply(out_numeric$平均年齢, fmt_num_plain, character(1), digits = 2),
    世帯数 = out_numeric$世帯数,
    平均世帯員 = vapply(out_numeric$平均世帯員, fmt_num_plain, character(1), digits = 2),
    従属人口比率 = vapply(out_numeric$従属人口比率, fmt_num_plain, character(1), digits = 2),
    高齢化率 = vapply(out_numeric$高齢化率, fmt_num_plain, character(1), digits = 2),
    stringsAsFactors = FALSE
  )
  out$平均年齢[is.na(out_numeric$平均年齢)] <- ""
  out$平均世帯員[is.na(out_numeric$平均世帯員)] <- ""
  out$従属人口比率[is.na(out_numeric$従属人口比率)] <- ""
  out$高齢化率[is.na(out_numeric$高齢化率)] <- ""

  display <- data.frame(
    area_level_internal = joined$area_level,
    地域 = out_numeric$地域,
    エリア = out_numeric$エリア,
    総人口 = vapply(out_numeric$総人口, fmt_int, character(1)),
    平均年齢 = vapply(out_numeric$平均年齢, fmt_num, character(1), digits = 2),
    世帯数 = vapply(out_numeric$世帯数, fmt_int, character(1)),
    平均世帯員 = vapply(out_numeric$平均世帯員, fmt_num, character(1), digits = 2),
    従属人口比率 = vapply(out_numeric$従属人口比率, fmt_pct, character(1), digits = 2),
    高齢化率 = vapply(out_numeric$高齢化率, fmt_pct, character(1), digits = 2),
    stringsAsFactors = FALSE
  )

  run_id <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
  run_root <- file.path(OUTPUT_ROOT, run_id)
  mkdir_p(run_root)

  csv_path <- file.path(run_root, OUTPUT_CSV_NAME)
  html_path <- file.path(run_root, OUTPUT_HTML_NAME)
  join_check_path <- file.path(run_root, OUTPUT_JOIN_CHECK_NAME)

  write_csv_utf8_bom(out, csv_path)
  write_csv_utf8_bom(join_check, join_check_path)

  population_yyyy_mm <- paste(sort(unique(joined$yyyy_mm)), collapse = ", ")
  household_yyyy_mm <- paste(sort(unique(na.omit(hh$source_yyyy_mm))), collapse = ", ")
  meta <- list(
    executed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    script_version = SCRIPT_VERSION,
    population_yyyy_mm = population_yyyy_mm,
    household_yyyy_mm = household_yyyy_mm,
    exclude_areas = paste(EXCLUDE_AREAS, collapse = ", ")
  )
  make_html(display, meta, html_path)

  required_missing <- REQUIRED_ADMIN_AREAS[!(REQUIRED_ADMIN_AREAS %in% out$エリア) | is.na(out$世帯数[match(REQUIRED_ADMIN_AREAS, out$エリア)])]
  if (length(required_missing) > 0 && isTRUE(STOP_IF_REQUIRED_ADMIN_MISSING)) {
    console_box(
      title = "必須行政単位の結合に失敗",
      lines = c(
        paste0("不足: ", paste(required_missing, collapse = ", ")),
        paste0("確認ファイル: ", norm_path(join_check_path))
      ),
      status = "error"
    )
    stop("浜松市・3区のいずれかが人口/世帯数で結合できません。", call. = FALSE)
  }

  if (!is.na(EXPECTED_OUTPUT_ROWS) && nrow(out) != EXPECTED_OUTPUT_ROWS) {
    console_box(
      title = "出力行数が期待値と違います",
      lines = c(
        paste0("実際: ", nrow(out), "件"),
        paste0("期待: ", EXPECTED_OUTPUT_ROWS, "件"),
        "旧区や想定外地区が混ざっていないか、HTML/CSVとjoin_check.csvを確認してください。"
      ),
      status = "warn"
    )
  }

  console_box(
    title = "最新エリア概況を作成しました",
    lines = c(
      paste0("出力先: ", norm_path(run_root)),
      paste0("HTML: ", norm_path(html_path)),
      paste0("CSV: ", norm_path(csv_path)),
      paste0("結合確認: ", norm_path(join_check_path)),
      paste0("出力行数: ", nrow(out), "件", ifelse(!is.na(EXPECTED_OUTPUT_ROWS), paste0(" / 期待 ", EXPECTED_OUTPUT_ROWS, "件"), "")),
      paste0("人口データ年月: ", population_yyyy_mm),
      paste0("世帯数データ年月: ", household_yyyy_mm)
    ),
    status = "ok"
  )

  if (isTRUE(OPEN_HTML_AFTER_EXPORT)) {
    try(utils::browseURL(html_path), silent = TRUE)
  }

  invisible(out)
}

# RStudioでこのファイルをすべて選択して Ctrl+Enter しても実行される。
# source("99_浜松市・現行3区・地区の最新人口と世帯数をHTML・CSV出力.R") でも実行される。
result <- run_export()
