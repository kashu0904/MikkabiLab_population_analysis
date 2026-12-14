# -*- coding: UTF-8 -*-
# 05_指定地区で選んだ種類の人口グラフを試験出力.R
# 50工程 ggplot2系図表 選択一括確認用スクリプト
#
# 目的:
#   50_観測人口の推移・年齢構成・人口ピラミッドを出力.R 本体は変更せず、
#   41工程RDSを入力にして、指定地区・指定図種の ggplot2 系図表だけを
#   指定フォルダ直下へ PNG / PDF / SVG で一括出力する。
#
# 重要:
#   - このファイルはテスト専用。50工程本体はそのまま使う。
#   - 旧版の TEST_PLOT_TYPE / TEST_TARGET_DISTRICT / TEST_AREA_NAME は読まない。
#     RStudio の Global Environment に古い変数が残っていても、このファイル内の設定を優先する。
#   - 人口ピラミッドは対象外。人口ピラミッドまで含める場合は50工程本体を使う。
#   - 図表本体は TEST_OUTPUT_DIR 直下へ野ざらし出力する。形式/図表/地区の階層は作らない。
#
# 配置:
#   50_population_plot_system/scripts/05_指定地区で選んだ種類の人口グラフを試験出力.R
#
# 実行例:
#   source("scripts/05_指定地区で選んだ種類の人口グラフを試験出力.R", encoding = "UTF-8")


# =========================
# テスト出力設定
# =========================
# 基本的には、この設定ブロックだけ編集する。

# 41工程runを明示したい場合だけ指定。NULLなら最新runを自動選択。
INPUT_41_RUN_DIR <- .population$input("41")

# 対象地区。
# 例1: c("三ヶ日地区")
# 例2: c("三ヶ日地区", "引佐地区", "細江地区")
# 例3: character(0) にすると、41工程manifestにある全地区を対象にする。
TEST_TARGET_DISTRICTS <- c("三ヶ日地区")

# 図種。
# "all" で ggplot2 系全図種。
# 個別指定例:最新年年齢3区分人口構成比
#   c("ratio_ageing", "latest_total_bar")
#   c("高齢化率推移", "最新年各町字人口比較", "最新年各町字人口構成比","年齢3区分総人口推移","最新年各町字高齢化率比較")
TEST_PLOT_TYPES <- c("高齢化率推移", "最新年各町字人口比較", "最新年各町字人口構成比","年齢3区分総人口推移","最新年各町字高齢化率比較")

# 通常推移図のページ選択。
#   "district_total" : 各地区の地区全体ページだけ出力。通常はこれ。
#   "all"            : 地区全体 + 全町字ページを全部出力。
#   "selected"       : TEST_AREA_NAMES で指定したページだけ出力。
# latest_* 系の比較図は、地区内町字比較の1枚図なので、この指定は使わない。
TEST_AREA_MODE <- "district_total"
TEST_AREA_NAMES <- character(0)
# 例:
# TEST_AREA_MODE <- "selected"
# TEST_AREA_NAMES <- c("三ヶ日町宇志", "三ヶ日町三ヶ日")

# 推移図の対象月。4月だけなら c("04")。全月なら character(0)。
TEST_TREND_MONTHS <- c("04")

# 出力形式。png / pdf / svg から指定。
TEST_OUTPUT_FORMATS <- c("svg")

# 出力先。図表本体はこのフォルダ直下へ野ざらしで出す。
# 形式/図表/地区の階層フォルダは作らない。
if (!exists("TEST_OUTPUT_DIR")) TEST_OUTPUT_DIR <- NULL

# TRUEなら同名ファイルを上書きする。FALSEなら既存ファイルがある時点で止める。
TEST_OVERWRITE <- TRUE

# 監査ログだけは _pop50_selected_gg_test_audit/audit に出す。図表本体とは分ける。
TEST_RESET_AUDIT <- TRUE

# PNG解像度。
TEST_PNG_DPI <- 300

# SVGを一部図種だけに絞る場合に指定。character(0) ならSVGも全指定図種を出す。
# 例: TEST_SVG_TYPES <- c("ratio_ageing", "latest_total_bar")
TEST_SVG_TYPES <- character(0)

# エラーが出た図種で処理を止めるか。
# FALSEなら50工程本体と同じく、エラー図種を skipped.csv に記録して次へ進む。
TEST_STOP_ON_ERROR <- FALSE


# =========================
# bootstrap
# =========================


pop50_test_required_libs <- c(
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

pop50_ensure_package("jsonlite")
pop50_ensure_package("dplyr")
pop50_ensure_package("tidyr")
pop50_ensure_package("ggplot2")
pop50_ensure_package("scales")
if ("svg" %in% tolower(as.character(TEST_OUTPUT_FORMATS))) pop50_ensure_package("svglite")

source(file.path(CODE_ROOT, "lib", "50_人口図表の配色・文字・レイアウト設定.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R"), encoding = "UTF-8", local = environment())
source(file.path(CODE_ROOT, "lib", "50_人口推移・年齢構成・人口指標のグラフ作成.R"), encoding = "UTF-8", local = environment())


# =========================
# helper
# =========================

pop50_test_gg_plot_types <- c(
  "pop_00_04",
  "pop_00_14",
  "pop_15_64",
  "pop_65_plus",
  "pop_age3_count",
  "pop_age3_share",
  "pop_age20_count",
  "pop_age20_share",
  "ratio_ageing",
  "ratio_late",
  "ratio_dep",
  "ratio_dep_youth",
  "ratio_dep_old",
  "ratio_all",
  "latest_arate_bar",
  "latest_total_bar",
  "latest_total_pie",
  "latest_age3_pie"
)

pop50_test_latest_gg_types <- c("latest_arate_bar", "latest_total_bar", "latest_total_pie", "latest_age3_pie")

pop50_test_normalize_character <- function(x) {
  x <- trimws(as.character(x %||% character(0)))
  x[!is.na(x) & nzchar(x)]
}

pop50_test_normalize_formats <- function(x) {
  x <- unique(tolower(pop50_test_normalize_character(x)))
  allowed <- c("png", "pdf", "svg")
  if (length(x) == 0) stop("TEST_OUTPUT_FORMATS が空です。png / pdf / svg のいずれかを指定してください。", call. = FALSE)
  bad <- setdiff(x, allowed)
  if (length(bad) > 0) {
    stop("未対応のTEST_OUTPUT_FORMATSです: ", paste(bad, collapse = ", "), "。対応形式: ", paste(allowed, collapse = ", "), call. = FALSE)
  }
  x
}

pop50_test_resolve_plot_types <- function(x) {
  x <- pop50_test_normalize_character(x)
  if (length(x) == 0) stop("TEST_PLOT_TYPES が空です。", call. = FALSE)
  if (length(x) == 1 && identical(tolower(x), "all")) return(pop50_test_gg_plot_types)

  ids <- stats::setNames(pop50_test_gg_plot_types, pop50_test_gg_plot_types)
  labels <- stats::setNames(pop50_test_gg_plot_types, vapply(pop50_test_gg_plot_types, pop50_plot_type_label, character(1)))
  aliases <- c(ids, labels)

  resolved <- character(0)
  bad <- character(0)
  for (one in x) {
    hit <- aliases[[one]]
    if (!is.null(hit) && length(hit) == 1 && nzchar(hit)) {
      resolved <- c(resolved, unname(hit))
    } else {
      bad <- c(bad, one)
    }
  }

  if (length(bad) > 0) {
    stop(paste0(
      "未知のTEST_PLOT_TYPESです: ", paste(bad, collapse = ", "), "\n",
      "指定可能な図種:\n",
      paste(
        sprintf("  - %s : %s", pop50_test_gg_plot_types, vapply(pop50_test_gg_plot_types, pop50_plot_type_label, character(1))),
        collapse = "\n"
      )
    ), call. = FALSE)
  }

  unique(resolved)
}

pop50_test_select_row_one <- function(area_names, target_area_name, target_district) {
  target_area_name <- as.character(target_area_name %||% "")
  if (!nzchar(target_area_name)) return(1L)

  exact <- which(area_names == target_area_name)
  if (length(exact) == 1) return(exact)
  if (length(exact) > 1) stop("TEST_AREA_NAMES が複数行に一致しました: ", target_area_name, call. = FALSE)

  if (identical(target_area_name, target_district)) return(1L)

  contains <- which(grepl(target_area_name, area_names, fixed = TRUE))
  if (length(contains) == 1) return(contains)

  stop(paste0(
    "TEST_AREA_NAMES に一致するページがありません: ", target_area_name, "\n",
    "利用可能なarea_name:\n  - ", paste(area_names, collapse = "\n  - ")
  ), call. = FALSE)
}

pop50_test_select_rows <- function(rows, area_mode, area_names_selected, target_district) {
  if (length(rows) == 0) stop("plot rows が空です。", call. = FALSE)
  area_names <- vapply(rows, function(x) as.character(x$area_name %||% ""), character(1))

  mode <- tolower(trimws(as.character(area_mode %||% "district_total")))
  if (mode %in% c("district_total", "district", "total", "first")) return(1L)
  if (mode %in% c("all", "all_pages", "member_areas")) return(seq_along(rows))
  if (mode %in% c("members_only", "areas_only")) {
    if (length(rows) <= 1) return(integer(0))
    return(seq_along(rows)[-1L])
  }
  if (mode %in% c("selected", "select", "area_names")) {
    area_names_selected <- pop50_test_normalize_character(area_names_selected)
    if (length(area_names_selected) == 0) stop("TEST_AREA_MODE='selected' ですが TEST_AREA_NAMES が空です。", call. = FALSE)
    return(unique(vapply(area_names_selected, function(a) pop50_test_select_row_one(area_names, a, target_district), integer(1))))
  }

  stop("未知のTEST_AREA_MODEです: ", area_mode, "。 district_total / all / members_only / selected のいずれかを指定してください。", call. = FALSE)
}

pop50_test_formats_for_plot_type <- function(plot_type, formats, svg_types = character(0)) {
  fmts <- formats
  svg_types <- pop50_test_normalize_character(svg_types)
  if ("svg" %in% fmts && length(svg_types) > 0 && !plot_type %in% svg_types) {
    fmts <- setdiff(fmts, "svg")
  }
  fmts
}

pop50_test_read_exported_paths <- function(export_csv) {
  if (!file.exists(export_csv)) return(character(0))
  x <- tryCatch(
    read.csv(export_csv, stringsAsFactors = FALSE, fileEncoding = "UTF-8", check.names = FALSE),
    error = function(e) data.frame()
  )
  if (nrow(x) == 0 || !"path" %in% names(x)) return(character(0))
  unique(pop50_norm_path(x$path))
}

pop50_test_available_districts <- function(mf) {
  x <- unique(mf$export_district_name[
    mf$file_type == "rds" &
      mf$export_file_label == "population_indicators" &
      mf$output_category == "地区"
  ])
  x <- x[!is.na(x) & nzchar(x)]
  x
}


pop50_test_flat_stem <- function(group_profile, group_name, plot_type, area_name = NULL, page_no = NULL, cfg) {
  group_export_name <- pop50_format_group_export_name(group_profile, group_name, cfg)
  type_label <- pop50_plot_type_label(plot_type)
  parts <- c(group_export_name, type_label)
  if (!is.null(page_no)) parts <- c(parts, sprintf("%02d", as.integer(page_no)))
  area_name <- as.character(area_name %||% "")
  if (nzchar(area_name)) parts <- c(parts, area_name)
  pop50_safe_filename(paste(parts, collapse = "__"))
}

pop50_test_flat_path <- function(output_dir, stem, fmt) {
  file.path(output_dir, paste0(stem, ".", fmt))
}

pop50_test_check_overwrite <- function(paths, overwrite) {
  paths <- unique(as.character(paths))
  existing <- paths[file.exists(paths)]
  if (length(existing) > 0 && !isTRUE(overwrite)) {
    stop(paste0(
      "出力先ファイルが既に存在します。上書きするなら TEST_OVERWRITE <- TRUE にしてください:\n  - ",
      paste(existing, collapse = "\n  - ")
    ), call. = FALSE)
  }
  invisible(TRUE)
}

pop50_test_export_gg_plotset_flat <- function(plot_rows, output_dir, group_profile, group_name, plot_type, cfg, log, overwrite = TRUE) {
  if (length(plot_rows) == 0) {
    pop50_record_skip(log, group_profile, group_name, plot_type, "all", "plot_rows が空です")
    return(invisible(FALSE))
  }

  pop50_mkdir_p(output_dir)
  w <- cfg$export$gg_width_in
  h <- cfg$export$gg_height_in
  type_label <- pop50_plot_type_label(plot_type)

  planned <- character(0)
  for (fmt in cfg$export$formats) {
    if (identical(fmt, "pdf")) {
      stem <- pop50_test_flat_stem(group_profile, group_name, plot_type, area_name = NULL, page_no = NULL, cfg = cfg)
      planned <- c(planned, pop50_test_flat_path(output_dir, stem, fmt))
    } else {
      for (i in seq_along(plot_rows)) {
        stem <- pop50_test_flat_stem(group_profile, group_name, plot_type, area_name = plot_rows[[i]]$area_name, page_no = i - 1L, cfg = cfg)
        planned <- c(planned, pop50_test_flat_path(output_dir, stem, fmt))
      }
    }
  }
  pop50_test_check_overwrite(planned, overwrite)

  for (fmt in cfg$export$formats) {
    if (identical(fmt, "pdf")) {
      stem <- pop50_test_flat_stem(group_profile, group_name, plot_type, area_name = NULL, page_no = NULL, cfg = cfg)
      pdf_path <- pop50_test_flat_path(output_dir, stem, fmt)
      ok <- TRUE
      tryCatch({
        grDevices::pdf(pdf_path, width = w, height = h, family = cfg$export$pdf_family %||% "Japan1GothicBBB", onefile = TRUE, bg = cfg$export$bg %||% "white")
        on.exit(try(grDevices::dev.off(), silent = TRUE), add = TRUE)
        for (i in seq_along(plot_rows)) pop50_draw_gg_page(plot_rows[[i]]$plot, cfg)
        grDevices::dev.off()
      }, error = function(e) {
        ok <<- FALSE
        try(grDevices::dev.off(), silent = TRUE)
        pop50_log(log, "WARN", paste0("PDF save failed: group=", group_name, " type=", plot_type, " msg=", conditionMessage(e)))
      })
      if (ok) {
        pop50_apply_embed_fonts(pdf_path, fmt, cfg, log, paste(group_profile, group_name, plot_type, sep = "/"))
        for (i in seq_along(plot_rows)) {
          pop50_record_export(log, fmt, group_profile, group_name, plot_type, "", "", i, plot_rows[[i]]$area_name, pdf_path, w, h)
        }
      }
    } else {
      for (i in seq_along(plot_rows)) {
        stem <- pop50_test_flat_stem(group_profile, group_name, plot_type, area_name = plot_rows[[i]]$area_name, page_no = i - 1L, cfg = cfg)
        out_path <- pop50_test_flat_path(output_dir, stem, fmt)
        ok <- TRUE
        tryCatch({
          pop50_save_gg_one(plot_rows[[i]]$plot, out_path, fmt, w, h, cfg, log)
        }, error = function(e) {
          ok <<- FALSE
          pop50_log(log, "WARN", paste0("save gg failed: fmt=", fmt, " path=", out_path, " msg=", conditionMessage(e)))
        })
        if (ok) {
          pop50_record_export(log, fmt, group_profile, group_name, plot_type, "", "", i - 1L, plot_rows[[i]]$area_name, out_path, w, h)
        }
      }
    }
  }
  invisible(TRUE)
}


# =========================
# 実行
# =========================

formats <- pop50_test_normalize_formats(TEST_OUTPUT_FORMATS)
plot_types <- pop50_test_resolve_plot_types(TEST_PLOT_TYPES)
target_districts_input <- pop50_test_normalize_character(TEST_TARGET_DISTRICTS)

cfg <- POP50_CFG_V1
cfg$export$formats <- formats
cfg$export$png_dpi <- TEST_PNG_DPI
cfg <- pop50_ensure_cfg_defaults_v1(cfg)
pop50_validate_cfg_v1(cfg)

PROJECT_ROOT <- .population$workspace

if (is.null(TEST_OUTPUT_DIR)) TEST_OUTPUT_DIR <- .population$figure_path("50_selected_gg_test", RUN_ID)
base_output_dir <- as.character(TEST_OUTPUT_DIR %||% "")
if (!nzchar(base_output_dir)) stop("TEST_OUTPUT_DIR が空です。", call. = FALSE)
base_output_dir <- normalizePath(base_output_dir, winslash = "/", mustWork = FALSE)

RUN_ID <- .population$run_id(pop50_make_run_id("pop50_selected_gg_test"))
OUTPUT_ROOT <- base_output_dir
AUDIT_ROOT <- file.path(base_output_dir, "_pop50_selected_gg_test_audit")
OUTPUT_ROOT <- normalizePath(OUTPUT_ROOT, winslash = "/", mustWork = FALSE)
AUDIT_ROOT <- normalizePath(AUDIT_ROOT, winslash = "/", mustWork = FALSE)

if (isTRUE(TEST_RESET_AUDIT)) {
  unlink(file.path(AUDIT_ROOT, "audit"), recursive = TRUE, force = TRUE)
}
pop50_mkdir_p(OUTPUT_ROOT)
pop50_mkdir_p(file.path(AUDIT_ROOT, "audit"))
log <- pop50_init_logger(AUDIT_ROOT)

pop50_log(log, "INFO", paste0("script=05_指定地区で選んだ種類の人口グラフを試験出力.R"))
pop50_log(log, "INFO", paste0("CODE_ROOT=", CODE_ROOT))
pop50_log(log, "INFO", paste0("PROJECT_ROOT=", PROJECT_ROOT))
pop50_log(log, "INFO", paste0("OUTPUT_ROOT=", OUTPUT_ROOT))
pop50_log(log, "INFO", paste0("AUDIT_ROOT=", AUDIT_ROOT))

input41 <- pop50_read_41_manifest(PROJECT_ROOT, INPUT_41_RUN_DIR)
mf <- input41$manifest
pop50_log(log, "INFO", paste0("INPUT_41_RUN_DIR=", input41$run_dir))

available_districts <- pop50_test_available_districts(mf)
target_districts <- if (length(target_districts_input) == 0) available_districts else target_districts_input
if (length(target_districts) == 0) {
  stop("対象地区がありません。TEST_TARGET_DISTRICTS または41工程manifestを確認してください。", call. = FALSE)
}

pop50_log(log, "INFO", paste0("TEST_TARGET_DISTRICTS=", paste(target_districts, collapse = ",")))
pop50_log(log, "INFO", paste0("TEST_PLOT_TYPES=", paste(plot_types, collapse = ",")))
pop50_log(log, "INFO", paste0("TEST_AREA_MODE=", TEST_AREA_MODE))
pop50_log(log, "INFO", paste0("TEST_AREA_NAMES=", paste(TEST_AREA_NAMES, collapse = ",")))
pop50_log(log, "INFO", paste0("TEST_TREND_MONTHS=", paste(TEST_TREND_MONTHS, collapse = ",")))
pop50_log(log, "INFO", paste0("TEST_OUTPUT_FORMATS=", paste(formats, collapse = ",")))
pop50_log(log, "INFO", paste0("TEST_OUTPUT_DIR=", TEST_OUTPUT_DIR))
pop50_log(log, "INFO", paste0("TEST_OVERWRITE=", TEST_OVERWRITE))
pop50_log(log, "INFO", paste0("TEST_SVG_TYPES=", paste(TEST_SVG_TYPES, collapse = ",")))

summary_records <- list()

for (target_district in target_districts) {
  pop50_log(log, "INFO", paste0("target_district=", target_district))

  g <- pop50_build_group_district_with_member_areas(mf, target_district, log)
  if (is.null(g)) {
    pop50_record_skip(log, "district_with_member_areas", target_district, "all", "all", "41工程RDSが見つかりません")
    next
  }

  pop50_write_input_files(log, g$source_manifest)

  ts <- pop50_prepare_timeseries(g$indicators, g$age5)
  if (length(TEST_TREND_MONTHS) > 0) {
    ts <- ts[substr(ts$yyyy_mm, 6, 7) %in% TEST_TREND_MONTHS, , drop = FALSE]
  }
  if (nrow(ts) == 0) {
    pop50_record_skip(log, g$group_profile, g$group_name, "ggplot", "all", "推移図用データが空です")
    next
  }

  for (plot_type in plot_types) {
    handle_error <- function(e) {
      msg <- conditionMessage(e)
      pop50_log(log, "WARN", paste0("gg plot failed: district=", target_district, " plot_type=", plot_type, " msg=", msg))
      pop50_record_skip(log, g$group_profile, g$group_name, plot_type, "all", msg)
      if (isTRUE(TEST_STOP_ON_ERROR)) stop(e)
      invisible(FALSE)
    }

    tryCatch({
      cfg_plot <- pop50_cfg_for_plot_type(cfg, plot_type)

      if (plot_type %in% pop50_test_latest_gg_types) {
        area_count <- pop50_area_count_for_plot_type(ts, plot_type)
        cfg_plot <- pop50_cfg_apply_area_count(cfg_plot, plot_type, area_count)
        rows <- pop50_make_latest_plot_rows(ts, plot_type, cfg_plot)
      } else {
        rows_all <- pop50_make_plot_rows_for_type(ts, plot_type, cfg_plot)
        row_indices <- pop50_test_select_rows(rows_all, TEST_AREA_MODE, TEST_AREA_NAMES, target_district)
        rows <- rows_all[row_indices]
      }

      cfg_pt <- cfg_plot
      cfg_pt$export$formats <- pop50_test_formats_for_plot_type(plot_type, formats, TEST_SVG_TYPES)
      if (length(cfg_pt$export$formats) == 0) {
        pop50_record_skip(log, g$group_profile, g$group_name, plot_type, "all", "出力形式が空のためスキップしました")
      } else {
        pop50_test_export_gg_plotset_flat(rows, OUTPUT_ROOT, g$group_profile, g$group_name, plot_type, cfg_pt, log, overwrite = TEST_OVERWRITE)
        summary_records[[length(summary_records) + 1L]] <- list(
          district = target_district,
          plot_type = plot_type,
          plot_label = pop50_plot_type_label(plot_type),
          page_count = length(rows),
          formats = cfg_pt$export$formats
        )
      }
    }, error = handle_error)
  }
}

created_files <- pop50_test_read_exported_paths(log$export_csv)
export_record_count <- 0L
if (file.exists(log$export_csv)) {
  export_records <- tryCatch(
    read.csv(log$export_csv, stringsAsFactors = FALSE, fileEncoding = "UTF-8", check.names = FALSE),
    error = function(e) data.frame()
  )
  export_record_count <- nrow(export_records)
}

process_manifest <- list(
  process = list(
    step_no = "50-test",
    step_name = "export_selected_gg_from_41_rds",
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    project_root = pop50_norm_path(PROJECT_ROOT),
    code_root = pop50_norm_path(CODE_ROOT),
    input_41_run_dir = input41$run_dir,
    output_root = pop50_norm_path(OUTPUT_ROOT),
    audit_root = pop50_norm_path(AUDIT_ROOT),
    output_files = as.list(created_files),
    created_file_count = length(created_files),
    export_record_count = export_record_count,
    status = if (length(created_files) > 0) "selected_gg_created" else "no_files_created"
  ),
  settings = list(
    target_districts = target_districts,
    plot_types = plot_types,
    area_mode = TEST_AREA_MODE,
    area_names = TEST_AREA_NAMES,
    trend_months = TEST_TREND_MONTHS,
    output_formats = formats,
    output_dir = TEST_OUTPUT_DIR,
    overwrite = TEST_OVERWRITE,
    reset_audit = TEST_RESET_AUDIT,
    png_dpi = TEST_PNG_DPI,
    svg_types = TEST_SVG_TYPES,
    stop_on_error = TEST_STOP_ON_ERROR
  ),
  summary_records = summary_records
)

pop50_write_json_pretty(process_manifest, file.path(AUDIT_ROOT, "audit", "process_manifest.json"))

message("DONE:")
message("  created_files: ", length(created_files))
message("  export_records: ", export_record_count)
message("  output_root: ", normalizePath(OUTPUT_ROOT, winslash = "/", mustWork = FALSE))
message("  districts: ", paste(target_districts, collapse = ", "))
message("  plot_types: ", paste(plot_types, collapse = ", "))
message("  area_mode: ", TEST_AREA_MODE)
message("  formats: ", paste(formats, collapse = ", "))
message("  audit: ", file.path(AUDIT_ROOT, "audit"))
if (length(created_files) == 0) {
  message("  WARNING: 出力ファイルが0件です。plot_skipped.csv と warnings.txt を確認してください。")
}
