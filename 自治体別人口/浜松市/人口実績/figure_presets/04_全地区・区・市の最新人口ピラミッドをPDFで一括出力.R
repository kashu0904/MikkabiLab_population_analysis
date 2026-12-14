# -*- coding: UTF-8 -*-
# 04_run_export_all_pyramid_latest_pdf_only_all_levels_FORCE_v1.R
#   - 人口ピラミッドだけをPDFで出力する入口。
#   - 対象: 全地区、全区、浜松市。
#   - RStudioの残存変数に影響されないよう local() 内で強制設定してから50工程本体を source する。

local({
  # 41工程runを明示したい場合だけ指定。NULLなら最新runを自動採用。
  INPUT_41_RUN_DIR <- .population$input("41")

  # 出力対象グループ。
  # district_with_member_areas : 各地区の「地区全体 + 全町字」
  # ward_with_district_totals  : 各区に属する「地区全体」一覧
  # city_with_ward_totals      : 浜松市全体 + 中央区 + 浜名区 + 天竜区
  PLOT_GROUP_PROFILES <- c(
    "district_with_member_areas",
    "ward_with_district_totals",
    "city_with_ward_totals"
  )

  # 全地区。
  PLOT_TARGET_DISTRICTS <- character(0)

  # 現行3区。
  PLOT_TARGET_WARDS <- c("中央区", "浜名区", "天竜区")

  # PDFだけ出す。
  PLOT_OUTPUT_FORMATS <- c("pdf")

  # 4月系列だけを見る。
  PLOT_TREND_MONTHS <- c("04")

  # ggplot2系図表は出さない。
  PLOT_GG_TYPES <- character(0)
  PLOT_SVG_TYPES <- character(0)
  PLOT_SVG_PYRAMID_ENABLED <- FALSE

  # 人口ピラミッドだけ出す。
  PLOT_PYRAMID_ENABLED <- TRUE
  PYRAMID_VALUE_MODES <- c("percent")
  PYRAMID_YYYY_MM_MODE <- "latest"
  PYRAMID_MONTHS <- c("04")
  PYRAMID_EXPLICIT_YYYY_MM <- character(0)

  message("------------------------------------------------------------")
  message("50工程 人口ピラミッドPDF 一括出力")
  message("PLOT_GROUP_PROFILES: ", paste(PLOT_GROUP_PROFILES, collapse = ", "))
  message("PLOT_TARGET_DISTRICTS: 全地区")
  message("PLOT_TARGET_WARDS: ", paste(PLOT_TARGET_WARDS, collapse = ", "))
  message("PLOT_OUTPUT_FORMATS: ", paste(PLOT_OUTPUT_FORMATS, collapse = ", "))
  message("PYRAMID_VALUE_MODES: ", paste(PYRAMID_VALUE_MODES, collapse = ", "))
  message("------------------------------------------------------------")

  pop50_get_script_path2 <- function() {
    cmd <- commandArgs(trailingOnly = FALSE)
    file_arg <- grep("^--file=", cmd, value = TRUE)
    if (length(file_arg) > 0) return(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/", mustWork = FALSE))
    frames <- sys.frames()
    for (i in rev(seq_along(frames))) {
      if (!is.null(frames[[i]]$ofile)) return(normalizePath(frames[[i]]$ofile, winslash = "/", mustWork = FALSE))
    }
    NA_character_
  }

  pop50_code_root_required_libs <- c(
    "50_人口図表の保存形式・出力パス・実行ログ処理.R",
    "50_人口図表の配色・文字・レイアウト設定.R",
    "50_人口図表用に観測RDSと人口・指標の系列を読み込む.R",
    "50_人口推移・年齢構成・人口指標のグラフ作成.R",
    "50_男女別・年齢別の人数と割合の人口ピラミッド作成.R"
  )

  pop50_norm_candidates <- function(x) {
    x <- x[!is.na(x) & nzchar(x)]
    unique(normalizePath(x, winslash = "/", mustWork = FALSE))
  }

  pop50_is_code_root <- function(root) {
    if (length(root) != 1 || is.na(root) || !nzchar(root)) return(FALSE)
    file.exists(file.path(root, "50_観測人口の推移・年齢構成・人口ピラミッドを出力.R")) &&
      dir.exists(file.path(root, "lib")) &&
      all(file.exists(file.path(root, "lib", pop50_code_root_required_libs)))
  }

  pop50_find_code_root_for_launcher <- function(script_dir) {
    direct_candidates <- pop50_norm_candidates(c(
      script_dir,
      dirname(script_dir),
      getwd(),
      dirname(getwd()),
      file.path(script_dir, "50_population_plot_system"),
      file.path(dirname(script_dir), "50_population_plot_system"),
      file.path(getwd(), "50_population_plot_system"),
      file.path(dirname(getwd()), "50_population_plot_system")
    ))
    ok <- vapply(direct_candidates, pop50_is_code_root, logical(1))
    if (any(ok)) return(direct_candidates[which(ok)[1]])

    search_roots <- pop50_norm_candidates(c(script_dir, dirname(script_dir), getwd()))
    found_main <- character(0)
    for (sr in search_roots) {
      if (!dir.exists(sr)) next
      found_main <- c(found_main, tryCatch(
        list.files(sr, pattern = "^50_export_population_plots_from_41_rds\\.R$", recursive = TRUE, full.names = TRUE),
        error = function(e) character(0)
      ))
    }
    recursive_candidates <- pop50_norm_candidates(dirname(found_main))
    ok <- vapply(recursive_candidates, pop50_is_code_root, logical(1))
    if (any(ok)) return(recursive_candidates[which(ok)[1]])

    stop(paste0(
      "50工程コードルートを特定できません。\n",
      "50_観測人口の推移・年齢構成・人口ピラミッドを出力.R と lib/ を同じフォルダに置いてください。\n",
      "ファイル名に (1) や (2) が付いている場合は正式名に戻してください。\n",
      "SCRIPT_PATH=", SCRIPT_PATH, "\n",
      "SCRIPT_DIR=", script_dir, "\n",
      "getwd()=", getwd()
    ), call. = FALSE)
  }

  SCRIPT_PATH <- .population$script
  SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()
  CODE_ROOT <- .population$figure_code

  source(file.path(CODE_ROOT, "50_観測人口の推移・年齢構成・人口ピラミッドを出力.R"), encoding = "UTF-8", local = environment())
})
