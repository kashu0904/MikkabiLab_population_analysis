# -*- coding: UTF-8 -*-
# 50_男女別・年齢別の人数と割合の人口ピラミッド作成.R
# 50代工程: 人口ピラミッド
#
# v1.7.3-pyramid-font-only
# 重要:
#   - 人口ピラミッドは ggplot2 で再実装しない。
#   - 既存Rmdと同じく pyramid::pyramids() を使う。
#   - PDFは cairo_pdf + 日本語フォントを優先し、タイトル文字情報をPDF内に残す。
#   - 割合版の横軸は仕様として 0〜5% 固定。超過警告は出さない。

pop50_pyramid_age_order <- c(0, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85, 90, 95)


pop50_pyramid_pdf_family <- function(cfg) {
  fam <- cfg$pyramid$font_family %||% cfg$export$pyramid_pdf_family %||% cfg$export$pdf_family %||% "sans"
  if (length(fam) == 0 || is.na(fam) || !nzchar(fam)) "sans" else fam
}

pop50_open_pyramid_pdf_device <- function(pdf_path, width, height, cfg, log = NULL, context = "") {
  family <- pop50_pyramid_pdf_family(cfg)
  device <- cfg$export$pyramid_pdf_device %||% "cairo_pdf"
  opened <- FALSE

  if (identical(device, "cairo_pdf") && isTRUE(capabilities("cairo"))) {
    opened <- tryCatch({
      grDevices::cairo_pdf(
        filename = pdf_path,
        width = width,
        height = height,
        family = family,
        onefile = TRUE
      )
      TRUE
    }, error = function(e) {
      if (!is.null(log) && exists("pop50_log", mode = "function")) {
        pop50_log(log, "WARN", paste0("cairo_pdf failed; fallback to pdf(): ", context, " / ", conditionMessage(e)))
      }
      FALSE
    })
  }

  if (!isTRUE(opened)) {
    grDevices::pdf(
      file = pdf_path,
      width = width,
      height = height,
      family = cfg$export$pdf_family %||% "Japan1GothicBBB",
      onefile = TRUE,
      paper = "special"
    )
  }
  invisible(TRUE)
}


pop50_prepare_pyramid_rows <- function(age5_df, yyyy_mm, value_mode = "percent", cfg) {
  if (nrow(age5_df) == 0) return(list())
  d <- age5_df[age5_df$yyyy_mm == yyyy_mm, , drop = FALSE]
  if (nrow(d) == 0) return(list())
  if (!all(c("male", "female") %in% unique(d$sex))) {
    stop("人口ピラミッドには sex=male/female の population_age5 RDS が必要です。41工程を EXPORT_INCLUDE_SEXES <- c('total','male','female') で再実行してください。", call. = FALSE)
  }
  d$.__area_key <- pop50_make_area_key(d)
  d$age5_min <- suppressWarnings(as.integer(d$age5_min))
  d$population <- suppressWarnings(as.numeric(d$population))

  order <- pop50_area_order(d)
  out <- vector("list", nrow(order))
  for (i in seq_len(nrow(order))) {
    key <- order$.__area_key[i]
    one <- d[d$.__area_key == key, , drop = FALSE]
    male <- one[one$sex == "male", , drop = FALSE]
    female <- one[one$sex == "female", , drop = FALSE]
    total <- one[one$sex == "total", , drop = FALSE]

    male_vec <- setNames(male$population, male$age5_min)
    female_vec <- setNames(female$population, female$age5_min)
    total_vec <- setNames(total$population, total$age5_min)

    m <- as.numeric(male_vec[as.character(pop50_pyramid_age_order)])
    f <- as.numeric(female_vec[as.character(pop50_pyramid_age_order)])
    t <- as.numeric(total_vec[as.character(pop50_pyramid_age_order)])
    total_population <- sum(t, na.rm = TRUE)
    if (!is.finite(total_population) || total_population <= 0) {
      # total 行が無い場合は男女合計で分母を補完する。
      total_population <- sum(m, na.rm = TRUE) + sum(f, na.rm = TRUE)
    }

    if (identical(value_mode, "percent")) {
      left <- m / total_population * 100
      right <- f / total_population * 100
    } else if (identical(value_mode, "count")) {
      left <- m
      right <- f
    } else {
      stop("未知のpyramid value_mode: ", value_mode, call. = FALSE)
    }

    title <- order$area_display_name[i]
    out[[i]] <- list(
      title = title,
      yyyy_mm = yyyy_mm,
      value_mode = value_mode,
      left = left,
      right = right
    )
  }
  out
}

pop50_pyramid_layout_for_n <- function(n, cfg, single = FALSE) {
  par_cfg <- cfg$pyramid$par %||% list()
  mf <- par_cfg$single_mfrow %||% c(1, 1)
  mar_default <- c(5, 4, 4, 2) + 0.1
  list(
    mfrow = as.integer(mf),
    mar = par_cfg$mar %||% mar_default,
    oma = par_cfg$oma %||% c(0, 0, 0, 0),
    xpd = par_cfg$xpd %||% NA
  )
}

pop50_setup_pyramid_page <- function(draw_rows, cfg, single = TRUE) {
  layout <- pop50_pyramid_layout_for_n(length(draw_rows), cfg, single = TRUE)
  draw_cfg <- cfg$pyramid$draw %||% list()
  fam <- pop50_pyramid_pdf_family(cfg)
  graphics::par(
    mfrow = layout$mfrow,
    mar = layout$mar,
    oma = layout$oma,
    xpd = layout$xpd,
    family = fam,
    cex.main = draw_cfg$cex_main %||% 1.5,
    cex.lab = draw_cfg$cex_lab %||% 0.5,
    cex.axis = draw_cfg$cex_axis %||% 0.5,
    cex = draw_cfg$cex %||% 0.5
  )
  invisible(layout)
}

pop50_normalize_pyramid_title_key <- function(x) {
  x <- as.character(x %||% "")
  x <- gsub("^[0-9]+_", "", x)
  x <- gsub("\\s+", "", x)
  x <- gsub("（全体）", "全体", x, fixed = TRUE)
  x <- gsub("\\(全体\\)", "全体", x)
  x
}

pop50_pyramid_roman_title <- function(title, cfg) {
  draw_cfg <- cfg$pyramid$draw %||% list()
  if (!isTRUE(draw_cfg$use_roman_titles %||% FALSE)) return(as.character(title))

  mp <- cfg$pyramid$title_roman_map %||% NULL
  if (is.null(mp) || length(mp) == 0) return(as.character(title))

  candidates <- unique(c(
    as.character(title),
    pop50_normalize_pyramid_title_key(title),
    gsub("町", "", pop50_normalize_pyramid_title_key(title), fixed = TRUE)
  ))

  for (key in candidates) {
    hit <- unname(mp[key])
    if (length(hit) == 1 && !is.na(hit) && nzchar(hit)) return(hit)
  }

  # 「三ヶ日町宇志」等の冠名を削った後でも照合する。
  stripped <- pop50_normalize_pyramid_title_key(title)
  stripped <- gsub("^三ヶ日町", "", stripped)
  stripped <- gsub("^細江町", "", stripped)
  stripped <- gsub("^引佐町", "", stripped)
  hit <- unname(mp[stripped])
  if (length(hit) == 1 && !is.na(hit) && nzchar(hit)) return(hit)

  as.character(title)
}

pop50_pyramid_main_title <- function(row, cfg) {
  # タイトル文字列は原則として50工程側の既存 row$title をそのまま使う。
  # Rmd寄せはPDFサイズ・余白・文字倍率・lwdに限定し、タイトル表記は変更しない。
  title <- as.character(row$title %||% "")
  draw_cfg <- cfg$pyramid$draw %||% list()

  # 明示的に TRUE にした場合だけ、旧互換用にローマ字化・年月付与を許可する。
  if (isTRUE(draw_cfg$use_roman_titles %||% FALSE)) {
    title <- pop50_pyramid_roman_title(title, cfg)
  }
  if (isTRUE(draw_cfg$add_yyyy_mm_to_title %||% FALSE)) {
    ym <- as.character(row$yyyy_mm %||% "")
    if (nzchar(ym)) title <- paste0(title, "（", ym, "）")
  }
  title
}

pop50_draw_pyramid_one <- function(row, cfg) {
  pop50_ensure_package("pyramid")

  if (identical(row$value_mode, "percent")) {
    axis <- cfg$pyramid$percent_axis
  } else {
    mx <- max(c(row$left, row$right), na.rm = TRUE)
    if (!is.finite(mx) || mx <= 0) mx <- 1
    axis <- pretty(c(0, mx), n = 5)
  }

  draw_cfg <- cfg$pyramid$draw %||% list()
  pyramid::pyramids(
    Left = row$left,
    Right = row$right,
    Lcol = cfg$pyramid$male_colors,
    Rcol = cfg$pyramid$female_colors,
    Center = cfg$pyramid$age_groups,
    Laxis = axis,
    Clab = cfg$pyramid$clab,
    Llab = cfg$pyramid$llab,
    Rlab = cfg$pyramid$rlab,
    Cstep = cfg$pyramid$cstep,
    main = pop50_pyramid_main_title(row, cfg),
    lwd = draw_cfg$lwd %||% 10
  )
}
