# =============================================================================
# 三ヶ日六区 区別世帯数
# - 縦棒グラフ（指定順固定）
# - 円グラフ（指定順固定・全区ラベル表示）
# - 棒と円の配色は COMMON_COLORS で共通管理
# - 円グラフは元テンプレと逆方向
# - 棒グラフは0の下に少し余白を設ける
# - PDF / PNG / SVG / EPS を4形式で書き出し
# =============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tibble)
  library(scales)
})


# =============================================================================
# 補助関数
# =============================================================================

`%||%` <- function(a, b) {
  if (!is.null(a)) a else b
}

pick_size <- function(x, fallback) {
  if (is.null(x)) return(fallback)
  if (length(x) == 1 && isTRUE(is.na(x))) return(fallback)
  x
}


# =============================================================================
# テンプレ設定ファイル読み込み
# =============================================================================

source(
  file.path(file.path(.population$code, "jichikai", "lib"), "自治会の棒・円グラフの色・文字・寸法設定.R"),
  encoding = "UTF-8", local = environment()
)

cfg <- JICHAIKAI_PLOT_CFG_V1


# =============================================================================
# データ
# =============================================================================

DISTRICT_NAME <- "三ヶ日六区"

# 並び順を固定
AREA_ORDER <- c(
  "上神",
  "下神",
  "西町",
  "東町",
  "西天",
  "東天"
)

HOUSEHOLDS <- c(
  "上神" = 126,
  "下神" = 92,
  "西町" = 157,
  "東町" = 86,
  "西天" = 200,
  "東天" = 142
)


# =============================================================================
# 共通配色
#
# ここだけ変更すれば、
# 棒グラフ・円グラフの両方に同じ配色が反映されます。
# HEXカラーコード（#......）で指定できます。
# =============================================================================

COMMON_COLORS <- c(
  "上神" = "#005686",
  "下神" = "#0072B2",
  "西町" = "#009E73",
  "東町" = "#E69F00",
  "西天" = "#D55E00",
  "東天" = "#CC79A7"
)


# =============================================================================
# 出典
# =============================================================================

CAPTION_TEXT <- "出典:浜松市自治連合会「北地域の地区別単位自治会」(令和8年4月1日現在)を基に作成"


# =============================================================================
# データフレーム整形
# =============================================================================

df <- tibble(
  jichikai = AREA_ORDER,
  households = as.numeric(HOUSEHOLDS[AREA_ORDER])
) |>
  mutate(
    
    # 指定順を固定
    jichikai = factor(
      jichikai,
      levels = AREA_ORDER
    ),
    
    # 構成比
    prop = households / sum(households),
    
    # 棒グラフ上の表示
    value_label = paste0(
      comma(households),
      "世帯",
      "\n（",
      percent(prop, accuracy = 0.01),
      "）"
    )
  )


# =============================================================================
# グラフサイズ
# =============================================================================

n_items <- nrow(df)

if (n_items >= 6 && n_items <= 10) {
  
  bar_w <- cfg$bar_profiles$n06_10$w %||% 7.5
  bar_h <- cfg$bar_profiles$n06_10$h %||% 6.0
  
} else if (n_items >= 1 && n_items <= 5) {
  
  bar_w <- cfg$bar_profiles$n01_05$w %||% 7.5
  bar_h <- cfg$bar_profiles$n01_05$h %||% 6.0
  
} else if (n_items >= 11 && n_items <= 15) {
  
  bar_w <- cfg$bar_profiles$n11_15$w %||% 7.5
  bar_h <- cfg$bar_profiles$n11_15$h %||% 5.0
  
} else {
  
  bar_w <- cfg$export$bar_w_default %||% 7
  bar_h <- cfg$export$bar_h_default %||% 6
}

pie_w <- cfg$export$pie_w %||% 7
pie_h <- cfg$export$pie_h %||% 7


# =============================================================================
# テンプレからデザイン値取得
# =============================================================================

font_family <- cfg$font$family %||% "Noto Sans JP"
base_size   <- cfg$font$base_size %||% 11
title_add   <- cfg$font$title_add %||% 4
bold_face   <- cfg$font$bold_face %||% "bold"

panel_bg   <- cfg$bar$panel_bg %||% "#E6E6E6"
grid_major <- cfg$bar$grid_x_color %||% "white"
grid_minor <- cfg$bar$grid_x_minor_color %||% "white"

bar_border_color <- cfg$bar$bar_border_color %||% "black"
bar_border_size  <- cfg$bar$bar_border_size %||% 0.1
bar_alpha        <- cfg$bar$bar_alpha %||% 1.0
bar_width        <- cfg$bar$bar_width %||% 0.55

plot_margin_bar <- cfg$layout$plot_margin %||% c(
  15, 25, 10, 55
)

caption_margin <- cfg$layout$caption_margin %||% c(
  20, -17, 0, 0
)


# =============================================================================
# 統計値
# =============================================================================

mean_hh   <- mean(df$households)
median_hh <- median(df$households)


# =============================================================================
# 棒グラフ表示範囲
#
# ★0の下に少し空白を設ける
#
# 最大値200の場合、
# -5% → -10まで表示領域を確保
#
# 棒そのものは0から始まる。
# マイナス値の目盛りは表示しない。
# =============================================================================

BAR_BOTTOM_SPACE_RATIO <- 0.05

y_min_bar <- -max(df$households) * BAR_BOTTOM_SPACE_RATIO
y_max_bar <-  max(df$households) * 1.20


# =============================================================================
# 縦棒グラフ
# =============================================================================

p_bar <- ggplot(
  df,
  aes(
    x = jichikai,
    y = households,
    fill = jichikai
  )
) +
  
  # ---------------------------------------------------------------------------
# 平均値
# ---------------------------------------------------------------------------

geom_hline(
  yintercept = mean_hh,
  color = cfg$bar$mean_line_color %||% "#F0C566",
  linewidth = cfg$bar$mean_line_size %||% 0.3,
  linetype = cfg$bar$mean_line_linetype %||% "solid"
) +
  
  # ---------------------------------------------------------------------------
# 中央値
# ---------------------------------------------------------------------------

geom_hline(
  yintercept = median_hh,
  color = cfg$bar$median_line_color %||% "#87A0C8",
  linewidth = cfg$bar$median_line_size %||% 0.3,
  linetype = cfg$bar$median_line_linetype %||% "solid"
) +
  
  # ---------------------------------------------------------------------------
# 棒
# ---------------------------------------------------------------------------

geom_col(
  width = bar_width,
  alpha = bar_alpha,
  color = bar_border_color,
  linewidth = bar_border_size
) +
  
  # ---------------------------------------------------------------------------
# 世帯数・構成比
# ---------------------------------------------------------------------------

geom_text(
  aes(label = value_label),
  vjust = -0.35,
  size = pick_size(
    cfg$bar$value_size,
    3.0
  ),
  family = font_family,
  fontface = bold_face,
  lineheight = 0.95
) +
  
  # ---------------------------------------------------------------------------
# 平均値ラベル
# ---------------------------------------------------------------------------

annotate(
  "text",
  x = length(AREA_ORDER) + 0.35,
  y = mean_hh,
  label = paste0(
    "平均値 ",
    formatC(
      mean_hh,
      format = "f",
      digits = 2
    )
  ),
  hjust = 0,
  vjust = -0.2,
  color = cfg$bar$mean_label_color %||% "#D89000",
  size = pick_size(
    cfg$bar$mean_label_size,
    2.8
  ),
  family = font_family,
  fontface = bold_face
) +
  
  # ---------------------------------------------------------------------------
# 中央値ラベル
# ---------------------------------------------------------------------------

annotate(
  "text",
  x = length(AREA_ORDER) + 0.35,
  y = median_hh,
  label = paste0(
    "中央値 ",
    formatC(
      median_hh,
      format = "f",
      digits = 2
    )
  ),
  hjust = 0,
  vjust = 1.3,
  color = cfg$bar$median_label_color %||% "#0072B2",
  size = pick_size(
    cfg$bar$median_label_size,
    2.8
  ),
  family = font_family,
  fontface = bold_face
) +
  
  # ---------------------------------------------------------------------------
# 共通配色
# ---------------------------------------------------------------------------

scale_fill_manual(
  values = COMMON_COLORS,
  breaks = AREA_ORDER
) +
  
  # ---------------------------------------------------------------------------
# Y軸
#
# マイナス側の表示領域は確保するが、
# マイナス目盛り・マイナス数値は表示しない
# ---------------------------------------------------------------------------

scale_y_continuous(
  
  breaks = function(x) {
    b <- scales::breaks_pretty()(x)
    b[b >= 0]
  },
  
  labels = label_comma(),
  
  expand = expansion(
    mult = c(0, 0)
  ),
  
  minor_breaks = NULL
) +
  
  # ---------------------------------------------------------------------------
# 0より少し下まで表示
# ---------------------------------------------------------------------------

coord_cartesian(
  ylim = c(
    y_min_bar,
    y_max_bar
  ),
  clip = "off"
) +
  
  # ---------------------------------------------------------------------------
# タイトル
# ---------------------------------------------------------------------------

labs(
  title = paste0(
    DISTRICT_NAME,
    " 区別世帯数 ― 計",
    comma(sum(df$households)),
    "世帯 ―"
  ),
  x = NULL,
  y = "世帯数",
  caption = CAPTION_TEXT
) +
  
  # ---------------------------------------------------------------------------
# テーマ
# ---------------------------------------------------------------------------

theme_bw(
  base_size = base_size,
  base_family = font_family
) +
  
  theme(
    
    text = element_text(
      family = font_family
    ),
    
    plot.title = element_text(
      size = base_size + title_add,
      face = bold_face,
      hjust = 0
    ),
    
    legend.position = "none",
    
    plot.margin = do.call(
      margin,
      as.list(plot_margin_bar)
    ),
    
    plot.caption = element_text(
      hjust = cfg$layout$caption_hjust %||% 1,
      vjust = cfg$layout$caption_vjust %||% 0,
      size = base_size *
        (cfg$layout$caption_size_ratio %||% 0.65),
      color = cfg$layout$caption_color %||% "grey30",
      margin = do.call(
        margin,
        as.list(caption_margin)
      )
    ),
    
    plot.caption.position =
      cfg$layout$caption_position %||% "plot",
    
    panel.background = element_rect(
      fill = panel_bg,
      color = NA
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.border = element_rect(
      fill = NA,
      color = cfg$bar$panel_frame_color %||% "grey50",
      linewidth = cfg$bar$panel_frame_size %||% 0.2
    ),
    
    panel.grid.major.y = element_line(
      color = grid_major,
      linewidth = cfg$bar$grid_x_lwd %||% 0.25
    ),
    
    panel.grid.minor.y = element_line(
      color = grid_minor,
      linewidth = cfg$bar$grid_x_minor_lwd %||% 0.20
    ),
    
    panel.grid.major.x = element_line(
      color = cfg$bar$grid_y_color %||% "white",
      linewidth = cfg$bar$grid_y_lwd %||% 0.30
    ),
    
    panel.grid.minor.x = element_blank(),
    
    axis.text.x = element_text(
      size = pick_size(
        cfg$bar$name_size,
        3.0
      ) * 3,
      face = cfg$bar$y_axis_label_face %||% "bold",
      color = cfg$bar$name_color %||% "#000000"
    ),
    
    axis.text.y = element_text(
      color = cfg$bar$x_axis_text_color %||% "grey40",
      size = pick_size(
        cfg$bar$x_axis_text_size,
        base_size
      )
    ),
    
    axis.title.y = element_text(
      color = cfg$bar$x_axis_title_color %||% "grey40",
      size = pick_size(
        cfg$bar$x_axis_title_size,
        base_size
      )
    ),
    
    axis.ticks.x = element_line(
      color = cfg$bar$y_axis_tick_color %||% "grey20",
      linewidth = cfg$bar$y_axis_tick_size %||% 0.30
    ),
    
    axis.ticks.y = element_line(
      color = cfg$bar$x_axis_tick_color %||% "grey60",
      linewidth = cfg$bar$x_axis_tick_size %||% 0.30
    ),
    
    axis.ticks.length = grid::unit(
      cfg$bar$axis_tick_length_pt %||% 3.0,
      "pt"
    )
  )


# =============================================================================
# 円グラフ用データ
#
# ・6区すべて表示
# ・指定順固定
# ・棒グラフと同じ配色
# =============================================================================

df_pie <- df |>
  mutate(
    
    jichikai = factor(
      as.character(jichikai),
      levels = AREA_ORDER
    ),
    
    ymax = cumsum(prop),
    
    ymin = lag(
      ymax,
      default = 0
    ),
    
    mid = (
      ymax + ymin
    ) / 2,
    
    # 全地区に名称＋構成比を表示
    label = paste0(
      as.character(jichikai),
      "\n",
      percent(
        prop,
        accuracy = 0.01
      )
    )
  )


# =============================================================================
# 円グラフ内ラベル位置
# =============================================================================

label_x_used <- if (n_items <= 5) {
  
  cfg$pie$label_x_01_05 %||% 0.60
  
} else if (n_items <= 10) {
  
  cfg$pie$label_x_06_10 %||% 0.65
  
} else {
  
  cfg$pie$label_x %||% 0.77
}


# =============================================================================
# 円グラフ
# =============================================================================

p_pie <- ggplot(df_pie) +
  
  # ---------------------------------------------------------------------------
# 円グラフ本体
# ---------------------------------------------------------------------------

geom_rect(
  aes(
    ymax = ymax,
    ymin = ymin,
    xmax = 1,
    xmin = 0,
    fill = jichikai
  ),
  color = cfg$pie$slice_border_color %||% "white",
  linewidth = cfg$pie$slice_border_lwd %||% 0.4
) +
  
  # ---------------------------------------------------------------------------
# 全6区のラベル
# ---------------------------------------------------------------------------

geom_text(
  aes(
    x = label_x_used,
    y = mid,
    label = label
  ),
  size = cfg$pie$label_size %||% 4.85,
  lineheight = cfg$pie$label_lineheight %||% 0.98,
  fontface = bold_face,
  family = font_family
) +
  
  # ---------------------------------------------------------------------------
# 円周方向
#
# 元テンプレ direction = -1
# 今回は反転して direction = 1
# ---------------------------------------------------------------------------

coord_polar(
  theta = "y",
  direction = 1
) +
  
  # ---------------------------------------------------------------------------
# 共通配色
# ---------------------------------------------------------------------------

scale_fill_manual(
  values = COMMON_COLORS,
  breaks = AREA_ORDER
) +
  
  xlim(
    0,
    1.15
  ) +
  
  labs(
    title = paste0(
      DISTRICT_NAME,
      "：区別世帯数構成比"
    ),
    caption = CAPTION_TEXT
  ) +
  
  theme_void(
    base_size = base_size,
    base_family = font_family
  ) +
  
  theme(
    
    text = element_text(
      family = font_family
    ),
    
    plot.title = element_text(
      size = base_size + title_add,
      face = bold_face,
      hjust = 0
    ),
    
    plot.margin = do.call(
      margin,
      as.list(
        cfg$pie$margin %||%
          c(15, 30, 15, 25)
      )
    ),
    
    plot.caption = element_text(
      hjust = 1,
      vjust = 0,
      size = base_size * 0.65,
      color = "grey30",
      margin = margin(
        20,
        -17,
        0,
        0
      )
    ),
    
    plot.caption.position = "plot",
    
    legend.position = "none"
  )


# =============================================================================
# RStudio上で表示
# =============================================================================

if (interactive() || !.population$managed_run) {
  print(p_bar)
  print(p_pie)
}


# =============================================================================
# 4形式書き出し関数
# =============================================================================

save_plot_4formats <- function(
    plot,
    file_base,
    width,
    height,
    dpi = 300,
    bg = "white"
) {
  
  dir.create(
    dirname(file_base),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  
  # ---------------------------------------------------------------------------
  # PDF
  # ---------------------------------------------------------------------------
  
  ggsave(
    filename = paste0(
      file_base,
      ".pdf"
    ),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    device = cairo_pdf,
    bg = bg,
    limitsize = FALSE
  )
  
  
  # ---------------------------------------------------------------------------
  # PNG
  # ---------------------------------------------------------------------------
  
  if (
    requireNamespace(
      "ragg",
      quietly = TRUE
    )
  ) {
    
    ggsave(
      filename = paste0(
        file_base,
        ".png"
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      device = ragg::agg_png,
      res = dpi,
      bg = bg,
      limitsize = FALSE
    )
    
  } else {
    
    ggsave(
      filename = paste0(
        file_base,
        ".png"
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      device = png,
      dpi = dpi,
      bg = bg,
      limitsize = FALSE
    )
  }
  
  
  # ---------------------------------------------------------------------------
  # SVG
  # ---------------------------------------------------------------------------
  
  if (
    requireNamespace(
      "svglite",
      quietly = TRUE
    )
  ) {
    
    ggsave(
      filename = paste0(
        file_base,
        ".svg"
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      device = svglite::svglite,
      bg = bg,
      limitsize = FALSE
    )
    
  } else {
    
    ggsave(
      filename = paste0(
        file_base,
        ".svg"
      ),
      plot = plot,
      width = width,
      height = height,
      units = "in",
      device = svg,
      bg = bg,
      limitsize = FALSE
    )
  }
  
  
  # ---------------------------------------------------------------------------
  # EPS
  # ---------------------------------------------------------------------------
  
  ggsave(
    filename = paste0(
      file_base,
      ".eps"
    ),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    device = cairo_ps,
    fallback_resolution = dpi,
    bg = bg,
    limitsize = FALSE
  )
}


# =============================================================================
# 出力先
# =============================================================================

OUT_DIR <- if (.population$managed_run) {
  .population$figure_path("三ヶ日六区", .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S")))
} else {
  "C:/Users/pirat/Documents/新三ヶ日ラボ/自治会"
}

dir.create(
  OUT_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)


# =============================================================================
# 棒グラフ出力
# =============================================================================

save_plot_4formats(
  plot = p_bar,
  file_base = file.path(
    OUT_DIR,
    "三ヶ日六区_区別世帯数_棒グラフ"
  ),
  width = bar_w,
  height = bar_h,
  dpi = cfg$export$png_dpi %||% 300,
  bg = "white"
)


# =============================================================================
# 円グラフ出力
# =============================================================================

save_plot_4formats(
  plot = p_pie,
  file_base = file.path(
    OUT_DIR,
    "三ヶ日六区_区別世帯数_円グラフ"
  ),
  width = pie_w,
  height = pie_h,
  dpi = cfg$export$png_dpi %||% 300,
  bg = "white"
)


# =============================================================================
# 出力先をコンソールに表示
# =============================================================================

cat(
  "\n書き出し完了\n",
  "出力先：",
  normalizePath(
    OUT_DIR,
    winslash = "/",
    mustWork = FALSE
  ),
  "\n"
)