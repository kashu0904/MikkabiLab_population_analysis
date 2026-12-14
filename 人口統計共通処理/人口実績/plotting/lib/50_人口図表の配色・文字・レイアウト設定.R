# -*- coding: UTF-8 -*-
# 50_人口図表の配色・文字・レイアウト設定.R
# 50代工程: 人口図表デザイン設定
#
# 重要:
#   - 人口ピラミッドは既存の Population Pyramid of Mikkabi Town.R の完成形を踏襲する。
#   - 人口ピラミッドは ggplot2 で再実装しない。pyramid::pyramids() を使う。
#   - 割合版ピラミッドの横軸は仕様として 0〜5% 固定。超過警告は出さない。
#
# v1.7.3-pyramid-font-only-separated-order-audit
#   - 最新年人口比較: 縦棒・自治会シリーズ式の多色・人口/構成比/順位の固定外出し表示。
#   - 最新年高齢化率比較: 高齢化率/順位の固定外出し表示。ただし地区全体は順位なし。
#   - 年齢3区分総人口推移: 各年の総人口のみ固定外出し表示。
#   - 比率系: 最新年特別表示を廃止し、全時点の値ラベル表示へ変更。ON/OFF可能。
#   - ratio_all: 全系列・全年の値ラベル表示。ON/OFF可能。
#   - 比率系の点形状を指標別にカスタム可能。
#   - 町字数に応じた出力サイズ・panelサイズ・x軸文字サイズ制御を追加。
#   - タイトル末尾の基準地区名から「全体」を表示上除去する。

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x))) y else x

pop50_deep_merge <- function(x, y) {
  if (is.null(y)) return(x)
  if (!is.list(x) || !is.list(y)) return(y)
  for (nm in names(y)) {
    if (!is.null(x[[nm]]) && is.list(x[[nm]]) && is.list(y[[nm]])) {
      x[[nm]] <- pop50_deep_merge(x[[nm]], y[[nm]])
    } else {
      x[[nm]] <- y[[nm]]
    }
  }
  x
}


# ------------------------------------------------------------
# 推移図グループ専用の共通上書き
# ------------------------------------------------------------
# theme_std 本体を汚さず、総人口・各年齢層人口・比率系など
# 年ごとの推移図だけに現在の余白/タイトル調整を一括適用する。
# plot_margin_pt は c(top, right, bottom, left) の pt 指定。
# 現在の theme_std margin(t=2, r=0, b=-3, l=-1, cm) 相当を隔離。
POP50_TREND_CONTROL <- list(
  export = list(
    gg_width_in = 6.50,
    gg_height_in = 4.50
  ),
  gg = list(
    fixed_panel = list(
      panel_width_in = 4.90,
      panel_height_in = 2.65,
      axis_b_height_in = 1.00
    ),
    theme_control = list(
      # 図全体の移動
      # c(top, right, bottom, left)
      plot_margin_pt = c(0, 0, -90, -40),
      
      # タイトル位置
      title_size = 11,
      title_hjust = 0.5,
      title_vjust = 20,
      
      # x軸文字
      axis_text_x_size = 8,
      
      # y軸目盛り数値
      axis_text_y_size = 7,
      axis_text_y_hjust = 1,
      axis_text_y_margin_r_pt = 0.8
    )
  )
)

# ------------------------------------------------------------
# 比率単独推移図専用の共通上書き
# ------------------------------------------------------------
# ratio_ageing / ratio_late / ratio_dep / ratio_dep_youth / ratio_dep_old だけに適用する。
# 比率まとめ（ratio_all）や年齢構成比（pop_age3_share / pop_age20_share）には適用しない。
# y軸を右側に出すため、右側の軸領域を確保し、左側の軸領域を最小化する。
POP50_RATIO_SINGLE_TREND_CONTROL <- pop50_deep_merge(
  POP50_TREND_CONTROL,
  list(
    gg = list(
      fixed_panel = list(
        axis_l_width_in = 0.20,
        axis_r_width_in = 0.75
      ),
      theme_control = list(
        axis_text_y_hjust = 0,
        axis_text_y_margin_l_pt = 1.50,
        axis_text_y_margin_r_pt = 0
      )
    )
  )
)



POP50_CFG_V1 <- list(
  export = list(
    formats = c("pdf", "svg", "png"),
    gg_width_in = 10,   # A4横相当。plot_type_controls / area_count_controls で図種別に上書き可能。
    gg_height_in = 8,
    # 人口ピラミッドは添付Rmdの grDevices::pdf(width = 5, height = 5.2) に合わせる。
    pyramid_width_in = 5,
    pyramid_height_in = 5.2,
    png_dpi = 300,
    pdf_family = "Japan1GothicBBB",
    # 人口ピラミッドPDFだけのフォント対策。
    # cairo_pdf + Meiryo を優先し、日本語タイトルを「・・・・」にせず、PDF内の文字情報を残す。
    pyramid_pdf_device = "cairo_pdf",
    pyramid_pdf_family = "Meiryo",
    try_embed_fonts = TRUE,
    bg = "white",
    # target_file_naming:
    #   50工程の出力対象名を「01_三ヶ日地区」「02_浜名区」のように番号付きにする。
    #   フォルダ階層は50工程の図表出力に合わせ、形式 -> 図表 -> 地区/区/浜松市 -> 対象 のままにする。
    #   41工程の「地区 -> 01_三ヶ日地区 -> csv/rds」という階層構造は使わない。
    target_file_naming = list(
      enabled = TRUE,
      start_index = 1L,
      width = 2L
    ),

    # pyramid_output:
    #   人口ピラミッド専用の出力階層制御。
    #   単年度でも図表フォルダ名に年月を入れ、下位へ潜らなくても対象年月が分かるようにする。
    #   例: png/人口ピラミッド__2025-04/割合/地区/01_三ヶ日地区/00_三ヶ日地区全体__人口ピラミッド__割合__2025-04.png
    #   複数年度時は multi_year=TRUE とし、必要に応じて period_label を
    #   「2007-04~2026-04__毎年4月」のように指定する。
    pyramid_output = list(
      enabled = TRUE,
      multi_year = FALSE,
      period_label = NULL,
      yyyy_mm_values = character(0),
      split_value_mode_above_category = TRUE,
      mode_labels = c(percent = "割合", count = "実数"),
      pdf_target_folder = FALSE,
      image_target_folder = TRUE,
      image_file_index_start = 0L,
      image_file_index_width = 2L,
      include_year_month_in_file = TRUE
    )
  ),
  gg = list(
    # ------------------------------------------------------------
    # 1) 共通ジオメトリ
    # ------------------------------------------------------------
    # width_std:
    #   推移図など通常の棒グラフの棒幅。大きいほど棒が太くなる。
    # linewidth_std:
    #   棒や円グラフスライスの枠線。Illustrator編集時に枠線が不要なら0に近づける。
    width_std = 0.65,
    linewidth_std = 0.35,
    expand_x_std = ggplot2::expansion(mult = c(0.04, 0.04)),
    expand_y_std = ggplot2::expansion(mult = c(0.04, 0.04)),

    # ------------------------------------------------------------
    # 1-1) 棒グラフ共通：上側tick/tip制御
    # ------------------------------------------------------------
    # 棒グラフだけ、panel上端にも短いtick/tipを追加する。
    # 対象:
    #   - 推移系棒グラフ
    #   - 最新年各町字人口比較
    #   - 最新年各町字高齢化率比較
    # 対象外:
    #   - 比率系の折れ線グラフ
    #   - 円グラフ
    bar_top_ticks = list(
      enabled = TRUE,
      # 上側tick/tipの長さ。下部tickの axis.ticks.length と同じ mm 単位で指定する。
      # 下部tick: axis.ticks.length = grid::unit(1.0, "mm")
      length_mm = 1.0,
      # グレーpanelの上下端を推定するための expand 比率。
      # expand_y_std = ggplot2::expansion(mult = c(0.04, 0.04)) と揃える。
      panel_expand_bottom_ratio = 0.04,
      panel_expand_top_ratio = 0.04,
      # グレーpanel上端から少し離したい場合だけ指定する。
      # 下部tickと同じようにpanel端から出すなら 0。
      outside_gap_ratio = 0,
      # 下部tickの axis.ticks と同じ太さ・色にする。
      linewidth = 0.33,
      color = "#000000"
    ),

    # ------------------------------------------------------------
    # 1-2) 推移系棒グラフ専用：バー枠線制御
    # ------------------------------------------------------------
    # 最新年比較の棒グラフは latest_total_bar$bar_border /
    # latest_arate_bar$bar_border を使うため、ここでは推移系だけを制御する。
    trend_bar_border = list(
      color = "#000000",
      linewidth = 0.14
    ),

    # ------------------------------------------------------------
    # 2) 固定panel制御
    # ------------------------------------------------------------
    # y軸目盛りの桁数が変わっても、図表本体(panel)の縦横比を維持するための設定。
    # panel_width_in / panel_height_in:
    #   灰色の描画領域そのものの幅・高さ。縦横比を固定したい場合はここを調整する。
    # axis_l_width_in:
    #   y軸ラベル・目盛り用の左領域。y軸数値の桁が多くて詰まる場合は増やす。
    # axis_b_height_in:
    #   x軸ラベル用の下領域。町字名や年ラベルが見切れる場合は増やす。
    fixed_panel = list(
      enabled = TRUE,
      panel_width_in = 8.35,
      panel_height_in = 4.80,
      axis_l_width_in = 0.95,
      axis_r_width_in = NULL,
      axis_b_height_in = 1.15,
      axis_t_height_in = NULL,
      title_height_in = NULL
    ),

    # ------------------------------------------------------------
    # 3) 軸・余白・タイトルの上書き制御
    # ------------------------------------------------------------
    # theme_std は既定の見た目。
    # theme_control は plot_type_controls から図種別に上書きするための調整入口。
    # plot_margin_pt:
    #   図全体の外側余白。c(top, right, bottom, left) を pt 単位で指定。
    # axis_text_x_*:
    #   x軸文字のサイズ・角度・位置。町字名が詰まる場合は size を下げ、angle を増やす。
    # axis_text_y_*:
    #   y軸文字のサイズ・位置。
    theme_std = ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "#CCCCCC"),
      panel.grid.major = ggplot2::element_line(linewidth = 0.20, colour = "white"),
      panel.grid.minor = ggplot2::element_line(linewidth = 0.13, colour = "white"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(t = 0.5, r = 0.5, b = 0.5, l = 0.5, unit = "cm"),
      plot.title = ggplot2::element_text(size = 20, hjust = 0.5),
      axis.title = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 50, hjust = 1, size = 20, margin = ggplot2::margin(t = 0.1, unit = "cm"), color = "#000000"),
      axis.text.y = ggplot2::element_text(size = 15, margin = ggplot2::margin(r = 0.1, unit = "cm"), color = "#000000"),
      # 目盛りのチョン線/tick/tip の太さ・色
      axis.ticks = ggplot2::element_line(
        linewidth = 0.33,
        colour = "#000000"
      ),
      # 目盛りのチョン線/tick/tip の長さ
      axis.ticks.length = grid::unit(1.0, "mm"),
      legend.position = "none"
    ),
    theme_control = list(
      plot_margin_pt = NULL,
      title_size = NULL,
      title_hjust = NULL,
      title_vjust = NULL,
      # title_margin_pt: c(top, right, bottom, left)。
      #   タイトルと外出しラベル群が被る場合は bottom を増やす。
      #   タイトル自体を上へ逃がしたい場合は plot_margin_pt の top も増やす。
      title_margin_pt = NULL,
      axis_text_x_size = NULL,
      axis_text_x_angle = NULL,
      axis_text_x_hjust = NULL,
      axis_text_x_vjust = NULL,
      axis_text_y_size = NULL,
      axis_text_y_hjust = NULL,
      axis_text_y_vjust = NULL,
      axis_text_y_margin_r_pt = NULL,
      axis_text_y_margin_l_pt = NULL
    ),

    # ------------------------------------------------------------
    # 4) x軸年月ラベル制御
    # ------------------------------------------------------------
    # mode = "year_if_single_month":
    #   04月のみなど単一月だけの推移図では "2007-04" ではなく "2007" と表示する。
    #   複数月が混在する場合は "2007-04" のままにして重複ラベルを避ける。
    # mode = "year": 常に年のみ。
    # mode = "yyyy_mm": 常に yyyy-mm。
    x_period_label = list(
      mode = "year_if_single_month"
    ),

    # ------------------------------------------------------------
    # 5) 色
    # ------------------------------------------------------------
    colors = list(
      pop_00_04 = "#90569C",
      pop_00_14 = "#6BC7F1",
      pop_15_64 = "#00AD7A",
      pop_65_plus = "#006EBB",
      ratio_ageing = "#BB0000",
      ratio_late = "#7E3AF2",
      ratio_dep = "#333333",
      ratio_dep_youth = "#2CA02C",
      ratio_dep_old = "#006EBB",
      latest_arate_over50 = "#AD000E",
      latest_arate_under50 = "#0B318F",
      latest_total = "#0B318F"
    ),
    age20_palette = c(
      "#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2",
      "#7f7f7f", "#bcbd22", "#17becf", "#aec7e8", "#ffbb78", "#98df8a", "#ff9896",
      "#c5b0d5", "#c49c94", "#f7b6d2", "#c7c7c7", "#dbdb8d", "#9edae5"
    ),

    # ------------------------------------------------------------
    # 6) 最新年人口比較・円グラフの町字別パレット
    # ------------------------------------------------------------
    # fill_mode = "palette":
    #   町字ごとに異なる色を割り当てる。自治会シリーズの思想を移植。
    # palette_extend = TRUE:
    #   町字数がパレット数を超えた場合、colorRampPalette() で必要数まで補間する。
    latest_area_palette = list(
      # fill_mode:
      #   "legacy" は自治会シリーズ既定と同じ ggplot2 標準の離散色相系。
      #   見た目は段階的に色相が変わるため、グラデーション風の多色になる。
      #   "palette" にすると values の手動パレットを使う。
      fill_mode = "legacy",
      palette_extend = TRUE,
      # reverse_levels:
      #   円グラフで自治会シリーズと同様に、極座標で時計回り降順に見えるように
      #   因子レベルを反転するための設定。
      reverse_levels = TRUE,
      values = c(
        "#005686", "#0072B2", "#009E73", "#E69F00", "#D55E00",
        "#CC79A7", "#56B4E9", "#F0E442"
      )
    ),

    # ------------------------------------------------------------
    # 7) 比率系の点・線・値ラベル制御
    # ------------------------------------------------------------
    # ratio_shapes:
    #   ggplot2のshape番号。比率指標ごとに点形状を変える。
    #   21〜25は塗りつぶしあり。16/17/18なども使用可。
    # value_label:
    #   各比率図の数値ラベル。enabled = FALSE にすれば非表示。
    #   fixed_y_ratio は点の値に追随せず、panel上端外側の固定位置に置くための比率。
    ratio = list(
      line_width = 0.8,
      point_size = 0.8,
      point_stroke = 1.0,
      point_color = "#000000",
      point_fill = "#000000",
      y_axis = list(
        # mode = "auto_focus": 0起点をやめ、データの最小・最大から自動で上下余白を取る。
        # 例: 25〜40%程度なら、5%刻み・上下2目盛り余白で 15〜50% になる。
        # mode = "zero" または force_zero = TRUE にすれば従来どおり0起点。
        mode = "auto_focus",
        step = 5,
        lower_pad_steps = 2,
        upper_pad_steps = 2,
        min_limit = 0,
        max_limit = 120,
        force_zero = FALSE,
        # "right" にするとy軸目盛りを右側に出す。左側に戻す場合は "left"。
        position = "right"
      ),
      grid = list(
        # 単独比率グラフ専用のグリッド制御。
        # theme_std 全体は変更せず、ratio_ageing 等の単独比率だけここで上書きする。
        major_enabled = TRUE,
        major_color = "#b19f9f",
        major_linewidth = 0.20,
        # 補助グリッドは初期状態で削除する。戻したい場合は TRUE。
        minor_enabled = FALSE,
        minor_color = "white",
        minor_linewidth = 0.13
      ),
      value_label = list(
        enabled = TRUE,
        digits = 2,
        suffix = "%",
        # fixed_y_ratio:
        #   比率値ラベルを点の値とは無関係に、panel上端の外側へ一直線に並べる。
        #   1.00 がpanel上端、1.06 ならpanel上端より6%上。
        fixed_y_ratio = 1.090,
        size = 2.2,
        angle = 45,
        hjust = 0,
        vjust = 0,
        check_overlap = FALSE
      )
    ),
    ratio_all = list(
      line_width = 1.3,
      point_size = 3.0,
      point_stroke = 0.9,
      value_label = list(
        enabled = TRUE,
        digits = 2,
        suffix = "%",
        # fixed_y_ratio_base / fixed_y_ratio_gap:
        #   ratio_all は系列が複数あるため、系列ごとに外側ラベル行を分ける。
        #   例: base=1.04, gap=0.045 なら、1系列目は1.04、2系列目は1.085。
        fixed_y_ratio_base = 1.070,
        fixed_y_ratio_gap = 0.050,
        size = 2.4,
        angle = 45,
        hjust = 0,
        vjust = 0,
        check_overlap = FALSE
      )
    ),
    ratio_shapes = c(
      ratio_ageing = 21,
      ratio_late = 22,
      ratio_dep = 23,
      ratio_dep_youth = 24,
      ratio_dep_old = 25
    ),
    ratio_labels = c(
      ratio_ageing = "高齢化率",
      ratio_late = "後期高齢化率",
      ratio_dep = "従属人口比率",
      ratio_dep_youth = "年少人口従属比率",
      ratio_dep_old = "老年人口従属比率"
    ),

    # ------------------------------------------------------------
    # 8) 単独人口推移ラベル制御
    # ------------------------------------------------------------
    # pop_00_04 / pop_00_14 / pop_15_64 / pop_65_plus など、
    # 単独人口推移の棒グラフに固定外出しの数値ラベルを出す。
    # fixed_y_ratio は panel 上端を 1.00 とした固定位置。
    metric_bar = list(
      value_label = list(
        enabled = TRUE,
        fixed_y_ratio = 1.075,
        size = 2.7,
        angle = 45,
        hjust = 0,
        vjust = 0,
        suffix = "人",
        check_overlap = FALSE
      )
    ),

    # ------------------------------------------------------------
    # 9) 最新年比較図 共通制御
    # ------------------------------------------------------------
    latest = list(
      width_std = 0.50,
      area_label_size = 5,
      arate_breaks = seq(0, 60, by = 5),
      arate_limits = c(0, 61.5),
      expand_x = ggplot2::expansion(mult = c(0.04, 0.04)),
      expand_y = ggplot2::expansion(mult = c(0.04, 0.04))
    ),

    # ------------------------------------------------------------
    # 9) 最新年人口比較ラベル制御
    # ------------------------------------------------------------
    # 縦棒の上に、下から「人口値」「構成比」「順位」を積む。
    # ラベルは棒の先端ではなく、panel上端の外側に固定配置する。
    # fixed_*_y_ratio を大きくすると、図表本体から上へ離れる。
    latest_total_bar = list(
      # bar_border:
      #   最新年各町字人口比較の縦バー外枠。
      #   Illustratorで棒同士を区切って見やすくするため、既定は白線にする。
      #   color を "#000000" にすれば黒枠、NA にすれば枠線なし。
      bar_border = list(
        color = "#FFFFFF",
        linewidth = 0.185
      ),
      label = list(
        show_population = TRUE,
        show_share = TRUE,
        show_rank = TRUE,
        # fixed_*_y_ratio:
        #   棒の高さに追随させず、panel上端の外側に固定配置する。
        #   1.00 がpanel上端。大きくすると上へ離れる。
        #   下から「人口値」「構成比」「順位」の順に並べる。
        population_fixed_y_ratio = 1.055,
        share_fixed_y_ratio = 1.16,
        rank_fixed_y_ratio = 1.29,
        population_size = 2.6,
        share_size = 2.6,
        rank_size = 2.5,
        population_angle = 45,
        share_angle = 45,
        rank_angle = 0,
        population_hjust = 0,
        share_hjust = 0,
        rank_hjust = 0,
        population_vjust = 0,
        share_vjust = 0,
        rank_vjust = 0,
        share_digits = 2,
        population_suffix = "人",
        share_suffix = "%",
        rank_suffix = ""
      )
    ),

    # ------------------------------------------------------------
    # 10) 最新年高齢化率比較ラベル制御
    # ------------------------------------------------------------
    # 縦棒の上に、下から「高齢化率」「順位」を積む。
    # 地区全体は右端に表示するが、順位は空白にする。
    latest_arate_bar = list(
      bar_border = list(
        color = "#FFFFFF",
        linewidth = 0.185
      ),
      label = list(
        show_rate = TRUE,
        show_rank = TRUE,
        # fixed_*_y_ratio:
        #   高齢化率・順位を、棒の高さに関係なくpanel上端の外側へ固定配置する。
        #   地区全体の順位は空白にする。
        rate_fixed_y_ratio = 1.072,
        rank_fixed_y_ratio = 1.25,
        rate_size = 2.5,
        rank_size = 2.5,
        rate_angle = 45,
        rank_angle = 0,
        rate_hjust = 0,
        rank_hjust = 0,
        rate_vjust = 0,
        rank_vjust = 0,
        rate_digits = 2,
        rate_suffix = "%",
        rank_suffix = ""
      )
    ),

    # ------------------------------------------------------------
    # 11) 年齢3区分総人口推移ラベル制御
    # ------------------------------------------------------------
    # 積み上げ棒の各年上部に「総人口」だけを外出し表示する。
    # 3区分それぞれの値は表示しない。
    pop_age3_count = list(
      total_label = list(
        enabled = TRUE,
        # fixed_y_ratio:
        #   各年の総人口を、積み上げ棒の高さに関係なく同じ高さに固定表示する。
        fixed_y_ratio = 1.060,
        size = 2.4,
        angle = 45,
        hjust = 0,
        vjust = 0,
        suffix = "人"
      )
    ),

    # ------------------------------------------------------------
    # 12) 円グラフラベル制御
    # ------------------------------------------------------------
    # 全町字をスライスとして描くが、ラベルは上位N件だけ出す。
    # label_top_n は固定値。label_top_n_by_area_count が有効なら町字数別に上書き。
    latest_total_pie = list(
      # slice_border:
      #   円グラフのスライス境界線。自治会シリーズ風に白線を入れたい場合に使う。
      #   enabled = FALSE なら完全に枠線なし。
      #   linewidth_by_area_count を有効にすると、町字数レンジ別に線幅を変えられる。
      slice_border = list(
        enabled = TRUE,
        color = "#FFFFFF",
        linewidth = 0.148,
        linewidth_by_area_count = list(
          enabled = FALSE,
          breaks = c(10, 20, 30, Inf),
          values = c(1.0, 0.8, 0.6, 0.5)
        )
      ),
      label = list(
        enabled = TRUE,
        label_top_n = 5,
        area_count_enabled = TRUE,
        share_digits = 2,
        share_suffix = "%",
        size = 2.5,
        lineheight = 0.98,
        hjust = 0.5,
        # label_x*:
        #   円グラフのラベル中心半径。小さいほど中心寄り、大きいほど外周寄り。
        #   町字数レンジ別に分けておくと、見た目の詰まりを自分で追い込みやすい。
        label_x = 0.77,
        label_x_01_05 = 0.78,
        label_x_06_10 = 0.79,
        text_template = "{area}\n{share}"
      )
    ),

    # ------------------------------------------------------------
    # 13) 町字数連動サイズ制御
    # ------------------------------------------------------------
    # 最新年比較図は町字数が増えるとx軸名・ラベルが詰まるため、町字数レンジ別に
    # 出力サイズ、panelサイズ、x軸文字サイズ、下側軸領域を変更する。
    # breaks は「この町字数以下ならこの値」を意味する。
    area_count_controls = list(
      latest_total_bar = list(
        enabled = TRUE,
        breaks = c(10, 20, 30, 55),
        # サイズ・panelサイズは全町字数レンジで統一する。
        # x軸文字サイズだけ町字数別に変える。
        width_in = c(10.00, 10.00, 10.00, 10.00),
        height_in = c(8.00, 8.00, 8.00, 8.00),
        panel_width_in = c(6.46, 6.46, 6.46, 6.46),
        panel_height_in = c(4.15, 4.15, 4.15, 4.15),
        axis_b_height_in = c(1.35, 1.35, 1.35, 1.35),
        axis_text_x_size = c(10, 9, 7, 5),
        # 追加：x軸左右余白。addはカテゴリ単位。
        # 右端バーを末端に近づけたいほど right を小さくする。
        expand_x_left_add  = c(0.80, 0.80, 0.80, 1.00),
        expand_x_right_add = c(9.50, 0.80, 0.80, 1.00)
      ),
      latest_arate_bar = list(
        enabled = TRUE,
        breaks = c(10, 20, 30, 55),
        # サイズ・panelサイズは全町字数レンジで統一する。
        # x軸文字サイズだけ町字数別に変える。
        width_in = c(6.00, 6.00, 6.00, 6.00),
        height_in = c(5.00, 5.00, 5.00, 5.00),
        panel_width_in = c(4.67, 4.67, 4.67, 4.67),
        panel_height_in = c(2.16, 2.16, 2.16, 2.16),
        axis_b_height_in = c(1.35, 1.35, 1.35, 1.35),
        axis_text_x_size = c(8, 7.5, 6.5, 5),
        # 追加：x軸左右余白。addはカテゴリ単位。
        # 右端バーを末端に近づけたいほど right を小さくする。
        expand_x_left_add  = c(0.80, 0.80, 0.80, 1.00),
        expand_x_right_add = c(9.00, 0.80, 0.80, 1.00)
      ),
      latest_total_pie = list(
        enabled = TRUE,
        breaks = c(10, 20, 30, Inf),
        width_in = c(3.50, 3.50, 3.50, 3.50),
        height_in = c(3.50, 3.50, 3.50, 3.50),
        panel_width_in = c(3.10, 3.10, 3.10, 3.10),
        panel_height_in = c(3.10, 3.10, 3.10, 3.10),
        label_top_n = c(5, 5, 5, 5)
      )
    ),

    # ------------------------------------------------------------
    # 14) plot_type別の上書き
    # ------------------------------------------------------------
    # ここが最終的な微調整入口。
    # export / gg を書けばcfg全体に対して上書きする。
    # 例:
    #   ratio_all = list(
    #     gg = list(
    #       fixed_panel = list(panel_width_in = 8.10, panel_height_in = 4.60),
    #       theme_control = list(axis_text_x_size = 12)
    #     ),
    #     export = list(gg_width_in = 11.69, gg_height_in = 8.27)
    #   )
    plot_type_controls = list(
      default = list(),

      # 推移図グループ: 総人口・各年齢層人口・比率系の年ごとの推移に一括適用。
      pop_00_04 = POP50_TREND_CONTROL,
      pop_00_14 = POP50_TREND_CONTROL,
      pop_15_64 = POP50_TREND_CONTROL,
      pop_65_plus = POP50_TREND_CONTROL,
      pop_age3_count = POP50_TREND_CONTROL,
      pop_age3_share = POP50_TREND_CONTROL,
      pop_age20_count = POP50_TREND_CONTROL,
      pop_age20_share = POP50_TREND_CONTROL,
      ratio_ageing = POP50_RATIO_SINGLE_TREND_CONTROL,
      ratio_late = POP50_RATIO_SINGLE_TREND_CONTROL,
      ratio_dep = POP50_RATIO_SINGLE_TREND_CONTROL,
      ratio_dep_youth = POP50_RATIO_SINGLE_TREND_CONTROL,
      ratio_dep_old = POP50_RATIO_SINGLE_TREND_CONTROL,
      ratio_all = POP50_TREND_CONTROL,

      # 最新年比較図: 推移図とは別制御。
      # 町字数連動のサイズ/x軸文字サイズ制御は area_count_controls 側で行う。
      latest_arate_bar = list(
        gg = list(
          fixed_panel = list(
            panel_width_in = 8.35,
            panel_height_in = 4.60,
            axis_b_height_in = 1.35,
            title_height_in = 0.70
          ),
          theme_control = list(
            plot_margin_pt = c(75, 25, -30, -30),
            title_margin_pt = c(0, 0, 36, 0),
            title_vjust = 0.5,
            
            # y軸目盛り数値
            axis_text_y_size = 8.5,
            axis_text_y_hjust = 1,
            axis_text_y_margin_r_pt = 1.50
          )
        )
      ),
      latest_total_bar = list(
        gg = list(
          fixed_panel = list(
            panel_width_in = 3,
            panel_height_in = 4.60,
            axis_b_height_in = 1.35,
            title_height_in = 0.70
          ),
          theme_control = list(
            plot_margin_pt = c(75, 25, -20, -20),
            title_margin_pt = c(0, 0, 42, 0),
            title_vjust = -2,
            
            # y軸目盛り数値
            axis_text_y_size = 9,
            axis_text_y_hjust = 1,
            axis_text_y_margin_r_pt = 1.2
          )
        )
      ),
      latest_total_pie = list(
        gg = list(
          fixed_panel = list(panel_width_in = 5.60, panel_height_in = 5.60, axis_l_width_in = 0.20, axis_b_height_in = 0.20, title_height_in = 0.70),
          theme_control = list(plot_margin_pt = c(0, 0, 0, -10), title_margin_pt = c(0, 0, 0, 0), title_size = 10, title_vjust = -1.0)
        )
      )
    ),

    # ------------------------------------------------------------
    # 15) タイトル用基準地区名の表示整形
    # ------------------------------------------------------------
    # base_area 由来の「三ヶ日地区全体」などから「全体」を削除し、
    # タイトル末尾を「（三ヶ日地区）」のようにする。
    title_base_area = list(
      remove_words = c("全体"),
      trim_spaces = TRUE
    ),

    # ------------------------------------------------------------
    # 16) 町字比較系の町名プレフィックス削除
    # ------------------------------------------------------------
    # latest_total_bar / latest_arate_bar / latest_total_pie など町字別比較系で、
    # x軸・円グラフラベルから「三ヶ日町」「引佐町」等の冠名だけを削除する。
    # 例: "三ヶ日町宇志" -> "宇志"。該当文字列を含まない地区名はそのまま。
    area_label_prefix = list(
      enabled = TRUE,
      remove_words = c("三ヶ日町", "引佐町", "細江町", "新都田", "舞阪町", "雄踏町", "春野町", "龍山町", "佐久間町", "水窪町"),
      trim_spaces = TRUE
    )
  ),
  pyramid = list(
    age_groups = c("0~4", "5~9", "10~14", "15~19", "20~24", "25~29", "30~34", "35~39", "40~44", "45~49", "50~54", "55~59", "60~64", "65~69", "70~74", "75~79", "80~84", "85~89", "90~94", "95~"),
    # 既存完成形の色指定をそのまま固定する。長さが20を超える点も既存式を維持する。
    male_colors = c(rep("#00A0CD", 3), rep("#71C7D5", 10), rep("#00A0CD", 10)),
    female_colors = c(rep("#EE86A7", 3), rep("#F6BBC6", 10), rep("#EE86A7", 10)),
    percent_axis = seq(0, 5, length.out = 6),
    percent_axis_max = 5,
    cstep = 1,
    clab = "Age (years)",
    llab = "Male",
    rlab = "Female",
    draw = list(
      # Rmd版 population_pyramid_pdf.Rmd のPDF出力指定に合わせる。
      # ただしタイトル文字列は50工程側の既存 row$title を変更しない。
      # grDevices::pdf(width = 5, height = 5.2)
      # par(cex.main = 1.5, cex.lab = 0.5, cex.axis = 0.5, cex = 0.5)
      # pyramids(..., lwd = 10)
      cex_main = 1.5,
      cex_lab = 0.5,
      cex_axis = 0.5,
      cex = 0.5,
      lwd = 10,
      add_yyyy_mm_to_title = FALSE,
      use_roman_titles = FALSE
    ),
    font_family = "Meiryo",
    par = list(
      # Rmd版は mfrow を使わない。1ページ1ピラミッド。
      # PDFでは同一ファイル内に複数ページとして連続出力する。
      single_mfrow = c(1, 1),
      series_ncol = 1L,
      mar = c(5, 4, 4, 2) + 0.1,
      oma = c(0, 0, 0, 0),
      xpd = NA
    ),
    title_roman_map = c(
      "三ヶ日地区全体" = "Mikkabi (Overall)",
      "三ヶ日（全体）" = "Mikkabi (Overall)",
      "三ヶ日全体" = "Mikkabi (Overall)",
      "三ヶ日町宇志" = "Ushi", "宇志" = "Ushi",
      "三ヶ日町大崎" = "Osaki", "大崎" = "Osaki",
      "三ヶ日町大谷" = "Ooya", "大谷" = "Ooya",
      "三ヶ日町岡本" = "Okamoto", "岡本" = "Okamoto",
      "三ヶ日町上尾奈" = "Kamiona", "上尾奈" = "Kamiona",
      "三ヶ日町駒場" = "Komaba", "駒場" = "Komaba",
      "三ヶ日町佐久米" = "Sakume", "佐久米" = "Sakume",
      "三ヶ日町下尾奈" = "Shimoona", "下尾奈" = "Shimoona",
      "三ヶ日町只木" = "Tadaki", "只木" = "Tadaki",
      "三ヶ日町都筑" = "Tsuzuki", "都筑" = "Tsuzuki",
      "三ヶ日町津々崎" = "Tsutsusaki", "津々崎" = "Tsutsusaki",
      "三ヶ日町釣" = "Tsuri", "釣" = "Tsuri",
      "三ヶ日町鵺代" = "Nueshiro", "鵺代" = "Nueshiro",
      "三ヶ日町日比沢" = "Hibisawa", "日比沢" = "Hibisawa",
      "三ヶ日町平山" = "Hirayama", "平山" = "Hirayama",
      "三ヶ日町福長" = "Fukunaga", "福長" = "Fukunaga",
      "三ヶ日町本坂" = "Honzaka", "本坂" = "Honzaka",
      "三ヶ日町摩訶耶" = "Makaya", "摩訶耶" = "Makaya",
      "三ヶ日町三ヶ日" = "Mikkabi", "三ヶ日" = "Mikkabi",

      "細江地区全体" = "Hosoe (Overall)",
      "細江（全体）" = "Hosoe (Overall)",
      "細江全体" = "Hosoe (Overall)",
      "細江町小野" = "Ono", "小野" = "Ono",
      "細江町気賀" = "Kiga", "気賀" = "Kiga",
      "細江町中川" = "Nakagawa", "中川" = "Nakagawa",
      "細江町広岡" = "Hirooka", "広岡" = "Hirooka",
      "細江町三和" = "Miwa", "三和" = "Miwa",

      "引佐地区全体" = "Inasa (Overall)",
      "引佐（全体）" = "Inasa (Overall)",
      "引佐全体" = "Inasa (Overall)",
      "引佐町井伊谷" = "Iinoya", "井伊谷" = "Iinoya",
      "引佐町伊平" = "Idaira", "伊平" = "Idaira",
      "引佐町奥山" = "Okuyama", "奥山" = "Okuyama",
      "引佐町金指" = "Kanasashi", "金指" = "Kanasashi",
      "引佐町狩宿" = "Karishuku", "狩宿" = "Karishuku",
      "引佐町川名" = "Kawana", "川名" = "Kawana",
      "引佐町黒渕" = "Kurobuchi", "黒渕" = "Kurobuchi",
      "引佐町渋川" = "Shibukawa", "渋川" = "Shibukawa",
      "引佐町四方浄" = "Shihoujou", "四方浄" = "Shihoujou",
      "引佐町白岩" = "Shiraiwa", "白岩" = "Shiraiwa",
      "引佐町田沢" = "Tazawa", "田沢" = "Tazawa",
      "引佐町田畑" = "Tabatake", "田畑" = "Tabatake",
      "引佐町栃窪" = "Tochikubo", "栃窪" = "Tochikubo",
      "引佐町兎荷" = "Tokka", "兎荷" = "Tokka",
      "引佐町西久留女木" = "Nishikurumeki", "西久留女木" = "Nishikurumeki",
      "引佐町西黒田" = "Nishikuroda", "西黒田" = "Nishikuroda",
      "引佐町花平" = "Hanadaira", "花平" = "Hanadaira",
      "引佐町東久留女木" = "Higashikurumeki", "東久留女木" = "Higashikurumeki",
      "引佐町東黒田" = "Higashikuroda", "東黒田" = "Higashikuroda",
      "引佐町別所" = "Bessho", "別所" = "Bessho",
      "引佐町的場" = "Matoba", "的場" = "Matoba",
      "引佐町三岳" = "Mitake", "三岳" = "Mitake",
      "引佐町谷沢" = "Yazawa", "谷沢" = "Yazawa",
      "引佐町横尾" = "Yokoo", "横尾" = "Yokoo",
      "神宮寺町" = "Jinguujicho"
    )
  ),
  order = list(
    # 41工程の DISTRICT_OUTPUT_AREAS を踏襲した地区順。
    # 出力フォルダ/ファイル名の 01_三ヶ日地区 のようなナンバリングに使う。
    district_output_areas = c(
      "三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区",
      "中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区",
      "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区",
      "天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区", "花川地区"
    ),
    # 行政区再編の扱い:
    #   区・浜松市の複数年度出力では、当時の公式行政区構成を優先する。
    #   2023-10までは旧7区、2024-04以降は新3区の行政単位RDSを使う。
    #   現行3区ベースへ過去年を遡及再集計する処理は50工程では行わない。
    #   それを行う場合は、上流工程で再集計済みデータを別途作る。
    pre_reorg_ward_units = c("中区", "東区", "西区", "南区", "北区", "浜北区", "天竜区"),
    pre_reorg_wards = c("浜松市", "中区", "東区", "西区", "南区", "北区", "浜北区", "天竜区"),
    pre_reorg_ward_districts = list(
      "中区" = c("アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "花川地区"),
      "東区" = c("中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区"),
      "西区" = c("伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区"),
      "南区" = c("五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区"),
      "北区" = c("三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "三方原地区"),
      "浜北区" = c("麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区"),
      "天竜区" = c("天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区")
    ),
    post_reorg_wards = c("浜松市", "中央区", "浜名区", "天竜区"),
    post_reorg_ward_units = c("中央区", "浜名区", "天竜区"),
    post_reorg_ward_districts = list(
      "浜名区" = c("三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区"),
      "天竜区" = c("天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区"),
      "中央区" = c("中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区", "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区", "花川地区")
    ),
    official_ward_units = c("中区", "東区", "西区", "南区", "北区", "浜北区", "中央区", "浜名区", "天竜区"),
    official_ward_districts = list(
      "中区" = c("アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "花川地区"),
      "東区" = c("中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区"),
      "西区" = c("伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区"),
      "南区" = c("五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区"),
      "北区" = c("三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "三方原地区"),
      "浜北区" = c("麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区"),
      "浜名区" = c("三ヶ日地区", "引佐地区", "細江地区", "都田地区", "新都田地区", "麁玉地区", "赤佐地区", "中瀬地区", "浜名地区", "北浜地区"),
      "天竜区" = c("天竜地区", "春野地区", "佐久間地区", "水窪地区", "龍山地区"),
      "中央区" = c("中ノ町地区", "和田地区", "積志地区", "笠井地区", "蒲地区", "長上地区", "伊佐見地区", "入野地区", "和地地区", "庄内地区", "神久呂地区", "篠原地区", "舞阪地区", "雄踏地区", "五島地区", "可美地区", "新津地区", "河輪地区", "白脇地区", "芳川地区", "飯田地区", "アクト地区", "中央地区", "佐鳴台地区", "北地区", "城北地区", "富塚地区", "曳馬地区", "江東地区", "江西地区", "県居地区", "萩丘地区", "西地区", "駅南地区", "三方原地区", "花川地区")
    )
  )
)

pop50_auto_scale <- function(x, n = 5, pad_brk = 1.05, pad_lim = 1.05) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || all(is.na(x))) return(list(breaks = c(0, 1), limits = c(0, 1)))
  mx <- max(x, na.rm = TRUE)
  if (!is.finite(mx) || mx <= 0) mx <- 1
  brks <- pretty(c(0, mx * pad_brk), n = n)
  list(breaks = brks, limits = c(0, max(brks, mx * pad_lim, na.rm = TRUE)))
}

pop50_auto_rate_scale <- function(x, step = 5, pad = 1.10, min_limit = 0, max_limit = 120) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || all(is.na(x))) return(list(breaks = seq(min_limit, step, by = step), limits = c(min_limit, step)))
  mx <- max(x, na.rm = TRUE)
  if (!is.finite(mx) || mx <= 0) mx <- step
  top <- ceiling(mx / step) * step * pad
  top <- min(max(top, step), max_limit)
  list(breaks = seq(min_limit, top, by = step), limits = c(min_limit, top))
}


pop50_auto_rate_scale_focused <- function(
  x,
  step = 5,
  lower_pad_steps = 2,
  upper_pad_steps = 2,
  min_limit = 0,
  max_limit = 120,
  force_zero = FALSE
) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]

  step <- suppressWarnings(as.numeric(step[1]))
  if (!is.finite(step) || step <= 0) step <- 5

  min_limit <- suppressWarnings(as.numeric(min_limit[1]))
  max_limit <- suppressWarnings(as.numeric(max_limit[1]))
  if (!is.finite(min_limit)) min_limit <- 0
  if (!is.finite(max_limit)) max_limit <- 120
  if (max_limit <= min_limit) max_limit <- min_limit + step

  lower_pad_steps <- suppressWarnings(as.numeric(lower_pad_steps[1]))
  upper_pad_steps <- suppressWarnings(as.numeric(upper_pad_steps[1]))
  if (!is.finite(lower_pad_steps) || lower_pad_steps < 0) lower_pad_steps <- 2
  if (!is.finite(upper_pad_steps) || upper_pad_steps < 0) upper_pad_steps <- 2

  if (length(x) == 0) {
    top <- min(min_limit + step, max_limit)
    return(list(breaks = seq(min_limit, top, by = step), limits = c(min_limit, top)))
  }

  if (isTRUE(force_zero)) {
    return(pop50_auto_rate_scale(x, step = step, pad = 1.10, min_limit = min_limit, max_limit = max_limit))
  }

  mn <- min(x, na.rm = TRUE)
  mx <- max(x, na.rm = TRUE)
  if (!is.finite(mn) || !is.finite(mx)) {
    top <- min(min_limit + step, max_limit)
    return(list(breaks = seq(min_limit, top, by = step), limits = c(min_limit, top)))
  }

  bottom <- floor(mn / step) * step - lower_pad_steps * step
  top <- ceiling(mx / step) * step + upper_pad_steps * step
  bottom <- max(min_limit, bottom)
  top <- min(max_limit, top)

  if (!is.finite(bottom)) bottom <- min_limit
  if (!is.finite(top) || top <= bottom) top <- min(max_limit, bottom + step)

  breaks <- seq(bottom, top, by = step)
  if (length(breaks) < 2) breaks <- c(bottom, top)
  list(breaks = breaks, limits = c(bottom, top))
}

pop50_cfg_for_plot_type <- function(cfg, plot_type) {
  controls <- cfg$gg$plot_type_controls %||% list()
  cfg2 <- cfg
  default_ctrl <- controls$default %||% list()
  type_ctrl <- controls[[plot_type]] %||% list()
  for (ctrl in list(default_ctrl, type_ctrl)) {
    if (length(ctrl) == 0) next
    # ctrlに export/gg/pyramid/order があればcfg全体への上書き、無ければ gg配下への上書きとみなす。
    if (any(names(ctrl) %in% c("export", "gg", "pyramid", "order"))) {
      cfg2 <- pop50_deep_merge(cfg2, ctrl)
    } else {
      cfg2$gg <- pop50_deep_merge(cfg2$gg, ctrl)
    }
  }
  cfg2
}

pop50_pick_by_count <- function(values, breaks, n, default = NULL) {
  if (is.null(values) || is.null(breaks)) return(default)
  if (length(values) == 0 || length(breaks) == 0) return(default)
  n <- suppressWarnings(as.numeric(n[1]))
  if (!is.finite(n)) return(default)
  idx <- which(n <= breaks)[1]
  if (is.na(idx)) idx <- length(values)
  idx <- min(idx, length(values))
  values[[idx]]
}

pop50_cfg_apply_area_count <- function(cfg, plot_type, area_count) {
  ac <- cfg$gg$area_count_controls[[plot_type]] %||% NULL
  if (is.null(ac) || !isTRUE(ac$enabled)) return(cfg)
  br <- ac$breaks %||% NULL

  pick <- function(values, default = NULL) {
    pop50_pick_by_count(values, br, area_count, default = default)
  }
  valid <- function(x) !(is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x)))

  val <- pick(ac$width_in);          if (valid(val)) cfg$export$gg_width_in <- as.numeric(val)
  val <- pick(ac$height_in);         if (valid(val)) cfg$export$gg_height_in <- as.numeric(val)
  val <- pick(ac$panel_width_in);    if (valid(val)) cfg$gg$fixed_panel$panel_width_in <- as.numeric(val)
  val <- pick(ac$panel_height_in);   if (valid(val)) cfg$gg$fixed_panel$panel_height_in <- as.numeric(val)
  val <- pick(ac$axis_b_height_in);  if (valid(val)) cfg$gg$fixed_panel$axis_b_height_in <- as.numeric(val)
  val <- pick(ac$axis_text_x_size);  if (valid(val)) {
    cfg$gg$latest$area_label_size <- as.numeric(val)
    cfg$gg$theme_control$axis_text_x_size <- as.numeric(val)
  }
  val_l <- pick(ac$expand_x_left_add)
  val_r <- pick(ac$expand_x_right_add)
  
  if (valid(val_l) || valid(val_r)) {
    left_add  <- if (valid(val_l)) as.numeric(val_l) else 0.55
    right_add <- if (valid(val_r)) as.numeric(val_r) else 0.45
    
    cfg$gg$latest$expand_x <- ggplot2::expansion(
      add = c(left_add, right_add)
    )
  }
  val <- pick(ac$label_top_n);       if (valid(val)) cfg$gg$latest_total_pie$label$label_top_n <- as.integer(val)

  cfg
}

pop50_ensure_cfg_defaults_v1 <- function(cfg, log = NULL) {
  if (is.null(cfg$export$formats)) cfg$export$formats <- c("pdf", "svg", "png")
  if (is.null(cfg$export$bg)) cfg$export$bg <- "white"
  if (is.null(cfg$export$pyramid_pdf_device)) cfg$export$pyramid_pdf_device <- POP50_CFG_V1$export$pyramid_pdf_device
  if (is.null(cfg$export$pyramid_pdf_family)) cfg$export$pyramid_pdf_family <- POP50_CFG_V1$export$pyramid_pdf_family
  if (is.null(cfg$pyramid$percent_axis)) cfg$pyramid$percent_axis <- seq(0, 5, length.out = 6)
  if (is.null(cfg$pyramid$male_colors)) cfg$pyramid$male_colors <- POP50_CFG_V1$pyramid$male_colors
  if (is.null(cfg$pyramid$female_colors)) cfg$pyramid$female_colors <- POP50_CFG_V1$pyramid$female_colors
  if (is.null(cfg$pyramid$draw)) cfg$pyramid$draw <- POP50_CFG_V1$pyramid$draw
  if (is.null(cfg$pyramid$par)) cfg$pyramid$par <- POP50_CFG_V1$pyramid$par
  if (is.null(cfg$pyramid$font_family)) cfg$pyramid$font_family <- POP50_CFG_V1$pyramid$font_family
  if (is.null(cfg$pyramid$par$single_mfrow)) cfg$pyramid$par$single_mfrow <- c(1, 1)
  if (is.null(cfg$pyramid$par$series_ncol)) cfg$pyramid$par$series_ncol <- 5L
  if (is.null(cfg$pyramid$par$mar)) cfg$pyramid$par$mar <- c(0, 0, 2, 0)
  if (is.null(cfg$pyramid$par$oma)) cfg$pyramid$par$oma <- c(0, 0, 0, 0)
  if (is.null(cfg$pyramid$par$xpd)) cfg$pyramid$par$xpd <- NA
  if (is.null(cfg$pyramid$draw$cex_main)) cfg$pyramid$draw$cex_main <- POP50_CFG_V1$pyramid$draw$cex_main
  if (is.null(cfg$pyramid$draw$cex_lab)) cfg$pyramid$draw$cex_lab <- POP50_CFG_V1$pyramid$draw$cex_lab
  if (is.null(cfg$pyramid$draw$cex_axis)) cfg$pyramid$draw$cex_axis <- POP50_CFG_V1$pyramid$draw$cex_axis
  if (is.null(cfg$pyramid$draw$cex)) cfg$pyramid$draw$cex <- POP50_CFG_V1$pyramid$draw$cex
  if (is.null(cfg$pyramid$draw$lwd)) cfg$pyramid$draw$lwd <- POP50_CFG_V1$pyramid$draw$lwd
  if (is.null(cfg$pyramid$draw$add_yyyy_mm_to_title)) cfg$pyramid$draw$add_yyyy_mm_to_title <- POP50_CFG_V1$pyramid$draw$add_yyyy_mm_to_title
  if (is.null(cfg$pyramid$draw$use_roman_titles)) cfg$pyramid$draw$use_roman_titles <- POP50_CFG_V1$pyramid$draw$use_roman_titles
  if (is.null(cfg$pyramid$title_roman_map)) cfg$pyramid$title_roman_map <- POP50_CFG_V1$pyramid$title_roman_map
  if (is.null(cfg$export$target_file_naming)) cfg$export$target_file_naming <- POP50_CFG_V1$export$target_file_naming
  if (is.null(cfg$export$pyramid_output)) cfg$export$pyramid_output <- POP50_CFG_V1$export$pyramid_output
  if (is.null(cfg$gg$fixed_panel)) cfg$gg$fixed_panel <- POP50_CFG_V1$gg$fixed_panel
  if (is.null(cfg$gg$theme_control)) cfg$gg$theme_control <- POP50_CFG_V1$gg$theme_control
  if (is.null(cfg$gg$x_period_label)) cfg$gg$x_period_label <- POP50_CFG_V1$gg$x_period_label
  if (is.null(cfg$gg$latest_area_palette)) cfg$gg$latest_area_palette <- POP50_CFG_V1$gg$latest_area_palette
  if (is.null(cfg$gg$ratio_shapes)) cfg$gg$ratio_shapes <- POP50_CFG_V1$gg$ratio_shapes
  if (is.null(cfg$gg$ratio_labels)) cfg$gg$ratio_labels <- POP50_CFG_V1$gg$ratio_labels
  if (is.null(cfg$gg$ratio$y_axis)) cfg$gg$ratio$y_axis <- POP50_CFG_V1$gg$ratio$y_axis
  if (is.null(cfg$gg$ratio$value_label)) cfg$gg$ratio$value_label <- POP50_CFG_V1$gg$ratio$value_label
  if (is.null(cfg$gg$ratio_all$value_label)) cfg$gg$ratio_all$value_label <- POP50_CFG_V1$gg$ratio_all$value_label
  if (is.null(cfg$gg$latest_total_bar)) cfg$gg$latest_total_bar <- POP50_CFG_V1$gg$latest_total_bar
  if (is.null(cfg$gg$latest_arate_bar)) cfg$gg$latest_arate_bar <- POP50_CFG_V1$gg$latest_arate_bar
  if (is.null(cfg$gg$latest_total_pie)) cfg$gg$latest_total_pie <- POP50_CFG_V1$gg$latest_total_pie
  if (is.null(cfg$gg$pop_age3_count)) cfg$gg$pop_age3_count <- POP50_CFG_V1$gg$pop_age3_count
  if (is.null(cfg$gg$metric_bar)) cfg$gg$metric_bar <- POP50_CFG_V1$gg$metric_bar
  if (is.null(cfg$gg$area_count_controls)) cfg$gg$area_count_controls <- POP50_CFG_V1$gg$area_count_controls
  if (is.null(cfg$gg$title_base_area)) cfg$gg$title_base_area <- POP50_CFG_V1$gg$title_base_area
  if (is.null(cfg$gg$area_label_prefix)) cfg$gg$area_label_prefix <- POP50_CFG_V1$gg$area_label_prefix
  if (is.null(cfg$gg$plot_type_controls)) cfg$gg$plot_type_controls <- POP50_CFG_V1$gg$plot_type_controls
  if (is.null(cfg$order$district_output_areas)) cfg$order$district_output_areas <- POP50_CFG_V1$order$district_output_areas
  if (is.null(cfg$order$post_reorg_ward_units)) cfg$order$post_reorg_ward_units <- POP50_CFG_V1$order$post_reorg_ward_units
  if (is.null(cfg$order$pre_reorg_ward_units)) cfg$order$pre_reorg_ward_units <- POP50_CFG_V1$order$pre_reorg_ward_units
  if (is.null(cfg$order$pre_reorg_wards)) cfg$order$pre_reorg_wards <- POP50_CFG_V1$order$pre_reorg_wards
  if (is.null(cfg$order$pre_reorg_ward_districts)) cfg$order$pre_reorg_ward_districts <- POP50_CFG_V1$order$pre_reorg_ward_districts
  if (is.null(cfg$order$post_reorg_wards)) cfg$order$post_reorg_wards <- POP50_CFG_V1$order$post_reorg_wards
  if (is.null(cfg$order$post_reorg_ward_districts)) cfg$order$post_reorg_ward_districts <- POP50_CFG_V1$order$post_reorg_ward_districts
  if (is.null(cfg$order$official_ward_units)) cfg$order$official_ward_units <- POP50_CFG_V1$order$official_ward_units
  if (is.null(cfg$order$official_ward_districts)) cfg$order$official_ward_districts <- POP50_CFG_V1$order$official_ward_districts
  cfg
}

pop50_validate_cfg_v1 <- function(cfg) {
  required <- c("export", "gg", "pyramid", "order")
  missing <- required[!vapply(required, function(x) !is.null(cfg[[x]]), logical(1))]
  if (length(missing) > 0) stop("POP50_CFG_V1 の必須ブロックがありません: ", paste(missing, collapse = ", "), call. = FALSE)
  invisible(TRUE)
}
