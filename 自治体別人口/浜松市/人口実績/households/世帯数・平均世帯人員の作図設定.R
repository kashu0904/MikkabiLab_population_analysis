# UTF-8
# 世帯数・平均世帯人員の図で使う点の形と描画部分の高さ。
# 区・地区名の右にある番号を 0〜25 の整数に変更し、一括作図を再実行します。
# 例  "旧浜北区" = 17  を  "旧浜北区" = 18  にすると、三角がひし形になります。

household_panel_height <- 5.55  # 図の描画部分の高さ（インチ）

household_point_shapes <- c(
  # 旧行政区
  "旧北区" = 16,
  "旧浜北区" = 17,
  "旧中区" = 18,

  # 旧北区の地区
  "三ヶ日地区" = 16,
  "引佐地区" = 17,
  "細江地区" = 15,
  "都田地区" = 18,
  "新都田地区" = 6,
  "三方原地区" = 8,

  # 旧浜北区の地区
  "麁玉地区" = 16,
  "浜名地区" = 17,
  "赤佐地区" = 15,
  "北浜地区" = 18,
  "中瀬地区" = 3,

  # 旧中区の地区
  "中央地区" = 16,
  "アクト地区" = 17,
  "西地区" = 15,
  "県居地区" = 18,
  "城北地区" = 6,
  "駅南地区" = 8,
  "江西地区" = 3,
  "北地区" = 4,
  "江東地区" = 0,
  "萩丘地区" = 1,
  "曳馬地区" = 2,
  "富塚地区" = 5,
  "佐鳴台地区" = 7,
  "花川地区" = 10
)

# ggplot2 の shape 番号表。21〜25は輪郭と中の色を別々に指定できる形。
# https://ggplot2.tidyverse.org/articles/ggplot2-specs.html#shape
household_shape_names <- c(
  "0" = "四角の枠",
  "1" = "丸の枠",
  "2" = "上向き三角の枠",
  "3" = "プラス",
  "4" = "バツ",
  "5" = "ひし形の枠",
  "6" = "下向き三角の枠",
  "7" = "四角にバツ",
  "8" = "アスタリスク",
  "9" = "ひし形にプラス",
  "10" = "丸にプラス",
  "11" = "上下の三角を重ねた形",
  "12" = "四角にプラス",
  "13" = "丸にバツ",
  "14" = "四角と上向き三角",
  "15" = "塗りつぶし四角",
  "16" = "塗りつぶし丸",
  "17" = "塗りつぶし上向き三角",
  "18" = "塗りつぶしひし形",
  "19" = "輪郭付きの塗りつぶし丸",
  "20" = "小さい塗りつぶし丸",
  "21" = "丸（輪郭＋中の色）",
  "22" = "四角（輪郭＋中の色）",
  "23" = "ひし形（輪郭＋中の色）",
  "24" = "上向き三角（輪郭＋中の色）",
  "25" = "下向き三角（輪郭＋中の色）"
)

# RStudioではこのファイルを source() し、print(household_shape_guide()) で実際の記号を確認できます。
household_shape_guide <- function(font = "Meiryo") {
  codes <- as.integer(names(household_shape_names))
  grid <- data.frame(
    code = codes, x = codes %/% 9, y = 8L - codes %% 9,
    label = paste0(codes, "　", unname(household_shape_names))
  )
  ggplot2::ggplot(grid, ggplot2::aes(x, y)) +
    ggplot2::geom_point(ggplot2::aes(shape = code), size = 3.8, stroke = 0.9,
                        colour = "#263441", fill = "#9ABED6") +
    ggplot2::geom_text(ggplot2::aes(label = label), nudge_x = 0.11, hjust = 0,
                       family = font, size = 3.5, colour = "#263441") +
    ggplot2::scale_shape_identity() +
    ggplot2::scale_x_continuous(limits = c(-0.08, 3), expand = ggplot2::expansion(mult = 0)) +
    ggplot2::labs(
      title = "折れ線グラフの点の形と番号",
      subtitle = "作図設定ファイルで区・地区名の右にある番号を変えると、点の形が変わります。"
    ) +
    ggplot2::theme_void(base_family = font) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 17, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 11, margin = ggplot2::margin(b = 9)),
      plot.margin = ggplot2::margin(15, 14, 14, 14)
    )
}
