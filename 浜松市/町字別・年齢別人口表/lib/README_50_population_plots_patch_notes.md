# 50工程 人口図表システム 修正版メモ v1.3.0

## 変更概要

この修正版は、前回の人口ピラミッド再現・固定panel制御に加えて、最新年比較図・比率系図表・ラベル外出し・町字数連動サイズ調整を追加したものです。

主な変更点は以下です。

1. 人口ピラミッド
   - `pyramid::pyramids()` を継続使用。
   - `Population Pyramid of Mikkabi Town.R` の色、年齢階級、横軸、左右ラベル、中央ラベル、Cstep、余白を反映。
   - タイトル文字列は50工程側の `row$title` をそのまま使用。

2. ggplot2系図表 共通
   - 人口ピラミッド以外の凡例は削除。
   - `POP50_CFG_V1$gg$fixed_panel` により、panel本体のサイズをインチ指定で固定。
   - `POP50_CFG_V1$gg$theme_control` により、余白・x軸文字・y軸文字・タイトルサイズを制御可能。
   - 4月だけの推移図では、x軸ラベルを `2007-04` ではなく `2007` と表示。
   - タイトル末尾の基準地区名から `全体` を削除。例: `（三ヶ日地区全体）` → `（三ヶ日地区）`。

3. 最新年各町字人口比較 `latest_total_bar`
   - 縦棒グラフのまま維持。
   - 町字ごとに異なる色を割り当て。
   - バー上部に、下から `人口値`、`構成比`、`順位` を外出し表示。
   - 人口値は `1,234人`、構成比は必ず小数第2位固定で `12.34%`、順位は `1` のように数字のみ。
   - 町字数に応じて、出力サイズ・panelサイズ・x軸文字サイズを変更可能。

4. 最新年各町字高齢化率比較 `latest_arate_bar`
   - バー上部に、下から `高齢化率`、`順位` を外出し表示。
   - 高齢化率は必ず小数第2位固定で `42.35%`。
   - 順位は数字のみ。`位` は付けない。
   - 右端の地区全体バーは、高齢化率のみ表示し、順位は空白。

5. 年齢3区分総人口推移 `pop_age3_count`
   - 積み上げ棒の上部に、各年の総人口だけを `13,008人` の形式で外出し表示。
   - 3区分それぞれの人口値は表示しない。

6. 比率系図表
   - `ratio_ageing` / `ratio_late` / `ratio_dep` / `ratio_dep_youth` / `ratio_dep_old` は、最新年だけを特別扱いする点・ラベルを廃止。
   - 全年に比率値ラベルを表示。小数第2位固定、`%`付き。
   - `ratio_all` も全系列・全年に数値ラベルを表示。重なっても出す設定。
   - `enabled = FALSE` でラベルを非表示に切替可能。
   - 指標ごとの点形状を `ratio_shapes` でカスタム可能。

7. 円グラフ `latest_total_pie`
   - 全町字をスライスとして描画。
   - ラベルは上位N件だけ表示。
   - 町字数に応じてラベル件数を変えられる。
   - 比率は小数第2位固定、`%`付き。

## 主に調整する場所

`lib/50_人口図表の配色・文字・レイアウト設定.R` を編集してください。

## panelサイズ固定

```r
POP50_CFG_V1$gg$fixed_panel = list(
  enabled = TRUE,
  panel_width_in = 8.35,
  panel_height_in = 4.80,
  axis_l_width_in = 0.95,
  axis_b_height_in = 1.15
)
```

- `panel_width_in`: 図表本体の横幅。
- `panel_height_in`: 図表本体の高さ。
- `axis_l_width_in`: y軸目盛り・左側領域の予約幅。
- `axis_b_height_in`: x軸ラベル・下側領域の予約高。

## x軸・y軸・余白制御

```r
POP50_CFG_V1$gg$theme_control = list(
  plot_margin_pt = c(20, 20, 20, 20),
  axis_text_x_size = 8,
  axis_text_x_angle = 50,
  axis_text_x_hjust = 1,
  axis_text_y_size = 12,
  title_size = 18
)
```

`plot_type_controls` の中で図種別に上書きできます。

## 町字数連動サイズ制御

```r
POP50_CFG_V1$gg$area_count_controls$latest_total_bar = list(
  enabled = TRUE,
  breaks = c(10, 20, 30, Inf),
  width_in = c(11.69, 13.00, 15.00, 18.00),
  height_in = c(8.27, 8.27, 9.00, 10.00),
  panel_width_in = c(8.35, 9.80, 11.80, 14.50),
  panel_height_in = c(4.60, 4.80, 5.20, 5.60),
  axis_b_height_in = c(1.35, 1.55, 1.80, 2.10),
  axis_text_x_size = c(9, 8, 7, 6)
)
```

`breaks` は「町字数がこの値以下なら対応する値を使う」という意味です。

## 最新年人口比較ラベル制御

```r
POP50_CFG_V1$gg$latest_total_bar$label = list(
  show_population = TRUE,
  show_share = TRUE,
  show_rank = TRUE,
  population_offset_y = 0.025,
  share_offset_y = 0.070,
  rank_offset_y = 0.115,
  population_size = 2.8,
  share_size = 2.8,
  rank_size = 3.0
)
```

`*_offset_y` を大きくすると、棒からラベルが上に離れます。

## 最新年高齢化率比較ラベル制御

```r
POP50_CFG_V1$gg$latest_arate_bar$label = list(
  show_rate = TRUE,
  show_rank = TRUE,
  rate_offset_y = 0.025,
  rank_offset_y = 0.075,
  rate_size = 2.8,
  rank_size = 3.0
)
```

地区全体の順位は自動で非表示になります。

## 年齢3区分総人口推移ラベル制御

```r
POP50_CFG_V1$gg$pop_age3_count$total_label = list(
  enabled = TRUE,
  offset_y = 0.030,
  size = 3.0,
  suffix = "人"
)
```

## 比率系の点形状と値ラベル

```r
POP50_CFG_V1$gg$ratio_shapes = c(
  ratio_ageing = 21,
  ratio_late = 22,
  ratio_dep = 23,
  ratio_dep_youth = 24,
  ratio_dep_old = 25
)
```

21〜25は塗りつぶし可能な形状です。16, 17, 18 なども使えます。

```r
POP50_CFG_V1$gg$ratio$value_label$enabled <- TRUE
POP50_CFG_V1$gg$ratio_all$value_label$enabled <- TRUE
```

非表示にしたい場合は `FALSE` にしてください。

## 円グラフのラベル件数制御

```r
POP50_CFG_V1$gg$latest_total_pie$label = list(
  enabled = TRUE,
  label_top_n = 5,
  share_digits = 2,
  text_template = "{area}\n{share}"
)
```

町字数に応じて `label_top_n` を変える場合は、`area_count_controls$latest_total_pie$label_top_n` を調整してください。

## 置き換え方法

既存の `50_population_plot_system` と同じ構成で配置してください。

```text
50_population_plot_system/
  50_観測人口の推移・年齢構成・人口ピラミッドを出力.R
  README_50_population_plots_patch_notes.md
  lib/
    50_人口図表の配色・文字・レイアウト設定.R
    50_人口図表の保存形式・出力パス・実行ログ処理.R
    50_人口推移・年齢構成・人口指標のグラフ作成.R
    50_男女別・年齢別の人数と割合の人口ピラミッド作成.R
    50_人口図表用に観測RDSと人口・指標の系列を読み込む.R
```

`50_人口図表用に観測RDSと人口・指標の系列を読み込む.R` と `50_男女別・年齢別の人数と割合の人口ピラミッド作成.R` は基本構造を維持しつつ同梱しています。
