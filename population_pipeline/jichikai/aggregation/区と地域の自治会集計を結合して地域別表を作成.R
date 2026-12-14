# =============================================================================
# 区×地域のフラット表を作る（区情報を同じ行に複製）
#
# 前提:
#   - scripts/自治会/2025年の自治会数・世帯数・法人格を区・地域・地区別に集計.R がプロジェクト内にある
#   - 集計対象CSV: data/自治会/2025/自治会世帯数__2025.csv
#
# 出力:
#   - ward_region_flat（tibble）
#   - 必要ならCSV保存（下の write_csv をON）
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

agg_path <- file.path(.population$code, "jichikai",
                      "aggregation", "自治会数・世帯数・法人格を区・地域・地区別に集計.R")
res <- source(agg_path, local = environment(), encoding = "UTF-8")$value

# ---- 入力（日本語列） --------------------------------------------------------
ward_tbl   <- res$区_集計
region_tbl <- res$区_地域_集計

# ---- フラット表（区情報を同一行に複製） --------------------------------------
# 目的:
#   - 区×地域 の各行に、区側の「地域数」「地域一覧」などを付与する
#   - 地域側の「地区数」「地区名一覧」「自治会数」「自治会名一覧」も併載する
#
# 出力列（日本語）:
#   区, 地域, 区内_地域数, 区内_地域一覧, 地域内_地区数, 地域内_地区名一覧, 地域内_自治会数, 地域内_自治会名一覧

ward_region_flat <- region_tbl %>%
  left_join(
    ward_tbl %>%
      transmute(
        区,
        区内_地域数   = 地域数,
        区内_地域一覧 = 地域一覧
      ),
    by = "区"
  ) %>%
  transmute(
    区,
    地域,
    区内_地域数,
    区内_地域一覧,
    地域内_地区数      = 地区数,
    地域内_地区名一覧  = 地区名一覧,
    地域内_自治会数    = 自治会数,
    地域内_自治会名一覧 = 自治会名一覧
  ) %>%
  arrange(区, 地域)

if (.population$managed_run) {
  save_jichikai_tables(list(区_地域_フラット表 = ward_region_flat), "ward_region")
}
ward_region_flat
