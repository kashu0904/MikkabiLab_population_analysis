# -*- coding: UTF-8 -*-
# toyohashi_projection_ccr_pyramids_2010_2050_fullsystem.R
#
# 豊橋市・日本人人口のみ
# 2010 / 2015 / 2020 / 2025 の単歳男女別人口を入力し、
# 既存36工程のコーホート変化率法 + 既存52工程の図表仕様を
# 豊橋市向けの単独実行スクリプトとして再現する。
#
# 方針:
# - 外国人は一切含めない。
# - 2010→2015, 2015→2020, 2020→2025 の3期間を使用。
# - weighted_recent の重みは既存36工程と同じ 0.2 / 0.3 / 0.5。
# - simple_mean も既存36工程と同様に作る。
# - low = 過去3期間の最小CCR、high = 最大CCR。
# - low/high を分ける通常コーホートは 15〜19→20〜24 から
#   40〜44→45〜49 まで。その他は method 別中位を共通使用。
# - 95歳以上は開放終端階級。
# - 0〜4歳は CWR（子ども女性比）で推計し、男51%・女49%で按分。
# - 2030 / 2035 / 2040 / 2045 / 2050 を5年刻みで反復推計。
#
# 図表:
# - 既存52工程と同じ観測/推計カラー、line / layered_bar。
# - 人口ピラミッドは pyramid::pyramids() を使用。
# - 割合版横軸 0〜5%固定。
# - 実数版横軸は2025年観測値を基準に固定。
# - PDF / SVG / 白背景PNG / 透明PNGを出力。
# - audit/process_manifest.json と plot_export_manifest.csv を出力。
#
# 2010年:
# - ユーザー提示の住民基本台帳男女別人口をコード内にベタ書き。
# - 男 182,783人 / 女 182,348人 / 計 365,131人を stopifnot() で検算。
# - 95〜99歳と100歳以上は入力表の集約区分を維持し、
#   5歳階級化時に95歳以上の開放終端階級へ合算する。
#
# 必要パッケージ:
# install.packages(c(
#   "digest","jsonlite","dplyr","ggplot2","scales",
#   "svglite","pyramid","ggrepel"
# ))

# ============================================================
# 0. 設定
# ============================================================

AREA_NAME <- "豊橋市"
AREA_SLUG <- "toyohashi"
BASE_YYYY_MM <- "2025-04"
PROJECTION_TARGET_YYYY_MM <- c("2030-04", "2035-04", "2040-04", "2045-04", "2050-04")

CCR_PERIODS <- data.frame(
  period_id = c("p1_2010_2015", "p2_2015_2020", "p3_2020_2025"),
  yyyy_mm_from = c("2010-04", "2015-04", "2020-04"),
  yyyy_mm_to   = c("2015-04", "2020-04", "2025-04"),
  recent_weight = c(0.2, 0.3, 0.5),
  stringsAsFactors = FALSE
)

CWR_YEARS <- data.frame(
  cwr_year_id = c("cwr_2015", "cwr_2020", "cwr_2025"),
  yyyy_mm = c("2015-04", "2020-04", "2025-04"),
  recent_weight = c(0.2, 0.3, 0.5),
  stringsAsFactors = FALSE
)

PROJECTION_METHODS <- c("weighted_recent", "simple_mean")
PROJECTION_SCENARIOS <- c("low", "mid", "high")

SCENARIO_SPLIT_AGE5_FROM_MIN <- 15L
SCENARIO_SPLIT_AGE5_FROM_MAX <- 40L

BIRTH_MALE_SHARE <- 0.51
BIRTH_FEMALE_SHARE <- 0.49

OPEN_END_AGE5_MIN <- 95L
OPEN_END_AGE5_LABEL <- "95歳以上"
OPEN_END_AGE5_MIDPOINT <- 97.5


PLOT52_OUTPUT_FORMATS <- c("pdf", "png", "svg")
PLOT52_PNG_BACKGROUNDS <- c("white", "transparent")
PLOT52_PNG_WHITE_SUFFIX <- "_white"
PLOT52_PNG_TRANSPARENT_SUFFIX <- "_transparent"
PLOT52_PNG_DPI <- 300
PLOT52_WIDTH_IN <- 10.0
PLOT52_HEIGHT_IN <- 8.0

PLOT52_OBSERVED_YYYY_MM <- c("2010-04", "2015-04", "2020-04", "2025-04")
PLOT52_PROJECTED_YYYY_MM <- PROJECTION_TARGET_YYYY_MM

# 52工程と同じく、2026は推移図ではなく人口ピラミッドだけに出す。
PLOT52_PYRAMID_OBSERVED_YYYY_MM <- c("2000-04", "2005-04", "2010-04", "2015-04", "2020-04", "2025-04", "2026-09")
PLOT52_PYRAMID_PROJECTED_YYYY_MM <- PROJECTION_TARGET_YYYY_MM
PLOT52_CONNECT_FROM_OBSERVED <- TRUE

PLOT52_OBSERVED_COLOR <- "#444444"
PLOT52_SCENARIO_COLORS <- c(
  high = "#D73027",
  mid  = "#1A9850",
  low  = "#2C7BB6"
)

PLOT52_LAYERED_BAR_EQUAL_WIDTH <- TRUE
PLOT52_LAYERED_BAR_USE_ALPHA <- FALSE
PLOT52_BAR_ALPHA <- c(high = 0.28, mid = 0.45, low = 0.62)
PLOT52_BAR_WIDTH <- c(high = 0.82, mid = 0.62, low = 0.42)
PLOT52_BAR_WIDTH_EQUAL <- 0.62

PLOT52_VALUE_LABEL_MODE <- "fixed"
PLOT52_VALUE_LABEL_FIXED_Y_RATIO <- 1.075
PLOT52_VALUE_LABEL_SIZE <- 2.7
PLOT52_VALUE_LABEL_ANGLE <- 45
PLOT52_VALUE_LABEL_HJUST <- 0
PLOT52_VALUE_LABEL_VJUST <- 0
PLOT52_VALUE_LABEL_CHECK_OVERLAP <- FALSE
PLOT52_VALUE_LABEL_PROJECTED_SCENARIO <- "mid"

PLOT52_PYRAMID_PERCENT_X_LIMIT <- 5
PLOT52_PYRAMID_COUNT_AXIS_BASE_YYYY_MM <- "2025-04"
PLOT52_PYRAMID_VALUE_MODES <- c("percent", "count")

TARGET_METRICS <- c(
  "total_population",
  "age_0_4_population",
  "age_0_14_population",
  "age_15_64_population",
  "age_65_plus_population",
  "age_75_plus_population",
  "age_85_plus_population",
  "age_95_plus_population",
  "child_rate",
  "working_age_rate",
  "aging_rate",
  "late_stage_elderly_rate",
  "age_85_plus_rate",
  "age_95_plus_rate",
  "dependency_ratio",
  "child_dependency_ratio",
  "old_age_dependency_ratio",
  "average_age"
)

# ============================================================
# 1. パッケージ
# ============================================================

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf(
      "R package '%s' が必要です。install.packages('%s') を実行してください。",
      pkg, pkg
    ), call. = FALSE)
  }
}

for (pkg in c(
  "digest", "jsonlite", "dplyr", "ggplot2", "scales",
  "svglite", "pyramid", "ggrepel"
)) {
  ensure_package(pkg)
}

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

# ============================================================
# 2. パス・共通関数
# ============================================================



SCRIPT_PATH <- .population$script
SCRIPT_DIR <- if (!is.na(SCRIPT_PATH)) dirname(SCRIPT_PATH) else getwd()


POP50_EXPORT_FILE <- file.path(.population$figure_code, "lib", "50_人口図表の保存形式・出力パス・実行ログ処理.R")
POP50_DESIGN_FILE <- file.path(.population$figure_code, "lib", "50_人口図表の配色・文字・レイアウト設定.R")
POP50_PYRAMID_FILE <- file.path(.population$figure_code, "lib", "50_男女別・年齢別の人数と割合の人口ピラミッド作成.R")

# デザインを「コピー」せず、ユーザー添付テンプレートそのものを直接使用する。
source(POP50_EXPORT_FILE, local = environment(), encoding = "UTF-8")
source(POP50_DESIGN_FILE, local = environment(), encoding = "UTF-8")
source(POP50_PYRAMID_FILE, local = environment(), encoding = "UTF-8")

# ピラミッド設定は添付テンプレートをそのまま複製して使用。
PYRAMID_CFG <- POP50_CFG_V1

# ユーザー指定による唯一の表記変更:
# テンプレート側の Male / Female / Age (years) を日本語表記にする。
PYRAMID_CFG$pyramid$llab <- "男"
PYRAMID_CFG$pyramid$rlab <- "女"
PYRAMID_CFG$pyramid$clab <- "年齢（歳）"

# Windowsのbase graphics deviceでは、family="Meiryo" を指定するだけでは
# windowsFonts() に未登録の場合に警告が出る。
# テンプレートのフォント指定そのものは変えず、Meiryoという同一family名を登録する。
if (.Platform$OS.type == "windows") {
  try(
    grDevices::windowsFonts(
      Meiryo = grDevices::windowsFont("Meiryo")
    ),
    silent = TRUE
  )
}

# その他の色・フォント・余白・サイズ・線幅・年齢階級は変更しない。

RUN_ID <- .population$run_id(format(Sys.time(), "%Y%m%d_%H%M%S"))
RUN_ROOT <- file.path(
  .population$figure_path("52_projection_plots_toyohashi"),
  RUN_ID
)

mkdir_p <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

norm_path <- function(path) {
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

sha256_file <- function(path) {
  if (!file.exists(path)) return(NA_character_)
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

write_csv_utf8 <- function(df, path) {
  mkdir_p(dirname(path))
  write.csv(
    df,
    path,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

write_json_pretty <- function(x, path) {
  mkdir_p(dirname(path))
  jsonlite::write_json(
    x,
    path,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null"
  )
}

safe_ascii <- function(x) {
  x <- as.character(x)
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

for (p in c(
  RUN_ROOT,
  file.path(RUN_ROOT, "csv"),
  file.path(RUN_ROOT, "audit"),
  file.path(RUN_ROOT, "input_cache"),
  file.path(RUN_ROOT, "plots")
)) {
  mkdir_p(p)
}

# ============================================================
# 3. 2010 / 2015 / 2020 / 2025 日本人単歳人口
# ============================================================

TEXT_2000 <- "
0 2010 1885
1 2074 2027
2 2081 1932
3 2078 1935
4 2048 2019
5 2014 1908
6 1959 1872
7 1940 1865
8 1941 1853
9 1984 1783
10 1983 1912
11 2065 1966
12 2081 2044
13 2097 2010
14 2362 2048
15 2208 2191
16 2352 2211
17 2248 2224
18 2368 2167
19 2406 2301
20 2409 2466
21 2765 2481
22 2856 2606
23 2795 2705
24 2935 2740
25 3059 2881
26 3304 3003
27 3300 2943
28 3252 2966
29 3020 2843
30 2873 2706
31 2911 2725
32 2894 2720
33 2395 2132
34 2596 2432
35 2600 2618
36 2513 2412
37 2511 2353
38 2408 2304
39 2373 2145
40 2376 2420
41 2425 2252
42 2286 2160
43 2338 2205
44 2300 2266
45 2317 2264
46 2400 2291
47 2544 2536
48 2633 2651
49 2916 2879
50 3396 3270
51 3484 3297
52 3423 3402
53 2780 2571
54 1974 1924
55 2437 2475
56 2592 2655
57 2451 2486
58 2572 2485
59 2342 2299
60 2093 2080
61 1830 1853
62 2071 2104
63 2001 2073
64 1951 2009
65 1834 1988
66 1691 1888
67 1709 1887
68 1663 1798
69 1596 1692
70 1443 1662
71 1416 1622
72 1234 1535
73 1336 1496
74 1143 1466
75 973 1363
76 832 1228
77 669 1203
78 542 1169
79 589 1097
80 527 966
81 453 828
82 445 821
83 417 726
84 376 689
85 311 612
86 292 643
87 221 493
88 218 443
89 154 366
90 135 300
91 110 233
92 72 216
93 50 126
94 26 105
95 60 244
100 2 22
"

TEXT_2005 <- "
0 1865 1749
1 1926 1843
2 2042 1877
3 2030 1927
4 2028 1993
5 2067 1970
6 2063 2006
7 2112 1942
8 2112 1921
9 2069 2022
10 2020 1906
11 1938 1872
12 1935 1865
13 1950 1845
14 2012 1785
15 1983 1930
16 2097 1980
17 2079 2090
18 2099 2082
19 2441 2139
20 2306 2352
21 2691 2368
22 2546 2406
23 2661 2312
24 2542 2423
25 2550 2502
26 2669 2625
27 2781 2718
28 2784 2716
29 3034 2770
30 3202 2964
31 3390 3068
32 3411 3019
33 3325 2979
34 3122 2878
35 2938 2700
36 3002 2740
37 2924 2693
38 2414 2166
39 2613 2457
40 2649 2624
41 2488 2426
42 2526 2353
43 2392 2320
44 2376 2158
45 2347 2413
46 2439 2273
47 2241 2149
48 2322 2199
49 2303 2257
50 2316 2242
51 2392 2255
52 2498 2530
53 2603 2629
54 2849 2839
55 3328 3245
56 3356 3278
57 3329 3364
58 2708 2513
59 1912 1901
60 2351 2439
61 2491 2601
62 2329 2417
63 2464 2429
64 2235 2252
65 1991 2055
66 1719 1791
67 1935 2056
68 1896 2014
69 1803 1957
70 1680 1928
71 1520 1814
72 1542 1809
73 1481 1695
74 1410 1577
75 1255 1553
76 1180 1529
77 1037 1406
78 1099 1370
79 901 1328
80 763 1211
81 641 1088
82 502 1030
83 370 970
84 412 892
85 355 751
86 285 649
87 276 604
88 237 516
89 212 498
90 168 405
91 139 403
92 81 281
93 84 215
94 49 182
95 89 368
100 9 50
"

TEXT_2010 <- "
0 1707 1739
1 1765 1695
2 1866 1644
3 1752 1665
4 1685 1658
5 1837 1721
6 1824 1776
7 1894 1785
8 1918 1823
9 1890 1865
10 1935 1890
11 1968 1899
12 1963 1853
13 2018 1833
14 1943 1902
15 1909 1824
16 1883 1785
17 1880 1819
18 1817 1775
19 1975 1732
20 2001 1819
21 2236 1875
22 2215 1915
23 2264 1837
24 2239 1883
25 2204 2098
26 2304 2067
27 2225 2086
28 2344 2003
29 2361 2061
30 2411 2203
31 2563 2270
32 2586 2404
33 2602 2469
34 2882 2525
35 3021 2742
36 3265 2817
37 3233 2815
38 3172 2782
39 2937 2637
40 2773 2540
41 2805 2545
42 2724 2544
43 2233 1997
44 2429 2300
45 2472 2448
46 2379 2265
47 2353 2168
48 2230 2151
49 2250 2042
50 2227 2269
51 2344 2195
52 2157 2049
53 2189 2105
54 2182 2152
55 2209 2136
56 2306 2173
57 2394 2402
58 2455 2543
59 2706 2730
60 3175 3157
61 3199 3185
62 3156 3244
63 2569 2421
64 1779 1818
65 2196 2356
66 2322 2515
67 2157 2313
68 2321 2344
69 2064 2143
70 1841 1961
71 1569 1712
72 1739 1960
73 1704 1915
74 1644 1841
75 1468 1783
76 1315 1682
77 1310 1696
78 1216 1548
79 1158 1428
80 973 1402
81 914 1341
82 809 1215
83 818 1181
84 625 1093
85 514 978
86 423 826
87 340 780
88 204 683
89 231 610
90 178 516
91 131 411
92 113 334
93 87 279
94 69 257
95 128 589
100 13 86
"

TEXT_2015 <- "
0 1575 1466
1 1669 1589
2 1686 1614
3 1727 1686
4 1770 1553
5 1722 1739
6 1724 1685
7 1827 1629
8 1739 1639
9 1659 1626
10 1813 1720
11 1798 1741
12 1885 1781
13 1909 1806
14 1898 1861
15 1944 1874
16 1952 1881
17 1950 1847
18 1998 1846
19 1948 1872
20 1939 1797
21 2117 1756
22 2092 1750
23 2057 1718
24 1979 1625
25 1938 1733
26 1989 1759
27 2055 1870
28 2059 1813
29 2225 1900
30 2192 2064
31 2315 2025
32 2242 2088
33 2429 1938
34 2447 2106
35 2467 2190
36 2552 2253
37 2576 2400
38 2571 2421
39 2878 2507
40 3037 2714
41 3249 2809
42 3171 2835
43 3137 2761
44 2960 2606
45 2742 2494
46 2797 2542
47 2725 2515
48 2255 1992
49 2422 2274
50 2447 2433
51 2368 2246
52 2308 2138
53 2194 2152
54 2213 2017
55 2199 2254
56 2293 2160
57 2112 2015
58 2159 2084
59 2149 2117
60 2152 2082
61 2224 2131
62 2309 2345
63 2376 2486
64 2545 2678
65 3051 3056
66 3032 3110
67 3016 3158
68 2421 2372
69 1672 1768
70 2056 2268
71 2143 2432
72 1990 2232
73 2124 2268
74 1861 2048
75 1663 1862
76 1391 1596
77 1510 1846
78 1456 1760
79 1368 1699
80 1176 1620
81 1045 1497
82 981 1487
83 916 1342
84 805 1204
85 670 1136
86 602 1087
87 499 917
88 498 887
89 343 779
90 256 664
91 169 520
92 148 458
93 84 357
94 103 304
95 61 248
96 34 186
97 23 117
98 20 97
99 15 79
100 6 45
101 2 38
102 1 16
103 1 13
104 1 6
105 0 2
106 0 3
107 0 1
"

TEXT_2020 <- "
0 1315 1254
1 1397 1336
2 1383 1432
3 1510 1441
4 1568 1518
5 1595 1493
6 1633 1559
7 1640 1625
8 1719 1654
9 1745 1545
10 1722 1703
11 1705 1672
12 1827 1641
13 1747 1645
14 1669 1616
15 1814 1695
16 1782 1756
17 1885 1771
18 1875 1774
19 1913 1781
20 1944 1796
21 2106 1822
22 2062 1696
23 2060 1697
24 1883 1704
25 1834 1638
26 1761 1578
27 1831 1645
28 1780 1583
29 1886 1526
30 1849 1697
31 1970 1718
32 1973 1776
33 1971 1755
34 2163 1854
35 2149 2009
36 2238 1980
37 2268 2021
38 2340 1938
39 2415 2107
40 2463 2149
41 2471 2239
42 2580 2419
43 2546 2393
44 2848 2463
45 3009 2709
46 3218 2780
47 3147 2795
48 3128 2719
49 2912 2608
50 2698 2455
51 2753 2517
52 2702 2460
53 2227 1982
54 2395 2263
55 2391 2384
56 2346 2213
57 2268 2107
58 2152 2116
59 2170 1962
60 2112 2204
61 2195 2116
62 2059 1977
63 2058 2050
64 2058 2093
65 2062 2054
66 2077 2080
67 2152 2276
68 2228 2419
69 2372 2630
70 2857 2981
71 2814 2993
72 2787 3039
73 2185 2291
74 1518 1690
75 1838 2165
76 1875 2314
77 1750 2100
78 1808 2136
79 1566 1900
80 1404 1698
81 1129 1441
82 1200 1652
83 1139 1526
84 998 1427
85 842 1368
86 724 1245
87 629 1141
88 579 1018
89 455 843
90 367 766
91 285 682
92 199 553
93 175 501
94 126 403
95 83 317
96 41 211
97 45 175
98 16 108
99 15 77
100 9 65
101 4 38
102 1 25
103 3 22
104 0 11
105 0 10
106 0 4
107 0 0
108 0 1
"

TEXT_2025 <- "
0 973 891
1 1050 1010
2 1168 1094
3 1216 1154
4 1237 1186
5 1286 1300
6 1371 1350
7 1361 1405
8 1511 1412
9 1561 1504
10 1592 1480
11 1633 1558
12 1646 1611
13 1724 1647
14 1754 1545
15 1714 1704
16 1717 1664
17 1806 1628
18 1666 1627
19 1590 1553
20 1723 1583
21 1882 1671
22 1913 1552
23 1943 1620
24 1786 1593
25 1746 1584
26 1715 1538
27 1707 1503
28 1735 1517
29 1725 1597
30 1726 1536
31 1680 1445
32 1756 1596
33 1747 1547
34 1790 1467
35 1776 1642
36 1888 1691
37 1954 1768
38 1983 1760
39 2134 1868
40 2098 1989
41 2259 1994
42 2231 2010
43 2307 1922
44 2380 2095
45 2435 2140
46 2442 2246
47 2547 2405
48 2506 2378
49 2802 2475
50 2990 2695
51 3181 2756
52 3116 2741
53 3084 2694
54 2826 2563
55 2671 2414
56 2703 2475
57 2652 2434
58 2157 1953
59 2331 2252
60 2328 2353
61 2266 2184
62 2199 2051
63 2076 2072
64 2083 1942
65 2010 2147
66 2098 2064
67 1951 1933
68 1953 2006
69 1939 2034
70 1935 1998
71 1899 2016
72 1984 2201
73 2058 2337
74 2156 2514
75 2537 2836
76 2470 2847
77 2403 2861
78 1889 2132
79 1251 1541
80 1499 1964
81 1538 2092
82 1379 1882
83 1367 1878
84 1131 1654
85 997 1423
86 764 1164
87 785 1306
88 691 1164
89 597 1028
90 420 948
91 356 795
92 239 685
93 221 577
94 146 442
95 109 329
96 68 271
97 57 191
98 35 157
99 27 117
100 13 82
101 3 46
102 7 31
103 0 17
104 1 6
105 0 5
106 0 2
107 0 2
108 0 4
"



TEXT_2026_AGE5 <- "
0 5779 5565
5 7265 7086
10 8678 8298
15 9144 8772
20 10318 8695
25 10264 8790
30 10050 8839
35 10563 9331
40 11938 10763
45 13040 12123
50 15760 14116
55 13481 12422
60 11503 11315
65 10177 10269
70 9764 10651
75 11161 13125
80 6660 9173
85 3987 6370
90 1532 3564
95 336 1312
"

fw_to_hw <- function(x) {
  chartr("０１２３４５６７８９", "0123456789", x)
}

parse_age1_text <- function(txt, yyyy_mm) {
  lines <- unlist(strsplit(txt, "\n", fixed = TRUE))
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  lines <- fw_to_hw(lines)
  lines <- lines[!grepl("合", lines, fixed = TRUE)]

  get_nums <- function(line) {
    m <- gregexpr("[0-9]+", line, perl = TRUE)
    regmatches(line, m)[[1]]
  }

  nums <- lapply(lines, get_nums)
  nums <- nums[sapply(nums, length) >= 3]

  out <- data.frame(
    yyyy_mm = yyyy_mm,
    age = as.integer(sapply(nums, `[`, 1)),
    male = as.numeric(sapply(nums, `[`, 2)),
    female = as.numeric(sapply(nums, `[`, 3)),
    stringsAsFactors = FALSE
  )

  out$total <- out$male + out$female
  out
}


parse_age5_grouped_text <- function(txt, yyyy_mm) {
  lines <- unlist(strsplit(txt, "\n", fixed = TRUE))
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  lines <- fw_to_hw(lines)

  get_nums <- function(line) {
    m <- gregexpr("[0-9]+", line, perl = TRUE)
    regmatches(line, m)[[1]]
  }

  nums <- lapply(lines, get_nums)
  nums <- nums[sapply(nums, length) >= 3]

  out <- data.frame(
    yyyy_mm = yyyy_mm,
    age5_min = as.integer(sapply(nums, `[`, 1)),
    male = as.numeric(sapply(nums, `[`, 2)),
    female = as.numeric(sapply(nums, `[`, 3)),
    stringsAsFactors = FALSE
  )

  out$total <- out$male + out$female
  out$age5_max <- ifelse(out$age5_min >= 95, NA_integer_, out$age5_min + 4L)
  out$age5_label <- ifelse(
    out$age5_min >= 95,
    OPEN_END_AGE5_LABEL,
    paste0(out$age5_min, "〜", out$age5_min + 4, "歳")
  )
  out$age_midpoint <- ifelse(
    out$age5_min >= 95,
    OPEN_END_AGE5_MIDPOINT,
    out$age5_min + 2.5
  )
  out[order(out$age5_min), , drop = FALSE]
}

# ============================================================
# 4. 2010年データについて
# ============================================================
#
# ユーザー提示表をそのままベタ書きで使用する。
# 0〜94歳は単歳。
# 95〜99歳は入力上 age=95 の行へ集約、
# 100歳以上は入力上 age=100 の行へ集約している。
# 5歳階級化時には両者とも95歳以上の開放終端階級へ合算される。
# したがってCCR/CWR・人口ピラミッド・将来推計には影響しない。
#
# 2010年総計（検算値）:
#   男 182,783人 / 女 182,348人 / 計 365,131人

# ============================================================
# 5. 観測値の統合
# ============================================================

AGE1_2000 <- parse_age1_text(TEXT_2000, "2000-04")
AGE1_2005 <- parse_age1_text(TEXT_2005, "2005-04")
AGE1_2010 <- parse_age1_text(TEXT_2010, "2010-04")
AGE1_2015 <- parse_age1_text(TEXT_2015, "2015-04")
AGE1_2020 <- parse_age1_text(TEXT_2020, "2020-04")
AGE1_2025 <- parse_age1_text(TEXT_2025, "2025-04")

stopifnot(sum(AGE1_2000$male) == 182539)
stopifnot(sum(AGE1_2000$female) == 184168)
stopifnot(sum(AGE1_2005$male) == 188138)
stopifnot(sum(AGE1_2005$female) == 189701)
stopifnot(sum(AGE1_2010$male) == 182783)
stopifnot(sum(AGE1_2010$female) == 182348)
stopifnot(sum(AGE1_2015$male) == 183068)
stopifnot(sum(AGE1_2015$female) == 181633)
stopifnot(sum(AGE1_2020$male) == 179190)
stopifnot(sum(AGE1_2020$female) == 178020)
stopifnot(sum(AGE1_2025$male) == 171538)
stopifnot(sum(AGE1_2025$female) == 171363)

observed_age1 <- dplyr::bind_rows(
  AGE1_2000,
  AGE1_2005,
  AGE1_2010,
  AGE1_2015,
  AGE1_2020,
  AGE1_2025
)

# 外国人はこの時点で存在しない。male/female は日本人のみ。
observed_age1$population_type <- ifelse(
  observed_age1$yyyy_mm %in% c("2000-04", "2005-04"),
  "user_supplied_total_population",
  "japanese_only"
)

write_csv_utf8(
  observed_age1,
  file.path(RUN_ROOT, "csv", "observed_age1_japanese_only.csv")
)

# ============================================================
# 6. 単歳→5歳階級（95歳以上開放）
# ============================================================

make_age5 <- function(df) {
  age5_min <- ifelse(
    df$age >= OPEN_END_AGE5_MIN,
    OPEN_END_AGE5_MIN,
    floor(df$age / 5) * 5
  )

  x <- data.frame(
    yyyy_mm = df$yyyy_mm,
    age5_min = age5_min,
    male = df$male,
    female = df$female,
    stringsAsFactors = FALSE
  )

  out <- x |>
    dplyr::group_by(yyyy_mm, age5_min) |>
    dplyr::summarise(
      male = sum(male, na.rm = TRUE),
      female = sum(female, na.rm = TRUE),
      .groups = "drop"
    )

  dims <- expand.grid(
    yyyy_mm = unique(df$yyyy_mm),
    age5_min = seq(0, 95, by = 5),
    stringsAsFactors = FALSE
  )

  out <- dplyr::left_join(dims, out, by = c("yyyy_mm", "age5_min"))
  out$male[is.na(out$male)] <- 0
  out$female[is.na(out$female)] <- 0
  out$total <- out$male + out$female

  out$age5_max <- ifelse(out$age5_min >= 95, NA_integer_, out$age5_min + 4L)
  out$age5_label <- ifelse(
    out$age5_min >= 95,
    OPEN_END_AGE5_LABEL,
    paste0(out$age5_min, "〜", out$age5_min + 4, "歳")
  )
  out$age_midpoint <- ifelse(
    out$age5_min >= 95,
    OPEN_END_AGE5_MIDPOINT,
    out$age5_min + 2.5
  )

  out[order(out$yyyy_mm, out$age5_min), , drop = FALSE]
}

observed_age5_wide <- make_age5(observed_age1)

AGE5_2026_REFERENCE <- parse_age5_grouped_text(
  TEXT_2026_AGE5,
  "2026-09"
)
# 2000/2005/2010/2015/2020/2025/2026 は観測人口ピラミッド（割合・実数）として出力する。
# 推移図の観測年は従来どおり2010/2015/2020/2025のまま変更しない。

# 観測5歳階級へ2026-09を追加する。
observed_age5_wide <- dplyr::bind_rows(
  observed_age5_wide,
  AGE5_2026_REFERENCE
)

write_csv_utf8(
  AGE5_2026_REFERENCE,
  file.path(RUN_ROOT, "csv", "reference_age5_2026_for_count_axis.csv")
)

make_age5_long <- function(wide_df, source_kind, method = NA_character_, scenario = NA_character_) {
  sex_rows <- lapply(c("male", "female", "total"), function(sex_name) {
    data.frame(
      source_kind = source_kind,
      yyyy_mm = wide_df$yyyy_mm,
      year = as.integer(substr(wide_df$yyyy_mm, 1, 4)),
      method = method,
      scenario = scenario,
      area_name = AREA_NAME,
      export_district_name = AREA_NAME,
      area_role = "district_total",
      sex = sex_name,
      age5_min = wide_df$age5_min,
      age5_max = wide_df$age5_max,
      age5_label = wide_df$age5_label,
      age_midpoint = wide_df$age_midpoint,
      population = wide_df[[sex_name]],
      population_type = ifelse(
        wide_df$yyyy_mm %in% c("2000-04", "2005-04"),
        "user_supplied_total_population",
        "japanese_only"
      ),
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(sex_rows)
}

observed_age5 <- make_age5_long(
  observed_age5_wide,
  source_kind = "observed"
)

write_csv_utf8(
  observed_age5,
  file.path(RUN_ROOT, "csv", "observed_age5_japanese_only.csv")
)

# ============================================================
# 7. CCR 過去3期間
# ============================================================

get_age5_value <- function(df, yyyy_mm, age5_min, sex) {
  v <- df[
    df$yyyy_mm == yyyy_mm &
      df$age5_min == age5_min,
    sex
  ]
  if (length(v) == 0) 0 else as.numeric(v[1])
}

ccr_rows <- list()
ccr_i <- 1L

for (p in seq_len(nrow(CCR_PERIODS))) {
  yf <- CCR_PERIODS$yyyy_mm_from[p]
  yt <- CCR_PERIODS$yyyy_mm_to[p]
  rw <- CCR_PERIODS$recent_weight[p]

  for (sex in c("male", "female")) {

    # 通常 0〜85 -> 5〜90
    for (a in seq(0, 85, by = 5)) {
      pop_from <- get_age5_value(observed_age5_wide, yf, a, sex)
      pop_to <- get_age5_value(observed_age5_wide, yt, a + 5, sex)

      ccr <- if (pop_from > 0) {
        pop_to / pop_from
      } else if (pop_from == 0 && pop_to == 0) {
        0
      } else {
        NA_real_
      }

      ccr_rows[[ccr_i]] <- data.frame(
        period_id = CCR_PERIODS$period_id[p],
        yyyy_mm_from = yf,
        yyyy_mm_to = yt,
        recent_weight = rw,
        sex = sex,
        ccr_kind = "normal",
        age5_from_min = a,
        age5_to_min = a + 5,
        pop_from = pop_from,
        pop_to = pop_to,
        ccr = ccr,
        stringsAsFactors = FALSE
      )
      ccr_i <- ccr_i + 1L
    }

    # 90 + 95 -> 95 の開放終端処理
    pop_from_terminal <-
      get_age5_value(observed_age5_wide, yf, 90, sex) +
      get_age5_value(observed_age5_wide, yf, 95, sex)

    pop_to_terminal <- get_age5_value(observed_age5_wide, yt, 95, sex)

    ccr_terminal <- if (pop_from_terminal > 0) {
      pop_to_terminal / pop_from_terminal
    } else if (pop_from_terminal == 0 && pop_to_terminal == 0) {
      0
    } else {
      NA_real_
    }

    ccr_rows[[ccr_i]] <- data.frame(
      period_id = CCR_PERIODS$period_id[p],
      yyyy_mm_from = yf,
      yyyy_mm_to = yt,
      recent_weight = rw,
      sex = sex,
      ccr_kind = "terminal_95_plus",
      age5_from_min = 90,
      age5_to_min = 95,
      pop_from = pop_from_terminal,
      pop_to = pop_to_terminal,
      ccr = ccr_terminal,
      stringsAsFactors = FALSE
    )
    ccr_i <- ccr_i + 1L
  }
}

projection_ccr_periods <- dplyr::bind_rows(ccr_rows)

write_csv_utf8(
  projection_ccr_periods,
  file.path(RUN_ROOT, "csv", "projection_ccr_periods.csv")
)

projection_ccr_scenarios <- projection_ccr_periods |>
  dplyr::group_by(
    sex,
    ccr_kind,
    age5_from_min,
    age5_to_min
  ) |>
  dplyr::summarise(
    low_ccr = min(ccr, na.rm = TRUE),
    high_ccr = max(ccr, na.rm = TRUE),
    simple_mid_ccr = mean(ccr, na.rm = TRUE),
    weighted_mid_ccr =
      sum(ccr * recent_weight, na.rm = TRUE) /
      sum(recent_weight[!is.na(ccr)], na.rm = TRUE),
    valid_period_count = sum(!is.na(ccr)),
    .groups = "drop"
  )

write_csv_utf8(
  projection_ccr_scenarios,
  file.path(RUN_ROOT, "csv", "projection_ccr_scenarios.csv")
)

# ============================================================
# 8. CWR 2015 / 2020 / 2025
# ============================================================

cwr_rows <- lapply(seq_len(nrow(CWR_YEARS)), function(i) {
  ym <- CWR_YEARS$yyyy_mm[i]

  one <- observed_age5_wide[
    observed_age5_wide$yyyy_mm == ym,
    ,
    drop = FALSE
  ]

  child_total <- one$total[one$age5_min == 0]
  female_1549 <- sum(
    one$female[
      one$age5_min >= 15 &
        one$age5_min <= 45
    ]
  )

  cwr <- if (female_1549 > 0) {
    child_total / female_1549
  } else if (female_1549 == 0 && child_total == 0) {
    0
  } else {
    NA_real_
  }

  data.frame(
    cwr_year_id = CWR_YEARS$cwr_year_id[i],
    yyyy_mm = ym,
    recent_weight = CWR_YEARS$recent_weight[i],
    age_0_4_total_population = child_total,
    female_15_49_population = female_1549,
    cwr = cwr,
    stringsAsFactors = FALSE
  )
})

projection_cwr_periods <- dplyr::bind_rows(cwr_rows)

write_csv_utf8(
  projection_cwr_periods,
  file.path(RUN_ROOT, "csv", "projection_cwr_periods.csv")
)

projection_cwr_scenarios <- data.frame(
  low_cwr = min(projection_cwr_periods$cwr, na.rm = TRUE),
  high_cwr = max(projection_cwr_periods$cwr, na.rm = TRUE),
  simple_mid_cwr = mean(projection_cwr_periods$cwr, na.rm = TRUE),
  weighted_mid_cwr =
    sum(
      projection_cwr_periods$cwr *
        projection_cwr_periods$recent_weight,
      na.rm = TRUE
    ) /
    sum(
      projection_cwr_periods$recent_weight[
        !is.na(projection_cwr_periods$cwr)
      ],
      na.rm = TRUE
    ),
  valid_year_count = sum(!is.na(projection_cwr_periods$cwr)),
  stringsAsFactors = FALSE
)

write_csv_utf8(
  projection_cwr_scenarios,
  file.path(RUN_ROOT, "csv", "projection_cwr_scenarios.csv")
)

# ============================================================
# 9. CCR/CWR 参照
# ============================================================

lookup_ccr <- function(method, scenario, sex, ccr_kind, age5_from_min) {
  row <- projection_ccr_scenarios[
    projection_ccr_scenarios$sex == sex &
      projection_ccr_scenarios$ccr_kind == ccr_kind &
      projection_ccr_scenarios$age5_from_min == age5_from_min,
    ,
    drop = FALSE
  ]

  if (nrow(row) == 0) return(0)

  scenario_split_enabled <-
    identical(ccr_kind, "normal") &&
    age5_from_min >= SCENARIO_SPLIT_AGE5_FROM_MIN &&
    age5_from_min <= SCENARIO_SPLIT_AGE5_FROM_MAX

  if (scenario_split_enabled && scenario == "low") {
    return(row$low_ccr[1])
  }

  if (scenario_split_enabled && scenario == "high") {
    return(row$high_ccr[1])
  }

  if (method == "weighted_recent") {
    return(row$weighted_mid_ccr[1])
  }

  row$simple_mid_ccr[1]
}

lookup_cwr <- function(method, scenario) {
  if (scenario == "low") return(projection_cwr_scenarios$low_cwr[1])
  if (scenario == "high") return(projection_cwr_scenarios$high_cwr[1])

  if (method == "weighted_recent") {
    return(projection_cwr_scenarios$weighted_mid_cwr[1])
  }

  projection_cwr_scenarios$simple_mid_cwr[1]
}

# ============================================================
# 10. 1期先推計
# ============================================================

project_one_step <- function(current_wide, method, scenario, target_yyyy_mm) {
  next_wide <- data.frame(
    yyyy_mm = target_yyyy_mm,
    age5_min = seq(0, 95, by = 5),
    male = 0,
    female = 0,
    stringsAsFactors = FALSE
  )

  for (sex in c("male", "female")) {

    # 通常コーホート
    for (a in seq(0, 85, by = 5)) {
      pop_from <- current_wide[
        current_wide$age5_min == a,
        sex
      ]

      ccr <- lookup_ccr(
        method = method,
        scenario = scenario,
        sex = sex,
        ccr_kind = "normal",
        age5_from_min = a
      )

      next_wide[
        next_wide$age5_min == a + 5,
        sex
      ] <- pop_from * ccr
    }

    # 95歳以上
    terminal_from <- sum(
      current_wide[
        current_wide$age5_min %in% c(90, 95),
        sex
      ]
    )

    terminal_ccr <- lookup_ccr(
      method = method,
      scenario = scenario,
      sex = sex,
      ccr_kind = "terminal_95_plus",
      age5_from_min = 90
    )

    next_wide[
      next_wide$age5_min == 95,
      sex
    ] <- terminal_from * terminal_ccr
  }

  # 0〜4歳 CWR
  female_1549 <- sum(
    next_wide$female[
      next_wide$age5_min >= 15 &
        next_wide$age5_min <= 45
    ]
  )

  cwr <- lookup_cwr(method, scenario)
  age_0_4_total_population <- female_1549 * cwr

  next_wide$male[next_wide$age5_min == 0] <-
    age_0_4_total_population * BIRTH_MALE_SHARE

  next_wide$female[next_wide$age5_min == 0] <-
    age_0_4_total_population * BIRTH_FEMALE_SHARE

  next_wide$total <- next_wide$male + next_wide$female
  next_wide$age5_max <- ifelse(
    next_wide$age5_min >= 95,
    NA_integer_,
    next_wide$age5_min + 4L
  )
  next_wide$age5_label <- ifelse(
    next_wide$age5_min >= 95,
    OPEN_END_AGE5_LABEL,
    paste0(next_wide$age5_min, "〜", next_wide$age5_min + 4, "歳")
  )
  next_wide$age_midpoint <- ifelse(
    next_wide$age5_min >= 95,
    OPEN_END_AGE5_MIDPOINT,
    next_wide$age5_min + 2.5
  )

  next_wide
}

# ============================================================
# 11. 2030〜2050 全method/scenario
# ============================================================

base_wide <- observed_age5_wide[
  observed_age5_wide$yyyy_mm == BASE_YYYY_MM,
  ,
  drop = FALSE
]

projected_wide_store <- list()
projected_long_rows <- list()
pl_i <- 1L

for (method in PROJECTION_METHODS) {
  for (scenario in PROJECTION_SCENARIOS) {

    current <- base_wide
    key <- paste(method, scenario, sep = "__")
    projected_wide_store[[key]] <- list()

    for (target_ym in PROJECTION_TARGET_YYYY_MM) {

      current <- project_one_step(
        current_wide = current,
        method = method,
        scenario = scenario,
        target_yyyy_mm = target_ym
      )

      projected_wide_store[[key]][[target_ym]] <- current

      projected_long_rows[[pl_i]] <- make_age5_long(
        current,
        source_kind = "projected",
        method = method,
        scenario = scenario
      )
      pl_i <- pl_i + 1L
    }
  }
}

projected_age5 <- dplyr::bind_rows(projected_long_rows)

write_csv_utf8(
  projected_age5,
  file.path(RUN_ROOT, "csv", "projected_age5_japanese_only.csv")
)

# ============================================================
# 12. 指標
# ============================================================

calc_exact_observed_average_age <- function(yyyy_mm) {
  # 2010年は元表が95〜99歳・100歳以上で集約されているため、
  # 既存システムの95歳以上代表値97.5歳を用いる5歳階級近似とする。
  # 2026-09 も5歳階級表のみが与えられているため、同様に5歳階級中点近似とする。
  if (as.character(yyyy_mm) %in% c("2000-04", "2005-04", "2010-04", "2026-09")) {
    one5 <- observed_age5_wide[
      observed_age5_wide$yyyy_mm == yyyy_mm,
      ,
      drop = FALSE
    ]
    total5 <- sum(one5$total, na.rm = TRUE)
    if (total5 <= 0) return(NA_real_)
    return(
      sum(one5$age_midpoint * one5$total, na.rm = TRUE) / total5
    )
  }

  one <- observed_age1[
    observed_age1$yyyy_mm == yyyy_mm,
    ,
    drop = FALSE
  ]

  total <- sum(one$total, na.rm = TRUE)
  if (total <= 0) return(NA_real_)

  sum(one$age * one$total, na.rm = TRUE) / total
}

calc_indicators_wide <- function(
  wide_df,
  source_kind,
  method = NA_character_,
  scenario = NA_character_
) {
  total_population <- sum(wide_df$total)
  age_0_4_population <- sum(wide_df$total[wide_df$age5_min == 0])
  age_0_14_population <- sum(wide_df$total[wide_df$age5_min %in% c(0, 5, 10)])
  age_15_64_population <- sum(wide_df$total[wide_df$age5_min >= 15 & wide_df$age5_min <= 60])
  age_65_plus_population <- sum(wide_df$total[wide_df$age5_min >= 65])
  age_75_plus_population <- sum(wide_df$total[wide_df$age5_min >= 75])
  age_85_plus_population <- sum(wide_df$total[wide_df$age5_min >= 85])
  age_95_plus_population <- sum(wide_df$total[wide_df$age5_min >= 95])

  average_age <- if (source_kind == "observed") {
    calc_exact_observed_average_age(unique(wide_df$yyyy_mm)[1])
  } else if (total_population > 0) {
    sum(wide_df$total * wide_df$age_midpoint) / total_population
  } else {
    NA_real_
  }

  data.frame(
    yyyy_mm = unique(wide_df$yyyy_mm)[1],
    year = as.integer(substr(unique(wide_df$yyyy_mm)[1], 1, 4)),
    export_district_name = AREA_NAME,
    source_kind = source_kind,
    method = method,
    scenario = scenario,
    total_population = total_population,
    age_0_4_population = age_0_4_population,
    age_0_14_population = age_0_14_population,
    age_15_64_population = age_15_64_population,
    age_65_plus_population = age_65_plus_population,
    age_75_plus_population = age_75_plus_population,
    age_85_plus_population = age_85_plus_population,
    age_95_plus_population = age_95_plus_population,
    child_rate = if (total_population > 0) age_0_14_population / total_population * 100 else NA_real_,
    working_age_rate = if (total_population > 0) age_15_64_population / total_population * 100 else NA_real_,
    aging_rate = if (total_population > 0) age_65_plus_population / total_population * 100 else NA_real_,
    late_stage_elderly_rate = if (total_population > 0) age_75_plus_population / total_population * 100 else NA_real_,
    age_85_plus_rate = if (total_population > 0) age_85_plus_population / total_population * 100 else NA_real_,
    age_95_plus_rate = if (total_population > 0) age_95_plus_population / total_population * 100 else NA_real_,
    dependency_ratio = if (age_15_64_population > 0) (age_0_14_population + age_65_plus_population) / age_15_64_population * 100 else NA_real_,
    child_dependency_ratio = if (age_15_64_population > 0) age_0_14_population / age_15_64_population * 100 else NA_real_,
    old_age_dependency_ratio = if (age_15_64_population > 0) age_65_plus_population / age_15_64_population * 100 else NA_real_,
    average_age = average_age,
    average_age_method = ifelse(
      source_kind == "observed",
      ifelse(
        unique(wide_df$yyyy_mm)[1] %in% c("2000-04", "2005-04", "2010-04", "2026-09"),
        paste0("observed_age5_midpoint_", gsub("-", "_", unique(wide_df$yyyy_mm)[1]), "_grouped"),
        "observed_single_age_exact"
      ),
      "projection_age5_midpoint"
    ),
    population_type = "japanese_only",
    stringsAsFactors = FALSE
  )
}

obs_indicator_rows <- lapply(PLOT52_OBSERVED_YYYY_MM, function(ym) {
  one <- observed_age5_wide[
    observed_age5_wide$yyyy_mm == ym,
    ,
    drop = FALSE
  ]
  calc_indicators_wide(one, "observed")
})

observed_indicators <- dplyr::bind_rows(obs_indicator_rows)

proj_indicator_rows <- list()
pi_i <- 1L

for (method in PROJECTION_METHODS) {
  for (scenario in PROJECTION_SCENARIOS) {
    key <- paste(method, scenario, sep = "__")

    for (ym in PROJECTION_TARGET_YYYY_MM) {
      proj_indicator_rows[[pi_i]] <- calc_indicators_wide(
        projected_wide_store[[key]][[ym]],
        source_kind = "projected",
        method = method,
        scenario = scenario
      )
      pi_i <- pi_i + 1L
    }
  }
}

projected_indicators <- dplyr::bind_rows(proj_indicator_rows)

write_csv_utf8(
  observed_indicators,
  file.path(RUN_ROOT, "csv", "observed_indicators_for_plot.csv")
)

write_csv_utf8(
  projected_indicators,
  file.path(RUN_ROOT, "csv", "projected_indicators_for_plot.csv")
)

# ============================================================
# 13. 52工程準拠 ラベル・テーマ
# ============================================================

method_label <- function(x) {
  dplyr::case_when(
    x == "weighted_recent" ~ "直近重視平均",
    x == "simple_mean" ~ "単純平均",
    TRUE ~ x
  )
}

scenario_label <- function(x) {
  dplyr::case_when(
    x == "high" ~ "高位推計",
    x == "mid"  ~ "中位推計",
    x == "low"  ~ "低位推計",
    TRUE ~ x
  )
}

metric_specs <- function() {
  list(
    total_population = list(label = "総人口", title_suffix = "総人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_0_4_population = list(label = "0〜4歳人口", title_suffix = "0〜4歳人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_0_14_population = list(label = "0〜14歳人口", title_suffix = "0〜14歳人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_15_64_population = list(label = "15〜64歳人口", title_suffix = "15〜64歳人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_65_plus_population = list(label = "65歳以上人口", title_suffix = "65歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_75_plus_population = list(label = "75歳以上人口", title_suffix = "75歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_85_plus_population = list(label = "85歳以上人口", title_suffix = "85歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    age_95_plus_population = list(label = "95歳以上人口", title_suffix = "95歳以上人口の推移と将来推計", formatter = scales::label_comma(accuracy = 1), digits = 0, is_percent = FALSE, is_count = TRUE),
    child_rate = list(label = "年少人口割合", title_suffix = "年少人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    working_age_rate = list(label = "生産年齢人口割合", title_suffix = "生産年齢人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    aging_rate = list(label = "高齢化率", title_suffix = "高齢化率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    late_stage_elderly_rate = list(label = "後期高齢化率", title_suffix = "後期高齢化率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    age_85_plus_rate = list(label = "85歳以上人口割合", title_suffix = "85歳以上人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    age_95_plus_rate = list(label = "95歳以上人口割合", title_suffix = "95歳以上人口割合の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    dependency_ratio = list(label = "従属人口比率", title_suffix = "従属人口比率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    child_dependency_ratio = list(label = "年少人口従属比率", title_suffix = "年少人口従属比率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    old_age_dependency_ratio = list(label = "老年人口従属比率", title_suffix = "老年人口従属比率の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = TRUE, is_count = FALSE),
    average_age = list(label = "平均年齢", title_suffix = "平均年齢の推移と将来推計", formatter = scales::label_number(accuracy = 0.1), digits = 1, is_percent = FALSE, is_count = FALSE)
  )
}

plot52_theme <- function() {
  ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = "#CCCCCC"),
    panel.grid.major = ggplot2::element_line(linewidth = 0.20, colour = "white"),
    panel.grid.minor = ggplot2::element_line(linewidth = 0.13, colour = "white"),
    plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
    plot.margin = ggplot2::margin(t = 42, r = 22, b = 10, l = 12, unit = "pt"),
    plot.title = ggplot2::element_text(size = 16, hjust = 0.5, face = "plain"),
    plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5),
    axis.title = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5, size = 11, color = "#000000"),
    axis.text.y = ggplot2::element_text(size = 10, color = "#000000"),
    axis.ticks = ggplot2::element_line(linewidth = 0.30, colour = "#000000"),
    axis.ticks.length = grid::unit(1.0, "mm"),
    legend.position = "bottom",
    legend.title = ggplot2::element_blank(),
    legend.text = ggplot2::element_text(size = 10)
  )
}

plot52_axis_top <- function(values, n = 9L) {
  values <- suppressWarnings(as.numeric(values))
  values <- values[is.finite(values)]
  if (length(values) == 0) return(1)

  mx <- max(values, na.rm = TRUE)
  if (!is.finite(mx) || mx <= 0) mx <- 1

  br <- pretty(c(0, mx), n = n)
  top <- max(br, na.rm = TRUE)

  if (!is.finite(top) || top <= 0) top <- mx
  top
}

plot52_value_label_text <- function(value, spec) {
  value <- suppressWarnings(as.numeric(value))

  if (isTRUE(spec$is_count %||% FALSE)) {
    return(paste0(
      scales::comma(round(value, 0), accuracy = 1),
      "人"
    ))
  }

  if (isTRUE(spec$is_percent %||% FALSE)) {
    return(paste0(
      formatC(
        value,
        format = "f",
        digits = spec$digits %||% 1,
        big.mark = ","
      ),
      "%"
    ))
  }

  if (identical(spec$label %||% "", "平均年齢")) {
    return(paste0(
      formatC(
        value,
        format = "f",
        digits = spec$digits %||% 1,
        big.mark = ","
      ),
      "歳"
    ))
  }

  spec$formatter(value)
}

plot52_add_value_labels <- function(
  p,
  label_df,
  x_col,
  axis_top,
  spec,
  y_col = "value"
) {
  if (is.null(label_df) || nrow(label_df) == 0) return(p)

  label_df$value_label <- vapply(
    label_df$value,
    plot52_value_label_text,
    character(1),
    spec = spec
  )

  label_df$value_label_y <-
    axis_top * PLOT52_VALUE_LABEL_FIXED_Y_RATIO

  p + ggplot2::geom_text(
    data = label_df,
    ggplot2::aes(
      x = .data[[x_col]],
      y = value_label_y,
      label = value_label
    ),
    inherit.aes = FALSE,
    size = PLOT52_VALUE_LABEL_SIZE,
    angle = PLOT52_VALUE_LABEL_ANGLE,
    hjust = PLOT52_VALUE_LABEL_HJUST,
    vjust = PLOT52_VALUE_LABEL_VJUST,
    check_overlap = PLOT52_VALUE_LABEL_CHECK_OVERLAP,
    color = "#222222"
  )
}

extract_metric_df <- function(metric, method) {
  obs <- observed_indicators
  obs$value <- suppressWarnings(as.numeric(obs[[metric]]))
  obs$source <- "observed"
  obs$scenario <- "observed"
  obs$method <- method

  proj <- projected_indicators[
    projected_indicators$method == method,
    ,
    drop = FALSE
  ]
  proj$value <- suppressWarnings(as.numeric(proj[[metric]]))
  proj$source <- "projected"

  out <- dplyr::bind_rows(obs, proj)
  all_years <- c(PLOT52_OBSERVED_YYYY_MM, PLOT52_PROJECTED_YYYY_MM)

  out$year_factor <- factor(
    substr(out$yyyy_mm, 1, 4),
    levels = substr(all_years, 1, 4),
    ordered = TRUE
  )

  out[!is.na(out$value), , drop = FALSE]
}

make_projection_line_data <- function(metric_df) {
  obs <- metric_df[
    metric_df$source == "observed",
    ,
    drop = FALSE
  ]

  proj <- metric_df[
    metric_df$source == "projected",
    ,
    drop = FALSE
  ]

  if (
    isTRUE(PLOT52_CONNECT_FROM_OBSERVED) &&
    nrow(obs) > 0 &&
    nrow(proj) > 0
  ) {
    obs_anchor <- obs[
      order(obs$yyyy_mm, decreasing = TRUE),
      ,
      drop = FALSE
    ][1, , drop = FALSE]

    add <- lapply(sort(unique(proj$scenario)), function(sc) {
      x <- obs_anchor
      x$scenario <- sc
      x$source <- "projected_anchor"
      x
    })

    proj <- dplyr::bind_rows(
      dplyr::bind_rows(add),
      proj
    )
  }

  list(
    observed = obs,
    projected = proj
  )
}

plot_metric_line <- function(metric_df, method, spec) {
  x <- make_projection_line_data(metric_df)
  obs <- x$observed
  proj <- x$projected

  p <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = obs,
      ggplot2::aes(
        x = year_factor,
        y = value,
        group = 1
      ),
      linewidth = 1.1,
      color = PLOT52_OBSERVED_COLOR
    ) +
    ggplot2::geom_point(
      data = obs,
      ggplot2::aes(
        x = year_factor,
        y = value
      ),
      size = 2.8,
      color = PLOT52_OBSERVED_COLOR
    )

  if (nrow(proj) > 0) {
    proj$scenario <- factor(
      proj$scenario,
      levels = c("high", "mid", "low")
    )

    p <- p +
      ggplot2::geom_line(
        data = proj,
        ggplot2::aes(
          x = year_factor,
          y = value,
          color = scenario,
          group = scenario
        ),
        linewidth = 1.1
      ) +
      ggplot2::geom_point(
        data = proj[proj$source == "projected", , drop = FALSE],
        ggplot2::aes(
          x = year_factor,
          y = value,
          color = scenario
        ),
        size = 2.6
      )
  }

  sep_year <- max(
    suppressWarnings(as.integer(substr(obs$yyyy_mm, 1, 4))),
    na.rm = TRUE
  )

  vline_x <- which(
    levels(metric_df$year_factor) == as.character(sep_year)
  ) + 0.5

  if (!is.finite(vline_x) || length(vline_x) == 0) {
    vline_x <- NA_real_
  }

  axis_top <- plot52_axis_top(metric_df$value, n = 9L)

  p <- p +
    {
      if (!is.na(vline_x)) {
        ggplot2::geom_vline(
          xintercept = vline_x,
          linetype = "dashed",
          linewidth = 0.35,
          color = "#666666"
        )
      }
    } +
    ggplot2::scale_color_manual(
      values = PLOT52_SCENARIO_COLORS,
      breaks = c("high", "mid", "low"),
      labels = scenario_label(c("high", "mid", "low"))
    ) +
    ggplot2::scale_y_continuous(
      breaks = pretty(c(0, axis_top), n = 9),
      labels = spec$formatter,
      expand = ggplot2::expansion(mult = c(0.04, 0.04))
    ) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::coord_cartesian(
      ylim = c(0, axis_top),
      clip = "off"
    ) +
    ggplot2::labs(
      title = paste0(
        AREA_NAME,
        "：",
        spec$title_suffix,
        "（",
        method_label(method),
        "）"
      ),
      subtitle = "観測値: 2010・2015・2020・2025 / 推計値: 2030〜2050"
    ) +
    plot52_theme()

  lab <- metric_df[
    metric_df$source == "observed" |
      (
        metric_df$source == "projected" &
        metric_df$scenario == PLOT52_VALUE_LABEL_PROJECTED_SCENARIO
      ),
    ,
    drop = FALSE
  ]

  plot52_add_value_labels(
    p,
    lab,
    "year_factor",
    axis_top,
    spec,
    y_col = "value"
  )
}

plot52_bar_width_for <- function(scenario) {
  if (isTRUE(PLOT52_LAYERED_BAR_EQUAL_WIDTH)) {
    return(PLOT52_BAR_WIDTH_EQUAL)
  }

  unname(PLOT52_BAR_WIDTH[scenario])
}

plot52_bar_alpha_for <- function(scenario) {
  if (!isTRUE(PLOT52_LAYERED_BAR_USE_ALPHA)) return(1)
  unname(PLOT52_BAR_ALPHA[scenario])
}

plot_metric_layered_bar <- function(metric_df, method, spec) {
  obs <- metric_df[
    metric_df$source == "observed",
    ,
    drop = FALSE
  ]

  proj <- metric_df[
    metric_df$source == "projected",
    ,
    drop = FALSE
  ]

  proj$scenario <- factor(
    proj$scenario,
    levels = c("high", "mid", "low")
  )

  obs$xf <- metric_df$year_factor[
    match(obs$yyyy_mm, metric_df$yyyy_mm)
  ]

  proj$xf <- factor(
    substr(proj$yyyy_mm, 1, 4),
    levels = levels(metric_df$year_factor),
    ordered = TRUE
  )

  p <- ggplot2::ggplot()

  if (nrow(obs) > 0) {
    p <- p + ggplot2::geom_col(
      data = obs,
      ggplot2::aes(
        x = year_factor,
        y = value,
        fill = "observed"
      ),
      width = 0.56,
      color = "#333333",
      linewidth = 0.22,
      alpha = 0.85
    )
  }

  if (nrow(proj) > 0) {
    for (sc in c("high", "mid", "low")) {
      dd <- proj[
        proj$scenario == sc,
        ,
        drop = FALSE
      ]

      if (nrow(dd) == 0) next

      p <- p + ggplot2::geom_col(
        data = dd,
        ggplot2::aes(
          x = year_factor,
          y = value,
          fill = scenario
        ),
        width = plot52_bar_width_for(sc),
        color = unname(PLOT52_SCENARIO_COLORS[sc]),
        linewidth = 0.25,
        alpha = plot52_bar_alpha_for(sc)
      )
    }
  }

  fill_values <- c(
    observed = "#7F7F7F",
    high = PLOT52_SCENARIO_COLORS[["high"]],
    mid = PLOT52_SCENARIO_COLORS[["mid"]],
    low = PLOT52_SCENARIO_COLORS[["low"]]
  )

  fill_labels <- c(
    observed = "観測値",
    high = "高位推計",
    mid = "中位推計",
    low = "低位推計"
  )

  axis_top <- plot52_axis_top(metric_df$value, n = 9L)

  p <- p +
    ggplot2::scale_fill_manual(
      values = fill_values,
      breaks = c("observed", "high", "mid", "low"),
      labels = fill_labels
    ) +
    ggplot2::scale_y_continuous(
      breaks = pretty(c(0, axis_top), n = 9),
      labels = spec$formatter,
      expand = ggplot2::expansion(mult = c(0.04, 0.04))
    ) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::coord_cartesian(
      ylim = c(0, axis_top),
      clip = "off"
    ) +
    ggplot2::labs(
      title = paste0(
        AREA_NAME,
        "：",
        spec$title_suffix,
        "（",
        method_label(method),
        "・重ね棒）"
      ),
      subtitle = "観測値は灰色。推計値は high→mid→low の順で後ろから重ねて表示。"
    ) +
    plot52_theme()

  label_df <- dplyr::bind_rows(
    obs,
    proj[
      proj$scenario == PLOT52_VALUE_LABEL_PROJECTED_SCENARIO,
      ,
      drop = FALSE
    ]
  )

  plot52_add_value_labels(
    p,
    label_df,
    "year_factor",
    axis_top,
    spec,
    y_col = "value"
  )
}

# ============================================================
# 14. ggplot出力
# ============================================================

plot_manifest_rows <- list()
pm_i <- 1L

record_plot <- function(plot_type, metric, method, scenario, yyyy_mm, file_type, png_background, path) {
  data.frame(
    plot_type = plot_type,
    metric = metric,
    method = method,
    scenario = scenario,
    yyyy_mm = yyyy_mm,
    file_type = file_type,
    png_background = png_background,
    path = norm_path(path),
    sha256 = sha256_file(path),
    stringsAsFactors = FALSE
  )
}

export_ggplot52 <- function(plot_obj, base_noext, plot_type, metric, method) {
  mkdir_p(dirname(base_noext))

  # PDF
  pdf_path <- paste0(base_noext, ".pdf")
  ggplot2::ggsave(
    pdf_path,
    plot = plot_obj,
    width = PLOT52_WIDTH_IN,
    height = PLOT52_HEIGHT_IN,
    units = "in",
    device = if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"
  )

  plot_manifest_rows[[pm_i]] <<- record_plot(
    plot_type, metric, method, NA_character_, NA_character_,
    "pdf", NA_character_, pdf_path
  )
  pm_i <<- pm_i + 1L

  # SVG
  svg_path <- paste0(base_noext, ".svg")
  svglite::svglite(
    svg_path,
    width = PLOT52_WIDTH_IN,
    height = PLOT52_HEIGHT_IN,
    bg = "white"
  )
  print(plot_obj)
  grDevices::dev.off()

  plot_manifest_rows[[pm_i]] <<- record_plot(
    plot_type, metric, method, NA_character_, NA_character_,
    "svg", NA_character_, svg_path
  )
  pm_i <<- pm_i + 1L

  # PNG white / transparent
  for (bg in PLOT52_PNG_BACKGROUNDS) {
    suffix <- if (bg == "white") {
      PLOT52_PNG_WHITE_SUFFIX
    } else {
      PLOT52_PNG_TRANSPARENT_SUFFIX
    }

    png_path <- paste0(base_noext, suffix, ".png")

    p_png <- if (bg == "transparent") {
      plot_obj + ggplot2::theme(
        plot.background = ggplot2::element_rect(
          fill = "transparent",
          colour = NA
        ),
        legend.background = ggplot2::element_rect(
          fill = "transparent",
          colour = NA
        ),
        legend.box.background = ggplot2::element_rect(
          fill = "transparent",
          colour = NA
        )
      )
    } else {
      plot_obj
    }

    ggplot2::ggsave(
      png_path,
      plot = p_png,
      width = PLOT52_WIDTH_IN,
      height = PLOT52_HEIGHT_IN,
      units = "in",
      dpi = PLOT52_PNG_DPI,
      bg = ifelse(bg == "transparent", "transparent", "white")
    )

    plot_manifest_rows[[pm_i]] <<- record_plot(
      plot_type, metric, method, NA_character_, NA_character_,
      "png", bg, png_path
    )
    pm_i <<- pm_i + 1L
  }
}

specs <- metric_specs()

for (metric in TARGET_METRICS) {
  spec <- specs[[metric]]

  for (method in PROJECTION_METHODS) {
    metric_df <- extract_metric_df(metric, method)

    p_line <- plot_metric_line(
      metric_df,
      method,
      spec
    )

    base_line <- file.path(
      RUN_ROOT,
      "plots",
      "line",
      metric,
      AREA_SLUG,
      paste0(
        AREA_SLUG,
        "_",
        metric,
        "_",
        method,
        "_line"
      )
    )

    export_ggplot52(
      p_line,
      base_line,
      "line",
      metric,
      method
    )

    p_bar <- plot_metric_layered_bar(
      metric_df,
      method,
      spec
    )

    base_bar <- file.path(
      RUN_ROOT,
      "plots",
      "layered_bar",
      metric,
      AREA_SLUG,
      paste0(
        AREA_SLUG,
        "_",
        metric,
        "_",
        method,
        "_layered_bar"
      )
    )

    export_ggplot52(
      p_bar,
      base_bar,
      "layered_bar",
      metric,
      method
    )
  }
}

# ============================================================
# 15. 人口ピラミッド
#     50_人口図表の配色・文字・レイアウト設定.R / 50_男女別・年齢別の人数と割合の人口ピラミッド作成.R を直接使用
# ============================================================

# 軸ラベルは科学表記を使わず、通常の10進表記で描画する。\n# 絶対数ピラミッドの横軸はユーザー指定で完全固定する。
# 最大 15,000人、3,000人刻み。
# 全観測年・全推計年・全method/scenarioで同一軸を使用する。
COUNT_AXIS_FIXED <- seq(0, 16000, by = 3200)

# 割合版横軸もテンプレート設定値をそのまま使用。
# 現行テンプレートでは seq(0, 5, length.out = 6)。
PERCENT_AXIS <- PYRAMID_CFG$pyramid$percent_axis

prepare_pyramid_row_exact <- function(
  age5_df,
  yyyy_mm,
  value_mode = c("percent", "count"),
  method = NA_character_,
  scenario = NA_character_,
  source_kind = c("observed", "projected")
) {
  value_mode <- match.arg(value_mode)
  source_kind <- match.arg(source_kind)

  d <- age5_df[
    age5_df$yyyy_mm == yyyy_mm &
      age5_df$sex %in% c("male", "female", "total"),
    ,
    drop = FALSE
  ]

  if (source_kind == "projected") {
    d <- d[
      d$method == method &
        d$scenario == scenario,
      ,
      drop = FALSE
    ]
  }

  if (nrow(d) == 0) return(NULL)

  d$age5_min <- suppressWarnings(as.integer(d$age5_min))
  d$population <- suppressWarnings(as.numeric(d$population))

  age_order <- pop50_pyramid_age_order

  male <- d[d$sex == "male", , drop = FALSE]
  female <- d[d$sex == "female", , drop = FALSE]
  total <- d[d$sex == "total", , drop = FALSE]

  if (nrow(male) == 0 || nrow(female) == 0) return(NULL)

  male_vec <- setNames(male$population, male$age5_min)
  female_vec <- setNames(female$population, female$age5_min)
  total_vec <- setNames(total$population, total$age5_min)

  left <- as.numeric(male_vec[as.character(age_order)])
  right <- as.numeric(female_vec[as.character(age_order)])
  total_arr <- as.numeric(total_vec[as.character(age_order)])

  total_population <- sum(total_arr, na.rm = TRUE)

  if (!is.finite(total_population) || total_population <= 0) {
    total_population <-
      sum(left, na.rm = TRUE) +
      sum(right, na.rm = TRUE)
  }

  if (!is.finite(total_population) || total_population <= 0) {
    return(NULL)
  }

  if (value_mode == "percent") {
    left <- left / total_population * 100
    right <- right / total_population * 100
    axis <- PERCENT_AXIS
  } else {
    axis <- COUNT_AXIS_FIXED
  }

  title_tail <- if (source_kind == "projected") {
    paste0(method_label(method), " ", scenario_label(scenario))
  } else {
    "観測値"
  }

  list(
    title = paste0(
      AREA_NAME,
      " ",
      yyyy_mm,
      " ",
      title_tail
    ),
    yyyy_mm = yyyy_mm,
    value_mode = value_mode,
    left = left,
    right = right,
    axis = axis
  )
}

# 添付 50_男女別・年齢別の人数と割合の人口ピラミッド作成.R の描画処理を踏襲し、
# countだけは52工程の固定横軸を row$axis から与える。
draw_pyramid_exact <- function(row) {
  draw_cfg <- PYRAMID_CFG$pyramid$draw %||% list()

  # pyramidパッケージは内部で
  # formatC(Laxis, format = AxisFM, ...) を使う。
  # 既定の AxisFM="g" では10000以上が1e+04等の科学表記になるため、
  # 絶対数・割合とも10進表記を強制する。
  pyramid::pyramids(
    Left = row$left,
    Right = row$right,
    Lcol = PYRAMID_CFG$pyramid$male_colors,
    Rcol = PYRAMID_CFG$pyramid$female_colors,
    Center = PYRAMID_CFG$pyramid$age_groups,
    Laxis = row$axis,
    Raxis = row$axis,
    AxisFM = "d",
    AxisBM = "",
    AxisBI = 3,
    Clab = PYRAMID_CFG$pyramid$clab,
    Llab = PYRAMID_CFG$pyramid$llab,
    Rlab = PYRAMID_CFG$pyramid$rlab,
    Cstep = PYRAMID_CFG$pyramid$cstep,
    main = row$title,
    lwd = draw_cfg$lwd %||% 10
  )
}

export_pyramid_exact <- function(
  row,
  output_base_noext,
  method = NA_character_,
  scenario = NA_character_
) {
  mkdir_p(dirname(output_base_noext))

  width <- PYRAMID_CFG$export$pyramid_width_in
  height <- PYRAMID_CFG$export$pyramid_height_in
  dpi <- PYRAMID_CFG$export$png_dpi %||% 300

  # PDF: 50_男女別・年齢別の人数と割合の人口ピラミッド作成.R のPDF device関数を直接使用。
  pdf_path <- paste0(output_base_noext, ".pdf")
  pop50_open_pyramid_pdf_device(
    pdf_path = pdf_path,
    width = width,
    height = height,
    cfg = PYRAMID_CFG,
    log = NULL,
    context = paste(AREA_NAME, row$yyyy_mm, row$value_mode)
  )
  pop50_setup_pyramid_page(
    draw_rows = list(row),
    cfg = PYRAMID_CFG,
    single = TRUE
  )
  draw_pyramid_exact(row)
  grDevices::dev.off()

  plot_manifest_rows[[pm_i]] <<- record_plot(
    paste0("pyramid_", row$value_mode),
    NA_character_,
    method,
    scenario,
    row$yyyy_mm,
    "pdf",
    NA_character_,
    pdf_path
  )
  pm_i <<- pm_i + 1L

  # SVG
  svg_path <- paste0(output_base_noext, ".svg")
  svglite::svglite(
    file = svg_path,
    width = width,
    height = height,
    bg = PYRAMID_CFG$export$bg %||% "white"
  )
  pop50_setup_pyramid_page(
    draw_rows = list(row),
    cfg = PYRAMID_CFG,
    single = TRUE
  )
  draw_pyramid_exact(row)
  grDevices::dev.off()

  plot_manifest_rows[[pm_i]] <<- record_plot(
    paste0("pyramid_", row$value_mode),
    NA_character_,
    method,
    scenario,
    row$yyyy_mm,
    "svg",
    NA_character_,
    svg_path
  )
  pm_i <<- pm_i + 1L

  # PNG: 白背景・透明背景
  for (png_bg in PLOT52_PNG_BACKGROUNDS) {
    suffix <- if (png_bg == "white") {
      PLOT52_PNG_WHITE_SUFFIX
    } else {
      PLOT52_PNG_TRANSPARENT_SUFFIX
    }

    png_path <- paste0(
      output_base_noext,
      suffix,
      ".png"
    )

    grDevices::png(
      filename = png_path,
      width = width,
      height = height,
      units = "in",
      res = dpi,
      bg = ifelse(
        png_bg == "transparent",
        "transparent",
        PYRAMID_CFG$export$bg %||% "white"
      )
    )

    pop50_setup_pyramid_page(
      draw_rows = list(row),
      cfg = PYRAMID_CFG,
      single = TRUE
    )

    if (png_bg == "transparent") {
      graphics::par(bg = "transparent")
    }

    draw_pyramid_exact(row)
    grDevices::dev.off()

    plot_manifest_rows[[pm_i]] <<- record_plot(
      paste0("pyramid_", row$value_mode),
      NA_character_,
      method,
      scenario,
      row$yyyy_mm,
      "png",
      png_bg,
      png_path
    )
    pm_i <<- pm_i + 1L
  }
}

# 横軸監査をCSVに残す。
pyramid_axis_audit <- data.frame(
  value_mode = c(
    rep("percent", length(PERCENT_AXIS)),
    rep("count", length(COUNT_AXIS_FIXED))
  ),
  axis_value = c(PERCENT_AXIS, COUNT_AXIS_FIXED),
  axis_rule = c(
    rep(
      "population50_design_v1 percent_axis",
      length(PERCENT_AXIS)
    ),
    rep(
      "ユーザー指定: 0〜16000人、3200人刻み、全期間固定",
      length(COUNT_AXIS_FIXED)
    )
  ),
  stringsAsFactors = FALSE
)

write_csv_utf8(
  pyramid_axis_audit,
  file.path(
    RUN_ROOT,
    "audit",
    "pyramid_axis_settings.csv"
  )
)

# 観測値: 2010 / 2015 / 2020 / 2025
for (ym in PLOT52_PYRAMID_OBSERVED_YYYY_MM) {
  for (value_mode in PLOT52_PYRAMID_VALUE_MODES) {

    row <- prepare_pyramid_row_exact(
      observed_age5,
      yyyy_mm = ym,
      value_mode = value_mode,
      source_kind = "observed"
    )

    base <- file.path(
      RUN_ROOT,
      "plots",
      "pyramid",
      "observed",
      value_mode,
      AREA_SLUG,
      paste0(
        AREA_SLUG,
        "__人口ピラミッド__",
        ifelse(value_mode == "percent", "割合", "実数"),
        "__",
        ym
      )
    )

    export_pyramid_exact(
      row = row,
      output_base_noext = base
    )
  }
}

# 推計値: 全method / scenario / 2030〜2050
for (method in PROJECTION_METHODS) {
  for (scenario in PROJECTION_SCENARIOS) {
    for (ym in PLOT52_PYRAMID_PROJECTED_YYYY_MM) {
      for (value_mode in PLOT52_PYRAMID_VALUE_MODES) {

        row <- prepare_pyramid_row_exact(
          projected_age5,
          yyyy_mm = ym,
          value_mode = value_mode,
          method = method,
          scenario = scenario,
          source_kind = "projected"
        )

        base <- file.path(
          RUN_ROOT,
          "plots",
          "pyramid",
          "projected",
          value_mode,
          method,
          scenario,
          AREA_SLUG,
          paste0(
            AREA_SLUG,
            "__人口ピラミッド__",
            ifelse(value_mode == "percent", "割合", "実数"),
            "__",
            method,
            "__",
            scenario,
            "__",
            ym
          )
        )

        export_pyramid_exact(
          row = row,
          output_base_noext = base,
          method = method,
          scenario = scenario
        )
      }
    }
  }
}

# ============================================================
# 16. manifest / audit
# ============================================================

plot_export_manifest <- dplyr::bind_rows(plot_manifest_rows)

write_csv_utf8(
  plot_export_manifest,
  file.path(RUN_ROOT, "audit", "plot_export_manifest.csv")
)

write_csv_utf8(
  CCR_PERIODS,
  file.path(RUN_ROOT, "audit", "projection_period_weights.csv")
)

write_csv_utf8(
  CWR_YEARS,
  file.path(RUN_ROOT, "audit", "projection_cwr_years.csv")
)

input_2010_audit <- data.frame(
  source = "user_supplied_table",
  male_total = sum(AGE1_2010$male),
  female_total = sum(AGE1_2010$female),
  total_population = sum(AGE1_2010$total),
  age_95_99_input_as_age = 95,
  age_100_plus_input_as_age = 100,
  projection_open_end_age5 = 95,
  population_type = "japanese_only",
  stringsAsFactors = FALSE
)

write_csv_utf8(
  input_2010_audit,
  file.path(RUN_ROOT, "audit", "input_2010_source.csv")
)

historical_pyramid_input_audit <- data.frame(
  yyyy_mm = c("2000-04", "2005-04", "2010-04", "2015-04", "2020-04", "2025-04", "2026-09"),
  male_total = c(
    sum(AGE1_2000$male),
    sum(AGE1_2005$male),
    sum(AGE1_2010$male),
    sum(AGE1_2015$male),
    sum(AGE1_2020$male),
    sum(AGE1_2025$male),
    sum(AGE5_2026_REFERENCE$male)
  ),
  female_total = c(
    sum(AGE1_2000$female),
    sum(AGE1_2005$female),
    sum(AGE1_2010$female),
    sum(AGE1_2015$female),
    sum(AGE1_2020$female),
    sum(AGE1_2025$female),
    sum(AGE5_2026_REFERENCE$female)
  ),
  use_for_projection_ccr = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE),
  use_for_trend = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE),
  use_for_observed_pyramid = TRUE,
  stringsAsFactors = FALSE
)
historical_pyramid_input_audit$total_population <-
  historical_pyramid_input_audit$male_total +
  historical_pyramid_input_audit$female_total

write_csv_utf8(
  historical_pyramid_input_audit,
  file.path(RUN_ROOT, "audit", "historical_pyramid_input_audit.csv")
)

process_manifest <- list(
  process = list(
    step_name = "toyohashi_projection_fullsystem",
    run_id = RUN_ID,
    executed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    script_path = SCRIPT_PATH,
    run_root = norm_path(RUN_ROOT),
    status = "completed"
  ),
  area = list(
    area_name = AREA_NAME,
    population_scope = "japanese_only",
    foreigners_included = FALSE
  ),
  observed = list(
    yyyy_mm = PLOT52_OBSERVED_YYYY_MM,
    source_2000_2005_2010 = "user_supplied_tables"
  ),
  projection = list(
    base_yyyy_mm = BASE_YYYY_MM,
    target_yyyy_mm = PROJECTION_TARGET_YYYY_MM,
    methods = PROJECTION_METHODS,
    scenarios = PROJECTION_SCENARIOS,
    ccr_periods = CCR_PERIODS,
    cwr_years = CWR_YEARS,
    scenario_split_age5_from_min = SCENARIO_SPLIT_AGE5_FROM_MIN,
    scenario_split_age5_from_max = SCENARIO_SPLIT_AGE5_FROM_MAX,
    birth_male_share = BIRTH_MALE_SHARE,
    birth_female_share = BIRTH_FEMALE_SHARE,
    open_end_age5_min = OPEN_END_AGE5_MIN,
    open_end_age5_midpoint = OPEN_END_AGE5_MIDPOINT
  ),
  template = list(
    population50_export_v1 = norm_path(POP50_EXPORT_FILE),
    population50_design_v1 = norm_path(POP50_DESIGN_FILE),
    population50_pyramid_v1 = norm_path(POP50_PYRAMID_FILE),
    pyramid_labels_override = list(
      clab = "年齢（歳）",
      llab = "男",
      rlab = "女"
    )
  ),
  plot = list(
    output_formats = PLOT52_OUTPUT_FORMATS,
    png_backgrounds = PLOT52_PNG_BACKGROUNDS,
    observed_color = PLOT52_OBSERVED_COLOR,
    scenario_colors = as.list(PLOT52_SCENARIO_COLORS),
    pyramid_percent_axis_max = PLOT52_PYRAMID_PERCENT_X_LIMIT,
    pyramid_observed_yyyy_mm = PLOT52_PYRAMID_OBSERVED_YYYY_MM,
    pyramid_projected_yyyy_mm = PLOT52_PYRAMID_PROJECTED_YYYY_MM,
    pyramid_count_axis_base_yyyy_mm = "fixed_user_spec_0_16000_by_3200",
    pyramid_percent_axis = as.list(PERCENT_AXIS),
    pyramid_count_axis = as.list(COUNT_AXIS_FIXED),
    pyramid_axis_format = "AxisFM=d (decimal, no scientific notation)",
    pyramid_width_in = PYRAMID_CFG$export$pyramid_width_in,
    pyramid_height_in = PYRAMID_CFG$export$pyramid_height_in,
    pyramid_uses_pyramid_package = TRUE,
    pyramid_design_source = "population50_design_v1 direct source"
  )
)

write_json_pretty(
  process_manifest,
  file.path(RUN_ROOT, "audit", "process_manifest.json")
)


# ============================================================
# 17. コンソール用：各年の人口・人口構成指標一覧
# ============================================================
# ここは「表示専用」。
# 推移図の観測年、推計ロジック、ピラミッド出力対象には影響させない。
#
# 観測値:
#   2000 / 2005 / 2010 / 2015 / 2020 / 2025 / 2026
# 推計値:
#   2030 / 2035 / 2040 / 2045 / 2050
#   method × scenario の全組合せを表示する。

CONSOLE_OBSERVED_YYYY_MM <- c(
  "2000-04", "2005-04", "2010-04", "2015-04",
  "2020-04", "2025-04", "2026-09"
)

console_observed_rows <- lapply(CONSOLE_OBSERVED_YYYY_MM, function(ym) {
  one <- observed_age5_wide[
    observed_age5_wide$yyyy_mm == ym,
    ,
    drop = FALSE
  ]
  calc_indicators_wide(one, "observed")
})

console_observed_indicators <- dplyr::bind_rows(console_observed_rows)

# 表示用に日本語列名へ変換。
make_console_indicator_table <- function(df, projected = FALSE) {
  out <- data.frame(
    年 = df$year,
    人口 = as.integer(round(df$total_population)),
    年少人口 = as.integer(round(df$age_0_14_population)),
    生産年齢人口 = as.integer(round(df$age_15_64_population)),
    老年人口 = as.integer(round(df$age_65_plus_population)),
    年少人口率 = round(df$child_rate, 1),
    生産年齢人口率 = round(df$working_age_rate, 1),
    高齢化率 = round(df$aging_rate, 1),
    後期高齢化率 = round(df$late_stage_elderly_rate, 1),
    `85歳以上率` = round(df$age_85_plus_rate, 1),
    `95歳以上率` = round(df$age_95_plus_rate, 1),
    従属人口比率 = round(df$dependency_ratio, 1),
    年少人口従属比率 = round(df$child_dependency_ratio, 1),
    老年人口従属比率 = round(df$old_age_dependency_ratio, 1),
    平均年齢 = round(df$average_age, 1),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  if (projected) {
    out <- data.frame(
      方式 = method_label(df$method),
      シナリオ = scenario_label(df$scenario),
      out,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  }

  out
}

console_observed_table <- make_console_indicator_table(
  console_observed_indicators,
  projected = FALSE
)

console_projected_table <- make_console_indicator_table(
  projected_indicators,
  projected = TRUE
)

# 画面幅が狭い場合でも極端に折り返さないよう、表示中だけ幅を広げる。
old_console_width <- getOption("width")
options(width = max(old_console_width, 220))

cat("\n")
cat("================================================================================================================\n")
cat("豊橋市　各年の人口・人口構成指標【観測値】\n")
cat("================================================================================================================\n")
print(
  console_observed_table,
  row.names = FALSE,
  quote = FALSE,
  right = TRUE
)

cat("\n")
cat("================================================================================================================\n")
cat("豊橋市　各年の人口・人口構成指標【将来推計：2030～2050／全方式・全シナリオ】\n")
cat("================================================================================================================\n")
print(
  console_projected_table,
  row.names = FALSE,
  quote = FALSE,
  right = TRUE
)

cat("\n")
cat("注記:\n")
cat("・率および従属人口比率は %、平均年齢は歳。\n")
cat("・2000年・2005年はユーザー提供表が『総人口』、2010年以降の推計基礎は日本人のみ。\n")
cat("・2000年・2005年・2010年・2026年の平均年齢は、終端階級を含む5歳階級中点による近似。\n")
cat("・2015年・2020年・2025年の平均年齢は単歳人口から算出。\n")
cat("・2026年はコンソール表示と人口ピラミッドには含めるが、推移図には追加しない。\n")
cat("================================================================================================================\n\n")

options(width = old_console_width)

# ============================================================
# 17. 完了表示
# ============================================================

message("============================================================")
message("豊橋市 将来人口推計 完了")
message("人口範囲: 日本人のみ（外国人除外）")
message("推移図の観測: 2010 / 2015 / 2020 / 2025")
message("観測ピラミッド: 2000 / 2005 / 2010 / 2015 / 2020 / 2025 / 2026")
message("推計: 2030 / 2035 / 2040 / 2045 / 2050")
message("コンソール指標一覧: 観測全年度 + 2030〜2050の全method/scenario")
message("CCR weights: 0.2 / 0.3 / 0.5")
message("95歳以上: 開放終端階級")
message("RUN_ROOT: ", norm_path(RUN_ROOT))
message("manifest: ", norm_path(file.path(RUN_ROOT, "audit", "plot_export_manifest.csv")))
message("============================================================")
