library(tidyverse)
library(igraph)
library(ggraph)
library(grid)
library(patchwork)
library(rlang)
library(stringr)

# =========================================================================
# 1. パラメータ設定
# =========================================================================
INPUT_SPATIAL_DF  <- df_plotall2
INPUT_TRADE_DF    <- df_trade
INPUT_POT_DF      <- dfpot1

TARGET_YEARS      <- c("2050")
#TARGET_SCENARIOS  <- c("Ref", "US_Wd") # 描画したいシナリオを指定（複数可）

TARGET_REGIONS <- c("JPN", "CHN", "IND", "IDN", "KOR", "THA", "MYS", "VNM", 
                    "XE10", "XE15", "XE3", "ZAF", "USA", "MEX", "TUR",
                    "AUS", "XAF", "XEWI", "XENI", "XEEI", "XOC",
                    "XSE", "XSA", "XEA", "XCS", "XME", "CAN", "RUS", "BRA", "XLM", "XNF")

# 🎛️ 【ノード配置モード設定】★新規追加
#   "auto_role" : 左=Net Export地域、中央=両方行う地域、右=Net Import地域 に自動整列
#   "manual"    : 下の MANUAL_COORDS（太平洋中心固定座標）を使用
LAYOUT_MODE          <- "MANUAL_COORDS"
ROLE_INCLUDE_SYNFUEL <- FALSE  # FALSE: CO2貿易のみで輸出入判定 / TRUE: Synfuelも含めて判定
BOTH_WAY_MIN_RATIO   <- 0.15   # 輸出・輸入の小さい方が大きい方の15%以上あれば「両方行う(中央)」と判定
HIDE_NO_TRADE_NODES  <- TRUE   # TRUE: 貿易ゼロの地域を非表示（スッキリ見せる） / FALSE: 最下部に表示

# 🎛️ 【Patchwork結合スイッチ】
USE_PATCHWORK     <- TRUE   # TRUE: シナリオを1枚に結合 / FALSE: シナリオごとに個別保存
PATCHWORK_NCOL    <- 1      # 結合時に横に並べる列数 (1にすると縦に1列で並びます)

# Synfuel(EJ)を矢印の太さ比較のためにCO2換算(Mt-CO2)するか？ (1 EJ = 71.5 Mt-CO2)
CONVERT_SYNFUEL_TO_CO2 <- TRUE 

# 画像保存設定（※1パネルあたりの基準サイズ。Patchwork時は行数・列数に応じて自動拡大）
IMAGE_WIDTH       <- 14
IMAGE_HEIGHT      <- 8
IMAGE_DPI         <- 300

# 地域ごとの固定座標（LAYOUT_MODE == "manual" のときに使用）
MANUAL_COORDS <- tribble(
  ~name,  ~x,    ~y,
  "XEWI", 1.2,   5.2, "XE15", 1.0,   4.4, "XE10", 1.7,   4.7, "XE3",  1.6,   3.9,
  "XENI", 2.2,   4.3, "XEEI", 2.6,   5.0, "TUR",  2.2,   3.4, "XNF",  1.1,   2.7,
  "XAF",  1.4,   1.6, "ZAF",  1.6,   0.5, "XME",  2.8,   2.4, "RUS",  4.2,   5.3,
  "XCS",  3.5,   4.2, "XSA",  3.6,   3.2, "IND",  4.1,   2.4, "XEA",  4.8,   4.3,
  "CHN",  5.2,   3.5, "KOR",  6.1,   5.3, "JPN",  6.8,   5.0, "XSE",  7.2,   2.5,
  "THA",  5.1,   2.0, "VNM",  5.7,   2.2, "MYS",  5.3,   1.4, "IDN",  5.6,   0.8,
  "AUS",  6.3,   0.3, "XOC",  7.2,   0.7, "CAN",  9.2,   5.0, "USA",  9.2,   3.9,
  "MEX",  9.3,   2.9, "XLM",  10.0,  1.8, "BRA",  10.8,  1.4
)

# =========================================================================
# 2. デザイン・閾値カスタマイズ設定（ここだけ書き換えればOK）
# =========================================================================

# ① CO2回収量（円の大きさ）の段階設定
CAP_BREAKS <- c(0, 100, 500, 1000, Inf)
CAP_LABELS <- c("<100", "100~500", "500~1000", ">1000")
CAP_SIZES  <- c(4, 7, 11, 16)

# ② 貿易フロー（矢印）の太さモードスイッチ & 詳細設定
ARROW_SIZE_MODE <- "binned" # "binned": 段階指定 / "continuous": 連続比例

# 【モードA: "binned"（段階指定）用設定】
TRADE_BREAKS <- c(0, 100, 500, 1000, Inf)
TRADE_LABELS <- c("<100", "100~500", "500~1000", ">1000")
TRADE_WIDTHS <- c(1.0, 2.2, 3.8, 5.5)

# 【モードB: "continuous"（連続比例）用設定】
ARROW_WIDTH_RANGE  <- c(1.0, 5.5)
TRADE_WIDTH_LIMITS <- c(0, 1500)
TRADE_WIDTH_BREAKS <- c(250, 500, 1000, 1500)

# 【矢印共通設定】
TRADE_THRESHOLD <- 1.0      # これ未満の貿易量は非表示 (Mt-CO2換算)
ARROW_HEAD_MM   <- 3.8      # 矢印の先端（三角形）の大きさ (mm)
ARROW_SPREAD    <- 1.2      # 並行する矢印同士の隙間
ARROW_CAP_MM    <- c(7, 8)  # 矢印と円の余白 c(始点側mm, 終点側mm)

# ③ 貯留容量利用率（ヒートマップ色）の設定
UTIL_LIMITS <- c(0, 100)
UTIL_BREAKS <- c(0, 25, 50, 75, 100)
UTIL_COLORS <- c("#FCE4D6", "#F4B084", "#E67E22", "#FF0000")

# ④ ラベル文字サイズ設定
NODE_LABEL_SIZE  <- 4.5
NODE_LABEL_VJUST <- -1.8

# ⑤ 変数・カラーマッピング定義
CAP_VARS <- c("Car_Cap_Dir_Air_Cap", "Car_Cap_Bio", "Car_Cap_Fos", "Car_Cap_Ind_Pro")

COMMODITY_CONFIG <- tribble(
  ~Variable, ~Trade_Category,  ~Is_Reverse,
  "CCSR1",   "CO2(CCS)",   FALSE,
  "CCSR2",   "CO2(CCS)",   FALSE,
  "CCUR1",   "CO2(CCU)",   FALSE,
  "CCUR2",   "CO2(CCU)",   FALSE,
  "SYFR1",   "Synfuel",        TRUE
)

EDGE_COLORS <- c(
  "Synfuel"      = "#6A329F",
  "CO2(CCS)" = "#8CE0FF",
  "CO2(CCU)" = "orange"
)

# =========================================================================
# 3. 描画関数の定義
# =========================================================================
plot_integrated_flow_network <- function(scn, yr, show_panel_title = FALSE) {
  
  cap_size_map    <- setNames(CAP_SIZES, CAP_LABELS)
  trade_width_map <- setNames(TRADE_WIDTHS, TRADE_LABELS)
  
  # --- 3.1 エッジデータの作成（役割判定に使うため先に作成） ---
  edges_df <- INPUT_TRADE_DF %>%
    select(1:6) %>%
    set_names(c("Sc", "K_EXP", "Import_Raw", "Export_Raw", "Y5", "value")) %>%
    mutate(across(c(Sc, K_EXP, Import_Raw, Export_Raw, Y5), trimws)) %>%
    filter(Sc == scn, Y5 == as.character(yr), K_EXP %in% COMMODITY_CONFIG$Variable) %>%
    left_join(COMMODITY_CONFIG, by = c("K_EXP" = "Variable")) %>%
    mutate(
      from     = if_else(Is_Reverse, Import_Raw, Export_Raw),
      to       = if_else(Is_Reverse, Export_Raw, Import_Raw),
      val_raw  = coalesce(as.numeric(value), 0),
      plot_val = if_else(Trade_Category == "Synfuel" & CONVERT_SYNFUEL_TO_CO2, val_raw * 71.5, val_raw)
    ) %>%
    filter(from %in% TARGET_REGIONS, to %in% TARGET_REGIONS, from != to) %>%
    group_by(from, to, Trade_Category) %>%
    summarise(
      plot_val = sum(plot_val, na.rm = TRUE),
      raw_val  = sum(val_raw, na.rm = TRUE),
      .groups  = "drop"
    ) %>%
    filter(plot_val >= TRADE_THRESHOLD) %>%
    mutate(
      Trade_Category      = factor(Trade_Category, levels = names(EDGE_COLORS)),
      plot_val_clipped    = pmin(plot_val, TRADE_WIDTH_LIMITS[2]),
      trade_category_size = cut(
        plot_val,
        breaks = TRADE_BREAKS,
        labels = TRADE_LABELS,
        right  = FALSE,
        include.lowest = TRUE
      )
    )
  
  if (nrow(edges_df) == 0) {
    warning(sprintf("Scenario: %s, Year: %s に該当する貿易データがありません。", scn, yr))
    return(NULL)
  }
  
  # --- 3.2 ノードデータの作成（分子＝地域内回収量版） ---
  df_cap <- INPUT_SPATIAL_DF %>%
    mutate(across(c(Sc, Sr, Sv, Sy), trimws)) %>%
    filter(Sc == scn, Sy == as.character(yr), Sr %in% TARGET_REGIONS, Sv %in% CAP_VARS) %>%
    group_by(name = Sr) %>%
    summarise(capture_mt = sum(as.numeric(value), na.rm = TRUE), .groups = "drop")
  
  df_pot <- INPUT_POT_DF %>%
    select(ME = 1, MK = 2, H = 3, value = 4) %>%
    mutate(ME = trimws(as.character(ME)), MK = trimws(as.character(MK)), H = trimws(as.character(H))) %>%
    filter(MK == "CCSE0", ME %in% TARGET_REGIONS, H == as.character(yr)) %>%
    group_by(name = ME) %>%
    summarise(potential_mt = sum(abs(as.numeric(value)) / 1000, na.rm = TRUE), .groups = "drop")
  
  nodes_df <- tibble(name = TARGET_REGIONS) %>%
    left_join(df_cap, by = "name") %>%
    left_join(df_pot, by = "name") %>%
    mutate(
      capture_mt   = replace_na(capture_mt, 0),
      potential_mt = replace_na(potential_mt, 0),
      util_rate    = if_else(potential_mt > 0, pmin(UTIL_LIMITS[2], (capture_mt / potential_mt) * 100), 0),
      cap_category = cut(
        capture_mt,
        breaks = CAP_BREAKS,
        labels = CAP_LABELS,
        right  = FALSE,
        include.lowest = TRUE
      )
    )
  
  # --- 3.3 座標の決定（★役割別3列自動配置 OR 固定座標） ---
  if (LAYOUT_MODE == "auto_role") {
    # 判定対象とする貿易フローを抽出（デフォルトはCO2貿易のみ）
    role_edges <- if (ROLE_INCLUDE_SYNFUEL) {
      edges_df
    } else {
      edges_df %>% filter(Trade_Category %in% c("CO2(for CCS)", "CO2(for CCU)"))
    }
    
    # 各地域の輸出総量・輸入総量を計算
    exp_summary <- role_edges %>% group_by(name = from) %>% summarise(exp_vol = sum(plot_val), .groups = "drop")
    imp_summary <- role_edges %>% group_by(name = to)   %>% summarise(imp_vol = sum(plot_val), .groups = "drop")
    
    # 全表示エッジに登場する地域リスト（貿易ゼロ地域フィルタ用）
    active_trade_nodes <- union(edges_df$from, edges_df$to)
    
    nodes_df <- nodes_df %>%
      left_join(exp_summary, by = "name") %>%
      left_join(imp_summary, by = "name") %>%
      mutate(
        exp_vol = replace_na(exp_vol, 0),
        imp_vol = replace_na(imp_vol, 0),
        net_exp = exp_vol - imp_vol,
        tot_trd = exp_vol + imp_vol,
        role = case_when(
          exp_vol > 0 & imp_vol > 0 & (pmin(exp_vol, imp_vol) / pmax(exp_vol, imp_vol) >= BOTH_WAY_MIN_RATIO) ~ "Both",
          net_exp > 0 ~ "Net_Export",
          net_exp < 0 ~ "Net_Import",
          TRUE        ~ "None"
        )
      )
    
    if (HIDE_NO_TRADE_NODES) {
      nodes_df <- nodes_df %>% filter(name %in% active_trade_nodes)
    }
    
    # 列ごとにソートし、縦方向（y: 1〜10）に均等割り付け
    # 左列(x=1.0): Net Export（純輸出量の多い順）
    # 中央(x=5.5): Both（総取引量の多い順）＋ もしあればSynfuelのみの地域
    # 右列(x=10.0): Net Import（純輸入量の多い順）
    nodes_df <- nodes_df %>%
      mutate(
        col_group = case_when(
          role == "Net_Export" ~ "Left",
          role == "Net_Import" ~ "Right",
          TRUE                 ~ "Center"
        ),
        sort_metric = case_when(
          col_group == "Left"  ~ net_exp,
          col_group == "Right" ~ -net_exp,
          TRUE                 ~ tot_trd
        )
      ) %>%
      group_by(col_group) %>%
      arrange(desc(sort_metric), name, .by_group = TRUE) %>%
      mutate(
        n_in_col = n(),
        rank_idx = row_number(),
        x = case_when(
          col_group == "Left"   ~ 1.0,
          col_group == "Center" ~ 5.5,
          col_group == "Right"  ~ 10.0
        ),
        # 上から順に等間隔配置（1件のみなら中央 y=5.5）
        y = if_else(n_in_col == 1, 5.5, 10.0 - (rank_idx - 1) * (9.0 / (n_in_col - 1)))
      ) %>%
      ungroup()
    
  } else {
    nodes_df <- nodes_df %>%
      left_join(MANUAL_COORDS, by = "name") %>%
      mutate(
        x = coalesce(x, runif(n(), 1, 4)),
        y = coalesce(y, runif(n(), 1, 4))
      )
  }
  
  # --- 3.4 ネットワークグラフの構築 ---
  graph <- graph_from_data_frame(d = edges_df, vertices = nodes_df, directed = TRUE)
  p <- ggraph(graph, layout = "manual", x = V(graph)$x, y = V(graph)$y)
  
  # --- 3.5 エッジレイヤー（スイッチで段階指定と連続比例を切り替え） ---
  trade_vol_title <- if(CONVERT_SYNFUEL_TO_CO2) "Trade volume\n(Mt-CO2 eq.)" else "Trade volume"
  
  if (ARROW_SIZE_MODE == "binned") {
    p <- p +
      geom_edge_fan(
        aes(
          edge_width  = trade_category_size,
          edge_colour = Trade_Category
        ),
        spread    = ARROW_SPREAD,
        arrow     = arrow(length = unit(ARROW_HEAD_MM, "mm"), type = "closed"),
        start_cap = circle(ARROW_CAP_MM[1], "mm"),
        end_cap   = circle(ARROW_CAP_MM[2], "mm"),
        alpha     = 0.85
      ) +
      scale_edge_width_manual(
        name   = trade_vol_title,
        values = trade_width_map,
        limits = TRADE_LABELS,
        drop   = FALSE
      )
  } else {
    p <- p +
      geom_edge_fan(
        aes(
          edge_width  = plot_val_clipped,
          edge_colour = Trade_Category
        ),
        spread    = ARROW_SPREAD,
        arrow     = arrow(length = unit(ARROW_HEAD_MM, "mm"), type = "closed"),
        start_cap = circle(ARROW_CAP_MM[1], "mm"),
        end_cap   = circle(ARROW_CAP_MM[2], "mm"),
        alpha     = 0.85
      ) +
      scale_edge_width_continuous(
        name   = trade_vol_title,
        range  = ARROW_WIDTH_RANGE,
        limits = TRADE_WIDTH_LIMITS,
        breaks = TRADE_WIDTH_BREAKS
      )
  }
  
  # --- 3.6 ノード・ラベル・下部複数列凡例の設定 ---
  p <- p +
    geom_node_point(
      aes(
        size = cap_category,
        fill = util_rate
      ),
      shape  = 21,
      colour = "#1C2833",
      stroke = 1.0
    ) +
    geom_node_text(
      aes(label = name),
      vjust    = NODE_LABEL_VJUST,
      size     = NODE_LABEL_SIZE,
      fontface = "bold",
      colour   = "#111111"
    ) +
    scale_edge_colour_manual(
      name   = "Type",
      values = EDGE_COLORS,
      limits = names(EDGE_COLORS),
      drop   = FALSE
    ) +
    scale_size_manual(
      name   = "CO2 Capture\n(Mt-CO2)",
      values = cap_size_map,
      limits = CAP_LABELS,
      drop   = FALSE
    ) +
    scale_fill_gradientn(
      name    = "Storage potential\nutilization (%)",
      colours = UTIL_COLORS,
      limits  = UTIL_LIMITS,
      breaks  = UTIL_BREAKS,
      labels  = paste0(UTIL_BREAKS, "%")
    ) +
    guides(
      edge_colour = guide_legend(order = 1, ncol = 1, override.aes = list(edge_width = 3)),
      edge_width  = guide_legend(order = 2, ncol = 2),
      fill        = guide_colorbar(order = 3, barwidth = unit(4.5, "cm"), barheight = unit(0.5, "cm"), title.position = "top", frame.colour = "black", ticks.colour = "black"),
      size        = guide_legend(order = 4, ncol = 2, override.aes = list(fill = "white", colour = "#1C2833"))
    ) +
    scale_x_continuous(expand = expansion(mult = 0.14)) +
    scale_y_continuous(expand = expansion(mult = 0.14)) +
    labs(
      title = if(show_panel_title) scn else NULL
    ) +
    theme_void() +
    theme(
      plot.background  = element_rect(fill = "white", color = if(show_panel_title) "#CCCCCC" else NA, linewidth = 0.6),
      plot.title       = element_text(size = 18, face = "bold", hjust = 0.5, margin = margin(t = 10, b = 5)),
      legend.position  = "bottom",
      legend.box       = "horizontal",
      legend.box.just  = "center",
      legend.title     = element_text(size = 11, face = "bold"),
      legend.text      = element_text(size = 10),
      legend.spacing.x = unit(0.8, "cm"),
      legend.spacing.y = unit(0.3, "cm"),
      plot.margin      = margin(12, 15, 15, 15)
    )
  
  return(p)
}

# =========================================================================
# 4. 実行・保存ループ（Patchworkスイッチ・下部複数列凡例対応）
# =========================================================================
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

for (yr in TARGET_YEARS) {
  
  if (USE_PATCHWORK) {
    message(sprintf("Generating Combined Patchwork Flow Network for Year: %s", yr))
    plot_list <- list()
    
    for (scn in TARGET_SCENARIOS) {
      p <- plot_integrated_flow_network(scn, yr, show_panel_title = TRUE)
      if (!is.null(p)) {
        plot_list[[scn]] <- p
      }
    }
    
    if (length(plot_list) > 0) {
      n_plots <- length(plot_list)
      actual_ncol <- min(PATCHWORK_NCOL, n_plots)
      actual_nrow <- ceiling(n_plots / actual_ncol)
      
      combined_plot <- wrap_plots(plot_list, ncol = actual_ncol) +
        plot_layout(guides = "collect") &
        theme(
          legend.position = "bottom",
          legend.box      = "horizontal",
          legend.box.just = "center"
        )
      
      print(combined_plot)
      
      total_w <- IMAGE_WIDTH * actual_ncol
      total_h <- IMAGE_HEIGHT * actual_nrow + 2.0
      
      file_name <- file.path(output_dir, sprintf("Integrated_Trade_Network_Combined_%s.png", yr))
      ggsave(filename = file_name, plot = combined_plot, width = total_w, height = total_h, dpi = IMAGE_DPI, bg = "white", limitsize = FALSE)
      message(sprintf("Saved Combined Plot: %s", file_name))
    }
    
  } else {
    for (scn in TARGET_SCENARIOS) {
      message(sprintf("Generating Individual Flow Network: %s (%s)", scn, yr))
      
      p <- plot_integrated_flow_network(scn, yr, show_panel_title = FALSE)
      
      if (!is.null(p)) {
        print(p)
        file_name <- file.path(output_dir, sprintf("Integrated_Trade_Network_%s_%s.png", scn, yr))
        ggsave(filename = file_name, plot = p, width = IMAGE_WIDTH, height = IMAGE_HEIGHT + 1.5, dpi = IMAGE_DPI, bg = "white")
        message(sprintf("Saved Individual Plot: %s", file_name))
      }
    }
  }
}











library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)
library(patchwork)

# Excel出力用パッケージ（未インストールの場合は install.packages("writexl") を実行してください）
if (!requireNamespace("writexl", quietly = TRUE)) {
  install.packages("writexl")
}
library(writexl)

# =========================================================================
# 1. 共通パラメータ設定（ここだけ変更すれば全グラフ・Excelに反映されます）
# =========================================================================
INPUT_DATA_FRAME <- df_plotall2 

TARGET_YEARS     <- c("2050")
TARGET_REGIONS   <- c("USA", "CHN", "IND") # グラフに描画する地域（上から順に並びます）
TARGET_SCENARIOS <- c('Baseline', 'Ref' ,'US_Def' ,'US_LimCCS', 'US_LotCCS' ,'US_NoCO2Tr', 'US_NoSynTr' ,'US_NoCO2_SynTr' )

# 🎛️ 【Patchwork 選択的結合設定】
USE_PATCHWORK        <- TRUE   # TRUE: 下の PATCHWORK_GROUPS の組み合わせで結合画像を出力
SAVE_INDIVIDUAL      <- FALSE  # TRUE: 各部門の個別画像もあわせて保存する
EXPORT_EXCEL         <- FALSE  # TRUE: データフレーム内の全地域の値・シェアをExcel出力

# 🎛️ 【部門ごとのアルファベットラベル設定】
#   "prefix" : 部門タイトルの前に付ける（例: "a  CO2 Balance", "b  Primary Energy"）
#   "tag"    : タイトルの左上角に独立配置する（例: 左上に "a"、中央に "CO2 Balance"）
#   "none"   : ラベルなし
SECTOR_LABEL_FORMAT  <- "prefix"

PATCHWORK_GROUPS <- list(
  "Energy_Matrix"     = c("co2", "pri", "hyd", "fin"),
  #"CO2_and_Supply"    = c("co2", "pri", "ele", "hyd", "fin", "tra"),
  #"Ind_and_Building"  = c("ind", "bui"),
  "Cost_and_Emission" = c("emi", "prc", "cost", "inv")
)

# 🎛️ 【炭素価格・累積コスト・累積追加投資の設定】
CUM_BASE_YEAR    <- 2020   # 累積割引計算の開始基準年
DISCOUNT_RATE    <- 0.05   # 割引率 (5%)

IS_COST_PER_GDP  <- TRUE   # エネルギーシステムコスト：TRUE = 累積GDP比 (%) / FALSE = 累積絶対量
COST_ABS_Y_LABEL <- "Billion US$"

IS_INV_PER_GDP   <- TRUE   # 追加投資：TRUE = 累積GDP比 (%) / FALSE = 累積絶対量
INV_ABS_Y_LABEL  <- "Billion US$"

# 🎛️ 【レイアウト・サイズ・凡例列数設定】
COMBINED_WIDTH    <- 18    # Patchwork結合画像の横幅 (inch)
COMBINED_HEIGHT   <- 15    # Patchwork結合画像の縦幅 (inch)
IMAGE_WIDTH       <- 12    # 個別保存時の横幅 (inch)
IMAGE_HEIGHT      <- 8     # 個別保存時の縦幅 (inch)
IMAGE_DPI         <- 300

LEGEND_NCOL       <- 2     # ★凡例の横列数
BOTTOM_ROW_HEIGHT <- 1.55  # ★最下段（凡例付き行）の相対高さ

# 🎛️ 【文字サイズ統一設定】
BASE_TEXT_SIZE    <- 18
COL_TITLE_SIZE    <- 20  # 最上部の部門名 (Primary Energy等) のサイズ
STRIP_TEXT_SIZE   <- 20  # 右端の地域名 (USA, CHN等) のサイズ
AXIS_TITLE_SIZE   <- 20  # Y軸単位ラベル
AXIS_TEXT_SIZE    <- 18  # 軸目盛り (シナリオ名・数値)
LEGEND_TITLE_SIZE <- 18
LEGEND_TEXT_SIZE  <- 16

# 🎛️ 【CO2バランス用：y軸 & ポテンシャル切り替え設定】
IS_CO2_Y_FREE         <- TRUE
POT2_TARGET_SCENARIOS <- c("US_LimCCS")
POT3_TARGET_SCENARIOS <- c("US_LotCCS")

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# =========================================================================
# 2. 共通テーマ・カラーマップ定義
# =========================================================================

matrix_clean_theme <- function(show_col_title = TRUE, show_row_strip = TRUE, show_legend = TRUE) {
  theme_classic(base_size = BASE_TEXT_SIZE) +
    theme(
      plot.title        = if (show_col_title) {
        element_text(
          size   = COL_TITLE_SIZE,
          face   = "bold",
          hjust  = if (SECTOR_LABEL_FORMAT == "prefix") 0.35 else 0.5,
          margin = margin(b = 10)
        )
      } else {
        element_blank()
      },
      plot.tag          = element_text(size = COL_TITLE_SIZE + 2, face = "bold"),
      plot.tag.position = c(0.02, 0.98),
      strip.text.y      = if (show_row_strip) {
        element_text(size = STRIP_TEXT_SIZE, face = "bold", angle = 0)
      } else {
        element_blank()
      },
      strip.background  = if (show_row_strip) {
        element_rect(fill = "#F2F4F4", color = "#CCCCCC")
      } else {
        element_blank()
      },
      panel.spacing     = unit(1.0, "lines"),
      panel.grid        = element_blank(),
      axis.title.x      = element_blank(),
      axis.title.y      = element_text(size = AXIS_TITLE_SIZE, face = "bold", margin = margin(r = 6)),
      axis.text.x       = element_text(size = AXIS_TEXT_SIZE, angle = 45, hjust = 1, color = "black"),
      axis.text.y       = element_text(size = AXIS_TEXT_SIZE, color = "black"),
      legend.position   = if (show_legend) "bottom" else "none",
      legend.box        = "horizontal",
      legend.justification = "center",
      legend.title      = element_text(size = LEGEND_TITLE_SIZE, face = "bold"),
      legend.text       = element_text(size = LEGEND_TEXT_SIZE),
      legend.key.size   = unit(0.50, "cm"),
      legend.spacing.x  = unit(0.25, "cm"),
      legend.spacing.y  = unit(0.15, "cm"),
      plot.margin       = margin(8, 10, 8, 10)
    )
}

prepare_capacity_data <- function(pot_df, regions_vec) {
  pot_df %>%
    select(ME = 1, MK = 2, H = 3, value = 4) %>%
    mutate(
      ME = str_trim(as.character(ME)), 
      MK = str_trim(as.character(MK)), 
      H  = as.numeric(as.character(H))
    ) %>%
    filter(MK == "CCSE0", ME %in% regions_vec, H %in% as.numeric(TARGET_YEARS)) %>%
    select(Sr = ME, Sy = H, value = value) %>%
    mutate(
      Sr         = factor(Sr, levels = regions_vec),
      Plot_Value = -abs(value) / 1000
    )
}

ALL_DF_REGIONS <- unique(str_trim(as.character(INPUT_DATA_FRAME$Sr)))

capacity_data_pot1 <- prepare_capacity_data(dfpot1, ALL_DF_REGIONS)
capacity_data_pot2 <- prepare_capacity_data(dfpot2, ALL_DF_REGIONS)
capacity_data_pot3 <- prepare_capacity_data(dfpot3, ALL_DF_REGIONS)

# 2.1 エネルギー部門別カラーマップ
priene <- tribble(~Variable, ~Legend, ~Color,
                  'Prm_Ene_Coa_wo_CCS', 'Coal w/o CC',    'grey50',
                  'Prm_Ene_Coa_w_CCS',  'Coal w/ CC',     'grey30',
                  'Prm_Ene_Oil_wo_CCS', 'Oil w/o CC',     'sandybrown',
                  'Prm_Ene_Oil_w_CCS',  'Oil w/ CC',      'tan3',
                  'Prm_Ene_Gas_wo_CCS', 'Gas w/o CC',     'lightgoldenrod2',
                  'Prm_Ene_Gas_w_CCS',  'Gas w/ CC',      'lightgoldenrod3',
                  'Prm_Ene_Nuc',        'Nuclear',        'moccasin',
                  'Prm_Ene_Bio_wo_CCS', 'Biomass w/o CC', 'darkolivegreen2',
                  'Prm_Ene_Bio_w_CCS',  'Biomass w/ CC',  'darkolivegreen4',
                  'Prm_Ene_Hyd',        'Hydro',          'thistle2',
                  'Prm_Ene_Geo',        'Geothermal',     'peru',
                  'Prm_Ene_Win',        'Wind',           'lightskyblue3',
                  'Prm_Ene_Solar',      'Solar',          'lightsalmon',
                  'Prm_Ene_Hyp',        'Hydropower',     'azure2'
)

finene <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

sechyd <- tribble(~Variable, ~Legend, ~Color,
                  'Sec_Ene_Hyd_Gas_wo_CCS', 'Gas w/o CC',     'lightgoldenrod',
                  'Sec_Ene_Hyd_Gas_w_CCS',  'Gas w/ CC',      'lightgoldenrod3',
                  'Sec_Ene_Hyd_Bio_wo_CCS', 'Biomass w/o CC', 'darkolivegreen2',
                  'Sec_Ene_Hyd_Bio_w_CCS',  'Biomass w/ CC',  'darkolivegreen4',
                  'Sec_Ene_Hyd_Ele',        'Electricity',    'lightsteelblue'
)

eleprd <- tribble(~Variable, ~Legend, ~Color,
                  'Sec_Ene_Ele_Coa_wo_CC',  'Coal w/o CC',    'grey50',
                  'Sec_Ene_Ele_Coa_w_CCS',  'Coal w/ CC',     'grey30',
                  'Sec_Ene_Ele_Oil_wo_CC',  'Oil w/o CC',     'sandybrown',
                  'Sec_Ene_Ele_Oil_w_CCS',  'Oil w/ CC',      'tan3',
                  'Sec_Ene_Ele_Gas_wo_CC',  'Gas w/o CC',     'lightgoldenrod2',
                  'Sec_Ene_Ele_Gas_w_CCS',  'Gas w/ CC',      'lightgoldenrod3',
                  'Sec_Ene_Ele_Nuc',        'Nuclear',        'moccasin',
                  'Sec_Ene_Ele_Bio_wo_CC',  'Biomass w/o CC', 'darkolivegreen2',
                  'Sec_Ene_Ele_Bio_w_CCS',  'Biomass w/ CC',  'darkolivegreen4',
                  'Sec_Ene_Ele_Hyd',        'Hydro',          'thistle2',
                  'Sec_Ene_Ele_Geo',        'Geothermal',     'peru',
                  'Sec_Ene_Ele_Win',        'Wind',           'lightskyblue3',
                  'Sec_Ene_Ele_Solar',      'Solar',          'lightsalmon',
                  'Sec_Ene_Ele_Hyp',        'Hydrogen',       'azure2'
)

finind <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Ind_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_Ind_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Ind_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_Ind_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Ind_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Ind_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Ind_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Ind_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Ind_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Ind_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Ind_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

finbui <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Res_and_Com_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_Res_and_Com_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Res_and_Com_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_Res_and_Com_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Res_and_Com_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Res_and_Com_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Res_and_Com_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Res_and_Com_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Res_and_Com_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Res_and_Com_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Res_and_Com_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

fintra <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Tra_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_Tra_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Tra_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_Tra_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Tra_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Tra_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Tra_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Tra_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Tra_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Tra_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Tra_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

emisec <- tribble(~Variable, ~Legend, ~Color,
                  'Emi_CO2_Oth',                 'DACCS',              'thistle2',
                  'Emi_CO2_Ene_Sup',             'Energy Supply',      'moccasin',
                  'Emi_CO2_Ene_Dem_Ind',         'Industry',           'salmon',
                  'Emi_CO2_Ene_Dem_Res_and_Com', 'Buildings',          'lightskyblue3',
                  'Emi_CO2_Ene_Dem_Tra_Fre',     'Transport',          'darkolivegreen2',
                  'Emi_CO2_Ene_Dem_Tra_Pss',     'Transport',          'darkolivegreen2',
                  'Emi_CO2_Ene_Dem_Oth_Sec',     'Other demand',       'grey',
                  'Emi_CO2_Ene_Dem_AFO',         'AFOFI',              'paleturquoise3',
                  'Emi_CO2_Ind_Pro',             'Industrial process', 'sandybrown'
)

invsec <- tribble(~Variable, ~Legend, ~Color,
                  'Inv_Add_Ene_Dem_Ind',         'Industry',     'salmon',
                  'Inv_Add_Ene_Dem_Res_and_Com', 'Buildings',    'lightskyblue',
                  'Inv_Add_Ene_Dem_Tra',         'Transport',    'darkolivegreen2',
                  'Inv_Add_Ene_Sup_Hyd',         'Hydrogen',     'purple',
                  'Inv_Add_Ene_Sup_Ele',         'Electricity',  'red',
                  'Inv_Add_Ene_Sup_Oth',         'Other supply', 'moccasin',
                  'Inv_Add_CCS',                 'CCS',          'darkgoldenrod2'
)

SECTOR_META <- list(
  co2  = list(title = "CO2 Balance",            unit = "Mt-CO2/yr"),
  emi  = list(title = "CO2 Emissions",          unit = "Mt-CO2/yr"),
  pri  = list(title = "Primary Energy",         unit = "EJ/yr"),
  fin  = list(title = "Final Energy",           unit = "EJ/yr"),
  hyd  = list(title = "Hydrogen Production",    unit = "EJ/yr"),
  ele  = list(title = "Electricity Production", unit = "EJ/yr"),
  ind  = list(title = "Industrial Energy",      unit = "EJ/yr"),
  bui  = list(title = "Buildings Energy",       unit = "EJ/yr"),
  tra  = list(title = "Transport Energy",       unit = "EJ/yr"),
  prc  = list(title = "Carbon Price",           unit = "US$/t-CO2"),
  cost = list(title = "Cum. Energy Sys. Cost",  unit = if(IS_COST_PER_GDP) "% of GDP" else COST_ABS_Y_LABEL),
  inv  = list(title = "Cum. Additional Inv.",   unit = if(IS_INV_PER_GDP)  "% of GDP" else INV_ABS_Y_LABEL)
)

# =========================================================================
# 3. 統合データ集計関数（グラフ描画 ＆ 全地域Excel出力で共通利用）
# =========================================================================
get_sector_summary_df <- function(t_year, sector_id, regions_vec) {
  yr_num <- as.numeric(t_year)
  
  df_base <- INPUT_DATA_FRAME %>%
    mutate(
      Sc = str_trim(as.character(Sc)),
      Sr = str_trim(as.character(Sr)),
      Sv = str_trim(as.character(Sv)),
      Sy = as.numeric(as.character(Sy)),
      value = as.numeric(value)
    ) %>%
    filter(Sc %in% TARGET_SCENARIOS, Sr %in% regions_vec)
  
  if (sector_id == "co2") {
    co2_map <- tribble(
      ~Variable,             ~Legend,        ~Direction,
      "Car_Cap_Dir_Air_Cap", "DAC",          "Up",
      "Car_Cap_Bio",         "BECCS",        "Up",
      "Car_Cap_Fos",         "Fossil CCS",   "Up",
      "Car_Cap_Ind_Pro",     "Industry CCS", "Up",
      "Trd_CO2_Imp_Vol",     "CO2 Import",   "Up",
      "Car_Seq_Geo_Sto",     "Storage",      "Down",
      "Car_Uti",             "Utilization",  "Down",
      "Trd_CO2_Exp_Vol",     "CO2 Export",   "Down"
    )
    res <- df_base %>%
      filter(Sy == yr_num, Sv %in% co2_map$Variable) %>%
      left_join(co2_map, by = c("Sv" = "Variable")) %>%
      group_by(Sr, Sc, Legend, Direction) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        Plot_Value = if_else(Direction == "Down", -abs(Raw_Value), abs(Raw_Value)),
        Abs_Value  = abs(Raw_Value)
      ) %>%
      group_by(Sr, Sc, Direction) %>%
      mutate(
        Group_Total = sum(Abs_Value, na.rm = TRUE),
        Share_pct   = if_else(Group_Total > 0, 100 * Abs_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = co2_map$Legend))
    return(res)
  }
  
  if (sector_id == "emi") {
    res <- df_base %>%
      filter(Sy == yr_num, Sv %in% emisec$Variable) %>%
      left_join(emisec, by = c("Sv" = "Variable")) %>%
      group_by(Sr, Sc, Legend) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(Plot_Value = Raw_Value, Direction = "Net") %>%
      group_by(Sr, Sc) %>%
      mutate(
        Group_Total = sum(Raw_Value, na.rm = TRUE),
        Share_pct   = if_else(abs(Group_Total) > 1e-9, 100 * Raw_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = unique(emisec$Legend)))
    return(res)
  }
  
  if (sector_id %in% c("pri", "fin", "hyd", "ele", "ind", "bui", "tra")) {
    map_tbl <- switch(sector_id,
                      pri = priene, fin = finene, hyd = sechyd, ele = eleprd,
                      ind = finind, bui = finbui, tra = fintra
    )
    res <- df_base %>%
      filter(Sy == yr_num, Sv %in% map_tbl$Variable) %>%
      left_join(map_tbl, by = c("Sv" = "Variable")) %>%
      group_by(Sr, Sc, Legend) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(Plot_Value = Raw_Value, Direction = "Supply/Demand") %>%
      group_by(Sr, Sc) %>%
      mutate(
        Group_Total = sum(Raw_Value, na.rm = TRUE),
        Share_pct   = if_else(Group_Total > 0, 100 * Raw_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = rev(map_tbl$Legend)))
    return(res)
  }
  
  if (sector_id == "prc") {
    res <- df_base %>%
      filter(Sy == yr_num, Sv == "Prc_Car") %>%
      group_by(Sr, Sc) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        Legend      = factor("Carbon Price"),
        Direction   = "Single",
        Plot_Value  = Raw_Value,
        Group_Total = Raw_Value,
        Share_pct   = 100
      )
    return(res)
  }
  
  if (sector_id == "cost") {
    df_sub <- df_base %>%
      filter(Sv %in% c("GDP_MER", "Pol_Cos_Add_Tot_Ene_Sys_Cos"), Sy >= CUM_BASE_YEAR, Sy <= yr_num) %>%
      mutate(discount = 1 / (1 + DISCOUNT_RATE)^(Sy - CUM_BASE_YEAR))
    
    df_c <- df_sub %>% filter(Sv == "Pol_Cos_Add_Tot_Ene_Sys_Cos") %>%
      group_by(Sr, Sc) %>% summarise(cum_cost = sum(value * discount, na.rm = TRUE), .groups = "drop")
    
    if (IS_COST_PER_GDP) {
      df_g <- df_sub %>% filter(Sv == "GDP_MER") %>%
        group_by(Sr, Sc) %>% summarise(cum_gdp = sum(value * discount, na.rm = TRUE), .groups = "drop")
      df_c <- df_c %>% left_join(df_g, by = c("Sr", "Sc")) %>%
        mutate(val = if_else(cum_gdp > 0, 100 * cum_cost / cum_gdp, 0))
    } else {
      df_c <- df_c %>% mutate(val = cum_cost)
    }
    
    res <- df_c %>%
      mutate(
        Legend      = factor("Cum. Energy Sys. Cost"),
        Direction   = "Single",
        Raw_Value   = val,
        Plot_Value  = val,
        Group_Total = val,
        Share_pct   = 100
      ) %>%
      select(Sr, Sc, Legend, Direction, Raw_Value, Plot_Value, Group_Total, Share_pct)
    return(res)
  }
  
  if (sector_id == "inv") {
    df_sub <- df_base %>%
      filter(Sv %in% c("GDP_MER", invsec$Variable), Sy >= CUM_BASE_YEAR, Sy <= yr_num) %>%
      mutate(discount = 1 / (1 + DISCOUNT_RATE)^(Sy - CUM_BASE_YEAR))
    
    df_i <- df_sub %>% filter(Sv %in% invsec$Variable) %>%
      left_join(invsec, by = c("Sv" = "Variable")) %>%
      group_by(Sr, Sc, Legend) %>%
      summarise(cum_inv = sum(value * discount, na.rm = TRUE), .groups = "drop")
    
    if (IS_INV_PER_GDP) {
      df_g <- df_sub %>% filter(Sv == "GDP_MER") %>%
        group_by(Sr, Sc) %>% summarise(cum_gdp = sum(value * discount, na.rm = TRUE), .groups = "drop")
      df_i <- df_i %>% left_join(df_g, by = c("Sr", "Sc")) %>%
        mutate(val = if_else(cum_gdp > 0, 100 * cum_inv / cum_gdp, 0))
    } else {
      df_i <- df_i %>% mutate(val = cum_inv)
    }
    
    res <- df_i %>%
      mutate(Raw_Value = val, Plot_Value = val, Direction = "Investment") %>%
      group_by(Sr, Sc) %>%
      mutate(
        Group_Total = sum(Raw_Value, na.rm = TRUE),
        Share_pct   = if_else(Group_Total > 0, 100 * Raw_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = invsec$Legend)) %>%
      select(Sr, Sc, Legend, Direction, Raw_Value, Plot_Value, Group_Total, Share_pct)
    return(res)
  }
  
  return(NULL)
}

# =========================================================================
# 4. 1セル（1地域 × 1部門）描画関数（部門ごとのアルファベットラベル対応）
# =========================================================================
make_single_cell_plot <- function(t_year, sector_id, region_name, show_col_title, show_row_strip, show_legend, col_label = NULL) {
  df_all <- get_sector_summary_df(t_year, sector_id, TARGET_REGIONS)
  if (is.null(df_all)) return(ggplot() + theme_void())
  
  df_cell <- df_all %>%
    filter(Sr == region_name) %>%
    mutate(
      Sr = factor(Sr, levels = TARGET_REGIONS),
      Sc = factor(Sc, levels = TARGET_SCENARIOS)
    )
  
  meta <- SECTOR_META[[sector_id]]
  thm  <- matrix_clean_theme(show_col_title, show_row_strip, show_legend)
  
  # ★ 部門タイトルとアルファベットラベル（a, b, c, d...）の組み立て
  display_title <- if (show_col_title && !is.null(col_label) && SECTOR_LABEL_FORMAT == "prefix") {
    paste0(col_label, "   ", meta$title)
  } else {
    meta$title
  }
  display_tag <- if (show_col_title && !is.null(col_label) && SECTOR_LABEL_FORMAT == "tag") {
    col_label
  } else {
    NULL
  }
  
  # 1) CO2バランス
  if (sector_id == "co2") {
    yr_num <- as.numeric(t_year)
    cap_list <- lapply(TARGET_SCENARIOS, function(scn) {
      pot_src <- if (scn %in% POT2_TARGET_SCENARIOS) capacity_data_pot2 else if (scn %in% POT3_TARGET_SCENARIOS) capacity_data_pot3 else capacity_data_pot1
      pot_src %>% filter(Sy == yr_num, Sr == region_name) %>% mutate(Sc = scn)
    })
    cap_cell <- bind_rows(cap_list) %>% mutate(Sc = factor(Sc, levels = TARGET_SCENARIOS))
    
    co2_colors <- c(
      "DAC" = "#002060", "BECCS" = "#70AD47", "Fossil CCS" = "#A5A5A5", "Industry CCS" = "#EE3B3B",
      "CO2 Import" = "#1E90FF", "Storage" = "#F4B183", "Utilization" = "#7030A0", "CO2 Export" = "#FFC000"
    )
    
    p <- ggplot(df_cell, aes(x = Sc, y = Plot_Value, fill = Legend)) +
      geom_bar(stat = "identity", position = position_stack(reverse = TRUE), width = 0.55) +
      geom_hline(yintercept = 0, color = "black", linewidth = 0.6) +
      geom_point(data = cap_cell, aes(x = Sc, y = Plot_Value), inherit.aes = FALSE, color = "red", size = 3.2, shape = 18) +
      facet_wrap(~ Sr, strip.position = "right") +
      scale_fill_manual(values = co2_colors, limits = names(co2_colors), drop = FALSE) +
      guides(fill = guide_legend(ncol = LEGEND_NCOL, byrow = TRUE)) +
      labs(title = display_title, tag = display_tag, y = meta$unit, fill = NULL) +
      thm
    return(p)
  }
  
  # 2) 積み上げ棒グラフ系（emi, pri, fin, hyd, ele, ind, bui, tra, inv）
  if (sector_id %in% c("emi", "pri", "fin", "hyd", "ele", "ind", "bui", "tra", "inv")) {
    map_tbl <- switch(sector_id,
                      emi = emisec, pri = priene, fin = finene, hyd = sechyd, ele = eleprd,
                      ind = finind, bui = finbui, tra = fintra, inv = invsec
    )
    c_map <- setNames(unique(map_tbl$Color), unique(map_tbl$Legend))
    lvls  <- if (sector_id %in% c("emi", "inv")) unique(map_tbl$Legend) else rev(map_tbl$Legend)
    
    p <- ggplot(df_cell, aes(x = Sc, y = Plot_Value, fill = Legend)) +
      geom_bar(stat = "identity", position = "stack", width = 0.55) +
      facet_wrap(~ Sr, strip.position = "right") +
      scale_fill_manual(values = c_map, limits = lvls, drop = FALSE) +
      guides(fill = guide_legend(ncol = LEGEND_NCOL, byrow = TRUE)) +
      labs(title = display_title, tag = display_tag, y = meta$unit, fill = NULL) +
      thm
    if (sector_id %in% c("emi", "inv")) {
      p <- p + geom_hline(yintercept = 0, color = "black", linewidth = 0.5)
    }
    return(p)
  }
  
  # 3) 単一黒棒グラフ系（prc, cost）
  p <- ggplot(df_cell, aes(x = Sc, y = Plot_Value)) +
    geom_bar(stat = "identity", fill = "#1C1C1C", width = 0.55) +
    geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +
    facet_wrap(~ Sr, strip.position = "right") +
    labs(title = display_title, tag = display_tag, y = meta$unit) +
    thm
  return(p)
}

# =========================================================================
# 5. 全地域Excel出力関数（合計行の追加 ＆ US_Def / Ref 比率列の追加）
# =========================================================================
export_all_regions_to_excel <- function(t_year) {
  all_sector_ids <- names(SECTOR_META)
  excel_sheets   <- list()
  master_long    <- list()
  
  for (sec_id in all_sector_ids) {
    df_sec <- get_sector_summary_df(t_year, sec_id, ALL_DF_REGIONS)
    if (is.null(df_sec) || nrow(df_sec) == 0) next
    
    meta <- SECTOR_META[[sec_id]]
    
    if (!sec_id %in% c("prc", "cost")) {
      df_total <- df_sec %>%
        group_by(Sr, Sc, Direction) %>%
        summarise(
          Raw_Value   = sum(Raw_Value, na.rm = TRUE),
          Group_Total = first(Group_Total),
          .groups     = "drop"
        ) %>%
        mutate(
          Legend     = "Total",
          Plot_Value = Raw_Value,
          Abs_Value  = abs(Raw_Value),
          Share_pct  = if_else(abs(Raw_Value) > 1e-9, 100, NA_real_)
        )
      
      df_sec_combined <- bind_rows(
        df_sec %>% mutate(Category = as.character(Legend), is_total = 0L),
        df_total %>% mutate(Category = "Total", is_total = 1L)
      )
    } else {
      df_sec_combined <- df_sec %>%
        mutate(Category = as.character(Legend), is_total = 0L)
    }
    
    master_long[[sec_id]] <- df_sec_combined %>%
      mutate(
        Year        = t_year,
        Sector_ID   = sec_id,
        Sector_Name = meta$title,
        Unit        = meta$unit
      ) %>%
      arrange(Sr, Sc, Direction, is_total, Category) %>%
      select(Year, Sector_ID, Sector_Name, Region = Sr, Scenario = Sc, Category, Direction,
             Value = Raw_Value, Group_Total, Share_pct, Unit)
    
    wide_tbl <- df_sec_combined %>%
      select(Region = Sr, Direction, is_total, Category, Scenario = Sc, Value = Raw_Value, Share_pct) %>%
      pivot_wider(
        names_from  = Scenario,
        values_from = c(Value, Share_pct),
        names_glue  = "{Scenario}_{.value}"
      ) %>%
      arrange(Region, Direction, is_total, Category) %>%
      select(-is_total)
    
    if (all(c("US_Wd_Value", "Ref_Value") %in% names(wide_tbl))) {
      wide_tbl <- wide_tbl %>%
        mutate(
          Ratio_US_Def_vs_Ref_Value = if_else(
            !is.na(Ref_Value) & abs(Ref_Value) > 1e-9,
            US_Def_Value / Ref_Value,
            NA_real_
          )
        )
    }
    
    if (all(c("US_Wd_Share_pct", "Ref_Share_pct") %in% names(wide_tbl))) {
      wide_tbl <- wide_tbl %>%
        mutate(
          Ratio_US_Def_vs_Ref_Share_pct = if_else(
            !is.na(Ref_Share_pct) & abs(Ref_Share_pct) > 1e-9,
            US_Def_Share_pct / Ref_Share_pct,
            NA_real_
          )
        )
    }
    
    excel_sheets[[sec_id]] <- wide_tbl
  }
  
  if (length(master_long) > 0) {
    final_sheets <- c(
      list("All_Values_Long" = bind_rows(master_long)),
      excel_sheets
    )
    xlsx_path <- file.path(output_dir, sprintf("Summary_All_Regions_%s.xlsx", t_year))
    write_xlsx(final_sheets, path = xlsx_path)
    message("Saved All-Region Excel Summary: ", xlsx_path)
  }
}

# =========================================================================
# 6. 🔁 メイン実行ループ（マトリクス画像出力 ＆ Excel出力）
# =========================================================================
for (t_year in TARGET_YEARS) {
  
  cat("\n==================================================\n")
  cat(" Processing Matrix Plots & Excel for Year:", t_year, "\n")
  cat("==================================================\n")
  
  if (EXPORT_EXCEL) {
    export_all_regions_to_excel(t_year)
  }
  
  if (SAVE_INDIVIDUAL) {
    for (sec_id in names(SECTOR_META)) {
      df_sec <- get_sector_summary_df(t_year, sec_id, TARGET_REGIONS)
      if (!is.null(df_sec) && nrow(df_sec) > 0) {
        rows_list <- lapply(seq_along(TARGET_REGIONS), function(r_idx) {
          make_single_cell_plot(
            t_year, sec_id, TARGET_REGIONS[r_idx],
            show_col_title = (r_idx == 1),
            show_row_strip = TRUE,
            show_legend    = (r_idx == length(TARGET_REGIONS)),
            col_label      = NULL
          )
        })
        p_ind <- wrap_plots(rows_list, ncol = 1)
        f_ind <- file.path(output_dir, sprintf("Plot_%s_%s.png", sec_id, t_year))
        ggsave(f_ind, plot = p_ind, width = IMAGE_WIDTH, height = IMAGE_HEIGHT, dpi = IMAGE_DPI, bg = "white")
        message("Saved Individual: ", f_ind)
      }
    }
  }
  
  if (USE_PATCHWORK) {
    n_rows <- length(TARGET_REGIONS)
    
    for (grp_name in names(PATCHWORK_GROUPS)) {
      target_ids <- PATCHWORK_GROUPS[[grp_name]]
      n_cols     <- length(target_ids)
      
      cell_plots <- list()
      idx <- 1
      for (r_i in seq_len(n_rows)) {
        for (c_i in seq_len(n_cols)) {
          cell_plots[[idx]] <- make_single_cell_plot(
            t_year         = t_year,
            sector_id      = target_ids[c_i],
            region_name    = TARGET_REGIONS[r_i],
            show_col_title = (r_i == 1),
            show_row_strip = (c_i == n_cols),
            show_legend    = (r_i == n_rows),
            col_label      = if (r_i == 1) letters[c_i] else NULL
          )
          idx <- idx + 1
        }
      }
      
      row_heights <- c(rep(1, max(0, n_rows - 1)), BOTTOM_ROW_HEIGHT)
      
      combined_p <- wrap_plots(cell_plots, ncol = n_cols, byrow = TRUE) +
        plot_layout(heights = row_heights)
      
      f_comb <- file.path(output_dir, sprintf("Matrix_%s_%s.png", grp_name, t_year))
      ggsave(
        filename  = f_comb,
        plot      = combined_p,
        width     = COMBINED_WIDTH,
        height    = COMBINED_HEIGHT,
        dpi       = IMAGE_DPI,
        bg        = "white",
        limitsize = FALSE
      )
      message("Saved Matrix Patchwork: ", f_comb)
      print(combined_p)
    }
  }
}






library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)
library(scales)



# =========================================================================
# 1. パラメータ設定
# =========================================================================
INPUT_TRADE_DF   <- df_trade
TARGET_YEAR      <- "2050"
TARGET_SCENARIOS <- c("Ref","US_Wd", "US_LimCCS", "US_LotCCS") # 画像の並び順通り
#TARGET_SCENARIOS <- c("US_Wd", "CHN_Wd","XLM_Wd","RUS_Wd")

# 上位何地域を個別色表示するか（それ以外は "Other" に集約）
TOP_N_REGIONS    <- 6

# 右軸（EJ）の拡大倍率（NULLにするとデータから左右の最大値が揃うよう自動計算）
MANUAL_EJ_TO_MT_SCALE <- NULL

# 画像保存設定
IMAGE_WIDTH      <- 15
IMAGE_HEIGHT     <- 6.5
IMAGE_DPI        <- 300

# 品目設定（3区分・Is_Reverse反転対応）
COMMODITY_CONFIG <- tribble(
  ~Variable, ~Commodity_Label,        ~Unit_Group, ~Is_Reverse,
  "CCSR1",   "CO2\n(CCS)",  "MtCO2",     FALSE,
  "CCSR2",   "CO2\n(CCS)",  "MtCO2",     FALSE,
  "CCUR1",   "CO2\n(CCU)",  "MtCO2",     FALSE,
  "CCUR2",   "CO2\n(CCU)",  "MtCO2",     FALSE,
  "SYFR1",   "Synfuel",        "EJ",        TRUE
)

COMMODITY_LEVELS <- c(
  "CO2\n(CCS)",
  "CO2\n(CCU)",
  "Synfuel"
)

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# =========================================================================
# 2. データ加工・純輸出（Net Export）の集計
# =========================================================================

# 2.1 生データの抽出と輸出入列の正規化
df_trade_clean <- INPUT_TRADE_DF %>%
  select(1:6) %>%
  stats::setNames(c("Sc", "K_EXP", "Import_Region_Raw", "Export_Region_Raw", "Y5", "value")) %>%
  mutate(across(c(Sc, K_EXP, Import_Region_Raw, Export_Region_Raw, Y5), trimws)) %>%
  filter(
    Y5 == TARGET_YEAR,
    Sc %in% TARGET_SCENARIOS,
    K_EXP %in% COMMODITY_CONFIG$Variable
  ) %>%
  left_join(COMMODITY_CONFIG, by = c("K_EXP" = "Variable")) %>%
  mutate(
    Import_Region = if_else(Is_Reverse, Export_Region_Raw, Import_Region_Raw),
    Export_Region = if_else(Is_Reverse, Import_Region_Raw, Export_Region_Raw),
    value         = coalesce(as.numeric(value), 0)
  ) %>%
  filter(
    Export_Region != "", Import_Region != "",
    Export_Region != Import_Region
  )

# 2.2 地域別・品目別の純輸出量（Net Export = Export - Import）を算出
df_exp <- df_trade_clean %>%
  group_by(Sc, Commodity_Label, Unit_Group, Region = Export_Region) %>%
  summarise(exp_val = sum(value, na.rm = TRUE), .groups = "drop")

df_imp <- df_trade_clean %>%
  group_by(Sc, Commodity_Label, Unit_Group, Region = Import_Region) %>%
  summarise(imp_val = sum(value, na.rm = TRUE), .groups = "drop")

df_net_raw <- full_join(df_exp, df_imp, by = c("Sc", "Commodity_Label", "Unit_Group", "Region")) %>%
  mutate(
    exp_val     = coalesce(exp_val, 0),
    imp_val     = coalesce(imp_val, 0),
    net_exp_raw = exp_val - imp_val
  ) %>%
  filter(abs(net_exp_raw) > 1e-6)

# 2.3 上位N地域（TOP_N_REGIONS）の選定と "Other" 集約
top_regions <- df_net_raw %>%
  mutate(weighted_abs = if_else(Unit_Group == "EJ", abs(net_exp_raw) * 71.5, abs(net_exp_raw))) %>%
  group_by(Region) %>%
  summarise(score = sum(weighted_abs), .groups = "drop") %>%
  arrange(desc(score)) %>%
  slice_head(n = TOP_N_REGIONS) %>%
  pull(Region)

df_net_grouped <- df_net_raw %>%
  mutate(Region_Group = if_else(Region %in% top_regions, Region, "Other")) %>%
  group_by(Sc, Commodity_Label, Unit_Group, Region_Group) %>%
  summarise(net_exp = sum(net_exp_raw, na.rm = TRUE), .groups = "drop")

# 2.4 左軸（Mt-CO2）と右軸（EJ）の変換スケール係数の決定
if (is.null(MANUAL_EJ_TO_MT_SCALE)) {
  stack_peaks <- df_net_grouped %>%
    mutate(dir = if_else(net_exp >= 0, "pos", "neg")) %>%
    group_by(Sc, Commodity_Label, Unit_Group, dir) %>%
    summarise(stack_sum = sum(abs(net_exp)), .groups = "drop") %>%
    group_by(Unit_Group) %>%
    summarise(max_peak = max(stack_sum, na.rm = TRUE), .groups = "drop")
  
  max_mt <- stack_peaks %>% filter(Unit_Group == "MtCO2") %>% pull(max_peak)
  max_ej <- stack_peaks %>% filter(Unit_Group == "EJ")    %>% pull(max_peak)
  
  max_mt <- ifelse(length(max_mt) == 0 || max_mt == 0, 1000, max_mt)
  max_ej <- ifelse(length(max_ej) == 0 || max_ej == 0, 20,   max_ej)
  
  scale_factor <- max(1, round(max_mt / max_ej))
} else {
  scale_factor <- MANUAL_EJ_TO_MT_SCALE
}

message(sprintf("Axis Scale Factor applied: 1 EJ = %s Mt-CO2", scale_factor))

# 2.5 描画用データフレームの整形
final_region_levels <- c(top_regions, "Other")

df_plot <- df_net_grouped %>%
  mutate(
    plot_y          = if_else(Unit_Group == "EJ", net_exp * scale_factor, net_exp),
    Sc              = factor(Sc, levels = TARGET_SCENARIOS),
    Commodity_Label = factor(Commodity_Label, levels = COMMODITY_LEVELS),
    Region_Group    = factor(Region_Group, levels = final_region_levels)
  )

# =========================================================================
# 2.6 ★追加：各積み上げの合計値（上側・下側）をConsoleに出力
# =========================================================================
stack_totals_summary <- df_plot %>%
  mutate(Commodity = str_replace_all(as.character(Commodity_Label), "\n", " ")) %>%
  group_by(Scenario = Sc, Commodity, Unit = Unit_Group) %>%
  summarise(
    Top_Net_Export_Sum = round(sum(net_exp[net_exp > 0], na.rm = TRUE), 2),
    Bottom_Net_Import_Sum = round(sum(net_exp[net_exp < 0], na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(Scenario, factor(Commodity, levels = str_replace_all(COMMODITY_LEVELS, "\n", " ")))

cat("\n=====================================================================\n")
cat(sprintf(" Stack Totals Summary (Year: %s | Top: +Net Export / Bottom: -Net Import)\n", TARGET_YEAR))
cat("=====================================================================\n")
print(as.data.frame(stack_totals_summary), row.names = FALSE)
cat("=====================================================================\n\n")

# カラーパレット生成（上位地域は鮮やか色、Otherはグレー）
n_top <- length(top_regions)
top_colors <- if (n_top > 0) {
  hcl(h = seq(15, 375, length.out = n_top + 1)[1:n_top], c = 95, l = 62)
} else {
  character(0)
}
region_palette <- setNames(c(top_colors, "#A6A6A6"), final_region_levels)

# =========================================================================
# 3. グラフ描画（シナリオ別パネル × 3品目 × 左右二軸）
# =========================================================================
p_trade <- ggplot(df_plot, aes(x = Commodity_Label, y = plot_y, fill = Region_Group)) +
  geom_bar(
    stat      = "identity",
    position  = position_stack(reverse = TRUE),
    width     = 0.48,
    color     = "#1C2833",
    linewidth = 0.35
  ) +
  geom_hline(yintercept = 0, color = "#1F618D", linewidth = 0.8) +
  facet_wrap(~ Sc, nrow = 1) +
  scale_fill_manual(values = region_palette, limits = final_region_levels, drop = FALSE) +
  scale_y_continuous(
    name     = "Net Export (Mt-CO2)",
    labels   = label_comma(),
    sec.axis = sec_axis(
      transform = ~ . / scale_factor,
      name      = "Net Export (EJ)",
      labels    = label_comma()
    )
  ) +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  labs(x = NULL, fill = "Region") +
  theme_classic(base_size = 15) +
  theme(
    plot.title         = element_blank(),
    strip.text         = element_text(size = 17, face = "bold", margin = margin(b = 10)),
    strip.background   = element_blank(),
    panel.spacing      = unit(2.2, "lines"),
    panel.grid         = element_blank(),
    axis.line.y.left   = element_line(color = "black", linewidth = 0.7),
    axis.line.y.right  = element_line(color = "black", linewidth = 0.7),
    axis.line.x        = element_blank(),
    axis.ticks.x       = element_blank(),
    axis.title.y.left  = element_text(size = 15, face = "bold", margin = margin(r = 10)),
    axis.title.y.right = element_text(size = 15, face = "bold", margin = margin(l = 10)),
    axis.text.x        = element_text(size = 13, face = "bold", color = "black", margin = margin(t = 6)),
    axis.text.y        = element_text(size = 13, color = "black"),
    legend.position    = "bottom",
    legend.title       = element_text(size = 14, face = "bold"),
    legend.text        = element_text(size = 13),
    legend.key.size    = unit(0.6, "cm"),
    plot.margin        = margin(15, 20, 15, 20)
  )

print(p_trade)

out_file <- file.path(output_dir, sprintf("Net_Trade_Balance_Scenarios_%s.png", TARGET_YEAR))
ggsave(filename = out_file, plot = p_trade, width = IMAGE_WIDTH, height = IMAGE_HEIGHT, dpi = IMAGE_DPI, bg = "white")
message("Saved Plot: ", out_file)






















library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)
library(patchwork)
library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)
library(patchwork)

# Excel出力用パッケージ（未インストールの場合は自動インストール）
if (!requireNamespace("writexl", quietly = TRUE)) {
  install.packages("writexl")
}
library(writexl)
library(dplyr)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)
library(patchwork)

# =========================================================================
# 1. パラメータ設定（ここを変更してください）
# =========================================================================
INPUT_DATA_FRAME  <- df_plotall2
TARGET_YEAR       <- "2050"
REF_SCENARIO_NAME <- "Ref"  # 比較対象とする基準シナリオ名

# 🎛️ 【離脱シナリオ × 抽出地域のペア定義】（上から順に左から並びます）
DEF_SCENARIO_PAIRS <- tribble(
  ~Scenario,  ~Region, ~Label,
  "US_Wd",   "USA",   "USA",
  "RUS_Wd",  "RUS",   "RUS",
  "XLM_Wd",  "XLM",   "XLM",
  "CHN_Wd",  "CHN",   "CHN"
)

# 🎛️ 【X軸ラベルの表示モード】
#   "generic" : すべての地域で "Ref" と "Def" に統一して表示
#   "actual"  : 実際のシナリオ名 ("Ref" と "RUS_Def", "XLM_Def" 等) を表示
X_LABEL_MODE <- "actual"

# 🎛️ 【描画するカテゴリの指定】（左からパネル a, b, c... として並びます）
TARGET_CATEGORIES <- c("hyd", "emi", "cost", "inv")

# 🎛️ 【Excel出力スイッチ】
EXPORT_EXCEL      <- FALSE   # TRUE: 全12カテゴリの数値・シェア・Ref比倍率をExcel出力

# パネルを横に並べる列数
PANEL_NCOL        <- 2

# 累積計算・コスト設定（cost, inv を選ぶ場合に使用）
CUM_BASE_YEAR     <- 2020
DISCOUNT_RATE     <- 0.05
IS_COST_PER_GDP   <- TRUE
COST_ABS_Y_LABEL  <- "Billion US$"
IS_INV_PER_GDP    <- TRUE
INV_ABS_Y_LABEL   <- "Billion US$"

# 画像保存設定
IMAGE_WIDTH       <- 18
IMAGE_HEIGHT      <- 11
IMAGE_DPI         <- 300

# ポテンシャルデータ設定（co2 を選ぶ場合に使用）
POT2_TARGET_SCENARIOS <- c("US_LimCCS")
POT3_TARGET_SCENARIOS <- c("US_LotCCS")

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# =========================================================================
# 2. カラーマップ・メタ情報定義
# =========================================================================
priene <- tribble(~Variable, ~Legend, ~Color,
                  'Prm_Ene_Coa_wo_CCS', 'Coal w/o CC',    'grey50',
                  'Prm_Ene_Coa_w_CCS',  'Coal w/ CC',     'grey30',
                  'Prm_Ene_Oil_wo_CCS', 'Oil w/o CC',     'sandybrown',
                  'Prm_Ene_Oil_w_CCS',  'Oil w/ CC',      'tan3',
                  'Prm_Ene_Gas_wo_CCS', 'Gas w/o CC',     'lightgoldenrod2',
                  'Prm_Ene_Gas_w_CCS',  'Gas w/ CC',      'lightgoldenrod3',
                  'Prm_Ene_Nuc',        'Nuclear',        'moccasin',
                  'Prm_Ene_Bio_wo_CCS', 'Biomass w/o CC', 'darkolivegreen2',
                  'Prm_Ene_Bio_w_CCS',  'Biomass w/ CC',  'darkolivegreen4',
                  'Prm_Ene_Hyd',        'Hydro',          'thistle2',
                  'Prm_Ene_Geo',        'Geothermal',     'peru',
                  'Prm_Ene_Win',        'Wind',           'lightskyblue3',
                  'Prm_Ene_Solar',      'Solar',          'lightsalmon',
                  'Prm_Ene_Hyp',        'Hydropower',     'azure2'
)

finene <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

sechyd <- tribble(~Variable, ~Legend, ~Color,
                  'Sec_Ene_Hyd_Gas_wo_CCS', 'Gas w/o CC',     'lightgoldenrod',
                  'Sec_Ene_Hyd_Gas_w_CCS',  'Gas w/ CC',      'lightgoldenrod3',
                  'Sec_Ene_Hyd_Bio_wo_CCS', 'Biomass w/o CC', 'darkolivegreen2',
                  'Sec_Ene_Hyd_Bio_w_CCS',  'Biomass w/ CC',  'darkolivegreen4',
                  'Sec_Ene_Hyd_Ele',        'Electricity',    'lightsteelblue'
)

eleprd <- tribble(~Variable, ~Legend, ~Color,
                  'Sec_Ene_Ele_Coa_wo_CC',  'Coal w/o CC',    'grey50',
                  'Sec_Ene_Ele_Coa_w_CCS',  'Coal w/ CC',     'grey30',
                  'Sec_Ene_Ele_Oil_wo_CC',  'Oil w/o CC',     'sandybrown',
                  'Sec_Ene_Ele_Oil_w_CCS',  'Oil w/ CC',      'tan3',
                  'Sec_Ene_Ele_Gas_wo_CC',  'Gas w/o CC',     'lightgoldenrod2',
                  'Sec_Ene_Ele_Gas_w_CCS',  'Gas w/ CC',      'lightgoldenrod3',
                  'Sec_Ene_Ele_Nuc',        'Nuclear',        'moccasin',
                  'Sec_Ene_Ele_Bio_wo_CC',  'Biomass w/o CC', 'darkolivegreen2',
                  'Sec_Ene_Ele_Bio_w_CCS',  'Biomass w/ CC',  'darkolivegreen4',
                  'Sec_Ene_Ele_Hyd',        'Hydro',          'thistle2',
                  'Sec_Ene_Ele_Geo',        'Geothermal',     'peru',
                  'Sec_Ene_Ele_Win',        'Wind',           'lightskyblue3',
                  'Sec_Ene_Ele_Solar',      'Solar',          'lightsalmon',
                  'Sec_Ene_Ele_Hyp',        'Hydrogen',       'azure2'
)

finind <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Ind_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_Ind_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Ind_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_Ind_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Ind_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Ind_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Ind_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Ind_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Ind_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Ind_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Ind_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

finbui <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Res_and_Com_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_Res_and_Com_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Res_and_Com_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_Res_and_Com_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Res_and_Com_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Res_and_Com_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Res_and_Com_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Res_and_Com_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Res_and_Com_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Res_and_Com_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Res_and_Com_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

fintra <- tribble(~Variable, ~Legend, ~Color,
                  'Fin_Ene_Tra_Liq_Oil',     'Oil',         'sandybrown',
                  'Fin_Ene_Tra_SolidsCoa',   'Coal',        'grey70',
                  'Fin_Ene_Tra_Gas',         'Gas',         'moccasin',
                  'Fin_Ene_Tra_SolidsBio',   'Biomass',     '#A9D65D',
                  'Fin_Ene_Tra_Liq_Bio',     'Biofuel',     '#DBFF70',
                  'Fin_Ene_Tra_Solar',       'Solar',       'lightsalmon',
                  'Fin_Ene_Tra_Ele',         'Electricity', 'lightsteelblue',
                  'Fin_Ene_Tra_Heat',        'Heat',        'salmon',
                  'Fin_Ene_Tra_Hyd',         'Hydrogen',    'thistle2',
                  'Fin_Ene_Tra_Liq_Hyd_syn', 'Synfuel',     'mediumorchid1',
                  'Fin_Ene_Tra_Gas_Hyd_syn', 'Syn methane', '#104E8B'
)

emisec <- tribble(~Variable, ~Legend, ~Color,
                  'Emi_CO2_Oth',                 'DACCS',              'thistle2',
                  'Emi_CO2_Ene_Sup',             'Energy Supply',      'moccasin',
                  'Emi_CO2_Ene_Dem_Ind',         'Industry',           'salmon',
                  'Emi_CO2_Ene_Dem_Res_and_Com', 'Buildings',          'lightskyblue3',
                  'Emi_CO2_Ene_Dem_Tra_Fre',     'Transport',          'darkolivegreen2',
                  'Emi_CO2_Ene_Dem_Tra_Pss',     'Transport',          'darkolivegreen2',
                  'Emi_CO2_Ene_Dem_Oth_Sec',     'Other demand',       'grey',
                  'Emi_CO2_Ene_Dem_AFO',         'AFOFI',              'paleturquoise3',
                  'Emi_CO2_Ind_Pro',             'Industrial process', 'sandybrown'
)

invsec <- tribble(~Variable, ~Legend, ~Color,
                  'Inv_Add_Ene_Dem_Ind',         'Industry',     'salmon',
                  'Inv_Add_Ene_Dem_Res_and_Com', 'Buildings',    'lightskyblue',
                  'Inv_Add_Ene_Dem_Tra',         'Transport',    'darkolivegreen2',
                  'Inv_Add_Ene_Sup_Hyd',         'Hydrogen',     'purple',
                  'Inv_Add_Ene_Sup_Ele',         'Electricity',  'red',
                  'Inv_Add_Ene_Sup_Oth',         'Other supply', 'moccasin',
                  'Inv_Add_CCS',                 'CCS',          'darkgoldenrod2'
)

SECTOR_META <- list(
  co2  = list(title = "CO2 balance",            unit = "Mt-CO2/yr"),
  emi  = list(title = "CO2 emission",           unit = "Mt-CO2/yr"),
  pri  = list(title = "Primary energy",         unit = "EJ/yr"),
  fin  = list(title = "Final energy",           unit = "EJ/yr"),
  hyd  = list(title = "Hydrogen production",    unit = "EJ/yr"),
  ele  = list(title = "Electricity production", unit = "EJ/yr"),
  ind  = list(title = "Industrial energy",      unit = "EJ/yr"),
  bui  = list(title = "Buildings energy",       unit = "EJ/yr"),
  tra  = list(title = "Transport energy",       unit = "EJ/yr"),
  prc  = list(title = "Carbon price",           unit = "US$/t-CO2"),
  cost = list(title = "Cum. energy sys. cost",  unit = if(IS_COST_PER_GDP) "% of GDP" else COST_ABS_Y_LABEL),
  inv  = list(title = "Cum. additional inv.",   unit = if(IS_INV_PER_GDP)  "% of GDP" else INV_ABS_Y_LABEL)
)

# ★ Ref + 各離脱シナリオの抽出マスターテーブルを自動生成
TARGET_SCENARIO_PAIRS <- bind_rows(
  DEF_SCENARIO_PAIRS %>%
    transmute(
      Scenario  = REF_SCENARIO_NAME,
      Region    = Region,
      Label     = Label,
      Scn_Type  = "Ref",
      X_Label   = if (X_LABEL_MODE == "generic") "Ref" else REF_SCENARIO_NAME
    ),
  DEF_SCENARIO_PAIRS %>%
    transmute(
      Scenario  = Scenario,
      Region    = Region,
      Label     = Label,
      Scn_Type  = "Wd",
      X_Label   = if (X_LABEL_MODE == "generic") "Wd" else Scenario
    )
)

# ポテンシャルデータの準備（co2カテゴリ用）
prepare_capacity_pairs <- function(pot_df) {
  pot_df %>%
    select(ME = 1, MK = 2, H = 3, value = 4) %>%
    mutate(ME = trimws(as.character(ME)), MK = trimws(as.character(MK)), H = as.numeric(as.character(H))) %>%
    filter(MK == "CCSE0", H == as.numeric(TARGET_YEAR)) %>%
    select(Region = ME, pot_val = value) %>%
    mutate(Plot_Value = -abs(as.numeric(pot_val)) / 1000)
}
capacity_pot1 <- prepare_capacity_pairs(dfpot1)

# =========================================================================
# 3. Ref & 離脱ペア抽出・データ集計関数（シェア・Group_Total計算込み）
# =========================================================================
get_defector_category_df <- function(sector_id) {
  yr_num <- as.numeric(TARGET_YEAR)
  
  df_base <- INPUT_DATA_FRAME %>%
    mutate(
      Scenario = trimws(as.character(Sc)),
      Region   = trimws(as.character(Sr)),
      Sv       = trimws(as.character(Sv)),
      Sy       = as.numeric(as.character(Sy)),
      value    = as.numeric(value)
    ) %>%
    inner_join(TARGET_SCENARIO_PAIRS, by = c("Scenario", "Region"))
  
  x_levels <- if (X_LABEL_MODE == "generic") {
    c("Ref", "Wd")
  } else {
    c(REF_SCENARIO_NAME, unique(DEF_SCENARIO_PAIRS$Scenario))
  }
  
  format_factors <- function(df) {
    df %>%
      mutate(
        Label    = factor(Label, levels = DEF_SCENARIO_PAIRS$Label),
        Scn_Type = factor(Scn_Type, levels = c("Ref", "Wd")),
        X_Label  = factor(X_Label, levels = x_levels)
      )
  }
  
  if (sector_id == "co2") {
    co2_map <- tribble(
      ~Variable,             ~Legend,        ~Direction,
      "Car_Cap_Dir_Air_Cap", "DAC",          "Up",
      "Car_Cap_Bio",         "BECCS",        "Up",
      "Car_Cap_Fos",         "Fossil CCS",   "Up",
      "Car_Cap_Ind_Pro",     "Industry CCS", "Up",
      "Trd_CO2_Imp_Vol",     "CO2 Import",   "Up",
      "Car_Seq_Geo_Sto",     "Storage",      "Down",
      "Car_Uti",             "Utilization",  "Down",
      "Trd_CO2_Exp_Vol",     "CO2 Export",   "Down"
    )
    res <- df_base %>%
      filter(Sy == yr_num, Sv %in% co2_map$Variable) %>%
      left_join(co2_map, by = c("Sv" = "Variable")) %>%
      group_by(Scenario, Region, Label, Scn_Type, X_Label, Legend, Direction) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        Plot_Value = if_else(Direction == "Down", -abs(Raw_Value), abs(Raw_Value)),
        Abs_Value  = abs(Raw_Value)
      ) %>%
      group_by(Scenario, Region, Label, Scn_Type, Direction) %>%
      mutate(
        Group_Total = sum(Abs_Value, na.rm = TRUE),
        Share_pct   = if_else(Group_Total > 0, 100 * Abs_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = co2_map$Legend)) %>%
      format_factors()
    return(res)
  }
  
  if (sector_id == "emi") {
    res <- df_base %>%
      filter(Sy == yr_num, Sv %in% emisec$Variable) %>%
      left_join(emisec, by = c("Sv" = "Variable")) %>%
      group_by(Scenario, Region, Label, Scn_Type, X_Label, Legend) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(Plot_Value = Raw_Value, Direction = "Net") %>%
      group_by(Scenario, Region, Label, Scn_Type) %>%
      mutate(
        Group_Total = sum(Raw_Value, na.rm = TRUE),
        Share_pct   = if_else(abs(Group_Total) > 1e-9, 100 * Raw_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = unique(emisec$Legend))) %>%
      format_factors()
    return(res)
  }
  
  if (sector_id %in% c("pri", "fin", "hyd", "ele", "ind", "bui", "tra")) {
    map_tbl <- switch(sector_id,
                      pri = priene, fin = finene, hyd = sechyd, ele = eleprd,
                      ind = finind, bui = finbui, tra = fintra
    )
    res <- df_base %>%
      filter(Sy == yr_num, Sv %in% map_tbl$Variable) %>%
      left_join(map_tbl, by = c("Sv" = "Variable")) %>%
      group_by(Scenario, Region, Label, Scn_Type, X_Label, Legend) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(Plot_Value = Raw_Value, Direction = "Supply/Demand") %>%
      group_by(Scenario, Region, Label, Scn_Type) %>%
      mutate(
        Group_Total = sum(Raw_Value, na.rm = TRUE),
        Share_pct   = if_else(Group_Total > 0, 100 * Raw_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = rev(map_tbl$Legend))) %>%
      format_factors()
    return(res)
  }
  
  if (sector_id == "prc") {
    res <- df_base %>%
      filter(Sy == yr_num, Sv == "Prc_Car") %>%
      group_by(Scenario, Region, Label, Scn_Type, X_Label) %>%
      summarise(Raw_Value = sum(value, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        Legend      = factor("Carbon Price"),
        Direction   = "Single",
        Plot_Value  = Raw_Value,
        Group_Total = Raw_Value,
        Share_pct   = 100
      ) %>%
      format_factors()
    return(res)
  }
  
  if (sector_id == "cost") {
    df_sub <- df_base %>%
      filter(Sv %in% c("GDP_MER", "Pol_Cos_Add_Tot_Ene_Sys_Cos"), Sy >= CUM_BASE_YEAR, Sy <= yr_num) %>%
      mutate(discount = 1 / (1 + DISCOUNT_RATE)^(Sy - CUM_BASE_YEAR))
    
    df_c <- df_sub %>% filter(Sv == "Pol_Cos_Add_Tot_Ene_Sys_Cos") %>%
      group_by(Scenario, Region, Label, Scn_Type, X_Label) %>%
      summarise(cum_cost = sum(value * discount, na.rm = TRUE), .groups = "drop")
    
    if (IS_COST_PER_GDP) {
      df_g <- df_sub %>% filter(Sv == "GDP_MER") %>%
        group_by(Scenario, Region, Label, Scn_Type, X_Label) %>%
        summarise(cum_gdp = sum(value * discount, na.rm = TRUE), .groups = "drop")
      df_c <- df_c %>% left_join(df_g, by = c("Scenario", "Region", "Label", "Scn_Type", "X_Label")) %>%
        mutate(val = if_else(cum_gdp > 0, 100 * cum_cost / cum_gdp, 0))
    } else {
      df_c <- df_c %>% mutate(val = cum_cost)
    }
    
    res <- df_c %>%
      mutate(
        Legend      = factor("Cum. Energy Sys. Cost"),
        Direction   = "Single",
        Raw_Value   = val,
        Plot_Value  = val,
        Group_Total = val,
        Share_pct   = 100
      ) %>%
      format_factors()
    return(res)
  }
  
  if (sector_id == "inv") {
    df_sub <- df_base %>%
      filter(Sv %in% c("GDP_MER", invsec$Variable), Sy >= CUM_BASE_YEAR, Sy <= yr_num) %>%
      mutate(discount = 1 / (1 + DISCOUNT_RATE)^(Sy - CUM_BASE_YEAR))
    
    df_i <- df_sub %>% filter(Sv %in% invsec$Variable) %>%
      left_join(invsec, by = c("Sv" = "Variable")) %>%
      group_by(Scenario, Region, Label, Scn_Type, X_Label, Legend) %>%
      summarise(cum_inv = sum(value * discount, na.rm = TRUE), .groups = "drop")
    
    if (IS_INV_PER_GDP) {
      df_g <- df_sub %>% filter(Sv == "GDP_MER") %>%
        group_by(Scenario, Region, Label, Scn_Type, X_Label) %>%
        summarise(cum_gdp = sum(value * discount, na.rm = TRUE), .groups = "drop")
      df_i <- df_i %>% left_join(df_g, by = c("Scenario", "Region", "Label", "Scn_Type", "X_Label")) %>%
        mutate(val = if_else(cum_gdp > 0, 100 * cum_inv / cum_gdp, 0))
    } else {
      df_i <- df_i %>% mutate(val = cum_inv)
    }
    
    res <- df_i %>%
      mutate(
        Raw_Value  = val,
        Plot_Value = val,
        Direction  = "Investment"
      ) %>%
      group_by(Scenario, Region, Label, Scn_Type) %>%
      mutate(
        Group_Total = sum(Raw_Value, na.rm = TRUE),
        Share_pct   = if_else(Group_Total > 0, 100 * Raw_Value / Group_Total, 0)
      ) %>%
      ungroup() %>%
      mutate(Legend = factor(Legend, levels = invsec$Legend)) %>%
      format_factors()
    return(res)
  }
  
  return(NULL)
}

# =========================================================================
# 4. Excel出力関数（数値・シェア・Ref比差分・Ref比倍率を自動出力）
# =========================================================================
export_defectors_comparison_excel <- function() {
  all_sector_ids <- names(SECTOR_META)
  excel_sheets   <- list()
  master_long    <- list()
  total_comp_all <- list()
  
  for (sec_id in all_sector_ids) {
    df_sec <- get_defector_category_df(sec_id)
    if (is.null(df_sec) || nrow(df_sec) == 0) next
    
    meta <- SECTOR_META[[sec_id]]
    
    # 1) 項目別の Ref vs Wd 比較表（数値・シェア・差分・倍率）
    comp_tbl <- df_sec %>%
      mutate(
        Region_Label = as.character(Label),
        Category     = as.character(Legend),
        Scn_Type     = as.character(Scn_Type)
      ) %>%
      select(Region = Region_Label, Category, Direction, Scn_Type, Value = Raw_Value, Share_pct) %>%
      pivot_wider(
        names_from  = Scn_Type,
        values_from = c(Value, Share_pct),
        values_fill = list(Value = 0, Share_pct = 0)
      )
    
    # 片側のシナリオにデータが存在しないカテゴリでもエラーにならないよう列を補完
    for (col_nm in c("Value_Ref", "Value_Wd", "Share_pct_Ref", "Share_pct_Wd")) {
      if (!col_nm %in% names(comp_tbl)) {
        comp_tbl[[col_nm]] <- 0
      }
    }
    
    comp_tbl <- comp_tbl %>%
      left_join(
        DEF_SCENARIO_PAIRS %>% select(Region = Label, Wd_Scenario = Scenario),
        by = "Region"
      ) %>%
      mutate(
        Year              = TARGET_YEAR,
        Sector_ID         = sec_id,
        Sector_Name       = meta$title,
        Unit              = meta$unit,
        Ref_Scenario      = REF_SCENARIO_NAME,
        Diff_Wd_minus_Ref = Value_Wd - Value_Ref,
        Share_Diff_pt     = Share_pct_Wd - Share_pct_Ref,
        Ratio_Wd_over_Ref = if_else(abs(Value_Ref) > 1e-9, Value_Wd / Value_Ref, NA_real_)
      ) %>%
      select(
        Year, Sector_ID, Sector_Name, Region, Ref_Scenario, Wd_Scenario,
        Direction, Category, Unit,
        Ref_Value = Value_Ref, Wd_Value = Value_Wd,
        Diff_Wd_minus_Ref, Ratio_Wd_over_Ref,
        Ref_Share_pct = Share_pct_Ref, Wd_Share_pct = Share_pct_Wd, Share_Diff_pt
      ) %>%
      arrange(factor(Region, levels = DEF_SCENARIO_PAIRS$Label), Direction, Category)
    
    master_long[[sec_id]]  <- comp_tbl
    excel_sheets[[sec_id]] <- comp_tbl
    
    # 2) 地域×Directionごとの合計値ベースの Ref vs Wd 比較表
    tot_tbl <- df_sec %>%
      mutate(
        Region_Label = as.character(Label),
        Scn_Type     = as.character(Scn_Type)
      ) %>%
      group_by(Region = Region_Label, Direction, Scn_Type) %>%
      summarise(Total_Val = sum(Raw_Value, na.rm = TRUE), .groups = "drop") %>%
      pivot_wider(
        names_from  = Scn_Type,
        values_from = Total_Val,
        values_fill = 0
      )
    
    for (col_nm in c("Ref", "Wd")) {
      if (!col_nm %in% names(tot_tbl)) {
        tot_tbl[[col_nm]] <- 0
      }
    }
    
    tot_tbl <- tot_tbl %>%
      left_join(
        DEF_SCENARIO_PAIRS %>% select(Region = Label, Wd_Scenario = Scenario),
        by = "Region"
      ) %>%
      mutate(
        Year              = TARGET_YEAR,
        Sector_ID         = sec_id,
        Sector_Name       = meta$title,
        Unit              = meta$unit,
        Ref_Scenario      = REF_SCENARIO_NAME,
        Diff_Wd_minus_Ref = Wd - Ref,
        Ratio_Wd_over_Ref = if_else(abs(Ref) > 1e-9, Wd / Ref, NA_real_)
      ) %>%
      select(
        Year, Sector_ID, Sector_Name, Region, Ref_Scenario, Wd_Scenario, Direction, Unit,
        Ref_Total = Ref, Wd_Total = Wd, Diff_Wd_minus_Ref, Ratio_Wd_over_Ref
      ) %>%
      arrange(factor(Region, levels = DEF_SCENARIO_PAIRS$Label), Direction)
    
    total_comp_all[[sec_id]] <- tot_tbl
  }
  
  if (length(master_long) > 0) {
    final_sheets <- c(
      list(
        "All_Categories_Long" = bind_rows(master_long),
        "Total_Comparison"    = bind_rows(total_comp_all)
      ),
      excel_sheets
    )
    xlsx_path <- file.path(output_dir, sprintf("Defectors_vs_Ref_Summary_%s.xlsx", TARGET_YEAR))
    write_xlsx(final_sheets, path = xlsx_path)
    message("Saved Defectors vs Ref Excel Summary: ", xlsx_path)
  }
}

# =========================================================================
# 5. パネル描画関数（地域ファセット × Ref/Def 並列比較）
# =========================================================================
make_defector_panel <- function(sector_id) {
  df_sec <- get_defector_category_df(sector_id)
  if (is.null(df_sec) || nrow(df_sec) == 0) {
    warning(sprintf("Category '%s' に該当データがありません。", sector_id))
    return(NULL)
  }
  
  meta <- SECTOR_META[[sector_id]]
  
  # コンソールへ積み上げ合計値と倍率を出力（Ref と Def を並べて比較）
  sum_tbl <- df_sec %>%
    group_by(Region = Label, Type = Scn_Type, Scenario) %>%
    summarise(
      Pos_Sum = round(sum(Plot_Value[Plot_Value > 0], na.rm = TRUE), 2),
      Neg_Sum = round(sum(Plot_Value[Plot_Value < 0], na.rm = TRUE), 2),
      Net_Sum = round(sum(Plot_Value, na.rm = TRUE), 2),
      .groups = "drop"
    ) %>%
    arrange(Region, Type)
  cat(sprintf("\n--- [%s] (%s) Ref vs Def Stack Summary (%s) ---\n", meta$title, meta$unit, TARGET_YEAR))
  print(as.data.frame(sum_tbl), row.names = FALSE)
  
  # 共通テーマ
  defector_theme <- theme_classic(base_size = 15) +
    theme(
      plot.title        = element_text(size = 18, face = "bold", hjust = 0.5, margin = margin(b = 10)),
      plot.tag          = element_text(size = 18, face = "bold"),
      plot.tag.position = c(0.02, 0.98),
      strip.text        = element_text(size = 15, face = "bold"),
      strip.background  = element_rect(fill = "#F2F4F4", color = "#CCCCCC"),
      panel.spacing     = unit(0.6, "lines"),
      axis.line.y       = element_line(color = "black", linewidth = 0.7),
      axis.line.x       = element_blank(),
      axis.ticks.x      = element_blank(),
      axis.title.x      = element_blank(),
      axis.title.y      = element_text(size = 15, face = "bold", margin = margin(r = 8)),
      axis.text.x       = element_text(
        size  = if (X_LABEL_MODE == "generic") 13 else 11,
        angle = if (X_LABEL_MODE == "generic") 0 else 45,
        hjust = if (X_LABEL_MODE == "generic") 0.5 else 1,
        face  = "bold",
        color = "black",
        margin = margin(t = 6)
      ),
      axis.text.y       = element_text(size = 13, color = "black"),
      legend.position   = "bottom",
      legend.title      = element_blank(),
      legend.text       = element_text(size = 12),
      legend.key.size   = unit(0.5, "cm"),
      plot.margin       = margin(12, 16, 12, 16)
    )
  
  # 1) CO2バランス
  if (sector_id == "co2") {
    cap_df <- TARGET_SCENARIO_PAIRS %>%
      left_join(capacity_pot1, by = "Region") %>%
      mutate(
        Label   = factor(Label, levels = DEF_SCENARIO_PAIRS$Label),
        X_Label = factor(X_Label, levels = levels(df_sec$X_Label))
      )
    
    co2_colors <- c(
      "DAC" = "#002060", "BECCS" = "#70AD47", "Fossil CCS" = "#A5A5A5", "Industry CCS" = "#EE3B3B",
      "CO2 Import" = "#1E90FF", "Storage" = "#F4B183", "Utilization" = "#7030A0", "CO2 Export" = "#FFC000"
    )
    
    p <- ggplot(df_sec, aes(x = X_Label, y = Plot_Value, fill = Legend)) +
      geom_bar(stat = "identity", position = position_stack(reverse = TRUE), width = 0.62, color = "black", linewidth = 0.3) +
      geom_hline(yintercept = 0, color = "black", linewidth = 0.7) +
      geom_point(data = cap_df, aes(x = X_Label, y = Plot_Value), inherit.aes = FALSE, color = "red", size = 3.2, shape = 18) +
      facet_grid(~ Label, scales = "free_x") +
      scale_fill_manual(values = co2_colors, limits = names(co2_colors), drop = FALSE) +
      guides(fill = guide_legend(ncol = 4, byrow = TRUE)) +
      labs(title = meta$title, y = meta$unit) +
      defector_theme
    return(p)
  }
  
  # 2) 積み上げ棒グラフ系（emi, pri, fin, hyd, ele, ind, bui, tra, inv）
  if (sector_id %in% c("emi", "pri", "fin", "hyd", "ele", "ind", "bui", "tra", "inv")) {
    map_tbl <- switch(sector_id,
                      emi = emisec, pri = priene, fin = finene, hyd = sechyd, ele = eleprd,
                      ind = finind, bui = finbui, tra = fintra, inv = invsec
    )
    c_map <- setNames(unique(map_tbl$Color), unique(map_tbl$Legend))
    lvls  <- if (sector_id %in% c("emi", "inv")) unique(map_tbl$Legend) else rev(map_tbl$Legend)
    
    has_neg <- any(df_sec$Plot_Value < 0, na.rm = TRUE)
    
    p <- ggplot(df_sec, aes(x = X_Label, y = Plot_Value, fill = Legend)) +
      geom_bar(stat = "identity", position = "stack", width = 0.62, color = "black", linewidth = 0.3) +
      geom_hline(yintercept = 0, color = "black", linewidth = 0.7) +
      facet_grid(~ Label, scales = "free_x") +
      scale_fill_manual(values = c_map, limits = lvls, drop = FALSE) +
      guides(fill = guide_legend(ncol = 3, byrow = TRUE)) +
      labs(title = meta$title, y = meta$unit) +
      defector_theme
    
    if (!has_neg) {
      p <- p + scale_y_continuous(expand = expansion(mult = c(0.05, 0.08)))
    }
    return(p)
  }
  
  # 3) 単一棒グラフ系（prc, cost）
  p <- ggplot(df_sec, aes(x = X_Label, y = Plot_Value, fill = Scn_Type)) +
    geom_bar(stat = "identity", width = 0.62, color = "black", linewidth = 0.3) +
    geom_hline(yintercept = 0, color = "black", linewidth = 0.7) +
    facet_grid(~ Label, scales = "free_x") +
    scale_fill_manual(values = c("Ref" = "#7F8C8D", "Wd" = "#155E75"), guide = "none") +
    labs(title = meta$title, y = meta$unit) +
    defector_theme
  return(p)
}

# =========================================================================
# 6. 実行・Excel出力 ＆ Patchwork結合
# =========================================================================
if (EXPORT_EXCEL) {
  export_defectors_comparison_excel()
}

panel_list <- list()
for (cat_id in TARGET_CATEGORIES) {
  p <- make_defector_panel(cat_id)
  if (!is.null(p)) {
    panel_list[[cat_id]] <- p
  }
}

if (length(panel_list) > 0) {
  actual_ncol <- min(PANEL_NCOL, length(panel_list))
  
  combined_defector_plot <- wrap_plots(panel_list, ncol = actual_ncol) +
    plot_annotation(
      tag_levels = "a",
      theme = theme(
        plot.tag = element_text(size = 18, face = "bold")
      )
    )
  
  print(combined_defector_plot)
  
  cats_str <- paste(TARGET_CATEGORIES, collapse = "_")
  out_file <- file.path(output_dir, sprintf("Defectors_vs_Ref_%s_%s.png", cats_str, TARGET_YEAR))
  ggsave(
    filename  = out_file,
    plot      = combined_defector_plot,
    width     = IMAGE_WIDTH,
    height    = IMAGE_HEIGHT,
    dpi       = IMAGE_DPI,
    bg        = "white",
    limitsize = FALSE
  )
  message("\nSaved Defectors vs Ref Comparison Plot: ", out_file)
}