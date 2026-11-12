#CO2フロー(容量異なる対応版)

# =========================================================================
# 1. 設定 (パラメータ) - 初心者でもここを変更すればOK
# =========================================================================
INPUT_DATA_FRAME <- df_plotall2 

FACET_NCOL   <- 8  
IMAGE_WIDTH  <- 20        
IMAGE_HEIGHT <- 12        
IMAGE_DPI    <- 300       

# 🎛️ 【y軸スイッチ】
IS_Y_AXIS_FREE <- TRUE  

# 🎛️ 【ポテンシャルデータ切り替えスイッチ】
# dfpot2 を適用したい特定のシナリオ名をここに指定します（複数指定も可能）
POT2_TARGET_SCENARIOS <- c("US_LimCCS")
POT3_TARGET_SCENARIOS <- c("US_LotCCS")

# =========================================================================
# 2. データ加工パート (容量ポテンシャル & メインデータ)
# =========================================================================

# 2.1 貯留容量ポテンシャルデータの準備関数
# (コードの重複を避けるため、dfpot1 / dfpot2 のどちらにも使えるように共通関数化)
prepare_capacity_data <- function(pot_df) {
  pot_df %>%
    select(ME = 1, MK = 2, H = 3, value = 4) %>%
    mutate(
      ME = str_trim(as.character(ME)), 
      MK = str_trim(as.character(MK)), 
      H  = as.numeric(as.character(H))
    ) %>%
    filter(MK == "CCSE0", ME %in% TARGET_REGIONS, H %in% TARGET_YEARS) %>%
    select(Sr = ME, Sy = H, value = value) %>%
    mutate(
      Sr         = factor(Sr, levels = TARGET_REGIONS),
      Plot_Value = -abs(value)/1000
    )
}

# 事前に dfpot1 と dfpot2 の両方を基本加工しておく
capacity_data_pot1 <- prepare_capacity_data(dfpot1)
#capacity_data_pot2 <- prepare_capacity_data(dfpot2)
#capacity_data_pot3 <- prepare_capacity_data(dfpot3)

# 2.2 メインデータの準備
TARGET_VARIABLES <- c(
  "CCUSGeo_Sto_Dir_Air_Cap", "CCUSGeo_Sto_Bio", "CCUSGeo_Sto_Fos", "CCUSGeo_Sto_Ind_Pro",
  "CCUSUti_Ene_Dir_Air_Cap", "CCUSUti_Ene_Bio", "CCUSUti_Ene_Fos", "CCUSUti_Ene_Ind_Pro",
  "Trd_CO2_Imp_Vol",
  
  "Car_Seq_Geo_Sto", 
  "Car_Uti",  
  "Trd_CO2_Exp_Vol"  
)

plot_data_prepared <- INPUT_DATA_FRAME %>% 
  select(Sc = Sc, Sr = Sr, Sv = Sv, Sy = Sy, value = value) %>%
  mutate(
    Sc = as.character(Sc),
    Sr = as.character(Sr),
    Sv = str_trim(as.character(Sv)), 
    Sy = as.numeric(as.character(Sy))
  )

processed_data <- plot_data_prepared %>%
  filter(
    Sy %in% TARGET_YEARS,
    Sc %in% TARGET_SCENARIOS,
    Sr %in% TARGET_REGIONS,
    Sv %in% TARGET_VARIABLES  
  ) %>%
  mutate(
    Sr = factor(Sr, levels = TARGET_REGIONS),
    Sc = factor(Sc, levels = TARGET_SCENARIOS),
    
    Direction = if_else(Sv %in% c("Car_Seq_Geo_Sto", "Car_Uti", "Trd_CO2_Exp_Vol"), "Down", "Up"),
    Plot_Value = if_else(Direction == "Down", -abs(value), abs(value)),
    
    Plot_Label = factor(Sv, levels = TARGET_VARIABLES)
  )


# =========================================================================
# 3. 🛠️ 自動描画・複数年ループ処理パート
# =========================================================================

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

unique_years <- sort(intersect(unique(processed_data$Sy), TARGET_YEARS))

for (target_year in unique_years) {
  
  cat("\n==========================================\n")
  cat("Processing Flow Plot for Year:", target_year, "\n")
  cat("==========================================\n")
  
  year_data <- processed_data %>% filter(Sy == target_year)
  if(nrow(year_data) == 0) next
  
  # -------------------------------------------------------------------------
  # ✨ 【新設】シナリオごとに適用するポテンシャルデータを動的に切り替えて結合する
  # -------------------------------------------------------------------------
  year_capacity_list <- list()
  
  for (scn in TARGET_SCENARIOS) {
    # 現在のシナリオが、特定の条件（POT2_TARGET_SCENARIOS）に含まれるかで分岐
    if (scn %in% POT2_TARGET_SCENARIOS) {
      target_pot <- capacity_data_pot2
    } else if  (scn %in% POT3_TARGET_SCENARIOS) {
      target_pot <- capacity_data_pot3
    }else{ 
      target_pot <- capacity_data_pot1
    }
    
    # 対象年のデータを抽出し、該当シナリオ名を付与してリストに蓄積
    scn_pot <- target_pot %>% 
      filter(Sy == target_year) %>% 
      mutate(Sc = scn)
    
    year_capacity_list[[scn]] <- scn_pot
  }
  
  # リストに溜まった各シナリオのポテンシャルデータを1つに縦結合
  year_capacity_combined <- bind_rows(year_capacity_list) %>% 
    mutate(Sc = factor(Sc, levels = TARGET_SCENARIOS))
  
  # -------------------------------------------------------------------------
  # デザインマッピング
  # -------------------------------------------------------------------------
  color_palette <- c(
    "Trd_CO2_Imp_Vol"         = "#1E90FF", 
    "Trd_CO2_Exp_Vol"         = "#FFC000",
    "CCUSGeo_Sto_Dir_Air_Cap" = "#002060", "CCUSUti_Ene_Dir_Air_Cap" = "#002060",
    "CCUSGeo_Sto_Bio"         = "#70AD47", "CCUSUti_Ene_Bio"         = "#70AD47",
    "CCUSGeo_Sto_Fos"         = "#A5A5A5", "CCUSUti_Ene_Fos"         = "#A5A5A5",
    "CCUSGeo_Sto_Ind_Pro"     = "#EE3B3B", "CCUSUti_Ene_Ind_Pro"     = "#EE3B3B",
    "Car_Seq_Geo_Sto"         = "#F4B183", 
    "Car_Uti"                 = "#7030A0"  
  )
  
  border_palette <- c(
    "Trd_CO2_Imp_Vol"         = "transparent", "Trd_CO2_Exp_Vol"         = "transparent",
    "CCUSGeo_Sto_Dir_Air_Cap" = "transparent", "CCUSUti_Ene_Dir_Air_Cap" = "#001030",
    "CCUSGeo_Sto_Bio"         = "transparent", "CCUSUti_Ene_Bio"         = "#385723",
    "CCUSGeo_Sto_Fos"         = "transparent", "CCUSUti_Ene_Fos"         = "#595959",
    "CCUSGeo_Sto_Ind_Pro"     = "transparent", "CCUSUti_Ene_Ind_Pro"     = "#1F4E79",
    "Car_Seq_Geo_Sto"         = "transparent", "Car_Uti"                 = "transparent"
  )
  
  year_data <- year_data %>%
    mutate(
      Plot_Alpha = if_else(str_detect(Sv, "CCUSUti_Ene"), 0.5, 1.0),
      Plot_Size  = if_else(str_detect(Sv, "CCUSUti_Ene"), 0.4, 0.1)
    )
  
  auto_alpha  = if_else(str_detect(TARGET_VARIABLES, "CCUSUti_Ene"), 0.5, 1.0)
  auto_linewidth = if_else(str_detect(TARGET_VARIABLES, "CCUSUti_Ene"), 0.5, 0)
  auto_color  = border_palette[TARGET_VARIABLES]
  
  # -------------------------------------------------------------------------
  # グラフ描画
  # -------------------------------------------------------------------------
  p <- ggplot() +
    geom_bar(data = year_data, 
             aes(x = Sc, y = Plot_Value, fill = Plot_Label, color = Plot_Label, 
                 alpha = Plot_Alpha, linewidth = Plot_Size),
             stat = "identity", 
             position = position_stack(reverse = TRUE), 
             width = 0.55) +
    
    scale_alpha_identity() +
    scale_linewidth_identity() +
    
    geom_hline(yintercept = 0, color = "black", linewidth = 0.5) +
    
    # ★【修正箇所】事前にシナリオごとで分岐させて作成した「year_capacity_combined」を使用
    geom_point(data = year_capacity_combined, 
               aes(x = Sc, y = Plot_Value), 
               color = "red", size = 3, shape = 18) + 
    
    scale_fill_manual(
      values = color_palette,
      labels = c(
        "CCUSGeo_Sto_Dir_Air_Cap" = "DAC (For Sto)",
        "CCUSUti_Ene_Dir_Air_Cap" = "DAC (For Uti)",
        "CCUSGeo_Sto_Bio"         = "BEC (FOr Sto)",
        "CCUSUti_Ene_Bio"         = "BEC (For Uti)",
        "CCUSGeo_Sto_Fos"         = "Cap Fos (For Sto)",
        "CCUSUti_Ene_Fos"         = "Cap Fos (For Uti)",
        "CCUSGeo_Sto_Ind_Pro"     = "Cap Ind Pro (For Sto)",
        "CCUSUti_Ene_Ind_Pro"     = "Cap Ind Pro (For Uti)",
        "Trd_CO2_Imp_Vol"         = "Import",
        "Car_Seq_Geo_Sto"         = "Storage",
        "Car_Uti"                 = "Utilization",
        "Trd_CO2_Exp_Vol"         = "Export"
      ),
      drop = FALSE 
    ) +
    
    scale_color_manual(values = border_palette, guide = "none") +
    
    guides(
      fill = guide_legend(
        ncol = 3, 
        override.aes = list(
          alpha     = auto_alpha,
          color     = auto_color,
          linewidth = auto_linewidth
        )
      )
    ) +
    
    labs(
      #title = paste0("図 9  CO2 回収供給(上)と処理消費(下)のバランス (", target_year, "年)"),
      x = "シナリオ", y = "Mt-CO2", fill = "区分"
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(hjust = 0.5, size = 16, face = "bold", margin = margin(b = 15)),
      strip.text       = element_text(size = 12, face = "bold"),
      panel.spacing    = unit(1.5, "lines"),
      panel.grid.minor = element_blank(),
      axis.text.x      = element_text(angle = 45, hjust = 1),
      legend.position  = "bottom",
      legend.box       = "horizontal"
    )
  
  if (IS_Y_AXIS_FREE) {
    p <- p + facet_wrap(~ Sr, ncol = FACET_NCOL, scales = "free_y")
    file_suffix <- "_freeY"
  } else {
    p <- p + facet_wrap(~ Sr, ncol = FACET_NCOL) 
    file_suffix <- "_fixedY"
  }
  
  file_name<- file.path(output_dir, paste0("CO2_Report_Balance_", target_year, file_suffix, ".png"))
  ggsave(filename = file_name, plot = p, width = IMAGE_WIDTH, height = IMAGE_HEIGHT, dpi = IMAGE_DPI, bg = "white")
  message(paste("Successfully Saved:", file_name))
  
  print(p)
}




#CO2貿易★★★★★★★★★★★★★★★★★★★★★★★★
# ==========================================
# 0. パラメータ設定 (初心者でもここを変更すればOK)
# ==========================================
# ★ 複数のシナリオを自由に指定可能


# ★ 複数の年を指定可能
#target_years     <- c("2030", "2040", "2050", "2075", "2100") 
target_years     <- c("2050") 

# ★ 貿易種別の指定
target_types     <- c("CCSR1", "CCSR2", "CCUR1", "CCUR2")

# デザイン・出力設定
val_threshold    <- 0.0000001 
single_fig_width <- 1200 # 1枚あたりの横幅基準
node_padding     <- 15   
node_thickness   <- 40  
legend_columns   <- 2    # 凡例の列数


# ==========================================
# 0. 共通ライブラリ読み込み
# ==========================================


# ラベルと色の定義
type_labels       <- c("CCSR1" = "CCS (Pipeline)", "CCSR2" = "CCS (Ship)", 
                       "CCUR1" = "CCU (Pipeline)", "CCUR2" = "CCU (Ship)")
type_colors_v     <- c("CCSR1" = "#1f77b4", "CCSR2" = "#00BFFF", 
                       "CCUR1" = "#ff7f0e", "CCUR2" = "#d62728")


# ==========================================
# 1. データ読み込みと共通カラーマップの作成
# ==========================================
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)


colnames(df_trade)[1:6] <- c("Scenario", "Type", "Import_Region", "Export_Region", "Year", "Value")

# --- 全データからユニークな地域を抽出して色を固定する ---
all_regions <- unique(c(as.character(df_trade$Import_Region), as.character(df_trade$Export_Region))) %>% sort()
reg_colors <- scales::hue_pal()(length(all_regions))

# 貿易種別の色と地域の色の対応表を統合
full_color_map <- c(type_colors_v, setNames(reg_colors, all_regions))

# JavaScript用のカラースケール文字列を事前に1つ作成
common_color_scale <- sprintf('d3.scaleOrdinal().domain(%s).range(%s)', 
                              paste0('["', paste(names(full_color_map), collapse = '","'), '"]'),
                              paste0('["', paste(full_color_map, collapse = '","'), '"]'))


# ==========================================
# 2. 単体図作成関数 (HTMLコンポーネント生成)
# ==========================================
get_sankey_component <- function(full_data, scn, yr, color_scale_js) {
  
  df_filtered <- full_data %>% 
    mutate(across(c(Scenario, Year, Import_Region, Export_Region, Type), as.character)) %>%
    filter(Scenario == scn, Year == yr, Value > val_threshold, Type %in% target_types)
  
  if(nrow(df_filtered) == 0) return(NULL)
  
  total_trade_val <- sum(df_filtered$Value, na.rm = TRUE)
  
  # --- データ処理 ---
  cur_exp <- unique(df_filtered$Export_Region)
  cur_imp <- unique(df_filtered$Import_Region)
  both_reg <- sort(intersect(cur_exp, cur_imp))
  only_exp <- sort(setdiff(cur_exp, both_reg))
  only_imp <- sort(setdiff(cur_imp, both_reg))
  
  links <- df_filtered %>%
    mutate(
      source_id = if_else(Export_Region %in% only_exp, paste0(Export_Region, "_L"), paste0(Export_Region, "_M")),
      target_id = if_else(Import_Region %in% only_imp, paste0(Import_Region, "_R"), paste0(Import_Region, "_M"))
    ) %>%
    mutate(target_id = if_else(source_id == target_id, paste0(Import_Region, "_M_out"), target_id))
  
  reg_totals <- df_filtered %>%
    group_by(Export_Region) %>% summarise(v = sum(Value)) %>% rename(reg = Export_Region) %>%
    bind_rows(df_filtered %>% group_by(Import_Region) %>% summarise(v = sum(Value)) %>% rename(reg = Import_Region)) %>%
    group_by(reg) %>% summarise(total_v = sum(v))
  
  nodes_names <- unique(c(links$source_id, links$target_id))
  nodes <- data.frame(name = nodes_names, stringsAsFactors = FALSE) %>%
    mutate(display_name = gsub("_[LMR].*$", "", name)) %>%
    left_join(reg_totals, by = c("display_name" = "reg")) %>%
    mutate(label_with_val = sprintf("%s (%.1f)", display_name, total_v), group = display_name)
  
  links$IDsource <- match(links$source_id, nodes$name) - 1
  links$IDtarget <- match(links$target_id, nodes$name) - 1
  
  # 高さと密度の計算
  calc_h <- max(1000, nrow(nodes) * 32) 
  
  sn <- sankeyNetwork(Links = as.data.frame(links), Nodes = as.data.frame(nodes),
                      Source = "IDsource", Target = "IDtarget", Value = "Value", 
                      NodeID = "label_with_val", NodeGroup = "group", LinkGroup = "Type",
                      colourScale = color_scale_js, fontSize = 25, nodeWidth = node_thickness,
                      nodePadding = node_padding, sinksRight = FALSE, 
                      width = "100%", height = calc_h)
  
  return(tags$div(
    style = "flex: 1; width: 100%; padding: 0 5px; margin: 0;", 
    tags$div(style="text-align:center; margin: 0; border-bottom: 3px solid #333;",
             tags$span(style="font-size: 60px; font-weight: bold;", yr)),
    tags$div(style = "text-align:center; font-size: 32px; margin-bottom: 5px; color: #444;",
             sprintf("Total: %.1f MtCO2/yr", total_trade_val)),
    tags$div(style = "display: flex; justify-content: space-between; font-size: 32px; font-weight: bold; color: #666; padding: 0 15px;",
             tags$div("EXPORT"), tags$div("IMPORT")),
    tags$div(style = "margin-top: -10px;", sn)
  ))
}


# ==========================================
# 3. 🔁 シナリオ × 年の二重ループ実行と個別ファイル出力
# ==========================================

# 共通の凡例HTMLパーツを作成
legend_html <- tags$div(
  style = "margin-top: 20px; padding: 20px; border-top: 2px solid #ddd; width: 100%;",
  tags$div(
    style = sprintf("display: grid; grid-template-columns: repeat(%d, auto); justify-content: center; gap: 20px 60px;", legend_columns),
    lapply(names(type_labels), function(t) {
      tags$div(
        style = "display: flex; align-items: center; font-size: 32px; font-weight: bold;",
        tags$div(style = sprintf("width: 35px; height: 35px; background-color: %s; margin-right: 15px; flex-shrink: 0;", type_colors_v[t])),
        tags$span(type_labels[t])
      )
    })
  )
)

# シナリオのループ
for (scn in target_scenarios) {
  
  # 年のループ
  for (yr in target_years) {
    
    cat("\n==================================================\n")
    cat(sprintf(" Generating Sankey Diagram [%s] Year: %s\n", scn, yr))
    cat("==================================================\n")
    
    # 単体グラフコンポーネントの取得
    p_sankey <- get_sankey_component(df_trade, scn, yr, common_color_scale)
    
    if (!is.null(p_sankey)) {
      
      # 単体用のWebページ全体コンテナ
      page_content <- tags$div(
        style = "background: #ffffff; padding: 10px; width: 100%; font-family: sans-serif;",
        tags$div(style = "display: flex; flex-direction: column; align-items: center; width: 100%;",
                 p_sankey),
        legend_html
      )
      
      # ✨ ファイル名にシナリオ名と年を動的に含める (例: glo_CO2trade_2030.html)
      file_base <- sprintf("glo_%s_%s", scn, yr)
      html_file <- file.path(output_dir, paste0(file_base, ".html"))
      png_file  <- file.path(output_dir, paste0(file_base, ".png"))
      
      # HTMLの書き出し
      save_html(page_content, file = html_file)
      message(sprintf("HTML作成完了: %s", html_file))
      
      # 画像出力
      tryCatch({
        webshot2::webshot(url = html_file, file = png_file, 
                          vwidth = single_fig_width + 100, vheight = 2500, 
                          zoom = 2, delay = 8)
        message(sprintf("PNG作成完了: %s", png_file))
      }, error = function(e) { 
        message(sprintf("シナリオ %s / 年 %s のPNG作成に失敗しました: %s", scn, yr, e$message)) 
      })
      
    } else {
      warning(sprintf("シナリオ: %s / 年: %s に合致する貿易データが閾値を超えて存在しないため、出力はスキップされました。", scn, yr))
    }
  }
}

#水素キャリアまとめ# ==========================================
# ★設定エリア
# ==========================================

# パス・ファイル設定
param_name       <- "trade_merged"                    

# 複数のエネルギーキャリアをまとめて指定
target_types     <- c("SYMR1", "SYMR2", "SYFR1", "NH3R1", "MCHR1")

# キャリアごとのラベル定義
type_labels      <- c(
  "SYMR1" = "Synthetic methane (pipeline)", 
  "SYMR2" = "Synthetic methane (ship)",
  "SYFR1" = "Synfuel",
  "NH3R1" = "Ammonia",
  "MCHR1" = "Hydrogen"
)

# キャリアごとのカラー定義（リンクの色）
type_colors_v    <- c(
  "SYMR1" = "darkgreen",      
  "SYMR2" = "yellowgreen",
  "SYFR1" = "#00BFFF",
  "NH3R1" = "#ff7f0e",
  "MCHR1" = "#2ca02c"
)

# デザイン設定
val_threshold    <- 0.000001  
single_fig_width <- 850  
node_padding     <- 50     
node_thickness   <- 30  

# 1行あたりに配置するグラフの最大列数（これを超えると別ファイルに分割）
max_cols         <- 10  

# ==========================================
# 1. 単体図作成関数 (キャリア別内訳の追加対応版)
# ==========================================
get_sankey_component <- function(full_data, scn, yr) {
  
  df_filtered <- full_data %>% 
    mutate(across(c(Scenario, Year, Export_Region, Import_Region, Type), as.character)) %>%
    filter(Scenario == scn, Year == yr, Value > val_threshold, Type %in% target_types)
  
  if(nrow(df_filtered) == 0) return(NULL)
  
  # 貿易総量の計算
  total_trade_val <- sum(df_filtered$Value, na.rm = TRUE)
  
  # 各エネルギーキャリアごとの貿易量を計算
  carrier_summary <- df_filtered %>%
    group_by(Type) %>%
    summarise(v = sum(Value, na.rm = TRUE), .groups = "drop")
  
  # 役割判定
  cur_exp <- unique(df_filtered$Export_Region)
  cur_imp <- unique(df_filtered$Import_Region)
  both_reg <- sort(intersect(cur_exp, cur_imp))
  only_exp <- sort(setdiff(cur_exp, both_reg))
  only_imp <- sort(setdiff(cur_imp, both_reg))
  
  # リンク作成
  links <- df_filtered %>%
    mutate(
      source_id = if_else(Export_Region %in% only_exp, paste0(Export_Region, "_L"), paste0(Export_Region, "_M")),
      target_id = if_else(Import_Region %in% only_imp, paste0(Import_Region, "_R"), paste0(Import_Region, "_M"))
    ) %>%
    mutate(target_id = if_else(source_id == target_id, paste0(Import_Region, "_M_out"), target_id))
  
  # 各ノードの合計量
  reg_totals <- df_filtered %>%
    group_by(Export_Region) %>% summarise(v = sum(Value)) %>% rename(reg = Export_Region) %>%
    bind_rows(df_filtered %>% group_by(Import_Region) %>% summarise(v = sum(Value)) %>% rename(reg = Import_Region)) %>%
    group_by(reg) %>% summarise(total_v = sum(v))
  
  # ノード定義
  nodes_names <- unique(c(links$source_id, links$target_id))
  nodes <- data.frame(name = nodes_names, stringsAsFactors = FALSE) %>%
    mutate(display_name = gsub("_[LMR].*$", "", name)) %>%
    left_join(reg_totals, by = c("display_name" = "reg")) %>%
    mutate(label_with_val = sprintf("%s (%.2f)", display_name, total_v), group = display_name)
  
  links$IDsource <- match(links$source_id, nodes$name) - 1
  links$IDtarget <- match(links$target_id, nodes$name) - 1
  
  # カラー設定
  all_reg_names <- unique(nodes$display_name)
  reg_colors <- scales::hue_pal()(length(all_reg_names))
  color_map  <- c(type_colors_v, setNames(reg_colors, all_reg_names))
  
  color_scale_js <- sprintf('d3.scaleOrdinal().domain(%s).range(%s)', 
                            paste0('["', paste(names(color_map), collapse = '","'), '"]'),
                            paste0('["', paste(color_map, collapse = '","'), '"]'))
  
  # 描画
  calc_h <- max(800, nrow(nodes) * 35)
  sn <- sankeyNetwork(Links = as.data.frame(links), Nodes = as.data.frame(nodes),
                      Source = "IDsource", Target = "IDtarget", Value = "Value", 
                      NodeID = "label_with_val", NodeGroup = "group", LinkGroup = "Type",
                      colourScale = color_scale_js, fontSize = 20, nodeWidth = node_thickness,
                      nodePadding = node_padding, sinksRight = FALSE, 
                      width = single_fig_width, height = calc_h)
  
  # 各キャリアの内訳表示用HTMLタグの生成
  carrier_tags <- lapply(intersect(names(type_labels), carrier_summary$Type), function(t) {
    val <- carrier_summary$v[carrier_summary$Type == t]
    tags$div(style = "font-size: 13px; color: #444; margin: 2px 0; display: inline-block; margin-right: 15px;",
             tags$span(style = sprintf("display: inline-block; width: 10px; height: 10px; background-color: %s; margin-right: 4px; border-radius: 50%%;", type_colors_v[t])),
             sprintf("%s: %.2f EJ", type_labels[t], val))
  })
  
  # コンポーネント組み立て
  return(tags$div(
    style = sprintf("width: %dpx; padding: 10px; border: 2px solid #eee; margin: 10px; background: white; border-radius:10px; box-shadow: 2px 2px 10px rgba(0,0,0,0.05);", single_fig_width),
    tags$h2(scn, style="text-align:center; background:#333; color:white; padding:10px; border-radius:5px 5px 0 0; margin-top:0;"),
    
    # 総量およびキャリア別内訳の表示エリア
    tags$div(style = "text-align:center; padding: 10px; background:#f8f9fa; border-bottom: 1px solid #ddd; margin-bottom:10px;",
             tags$div(
               tags$span(style="font-size: 15px; color: #666;", "Total Trade: "),
               tags$span(style="font-size: 22px; font-weight: bold; color: #d63384;", sprintf("%.2f EJ/yr", total_trade_val))
             ),
             # キャリア別の内訳をここに挿入
             tags$div(style = "margin-top: 8px; border-top: 1px dashed #ccc; padding-top: 6px;",
                      carrier_tags)
    ),
    
    # 左右ラベル
    tags$div(style = "display: flex; justify-content: space-between; font-weight: bold; font-size: 18px; border-bottom: 2px solid #888; margin-bottom: 5px; padding: 0 10px; font-family: sans-serif;",
             tags$div("Export Only"), tags$div("Import Only")),
    sn
  ))
}

# ==========================================
# 2. 実行ループ (列数指定 & 複数ファイル分割対応)
# ==========================================
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

colnames(df_trade)[1:6] <- c("Scenario", "Type", "Export_Region", "Import_Region", "Year", "Value")

for (yr in target_years) {
  plots_list <- list()
  for (scn in target_scenarios) {
    p <- get_sankey_component(df_trade, scn, yr)
    if(!is.null(p)) plots_list[[scn]] <- p
  }
  
  if(length(plots_list) > 0) {
    # 複数キャリア用の統合凡例を作成
    legend_items <- lapply(intersect(names(type_labels), target_types), function(t) {
      tags$span(style = "margin: 0 15px; font-size:16px; font-weight:bold; display:inline-block;",
                tags$span(style = sprintf("display: inline-block; width: 16px; height: 16px; background-color: %s; vertical-align:middle; border-radius:3px;", type_colors_v[t])),
                tags$span(style="margin-left:6px;", type_labels[t]))
    })
    
    # max_cols ごとにグループ（チャンク）に分割
    plot_chunks <- split(plots_list, ceiling(seq_along(plots_list) / max_cols))
    
    for (i in seq_along(plot_chunks)) {
      chunk_plots <- plot_chunks[[i]]
      
      page_content <- tags$div(
        style = "background: #f0f2f5; padding: 30px; min-width: fit-content; font-family: sans-serif;",
        
        # 凡例（最上部に配置）
        tags$div(style = "text-align: center; margin-bottom: 30px;",
                 tags$div(style = "display:inline-block; background:white; padding:15px 30px; border-radius:50px; box-shadow: 0 4px 6px rgba(0,0,0,0.1);",
                          legend_items)),
        
        # 横並びコンテナ
        tags$div(style = "display: flex; flex-direction: row; flex-wrap: wrap; align-items: flex-start; justify-content: center;",
                 chunk_plots)
      )
      
      file_suffix <- if(length(plot_chunks) > 1) paste0("_part", i) else ""
      html_file <- file.path(output_dir, paste0("Multi_Carriers_", yr, file_suffix, ".html"))
      png_file  <- file.path(output_dir, paste0("Multi_Carriers_", yr, file_suffix, ".png"))
      
      save_html(page_content, file = html_file)
      
      current_cols <- length(chunk_plots)
      total_width <- (single_fig_width + 50) * current_cols + 150
      
      tryCatch({
        webshot2::webshot(url = html_file, file = png_file, 
                          vwidth = total_width, vheight = 1350, 
                          zoom = 2, delay = 8)
        message(sprintf("Year %s (Part %d): 統合サンキー図のPNG作成完了", yr, i))
      }, error = function(e) { 
        message("PNG作成失敗: ", e$message) 
      })
    }
  }
}

shell.exec(output_dir)
