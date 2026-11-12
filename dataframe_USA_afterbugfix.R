#統合版
library(gamstransfer)
library(ggplot2)
library(readxl)
library(tidyverse)
library(patchwork)
library(dplyr)
library(grid) # 共通ラベル作成に必要

library(tidyr)

library(readxl)


library(htmltools)
library(scales)


library(ggalluvial)

library(networkD3)
library(htmlwidgets)
library(webshot2)

TARGET_SCENARIOS <-c("Baseline","Ref", "US_Def","US_Def_LimBECCU", "US_Def_LimFosCCU")
target_scenarios <-c("Baseline","Ref", "US_Def","US_Def_LimBECCU", "US_Def_LimFosCCU")
TARGET_SCENARIOS <-c("Ref", "US_Def","US_Def_LimBECCU", "US_Def_LimFosCCU")
target_scenarios <-c("Ref", "US_Def","US_Def_LimBECCU", "US_Def_LimFosCCU")
TARGET_YEARS     <- c(2050) 

regions_list <- c("World","JPN", "CHN","IND","IDN","KOR", "THA", "MYS","VNM", 
                  "XE10","XE15","XE3","ZAF","USA","MEX","TUR",
                  "AUS","XAF","XEWI","XENI","XEEI","XOC",
                  "XSE","XSA","XEA","XCS","XME","CAN","RUS","BRA","XLM","XNF")

TARGET_REGIONS <- c("World","JPN", "CHN","IND","IDN","KOR", "THA", "MYS","VNM", 
                  "XE10","XE15","XE3","ZAF","USA","MEX","TUR",
                  "AUS","XAF","XEWI","XENI","XEEI","XOC",
                  "XSE","XSA","XEA","XCS","XME","CAN","RUS","BRA","XLM","XNF")
# ==========================================
# 設定パラメータ（ここを変更してください）
# ==========================================
# --- 1つ目のファイル設定 ---
FILE_PATH_1     <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/merged_output.gdx"
# 書き換えたい元のシナリオ名と、新しいシナリオ名（順番を対応させてください）
OLD_SCENARIOS_1 <- c("Baseline","Ref", "US_Def","US_Def_LimBECCU", "US_Def_LimFosCCU","US_Def_LimFosCCS")
NEW_SCENARIOS_1 <- c("Baseline","Ref", "US_Def","US_Def_LimBECCU", "US_Def_LimFosCCU","US_Def_LimFosCCS")

# --- 2つ目のファイル設定（使用しない場合はコメントアウトするか "" にしてください） ---
#FILE_PATH_2     <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/merged_output.gdx"
#OLD_SCENARIOS_2 <- c("IND_Def","XLM_Def","US_CHN_Def","RUS_Def","SunNDC_Def","SumNDC_Tra")
#NEW_SCENARIOS_2 <- c("IND_Def","XLM_Def","US_CHN_Def","RUS_Def","SunNDC_Def","SumNDC_Tra")

# --- 共通設定 ---
TARGET_SYMBOL   <- "data_all"     # 読み込むシンボル名
YEAR_START      <- "2020"         # pivot_longer用の開始年
YEAR_END        <- "2050"         # pivot_longer用の終了年
# ==========================================


# --- 1. データの読み込みとシナリオ名置換の関数（Factor型対策版） ---
load_and_rename <- function(file_path, symbol, old_names, new_names) {
  # GDXの読み込み
  container <- Container$new(file_path)
  df <- container[symbol]$records
  
  # 'Sc' 列が存在し、書き換えルールが指定されている場合に置換を実行
  if ("Sc" %in% colnames(df) && !is.null(old_names) && !is.null(new_names)) {
    
    # ✨ 対策：Factor型をCharacter型（文字列）に明示的に変換します
    df$Sc <- as.character(df$Sc)
    
    # 元の名前(old_names)に一致する位置を探し、新しい名前(new_names)に置き換える
    idx <- match(df$Sc, old_names)
    df$Sc[!is.na(idx)] <- new_names[idx[!is.na(idx)]]
  }
  
  return(df)
}

# =========================================================================
# 2. 各データの読み込みと結合・整形
# =========================================================================

# 1) 1つ目のデータは必須として読み込み
df_combined <- load_and_rename(FILE_PATH_1, TARGET_SYMBOL, OLD_SCENARIOS_1, NEW_SCENARIOS_1)

# 2) 2つ目のファイルパスが存在し、かつ空文字でない場合のみ読み込んで結合
if (exists("FILE_PATH_2") && FILE_PATH_2 != "") {
  message("2つ目のファイルを読み込んで結合します...")
  df_2 <- load_and_rename(FILE_PATH_2, TARGET_SYMBOL, OLD_SCENARIOS_2, NEW_SCENARIOS_2)
  
  # --- 3. データの縦結合 ---
  df_combined <- bind_rows(df_combined, df_2)
} else {
  message("2つ目のファイル設定がないため、1つ目のファイルのみで処理を続行します。")
}


# --- 4. データの整形（エラー対策版） ---

# ✨ 対策：横長にする前に、重複しているデータを合計して1行に集約します
df_aggregated <- df_combined %>%
  group_by(Sc, Sr, Sv, Sy) %>%                # データのキーとなる列をすべて指定
  summarise(value = sum(value, na.rm = TRUE), # 重複があれば値を合計する
            .groups = "drop")

# 1) 横長に変形（集約後のデータ df_aggregated を使用）
df_plotall1 <- df_aggregated %>%
  pivot_wider(
    names_from = Sy,
    values_from = value,
    names_sort = TRUE,
    values_fill = 0
  )

# 2) 縦長に再変形
df_plotall2 <- df_plotall1 %>%
  pivot_longer(
    cols = num_range("", as.numeric(YEAR_START):as.numeric(YEAR_END)),
    names_to = "Sy",
    values_to = "value"
  )

output_dir <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/output"
OUTPUT_DIR <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/output"



gdx_container1 <- Container$new("C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/US_Def.gdx")
dfpot1 <- gdx_container1["emax_t"]$records
dfpot1<- dfpot1 %>%filter(MK %in%c("CCSE0"))

gdx_container2 <- Container$new("C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/US_LimCCS.gdx")
dfpot2 <- gdx_container2["emax_t"]$records
dfpot2<- dfpot2 %>%filter(MK %in%c("CCSE0"))

gdx_container3 <- Container$new("C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/US_LotCCS.gdx")
dfpot3 <- gdx_container3["emax_t"]$records
dfpot3<- dfpot3 %>%filter(MK %in%c("CCSE0"))

# --- パラメータ・変数宣言（ここを変更してください） ---
file_path <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/trade_merged.gdx"
file_path_2 <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/trade_merged.gdx"
symbol_name <- "trade_merged"
# ----------------------------------------------------

# 1. 1つ目のGDXファイルからデータを読み込み
gdx <- Container$new(file_path)
df_trade <- gdx[symbol_name]$records

# 2. 2つ目のGDXファイルからデータを読み込み
gdx_2 <- Container$new(file_path_2)
df_trade_2 <- gdx_2[symbol_name]$records

# 3. 2つのデータフレームを縦に結合
df_trade <- bind_rows(df_trade_1, df_trade_2)

# 結果の確認
head(df_trade_combined)


file_path0 <- "C:/Users/gongd/OneDrive/Desktop/合成燃料/after_cost_modification/afterbugfix/data/2050.gdx"
gdx_prm <- Container$new(file_path0)
symbol_name0 <- "go"
df_omcost <- gdx_prm[symbol_name0]$records


