###NPHLデータ分析####
###======下準備======###
#パッケージをロード
pacman::p_load(
  #Rを学ぶ
  learnr,
  swirl,
  #データクリーニング
  here,
  rio,
  tidyverse,
  skimr,
  lubridate,
  #記述統計・図表
  janitor,
  epikit,
  forcats,
  ggplot2,
  rstatix,
  gtsummary,
  flextable,
  RColorBrewer,
  tableone,
  broom,
  forestploter,
  #統計解析
  rqlm,
  splines,
  rms,
  mgcv,
  survival,
  missRanger
)
#日本語表記
install.packages(c("showtext", "sysfonts", "ggplot2"))
# 文字コード設定（念のため）
Sys.setlocale("LC_CTYPE", "ja_JP.UTF-8")

library(ggplot2)
library(showtext)
library(sysfonts)

## 日本語フォントを登録（Noto Sans JP を例に）
## 初回だけGoogleからダウンロードされます
font_add_google("Noto Sans JP", "jpfont")

## 以降のプロットで自動的にこのフォントを使う
showtext_auto()

## ggplot のデフォルトフォントを日本語対応に
theme_set(theme_bw(base_family = "jpfont"))



####データを読み込む
##クリーニング後
df_cleaned <- readRDS("~/R/nphl/saijo_quest_cleaned.rds")
##csvを読み込む
df_original <- import(here("data","saijo2602.xlsx"))

##20-40台の女性に絞る
df <- df_cleaned %>% filter(sex == "female") %>% 
  filter(age_group %in% c("20-24","25-29","30-34","35-39","40-44","45-49"))
##年齢を3つに分類
df <- df %>% mutate(age = case_when(
  age_group == "20-24" ~ "age20",
  age_group == "25-29" ~ "age20",
  age_group == "30-34" ~ "age30",
  age_group == "35-39" ~ "age30",
  age_group == "40-44" ~ "age40",
  age_group == "45-49" ~ "age40"
))

##表を作る
df1 <- df %>% select(age,q20_preconception, starts_with("q19"))
df1 %>% tbl_summary(by = age, missing = "no")

##年齢の棒グラフを描く
ggplot(df, aes(x = age_group, fill = age_group)) +
  geom_bar(width = 0.8) +
  scale_fill_brewer(palette = "Blues") +
  theme_classic() +
  theme(axis.title.x = element_text(size = 14),
        axis.title.y = element_text(size = 14),
        axis.text.x  = element_text(size = 12),
        axis.text.y  = element_text(size = 12)
  )

##地域の棒グラフを描く
ggplot(df, aes(x = area, fill = area)) +
  geom_bar()

##ucla scaleを作成
#UCLA1
df <- df %>% mutate(ucla1 = case_when(
  Q41 == "1　 決してない" ~ 1,
  Q41 == "2　 ほとんどない" ~ 2,
  Q41 == "3　 時々ある" ~ 3,
  Q41 == "4　 常にある" ~ 4,
  T ~ NA_real_
))
#UCLA2
df <- df %>% mutate(ucla2 = case_when(
  Q42 == "1　 決してない" ~ 1,
  Q42 == "2　 ほとんどない" ~ 2,
  Q42 == "3　 時々ある" ~ 3,
  Q42 == "4　 常にある" ~ 4,
  T ~ NA_real_
))
#UCLA3
df <- df %>% mutate(ucla3 = case_when(
  Q43 == "1　 決してない" ~ 1,
  Q43 == "2　 ほとんどない" ~ 2,
  Q43 == "3　 時々ある" ~ 3,
  Q43 == "4　 常にある" ~ 4,
  T ~ NA_real_
))
#UCLA scale
df <- df %>% mutate(ucla = ucla1+ucla2+ucla3)

#ヒストグラムを描く
hist(df$ucla)

#属性ごとに平均値を示す
#男女
ggplot(df, aes(x = sex, y = ucla, fill = sex)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.3)

#世代
ggplot(df, aes(x = age, y = ucla, fill = age)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.3)

#検診
ggplot(df, aes(x= age, fill = Q19)) +
  geom_bar()