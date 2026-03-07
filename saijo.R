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
  broom,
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


##q4q5を読み込む
df_q4q5 <- import(here("data","saijo_q4_q5.xlsx"))
names(df_q4q5)
#health information source
df_q4q5 <- df_q4q5 %>%
  mutate(
    Q4 = na_if(str_trim(Q4), "")  # optional: "" -> NA 
  ) %>%
  mutate(
    q04_01_tv        = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*1　")),
    q04_02_newspaper = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*2　")),
    q04_03_web       = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*3　")),
    q04_04_sns       = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*4　")),
    q04_05_family    = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*5　")),
    q04_06_pro       = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*6　")),
    q04_07_public    = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*7　")),
    q04_08_workplace = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*8　")),
    q04_09_event     = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*9　")),
    q04_10_other     = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*10　")),
    q04_11_none      = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*11　"))
  )
table(df_q4q5$q4_01_tv, useNA = "ifany")


#info about the city health info
df_q4q5 <- df_q4q5 %>%
  mutate(
    Q5 = na_if(str_trim(Q5), "")  # optional: "" -> NA
  ) %>%
  mutate(
    q05_01_city_flyer     = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*1　")),
    q05_02_city_website   = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*2　")),
    q05_03_city_line      = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*3　")),
    q05_04_city_facebook  = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*4　")),
    q05_05_health_center  = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*5　")),
    q05_06_shokuiku       = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*6　")),
    q05_07_kenko_amb      = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*7　")),
    q05_08_none           = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*8　")),
    q05_09_other          = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*9　"))
  )

df_q4q5 <- df_q4q5 %>% select(id, contains("q04"), contains("q05"))

##データにq4q5をくっつける
df_cleaning <- left_join(df_cleaned, df_q4q5, by = "id")

##20-40台の女性に絞る
df <- df_cleaning %>% filter(sex == "female") %>% 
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

##女性の健康関連の表を作る
df1 <- df %>% select(age,q20_preconception, starts_with("q19"))
df1 %>% tbl_summary(by = age, missing = "no")

##医療の情報源の表を作る
df2 <- df %>% select(age, contains("q04"))
df2 %>% tbl_summary(by = age, missing = "no")

##西条市の情報源の表を作る
df3 <- df %>% select(age, contains("q05"))
df3 %>% tbl_summary(by = age, missing = "no")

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
ggplot(df, aes(x = res_area, fill = res_area)) +
  geom_bar() +
  theme_classic()


###プレコンセプションケアの認知につながる要因を探索する
##認知ありとなしの変数を作成
df <- df %>% mutate(precon = if_else(q20_preconception == "dont_know", 0,1))
df %>% tabyl(age,precon)

##共変量を絞る
##q4とq5で関連を見る
df_precon <- df %>% select(age, age_group, contains("q04"), contains("q05"))
##健康情報源とプレコン認知
fit1 <- glm(
  precon ~ age + q04_01_tv + q04_02_newspaper + q04_03_web + q04_04_sns + q04_05_family +
    q04_06_pro + q04_07_public + q04_08_workplace + q04_09_event + q04_10_other,
  data = df,
  family = binomial(link = "logit"))
summary(fit1)
tbl_regression(fit1, exponentiate = TRUE)

##自治体情報源とプレコン認知
fit2 <- glm(
  precon ~ age + q05_01_city_flyer + q05_02_city_website + q05_03_city_line + q05_04_city_facebook + q05_05_health_center,
  data = df,
  family = binomial(link = "logit"))
summary(fit2)
tbl_regression(fit2, exponentiate = TRUE)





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