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
##csvを読み込む
df <- import(here("data","saijo2602.xlsx"))



##名前を整形
df <- df %>% rename(
  sex = "(性別)",
  age = "(年齢 （※R8年4月1日現在）)",
  work = "(職業：あなたご自身のお仕事は、大きく分けて以下のどれにあたりますか。 あてはまるものを1つお選びください。)",
  area = "(居住地区)",
  kyosyoku = "Q37あなたは、家庭（同居者を含む）、職場・学校、地域において、誰かと一緒に食事をすることはどのくらいありますか。",
  Q41 = "Q41あなたは、自分には人とのつきあいがないと感じることがありますか。",
  Q42 = "Q42あなたは、自分は取り残されていると感じることがありますか。",
  Q43 = "Q43あなたは、自分は他の人たちから孤立していると感じることがありますか。",
  Q19 = "Q1920歳以上の女性の方にお聞きします。あなたは、過去２年間に以下のがん検診を受けましたか。（（１）子宮がん(子宮頸がん)検診）"
)

##年齢の棒グラフを描く
ggplot(df, aes(x = age, fill = age)) +
  geom_bar()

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
  