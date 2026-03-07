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

library(dplyr)
library(stringr)
rm(list = ls())
gc()
df_q4q5 <- import(here("data","saijo_q4_q5.xlsx"))
names(df_q4q5)

#cleaning the variables
df <- rename(df, ans_method = 回答方法)
table(df$ans_method, useNA = "ifany")

df <- rename(df, id = 回答番号)
class(df$id)
df$id <- as.factor(df$id)

table(df$申請状況)  
table(df$申請方式)  #same as ans_method
table(df$処理状況)  #all uketsuke

table(df$Q1, useNA = "ifany")
df <- df %>%
  mutate(
    q1_self_rated_health = case_when(
      Q1 == "1．よい"           ~ "good",
      Q1 == "2．まあまあよい"   ~ "fair",
      Q1 == "3．あまりよくない" ~ "poor",
      Q1 == "4．よくない"       ~ "very_poor",
      TRUE                     ~ NA_character_
    )  )

table(df$Q2, useNA = "ifany")
df <- df %>%
  mutate(
    q2_activity_limitation = case_when(
      Q2 == "1．ある" ~ "yes",
      Q2 == "2．ない" ~ "no",
      TRUE            ~ NA_character_
    )  ) %>%
  mutate(
    q2_activity_limitation = factor(
      q2_activity_limitation, levels = c("no", "yes")    )  )
table(df$q2_activity_limitation, useNA = "ifany")



#Question 3, motivational stage questions
q3_map <- c(
  "Q3.1" = "q3_diet_motivation",
  "Q3.2" = "q3_exercise_motivation",
  "Q3.3" = "q3_sleep_motivation",
  "Q3.4" = "q3_weight_motivation",
  "Q3.5" = "q3_checkup_numbers_motivation" )

recode_map <- c(
  "1 十分実践できており、維持したい" = "maintenance",
  "2 すでに実践している"             = "action",
  "3 すぐ（近いうち）に実践したい"   = "preparation",
  "4 いつかは実践するつもりである"   = "contemplation",
  "5 特に関心はない"                 = "unmotivated")

motivation_levels <- c("unmotivated", "contemplation", "preparation", "action", "maintenance")

df <- df %>%
  # create the new variables in one shot
  mutate(
    across(
      all_of(names(q3_map)),
      ~ dplyr::recode(.x, !!!recode_map, .default = NA_character_),
      .names = "{q3_map[.col]}"
    )  ) %>%
  # convert those new variables to factors (reference = unmotivated)
  mutate(
    across(
      all_of(unname(q3_map)),
      ~ factor(.x, levels = motivation_levels)    )  )


#health information source
df <- df %>%
  mutate(
    Q4 = na_if(str_trim(Q4), "")  # optional: "" -> NA 
    ) %>%
  mutate(
    q4_01_tv        = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*1　")),
    q4_02_newspaper = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*2　")),
    q4_03_web       = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*3　")),
    q4_04_sns       = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*4　")),
    q4_05_family    = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*5　")),
    q4_06_pro       = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*6　")),
    q4_07_public    = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*7　")),
    q4_08_workplace = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*8　")),
    q4_09_event     = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*9　")),
    q4_10_other     = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*10　")),
    q4_11_none      = as.integer(!is.na(Q4) & str_detect(Q4, "(^|;)\\s*11　"))
  )
table(df$q4_01_tv, useNA = "ifany")


#info about the city health info
df <- df %>%
  mutate(
    Q5 = na_if(str_trim(Q5), "")  # optional: "" -> NA
  ) %>%
  mutate(
    q5_01_city_flyer     = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*1　")),
    q5_02_city_website   = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*2　")),
    q5_03_city_line      = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*3　")),
    q5_04_city_facebook  = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*4　")),
    q5_05_health_center  = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*5　")),
    q5_06_shokuiku       = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*6　")),
    q5_07_kenko_amb      = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*7　")),
    q5_08_none           = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*8　")),
    q5_09_other          = as.integer(!is.na(Q5) & str_detect(Q5, "(^|;)\\s*9　"))
  )

#checkup 
df <- df %>%
  mutate(
    q06_health_checkup_last_year = case_when(
      Q6 == "1．受けた"       ~ 1L,
      Q6 == "2．受けていない" ~ 0L,
      TRUE                    ~ NA_integer_    )  )
df$q06_health_checkup_last_year <- factor(
  df$q06_health_checkup_last_year,
  levels = c(0, 1),
  labels = c("no", "yes"))
table(df$q06_health_checkup_last_year, useNA = "ifany")

df <- df %>%
  mutate(
    q06_1_health_checkup_occasion = case_when(
      Q6 == "1．受けた" & Q6.1 == "1．市町村が実施した健診" ~ "municipality",
      Q6 == "1．受けた" & Q6.1 == "2．勤め先または健康保険組合等（家族の勤め先を含む）が実施した健診" ~ "workplace",
      Q6 == "1．受けた" & Q6.1 == "3．学校が実施した健診" ~ "school",
      Q6 == "1．受けた" & Q6.1 == "4．人間ドック（上記1～3以外の健診で行うもの）" ~ "dock",
      Q6 == "1．受けた" & Q6.1 == "5.  その他" ~ "other",
      TRUE ~ NA_character_    )  )
table(df$q06_1_health_checkup_occasion, useNA = "ifany")

df <- df %>%
  mutate(
    q06_2_reason_no_checkup = case_when(
      Q6 == "2．受けていない" & Q6.2 == "1．知らなかったから" ~ "unaware",
      Q6 == "2．受けていない" & Q6.2 == "2．時間がとれなかったから" ~ "no_time",
      Q6 == "2．受けていない" & Q6.2 == "3．場所が遠いから" ~ "far",
      Q6 == "2．受けていない" & Q6.2 == "4．費用がかかるから" ~ "cost",
      Q6 == "2．受けていない" & Q6.2 == "5．検査等（胃カメラ・採血等）に不安があるから" ~ "procedure_anxiety",
      Q6 == "2．受けていない" & Q6.2 == "6．その時医療機関に入通院していたから" ~ "already_in_care",
      Q6 == "2．受けていない" & Q6.2 == "7．毎年受ける必要性を感じないから" ~ "not_necessary",
      Q6 == "2．受けていない" & Q6.2 == "8．健康状態に自信があり、必要性を感じないから" ~ "healthy_confident",
      Q6 == "2．受けていない" & Q6.2 == "9．心配なときはいつでも医療機関を受診できるから" ~ "can_visit_anytime",
      Q6 == "2．受けていない" & Q6.2 == "10．結果が不安なため受けたくないから" ~ "fear_of_results",
      Q6 == "2．受けていない" & Q6.2 == "11．めんどうだから" ~ "bothersome",
      Q6 == "2．受けていない" & Q6.2 == "12.  その他" ~ "other",
      TRUE ~ NA_character_    )  )
table(df$q06_2_reason_no_checkup, useNA = "ifany")


#oral health
table(df$Q7)
df <- df %>%
  mutate(
    q07_toothbrushing_frequency = case_when(
      Q7 == "1　 毎日みがく（１日３回以上）" ~ "three_or_more_per_day",
      Q7 == "2　 毎日みがく（１日２回）"     ~ "twice_per_day",
      Q7 == "3　 毎日みがく（１日１回）"     ~ "once_per_day",
      Q7 == "4　 ときどきみがく"             ~ "sometimes",
      Q7 == "5　 みがかない"                 ~ "never",
      TRUE                                   ~ NA_character_    )  )

df <- df %>%
  mutate(
    q08_oral_checkup = case_when(
      Q8 == "1．受けた"       ~ 1L,
      Q8 == "2．受けていない" ~ 0L,
      TRUE                    ~ NA_integer_    )  )
df$q08_oral_checkup <- factor(
  df$q08_oral_checkup,
  levels = c(0, 1),
  labels = c("no", "yes"))

df <- df %>%
  mutate(
    q09_know_correct_toothbrushing_method = case_when(
      Q9 == "1　 知っている" ~ 1L,
      Q9 == "2　 知らない"   ~ 0L,
      TRUE                   ~ NA_integer_    )  )

df$q09_know_correct_toothbrushing_method <- factor(
  df$q09_know_correct_toothbrushing_method,
  levels = c(0, 1),
  labels = c("no", "yes"))

df <- df %>%
  mutate(
    q10_know_oral_disease_systemic_link = case_when(
      Q10 == "1　 知っている" ~ 1L,
      Q10 == "2　 知らない"   ~ 0L,
      TRUE                    ~ NA_integer_    )  )

df$q10_know_oral_disease_systemic_link <- factor(
  df$q10_know_oral_disease_systemic_link,
  levels = c(0, 1),
  labels = c("no", "yes"))


#substance abuse
df <- df %>%
  mutate(
    q11_smoking_status = case_when(
      Q11 == "1　 毎日吸っている" ~ "daily",
      Q11 == "2　 時々吸う日がある" ~ "some_days",
      Q11 == "3　 以前は吸っていたが、1か月以上吸っていない" ~ "former_1mo_plus",
      Q11 == "4　 吸わない" ~ "never",
      TRUE ~ NA_character_
    ),
    q11_smoking_status = factor(
      q11_smoking_status,
      levels = c("never", "former_1mo_plus", "some_days", "daily")    )  )

df <- df %>%
  mutate(
    q11_1_interest_in_quitting_smoking = case_when(
      Q11 %in% c("1　 毎日吸っている", "2　 時々吸う日がある") & Q11.1 == "1　 すぐ（近いうち）に禁煙したい" ~ "preparation",
      Q11 %in% c("1　 毎日吸っている", "2　 時々吸う日がある") & Q11.1 == "2　 いつかは禁煙するつもりである" ~ "contemplation",
      Q11 %in% c("1　 毎日吸っている", "2　 時々吸う日がある") & Q11.1 == "3　 特に関心はない" ~ "unmotivated",
      TRUE ~ NA_character_    ),
    q11_1_interest_in_quitting_smoking = factor(
      q11_1_interest_in_quitting_smoking,
      levels = c("unmotivated", "contemplation", "preparation")    )  )

df <- df %>%
  mutate(
    q12_know_smoking_cessation_clinic = case_when(
      Q12 == "1　 よく知っている（内容も理解している）" ~ "know_well",
      Q12 == "2　 聞いたことがある（名前だけ知っている）" ~ "heard_of",
      Q12 == "3　 知らない" ~ "dont_know",
      TRUE ~ NA_character_
    ),
    q12_know_smoking_cessation_clinic = factor(
      q12_know_smoking_cessation_clinic,
      levels = c("dont_know", "heard_of", "know_well")  )  )

df <- df %>%
  mutate(
    q13_alcohol_drinking_frequency = case_when(
      Q13 == "1　 毎日" ~ "daily",
      Q13 == "2　 週5～6日" ~ "5_6_per_week",
      Q13 == "3　 週3～4日" ~ "3_4_per_week",
      Q13 == "4　 週1～2日" ~ "1_2_per_week",
      Q13 == "5　 月に１～3日" ~ "1_3_per_month",
      Q13 == "6　 月に1日未満" ~ "lt1_per_month",
      Q13 == "7　 やめた" ~ "stopped",
      Q13 == "8　 飲まない（飲めない）" ~ "never",
      TRUE ~ NA_character_))

df <- df %>%
  mutate(
    q13_1_alcohol_amount_sake_equivalent = case_when(
    Q13.1 == "1　1合（180ml）未満" ~ "lt1_go",
    Q13.1 == "2　1合以上2合（360ml）未満" ~ "1_2_go",
    Q13.1 == "3　2合以上3合（540ml）未満" ~ "2_3_go",
    Q13.1 == "4　3合以上4合未満（720ml）未満" ~ "3_4_go",
    Q13.1 == "5　4合以上5合未満（900ml）未満" ~ "4_5_go",
    Q13.1 == "6　5合（900ml）以上" ~ "ge5_go",
    TRUE ~ NA_character_  ))
  
df <- df %>%
  mutate(
    q13_2_interest_in_reducing_alcohol = case_when(
      Q13.2 == "1　 すぐ（近いうち）に節酒・減酒したい" ~ "preparation",
      Q13.2 == "2　 いつかは節酒・減酒するつもりである" ~ "contemplation",
      Q13.2 == "3　 特に関心はない" ~ "unmotivated",
      TRUE ~ NA_character_
    ),
    q13_2_interest_in_reducing_alcohol = factor(
      q13_2_interest_in_reducing_alcohol,
      levels = c("unmotivated", "contemplation", "preparation")    ))

df <- df %>%
  mutate(
    q14_alcohol_literacy = case_when(
      Q14 == "1　 具体的な量を知っている" ~ "know_amount",
      Q14 == "2　 目安があることは知っているが、具体的な量は知らない" ~ "know_guideline_not_amount",
      Q14 == "3　 知らない" ~ "dont_know",
      TRUE ~ NA_character_
    ),
    q14_alcohol_literacy = factor(
      q14_alcohol_literacy,
      levels = c("dont_know", "know_guideline_not_amount", "know_amount")
    )  )


#health literacy
table(df$Q15.1)
df <- df %>%
  rename(
    q15_1_smoking = Q15.1,
    q15_2_alcohol = Q15.2,
    q15_3_exercise_motivation = Q15.3,
    q15_4_cancer_prevention_knowledge_hpv_vaccine = Q15.4,
    q15_5_cancer_prevention_knowledge_h_pylori_eradication = Q15.5
  ) %>%
  mutate(
    across(
      starts_with("q15_"),
      ~ case_when(
        .x == "1 よく知っている" ~ "know_well",
        .x == "2 ある程度は知っている" ~ "know_some",
        .x == "3 聞いたことはあるが、よく知らない" ~ "heard_of",
        .x == "4 まったく知らない" ~ "dont_know",
        TRUE ~ NA_character_
      )    )
  ) %>%
  mutate(
    across(
      starts_with("q15_"),
      ~ factor(
        .x,
        levels = c("dont_know", "heard_of", "know_some", "know_well")  )    )  )

df <- df %>%
  rename(
    q16_vax_literacy = Q16
  ) %>%
  mutate(
    q16_vax_literacy = case_when(
      q16_vax_literacy == "1　 両方知っている" ~ "know_both",
      q16_vax_literacy == "2　 インフルエンザワクチンのみ知っている" ~ "know_flu_only",
      q16_vax_literacy == "3　 肺炎球菌ワクチンのみ知っている" ~ "know_pneumo_only",
      q16_vax_literacy == "4　 両方とも知らない" ~ "know_neither",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(
    q16_vax_literacy = factor(
      q16_vax_literacy,
      levels = c("know_neither", "know_flu_only", "know_pneumo_only", "know_both")
    )  )


#cancer screenings Q17-19
screening_map <- tibble::tibble(
  q_main  = c("Q17.1",  "Q17.2",  "Q17.3",  "Q18",   "Q19.1",   "Q19.2"),
  q_type  = c("Q17.1.2","Q17.2.2","Q17.3.2","Q18.1","Q19.1.2","Q19.2.2"),
  prefix  = c(
    "q17_1_gastric_1y",
    "q17_2_lung_1y",
    "q17_3_colon_1y",
    "q18_gastric_2y",
    "q19_1_cervical_2y",
    "q19_2_breast_2y"
  )
)
for (i in seq_len(nrow(screening_map))) {
  
  q_main <- screening_map$q_main[i]
  q_type <- screening_map$q_type[i]
  pfx    <- screening_map$prefix[i]
  
  # screened or not
  df[[paste0(pfx, "_screened")]] <- factor(
    case_when(
      df[[q_main]] == "１　受けなかった" ~ 0L,
      df[[q_main]] == "２　受けた"       ~ 1L,
      TRUE                               ~ NA_integer_
    ),
    levels = c(0, 1),
    labels = c("no", "yes")
  )
  
  # if type question does not exist → NA
  if (!(q_type %in% names(df))) {
    df[[paste0(pfx, "_type_city")]]       <- NA_integer_
    df[[paste0(pfx, "_type_workplace")]]  <- NA_integer_
    df[[paste0(pfx, "_type_other")]]      <- NA_integer_
    next
  }
  
  df[[paste0(pfx, "_type_city")]] <- case_when(
    df[[q_main]] == "２　受けた" ~ as.integer(stringr::str_detect(df[[q_type]], "1　\\s*市が実施した検診")),
    TRUE                        ~ NA_integer_
  )
  
  df[[paste0(pfx, "_type_workplace")]] <- case_when(
    df[[q_main]] == "２　受けた" ~ as.integer(stringr::str_detect(df[[q_type]], "2　\\s*勤め先または健康保険組合等")),
    TRUE                        ~ NA_integer_
  )
  
  df[[paste0(pfx, "_type_other")]] <- case_when(
    df[[q_main]] == "２　受けた" ~ as.integer(stringr::str_detect(df[[q_type]], "3　\\s*その他")),
    TRUE                        ~ NA_integer_
  )
}

##womens health
df <- df %>%
  mutate(
    q20_preconception = case_when(
      Q20 == "1　 言葉も意味も知っている" ~ "know_meaning",
      Q20 == "2　 言葉は聞いたことがあるが、詳しい意味は知らない" ~ "heard_only",
      Q20 == "3　 知らない" ~ "dont_know",
      TRUE ~ NA_character_
    ),
    q20_preconception = factor(
      q20_preconception,
      levels = c("dont_know", "heard_only", "know_meaning")
    )  )

df <- df %>%
  mutate(
    q21_postpartum_depression = case_when(
      Q21 == "1　 知っている" ~ "know",
      Q21 == "2　 知らない" ~ "dont_know",
      TRUE ~ NA_character_
    ),
    q21_postpartum_depression = factor(
      q21_postpartum_depression,
      levels = c("dont_know", "know")
    )  )



#exercise variables
df <- df %>%
  mutate(
    ## Q22: regular exercise (≥30 min, ≥2 days/week)
    q22_exercise = case_when(
      Q22 == "1．ある" ~ 1L,
      Q22 == "2．ない" ~ 0L,
      TRUE             ~ NA_integer_
    ),
    q22_exercise = factor(q22_exercise, levels = c(0, 1), labels = c("no", "yes")),
    
    ## Q23: reported walking indicator (steps and/or time)
    q23_walking = case_when(
      is.na(Q23) ~ NA_integer_,
      TRUE       ~ 1L
    ),
    
    ## Q24: exercise / sports event participation (past year)
    q24_exercise_event_participation = case_when(
      Q24 == "1　 参加した"       ~ 1L,
      Q24 == "2　 参加していない" ~ 0L,
      TRUE                         ~ NA_integer_
    ),
    q24_exercise_event_participation =
      factor(q24_exercise_event_participation, levels = c(0, 1), labels = c("no", "yes")),
    
    ## Q25: knowledge of nearby exercise opportunities
    q25_exercise_evemt_knowledge = case_when(
      Q25 == "１　 知っている" ~ 1L,
      Q25 == "２　 知らない"   ~ 0L,
      TRUE                     ~ NA_integer_
    ),
    q25_exercise_evemt_knowledge =
      factor(q25_exercise_evemt_knowledge, levels = c(0, 1), labels = c("no", "yes")),
    
    ## Q26: knowledge of increasing daily activity
    q26_exercise_knewledge = case_when(
      Q26 == "１　 知っている" ~ 1L,
      Q26 == "２　 知らない"   ~ 0L,
      TRUE                     ~ NA_integer_
    ),
    q26_exercise_knewledge =
      factor(q26_exercise_knewledge, levels = c(0, 1), labels = c("no", "yes")),
    
    ## Q27: practice of increasing daily activity
    q27_exercise_practice = case_when(
      Q27 == "1　実践している"   ~ 1L,
      Q27 == "2　実践していない" ~ 0L,
      TRUE                       ~ NA_integer_
    ),
    q27_exercise_practice =
      factor(q27_exercise_practice, levels = c(0, 1), labels = c("no", "yes"))
  )

df <- df %>%
  mutate(
    q23_1_step = suppressWarnings(as.numeric(Q23.1)),
    q23_2_time = case_when(
          is.na(Q23.2) ~ NA_real_,
          TRUE ~ {
            hh <- as.numeric(substr(Q23.2, 1, 2))
            mm <- as.numeric(substr(Q23.2, 4, 5))
            hh * 60 + mm
          }    ))


#shokuiku variables
df <- df %>%
  mutate(
    
    ## Q28 食育への関心
    q28_interest_in_shokuiku = case_when(
      Q28 == "1．関心がある" ~ "high",
      Q28 == "2．どちらかといえば関心がある" ~ "moderate",
      Q28 == "3．どちらかといえば関心がない" ~ "low",
      Q28 == "4．関心がない" ~ "none",
      TRUE ~ NA_character_
    ) |> factor(
      levels = c("none", "low", "moderate", "high"),
      ordered = TRUE
    ),
    
    ## Q29 食事頻度（朝・昼・夕）
    q29_1_eat_breakfast = case_when(
      Q29.1 == "1  ほぼ毎日食べている（週に6～7日）" ~ "6_7_days",
      Q29.1 == "2   週に4～5日食べている" ~ "4_5_days",
      Q29.1 == "3   週に2～3日食べている" ~ "2_3_days",
      Q29.1 == "4   ほとんど食べない（週に0～1日）" ~ "0_1_days",
      TRUE ~ NA_character_
    ) |> factor(
      levels = c("0_1_days", "2_3_days", "4_5_days", "6_7_days"),
      ordered = TRUE
    ),
    
    q29_2_eat_lunch = case_when(
      Q29.2 == "1  ほぼ毎日食べている（週に6～7日）" ~ "6_7_days",
      Q29.2 == "2   週に4～5日食べている" ~ "4_5_days",
      Q29.2 == "3   週に2～3日食べている" ~ "2_3_days",
      Q29.2 == "4   ほとんど食べない（週に0～1日）" ~ "0_1_days",
      TRUE ~ NA_character_
    ) |> factor(
      levels = c("0_1_days", "2_3_days", "4_5_days", "6_7_days"),
      ordered = TRUE
    ),
    
    q29_3_eat_dinner = case_when(
      Q29.3 == "1  ほぼ毎日食べている（週に6～7日）" ~ "6_7_days",
      Q29.3 == "2   週に4～5日食べている" ~ "4_5_days",
      Q29.3 == "3   週に2～3日食べている" ~ "2_3_days",
      Q29.3 == "4   ほとんど食べない（週に0～1日）" ~ "0_1_days",
      TRUE ~ NA_character_
    ) |> factor(
      levels = c("0_1_days", "2_3_days", "4_5_days", "6_7_days"),
      ordered = TRUE
    ),
    
    ## Q30 地産地消の意識
    q30_awareness_local_produt = case_when(
      Q30 == "1　意識している" ~ "high",
      Q30 == "2　どちらかといえば意識している" ~ "moderate",
      Q30 == "3　どちらかといえば意識していない" ~ "low",
      Q30 == "4　意識していない" ~ "none",
      TRUE ~ NA_character_
    ) |> factor(
      levels = c("none", "low", "moderate", "high"),
      ordered = TRUE
    ),
    
    ## Q31 主食・主菜・副菜（1日2回以上）
    q31_balanced_meals_twice_daily_in_week = case_when(
      Q31 == "1　毎日あった" ~ 7,
      Q31 == "2　週に６日あった" ~ 6,
      Q31 == "3　週に５日あった" ~ 5,
      Q31 == "4　週に４日あった" ~ 4,
      Q31 == "5　週に３日あった" ~ 3,
      Q31 == "6　週に２日あった" ~ 2,
      Q31 == "7　週に１日あった" ~ 1,
      Q31 == "8　週に０日だった" ~ 0,
      TRUE ~ NA_integer_
    ),
    
    ## Q32 よく噛む
    q32_chew_well = case_when(
      Q32 == "1．よく噛んでいる" ~ 1,
      Q32 == "2．あまり噛んでいない" ~ 0,
      TRUE ~ NA_integer_
    ) |> factor(levels = c(0, 1)),
    
    ## Q33 知識（11項目共通）
    across(
      .cols = c(Q33.1, Q33.2, Q33.3, Q33.4, Q33.5, Q33.6,
                Q33.7, Q33.8, Q33.9, Q33.10, Q33.11),
      .fns = ~ case_when(
        .x == "1 知っている" ~ 3,
        .x == "2 ある程度知っている" ~ 2,
        .x == "3 あまり知らない" ~ 1,
        .x == "4 知らない" ~ 0,
        TRUE ~ NA_integer_
      ),
      .names = "tmp_{.col}"
    ),
    
    q33_1_hl_balanced_meal       = tmp_Q33.1,
    q33_2_hl_adequate_weight = tmp_Q33.2,
    q33_3_hl_co_eating     = tmp_Q33.3,
    q33_4_hl_itadakimasu      = tmp_Q33.4,
    q33_5_hl_food_label         = tmp_Q33.5,
    q33_6_hl_nutrition_label     = tmp_Q33.6,
    q33_7_hl_veg_intake    = tmp_Q33.7,
    q33_8_hl_salt_intake   = tmp_Q33.8,
    q33_9_hl_food_loss          = tmp_Q33.9,
    q33_10_hl_consultation = tmp_Q33.10,
    q33_11_hl_local_season_food  = tmp_Q33.11,
    
    ## Q34 実践
    q34_1_action_fruit_veg_intake = if_else(Q34.1 == "1 実践している", 1L,
                                     if_else(Q34.1 == "2 実践していない", 0L, NA_integer_)),
    q34_2_action_salt_intake = if_else(Q34.2 == "1 実践している", 1L,
                                if_else(Q34.2 == "2 実践していない", 0L, NA_integer_)),
    q34_3_action_calorie = if_else(Q34.3 == "1 実践している", 1L,
                            if_else(Q34.3 == "2 実践していない", 0L, NA_integer_)),
    q34_4_action_food_loss = if_else(Q34.4 == "1 実践している", 1L,
                         if_else(Q34.4 == "2 実践していない", 0L, NA_integer_)),
    
    ## Q35 野菜摂取量
    q35_fruit_veg_intake = case_when(
      Q35 == "1．小鉢1皿" ~ 1,
      Q35 == "2．小鉢2皿" ~ 2,
      Q35 == "3．小鉢3皿" ~ 3,
      Q35 == "4．小鉢4皿" ~ 4,
      Q35 == "5．小鉢5皿以上" ~ 5,
      TRUE ~ NA_integer_
    ),
    
    ## Q36 食事の楽しさ
    q36_enjoyment_of_daily_meals = case_when(
      Q36 == "1　 感じている" ~ 1,
      Q36 == "2　 感じていない" ~ 0,
      TRUE ~ NA_integer_
    ) |> factor(levels = c(0, 1)),
    
    ## Q37 共食頻度
    q37_household = case_when(
      Q37 == "1　 ほとんど毎日" ~ 5,
      Q37 == "2　 週に4～5日" ~ 4,
      Q37 == "3　 週に2～3日" ~ 3,
      Q37 == "4　 週に1日程度" ~ 2,
      Q37 == "5　 月に1～2回程度" ~ 1,
      Q37 == "6　 ほとんどない" ~ 0,
      TRUE ~ NA_integer_
    ),
    
    ## Q38 市の地産地消への取組評価
    q38_perception_city_promotes_local_food = case_when(
      Q38 == "1　 そう思う" ~ "strongly_agree",
      Q38 == "2　 どちらかといえばそう思う" ~ "agree",
      Q38 == "3　 どちらかといえばそう思わない" ~ "disagree",
      Q38 == "4　 そう思わない" ~ "strongly_disagree",
      TRUE ~ NA_character_
    ) |> factor(
      levels = c("strongly_disagree", "disagree", "agree", "strongly_agree"),
      ordered = TRUE
    )
  ) %>%
  select(-starts_with("tmp_"))


#mental health issues
df <- df %>%
  mutate(
    q39_outing_frequency = case_when(
      Q39 == "1　 週5日以上"     ~ "5plus_days_per_week",
      Q39 == "2　 週3～4日程度" ~ "3_4_days_per_week",
      Q39 == "3　 週1～2日程度" ~ "1_2_days_per_week",
      Q39 == "4　 週1日未満"    ~ "less_than_1_day_per_week",
      Q39 == "5　 外出しない"   ~ "do_not_go_out",
      TRUE ~ NA_character_
    ),
    q39_outing_frequency = factor(
      q39_outing_frequency,
      levels = c("do_not_go_out","less_than_1_day_per_week","1_2_days_per_week","3_4_days_per_week","5plus_days_per_week")
    ),
    
    q40_has_someone_to_talk_to = case_when(
      Q40 == "1   いる"  ~ 1L,
      Q40 == "2   いない" ~ 0L,
      TRUE ~ NA_integer_
    ),
    q40_has_someone_to_talk_to = factor(q40_has_someone_to_talk_to, levels = c(0,1)),
    
    q41_feels_no_social_connections = case_when(
      Q41 == "1　 決してない"     ~ "never",
      Q41 == "2　 ほとんどない"   ~ "rarely",
      Q41 == "3　 時々ある"       ~ "sometimes",
      Q41 == "4　 常にある"       ~ "always",
      TRUE ~ NA_character_
    ),
    q41_feels_no_social_connections = factor(q41_feels_no_social_connections, levels = c("never","rarely","sometimes","always")),
    
    q42_feels_left_behind = case_when(
      Q42 == "1　 決してない"     ~ "never",
      Q42 == "2　 ほとんどない"   ~ "rarely",
      Q42 == "3　 時々ある"       ~ "sometimes",
      Q42 == "4　 常にある"       ~ "always",
      TRUE ~ NA_character_
    ),
    q42_feels_left_behind = factor(q42_feels_left_behind, levels = c("never","rarely","sometimes","always")),
    
    q43_feels_isolated = case_when(
      Q43 == "1　 決してない"     ~ "never",
      Q43 == "2　 ほとんどない"   ~ "rarely",
      Q43 == "3　 時々ある"       ~ "sometimes",
      Q43 == "4　 常にある"       ~ "always",
      TRUE ~ NA_character_
    ),
    q43_feels_isolated = factor(q43_feels_isolated, levels = c("never","rarely","sometimes","always")),
    
    q44_has_consultation_partner_for_worries = case_when(
      Q44 == "1　 いる"  ~ 1L,
      Q44 == "2　 いない" ~ 0L,
      TRUE ~ NA_integer_
    ),
    q44_has_consultation_partner_for_worries = factor(q44_has_consultation_partner_for_worries, levels = c(0,1)),
    
    q46_knows_gatekeeper_term = case_when(
      Q46 == "1．聞いたことがあり、内容も知っている" ~ "know_content",
      Q46 == "2．聞いたことはあるが、内容は知らない" ~ "heard_only",
      Q46 == "3．知らない"                           ~ "do_not_know",
      TRUE ~ NA_character_
    ),
    q46_knows_gatekeeper_term = factor(q46_knows_gatekeeper_term, levels = c("do_not_know","heard_only","know_content")),
    
    q47_sleep_duration = case_when(
      Q47 == "5時間未満"            ~ "lt5h",
      Q47 == "5時間以上6時間未満"   ~ "5_6h",
      Q47 == "6時間以上7時間未満"   ~ "6_7h",
      Q47 == "7時間以上8時間未満"   ~ "7_8h",
      Q47 == "8時間以上9時間未満"   ~ "8_9h",
      Q47 == "9時間以上"            ~ "ge9h",
      TRUE ~ NA_character_
    ),
    q47_sleep_duration = factor(q47_sleep_duration, levels = c("lt5h","5_6h","6_7h","7_8h","8_9h","ge9h")),
    
    q48_sleep_recovery = case_when(
      Q48 == "1　 充分とれている"       ~ "well_rested",
      Q48 == "2　 まあまあとれている"   ~ "somewhat_rested",
      Q48 == "3　 あまりとれていない"   ~ "not_much",
      Q48 == "4　 まったくとれていない" ~ "not_at_all",
      TRUE ~ NA_character_
    ),
    q48_sleep_recovery = factor(q48_sleep_recovery, levels = c("well_rested","somewhat_rested","not_much","not_at_all")),
    
    q49_sleep_quality_knowledge = case_when(
      Q49 == "1　 知っている" ~ 1L,
      Q49 == "2　 知らない"   ~ 0L,
      TRUE ~ NA_integer_
    ),
    q49_sleep_quality_knowledge = factor(q49_sleep_quality_knowledge, levels = c(0,1)),
    
    q50_sleep_quality_practice = case_when(
      Q50 == "1　 実践している" ~ 1L,
      Q50 == "2　 実践していない" ~ 0L,
      TRUE ~ NA_integer_
    ),
    q50_sleep_quality_practice = factor(q50_sleep_quality_practice, levels = c(0,1))
  )

#the multiple choice of the mental health
make_multi_dummy <- function(x, pattern) {
  case_when(
    is.na(x) ~ NA_integer_,
    str_detect(x, pattern) ~ 1L,
    TRUE ~ 0L
  )}

df <- df %>%
  mutate(
    q39_1_outdoor_school_work   = make_multi_dummy(Q39.1, "1　 仕事・学校"),
    q39_1_outdoor_social        = make_multi_dummy(Q39.1, "2　 人とのつきあい・交流"),
    q39_1_outdoor_hobby_exercise= make_multi_dummy(Q39.1, "3　 趣味や娯楽、散歩や運動"),
    q39_1_outdoor_volunteer     = make_multi_dummy(Q39.1, "4　 地域活動・ボランティア活動"),
    q39_1_outdoor_daily_errands = make_multi_dummy(Q39.1, "5　 食事・買い物・日常の用事"),
    q39_1_outdoor_medical       = make_multi_dummy(Q39.1, "6　 通院"),
    q39_1_outdoor_other         = make_multi_dummy(Q39.1, "7　 その他")
  )

df <- df %>%
  mutate(
    q45_response_avoid_talk        = make_multi_dummy(Q45, "1．"),
    q45_response_persuade_no_suicide = make_multi_dummy(Q45, "2．"),
    q45_response_scold             = make_multi_dummy(Q45, "3．"),
    q45_response_encourage         = make_multi_dummy(Q45, "4．"),
    q45_response_empathize         = make_multi_dummy(Q45, "5．"),
    q45_response_refer_professional= make_multi_dummy(Q45, "6．"),
    q45_response_listen            = make_multi_dummy(Q45, "7．"),
    q45_response_unsure            = make_multi_dummy(Q45, "8．"),
    q45_response_other             = make_multi_dummy(Q45, "9．")
  )

df <- df %>%
  mutate(
    q51_consultation_saijo_hc        = make_multi_dummy(Q51, "1　 西条保健所"),
    q51_consultation_city_center     = make_multi_dummy(Q51, "2　 西条市保健センター"),
    q51_consultation_pref_center     = make_multi_dummy(Q51, "3　 愛媛県心と体の健康センター"),
    q51_consultation_lifeline        = make_multi_dummy(Q51, "4　 愛媛いのちの電話"),
    q51_consultation_psychiatry      = make_multi_dummy(Q51, "5　 精神科"),
    q51_consultation_community       = make_multi_dummy(Q51, "6　 地域包括支援センター"),
    q51_consultation_child_family    = make_multi_dummy(Q51, "7　 こども家庭センター"),
    q51_consultation_disability      = make_multi_dummy(Q51, "8　 障がい者相談支援センター"),
    q51_consultation_none            = make_multi_dummy(Q51, "9　 知っている窓口はない"),
    q51_consultation_other           = make_multi_dummy(Q51, "10　 その他")
  )



#healthcare access
df <- df %>%
  mutate(
    q52_has_place_to_consult_healthcare = case_when(
      Q52 == "1　 知っていて、利用している"      ~ "know_and_use",
      Q52 == "2　 知っているが、利用していない"  ~ "know_but_not_use",
      Q52 == "3　 知らない・わからない"          ~ "dont_know",
      TRUE                                       ~ NA_character_
    ),
    q52_has_place_to_consult_healthcare = factor(
      q52_has_place_to_consult_healthcare,
      levels = c("know_and_use", "know_but_not_use", "dont_know")
    ),
    
    q53_knows_emergency_phone_services = case_when(
      Q53 == "1　両方知っている"      ~ "know_both",
      Q53 == "2　#7119は知っている"   ~ "know_7119_only",
      Q53 == "3　#8000は知っている"   ~ "know_8000_only",
      Q53 == "4　両方知らない"        ~ "know_neither",
      TRUE                            ~ NA_character_
    ),
    q53_knows_emergency_phone_services = factor(
      q53_knows_emergency_phone_services,
      levels = c("know_neither", "know_7119_only", "know_8000_only", "know_both")
    ),
    
    q54_used_emergency_phone_services = case_when(
      Q54 == "1　両方利用したことがある"      ~ "used_both",
      Q54 == "2　#7119は利用したことがある"   ~ "used_7119_only",
      Q54 == "3　#8000は利用したことがある"   ~ "used_8000_only",
      Q54 == "4　両方利用したことがない"      ~ "used_neither",
      TRUE                                    ~ NA_character_
    ),
    q54_used_emergency_phone_services = factor(
      q54_used_emergency_phone_services,
      levels = c("used_neither", "used_7119_only", "used_8000_only", "used_both")
    ),
    
    q55_feels_local_healthcare_access_secure = case_when(
      Q55 == "1　そう思う"                    ~ "strongly_agree",
      Q55 == "2　どちらかといえばそう思う"    ~ "somewhat_agree",
      Q55 == "3　どちらかといえばそう思わない"~ "somewhat_disagree",
      Q55 == "4　そう思わない"                ~ "strongly_disagree",
      TRUE                                    ~ NA_character_
    ),
    q55_feels_local_healthcare_access_secure = factor(
      q55_feels_local_healthcare_access_secure,
      levels = c("strongly_agree", "somewhat_agree", "somewhat_disagree", "strongly_disagree")
    )
  )


#helathy environment
df <- df %>%
  mutate(
    q56_workplace_support_health = case_when(
      Q56 == "1　そう思う" ~ "strongly_agree",
      Q56 == "2　どちらかといえばそう思う" ~ "somewhat_agree",
      Q56 == "3　どちらかといえばそう思わない" ~ "somewhat_disagree",
      Q56 == "4　そう思わない" ~ "strongly_disagree",
      Q56 == "5　勤め先がない・該当しない（自営業・主婦・学生などを含む）" ~ "not_applicable",
      TRUE ~ NA_character_
    ),
    q56_workplace_support_health = factor(
      q56_workplace_support_health,
      levels = c("strongly_agree","somewhat_agree","somewhat_disagree","strongly_disagree","not_applicable")
    ),
    
    q57_knows_kenko_ambassador = case_when(
      Q57 == "1　 よく知っている" ~ "know_well",
      Q57 == "2　 聞いたことはあるが、詳しくは知らない" ~ "heard_but_not_detail",
      Q57 == "3　 知らない" ~ "dont_know",
      TRUE ~ NA_character_
    ),
    q57_knows_kenko_ambassador = factor(
      q57_knows_kenko_ambassador,
      levels = c("dont_know","heard_but_not_detail","know_well")
    ),
    
    q58_city_has_easy_health_opportunities = case_when(
      Q58 == "1　 そう思う" ~ "strongly_agree",
      Q58 == "2　 どちらかといえばそう思う" ~ "somewhat_agree",
      Q58 == "3　 どちらかといえばそう思わない" ~ "somewhat_disagree",
      Q58 == "4　 そう思わない" ~ "strongly_disagree",
      TRUE ~ NA_character_
    ),
    q58_city_has_easy_health_opportunities = factor(
      q58_city_has_easy_health_opportunities,
      levels = c("strongly_agree","somewhat_agree","somewhat_disagree","strongly_disagree")
    )
  )

q59_map <- c(
  "1　市の保健センターの健康講座に参加" = "q59_01_city_health_center_classes",
  "2　市のスポーツイベントや健康イベントに参加" = "q59_02_city_sports_health_events",
  "3　地域や民間のスポーツイベントや健康イベントに参加" = "q59_03_community_private_events",
  "4　地域のフィットネスクラブやジムに加入" = "q59_04_gym_membership",
  "5　職場の健康に関する取り組みに参加" = "q59_05_workplace_health_programs",
  "6　スマートウォッチや健康アプリなどで健康管理" = "q59_06_smartwatch_apps",
  "7　公園や緑地でウォーキングやジョギング、ストレッチ" = "q59_07_park_walking_jogging_stretch",
  "8　プールで水泳やアクアビクス" = "q59_08_pool_swim_aqua",
  "9　オンラインサービスを利用(フィットネス、エクササイズ、ヨガ、筋トレ、ピラティス など)" = "q59_09_online_fitness_services",
  "10　栄養バランスを考えた食事宅配サービス(健康食)を利用" = "q59_10_meal_delivery_healthy",
  "11　特に利用している場所やサービス、参加している活動はない" = "q59_11_none",
  "12　その他" = "q59_12_other"
)
apply_multi_dummy <- function(df, src_var, option_map) {
  for (pat in names(option_map)) {
    new_var <- option_map[[pat]]
    
    df[[new_var]] <- make_multi_dummy(
      x = df[[src_var]],
      pattern = pat
    )
  }
  df
}
df <- apply_multi_dummy(df, "Q59", q59_map)


#basic demographics
df <- df %>%
  mutate(
    sex = case_when(
      X.性別. == "1．男性" ~ "male",
      X.性別. == "2．女性" ~ "female",
      X.性別. == "3．回答しない" ~ "no_answer",
      TRUE ~ NA_character_
    ),
    sex = factor(sex, levels = c("female","male","no_answer")))

df <- df %>%
  mutate(
    age_group = case_when(
      X.年齢...R8年4月1日現在.. == "20～24歳" ~ "20-24",
      X.年齢...R8年4月1日現在.. == "25～29歳" ~ "25-29",
      X.年齢...R8年4月1日現在.. == "30～34歳" ~ "30-34",
      X.年齢...R8年4月1日現在.. == "35～39歳" ~ "35-39",
      X.年齢...R8年4月1日現在.. == "40～44歳" ~ "40-44",
      X.年齢...R8年4月1日現在.. == "45～49歳" ~ "45-49",
      X.年齢...R8年4月1日現在.. == "50～54歳" ~ "50-54",
      X.年齢...R8年4月1日現在.. == "55～59歳" ~ "55-59",
      X.年齢...R8年4月1日現在.. == "60～64歳" ~ "60-64",
      X.年齢...R8年4月1日現在.. == "65～69歳" ~ "65-69",
      X.年齢...R8年4月1日現在.. == "70歳以上" ~ "70+",
      TRUE ~ NA_character_
    ))
df <- df %>%
  mutate(
    age_cat_2 = case_when(
      age_group %in% c("20-24","25-29","30-34","35-39") ~ "20-39",
      age_group %in% c("40-44","45-49","50-54","55-59","60-64") ~ "40-64",
      age_group %in% c("65-69","70+") ~ "65+",
      TRUE ~ NA_character_
    ),
    age_cat_2 = factor(
      age_cat_2,
      levels = c("20-39", "40-64", "65+")    )  )


df <- df %>%
  mutate(
    ## rename to analysis-friendly names
    height_cm = as.numeric(X.身長.),
    weight_kg = as.numeric(X.体重.),
    
    ## plausibility checks
    height_cm = if_else(!is.na(height_cm) & (height_cm < 100 | height_cm > 230),
                        NA_real_, height_cm),
    weight_kg = if_else(!is.na(weight_kg) & (weight_kg < 20 | weight_kg > 300),
                        NA_real_, weight_kg),
    ## BMI
    bmi = if_else(
      !is.na(height_cm) & !is.na(weight_kg),
      weight_kg / ( (height_cm / 100)^2 ),
      NA_real_
    ),
    ## BMI category
    weight_category = case_when(
      is.na(bmi)        ~ NA_character_,
      bmi < 18.5        ~ "underweight",
      bmi < 25          ~ "normal",
      bmi < 30          ~ "overweight",
      bmi >= 30         ~ "obese",
      TRUE              ~ NA_character_
    ),
    weight_category = factor(
      weight_category,
      levels = c("normal", "underweight", "overweight", "obese")  )  )

#residence area
area_map <- c(
  "1．玉津"       = "Tamatsu",
  "2．飯岡"       = "Iioka",
  "3．西条"       = "Saijo",
  "4．神拝"       = "Kamibai",
  "5．大町"       = "Omachi",
  "6．神戸"       = "Kambe",
  "7．禎瑞"       = "Tezui",
  "8．橘"         = "Tachibana",
  "9．氷見"       = "Himi",
  "10．加茂"      = "Kamo",
  "11．大保木"    = "Ooki",
  "13．周布"      = "Shufu",
  "14．吉井"      = "Yoshii",
  "15．多賀"      = "Taga",
  "16．壬生川"    = "Nyugawa",
  "17．国安"      = "Kuniyasu",
  "18．吉岡"      = "Yoshioka",
  "19．庄内"      = "Shonai",
  "20．三芳"      = "Miyoshi",
  "21．楠河"      = "Kusunoki",
  "22．丹原"      = "Tanbara",
  "23．徳田"      = "Tokuda",
  "24．田野"      = "Tano",
  "25．中川"      = "Nakagawa",
  "26．桜樹"      = "Sakuragi",
  "27．小松"      = "Komatsu",
  "28．石根"      = "Ishine",
  "29．わからない" = "Unknown"
)

df <- df %>%
  mutate(
    res_area = recode(X.居住地区., !!!area_map, .default = NA_character_),
    res_area = factor(res_area)
  )

#occupation
df <- df %>%
  mutate(
    occupation = case_when(
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "１　 管理職(官公庁や事業所の役員、部課長等)" ~ "management",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "２　 専門職(医師、弁護士、教授、僧侶等)" ~ "professional",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "３　 事務従事者（一般事務、公務員、保育士、看護師等）" ~ "clerical",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "４　 サービス業従事者" ~ "service",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "５　 販売従事者（店員、自営業店主、店長、卸売業等）" ~ "sales",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "６　 農林水産業従事者" ~ "agriculture_fishery",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "７　 保安職業従事者(警察官、自衛官、海上保安官、看守等)" ~ "security",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "８　 生産工程(製造業)従事者" ~ "manufacturing",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "９　 輸送･運搬業従事者(鉄道･トラック･船等の運転、郵便･宅配等)" ~ "transport",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "１０ 　建設業従事者" ~ "construction",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "１１　 パート従事者" ~ "part_time",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "１２　 学生" ~ "student",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "１３ 　家事従事者" ~ "housework",
      X.職業.あなたご自身のお仕事は.大きく分けて以下のどれにあたりますか..あてはまるものを1つお選びください.. == "１４　 無職" ~ "unemployed",
      TRUE ~ NA_character_
    ),
    occupation_worktype = case_when(
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "1 　農林水産業（ただし、第二種兼業や農産物加工・水産物加工は含まない）" ~ "agriculture_fishery",
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "2　 庶務、人事、経理などの事務的職業" ~ "clerical",
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "3　 店員、小売業、卸し、不動産仲介、保険外交、旅行ガイドなどの販売的職業" ~ "sales",
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "4　 工場作業員、理容師、調理師、運転手、建設作業員などの熟練・労務的職業" ~ "skilled_labor",
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "5　 医師、弁護士、教師、技術者など専門的知識を要する専門的職業" ~ "professional",
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "6　 企業、官公庁における課長職以上の管理的職業" ~ "management",
      X.上の設問で.4...9.を選んだ方にお聞きします..従業先でどのような仕事をしていますか.あてはまるものを1つお選びください..どこに分類できるか分からない場合は..その他.をお選びください.. == "7　 その他" ~ "other",
      TRUE ~ NA_character_
    ))

#household structure and insurance
df<- df %>%
  mutate(
    household_structure = case_when(
      X.家族構成. == "1　 単身（一人暮らし）" ~ "single",
      X.家族構成. == "2　 夫婦のみ" ~ "couple_only",
      X.家族構成. == "3　 夫婦と子（２世代の同居）" ~ "couple_with_children",
      X.家族構成. == "4　 夫のみまたは妻のみと子（２世代の同居）" ~ "single_parent_with_children",
      X.家族構成. == "5　 両親、夫婦、子（３世代かそれ以上の同居）" ~ "three_generation_or_more",
      X.家族構成. == "6　 その他" ~ "other",
      TRUE ~ NA_character_),
    household_financial = case_when(
      X.家計の状況. == "1　ゆとりがある" ~ "comfortable",
      X.家計の状況. == "2　どちらかといえばゆとりがある" ~ "somewhat_comfortable",
      X.家計の状況. == "3　どちらかといえば苦しい" ~ "somewhat_difficult",
      X.家計の状況. == "4　苦しい" ~ "difficult",
      TRUE ~ NA_character_
    ),
    household_financial = factor(
      household_financial,
      levels = c("comfortable","somewhat_comfortable","somewhat_difficult","difficult")
    ),
    health_insurance = case_when(
      X.健康保険. == "1．国民健康保険（自営業、年金生活者、非正規雇用者等）" ~ "national_health_insurance",
      X.健康保険. == "2．後期高齢者医療（75歳以上、障がい認定で後期高齢者医療に加入している65～74歳）" ~ "late_elderly_medical",
      X.健康保険. == "3．健康保険組合（大企業のサラリーマン等）" ~ "health_insurance_society",
      X.健康保険. == "4．全国健康保険協会／協会けんぽ（中小企業のサラリーマン等）" ~ "kyokai_kenpo",
      X.健康保険. == "5．共済組合（公務員等）" ~ "mutual_aid_association",
      X.健康保険. == "6．加入していない" ~ "uninsured",
      X.健康保険. == "7．わからない" ~ "dont_know",
      X.健康保険. == "8．その他" ~ "other",
      TRUE ~ NA_character_
    ))

names(df)
#save the created dataset
vars_clean <- c(
  # IDs / basics
  "id",
  "ans_method",
  
  # Health status & motivation
  "q1_self_rated_health",
  "q2_activity_limitation",
  "q3_diet_motivation",
  "q3_exercise_motivation",
  "q3_sleep_motivation",
  "q3_weight_motivation",
  "q3_checkup_numbers_motivation",
  
  # Information sources
  paste0("q4_", sprintf("%02d", 1:11)),
  paste0("q5_", sprintf("%02d", 1:9)),
  
  # Checkups / oral health
  "q06_health_checkup_last_year",
  "q06_1_health_checkup_occasion",
  "q06_2_reason_no_checkup",
  "q07_toothbrushing_frequency",
  "q08_oral_checkup",
  "q09_know_correct_toothbrushing_method",
  "q10_know_oral_disease_systemic_link",
  
  # Smoking / alcohol
  "q11_smoking_status",
  "q11_1_interest_in_quitting_smoking",
  "q12_know_smoking_cessation_clinic",
  "q13_alcohol_drinking_frequency",
  "q13_1_alcohol_amount_sake_equivalent",
  "q13_2_interest_in_reducing_alcohol",
  "q14_alcohol_literacy",
  "q15_1_smoking",
  "q15_2_alcohol",
  "q15_3_exercise_motivation",
  "q15_4_cancer_prevention_knowledge_hpv_vaccine",
  "q15_5_cancer_prevention_knowledge_h_pylori_eradication",
  "q16_vax_literacy",
  
  # Cancer screening
  grep("^q17_|^q18_|^q19_", names(df), value = TRUE),
  
  # Reproductive / exercise
  "q20_preconception",
  "q21_postpartum_depression",
  "q22_exercise",
  "q23_walking",
  "q23_1_step",
  "q23_2_time",
  "q24_exercise_event_participation",
  "q25_exercise_evemt_knowledge",
  "q26_exercise_knewledge",
  "q27_exercise_practice",
  
  # Diet / nutrition
  "q28_interest_in_shokuiku",
  "q29_1_eat_breakfast",
  "q29_2_eat_lunch",
  "q29_3_eat_dinner",
  "q30_awareness_local_produt",
  "q31_balanced_meals_twice_daily_in_week",
  "q32_chew_well",
  grep("^q33_", names(df), value = TRUE),
  grep("^q34_", names(df), value = TRUE),
  "q35_fruit_veg_intake",
  "q36_enjoyment_of_daily_meals",
  "q37_household",
  "q38_perception_city_promotes_local_food",
  
  # Mental health
  "q39_outing_frequency",
  grep("^q39_1_", names(df), value = TRUE),
  "q40_has_someone_to_talk_to",
  "q41_feels_no_social_connections",
  "q42_feels_left_behind",
  "q43_feels_isolated",
  "q44_has_consultation_partner_for_worries",
  grep("^q45_", names(df), value = TRUE),
  "q46_knows_gatekeeper_term",
  "q47_sleep_duration",
  "q48_sleep_recovery",
  "q49_sleep_quality_knowledge",
  "q50_sleep_quality_practice",
  grep("^q51_", names(df), value = TRUE),
  
  # Healthcare access
  "q52_has_place_to_consult_healthcare",
  "q53_knows_emergency_phone_services",
  "q54_used_emergency_phone_services",
  "q55_feels_local_healthcare_access_secure",
  
  # Environment
  "q56_workplace_support_health",
  "q57_knows_kenko_ambassador",
  "q58_city_has_easy_health_opportunities",
  "q59_01_city_health_center_classes",                                                                                                                                                 
  "q59_02_city_sports_health_events",                                                                                                                                                  
  "q59_03_community_private_events",                                                                                                                                                   
  "q59_04_gym_membership",                                                                                                                                                             
  "q59_05_workplace_health_programs",                                                                                                                                                  
  "q59_06_smartwatch_apps",                                                                                                                                                            
  "q59_07_park_walking_jogging_stretch",                                                                                                                                               
  "q59_08_pool_swim_aqua",                                                                                                                                                             
  "q59_09_online_fitness_services",                                                                                                                                                    
  "q59_10_meal_delivery_healthy",                                                                                                                                                      
  "q59_11_none",                                                                                                                                                                       
  "q59_12_other",
  
  # Demographics / anthropometrics
  "sex",
  "age_group",
  "age_cat_2",
  "height_cm",
  "weight_kg",
  "bmi",
  "weight_category",
  "res_area",
  "occupation",
  "occupation_worktype",
  "household_structure",
  "household_financial",
  "health_insurance"
)
df_cleaned <- df %>%
  select(any_of(vars_clean))

saveRDS(df_cleaned, "/Users/kushibuchimio/Desktop/2026survey/saijo_quest_cleaned")

