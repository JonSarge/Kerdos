#################################################
# Mike Spence
# UK Horse Racing Model - National Hunt (Jumps)
#
# commenced: 28.10.2026; updated: 28.10.2026
#
# Actions:
#  - data processing
#  - feature engineering
#  - multinomial logistic regression & xgboost models
#  - model accuracy comparison
#  - PnL report (flat-stake) 
#  - bet strategy
#
# Ask Mike:
#  - what markets (place betting?)
#  - opening fixed prices?
#  - other project objectives?
#  - are all features accessible on raceday?
#################################################

library(dplyr)
library(stringr)
library(tidyverse)
library(vip)
library(probably)
library(themis)
library(RMariaDB)
library(slider)
library(gert)

ch=function(x){as.character(x)}
fct=function(x){as.factor(x)}
nm=function(x){as.numeric(x)}
options(dplyr.summarise.inform = FALSE); options(scipen=99)


#### LOAD SOURCE DATA from wd ####


# load relevant raw Kerdos data (pre-feature engineering)
# if(!exists('gb_racing_sql')){
#   # SQL connection
#   kon <- dbConnect(
#     MariaDB(),
#     user     = "avnadmin",
#     password = "AVNS_hiTM-DHel0T90WLNRQx",
#     dbname   = "master-db",
#     host     = "mysql-20d0ecf2-jonsargent15-c8e7.c.aivencloud.com",
#     port     = 24081
#   )
#   # get sql data
#   gb_racing_sql <- dbGetQuery(kon, "select distinct * from gb_racing_data where scheduledtimeofracegmt >= '2024-01-01'")
# }

# load csv with all data then cull cols for final rda save

#vars <- readLines("col_names.txt")

# gb_racing_data_nh_all <- read.csv('gb_racing_data_nh.csv')
# gb_racing_data_nh <- gb_racing_data_nh_all %>% 
#   bind_rows(., nh_output) %>%
#   select(all_of(vars), 
#          bsp_60, bsp_10, bsp_5, sb_o, 
#          sb_m) 
# save(gb_racing_data_nh, file='gb_racing_data_nh.rda')

# load raw data
load('gb_racing_data_nh.rda')

#load flucs data
#load("kerdos_flucs_data.rda")

# load recent raw data from Mike and select relevant (stored) cols only
#gb_data_recent_1 <- read.csv("gb_recent_data.csv")

# market_data_recent <- gb_data_recent_1 %>%
#   select(names(flucs_data))

#flucs_data <- flucs_data %>% bind_rows(., market_data_recent)

# final recent data to be rbinded
# gb_data_recent <- gb_data_recent_1 %>%
#   select(names(gb_racing_sql)) %>%
#   mutate(raceid=ch(raceid))

source('gb_ratings_calcs_nh.rda')

# new k rating, J/T ratings & last run movement
ratings_df <- ratings_dat %>%
  select(raceid, horsecode, kerdos_rating=k_rating, jockey_rank, 
         jockey_rating, jockey_rating_change, jockey_rating_last_run,
         trainer_rank, trainer_rating, trainer_rating_change, 
         trainer_rating_last_run)

#### FEATURE ENGINEERING #####

# loadNewData = 0

# price intervals
bsp_int=c(seq(0, 10, 2.5), 15, 25, 50, 1001)


#### class rank data prep ####
# 
# # class ranks
class_rankings <- read.csv('gb_racing_raceclass_nh.csv') %>%
  mutate(across(c(raceclass), ~as.factor(.)))

# fill NA's
class_ranking_groups_fill <- class_rankings %>%
   group_by(racetype, raceclass, age_category) %>%
   mutate(blended_score_ave=mean(blended_score),
          rank_median=median(own_rank),
          raceclass=as.factor(raceclass)) %>%
   ungroup() %>%
   select(racecode, raceclass, age_category, rank_median, blended_score_ave) %>%
   unique()


# Needs columns: ages    e.g. "6 | 7 | 9"
#                genders e.g. "g | g | f"
# Adds:          age_category, gender_category
# Rules mirror the 'assignment_rules' sheet (applied in order, first match wins).
classify_races <- function(df) {
  df %>%
    mutate(
      age_vec    = map(str_split(horseage, "\\s*\\|\\s*"), as.integer),
      gender_vec = str_split(horsegender, "\\s*\\|\\s*"),
      
      min_age = map_int(age_vec, ~ min(.x)),
      max_age = map_int(age_vec, ~ max(.x)),
      
      has_g_or_c = map_lgl(gender_vec, ~ any(.x %in% c("g", "c"))),
      all_f      = map_lgl(gender_vec, ~ all(.x == "f")),
      all_m      = map_lgl(gender_vec, ~ all(.x == "m")),
      only_f_m   = map_lgl(gender_vec, ~ all(.x %in% c("f", "m")))
    ) %>%
    mutate(
      age_category = case_when(
        min_age == 3 & max_age == 3 ~ "3yo-only",
        min_age == 4 & max_age == 4 ~ "4yo-only",
        max_age <= 5                ~ "Juvenile (age-restricted, combined)",
        min_age == 3                ~ "3yo+",
        max_age <= 7                ~ "Young (age-capped)",
        max_age >= 8                ~ "Older (4yo+)",
        TRUE                        ~ NA_character_
      ),
      sex_category = case_when(
        has_g_or_c ~ "Open",
        all_f      ~ "Fillies only",
        all_m      ~ "Mares only",
        only_f_m   ~ "Fillies & Mares",
        TRUE       ~ NA_character_   # unexpected sex codes: check these rows
      )
    ) %>%
    select(-age_vec, -gender_vec, -min_age, -max_age,
           -has_g_or_c, -all_f, -all_m, -only_f_m)
}



# get GB Flat Races - bind all years here!
gb_jumps_all_cols <- gb_racing_data_nh %>% 
  unique() %>%
  # append recent data
    # {if (loadNewData == 1) bind_rows(., gb_data_recent) else .} %>%
  # primary model filters
  filter(countrycode=='GBR',
         racetype %in% c('Chase', 'Hurdle'),
         !is.na(betfairwinsp)
  ) %>%
  # add relevant vars (win, profit etc)
  mutate(meetingdate=as.Date(scheduledtimeofracegmt),
         year=year(meetingdate),
         month=month(meetingdate, label = TRUE, abbr = TRUE),
         # 6-monthly Period (for ratings)
         period = case_when(
           meetingdate >= "2023-07-01" & meetingdate <= "2023-12-31" ~ 0,
           meetingdate >= "2024-01-01" & meetingdate <= "2024-06-30" ~ 1,
           meetingdate >= "2024-07-01" & meetingdate <= "2024-12-31" ~ 2,
           meetingdate >= "2025-01-01" & meetingdate <= "2025-06-30" ~ 3,
           meetingdate >= "2025-07-01" & meetingdate <= "2025-12-31" ~ 4,
           meetingdate >= "2026-01-01" & meetingdate <= "2026-06-30" ~ 5,
           meetingdate >= "2026-07-01" & meetingdate <= "2026-12-31" ~ 6,
           TRUE ~ NA_real_
         ),
         # target variable (multinomial)
         finish_group = case_when(
           positionofficial == 1 ~ "Win",
           positionofficial %in% 2:3 ~ "Place",
           positionofficial %in% 4:6 ~ "Unplaced", 
           TRUE ~ "Out_of_Money"
         ),
         finish_group = factor(finish_group, levels = c("Win", "Place", "Unplaced", "Out_of_Money")),
         # target variable (binary)
         finish_group_binary = factor(
           ifelse(positionofficial == 1, "Win", "Not_Win"),
           levels = c("Win", "Not_Win")
         ),
         field_size = case_when(
           numberofrunners < 6 ~ 'Small',
           between(numberofrunners, 6, 10) ~ 'Medium',
           between(numberofrunners, 11, 16) ~ 'Large',
           TRUE ~ 'Very Large'
         ),
         # fill raceclass NA's
         raceclass_pred = case_when(
           racecode %in% c('G1','G2','G3','L') ~ 1,
           ratinglimitupper > 105 ~ 1, # CHECK THIS!!!
           between(ratinglimitupper, 100, 105) ~ 2,
           between(ratinglimitupper, 86, 99) ~ 3,
           between(ratinglimitupper, 76, 85) ~ 4,
           between(ratinglimitupper, 66, 75) ~ 5,
           between(ratinglimitupper, 45, 65) ~ 6,
           TRUE ~ raceclass
         ),
         raceclass = ifelse(is.na(raceclass), raceclass_pred, raceclass),
         # class changes
         class_prior = case_when(
           raceclass > run1_raceclass ~ 'Down',
           raceclass < run1_raceclass ~ 'Up',
           raceclass == run1_raceclass ~ 'Same',
           TRUE ~ NA  
         ),
         # Create relative weight feature
         weight_relative = scale(weightcarried)[,1],
         # convert distance to meters
         distance_m=distance*201.168,
         #daysoff adj
         daysoff = ifelse(is.na(daysoff), 0, daysoff),
         # pace prediction
         pace_pred = nm(str_extract(pacemapdata, '\\d+$')),
         # win vars
         win=ifelse(positionofficial == 1, 1, 0),
         win_place=ifelse(positionofficial %in% c(1, 2, 3), 1, 0),
         # profit for roi
         profit=win*betfairwinsp-1,
         # bsp intervals
         bsp_index=cut(betfairwinsp, bsp_int, right=F, labels=F),
         bsp_bin=gsub(',','-', gsub('\\)', '\\]', cut(betfairwinsp, bsp_int, right=F))),
         # market implied prob
         bsp_prob=(1/betfairwinsp),
         run1_bsp_prob=1/run1_betfairwinsp,
         # bsp run1 to run0 bsp fluc
         run1_betfairwinsp = ifelse(is.na(run1_betfairwinsp)|run1_betfairwinsp==0, betfairwinsp, run1_betfairwinsp),
         bsp_run1_fluc = (run1_betfairwinsp-betfairwinsp)/run1_betfairwinsp,
         bsp_run1_fluc = ifelse(bsp_run1_fluc < -2, -2, bsp_run1_fluc),
         bsp_prob_run1_fluc = (bsp_prob - run1_bsp_prob),
         bsp_prob_run1_fluc = ifelse(is.na(bsp_prob_run1_fluc), 0, bsp_prob_run1_fluc)) %>%
  # race-specific vars
  group_by(raceid) %>%
  mutate(fave_price=min(ispdecimal)) %>% 
  ungroup() %>%
  arrange(scheduledtimeofracegmt)


# dupe records
pre_model_data_dupes <- gb_jumps_all_cols %>%
  group_by(raceid, horsecode) %>%
  filter(n()>1) %>% ungroup()
if(nrow(pre_model_data_dupes)>0) cat("CHECK RUNNER DUPES!!!")



#### Feature engineering ####

# factor vars
factor_vars = c('racenumber', 'positionofficial', 'horsegender', 'distancetype', 'racetype', 'raceclass',  
                'racesurfacename',  'racecode', 'going',  'iphintsoverallpace', 'pacemapdata', 'field_size',
                'jockeycode', 'jockeyfullname', 'trainercode', 'trainerfullname', 'ratingstars', 'rating123', 'significantimprover', 'jockeyinform', 
                'toprated', 'hottrainer', 'eligibilitysexlimit', 'preracemastersymbol', 'hotrace', 'pre_race_rating_symbol_for_16',
                'won_a_race', 'jockey_rating_last_run', 'trainer_rating_last_run'
                )  

# CHECK all NA/Zero columns
na_zero_cols_df <- gb_jumps_all_cols %>% select(raceid, scheduledtimeofracegmt, coursename, where(~all(.==0, na.rm=TRUE)))
na_cols <- na_zero_cols_df %>% summarise_all(~all(is.na(.))) %>% select_if(~.) %>% names()
print(na_cols)
zero_cols <- na_zero_cols_df %>% summarise_all(~all(.==0)) %>% select_if(~.) %>% names()
print(zero_cols)

kerdos_rating_preds = predict(kerdos_est_model, gb_jumps_all_cols)

#sim_ints <- c(120, 60, 10, 5, 0) # market price int's
sim_ints <- c(5)
i = 1

# generate pre-model df with ratings adj's
pre_model_data_1 <- gb_jumps_all_cols %>%
  # import latest Kerdos rating
  left_join(., ratings_df, by=c('raceid', 'horsecode'), suffix=c('_old', '')) %>%
  mutate(across(all_of(factor_vars), ~fct(.))) %>%
  # Scale ratings per field (try normalising by raceclass @ venue???)
  group_by(raceid) %>%
  mutate(# kerdos rating normalised
         kerdos_rating_z = nm(scale(kerdos_rating)), # z-value
         # scaled to 0-100
         kerdos_rating_adj = pnorm(kerdos_rating_z) * 100, # 0-100 adj
         # add k-rating rank per race here (after any race filtering) 
         kerdos_rating_rank=rank(-kerdos_rating, ties.method="min"),
         bsp_rank=rank(betfairwinsp, ties.method="min"),
         ) %>% ungroup() %>%
  relocate(contains('kerdos_rating'), .after=pre_race_rating_adjusted) %>%
  select(!c(all_of(na_cols), all_of(zero_cols))) %>%
  # market features
  mutate(bsp_5=ifelse(is.na(bsp_5), bsp_60, bsp_5), # correction for a few blank bsp-5 prices
         bf_prob_60 = 1/bsp_60,
         bf_prob_10 = 1/bsp_10,
         bf_prob_5 = 1/bsp_5,
         bf_prob_0 = 1/betfairwinsp,
         bf_prob_60_5 = (bf_prob_5 - bf_prob_60),
         bf_prob_5_run1_fluc = (bf_prob_5 - run1_bsp_prob)/run1_bsp_prob,
         bf_prob_5_run1_fluc = ifelse(is.na(bf_prob_5_run1_fluc), 0, bf_prob_5_run1_fluc),
         bf_prob_10_run1_fluc = (bf_prob_10 - run1_bsp_prob)/run1_bsp_prob,
         bf_prob_10_run1_fluc = ifelse(is.na(bf_prob_10_run1_fluc), 0, bf_prob_10_run1_fluc),
         bf_prob_60_run1_fluc = (bf_prob_60 - run1_bsp_prob)/run1_bsp_prob,
         bf_prob_60_run1_fluc = ifelse(is.na(bf_prob_60_run1_fluc), 0, bf_prob_60_run1_fluc),
         bf_under_5 = fct(ifelse(bsp_60 < 5, 1, 0)),
         #age_category=ifelse(horseage <= 2, '2yo only', 'Older (3yo+, ages combined)')
         ) %>%
  group_by(raceid) %>%
  mutate(bf_prob_60_rank = rank(bsp_60, ties.method="min"),
         bf_prob_10_rank = rank(bsp_60, ties.method="min"),
         runners_under_5=sum(bsp_60<5),
         raceclass_5_6=fct(ifelse(raceclass %in% c(5, 6), 1, 0))) %>% ungroup() %>%
  mutate(jockey_rating_bin=round(jockey_rating/10),
         jockey_rating_bin=ifelse(is.na(jockey_rating_bin), 5, jockey_rating_bin),
         jockey_rating_top=case_when(
           jockey_rating_bin %in% c(9:10) ~ 1,
           jockey_rating_bin %in% c(5:8) ~ 2,
           jockey_rating_bin %in% c(1:4) ~ 3,
           TRUE ~ 3),
         trainer_rating_bin=round(trainer_rating/10),
         trainer_rating_bin=ifelse(is.na(trainer_rating_bin), 5, trainer_rating_bin),
         trainer_rating_top=case_when(
           trainer_rating_bin %in% c(8:10) ~ 1,
           trainer_rating_bin %in% c(5:7) ~ 2,
           trainer_rating_bin %in% c(1:4) ~ 3,
           TRUE ~ 3),
         # adjust bfp_prob_60 for prices > 60 mins out
         bf_prob_60 = case_when(
          sim_ints==120 ~ 1/sb_m, 
          TRUE ~ bf_prob_60
        ),
        # get relevant bf price @ int i
        bf_price = case_when(
          sim_ints[i]==120 ~ sb_m * 1.025,
          sim_ints[i]==60 ~ bsp_60,
          sim_ints[i]==10 ~ bsp_10,
          sim_ints[i]==5 ~ bsp_5,
          TRUE ~ betfairwinsp
        ),
        # get relevant bf prob @ int i
        bf_prob = 1 / bf_price, 
        # adj run1 fluc for bf prob
        bf_prob_run1_fluc = (bf_prob - run1_bsp_prob)^2,
        bf_prob_run1_fluc = ifelse(is.na(bf_prob_run1_fluc)|is.infinite(bf_prob_run1_fluc), 0, bf_prob_run1_fluc),
        # adjust profit for bf price
        betfairwinsp = bf_price # bsp_0 * 0.0 + bsp_60 * 1.0
   ) %>%
   # adj fave price for bf price
   group_by(raceid) %>%
   mutate(fave_price=min(bf_price)) %>% 
   ungroup() %>%
  arrange(scheduledtimeofracegmt, saddlecloth)

# attach class ranks
pre_model_data <- classify_races(pre_model_data_1) %>%
  left_join(., class_rankings, 
            by=c('racecode', 'racetype', 'raceclass', 'age_category', 'sex_category'))
  


# rating anomalies to be removed
ratings_remove <- pre_model_data %>% 
  #mutate(rating_diff_perc = (kerdos_rating-preraceadjustedrating)/preraceadjustedrating) %>% 
  filter(is.na(kerdos_rating)|kerdos_rating == 0) %>%
  select(all_of(race_vars), pre_race_rating_adjusted, kerdos_rating, preraceadjustedrating, 
         ends_with(c('post_race_rating_adjusted', 'performancerating')))


