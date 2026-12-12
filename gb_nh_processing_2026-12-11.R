#################################################
# KERDOS - v4 Flat All Weather Racing Model
#
# updated: 22.10.2026
#
# Actions:
#  - data preprocessing
#  - feature engineering
#  - generates test winprobs
#################################################

library(dplyr)
library(stringr)
library(tidyverse)
library(lubridate)
library(tidymodels)

ch=function(x){as.character(x)}
fct=function(x){as.factor(x)}
nm=function(x){as.numeric(x)}
options(dplyr.summarise.inform = FALSE); options(scipen=99)


#### LOAD MODEL & SOURCE DATA from wd ####

# load rds model object
final_model_test <- readRDS('gb_nh_winprobs_2026-12-11.rds')

# assume live source data is in this format
gb_data_recent <- read.csv("gb_test_data_nh.csv")

# load new Kerdos ratings
load('kerdos_new_ratings.rda')

# jockey/trainer ratings data
jockey_ratings <- read.csv('jockey_ratings_nh.csv')
trainer_ratings <- read.csv('trainer_ratings_nh.csv')


#### FEATURE ENGINEERING #####

#### Jockey/Trainer ratings prep ####
jockey_ratings_long <- jockey_ratings %>%
  filter(period==max(period)) %>%
  select(period, jockeycode, jockey_rank, starts_with('jockey_rating')) %>%
  pivot_longer(
    cols = c(jockey_rating_hurdle, jockey_rating_chase),
    names_to = "racetype",
    names_prefix = "jockey_rating_",
    values_to = "jockey_rating"
  ) %>% 
  relocate(racetype, .after=jockeycode) %>%
  mutate(racetype=str_to_title(racetype))

trainer_ratings_long <- trainer_ratings %>%
  filter(period==max(period)) %>%
  select(period, trainercode, trainer_rank, starts_with('trainer_rating')) %>%
  pivot_longer(
    cols = c(trainer_rating_hurdle, trainer_rating_chase),
    names_to = "racetype",
    names_prefix = "trainer_rating_",
    values_to = "trainer_rating"
  ) %>% 
  relocate(racetype, .after=trainercode) %>%
  mutate(racetype=str_to_title(racetype))
safe_min <- function(x) if(all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
safe_max <- function(x) if(all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)


# ratings df
ratings_df <- gb_data_recent %>%
  select(raceid, scheduledtimeofracegmt, racetype, racecode, horsecode, 
         horsegender, horseage, contains(c('jockeycode', 'jockeyfullname', 
                                           'trainercode', 'trainerfullname')), 
         preraceadjustedrating, betfairwinsp) %>%
  # new kerdos ratings
  left_join(., kerdos_new_ratings %>% select(raceid, horsecode, ends_with('_adjusted')), by=c('raceid', 'horsecode')) %>%
  # fill K na's with TF (where available) 
  mutate(across(c(preraceadjustedrating, pre_race_rating_adjusted), ~ifelse(is.na(.)|.==999, 0, .))) %>%
  mutate(
    k_rating = case_when(
      #is.na(new_rating_adjusted) & !is.na(pre_race_rating_adjusted) ~ pre_race_rating_adjusted,
      is.na(new_rating_adjusted)|new_rating_adjusted < 60 ~ 
        pmax(new_rating_adjusted, pre_race_rating_adjusted, preraceadjustedrating, na.rm = TRUE),
      new_rating_adjusted > 300 ~ preraceadjustedrating,
      TRUE ~ new_rating_adjusted
    )
  ) %>%
  # jockey ratings
  left_join(., jockey_ratings_long, by=c('racetype', 'jockeycode')) %>%
  # last run jockey ratings
  left_join(., jockey_ratings_long %>% select(period, run1_jockeycode=jockeycode, racetype, jockey_rating), 
            by=c('racetype', 'run1_jockeycode'), suffix=c('', '_run1')) %>%
  # trainer ratings
  left_join(., trainer_ratings_long, by=c('period', 'racetype', 'trainercode')) %>%
  # last run trainer ratings
  left_join(., trainer_ratings_long %>% select(period, run1_trainercode=trainercode, racetype, trainer_rating), 
            by=c('racetype', 'run1_trainercode'), suffix=c('', '_run1')) %>%
  group_by(racetype, jockeycode) %>%
  mutate(across(c(jockey_rating_overall, jockey_rating), ~ifelse(is.na(.), safe_min(.), .))) %>%
  mutate(across(jockey_rank, ~ifelse(is.na(.), safe_max(.), .))) %>% 
  group_by(racetype, run1_jockeycode) %>%
  mutate(across(jockey_rating_run1, ~ifelse(is.na(.), safe_min(.), .))) %>%
  group_by(racetype, trainercode) %>%
  mutate(across(c(trainer_rating_overall, trainer_rating), ~ifelse(is.na(.), safe_min(.), .))) %>%
  mutate(across(trainer_rank, ~ifelse(is.na(.), safe_max(.), .))) %>% 
  group_by(racetype, run1_trainercode) %>%
  mutate(across(trainer_rating_run1, ~ifelse(is.na(.), safe_min(.), .))) %>%
  # remaining NAs (no data for that jockey/trainer at all) -> group mean / median
  group_by(racetype, racecode) %>%
  mutate(across(c(jockey_rating_overall, jockey_rating, jockey_rating_run1,
                  trainer_rating_overall, trainer_rating, trainer_rating_run1),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  mutate(across(c(jockey_rank, trainer_rank),
                ~ifelse(is.na(.), median(., na.rm = TRUE), .))) %>%
  ungroup() %>%
  # change in J/T ratings since last run
  mutate(jockey_rating_change=jockey_rating - jockey_rating_run1,
         trainer_rating_change=trainer_rating - trainer_rating_run1,
         jockey_rating_last_run = case_when(
           jockey_rating_change > 0 ~ 'Up',
           jockey_rating_change == 0 ~ 'Same',
           jockey_rating_change < 0 ~ 'Down',
           TRUE ~ '-'
         ),
         trainer_rating_last_run = case_when(
           trainer_rating_change > 0 ~ 'Up',
           trainer_rating_change == 0 ~ 'Same',
           trainer_rating_change < 0 ~ 'Down',
           TRUE ~ '-'
         )
  ) %>%
  select(raceid, horsecode, kerdos_rating=k_rating, jockey_rank, 
         jockey_rating, jockey_rating_last_run,
         trainer_rank, trainer_rating, 
         trainer_rating_last_run)

rating_anomalies <- ratings_df %>% filter(kerdos_rating==0) %>% pull(raceid) %>% unique()



race_vars <- c('raceid', 'racenumber', 'meetingdate', 'scheduledtimeofracegmt',
               'coursename', 'horsecode', 'horsename', 'positionofficial', 
               'numberofrunners', 'betfairwinsp', 'raceclass', 'racecode', 
               'racesurfacename', 'saddlecloth', 'bsp_5')

# factor vars
factor_vars = c('racenumber', 'draw', 'positionofficial', 'horsegender', 'distancetype', 'racetype', 'raceclass',  
                'racesurfacename',  'racecode', 'going',  'iphintsoverallpace', 'pacemapdata', 'field_size',
                'jockeycode', 'jockeyfullname', 'trainercode', 'trainerfullname',
                'jockey_rating_last_run', 'trainer_rating_last_run')


# Predict finish position using tidymodels
model_vars = c(
  'kerdos_rating_z',
  'kerdos_rating_rank',
  'fave_price',
  'distance_m',
  'weightcarried',
  'horseage',
  'daysoff',
  'sb_m',
  'bf_prob_60',
  'bf_prob_60_rank',
  'bf_prob_run1_fluc',
  'bf_prob_60_5',
  'racetype',
  'pace_pred',
  'raceclass',
  'jockey_rank',
  'jockey_rating',
  'jockey_rating_last_run',
  'trainer_rank',
  'trainer_rating',
  'trainer_rating_last_run'
)


# run this code on the raceday data prior to generating winprobs
gb_race_test_data <- gb_data_recent %>%
  # remove run2+
  select(courseid:run1_k_performance_rating_estimate_adj) %>% 
  # primary model filters
  filter(countrycode=='GBR',
         racetype %in% c('Chase', 'Hurdle'),
         !is.na(betfairwinsp)
  ) %>%
  # add relevant vars (win, profit etc)
  mutate(meetingdate=as.Date(scheduledtimeofracegmt),
         year=year(meetingdate),
         month=month(meetingdate, label = TRUE, abbr = TRUE),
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
         # age category for class join
         age_category=ifelse(horseage <= 2, '2yo only', 'Older (3yo+, ages combined)'),
         # convert distance to meters
         distance_m=distance*201.168,
         #daysoff adj
         daysoff = ifelse(is.na(daysoff), 0, daysoff),
         # pace prediction
         pace_pred = nm(str_extract(pacemapdata, '\\d+$')),
         # win vars
         win=ifelse(positionofficial == 1, 1, 0),
         # market implied prob
         bsp_prob=(1/betfairwinsp),
         run1_bsp_prob=1/run1_betfairwinsp,
         # bsp run1 to run0 bsp fluc
         run1_betfairwinsp = ifelse(is.na(run1_betfairwinsp)|run1_betfairwinsp==0, betfairwinsp, run1_betfairwinsp),
         bsp_run1_fluc = (run1_betfairwinsp-betfairwinsp)/run1_betfairwinsp,
         bsp_run1_fluc = ifelse(bsp_run1_fluc < -2, -2, bsp_run1_fluc),
         bsp_prob_run1_fluc = (bsp_prob - run1_bsp_prob),
         bsp_prob_run1_fluc = ifelse(is.na(bsp_prob_run1_fluc)|is.infinite(bsp_prob_run1_fluc), 0, bsp_prob_run1_fluc)) %>%
  # attach new kerdos, J/T Ratins
  left_join(., ratings_df, by=c('raceid', 'horsecode')) %>%
  # race-specific vars
  group_by(raceid) %>%
  mutate(fave_price=min(bsp_5),
         kerdos_rating_z = as.numeric(scale(pre_race_rating_adjusted)), # z-value
         # add k-rating rank per race here (after any race filtering) 
         kerdos_rating_rank=rank(-kerdos_rating, ties.method="min")
  ) %>% 
  ungroup() %>%
  # market data calcs
  mutate(
         bf_prob_60 = 1/bsp_60,
         bf_prob_5 = 1/bsp_5,
         bf_prob_60_5 = (bf_prob_5 - bf_prob_60),
         bf_prob_run1_fluc = bf_prob_5 - run1_bsp_prob,
         bf_prob_run1_fluc = ifelse(is.na(bf_prob_run1_fluc)|is.infinite(bf_prob_run1_fluc), 0, bf_prob_run1_fluc),
  ) %>%
  group_by(raceid) %>%
  mutate(bf_prob_60_rank = rank(bsp_60, ties.method="min")) %>%
  ungroup() %>%
  # factor vars
  mutate(across(all_of(factor_vars), ~as.factor(.))) %>%
  # select relevant cols
  select(all_of(race_vars), all_of(model_vars)) %>%
  arrange(scheduledtimeofracegmt, saddlecloth) %>%
  # remove rating anomalies
  filter(!raceid %in% rating_anomalies)


# run test winprobs to match software winprobs to
winprobs <- predict(final_model_test, gb_race_test_data, type = "prob")


# test output file with winprobs 
gb_race_test_preds <- gb_race_test_data %>%
  # attach winprobs
  bind_cols(winprobs[1]) %>%
  rename(winprob=.pred_Win) %>%
  # sum(winprob)=1.0
  group_by(raceid) %>%
  mutate(winprob_adj=winprob/sum(winprob),
         winprice=1/winprob,
         winprice_adj=1/winprob_adj) %>%
  ungroup()

