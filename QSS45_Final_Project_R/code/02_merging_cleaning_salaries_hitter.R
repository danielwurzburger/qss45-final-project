# 02_merging_cleaning_salaries_hitter.R


#Merging and Cleaning Salary Data (HITTERS)



library(tidyverse)
library(readxl)



df_fa_2021 <- read_excel("data_raw/2021-free-agent-tracker-hitter.xlsx") %>%
  rename(prev_yr_war = `2020 WAR`) %>%
  mutate(fa_yr = 2021)

df_fa_2022 <- read_excel("data_raw/2022-free-agent-tracker-hitter.xlsx") %>%
  rename(prev_yr_war = `2021 WAR`) %>%
  mutate(fa_yr = 2022)

df_fa_2023 <- read_excel("data_raw/2023-free-agent-tracker-hitter.xlsx") %>%
  rename(prev_yr_war = `2022 WAR`) %>%
  mutate(fa_yr = 2023)

df_fa_2024 <- read_excel("data_raw/2024-free-agent-tracker-hitter.xlsx") %>%
  rename(prev_yr_war = `2023 WAR`) %>%
  mutate(fa_yr = 2024)

df_fa_2025 <- read_excel("data_raw/2025-free-agent-tracker-hitter.xlsx") %>%
  rename(prev_yr_war = `2024 WAR`) %>%
  mutate(fa_yr = 2025)


df_fa_2021_2025_merged <- bind_rows(
  df_fa_2021,
  df_fa_2022,
  df_fa_2023,
  df_fa_2024,
  df_fa_2025
)

df_fa_2021_2025_merged %>%
  filter(AAV >= 570500) %>%
  count()  



#cleaning
df_salaries_cleaned <- df_fa_2021_2025_merged %>%
  rename(PlayerId = playerid) %>%
  mutate(PlayerId = as.character(PlayerId)) %>%
  select(-`Proj WAR`, -`...18`) %>% #NA / useless columns
  filter(!is.na(`Total Salary`), `Total Salary` >= 570500) %>% #league min salary is 570,500 in 2021, not interested in values lower than this
  group_by(PlayerId, fa_yr) %>%
  mutate(dups_check = n(), #some players are listed twice per year (like when released mid year). I only want the "main" entry.
         max_total_salary = ifelse(`Total Salary` == max(`Total Salary`), 1, 0)) %>% #if 0, drop.
  ungroup() %>%
  filter(max_total_salary == 1) %>% #this should ensure that 
  group_by(PlayerId, fa_yr) %>%
  mutate(new_dups_check = n()) %>% #making sure that all of this is = to 1, meaning no more duplicates.
  ungroup() %>%
  select(-dups_check, -max_total_salary, -new_dups_check) %>% 
  mutate(manual_aav = `Total Salary` / Years) %>%
  filter(PlayerId != 35322, !(PlayerId == 27506 & fa_yr == 2021), Name != "Shohei Ohtani") %>% #players who don't fit / NA
  select(fa_yr, Name, Pos, Bats, Thr, `Prev Team`, `Signing Team`, Age, `Service Time`, prev_yr_war, 
         `Med Years`, `Med Total`, `Med AAV`, Years, `Total Salary`, manual_aav, PlayerId) %>%
  rename(crowdsource_pred_yrs = `Med Years`, crowdsource_pred_total_salary = `Med Total`, crowdsource_pred_aav = `Med AAV`) #crowdsource predictions for contracts


glimpse(df_salaries_cleaned) #quick check the cleaned output before writing

write_csv(df_salaries_cleaned, "data_clean/free_agent_salaries_clean_hitter_2021_2025.csv")
