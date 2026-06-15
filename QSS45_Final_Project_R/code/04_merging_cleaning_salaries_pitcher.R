# 04_merging_cleaning_salaries_pitcher.R



# Merging and Cleaning Salary Data (PITCHERS)


library(tidyverse)
library(readxl)


df_fa_2021 <- read_excel("data_raw/2021-free-agent-tracker-pitcher.xlsx") %>%
  rename(prev_yr_war = `2020 WAR`) %>%
  mutate(fa_yr = 2021)

df_fa_2022 <- read_excel("data_raw/2022-free-agent-tracker-pitcher.xlsx") %>%
  rename(prev_yr_war = `2021 WAR`) %>%
  mutate(fa_yr = 2022)

df_fa_2023 <- read_excel("data_raw/2023-free-agent-tracker-pitcher.xlsx") %>%
  rename(prev_yr_war = `2022 WAR`) %>%
  mutate(fa_yr = 2023)

df_fa_2024 <- read_excel("data_raw/2024-free-agent-tracker-pitcher.xlsx") %>%
  rename(prev_yr_war = `2023 WAR`) %>%
  mutate(fa_yr = 2024)

df_fa_2025 <- read_excel("data_raw/2025-free-agent-tracker-pitcher.xlsx") %>%
  rename(prev_yr_war = `2024 WAR`) %>%
  mutate(fa_yr = 2025)


df_fa_2021_2025_merged <- bind_rows(
  df_fa_2021,
  df_fa_2022,
  df_fa_2023,
  df_fa_2024,
  df_fa_2025
)

glimpse(df_fa_2021_2025_merged)




# cleaning ----------------------------------------------------------------

# Notes from data investigation:
# - Pitchers have more duplicate entries than hitters (many RPs appear twice,
#   once for their main deal, once for a prorated/mid-season entry with a tiny salary).
#   Same max-salary dedup logic as hitters handles this.
# - Ohtani (DH/SP, $700M) appears in the pitcher tracker. Excluded for same
#   reasons as in the hitter script, a unique outlier that would distort any model.
# - The AAV column has 35 discrepancies vs Total Salary / Years, so manual_aav
#   is computed as well (kept both).
# - Pos column distinguishes SP from RP, which is worth keeping as pitcher_role.
#   is_sp (1 = SP, 0 = RP) is also added for easier statistical analysis.

df_pitchers_cleaned <- df_fa_2021_2025_merged %>%
  rename(PlayerId = playerid) %>%
  mutate(PlayerId = as.character(PlayerId),
         pitcher_role = case_when(
           Pos == "SP" ~ "SP",
           Pos == "RP" ~ "RP",
           TRUE ~ NA_character_       # catches DH/SP (Ohtani) and anything unexpected
         ),
         is_sp = case_when(
           pitcher_role == "SP" ~ 1L,
           pitcher_role == "RP" ~ 0L,
           TRUE ~ NA_integer_
         )) %>%
  select(-`Proj WAR`, -`...18`) %>% # Proj WAR is always NA; blank col
  filter(
    !is.na(`Total Salary`),
    `Total Salary` >= 570500, # league minimum salary floor (same threshold as hitters)
    !is.na(pitcher_role) # drops Ohtani (DH/SP) and any other non-SP/RP
  ) %>%
  group_by(PlayerId, fa_yr) %>%
  mutate(dups_check = n(),
         max_total_salary = ifelse(`Total Salary` == max(`Total Salary`), 1, 0)) %>%
  ungroup() %>%
  filter(max_total_salary == 1) %>%
  group_by(PlayerId, fa_yr) %>%
  mutate(new_dups_check = n()) %>%   # verify no remaining duplicates
  ungroup() %>%
  select(-dups_check, -max_total_salary, -new_dups_check) %>%
  mutate(manual_aav = `Total Salary` / Years) %>%
  select(-pitcher_role) %>% # redundant after filtering, Pos is already clean (SP or RP only)
  select(fa_yr, Name, Pos, is_sp, Bats, Thr, `Prev Team`, `Signing Team`, Age, `Service Time`, prev_yr_war, 
         `Med Years`, `Med Total`, `Med AAV`, Years, `Total Salary`, manual_aav, PlayerId) %>%
  rename(crowdsource_pred_yrs = `Med Years`, crowdsource_pred_total_salary = `Med Total`, crowdsource_pred_aav = `Med AAV`) #crowdsource predictions for contracts


glimpse(df_pitchers_cleaned) #quick check the cleaned output before writing

write_csv(df_pitchers_cleaned, "data_clean/free_agent_salaries_clean_pitcher_2021_2025.csv")
