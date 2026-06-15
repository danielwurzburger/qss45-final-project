# 01_merging_cleaning_projections_hitter.R

#Merging Projection data


library(tidyverse)





# Combining all zips hitter into one csv  ---------------------------------


years <- 2010:2026

#BEST ONE: works slowly, but I'm able to add seasons column beforehand
df_z_2010_2026 <- map_dfr(
  years,
  ~ read_csv(paste0("data_raw/zips-",
                    .x, 
                    "-hitter.csv")
  ) %>%
    mutate(season = .x)
  ) %>%
  relocate(season, .before = 1)


df_z_2010_2025 <- df_z_2010_2026 %>%
  filter(season != 2026) #Gonna just go up to 2025 for now, since 2026 still in progress

df_z_weird_defense <- df_z_2010_2025 %>%
  filter(season %in% 2021:2025) %>%
  select(season, Name, PA, Off, Def, WAR, PlayerId) %>%
  mutate(war_estimation_from_runs = (Off + Def) / 10 + (2/600) * PA, #~10 runs per win, and ~2 wins above replacement per 600PA
         war_est_actual_diff = abs(war_estimation_from_runs - WAR)) #mostly pretty small, makes sense



write_csv(df_z_2010_2025, 
          "data_clean/zips-2010-2025-hitter.csv")




# Combining all steamer hitter into one csv -------------------------------

years_steamer <- 2012:2026

df_s_2012_2026 <- map_dfr(
  years_steamer,
  ~ read_csv(paste0("data_raw/steamer-",
                    .x, 
                    "-hitter.csv")
  ) %>%
    mutate(season = .x)
  ) %>%
  relocate(season, .before = 1)


df_s_2012_2025 <- df_s_2012_2026 %>% 
  filter(season != 2026) #Gonna just go up to 2025 for now, since 2026 still in progress


df_s_weird_defense_test <- df_s_2012_2025 %>%
  filter(season %in% 2021:2025) %>%
  select(season, Name, PA, Off, Def, WAR, PlayerId) %>%
  mutate(war_estimation_from_runs = (Off + Def) / 10 + (2/600) * PA, #~10 runs per win, and ~2 wins above replacement per 600PA
         war_est_actual_diff = abs(war_estimation_from_runs - WAR)) #some huge differences, mostly among good defensive players.
#Steamer is likely displaying the defense of these good defensive players incorrectly (too low) even though it is calculating their WAR
#using these higher defensive values. Makes it unreliable. Will likely only use ZiPS for hitters.

df_s_weird_defense_test %>%
  filter(war_est_actual_diff > 1) %>%
  count()

write_csv(df_s_2012_2025, 
          "data_clean/steamer-2012-2025-hitter.csv")

