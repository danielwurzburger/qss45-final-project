# 03_merging_cleaning_projections_pitcher.R



# Merging Projection Data (PITCHERS)
# Note: ZiPS pitcher  from 2021 onward 


library(tidyverse)




# Combining all ZiPS pitcher into one csv ---------------------------------

years_zips_pitcher <- 2021:2025 # ZiPS pitcher raw files only go 2021-2025

df_zp_2021_2025 <- map_dfr(
  years_zips_pitcher,
  ~ read_csv(paste0("data_raw/zips-",
                    .x,
                    "-pitcher.csv")
  ) %>%
    mutate(season = .x)
) %>%
  relocate(season, .before = 1)

df_zp_2021_2025 %>%
  group_by(season) %>%
  summarise(na_k = sum(is.na(`K%`))) #missing K values (and others) in 2021. unusable data. Will likely only use Steamer for pitchers



write_csv(df_zp_2021_2025,
          "data_clean/zips-2021-2025-pitcher.csv")




# Combining all Steamer pitcher into one csv ------------------------------

years_steamer_pitcher <- 2021:2025

df_sp_2021_2025 <- map_dfr(
  years_steamer_pitcher,
  ~ read_csv(paste0("data_raw/steamer-",
                    .x,
                    "-pitcher.csv")
  ) %>%
    mutate(season = .x)
) %>%
  relocate(season, .before = 1)

df_sp_2021_2025 %>%
  group_by(season) %>%
  summarise(na_k = sum(is.na(`K%`))) #not missing these values. Will likely exclusively use Steamer for pitchers.

write_csv(df_sp_2021_2025,
          "data_clean/steamer-2021-2025-pitcher.csv")
