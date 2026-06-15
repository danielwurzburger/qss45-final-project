# 05_salary_proj_aging_hitter.R
# Build the hitter contract dataset: merge cleaned free-agent salaries with ZiPS
# projections, apply the aging model, and write output/salary_proj_aging_zips.csv.


library(tidyverse)
library(scales)


# ---- functions ----------------------------------------------------------

# print a labelled row count, used to sanity-check merges
show_rows <- function(df, label) {
  cat(sprintf("  %-26s %4d rows\n", label, nrow(df)))
  invisible(df)
}

# total projected WAR over the life of a contract, with an aging decline:
# WAR stays flat through age 30, then drops ~0.5 WAR/yr, prorated by projected playing time
project_total_war <- function(age0, yrs, war0, playing_time, full_season = 162) {
  if (is.na(age0) | is.na(yrs) | is.na(war0)) return(NA_real_)
  yrs  <- as.integer(yrs)
  ages <- age0 + 0:(yrs - 1)
  decline_rate  <- if (!is.na(playing_time) && playing_time > 0) 0.5 * (playing_time / full_season) else 0.5
  decline_steps <- pmax(0, ages - max(30, age0))
  sum(pmax(0, war0 - decline_rate * decline_steps))
}


# ---- load ---------------------------------------------------------------

df_salaries_clean <- read_csv("data_clean/free_agent_salaries_clean_hitter_2021_2025.csv") %>%
  mutate(PlayerId = as.character(PlayerId))

df_zips <- read_csv("data_clean/zips-2010-2025-hitter.csv")

# tag offense vs defense, keep the signing-year projection, suffix the stats with _y1
df_zips_for_merge <- df_zips %>%
  mutate(player_type = ifelse(Off - Def >= 0, "Offensive", "Defensive")) %>%
  relocate(player_type, .before = WAR) %>%
  rename(fa_yr = season) %>%
  filter(fa_yr %in% 2021:2025) %>%
  select(fa_yr, Off, Def, player_type, WAR, G, PA, H, HR, AVG, OBP, SLG, OPS, ISO, BABIP, `BB%`, `K%`, wOBA, `wRC+`, PlayerId) %>%
  rename_with(~ paste0(.x, "_y1"), -c(fa_yr, player_type, PlayerId))


# ---- merge salaries + projections ---------------------------------------

cat("merge: salaries x ZiPS projections\n")
show_rows(df_salaries_clean, "salaries (in)")
show_rows(df_zips_for_merge, "projections (in)")

df_contract_values <- df_salaries_clean %>%
  left_join(df_zips_for_merge, join_by(fa_yr, PlayerId)) %>%
  filter(WAR_y1 >= 0) # drop players projected for negative WAR in their signing year

show_rows(df_contract_values, "merged, WAR>=0 (out)")


# ---- aging model --------------------------------------------------------

df_contract_values_aging <- df_contract_values %>%
  mutate(total_proj_war = pmap_dbl(list(Age, Years, WAR_y1, G_y1), project_total_war))

# add the offense/defense combos used downstream, then write the dataset
df_contract_values_aging_extra_metrics <- df_contract_values_aging %>%
  mutate(off_plus_def_y1  = Off_y1 + Def_y1,
         off_minus_def_y1 = Off_y1 - Def_y1) %>%
  relocate(off_plus_def_y1, off_minus_def_y1, .before = player_type)

write_csv(df_contract_values_aging_extra_metrics, "output/salary_proj_aging_zips.csv")


# ---- quick look: salary vs WAR on 1-year deals --------------------------

df_contract_values_test <- df_contract_values %>%
  filter(Years == 1, WAR_y1 > 0.5)

p1 <- ggplot(df_contract_values_test, aes(x = WAR_y1, y = manual_aav)) + #nice little test graph
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  geom_point(aes(color = player_type), size = 2, alpha = 0.8) +
  labs(
    title = "Salary vs WAR for One Year Contracts (2021-2025)",
    x = "WAR",
    y = "Salary ($M)",
    color = "Player Type"
  ) +
  scale_x_continuous(breaks = seq(1, 6, by = 1)) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p1
