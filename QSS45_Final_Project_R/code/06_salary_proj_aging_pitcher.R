# 06_salary_proj_aging_pitcher.R
# Build the pitcher contract dataset: merge cleaned free-agent salaries with Steamer
# projections, apply the aging model, and write output/salary_proj_aging_pitcher.csv.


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
# (same model as the hitters in 05; here playing time is IP rather than games)
project_total_war <- function(age0, yrs, war0, playing_time, full_season = 162) {
  if (is.na(age0) | is.na(yrs) | is.na(war0)) return(NA_real_)
  yrs  <- as.integer(yrs)
  ages <- age0 + 0:(yrs - 1)
  decline_rate  <- if (!is.na(playing_time) && playing_time > 0) 0.5 * (playing_time / full_season) else 0.5
  decline_steps <- pmax(0, ages - max(30, age0))
  sum(pmax(0, war0 - decline_rate * decline_steps))
}


# ---- load ---------------------------------------------------------------

df_salaries <- read_csv("data_clean/free_agent_salaries_clean_pitcher_2021_2025.csv") %>%
  mutate(PlayerId = as.character(PlayerId))

df_steamer <- read_csv("data_clean/steamer-2021-2025-pitcher.csv") %>%
  mutate(PlayerId = as.character(PlayerId))

# which salaried pitchers have no Steamer projection? drop those two (no projection data)
steamer_keys <- df_steamer %>%
  rename(fa_yr = season) %>%
  distinct(PlayerId, fa_yr)

not_in_steamer <- df_salaries %>%
  anti_join(steamer_keys, by = c("PlayerId", "fa_yr"))

cat("salaried pitchers with no Steamer projection:", paste(not_in_steamer$PlayerId, collapse = ", "), "\n")

df_salaries_filtered <- df_salaries %>%
  filter(PlayerId != 27505 & PlayerId != 35324)


# ---- merge salaries + projections ---------------------------------------

# keep the signing-year projection, suffix the stats with _y1
df_steamer_proj <- df_steamer %>%
  rename(fa_yr = season) %>%
  select(fa_yr, PlayerId, WAR, ERA, FIP, IP, G, GS, SV,
         `K%`, `BB%`, `K-BB%`, WHIP, `GB%`, `HR/9`) %>%
  rename_with(~ paste0(.x, "_y1"), -c(fa_yr, PlayerId))

cat("merge: salaries x Steamer projections\n")
show_rows(df_salaries_filtered, "salaries (in)")
show_rows(df_steamer_proj, "projections (in)")

df_contract_values_pitcher <- df_salaries_filtered %>%
  left_join(df_steamer_proj, by = c("fa_yr", "PlayerId")) %>%
  filter(WAR_y1 >= 0)   # drop negative WAR projections in the signing year

show_rows(df_contract_values_pitcher, "merged, WAR>=0 (out)")

# Edwin Diaz (14710): Steamer projected near-zero because of a known injury at signing time,
# but the contract assumed full health. Scale his projection up to a realistic closer workload.
df_contract_values_pitcher <- df_contract_values_pitcher %>%
  mutate(across(c(WAR_y1, IP_y1, G_y1, GS_y1, SV_y1),
                ~ if_else(PlayerId == "14710", .x * 60, .x)))


# ---- aging model --------------------------------------------------------

df_contract_values_pitcher_aging <- df_contract_values_pitcher %>%
  mutate(total_proj_war = pmap_dbl(list(Age, Years, WAR_y1, IP_y1), project_total_war))

# quick sanity check: SP vs RP medians
df_contract_values_pitcher_aging %>%
  group_by(Pos) %>%
  summarize(n = n(), med_war_y1 = median(WAR_y1, na.rm = TRUE),
            med_total_proj_war = median(total_proj_war, na.rm = TRUE),
            med_aav_M = median(manual_aav) / 1e6, .groups = "drop")

write_csv(df_contract_values_pitcher_aging, "output/salary_proj_aging_pitcher.csv")


# ---- role check (IP/G) --------------------------------------------------
# IP_y1 / G_y1 >= 3 flags Steamer projecting starter usage. Compare against the listed Pos.
# Some mismatches are expected -- the cutoff is rough and some pitchers are genuinely ambiguous
# (openers, swingmen, former RPs that teams sign to try to turn into SPs).

df_contract_values_pitcher_aging %>%
  filter(G_y1 > 0) %>%
  mutate(steamer_role = if_else(IP_y1 / G_y1 >= 3, "SP (IP/G)", "RP (IP/G)")) %>%
  count(Pos, steamer_role)

df_role_conflicts <- df_contract_values_pitcher_aging %>%
  filter(G_y1 > 0) %>%
  mutate(ip_per_g = IP_y1 / G_y1,
         steamer_role = if_else(ip_per_g >= 3, "SP", "RP")) %>%
  filter(Pos != steamer_role) %>%
  mutate(discrepancy = if_else(Pos == "RP",
    "Listed RP, Steamer projects SP (IP/G >= 3)",
    "Listed SP, Steamer projects RP (IP/G < 3)")) %>%
  select(Name, PlayerId, fa_yr, Pos, steamer_role, ip_per_g,
         discrepancy, ERA_y1, FIP_y1, G_y1, GS_y1, IP_y1, WAR_y1, `Total Salary`, Years) %>%
  arrange(discrepancy, fa_yr)

df_role_conflicts
