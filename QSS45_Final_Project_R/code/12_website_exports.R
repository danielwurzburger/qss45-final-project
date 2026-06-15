# 12_website_exports.R
# builds the csv files the website reads, all into output/for_website/.
# for each finding I write a <thing>.csv (the rows to plot) and a <thing>_stats.csv
# (the key numbers, computed here so the site never has to recompute a stat).
# everything is recomputed from the cleaned datasets so this file stands on its own.


suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

dir.create("output/for_website", showWarnings = FALSE, recursive = TRUE)


# ---- inputs -------------------------------------------------------

df_hitter  <- read_csv("output/salary_proj_aging_zips.csv", show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId))

df_pitcher <- read_csv("output/salary_proj_aging_pitcher.csv", show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId))

df_hitter_actual  <- read_csv("data_raw/actual-1947-2025-hitter.csv", show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId))

df_pitcher_actual <- read_csv("data_raw/actual-1947-2025-pitcher.csv", show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId))




# offense vs defense -- hitters, 1-year deals, WAR_y1 > 0.5 -------------------
#offense_vs_defense.csv = one row per 1-year hitter deal (for the scatter).
#stats = the offense premium at equal WAR + p, each group's overpaid share, and the
#"top of the market is mostly offensive" fisher test.

ovd <- df_hitter %>% filter(Years == 1, WAR_y1 > 0.5)

#overpaid = sits above the WAR-only salary line
ovd_line <- lm(manual_aav ~ WAR_y1, data = ovd)
ovd <- ovd %>% mutate(pay = if_else(resid(ovd_line) > 0, "Overpaid", "Underpaid"))

ovd %>%
  select(Name, fa_yr, WAR_y1, manual_aav, player_type, pay) %>%
  write_csv("output/for_website/offense_vs_defense.csv")

#offense premium = the player_type coef in salary ($M) ~ WAR + player_type
ovd_coef <- tidy(lm(manual_aav / 1e6 ~ WAR_y1 + player_type, data = ovd))

ovd_prop <- ovd %>%
  mutate(overpaid = pay == "Overpaid") %>%
  group_by(player_type) %>%
  summarize(n = n(), n_over = sum(overpaid), prop = mean(overpaid), .groups = "drop")
ovd_proptest <- prop.test(ovd_prop$n_over, ovd_prop$n)

#odds ratio: how much likelier is an offensive hitter to be overpaid
ovd_or  <- tidy(glm((pay == "Overpaid") ~ player_type, data = ovd, family = binomial))
ovd_or_est <- exp(ovd_or$estimate[ovd_or$term == "player_typeOffensive"])
ovd_or_p   <- ovd_or$p.value[ovd_or$term == "player_typeOffensive"]

#is the top of the market (2+ WAR) disproportionately offensive?
ovd_top  <- ovd %>% mutate(war_group = if_else(WAR_y1 >= 2, "2+ WAR", "under 2 WAR"))
ovd_fish <- fisher.test(table(ovd_top$war_group, ovd_top$player_type))

tibble(
  stat = c("n_contracts", "war_coef_M", "offense_premium_M", "offense_premium_p",
           "prop_overpaid_offense", "prop_overpaid_defense", "overpaid_prop_p",
           "overpaid_OR", "overpaid_OR_p",
           "share_offensive_2plus_war", "share_offensive_overall", "top_heavy_fisher_p"),
  value = c(nrow(ovd),
            ovd_coef$estimate[ovd_coef$term == "WAR_y1"],
            ovd_coef$estimate[ovd_coef$term == "player_typeOffensive"],
            ovd_coef$p.value[ovd_coef$term == "player_typeOffensive"],
            ovd_prop$prop[ovd_prop$player_type == "Offensive"],
            ovd_prop$prop[ovd_prop$player_type == "Defensive"],
            ovd_proptest$p.value,
            ovd_or_est, ovd_or_p,
            mean(ovd_top$player_type[ovd_top$war_group == "2+ WAR"] == "Offensive"),
            mean(ovd_top$player_type == "Offensive"),
            ovd_fish$p.value)
) %>% write_csv("output/for_website/offense_vs_defense_stats.csv")




# relievers vs starters -- pitchers, 1-year deals, WAR_y1 > 0 ----------------
#rp_vs_sp.csv = one row per 1-year pitcher deal. stats = the SP vs RP gap at equal WAR + p,
#the going rates by role (1-year and all deals), and the overpaid share by role.

rsp_full <- df_pitcher %>% filter(Years == 1, WAR_y1 > 0)

#relievers project for way less WAR than starters, so cap the sample at the highest reliever
#projection. that compares SP and RP over the same WAR range instead of extrapolating starters.
rp_max_war <- max(rsp_full$WAR_y1[rsp_full$Pos == "RP"])
rsp <- rsp_full %>% filter(WAR_y1 <= rp_max_war)

#overpaid = above the salary~WAR line fit on the capped sample
rsp_line <- lm(manual_aav ~ WAR_y1, data = rsp)
rsp <- rsp %>% mutate(pay = if_else(resid(rsp_line) > 0, "Overpaid", "Underpaid"))

rsp %>%
  select(Name, fa_yr, WAR_y1, manual_aav, Pos, pay) %>%
  write_csv("output/for_website/rp_vs_sp.csv")

#relief premium on the capped sample: salary ($M) ~ WAR + Pos. PosSP coef = how much LESS SP make at equal WAR.
rsp_coef <- tidy(lm(manual_aav / 1e6 ~ WAR_y1 + Pos, data = rsp))

#going rate ($/WAR) by role on the full (uncapped) samples, since these are the market-wide rates:
#1-year deals, and across all deals
rate_1yr <- rsp_full %>%
  group_by(Pos) %>%
  summarize(rate = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")
rate_all <- df_pitcher %>%
  filter(!is.na(`Total Salary`), total_proj_war > 0) %>%
  group_by(Pos) %>%
  summarize(rate = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

#overpaid share by role, capped sample
rsp_prop <- rsp %>%
  mutate(overpaid = pay == "Overpaid") %>%
  group_by(Pos) %>%
  summarize(n = n(), n_over = sum(overpaid), prop = mean(overpaid), .groups = "drop")
rsp_proptest <- prop.test(rsp_prop$n_over, rsp_prop$n)

tibble(
  stat = c("n_contracts", "n_RP", "n_SP", "rp_max_war",
           "sp_minus_rp_M_at_equal_war", "sp_vs_rp_p",
           "going_rate_RP_1yr", "going_rate_SP_1yr",
           "going_rate_RP_all", "going_rate_SP_all",
           "prop_overpaid_RP", "prop_overpaid_SP", "overpaid_prop_p"),
  value = c(nrow(rsp), sum(rsp$Pos == "RP"), sum(rsp$Pos == "SP"), rp_max_war,
            rsp_coef$estimate[rsp_coef$term == "PosSP"],
            rsp_coef$p.value[rsp_coef$term == "PosSP"],
            rate_1yr$rate[rate_1yr$Pos == "RP"], rate_1yr$rate[rate_1yr$Pos == "SP"],
            rate_all$rate[rate_all$Pos == "RP"], rate_all$rate[rate_all$Pos == "SP"],
            rsp_prop$prop[rsp_prop$Pos == "RP"], rsp_prop$prop[rsp_prop$Pos == "SP"],
            rsp_proptest$p.value)
) %>% write_csv("output/for_website/rp_vs_sp_stats.csv")




# reliever leverage -- WPA vs WAR, actual 2021-2025 seasons, IP >= 40 --------
#leverage_top_seasons.csv = the union of the top-50 seasons by WAR and by WPA.
#story: the top 50 by WAR has zero relievers, but by WPA (which credits high-leverage work)
#about half are relievers. WAR probably under-credits good relievers since it ignores how
#a manager deploys them. stats = SP/RP counts and % within each top 50.

lev <- df_pitcher_actual %>%
  filter(Season %in% 2021:2025, IP >= 40) %>%
  mutate(is_sp = ifelse(IP / G >= 3, 1, 0)) %>%
  arrange(desc(WPA)) %>%
  mutate(t_50_wpa = ifelse(row_number() <= 50, 1, 0)) %>%
  arrange(desc(WAR)) %>%
  mutate(t_50_war = ifelse(row_number() <= 50, 1, 0))

lev %>%
  filter(t_50_war == 1 | t_50_wpa == 1) %>%
  select(Name, Season, is_sp, WAR, WPA, t_50_war, t_50_wpa) %>%
  arrange(desc(WAR)) %>%
  write_csv("output/for_website/leverage_top_seasons.csv")

tibble(
  stat = c("top50_war_SP", "top50_war_RP", "top50_war_pct_RP",
           "top50_wpa_SP", "top50_wpa_RP", "top50_wpa_pct_RP"),
  value = c(sum(lev$t_50_war == 1 & lev$is_sp == 1),
            sum(lev$t_50_war == 1 & lev$is_sp == 0),
            mean(lev$is_sp[lev$t_50_war == 1] == 0) * 100,
            sum(lev$t_50_wpa == 1 & lev$is_sp == 1),
            sum(lev$t_50_wpa == 1 & lev$is_sp == 0),
            mean(lev$is_sp[lev$t_50_wpa == 1] == 0) * 100)
) %>% write_csv("output/for_website/leverage_stats.csv")




# crowdsource vs WAR going rate -- predicting AAV, hitters & pitchers --------
#crowd_vs_war_pred.csv = one row per (contract, method) on the fair subset (predicted vs actual).
#story: a flat $/WAR rate predicts salary poorly, the crowd guess is ~2x as accurate.
#stats = n, MAE, RMSE, R^2 per group x method. only deals where the crowd got the years right.

cs <- bind_rows(
  df_hitter  %>% transmute(group = "Hitter",  Name, fa_yr, manual_aav, total_proj_war, Years,
                           crowdsource_pred_aav, crowdsource_pred_yrs, `Total Salary`),
  df_pitcher %>% transmute(group = "Pitcher", Name, fa_yr, manual_aav, total_proj_war, Years,
                           crowdsource_pred_aav, crowdsource_pred_yrs, `Total Salary`)
)

cs_rates <- cs %>%
  filter(!is.na(`Total Salary`), total_proj_war > 0) %>%
  group_by(group) %>%
  summarize(going_rate = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

cs_long <- cs %>%
  filter(!is.na(crowdsource_pred_aav), crowdsource_pred_aav > 0,
         crowdsource_pred_yrs == Years, total_proj_war > 0, !is.na(manual_aav)) %>%
  left_join(cs_rates, by = "group") %>%
  mutate(pred_going_rate = going_rate * total_proj_war / Years) %>%
  transmute(group, Name, fa_yr, manual_aav, pred_going_rate, crowdsource_pred_aav) %>%
  pivot_longer(c(pred_going_rate, crowdsource_pred_aav),
               names_to = "method", values_to = "pred") %>%
  mutate(method = if_else(method == "pred_going_rate", "WAR Going Rate", "Crowdsource"))

write_csv(cs_long, "output/for_website/crowd_vs_war_pred.csv")

cs_long %>%
  group_by(group, method) %>%
  summarize(n = n(),
            MAE_M = mean(abs(manual_aav - pred)) / 1e6,
            RMSE_M = sqrt(mean((manual_aav - pred)^2)) / 1e6,
            R2 = cor(pred, manual_aav)^2,
            .groups = "drop") %>%
  write_csv("output/for_website/crowd_vs_war_accuracy.csv")




# exit-risk model -- interactive, adjust Age + wRC+ -------------------------
#logistic model of a hitter losing regular status (his last qualified season), fit by era.
#regulars = PA >= 250, 1980-2024.
#exit_risk_coefs.csv = the fitted coefficients per era so the site can compute exit prob for any input.
#exit_risk_stats.csv = per era: n, the AVG p-value, and the held-constant means.

surv <- df_hitter_actual %>%
  filter(Season >= 1980, Season <= 2024, PA >= 250,
         !is.na(AVG), !is.na(`wRC+`), !is.na(Age), !is.na(Def), !is.na(BsR)) %>%
  mutate(Era = case_when(Season < 2000 ~ "1_Pre_2000",
                         Season < 2010 ~ "2_Transition",
                         TRUE          ~ "3_Modern"))

#exit = this is the player's last qualified season and it's before 2024
#(2024 is censored, don't know yet if they come back)
surv <- surv %>%
  left_join(surv %>% group_by(PlayerId) %>% summarize(Last_Season = max(Season), .groups = "drop"),
            by = "PlayerId") %>%
  mutate(Exit = ifelse(Season == Last_Season & Last_Season < 2024, 1L, 0L))

coef_out <- list(); stat_out <- list()

for (e in sort(unique(surv$Era))) {
  d <- surv %>% filter(Era == e)
  m <- glm(Exit ~ AVG + `wRC+` + Age + Def + BsR, data = d, family = binomial)

  avg_m <- mean(d$AVG); def_m <- mean(d$Def); bsr_m <- mean(d$BsR)  # held constant for the sliders

  coef_out[[e]] <- tidy(m) %>% transmute(era = e, term, estimate, std_error = std.error, p_value = p.value)

  stat_out[[e]] <- tibble(era = e, n = nrow(d),
                          avg_p_value = tidy(m)$p.value[tidy(m)$term == "AVG"],
                          held_AVG = avg_m, held_Def = def_m, held_BsR = bsr_m)
}

write_csv(bind_rows(coef_out), "output/for_website/exit_risk_coefs.csv")
write_csv(bind_rows(stat_out), "output/for_website/exit_risk_stats.csv")




# star premium -- hitters, all deals, WAR_y1 > 0.5 --------------------------
#star_premium_buckets.csv = per-bucket median and aggregate $/WAR (the bars).
#story: $/WAR jumps for 2+ WAR hitters. real but ambiguous: salary is basically linear in WAR
#(WAR^2 term not significant), so part of it is cheap sub-2-WAR guys paid below their rate.
#stats = median $/WAR star vs nonstar + wilcoxon p, and the WAR^2 coef + p.

#dollars per win = full contract salary / total aging-adjusted projected WAR (not AAV / WAR_y1).
#bucket is still by first-year WAR, so "star" = signing-year value, but the price is the whole deal.
sp5 <- df_hitter %>%
  filter(WAR_y1 > 0.5, !is.na(`Total Salary`), total_proj_war > 0) %>%
  mutate(dol_per_war_M = `Total Salary` / total_proj_war / 1e6,
         star = if_else(WAR_y1 >= 2, "2+ WAR (star)", "0.5-2 WAR"))

#per bucket: n, the per-contract median $/WAR, and the aggregate going rate (sum salary / sum WAR).
#median_dpw_M is computed before dol_per_war_M is reassigned, so it uses the per-contract column.
sp5 %>%
  mutate(bucket = cut(WAR_y1, c(0.5, 2, Inf), labels = c("0.5-2", "2+"), right = FALSE)) %>%
  group_by(bucket) %>%
  summarize(n = n(),
            median_dpw_M = median(dol_per_war_M),
            dol_per_war_M = sum(`Total Salary`) / sum(total_proj_war) / 1e6,
            .groups = "drop") %>%
  write_csv("output/for_website/star_premium_buckets.csv")

#per group: aggregate going rate (sum salary / sum WAR) and the per-contract median $/WAR.
sp5_grp <- sp5 %>%
  mutate(grp = if_else(WAR_y1 >= 2, "star", "nonstar")) %>%
  group_by(grp) %>%
  summarize(going_rate_M = sum(`Total Salary`) / sum(total_proj_war) / 1e6,
            median_M = median(dol_per_war_M), .groups = "drop")

sp5_wilcox <- wilcox.test(dol_per_war_M ~ star, data = sp5)
sp5_quad <- tidy(lm(manual_aav / 1e6 ~ WAR_y1 + I(WAR_y1^2), data = sp5))

tibble(
  stat = c("n_contracts", "going_rate_star_M", "going_rate_nonstar_M",
           "median_star_M", "median_nonstar_M", "star_vs_nonstar_p",
           "war_sq_coef", "war_sq_p"),
  value = c(nrow(sp5),
            sp5_grp$going_rate_M[sp5_grp$grp == "star"],
            sp5_grp$going_rate_M[sp5_grp$grp == "nonstar"],
            sp5_grp$median_M[sp5_grp$grp == "star"],
            sp5_grp$median_M[sp5_grp$grp == "nonstar"],
            sp5_wilcox$p.value,
            sp5_quad$estimate[sp5_quad$term == "I(WAR_y1^2)"],
            sp5_quad$p.value[sp5_quad$term == "I(WAR_y1^2)"])
) %>% write_csv("output/for_website/star_premium_stats.csv")




# how much does WAR alone explain? -- hitter salaries -----------------------
#story: a pure WAR price explains a minority of salary, ~39% on 1-year deals and ~51% across all.
#stats = the going rate and R^2 for both views (plus cor(WAR, AAV)^2).

we7 <- df_hitter %>% filter(total_proj_war > 0, !is.na(manual_aav))

we7_1yr <- we7 %>% filter(Years == 1)
rate_1yr <- sum(we7_1yr$`Total Salary`) / sum(we7_1yr$total_proj_war)
rate_all <- sum(we7$`Total Salary`) / sum(we7$total_proj_war)

#R^2 of the through-origin going-rate prediction (rate * WAR_y1)
r2_going <- function(d, rate) {
  pred <- rate * d$WAR_y1
  1 - sum((d$manual_aav - pred)^2) / sum((d$manual_aav - mean(d$manual_aav))^2)
}

tibble(
  stat = c("going_rate_1yr", "going_rate_all", "r2_1yr", "r2_all",
           "cor2_war_aav_1yr", "cor2_war_aav_all", "n_1yr", "n_all"),
  value = c(rate_1yr, rate_all,
            r2_going(we7_1yr, rate_1yr), r2_going(we7, rate_all),
            cor(we7_1yr$WAR_y1, we7_1yr$manual_aav)^2, cor(we7$WAR_y1, we7$manual_aav)^2,
            nrow(we7_1yr), nrow(we7))
) %>% write_csv("output/for_website/war_explains_stats.csv")




# OBP premium? -- hitters, 1-year deals, wRC+ held roughly constant ---------
#obp_salary.csv = per contract. stats = n, the wRC+ band, OBP slope, p, R^2.
#story: once wRC+ is fixed, OBP buys no extra salary (flat line, tiny R^2, high p). Moneyball OBP gap is gone.

obp <- df_hitter %>%
  filter(Years == 1, `wRC+_y1` >= 90, `wRC+_y1` <= 110, !is.na(OBP_y1), !is.na(manual_aav))

obp %>%
  select(Name, fa_yr, OBP_y1, manual_aav, `wRC+_y1`) %>%
  write_csv("output/for_website/obp_salary.csv")

obp_m <- lm(manual_aav / 1e6 ~ OBP_y1, data = obp)
obp_fit <- tidy(obp_m)

tibble(
  stat = c("n_contracts", "wrc_lo", "wrc_hi", "obp_coef_M", "obp_p", "r2"),
  value = c(nrow(obp), 90, 110,
            obp_fit$estimate[obp_fit$term == "OBP_y1"],
            obp_fit$p.value[obp_fit$term == "OBP_y1"],
            summary(obp_m)$r.squared)
) %>% write_csv("output/for_website/obp_salary_stats.csv")
