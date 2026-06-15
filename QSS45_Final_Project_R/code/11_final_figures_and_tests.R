# 11_final_figures_and_tests.R -- final figures + stat tests for the paper
# one section per finding: figure first, then the test(s) right under it


suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
  library(broom)
  library(patchwork)
  library(xgboost)
  library(shapviz)
  library(randomForest)
})


# read the cleaned projection + salary data, and the actual performance data
df_hitter_proj <- read_csv("output/salary_proj_aging_zips.csv",
                       show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId), is_pitcher = 0L)

df_pitcher_proj <- read_csv("output/salary_proj_aging_pitcher.csv",
                        show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId), is_pitcher = 1L)

df_hitter_actual <- read_csv("data_raw/actual-1947-2025-hitter.csv",
                       show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId), is_pitcher = 0L)

df_pitcher_actual <- read_csv("data_raw/actual-1947-2025-pitcher.csv",
                              show_col_types = FALSE) %>%
  mutate(PlayerId = as.character(PlayerId), is_pitcher = 1L)




# off vs def, 1 year deal, who is overvalued ------------------------------


#Offense vs Defense (who is overvalued)

p1_df_hitter_proj <- df_hitter_proj %>%
  filter(Years == 1, WAR_y1 > 0.5)


p1_graph <- ggplot(p1_df_hitter_proj, aes(x = WAR_y1, y = manual_aav)) +
  geom_smooth(method = "lm", se = FALSE, color = "grey45",
              linetype = "dashed", linewidth = 0.9) +
  geom_point(aes(color = player_type), size = 2.6, alpha = 0.85) +
  scale_color_manual(values = c("Offensive" = "#E63946", "Defensive" = "#4C78A8")) +
  labs(
    title = "Salary vs Projected WAR for One-Year Contracts (2021-2025)",
    subtitle = "Offensive players earn more than defensive players at equal projected WAR",
    x = "Projected WAR",
    y = "Salary ($M)",
    color = "Player Type"
  ) +
  scale_x_continuous(breaks = seq(1, 6, by = 1)) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p1_graph

ggsave("output/offense_vs_defense.png", p1_graph, width = 8, height = 6, dpi = 300)


#full version of offense_vs_defense: the paper figure plus two extra fit lines, one for
#offense and one for defense, drawn over the overall grey line so the gap is visible directly.
p1_full_graph <- ggplot(p1_df_hitter_proj, aes(x = WAR_y1, y = manual_aav)) +
  geom_smooth(method = "lm", se = FALSE, color = "grey45",
              linetype = "dashed", linewidth = 0.9) +
  geom_smooth(aes(color = player_type), method = "lm", se = FALSE, linewidth = 1.1) +
  geom_point(aes(color = player_type), size = 2.6, alpha = 0.85) +
  scale_color_manual(values = c("Offensive" = "#E63946", "Defensive" = "#4C78A8")) +
  labs(
    title = "Salary vs Projected WAR for One-Year Contracts (2021-2025)",
    subtitle = "Grey dashed = overall fit; colored lines = separate fits for offense and defense",
    x = "Projected WAR",
    y = "Salary ($M)",
    color = "Player Type"
  ) +
  scale_x_continuous(breaks = seq(1, 6, by = 1)) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p1_full_graph

ggsave("output/offense_vs_defense_full.png", p1_full_graph, width = 8, height = 6, dpi = 300)


#do offensive players get paid more at the same WAR? (coefs in $M)
p1_model <- lm(manual_aav / 1000000 ~ WAR_y1 + player_type, data = p1_df_hitter_proj)
tidy(p1_model)
#offense makes about $2.3M more at the same WAR (p < 0.001)


#flag who sits above the WAR-only salary line (above = overpaid relative to WAR)
p1_warline <- lm(manual_aav ~ WAR_y1, data = p1_df_hitter_proj)

p1_overpay <- p1_df_hitter_proj %>%
  mutate(overpaid = resid(p1_warline) > 0)

p1_overpay_summary <- p1_overpay %>%
  group_by(player_type) %>%
  summarize(n = n(), n_overpaid = sum(overpaid), prop_overpaid = mean(overpaid), .groups = "drop")

p1_overpay_summary

#offense above the line more often than defense, or random?
prop.test(p1_overpay_summary$n_overpaid, p1_overpay_summary$n)
#offense overpaid 53% vs 37% (p = 0.04), so not random

#same comparison as a logistic regression, the odds-ratio form the paper cites.
#offensive players have about 1.9x the odds of being overpaid (OR 1.91, p = 0.028).
#careful: 1.9 is the odds ratio, not the risk ratio. they're 1.43x as likely to be overpaid
#(53% vs 37%), so this has to be described as "odds", not "times as likely".
p1_overpaid_logit <- glm(overpaid ~ player_type, data = p1_overpay, family = binomial)
tidy(p1_overpaid_logit, exponentiate = TRUE, conf.int = TRUE)
#player_typeOffensive: odds ratio 1.91, p = 0.028


#Offensive Players overpaid relative to their WAR


#are the top hitters (2+ WAR) mostly offensive? might be part of why offense looks overpaid
p1_top <- p1_df_hitter_proj %>%
  mutate(war_group = if_else(WAR_y1 >= 2, "2+ WAR", "under 2 WAR"))

p1_top_summary <- p1_top %>%
  group_by(war_group) %>%
  summarize(n = n(), n_off = sum(player_type == "Offensive"), prop_off = mean(player_type == "Offensive"), .groups = "drop")

p1_top_summary
mean(p1_top$player_type == "Offensive")  #overall offensive share, to compare against

#fisher since the top group is small
fisher.test(table(p1_top$war_group, p1_top$player_type))
#2+ WAR hitters are 66% offensive vs 38% below (42% overall), p < 0.01




# obp premium? on-base skill priced beyond overall offense, 1 year deals ------

#OBP vs salary, holding overall offense roughly constant (wRC+ 90-110)

p2_df_hitter_proj <- df_hitter_proj %>%
  filter(Years == 1, `wRC+_y1` >= 90, `wRC+_y1` <= 110, !is.na(OBP_y1))


#within the same offense band, does OBP buy extra salary? (coefs in $M)
p2_model <- lm(manual_aav / 1000000 ~ OBP_y1, data = p2_df_hitter_proj)
tidy(p2_model)
#OBP not significant (p ~ 0.57), so teams pay for total offense (wRC+), not OBP itself

p2_graph <- ggplot(p2_df_hitter_proj, aes(x = OBP_y1, y = manual_aav)) +
  geom_smooth(method = "lm", se = TRUE, color = "#E63946", fill = "#E63946",
              alpha = 0.12, linewidth = 1.1) +
  geom_point(size = 2.6, alpha = 0.8, color = "#4C78A8") +
  labs(
    title = "Salary vs Projected OBP for One-Year Contracts (2021-2025)",
    subtitle = "Holding overall offense roughly constant (wRC+ 90-110)",
    x = "Projected OBP",
    y = "Salary ($M)"
  ) +
  scale_x_continuous(labels = function(x) formatC(x, format = "f", digits = 3)) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p2_graph

ggsave("output/obp_premium.png", p2_graph, width = 8, height = 6, dpi = 300)




# rp vs sp, 1 year deal, who is overvalued --------------------------------


#Relief vs Starting pitchers (who is overvalued)

p3_df_pitcher_proj <- df_pitcher_proj %>%
  filter(Years == 1, WAR_y1 > 0)


p3_graph <- ggplot(p3_df_pitcher_proj, aes(x = WAR_y1, y = manual_aav)) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  geom_point(aes(color = Pos), size = 2, alpha = 0.8) +
  labs(
    title = "Salary vs WAR for One Year Pitcher Contracts (2021-2025)",
    x = "WAR",
    y = "Salary ($M)",
    color = "Pitcher Type"
  ) +
  scale_x_continuous(breaks = seq(0, 6, by = 1)) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p3_graph

ggsave("output/rp_vs_sp.png", p3_graph, width = 8, height = 6, dpi = 300)


#do relievers get paid more than starters at the same WAR? (coefs in $M)
p3_model <- lm(manual_aav / 1000000 ~ WAR_y1 + Pos, data = p3_df_pitcher_proj)
tidy(p3_model)
#PosSP coef = -1.44, p = 0.003: starters earn about $1.44M less than relievers at the same WAR.
#this uncapped premium (~$1.4M, p = 0.003) is the one the paper reports before the capped re-test.


#same overpaid-above-the-line check as p1, but for pitchers
p3_warline <- lm(manual_aav ~ WAR_y1, data = p3_df_pitcher_proj)

p3_overpay <- p3_df_pitcher_proj %>%
  mutate(overpaid = resid(p3_warline) > 0)

p3_overpay_summary <- p3_overpay %>%
  group_by(Pos) %>%
  summarize(n = n(), n_overpaid = sum(overpaid), prop_overpaid = mean(overpaid), .groups = "drop")

p3_overpay_summary

prop.test(p3_overpay_summary$n_overpaid, p3_overpay_summary$n)
#RP 37% vs SP 40% overpaid (p = 0.67), basically the same -- the relief premium shows up as
#magnitude (the lm above), not as count over the pooled line


#two questions for position: is it a real effect, and is it a useful predictor?
#restrict to the WAR range where relievers exist (they cap ~1 WAR) so SP and RP overlap fairly
p3_rp_max <- max(p3_df_pitcher_proj$WAR_y1[p3_df_pitcher_proj$Pos == "RP"])

#this capped version is the one that goes in the paper.
#the raw relief premium could just be a low-WAR artifact: relievers project for way less WAR
#than starters, so the starter line is fit on high-WAR starters and extrapolated down into the
#reliever range. to rule that out I compare the roles only over the WAR range where relievers
#actually exist (0 up to the highest reliever projection, ~0.99 WAR). same sample and result
#the website / script 12 use (n = 218: 153 RP, 65 SP).
p3_cap <- p3_df_pitcher_proj %>% filter(WAR_y1 <= p3_rp_max)   # 0 < WAR_y1 <= ~0.99

tidy(lm(manual_aav / 1000000 ~ WAR_y1 + Pos, data = p3_cap))
#on this capped range relievers earn ~$1.57M more than starters at equal WAR
#(p < 0.001, n = 218), bigger and more significant than the uncapped ~$1.44M,
#so the premium isn't a low-WAR artifact -- controlling for it actually strengthens the gap.

p3_capped_graph <- ggplot(p3_cap, aes(x = WAR_y1, y = manual_aav / 1e6, color = Pos)) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = "grey45", linetype = "dashed", linewidth = 0.8) +
  geom_point(size = 2.2, alpha = 0.75) +
  scale_color_manual(values = c(RP = "#c4382c", SP = "#34619f"),
                     labels = c(RP = "Reliever", SP = "Starter")) +
  scale_y_continuous(labels = label_dollar(suffix = "M")) +
  labs(
    title = "One-Year Pitcher Contracts: Salary vs Projected WAR",
    subtitle = paste0("Restricted to the reliever WAR range (<= ", round(p3_rp_max, 2), " projected WAR)"),
    x = "Projected WAR (signing year)", y = "Salary (AAV)", color = "Role"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

p3_capped_graph
ggsave("output/rp_vs_sp_capped.png", p3_capped_graph, width = 8, height = 6, dpi = 300)


#full version of rp_vs_sp_capped: the paper figure plus two extra fit lines, one for relievers
#and one for starters, drawn over the overall grey line so the role gap is visible directly.
#subtitle is split across two lines so the longer text isn't clipped at the figure edge.
p3_capped_full_graph <- ggplot(p3_cap, aes(x = WAR_y1, y = manual_aav / 1e6, color = Pos)) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = "grey45", linetype = "dashed", linewidth = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
  geom_point(size = 2.2, alpha = 0.75) +
  scale_color_manual(values = c(RP = "#c4382c", SP = "#34619f"),
                     labels = c(RP = "Reliever", SP = "Starter")) +
  scale_y_continuous(labels = label_dollar(suffix = "M")) +
  labs(
    title = "One-Year Pitcher Contracts: Salary vs Projected WAR",
    subtitle = paste0("Grey dashed = overall fit; colored lines = separate fits by role\n",
                      "Restricted to the reliever WAR range (up to ", round(p3_rp_max, 2), " projected WAR)"),
    x = "Projected WAR (signing year)", y = "Salary (AAV)", color = "Role"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 10, color = "gray40", lineheight = 1.15),
    legend.position = "bottom"
  )

p3_capped_full_graph
ggsave("output/rp_vs_sp_capped_full.png", p3_capped_full_graph, width = 8, height = 6, dpi = 300)


#the prediction tests below use a slightly tighter band (0.1 WAR floor to dodge the
#near-zero $/WAR noise). this is for the "is position a useful predictor" question,
#not the paper's headline premium above.
p3_band <- p3_df_pitcher_proj %>%
  filter(WAR_y1 >= 0.1, WAR_y1 <= p3_rp_max) %>%
  mutate(aav_M = manual_aav / 1000000, Pos = factor(Pos))

#real effect? nested F-test: does adding Pos improve the fit
p3_m_war <- lm(aav_M ~ WAR_y1, data = p3_band)
p3_m_pos <- lm(aav_M ~ WAR_y1 + Pos, data = p3_band)
anova(p3_m_war, p3_m_pos)
#yes, F p = 0.001, relievers ~$1.85M more at equal WAR

#useful predictor? compare 4 models on the same 10-fold CV splits (no train/test overlap).
#do it for a linear model and a random forest as a cross-check.
set.seed(42)
p3_folds <- sample(rep(1:10, length.out = nrow(p3_band)))

p3_band$ae_lm_war <- p3_band$ae_lm_pos <- p3_band$ae_rf_war <- p3_band$ae_rf_pos <- NA_real_
for (k in 1:10) {
  train <- p3_band[p3_folds != k, ]
  idx <- which(p3_folds == k)
  test <- p3_band[idx, ]
  p3_band$ae_lm_war[idx] <- abs(test$aav_M - predict(lm(aav_M ~ WAR_y1, train), test))
  p3_band$ae_lm_pos[idx] <- abs(test$aav_M - predict(lm(aav_M ~ WAR_y1 + Pos, train), test))
  p3_band$ae_rf_war[idx] <- abs(test$aav_M - predict(randomForest(aav_M ~ WAR_y1, train, ntree = 500), test))
  p3_band$ae_rf_pos[idx] <- abs(test$aav_M - predict(randomForest(aav_M ~ WAR_y1 + Pos, train, ntree = 500), test))
}

#out-of-sample error ($M) for each of the 4 models
p3_band %>% summarize(across(starts_with("ae_"), mean))

#does position cut the error? paired test on the same held-out pitchers
wilcox.test(p3_band$ae_lm_war, p3_band$ae_lm_pos, paired = TRUE)  #linear: p ~ 0.63, no
wilcox.test(p3_band$ae_rf_war, p3_band$ae_rf_pos, paired = TRUE)  #forest: p ~ 0.03, yes
#they disagree, but the forest "win" is really rf-WAR-only being a weak baseline, not new signal.




# going rate vs crowdsource: how well does a flat $/WAR predict salary? (hitters & pitchers) ------


#both groups in one place, shared columns only, tagged by group
p4_data <- bind_rows(
  df_hitter_proj  %>% transmute(group = "Hitter",  manual_aav, total_proj_war, Years,
                                crowdsource_pred_aav, crowdsource_pred_yrs, `Total Salary`),
  df_pitcher_proj %>% transmute(group = "Pitcher", manual_aav, total_proj_war, Years,
                                crowdsource_pred_aav, crowdsource_pred_yrs, `Total Salary`)
)

#WAR going rate per group: all salary / all projected WAR
p4_rates <- p4_data %>%
  filter(!is.na(`Total Salary`), total_proj_war > 0) %>%
  group_by(group) %>%
  summarize(going_rate = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

p4_rates  # $/WAR by group

#only compare on contracts where the crowd guessed the years right (fair head-to-head).
#going-rate prediction = rate * total proj WAR / years
p4_compare <- p4_data %>%
  filter(!is.na(crowdsource_pred_aav), crowdsource_pred_aav > 0,
         crowdsource_pred_yrs == Years, total_proj_war > 0, !is.na(manual_aav)) %>%
  left_join(p4_rates, by = "group") %>%
  mutate(pred_going_rate = going_rate * total_proj_war / Years)

#long form so I can plot and score both predictors at once. order them bad -> good
#(WAR going rate first, crowdsource second) so the figure reads left-to-right as an improvement.
p4_long <- p4_compare %>%
  pivot_longer(c(pred_going_rate, crowdsource_pred_aav),
               names_to = "method", values_to = "pred") %>%
  mutate(method = if_else(method == "pred_going_rate", "WAR Going Rate", "Crowdsource"),
         method = factor(method, levels = c("WAR Going Rate", "Crowdsource")))


#accuracy of each predictor vs actual AAV, by group (errors in $M, R^2 = squared correlation).
#computed before the plot so the numbers can be printed directly on each panel.
p4_accuracy <- p4_long %>%
  group_by(group, method) %>%
  summarize(n = n(),
            MAE_M  = mean(abs(manual_aav - pred)) / 1000000,
            RMSE_M = sqrt(mean((manual_aav - pred)^2)) / 1000000,
            R2     = cor(pred, manual_aav)^2,
            .groups = "drop")

p4_accuracy
#crowd is about twice as accurate as a flat WAR rate for both groups, so teams pay for
#much more than WAR alone


#shared square axes so distance from the dashed line is an honest read of accuracy.
p4_lim <- c(0, max(p4_long$pred, p4_long$manual_aav, na.rm = TRUE))

#per-panel x-axis titles: each facet's bottom strip names its own predictor, used in place of one
#shared "Predicted AAV" title -- the WAR panel reads "WAR-based Predicted AAV", the crowd panel
#reads "Crowdsource Predicted AAV".
p4_xtitles <- as_labeller(c("WAR Going Rate" = "WAR-based Predicted AAV",
                            "Crowdsource" = "Crowdsource Predicted AAV"))

p4_graph <- ggplot(p4_long, aes(pred, manual_aav, color = group)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray55") +
  geom_point(size = 2, alpha = 0.7) +
  facet_wrap(~ method, strip.position = "bottom", labeller = p4_xtitles) +
  scale_color_manual(values = c("Hitter" = "#E63946", "Pitcher" = "#4C78A8")) +
  scale_x_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  coord_cartesian(xlim = p4_lim, ylim = p4_lim) +
  labs(
    title = "How Well Does Each Method Predict Salary?",
    subtitle = "Each dot is a contract. Dashed line = a perfect prediction; tighter to it = more accurate.",
    x = NULL, y = "Actual AAV", color = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 10.5, color = "gray40"),
    axis.title = element_text(face = "bold"),
    strip.placement = "outside",
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    aspect.ratio = 1
  )

p4_graph

ggsave("output/going_rate_vs_crowd.png", p4_graph, width = 10, height = 6, dpi = 300)


#the hitter (~$6.5M) vs pitcher (~$11M) gap is big -- real, or just my aging adjustment?
#worry: if aging is too kind to hitters it inflates their total_proj_war and deflates their $/WAR.
#1-year deals barely involve aging (total_proj_war == WAR_y1), so use them as a clean check.
p4_rate_1yr <- p4_data %>%
  filter(Years == 1, !is.na(`Total Salary`), total_proj_war > 0) %>%
  group_by(group) %>%
  summarize(going_rate_1yr = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

p4_rate_1yr  # 1-year $/WAR by group
#gap holds (hitter ~$3.6M vs pitcher ~$7.7M), so it isn't an aging artifact

#what pulls the pitcher rate up? split the 1-year pitchers by role
p4_rate_1yr_pitcher <- df_pitcher_proj %>%
  filter(Years == 1, !is.na(`Total Salary`), total_proj_war > 0) %>%
  group_by(Pos) %>%
  summarize(going_rate_1yr = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

p4_rate_1yr_pitcher  # 1-year $/WAR: SP vs RP
#relievers ~$14.8M/WAR vs starters ~$6.0M/WAR -- relievers (tiny WAR, real salary) inflate it.
#starters (~$6.0M) sit close to hitters (~$3.6M), so the relief premium drives the gap

#same split across all deals, to pair with the all-deal rates above
p4_rate_pitcher_pos <- df_pitcher_proj %>%
  filter(!is.na(`Total Salary`), total_proj_war > 0) %>%
  group_by(Pos) %>%
  summarize(going_rate = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

p4_rate_pitcher_pos  # all-deal $/WAR: SP vs RP
#RP ~$20.1M/WAR vs SP ~$9.5M/WAR, matches the script 09 relief premium (~2x)

p4_df_pitcher_actual <- df_pitcher_actual %>%
  filter(Season %in% 2021:2025, IP >= 40) %>%
  mutate(is_sp = ifelse(IP / G >= 3, 1, 0)) %>%
  arrange(desc(WPA)) %>%
  mutate(t_50_wpa = ifelse(row_number() <= 50, 1, 0)) %>%
  arrange(desc(WAR)) %>%
  mutate(t_50_war = ifelse(row_number() <= 50, 1, 0),
         cutting_variable = t_50_wpa + t_50_war) %>%
  filter(cutting_variable >= 1) %>%
  summarize(
    top_50_war_sp_count = sum(t_50_war == 1 & is_sp == 1),
    top_50_war_rp_count = sum(t_50_war == 1 & is_sp == 0),
    top_50_war_sp_percentage = top_50_war_sp_count /
      (top_50_war_sp_count + top_50_war_rp_count) * 100,
    top_50_wpa_sp_count = sum(t_50_wpa == 1 & is_sp == 1),
    top_50_wpa_rp_count = sum(t_50_wpa == 1 & is_sp == 0),
    top_50_wpa_sp_percentage = top_50_wpa_sp_count /
      (top_50_wpa_sp_count + top_50_wpa_rp_count) * 100)

#leverage point: since 2021 none of the top 50 most valuable seasons by WAR are relievers,
#yet 26 of the top 50 by WPA are. so WAR underrates leverage context.




# star premium? do elite hitters cost more per win? all deals, WAR_y1 > 0.5 ------


#The Star Premium: WAR is "supposed" to be linear (a flat $/WAR), so does $/WAR climb for the elite?

#dollars per win = FULL contract salary / total aging-adjusted projected WAR (not AAV / WAR_y1).
#bucket is still set by WAR_y1 (signing-year "star" status), but the price is the whole deal's $/win.
p5_df_hitter_proj <- df_hitter_proj %>%
  filter(WAR_y1 > 0.5, !is.na(`Total Salary`), total_proj_war > 0) %>%
  mutate(aav_M = manual_aav / 1000000,
         dol_per_war_M = `Total Salary` / total_proj_war / 1000000,
         star = if_else(WAR_y1 >= 2, "2+ WAR (star)", "0.5-2 WAR"))


#$/WAR by WAR bucket = aggregate going rate (sum salary / sum WAR), star bucket in red.
#this aggregate is what the figure and the paper/website headline ($7.2M vs $4.5M) show.
#the wilcox.test below instead compares the per-contract $/WAR distributions (the p-value).
p5_bucket <- p5_df_hitter_proj %>%
  mutate(bucket = cut(WAR_y1, c(0.5, 2, Inf), labels = c("0.5-2", "2+"), right = FALSE)) %>%
  group_by(bucket) %>%
  summarize(n = n(), dol_per_war_M = sum(`Total Salary`) / sum(total_proj_war) / 1000000, .groups = "drop")

p5_graph <- ggplot(p5_bucket, aes(bucket, dol_per_war_M, fill = bucket)) +
  geom_col(width = 0.7, alpha = 0.9, show.legend = FALSE) +
  geom_text(aes(label = paste0("$", round(dol_per_war_M, 1), "M")), vjust = -0.5, size = 4.2) +
  scale_fill_manual(values = c("0.5-2" = "#74C2E1", "2+" = "#E63946")) +
  scale_y_continuous(labels = label_dollar(suffix = "M", accuracy = 1),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "The Star Premium: $/WAR by WAR Bucket (Hitters, 2021-2025)",
    subtitle = "$/WAR jumps for 2+ WAR hitters",
    x = "Projected WAR (Year 1)", y = "$ per WAR"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

p5_graph
#no ggsave: the paper now reports this as a table (n + median $/WAR + Wilcoxon p), and the
#website renders its own bar chart from star_premium_buckets.csv, so the PNG is unused.


#do the elite (2+ WAR) pay more per win than everyone else?
p5_df_hitter_proj %>%
  group_by(star) %>%
  summarize(n = n(), median_dpw_M = median(dol_per_war_M), mean_dpw_M = mean(dol_per_war_M), .groups = "drop")

wilcox.test(dol_per_war_M ~ star, data = p5_df_hitter_proj)
#full-contract $/WAR: stars median ~$6.0M vs ~$2.7M for non-stars, p < 0.001 (n = 285)


#is salary actually curving up with WAR, or just linear with an offset?
p5_model <- lm(aav_M ~ WAR_y1 + I(WAR_y1^2), data = p5_df_hitter_proj)
tidy(p5_model)
#WAR^2 not significant (p ~ 0.48), so salary is ~linear. the rising $/WAR comes from the negative
#intercept -- cheap sub-2-WAR hitters are paid below their WAR rate, which makes stars look expensive
#per win. real pattern, ambiguous cause (scarcity vs cheap commodity players)




# p6: does "overpaying" (vs the 1-yr going rate) track over/under-performance? ------


#actual end-of-season WAR, to compare against the projection (WAR_y1)
p6_hitter_actual  <- df_hitter_actual  %>% transmute(PlayerId, Season, WAR_actual = WAR)
p6_pitcher_actual <- df_pitcher_actual %>% transmute(PlayerId, Season, WAR_actual = WAR)

#1-year going rate per group -- the rate I judge "overpaid vs underpaid" against
p6_rate_hitter <- df_hitter_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav)) %>%
  summarize(r = sum(`Total Salary`) / sum(total_proj_war)) %>% pull(r)

p6_rate_sp <- df_pitcher_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav), Pos == "SP") %>%
  summarize(r = sum(`Total Salary`) / sum(total_proj_war)) %>% pull(r)

p6_rate_rp <- df_pitcher_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav), Pos == "RP") %>%
  summarize(r = sum(`Total Salary`) / sum(total_proj_war)) %>% pull(r)

c(hitter = p6_rate_hitter, sp = p6_rate_sp, rp = p6_rate_rp) / 1000000  # 1-year going rates, $/WAR

#helper for the three groups below: flag overpaid vs underpaid (salary vs the rate's prediction),
#join on actual WAR, then flag whether the player beat his projection.
classify_pay_perf <- function(proj_df, actual_df, going_rate) {
  proj_df %>%
    left_join(actual_df, by = c("PlayerId", "fa_yr" = "Season")) %>%
    filter(!is.na(WAR_actual)) %>%
    mutate(pred_aav = going_rate * total_proj_war / Years,
           pay  = if_else(manual_aav > pred_aav, "Overpaid", "Underpaid"),
           perf = if_else(WAR_actual > WAR_y1, "Overperformed", "Underperformed"))
}

p6_hitters <- df_hitter_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav)) %>%
  classify_pay_perf(p6_hitter_actual, p6_rate_hitter) %>%
  mutate(group = "Hitter")

p6_sp <- df_pitcher_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav), Pos == "SP") %>%
  classify_pay_perf(p6_pitcher_actual, p6_rate_sp) %>%
  mutate(group = "SP")

p6_rp <- df_pitcher_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav), Pos == "RP") %>%
  classify_pay_perf(p6_pitcher_actual, p6_rate_rp) %>%
  mutate(group = "RP")

p6_data <- bind_rows(p6_hitters, p6_sp, p6_rp)


#projected vs actual WAR. above the dashed y=x line = beat the projection
p6_graph <- ggplot(p6_data, aes(WAR_y1, WAR_actual, color = pay)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray60") +
  geom_point(size = 2, alpha = 0.7) +
  facet_wrap(~ group) +
  scale_color_manual(values = c("Overpaid" = "#E63946", "Underpaid" = "#4C78A8")) +
  labs(
    title = "Did Teams Get What They Paid For? Projected vs Actual WAR",
    subtitle = "Above the dashed line = beat projection",
    x = "Projected WAR (WAR_y1)", y = "Actual WAR", color = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p6_graph

ggsave("output/projected_vs_actual_war.png", p6_graph, width = 10, height = 5, dpi = 300)


#are overpaid players more likely to beat their projection than underpaid ones?
p6_data %>% count(group, pay, perf) %>% pivot_wider(names_from = perf, values_from = n)

fisher.test(table(p6_hitters$pay, p6_hitters$perf)) #hitters: p ~ 1e-4
fisher.test(table(p6_sp$pay, p6_sp$perf)) #SP: p ~ 0.009
fisher.test(table(p6_rp$pay, p6_rp$perf)) #RP: p ~ 0.23, same direction but not significant
#hitters & SP: paying above the rate tracks overperformance, so the overpay isn't simply a mistake.
#RP is the exception (volatile, low WAR that the metric captures poorly), which fits the relief story


#same question as a model, not a test: logistic regression.
#gives an odds ratio (effect size) and controls for group in one model -- which 3 fisher tests can't.
p6_logit_data <- p6_data %>%
  mutate(overperformed = as.integer(perf == "Overperformed"),
         overpaid = factor(pay, levels = c("Underpaid", "Overpaid")),
         overpay_M = (manual_aav - pred_aav) / 1000000,
         group = factor(group))

p6_logit <- glm(overperformed ~ overpaid + group, data = p6_logit_data, family = "binomial")

#odds ratios (exp of the coefficients) with 95% CIs
p6_logit_or <- tidy(p6_logit, exponentiate = TRUE, conf.int = TRUE)
p6_logit_or
#overpaid odds ratio ~ 2.5 (p < 0.001): overpaid players have ~2.5x the odds of beating the
#projection, controlling for group

#forest plot of the odds ratios (line at 1 = no effect)
p6_forest <- p6_logit_or %>%
  filter(term != "(Intercept)") %>%
  mutate(term = recode(term,
                       "overpaidOverpaid" = "Overpaid (vs Underpaid)",
                       "groupRP" = "Reliever (vs Hitter)",
                       "groupSP" = "Starter (vs Hitter)")) %>%
  ggplot(aes(estimate, term)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray60") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.18, color = "#4C78A8") +
  geom_point(size = 3.5, color = "#4C78A8") +
  labs(title = "Odds of Beating the Projection (Logistic Regression)",
       subtitle = "Odds ratio > 1 = more likely to overperform",
       x = "Odds ratio", y = NULL) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(size = 11, color = "gray40"),
        panel.grid.minor = element_blank())

p6_forest

ggsave("output/overpay_odds_forest.png", p6_forest, width = 8, height = 4, dpi = 300)

#something a fisher test can't do: use the dollar amount of overpayment as the predictor
p6_logit_cont <- glm(overperformed ~ overpay_M + group, data = p6_logit_data, family = "binomial")
tidy(p6_logit_cont, exponentiate = TRUE, conf.int = TRUE)
#each extra $1M overpaid multiplies the odds of overperforming by ~1.06 (p ~ 0.02), so the more
#teams overpay, the more likely the player beats his projection




# p7: how much of 1-year hitter salary does a pure WAR price explain? ------


#going rate * WAR_y1 as a salary prediction -- how close is it to what hitters actually got?
p7_df_hitter_proj <- df_hitter_proj %>%
  filter(Years == 1, total_proj_war > 0, !is.na(manual_aav))

p7_rate <- p7_df_hitter_proj %>%
  summarize(r = sum(`Total Salary`) / sum(total_proj_war)) %>% pull(r)

p7_df_hitter_proj <- p7_df_hitter_proj %>%
  mutate(pred_aav = p7_rate * WAR_y1)

#share of salary variation the WAR-only price explains (1 - SSresid / SStotal)
p7_r2 <- 1 - sum((p7_df_hitter_proj$manual_aav - p7_df_hitter_proj$pred_aav)^2) /
             sum((p7_df_hitter_proj$manual_aav - mean(p7_df_hitter_proj$manual_aav))^2)

p7_r2  # ~0.39, WAR alone explains under 40% of 1-year hitter salary


#actual salary vs WAR, with the going-rate price line
p7_graph <- ggplot(p7_df_hitter_proj, aes(WAR_y1, manual_aav)) +
  geom_point(size = 2, alpha = 0.7, color = "#4C78A8") +
  geom_abline(slope = p7_rate, intercept = 0, color = "#E63946", linewidth = 1.1) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  labs(
    title = "How Much Does WAR Alone Explain? 1-Year Hitter Salaries (2021-2025)",
    subtitle = paste0("Red line = WAR going rate x WAR_y1   |   R^2 = ", round(p7_r2, 2)),
    x = "Projected WAR (WAR_y1)", y = "Actual Salary (AAV)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p7_graph

ggsave("output/war_explains_salary.png", p7_graph, width = 8, height = 6, dpi = 300)

#WAR explains ~39% of 1-year hitter salary, so it's the minority of what teams pay for;
#the other ~60% is everything else (lines up with the going-rate-vs-crowd gap in p4)


#same thing across all hitter deals, with the all-deals going rate -- does R^2 change?
p7_all_hitter <- df_hitter_proj %>%
  filter(total_proj_war > 0, !is.na(manual_aav))

p7_rate_all <- p7_all_hitter %>%
  summarize(r = sum(`Total Salary`) / sum(total_proj_war)) %>% pull(r)

p7_all_hitter <- p7_all_hitter %>% mutate(pred_aav = p7_rate_all * WAR_y1)

p7_r2_all <- 1 - sum((p7_all_hitter$manual_aav - p7_all_hitter$pred_aav)^2) /
                 sum((p7_all_hitter$manual_aav - mean(p7_all_hitter$manual_aav))^2)

c(rate_all_M = p7_rate_all / 1000000, r2_all_deals = p7_r2_all, r2_1yr = p7_r2)
#all deals: rate $6.54M, R^2 ~0.51 (up from ~0.39 on 1-year). WAR explains more across the whole
#market -- multi-year deals are bigger WAR-driven bets; 1-year deals are the noisy veteran-flier end.
#(cor(WAR_y1, AAV)^2 = 0.68, so a best-fit line does better; the through-origin rate caps it at ~0.51)




# p8: can we predict who beats their projection? (XGBoost classifier + SHAP) ------


#outcome = did the player beat his projection? (actual WAR > WAR_y1). reuse the p6 join and ask a
#hands-off model what predicts overperformance, and where the pay signal (overpay_M) ranks
p8_data <- p6_data %>%
  transmute(
    overperformed = as.integer(perf == "Overperformed"),
    WAR_y1, Age, prev_yr_war, is_pitcher,
    overpay_M = (manual_aav - pred_aav) / 1000000   #$ paid above/below the WAR going rate
  ) %>%
  drop_na()

p8_features <- c("WAR_y1", "Age", "prev_yr_war", "is_pitcher", "overpay_M")
p8_X <- as.matrix(p8_data[, p8_features])
p8_y <- p8_data$overperformed

#binary XGBoost, shallow trees + slow learning so it doesn't overfit the small data
p8_params <- list(max_depth = 3, eta = 0.1, objective = "binary:logistic", eval_metric = "auc")
set.seed(42)
p8_xgb <- xgb.train(p8_params, data = xgb.DMatrix(p8_X, label = p8_y), nrounds = 60, verbose = 0)

#how predictable is it really? 5-fold cross-validated AUC (0.5 = coin flip)
set.seed(42)
p8_cv <- xgb.cv(p8_params, data = xgb.DMatrix(p8_X, label = p8_y), nrounds = 60, nfold = 5, verbose = 0)
max(p8_cv$evaluation_log$test_auc_mean)  #CV AUC, ~0.64

#SHAP: which features push a player toward beating his projection?
p8_shap <- shapviz(p8_xgb, X_pred = p8_X)

p8_graph <- sv_importance(p8_shap, kind = "beeswarm") +
  labs(title = "What Predicts Beating Your Projection?",
       subtitle = "yellow = high value, purple = low") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"))

p8_graph

ggsave("output/shap_overperformance.png", p8_graph, width = 8, height = 5, dpi = 300)

#CV AUC ~0.64: beating a projection is mostly noise, but not pure chance. is_pitcher ranks first
#(pitchers beat projections more than hitters), and overpay_M is next -- teams that pay up tend
#to be right. I never told the model to look at pay, SHAP surfaced it on its own.
