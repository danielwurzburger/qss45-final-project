# 09_pitcher_analysis.R
# pitcher version of the analysis: crowd vs WAR going rate, $/WAR by bucket and by role


library(tidyverse)
library(scales)


df_pitchers <- read_csv("output/salary_proj_aging_pitcher.csv") %>%
  mutate(PlayerId = as.character(PlayerId))


#going rate = total dollars / total projected WAR across all pitcher deals
going_rate_pitcher <- df_pitchers %>%
  filter(!is.na(`Total Salary`), !is.na(total_proj_war), total_proj_war > 0) %>%
  summarize(rate = sum(`Total Salary`) / sum(total_proj_war)) %>%
  pull(rate)

going_rate_pitcher


#only keep deals where the crowd got the years right
df_pred_pitcher <- df_pitchers %>%
  filter(!is.na(crowdsource_pred_aav), crowdsource_pred_aav > 0,
         !is.na(crowdsource_pred_yrs), crowdsource_pred_yrs == Years,
         !is.na(total_proj_war), total_proj_war > 0, !is.na(manual_aav)) %>%
  mutate(pred_aav_war = going_rate_pitcher * total_proj_war / Years)

nrow(df_pred_pitcher)


#accuracy: rmse and mae are in dollars (lower better), R^2 is 0-1 (higher better)
df_pred_pitcher %>%
  summarize(
    n = n(),
    rmse_crowd = sqrt(mean((manual_aav - crowdsource_pred_aav)^2)),
    rmse_war = sqrt(mean((manual_aav - pred_aav_war)^2)),
    mae_crowd = mean(abs(manual_aav - crowdsource_pred_aav)),
    mae_war = mean(abs(manual_aav - pred_aav_war)),
    r2_crowd = cor(crowdsource_pred_aav, manual_aav)^2,
    r2_war = cor(pred_aav_war, manual_aav)^2
  )


# p1: crowd vs WAR, predicted vs actual AAV ----------------------------
#dashed line = perfect prediction, red = actual fit

df_long_pitcher <- df_pred_pitcher %>%
  select(Name, fa_yr, Pos, manual_aav, crowdsource_pred_aav, pred_aav_war) %>%
  pivot_longer(c(crowdsource_pred_aav, pred_aav_war),
               names_to = "method", values_to = "predicted") %>%
  mutate(method = if_else(method == "crowdsource_pred_aav",
                          "Crowdsource", "WAR (Going Rate)"))

p1 <- ggplot(df_long_pitcher, aes(predicted, manual_aav)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray70") +
  geom_point(aes(color = Pos), size = 2, alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "#E63946", linewidth = 0.9) +
  facet_wrap(~method) +
  scale_x_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_color_manual(values = c("SP" = "#4C78F3", "RP" = "#F58508")) +
  labs(title = "Predicted vs Actual AAV - Pitchers (2021-2025)",
       subtitle = "Dashed = perfect prediction  |  Red = actual fit",
       x = "Predicted AAV", y = "Actual AAV", color = NULL) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

p1


# p2: $/WAR by WAR bucket, all pitchers --------------------------------------

df_bar_pitcher <- df_pitchers %>%
  filter(!is.na(WAR_y1), WAR_y1 >= 0,
         !is.na(total_proj_war), total_proj_war > 0,
         !is.na(`Total Salary`)) %>%
  mutate(war_bucket = cut(WAR_y1,
                          breaks = c(0, 1, 2, Inf),
                          labels = c("0-1 WAR", "1-2 WAR", "2+ WAR"),
                          right = FALSE)) %>%
  group_by(war_bucket) %>%
  summarize(
    n = n(),
    total_sal = sum(`Total Salary`),
    total_war = sum(total_proj_war),
    dol_per_war = total_sal / total_war,
    .groups = "drop"
  )

df_bar_pitcher

#p2 test: kruskal-wallis + pairwise wilcoxon across buckets.
#0.2 floor on individual $/WAR so near-zero denominators don't blow up
df_test_pitcher <- df_pitchers %>%
  filter(WAR_y1 >= 0.2, total_proj_war >= 0.2, !is.na(`Total Salary`)) %>%
  mutate(war_bucket = cut(WAR_y1,
                          breaks = c(0, 1, 2, Inf),
                          labels = c("0-1 WAR", "1-2 WAR", "2+ WAR"),
                          right = FALSE),
         dol_per_war = `Total Salary` / total_proj_war)

kruskal.test(dol_per_war ~ war_bucket, data = df_test_pitcher)
pairwise.wilcox.test(df_test_pitcher$dol_per_war, df_test_pitcher$war_bucket, p.adjust.method = "bonferroni")

#overall p=0.0003. only real pairwise gap is 0-1 vs 1-2 WAR (p=0.0004); 1-2 vs 2+ isn't significant.
#those higher buckets are mostly starters and price similarly. the 0-1 bucket is mostly relievers getting the RP premium.

p2 <- ggplot(df_bar_pitcher, aes(war_bucket, dol_per_war, fill = war_bucket)) +
  geom_col(width = 0.6, alpha = 0.9, show.legend = FALSE) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"), limits = c(0, NA)) +
  scale_fill_manual(values = c("0-1 WAR" = "#74C2E1", "1-2 WAR" = "#4C78A8", "2+ WAR" = "#E63946")) +
  labs(title = "$/WAR by WAR Bucket - Pitchers (2021-2025)",
       x = "WAR Bucket", y = "$/WAR") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

p2


# p3: WAR vs $/WAR, all pitcher deals ----------------------------------------

df_war_dpw_pitcher <- df_pitchers %>%
  filter(WAR_y1 >= 0.2, total_proj_war >= 0.2, !is.na(`Total Salary`)) %>%
  mutate(dol_per_war = `Total Salary` / total_proj_war)

m_pitcher <- lm(dol_per_war ~ WAR_y1, data = df_war_dpw_pitcher)
summary(m_pitcher)

m_sp <- lm(dol_per_war ~ WAR_y1, data = filter(df_war_dpw_pitcher, Pos == "SP"))
m_rp <- lm(dol_per_war ~ WAR_y1, data = filter(df_war_dpw_pitcher, Pos == "RP"))
summary(m_sp)
summary(m_rp)
#neither within-role trend is significant (SP p=0.32, RP p=0.19).
#the overall -$2.9M/WAR slope is all from the SP vs RP gap, not within either role.

p3 <- ggplot(df_war_dpw_pitcher, aes(WAR_y1, dol_per_war, color = Pos)) +
  geom_point(size = 2, alpha = 0.65) +
  geom_smooth(method = "lm", se = FALSE, color = "#E63946", linewidth = 0.9) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_color_manual(values = c("SP" = "#4C78F3", "RP" = "#F58508")) +
  labs(title = "WAR vs $/WAR - All Pitcher Deals (2021-2025)",
       subtitle = "Above line = paid more per WAR than expected",
       x = "Projected WAR (Year 1)", y = "$/WAR", color = NULL) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

p3

#overall slope -$2.9M/WAR, p<0.0001: higher-WAR pitchers get LESS per WAR, opposite of hitters (+$750K/WAR).
#it's the RP/closer premium: low-WAR relievers are way overpaid relative to WAR.
#the separate SP/RP models above check whether the trend holds inside each role.


# p4: $/WAR by role (SP vs RP) ------------------------------------------------

df_role_dpw <- df_pitchers %>%
  filter(!is.na(`Total Salary`), !is.na(total_proj_war), total_proj_war > 0) %>%
  group_by(Pos) %>%
  summarize(dol_per_war = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop")

df_role_dpw

p4 <- ggplot(df_role_dpw, aes(Pos, dol_per_war, fill = Pos)) +
  geom_col(width = 0.5, alpha = 0.9, show.legend = FALSE) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"), limits = c(0, NA)) +
  scale_fill_manual(values = c("SP" = "#4C78F3", "RP" = "#F58508")) +
  labs(title = "$/WAR by Role - Pitchers (2021-2025)",
       x = NULL, y = "$/WAR") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

p4


# p5: $/WAR by WAR bucket, starters only -------------------------------------

df_bar_sp <- df_pitchers %>%
  filter(Pos == "SP", !is.na(WAR_y1), WAR_y1 >= 0.5,
         !is.na(total_proj_war), total_proj_war > 0,
         !is.na(`Total Salary`)) %>%
  mutate(war_bucket = cut(WAR_y1,
                          breaks = c(0.5, 2, Inf),
                          labels = c("0.5-2 WAR", "2+ WAR"),
                          right = FALSE)) %>%
  group_by(war_bucket) %>%
  summarize(
    n = n(),
    total_sal = sum(`Total Salary`),
    total_war = sum(total_proj_war),
    dol_per_war = total_sal / total_war,
    .groups = "drop"
  )

df_bar_sp

#p5 test: wilcoxon rank-sum between the two SP buckets
df_test_sp <- df_pitchers %>%
  filter(Pos == "SP", WAR_y1 >= 0.5, total_proj_war >= 0.5, !is.na(`Total Salary`)) %>%
  mutate(war_bucket = cut(WAR_y1,
                          breaks = c(0.5, 2, Inf),
                          labels = c("0.5-2 WAR", "2+ WAR"),
                          right = FALSE),
         dol_per_war = `Total Salary` / total_proj_war)

wilcox.test(dol_per_war ~ war_bucket, data = df_test_sp)

#p=0.029, significant. elite starters (2+ WAR) pay more per WAR than mid-tier ones (0.5-2).
#teams pay up per WAR for true aces, limited supply.

p5 <- ggplot(df_bar_sp, aes(war_bucket, dol_per_war, fill = war_bucket)) +
  geom_col(width = 0.5, alpha = 0.9, show.legend = FALSE) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"), limits = c(0, NA)) +
  scale_fill_manual(values = c("0.5-2 WAR" = "#4C78A8", "2+ WAR" = "#E63946")) +
  labs(title = "$/WAR by WAR Bucket - Starters (2021-2025)",
       x = "WAR Bucket", y = "$/WAR") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

p5
