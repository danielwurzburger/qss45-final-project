# 08_off_def_analysis.R
# crowdsource vs WAR going rate, and $/WAR by WAR bucket


library(tidyverse)
library(scales)


df <- read_csv("output/salary_proj_aging_zips.csv") %>%
  mutate(PlayerId = as.character(PlayerId))


#going rate = total dollars paid / total projected WAR across all deals
#the implied $/WAR the market pays, which I use as the WAR-based prediction below
going_rate <- df %>%
  filter(!is.na(`Total Salary`), !is.na(total_proj_war), total_proj_war > 0) %>%
  summarize(rate = sum(`Total Salary`) / sum(total_proj_war)) %>%
  pull(rate)

going_rate


#only compare on deals where the crowd got the years right (keeps it fair)
#WAR-based predicted AAV = going_rate * total_proj_war / Years
df_pred <- df %>%
  filter(!is.na(crowdsource_pred_aav), crowdsource_pred_aav > 0,
         !is.na(crowdsource_pred_yrs), crowdsource_pred_yrs == Years,
         !is.na(total_proj_war), total_proj_war > 0, !is.na(manual_aav)) %>%
  mutate(pred_aav_war = going_rate * total_proj_war / Years)

nrow(df_pred)  #how many deals in the comparison


#how close is each prediction to actual AAV?
#crowd R^2 ~0.78 vs WAR rate ~0.27, crowd misses by ~$2.4M vs ~$4.1M for WAR.
#teams clearly pay for a lot more than WAR alone
df_pred %>%
  summarize(
    n = n(),
    rmse_crowd = sqrt(mean((manual_aav - crowdsource_pred_aav)^2)),
    rmse_war = sqrt(mean((manual_aav - pred_aav_war)^2)),
    mae_crowd = mean(abs(manual_aav - crowdsource_pred_aav)),
    mae_war = mean(abs(manual_aav - pred_aav_war)),
    r2_crowd = cor(crowdsource_pred_aav, manual_aav)^2,
    r2_war = cor(pred_aav_war, manual_aav)^2
  )


#p1: predicted vs actual AAV, crowd vs WAR going rate.
#dashed line = perfect prediction, red = actual fit. the crowd panel hugs the line way tighter.
df_long <- df_pred %>%
  select(Name, fa_yr, manual_aav, crowdsource_pred_aav, pred_aav_war) %>%
  pivot_longer(c(crowdsource_pred_aav, pred_aav_war),
               names_to = "method", values_to = "predicted") %>%
  mutate(method = if_else(method == "crowdsource_pred_aav",
                          "Crowdsource", "WAR (Going Rate)"))

p1 <- ggplot(df_long, aes(predicted, manual_aav)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray70") +
  geom_point(size = 2, alpha = 0.6, color = "#4C78A8") +
  geom_smooth(method = "lm", se = FALSE, color = "#E63946", linewidth = 0.9) +
  facet_wrap(~method) +
  scale_x_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  labs(title = "Predicted vs Actual AAV (2021-2025)",
       subtitle = "Dashed = perfect prediction  |  Red = actual fit",
       x = "Predicted AAV", y = "Actual AAV") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

p1


# p2: $/WAR by WAR bucket -----------------------------------------------------
#aggregate $/WAR per bucket (sum salary / sum war). per-contract $/WAR blows up for
#near-zero WAR deals, so I aggregate instead.

df_bar <- df %>%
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

df_bar  #2+ WAR hitters pay the most per WAR

p2 <- ggplot(df_bar, aes(war_bucket, dol_per_war, fill = war_bucket)) +
  geom_col(width = 0.6, alpha = 0.9, show.legend = FALSE) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"), limits = c(0, NA)) +
  scale_fill_manual(values = c("0-1 WAR" = "#74C2E1", "1-2 WAR" = "#4C78A8", "2+ WAR" = "#E63946")) +
  labs(title = "$/WAR by WAR Bucket (2021-2025)",
       x = "WAR Bucket", y = "$/WAR") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

p2


# test for p2 -----------------------------------------------------
#is the $/WAR gap across buckets actually significant?
#note: here I floor both WAR_y1 and total_proj_war at 0.5, so the "0-1" bucket is really 0.5-1
#(per-contract $/WAR is too noisy below that). kruskal-wallis overall, then pairwise wilcoxon
#(bonferroni) to see which buckets actually differ.

df_test <- df %>%
  filter(WAR_y1 >= 0.5, total_proj_war >= 0.5, !is.na(`Total Salary`)) %>%
  mutate(war_bucket = cut(WAR_y1,
                          breaks = c(0, 1, 2, Inf),
                          labels = c("0-1 WAR", "1-2 WAR", "2+ WAR"),
                          right = FALSE),
         dol_per_war = `Total Salary` / total_proj_war)

kruskal.test(dol_per_war ~ war_bucket, data = df_test)
pairwise.wilcox.test(df_test$dol_per_war, df_test$war_bucket, p.adjust.method = "bonferroni")

#2+ WAR comes out way different from both other buckets (p < 0.0001). better hitters cost more per WAR.


# p3: WAR vs $/WAR scatter ----------------------------------------------------
#does $/WAR itself climb with WAR, or is it just total salary going up? the lm slope is the p-value

df_war_dpw <- df %>%
  filter(WAR_y1 >= 0.5, total_proj_war >= 0.5, !is.na(`Total Salary`)) %>%
  mutate(dol_per_war = `Total Salary` / total_proj_war)

m <- lm(dol_per_war ~ WAR_y1, data = df_war_dpw)
summary(m)
#slope ~ +$750K/WAR, p < 0.0001, R^2 = 5.6%. low R^2 but the direction is clear.

p3 <- ggplot(df_war_dpw, aes(WAR_y1, dol_per_war)) +
  geom_point(size = 2, alpha = 0.65, color = "#4C78A8") +
  geom_smooth(method = "lm", se = FALSE, color = "#E63946", linewidth = 0.9) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  labs(title = "WAR vs $/WAR - All Deals (2021-2025)",
       subtitle = "Above line = paid more per WAR than expected",
       x = "Projected WAR (Year 1)", y = "$/WAR") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

p3
