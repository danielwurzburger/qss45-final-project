# 10_retirement_model.R
# exit-risk model: does batting average predict a hitter losing his job, and has that changed by era?


library(tidyverse)
library(scales)  # label_dollar for the axis


# load + prep ---------------------------------------------------------------

df <- read_csv("data_raw/actual-1947-2025-hitter.csv", show_col_types = FALSE)

#keep lineup regulars (PA >= 250) from 1980 on, and drop rows missing the stats I need
df_clean <- df %>%
  filter(Season >= 1980, Season <= 2024, PA >= 250) %>%
  filter(!is.na(AVG), !is.na(`wRC+`), !is.na(Age), !is.na(Def), !is.na(BsR)) %>%
  mutate(Era = case_when(
    Season < 2000 ~ "1_Pre_2000",
    Season >= 2000 & Season < 2010 ~ "2_Transition",
    Season >= 2010 ~ "3_Modern"
  ))


# define exit events --------------------------------------------------------
#exit = 1 if it's a player's last season and that season is before 2024.
#2024 seasons are censored -- I don't know yet whether those guys come back.

last_seasons <- df_clean %>%
  group_by(PlayerId) %>%
  summarize(Last_Season = max(Season), .groups = "drop")

df_model <- df_clean %>%
  left_join(last_seasons, by = "PlayerId") %>%
  mutate(Exit = ifelse(Season == Last_Season & Last_Season < 2024, 1, 0))


# fit logistic regression by era --------------------------------------------
#logistic regression of exit on the performance stats, fit separately for each era

eras <- unique(df_model$Era)
models <- list()

for (era in sort(eras)) {
  df_era <- df_model %>% filter(Era == era)
  models[[era]] <- glm(Exit ~ AVG + `wRC+` + Age + Def + BsR,
                       data = df_era, family = binomial(link = "logit"))
  print(summary(models[[era]]))
}


# predict and plot ----------------------------------------------------------
#hold everything but AVG constant to see how AVG alone moves exit risk across eras.
#wRC+ = 85 (below average), Age = 35.

#grab the AVG p-values from each era model for the plot labels
format_p <- function(p) if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)

p_pre <- summary(models[["1_Pre_2000"]])$coefficients["AVG", "Pr(>|z|)"]
p_mod <- summary(models[["3_Modern"]])$coefficients["AVG", "Pr(>|z|)"]

plot_data <- expand_grid(
  AVG = seq(0.200, 0.320, by = 0.005),
  `wRC+` = 85,
  Age = 35,
  Def = 0,
  BsR = 0
) %>%
  mutate(
    prob_pre_2000 = predict(models[["1_Pre_2000"]], newdata = ., type = "response") * 100,
    prob_modern = predict(models[["3_Modern"]], newdata = ., type = "response") * 100
  )

plot_data_long <- plot_data %>%
  select(AVG, prob_pre_2000, prob_modern) %>%
  pivot_longer(c(prob_pre_2000, prob_modern),
               names_to = "Era_Model", values_to = "Exit_Probability") %>%
  mutate(Era_Label = if_else(Era_Model == "prob_pre_2000",
                             "1980-1999 (Pre-Sabermetric)",
                             "2010-2024 (Modern Era)"))

p <- ggplot(plot_data_long, aes(AVG, Exit_Probability, color = Era_Label)) +
  geom_line(linewidth = 1.5) +
  annotate("text", x = 0.319, y = 30,
           label = paste("1980-1999 AVG:", format_p(p_pre)),
           color = "firebrick", hjust = 1, size = 3.5) +
  annotate("text", x = 0.319, y = 23,
           label = paste("2010-2024 AVG:", format_p(p_mod)),
           color = "steelblue", hjust = 1, size = 3.5) +
  scale_color_manual(values = c("1980-1999 (Pre-Sabermetric)" = "firebrick",
                                "2010-2024 (Modern Era)" = "steelblue")) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 10)) +
  labs(title = "Risk of Exiting MLB as a Lineup Regular",
       subtitle = "Holding wRC+ Constant at 85, Age 35",
       x = "Batting Average (AVG)",
       y = "Probability of Losing Regular Status Next Year (%)",
       color = "Era") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14),
        legend.position = "bottom",
        legend.title = element_blank(),
        panel.grid.minor = element_blank())

p
ggsave("output/hw_survival_exit_risk.png", p, width = 8, height = 5, dpi = 300)


# salary vs projected AVG, 1-year hitter deals, wRC+ 90-110 ---------------
#1-year deals and wRC+ 90-110 hold length and overall offense roughly constant, so this
#isolates whether AVG itself buys any salary

df_hitters <- read_csv("output/salary_proj_aging_zips.csv") %>%
  mutate(PlayerId = as.character(PlayerId))

df_avg <- df_hitters %>%
  filter(Years == 1,
         `wRC+_y1` >= 90, `wRC+_y1` <= 110,
         !is.na(AVG_y1), !is.na(manual_aav)) %>%
  mutate(aav_M = manual_aav / 1e6)

nrow(df_avg)

m_avg <- lm(aav_M ~ AVG_y1, data = df_avg)
summary(m_avg)

p_avg <- summary(m_avg)$coefficients["AVG_y1", "Pr(>|t|)"]
r2_avg <- summary(m_avg)$r.squared
p_label <- if (p_avg < 0.001) "p < 0.001" else paste0("p = ", round(p_avg, 3))

p_avgsalary <- ggplot(df_avg, aes(AVG_y1, aav_M)) +
  geom_point(size = 2, alpha = 0.65, color = "#4C78A8") +
  geom_smooth(method = "lm", se = FALSE, color = "#E63946", linewidth = 0.9) +
  annotate("text", x = 0.293, y = 16.5,
           label = paste0(p_label, "  |  R^2 = ", round(r2_avg, 3)),
           hjust = 1, size = 3.5, color = "gray30") +
  scale_y_continuous(labels = label_dollar(suffix = "M")) +
  labs(title = "Projected AVG vs AAV - 1-Year Hitter Deals (wRC+ 90-110)",
       subtitle = paste0("n = ", nrow(df_avg), "  |  1-year deals, wRC+ 90-110"),
       x = "Projected Batting Average (AVG)",
       y = "AAV") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

p_avgsalary
ggsave("output/hw_avg_vs_salary.png", p_avgsalary, width = 7, height = 5, dpi = 300)
