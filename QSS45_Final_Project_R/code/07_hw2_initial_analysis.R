# 07_hw2_initial_analysis.R
# hw2: EDA + first models (OLS forest plot, xgboost/SHAP) on the combined hitter + pitcher data


library(tidyverse)
library(scales)
library(broom)      # tidy OLS output for forest plot
library(xgboost)    # gradient boosting
library(shapviz)    # SHAP plots
library(patchwork)  # combine plots


# load + combine -----------------------------------------------------------

df_hitters <- read_csv("output/salary_proj_aging_zips.csv") %>%
  mutate(PlayerId = as.character(PlayerId), is_pitcher = 0L)

df_pitchers <- read_csv("output/salary_proj_aging_pitcher.csv") %>%
  mutate(PlayerId = as.character(PlayerId), is_pitcher = 1L)

df_all <- bind_rows(
  df_hitters %>% select(fa_yr, Name, Pos, Age, Years, `Total Salary`, manual_aav,
                         prev_yr_war, WAR_y1, total_proj_war, is_pitcher),
  df_pitchers %>% select(fa_yr, Name, Pos, Age, Years, `Total Salary`, manual_aav,
                          prev_yr_war, WAR_y1, total_proj_war, is_pitcher)
)

glimpse(df_all)


# EDA ----------------------------------------------------------------------

#histograms, one per variable, with bins set to whatever looks right
hist_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold", size = 11))

h1 <- ggplot(df_all %>% filter(!is.na(manual_aav)), aes(manual_aav / 1e6)) +
  geom_histogram(bins = 25, fill = "#4C78A8", color = "white", alpha = 0.85) +
  scale_x_continuous(labels = label_dollar(suffix = "M")) +
  labs(title = "AAV", x = NULL, y = "Count") + hist_theme

h2 <- ggplot(df_all %>% filter(!is.na(WAR_y1)), aes(WAR_y1)) +
  geom_histogram(bins = 25, fill = "#4C78A8", color = "white", alpha = 0.85) +
  labs(title = "Projected WAR (Year 1)", x = NULL, y = NULL) + hist_theme

h3 <- ggplot(df_all %>% filter(!is.na(Age)), aes(Age)) +
  geom_histogram(binwidth = 1, fill = "#4C78A8", color = "white", alpha = 0.85) +
  labs(title = "Age", x = NULL, y = "Count") + hist_theme

h4 <- ggplot(df_all %>% filter(!is.na(Years)), aes(Years)) +
  geom_histogram(binwidth = 1, fill = "#4C78A8", color = "white", alpha = 0.85) +
  scale_x_continuous(breaks = 1:14) +
  labs(title = "Contract Length (Years)", x = NULL, y = NULL) + hist_theme

h5 <- ggplot(df_all %>% filter(!is.na(prev_yr_war)), aes(prev_yr_war)) +
  geom_histogram(bins = 25, fill = "#4C78A8", color = "white", alpha = 0.85) +
  labs(title = "Prior Year WAR", x = NULL, y = NULL) + hist_theme

p_hist <- (h1 | h2 | h5) / (h3 | h4 | plot_spacer()) +
  plot_annotation(title = "Distributions of Key Variables",
                  theme = theme(plot.title = element_text(face = "bold", size = 13)))

p_hist
ggsave("output/hw2_histograms.png", p_hist, width = 11, height = 7, dpi = 300)


#contracts signed per year, hitters vs pitchers
df_all %>%
  mutate(type = if_else(is_pitcher == 1L, "Pitcher", "Hitter")) %>%
  count(fa_yr, type) %>%
  ggplot(aes(factor(fa_yr), n, fill = type)) +
  geom_col(position = position_dodge(0.7), width = 0.65, alpha = 0.9) +
  scale_fill_manual(values = c("Hitter" = "#4C78F3", "Pitcher" = "#F58508")) +
  labs(title = "Free Agent Contracts by Year and Type",
       x = "FA Year", y = "Contracts", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

ggsave("output/hw2_contracts_by_year.png", width = 7, height = 4, dpi = 300)


#$/WAR over time, hitters vs pitchers
df_all %>%
  filter(!is.na(`Total Salary`), total_proj_war > 0) %>%
  mutate(type = if_else(is_pitcher == 1L, "Pitcher", "Hitter")) %>%
  group_by(fa_yr, type) %>%
  summarize(dol_per_war = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop") %>%
  ggplot(aes(fa_yr, dol_per_war, color = type)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  scale_color_manual(values = c("Hitter" = "#4C78F3", "Pitcher" = "#F58508")) +
  labs(title = "$/WAR by Year - Hitters vs Pitchers",
       subtitle = "Hitters: n = 339  |  Pitchers: n = 424",
       x = "FA Year", y = "$/WAR", color = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

ggsave("output/hw2_timeseries_dolperwar.png", width = 7, height = 4, dpi = 300)


#same thing but split pitchers into SP and RP
df_all %>%
  filter(!is.na(`Total Salary`), total_proj_war > 0) %>%
  mutate(type = case_when(
    is_pitcher == 0L ~ "Hitter",
    Pos == "SP" ~ "SP",
    Pos == "RP" ~ "RP",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(type)) %>%
  group_by(fa_yr, type) %>%
  summarize(dol_per_war = sum(`Total Salary`) / sum(total_proj_war), .groups = "drop") %>%
  ggplot(aes(fa_yr, dol_per_war, color = type)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3) +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M"),
                     breaks = seq(0, 35, 5),
                     limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = 2021:2025) +
  scale_color_manual(values = c("Hitter" = "#4C78F3", "SP" = "#F58508", "RP" = "#E63946")) +
  labs(title = "$/WAR by Year - Hitters, SP, RP",
       subtitle = "Hitters: n = 339  |  SP: n = 209  |  RP: n = 215",
       x = "FA Year", y = "$/WAR", color = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank())

ggsave("output/hw2_timeseries_dolperwar_byrole.png", width = 7, height = 4, dpi = 300)

#does $/WAR differ across hitter / SP / RP? 0.2 WAR floor so near-zero denominators don't blow up
df_role_test <- df_all %>%
  filter(WAR_y1 >= 0.2, total_proj_war >= 0.2, !is.na(`Total Salary`)) %>%
  mutate(type = case_when(
    is_pitcher == 0L ~ "Hitter",
    Pos == "SP" ~ "SP",
    Pos == "RP" ~ "RP",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(type)) %>%
  mutate(dol_per_war = `Total Salary` / total_proj_war)

kruskal.test(dol_per_war ~ type, data = df_role_test)
pairwise.wilcox.test(df_role_test$dol_per_war, df_role_test$type, p.adjust.method = "bonferroni")


# OLS regression + forest plot ---------------------------------------------
#predict AAV ($M) from projected WAR, age, contract length, prior-year WAR, total proj WAR, and a pitcher flag

df_model <- df_all %>%
  filter(!is.na(manual_aav), !is.na(WAR_y1), !is.na(Age), !is.na(Years),
         !is.na(prev_yr_war), !is.na(total_proj_war)) %>%
  mutate(aav_M = manual_aav / 1e6)

lm_model <- lm(aav_M ~ WAR_y1 + Age + Years + prev_yr_war + total_proj_war + is_pitcher,
               data = df_model)

summary(lm_model)

# forest plot
ols_coefs <- tidy(lm_model, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(term = case_when(
    term == "WAR_y1" ~ "WAR (Year 1)",
    term == "Age" ~ "Age",
    term == "Years" ~ "Contract Length",
    term == "prev_yr_war" ~ "Prior Year WAR",
    term == "total_proj_war" ~ "Total Proj. WAR",
    term == "is_pitcher" ~ "Pitcher",
    TRUE ~ term
  ))

p_forest <- ggplot(ols_coefs, aes(term, estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.25, color = "#4C78A8") +
  geom_point(size = 3.5, color = "#4C78A8") +
  coord_flip() +
  labs(title = "OLS Coefficients - Predicting AAV ($M)",
       subtitle = "95% confidence intervals",
       y = "Coefficient ($M per unit)", x = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "gray40"),
        panel.grid.minor = element_blank())

p_forest
ggsave("output/hw2_ols_forest.png", p_forest, width = 7, height = 4, dpi = 300)


# xgboost + SHAP -----------------------------------------------------------

features <- c("WAR_y1", "Age", "Years", "prev_yr_war", "total_proj_war", "is_pitcher")

feature_labels <- c("WAR (Year 1)", "Age", "Contract Length", "Prior Year WAR",
                    "Total Proj. WAR", "Pitcher")

X <- as.matrix(df_model[, features])
colnames(X) <- feature_labels
y <- df_model$aav_M

dtrain <- xgb.DMatrix(data = X, label = y)

set.seed(42)
xgb_model <- xgb.train(
  params = list(
    max_depth = 4,
    learning_rate = 0.1,
    subsample = 0.8,
    objective = "reg:squarederror"
  ),
  data = dtrain,
  nrounds = 200,
  verbose = 0
)

shp <- shapviz(xgb_model, X_pred = X)

p_shap <- sv_importance(shp, kind = "beeswarm") +
  labs(title = "SHAP Values - XGBoost") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

p_shap
ggsave("output/hw2_shap.png", p_shap, width = 7, height = 4, dpi = 300)


# R^2 comparison -----------------------------------------------------------

r2_ols <- summary(lm_model)$r.squared

xgb_preds <- predict(xgb_model, X)
r2_xgb <- 1 - sum((y - xgb_preds)^2) / sum((y - mean(y))^2)

#print the R^2 comparison + OLS summary to the console for the write-up
shap_mat <- shp$S
shap_importance <- data.frame(
  feature = colnames(shap_mat),
  mean_abs = colMeans(abs(shap_mat)),
  min_val = apply(shap_mat, 2, min),
  max_val = apply(shap_mat, 2, max)
) %>% arrange(desc(mean_abs))

cat(sprintf("OLS R^2:     %.3f\n", r2_ols))
cat(sprintf("XGBoost R^2: %.3f\n\n", r2_xgb))
cat("=== OLS Summary ===\n")
print(summary(lm_model))
cat("\n=== SHAP Feature Importance ===\n")
cat("(mean |SHAP|, min SHAP, max SHAP - all in $M)\n")
print(shap_importance, row.names = FALSE, digits = 3)

#both R^2 here are in-sample so they're optimistic (cross-validated would be lower).
#xgboost almost always beats OLS in-sample anyway; what matters is the gap and the SHAP story.
