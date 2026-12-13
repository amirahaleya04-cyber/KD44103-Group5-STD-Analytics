# 14_model_performance.R - Forecasting models: baselines vs pooled machine learning
# KD44103 Group 5 (Amirah)
# AI-assisted (Claude), 7 Dec 2026
#
# Run after R/02_preprocess.R:   source("R/14_model_performance.R")
# Packages: forecast, glmnet, xgboost (XGBoost is skipped if not installed)
#   install.packages(c("forecast", "glmnet", "xgboost"), type = "binary")
#
# STEP 1  Load        cleaned incidence for 15 states + national, 4 diseases
# STEP 2  Features    lag-1 rate, last change, year, COVID flag, disease, state
# STEP 3  Split       by time: train | validation | test (never random)
# STEP 4  Models      Naive, Drift, ETS (one per series)
#                     Pooled Ridge, Shallow XGBoost (one model for all series)
# STEP 5  Tune        Ridge penalty and XGBoost rounds on the validation year
# STEP 6  Evaluate    A. holdout: forecast 2023-2024 from data up to 2022
#                     B. rolling origin: forecast 2022, 2023, 2024 one year ahead
# STEP 7  Report      RMSE, MAE, MAPE, skill vs naive; tables and plots

suppressPackageStartupMessages({
  library(DBI); library(RSQLite); library(dplyr); library(tidyr)
  library(ggplot2); library(forecast); library(glmnet)
})
source("R/theme_std.R")
set.seed(42)
use_xgb <- requireNamespace("xgboost", quietly = TRUE)

# STEP 1. Load: one row per series (state or national) x disease x year
con <- dbConnect(SQLite(), "data/std.db")
std <- dbReadTable(con, "std_clean")
nat <- dbReadTable(con, "std_national") %>% mutate(state = "Malaysia")
dbDisconnect(con)

panel <- bind_rows(select(std, year, state, disease, incidence),
                   select(nat, year, state, disease, incidence)) %>%
  filter(disease != "chancroid") %>%                      # 111 of 120 rows are zero
  mutate(level   = ifelse(state == "Malaysia", "National", "State"),
         state   = factor(state),
         disease = factor(disease)) %>%
  arrange(state, disease, year)

# STEP 2. Features for the pooled models
#   Target: change in rate from last year (delta).
add_features <- function(d) {
  d %>% group_by(state, disease) %>% arrange(year, .by_group = TRUE) %>%
    mutate(lag1        = lag(incidence),
           last_change = lag(incidence) - lag(incidence, 2),
           delta       = incidence - lag1) %>%
    ungroup() %>%
    mutate(year_c = year - 2020,
           covid  = as.integer(year %in% c(2020, 2021)))      # lockdown years
}
feature_formula <- ~ lag1 + last_change + year_c + covid + disease + state
make_x <- function(d) model.matrix(feature_formula, data = d)[, -1, drop = FALSE]

# STEP 4. Models
# 4a. Baselines: one model per series, fitted on years <= origin
baseline_forecasts <- function(origin, h) {
  panel %>% filter(year <= origin) %>%
    group_by(level, state, disease) %>%
    group_modify(function(d, key) {
      y <- ts(d$incidence, start = min(d$year))
      ets_fc <- tryCatch(as.numeric(forecast(ets(y), h = h)$mean), error = function(e) rep(NA, h))
      data.frame(year  = origin + seq_len(h),
                 naive = as.numeric(naive(y, h = h)$mean),
                 drift = as.numeric(rwf(y, drift = TRUE, h = h)$mean),
                 ets   = ets_fc)
    }) %>% ungroup() %>%
    pivot_longer(c(naive, drift, ets), names_to = "model", values_to = "predicted")
}

# 4b. Pooled models: fit on all series at once, predict the change in rate
lambda_grid <- 10^seq(2, -3, length.out = 40)
round_grid  <- c(10, 25, 50, 100, 200)
xgb_params  <- list(objective = "reg:squarederror", max_depth = 2, eta = 0.1,
                    subsample = 1, min_child_weight = 3, lambda = 1)

fit_ridge <- function(train) glmnet(make_x(train), train$delta, alpha = 0, lambda = lambda_grid)
fit_xgb <- function(train, rounds) {
  xgboost::xgb.train(params = xgb_params, nrounds = rounds, verbose = 0,
                     data = xgboost::xgb.DMatrix(make_x(train), label = train$delta))
}
predict_delta <- function(fit, newrows, model, lambda = NULL) {
  x <- make_x(newrows)
  if (model == "ridge") as.numeric(predict(fit, newx = x, s = lambda))
  else predict(fit, xgboost::xgb.DMatrix(x))
}

train_rows <- function(last_year) {
  add_features(filter(panel, year <= last_year)) %>% filter(!is.na(last_change))
}
forecast_rows <- function(known, target_year) {
  bind_rows(known, distinct(known, level, state, disease) %>%
              mutate(year = target_year, incidence = NA_real_)) %>%
    add_features() %>% filter(year == target_year)
}

# STEP 3 + 5. Split and tune: validation year = origin
tune_pooled <- function(origin) {
  train <- train_rows(origin - 1)
  valid <- forecast_rows(filter(panel, year <= origin - 1), origin) %>%
    select(-incidence) %>%
    left_join(select(panel, state, disease, year, incidence), by = c("state", "disease", "year"))
  ridge_fit <- fit_ridge(train)
  ridge_rmse <- sapply(lambda_grid, function(l)
    sqrt(mean((valid$lag1 + predict_delta(ridge_fit, valid, "ridge", l) - valid$incidence)^2)))
  out <- list(lambda = lambda_grid[which.min(ridge_rmse)])
  if (use_xgb) {
    xgb_rmse <- sapply(round_grid, function(n) {
      f <- fit_xgb(train, n)
      sqrt(mean((valid$lag1 + predict_delta(f, valid, "xgb") - valid$incidence)^2))
    })
    out$rounds <- round_grid[which.min(xgb_rmse)]
  }
  out
}

pooled_forecasts <- function(origin, h) {
  tuned <- tune_pooled(origin)
  train <- train_rows(origin)
  fits  <- list(ridge = fit_ridge(train))
  if (use_xgb) fits$xgb <- fit_xgb(train, tuned$rounds)
  bind_rows(lapply(names(fits), function(m) {
    known <- filter(panel, year <= origin) %>% select(level, state, disease, year, incidence)
    preds <- list()
    for (step in seq_len(h)) {
      rows <- forecast_rows(known, origin + step)
      rows$incidence <- pmax(0, rows$lag1 + predict_delta(fits[[m]], rows, m, tuned$lambda))
      preds[[step]] <- rows
      known <- bind_rows(known, select(rows, level, state, disease, year, incidence))
    }
    bind_rows(preds) %>%
      transmute(level, state, disease, year, model = m, predicted = incidence)
  })) %>%
    mutate(tuned = ifelse(model == "ridge", paste0("lambda=", signif(tuned$lambda, 2)),
                                            paste0("rounds=", tuned$rounds)))
}

forecast_all <- function(origin, h) {
  bind_rows(mutate(baseline_forecasts(origin, h), tuned = NA_character_),
            pooled_forecasts(origin, h)) %>%
    mutate(origin = origin)
}

# STEP 6. Evaluate
actuals <- panel %>% transmute(level, state = as.character(state),
                               disease = as.character(disease), year, actual = incidence)
attach_actuals <- function(p) {
  p %>% mutate(state = as.character(state), disease = as.character(disease)) %>%
    inner_join(actuals, by = c("level", "state", "disease", "year"))
}

holdout_preds <- attach_actuals(forecast_all(origin = 2022, h = 2))
rolling_preds <- attach_actuals(bind_rows(lapply(2021:2023, function(o) forecast_all(o, h = 1))))

# STEP 7. Report
model_names <- c(naive = "Naive", drift = "Drift", ets = "ETS",
                 ridge = "Pooled ridge", xgb = "Shallow XGBoost")

score <- function(preds) {
  preds %>% filter(!is.na(predicted)) %>%
    group_by(level, disease, model) %>%
    summarise(n    = n(),
              RMSE = sqrt(mean((actual - predicted)^2)),
              MAE  = mean(abs(actual - predicted)),
              MAPE = mean(abs(actual - predicted)[actual > 0] / actual[actual > 0]) * 100,
              .groups = "drop") %>%
    group_by(level, disease) %>%
    mutate(skill_vs_naive = 1 - RMSE / RMSE[model == "naive"],
           rank = rank(RMSE, ties.method = "min")) %>%
    ungroup() %>%
    mutate(across(c(RMSE, MAE, MAPE, skill_vs_naive), ~ round(.x, 3)))
}

performance <- bind_rows(mutate(score(holdout_preds), evaluation = "Holdout 2023-24"),
                         mutate(score(rolling_preds), evaluation = "Rolling origin 2022-24")) %>%
  mutate(model_label = model_names[model]) %>%
  select(evaluation, level, disease, model, model_label, n, RMSE, MAE, MAPE, skill_vs_naive, rank) %>%
  arrange(evaluation, level, disease, rank)

overall <- performance %>%
  group_by(evaluation, level, model_label) %>%
  summarise(mean_rank = round(mean(rank), 2), wins = sum(rank == 1),
            mean_skill_vs_naive = round(mean(skill_vs_naive), 3), .groups = "drop") %>%
  arrange(evaluation, level, mean_rank)

tuning <- bind_rows(holdout_preds, rolling_preds) %>%
  filter(!is.na(tuned)) %>% distinct(origin, model, tuned) %>% arrange(model, origin)

dir.create("data/processed", showWarnings = FALSE)
write.csv(performance, "data/processed/model_performance.csv", row.names = FALSE)
write.csv(overall,     "data/processed/model_performance_overall.csv", row.names = FALSE)
write.csv(tuning,      "data/processed/model_tuning.csv", row.names = FALSE)
write.csv(bind_rows(mutate(holdout_preds, evaluation = "Holdout 2023-24"),
                    mutate(rolling_preds, evaluation = "Rolling origin 2022-24")),
          "data/processed/model_predictions.csv", row.names = FALSE)

# Plots
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
save_both <- function(p, name, w = 11, h = 7) {
  ggsave(file.path("dashboard/plots", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
  saveRDS(p, file.path("dashboard/plots", paste0(name, ".rds")))
}
disease_order <- c("syphilis", "gonorrhea", "hiv", "aids")
model_cols <- c("Naive" = "#7C4DFF", "Drift" = "#2A9D8F", "ETS" = "#FF6138",
                "Pooled ridge" = "#E9A23B", "Shallow XGBoost" = "#5C6B73")
plot_data <- performance %>%
  mutate(disease = factor(disease, levels = disease_order),
         model_label = factor(model_label, levels = intersect(model_names, model_label)))

p_rmse <- ggplot(plot_data, aes(disease, RMSE, fill = model_label)) +
  geom_col(position = position_dodge(width = 0.85), width = 0.8) +
  geom_text(aes(label = ifelse(rank == 1, "best", "")), position = position_dodge(width = 0.85),
            vjust = -0.4, size = 2.6) +
  facet_grid(level ~ evaluation, scales = "free_y") +
  scale_fill_manual(values = model_cols, name = NULL) +
  scale_x_discrete(labels = disease_labels) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Pooled ridge handles the post-COVID gonorrhoea rebound best; naive stays hard to beat elsewhere",
       subtitle = "RMSE in incidence per 100,000; lower is better; 'best' marks the lowest error per disease",
       x = NULL, y = "RMSE") +
  theme_std()
save_both(p_rmse, "amirah_model_performance")

p_skill <- plot_data %>% filter(model != "naive") %>%
  ggplot(aes(skill_vs_naive * 100, disease, colour = model_label)) +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_point(size = 3, position = position_dodge(width = 0.6)) +
  facet_grid(level ~ evaluation) +
  scale_colour_manual(values = model_cols, name = NULL) +
  scale_y_discrete(labels = disease_labels) +
  labs(title = "How much better (or worse) than 'same as last year'?",
       subtitle = "Skill vs naive = % reduction in RMSE; right of the line = better than naive",
       x = "Skill vs naive (%)", y = NULL) +
  theme_std()
save_both(p_skill, "amirah_model_skill", 11, 6)

# Console summary
cat("\nXGBoost included:", use_xgb, "\n")
cat("\n== Tuned settings (chosen on the validation year) ==\n"); print(as.data.frame(tuning), row.names = FALSE)
cat("\n== Best model per disease ==\n")
print(as.data.frame(performance %>% filter(rank == 1) %>%
  select(evaluation, level, disease, best_model = model_label, RMSE, MAPE)), row.names = FALSE)
cat("\n== Overall ranking (average rank across 4 diseases; 1 = best) ==\n")
print(as.data.frame(overall), row.names = FALSE)
cat("\nSaved: data/processed/model_*.csv; plots amirah_model_performance, amirah_model_skill\n")
