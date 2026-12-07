# 08_syphilis.R - Syphilis pipeline: checks, EDA, trend model, forecast (Delia)
# AI-assisted (Claude, Anthropic), 6 Dec 2026
#
# Needs data/std.db from R/01_build_db.R and R/02_preprocess.R.
# Note: the raw data spells the disease "syphillis"; 02_preprocess.R recodes it
# to "syphilis", so std_clean / std_national use "syphilis".
# Writes PNG + .rds to dashboard/plots/ with the prefix delia_syphilis_,
# and tables to data/processed/delia_syphilis_*.csv.
#
# Usage from the project root:
#   source("R/08_syphilis.R")
# Optional: open a Spark connection first so the forecast uses Amirah's
# run_forecast() (Spark MLlib); otherwise a local equivalent is used.
#   source("R/03_run_forecast.R"); sc <- sparklyr::spark_connect(master = "local")

library(DBI); library(RSQLite); library(dplyr); library(tidyr); library(ggplot2)
source("R/theme_std.R")

if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")
}
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

syph_col <- disease_colours[["syphilis"]]
SOURCE   <- "Source: data.gov.my (std_state) and DOSM (population_state)"

save_plot <- function(p, name, width = 9, height = 5.5) {
  base <- file.path("dashboard/plots", paste0("delia_syphilis_", name))
  ggsave(paste0(base, ".png"), p, width = width, height = height, dpi = 300, bg = "white")
  saveRDS(p, paste0(base, ".rds"))
  cat("Saved", paste0(base, ".png"), "\n")
}

# ---- Load ---------------------------------------------------------------------
con <- dbConnect(SQLite(), "data/std.db")
syph     <- dbReadTable(con, "std_clean")    %>% filter(disease == "syphilis") %>%
  mutate(small_state = as.logical(small_state))
syph_nat <- dbReadTable(con, "std_national") %>% filter(disease == "syphilis") %>% arrange(year)
raw_pop  <- dbReadTable(con, "raw_population")
dbDisconnect(con)

# ---- 1. Data checks ----------------------------------------------------------
n_states <- n_distinct(syph$state); n_years <- n_distinct(syph$year)
stopifnot(nrow(syph) > 0, nrow(syph) == n_states * n_years)   # complete state x year panel
quality <- data.frame(
  rows = nrow(syph), states = n_states, years = paste(range(syph$year), collapse = "-"),
  na_cases = sum(is.na(syph$cases)), zero_case_rows = sum(syph$cases == 0),
  duplicate_rows = sum(duplicated(syph[c("state", "year")])),
  max_diff_vs_published = round(max(abs(syph$incidence - syph$incidence_published), na.rm = TRUE), 2))
print(quality)

# Outliers with the IQR rule (same rule the team uses)
fence <- quantile(syph$incidence, 0.75) + 1.5 * IQR(syph$incidence)
outliers <- syph %>% filter(incidence > fence) %>% arrange(desc(incidence)) %>%
  select(year, state, cases, population, incidence)
cat("IQR upper fence:", round(fence, 2), "| outlier rows:", nrow(outliers), "\n")
print(outliers)

# ---- 2. Summary by state -----------------------------------------------------
first_y <- min(syph$year); last_y <- max(syph$year)
by_state <- syph %>% group_by(state) %>%
  summarise(total_cases     = sum(cases),
            mean_incidence  = mean(incidence),
            sd_incidence    = sd(incidence),
            incidence_first = incidence[year == first_y],
            incidence_last  = incidence[year == last_y],
            trend_per_year  = unname(coef(lm(incidence ~ year))[2]),
            .groups = "drop") %>%
  mutate(pct_change = ifelse(incidence_first > 0, 100 * (incidence_last / incidence_first - 1), NA)) %>%
  arrange(desc(incidence_last)) %>%
  mutate(across(where(is.double), ~ round(.x, 2)))
write.csv(by_state, "data/processed/delia_syphilis_by_state.csv", row.names = FALSE)
write.csv(outliers, "data/processed/delia_syphilis_outliers.csv", row.names = FALSE)
print(by_state)

# ---- 3. EDA plots ------------------------------------------------------------
# Plot 1: national cases (bars) and incidence (line)
k <- max(syph_nat$cases) / max(syph_nat$incidence)
p_nat <- ggplot(syph_nat, aes(year)) +
  geom_col(aes(y = cases), fill = syph_col, alpha = 0.35) +
  geom_line(aes(y = incidence * k), colour = syph_col, linewidth = 1) +
  geom_point(aes(y = incidence * k), colour = syph_col, size = 2.5) +
  scale_y_continuous("Reported cases", labels = scales::comma,
                     sec.axis = sec_axis(~ . / k, name = "Incidence per 100,000")) +
  scale_x_continuous(breaks = first_y:last_y) +
  labs(title = paste0("Syphilis in Malaysia, ", first_y, "-", last_y),
       subtitle = "Bars = reported cases (left axis); line = incidence per 100,000 (right axis)",
       x = NULL, caption = SOURCE) +
  theme_std()
save_plot(p_nat, "national")

# Plot 2: state x year heatmap with values
state_order <- by_state %>% arrange(mean_incidence) %>% pull(state)
p_heat <- syph %>%
  mutate(state = factor(state, levels = state_order),
         dark  = incidence > quantile(incidence, 0.6)) %>%
  ggplot(aes(factor(year), state, fill = incidence)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", incidence), colour = dark), size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = "#191919", `TRUE` = "white")) +
  scale_fill_gradient(low = "#e8e4f4", high = syph_col, name = "Per 100,000") +
  labs(title = "Syphilis incidence per 100,000 by state and year",
       subtitle = "States ordered by mean incidence", x = NULL, y = NULL, caption = SOURCE) +
  theme_std() + theme(panel.grid = element_blank(), legend.position = "right")
save_plot(p_heat, "heatmap", height = 6.5)

# Plot 3: each state against the national line
p_multi <- ggplot(syph, aes(year, incidence)) +
  geom_line(data = select(syph_nat, year, incidence), colour = "grey65",
            linewidth = 0.6, linetype = "dashed") +
  geom_line(colour = syph_col, linewidth = 0.9) +
  geom_point(colour = syph_col, size = 1.2) +
  facet_wrap(~ state, ncol = 5) +
  scale_x_continuous(breaks = c(first_y, last_y)) +
  labs(title = "Syphilis incidence trend by state",
       subtitle = "Solid = state; dashed grey = Malaysia", x = NULL,
       y = "Incidence per 100,000", caption = SOURCE) +
  theme_std(10)
save_plot(p_multi, "state_trends", width = 11, height = 7)

# Plot 4: latest-year ranking, national line, small states greyed
nat_last <- syph_nat$incidence[syph_nat$year == last_y]
p_rank <- syph %>% filter(year == last_y) %>%
  mutate(state = reorder(state, incidence)) %>%
  ggplot(aes(incidence, state, fill = small_state)) +
  geom_col(alpha = 0.9) +
  geom_vline(xintercept = nat_last, linetype = "dashed") +
  annotate("text", x = nat_last, y = 1, label = paste0(" Malaysia: ", nat_last),
           hjust = 0, vjust = -0.5, size = 3.2) +
  scale_fill_manual(values = c(`FALSE` = syph_col, `TRUE` = "grey60"),
                    labels = c(`FALSE` = "State", `TRUE` = "Small population (<500,000)"),
                    name = NULL) +
  labs(title = paste0("Syphilis incidence by state, ", last_y),
       x = "Incidence per 100,000", y = NULL, caption = SOURCE) +
  theme_std()
save_plot(p_rank, "state_ranking", height = 6)

# Plot 5: spread between states each year
p_box <- ggplot(syph, aes(factor(year), incidence)) +
  geom_boxplot(fill = syph_col, alpha = 0.25, outlier.shape = NA) +
  geom_jitter(width = 0.15, size = 1.3, alpha = 0.6, colour = syph_col) +
  labs(title = "Spread of syphilis incidence across states by year",
       subtitle = "Each dot is one state", x = NULL, y = "Incidence per 100,000",
       caption = SOURCE) +
  theme_std()
save_plot(p_box, "spread_by_year")

# Plot 6: year-on-year change in national cases
yoy <- syph_nat %>% mutate(yoy = 100 * (cases / lag(cases) - 1)) %>% filter(!is.na(yoy))
p_yoy <- ggplot(yoy, aes(factor(year), yoy, fill = yoy > 0)) +
  geom_col(width = 0.6) + geom_hline(yintercept = 0) +
  geom_text(aes(label = sprintf("%+.0f%%", yoy), vjust = ifelse(yoy > 0, -0.4, 1.3)), size = 3.3) +
  scale_fill_manual(values = c(`TRUE` = "#5C1F2E", `FALSE` = "#7A93AC"), guide = "none") +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(title = "Year-on-year change in national syphilis cases",
       x = NULL, y = "% change from previous year", caption = SOURCE) +
  theme_std()
save_plot(p_yoy, "yoy_change")

# ---- 4. Trend model: quasi-Poisson GLM with population offset ------------------
# Models the incidence RATE over time; quasi-Poisson allows over-dispersion.
fit <- glm(cases ~ year + offset(log(population)), family = quasipoisson(link = "log"),
           data = syph_nat)
annual_pct <- 100 * (exp(coef(fit)[["year"]]) - 1)
ci <- 100 * (exp(coef(fit)[["year"]] + c(-1.96, 1.96) * sqrt(diag(vcov(fit)))[["year"]]) - 1)
trend_tbl <- data.frame(
  model = "cases ~ year + offset(log(population)), quasi-Poisson",
  annual_change_pct = round(annual_pct, 2),
  ci95_low = round(ci[1], 2), ci95_high = round(ci[2], 2),
  p_value = signif(summary(fit)$coefficients["year", 4], 3),
  dispersion = round(summary(fit)$dispersion, 2), n_years = nrow(syph_nat))
write.csv(trend_tbl, "data/processed/delia_syphilis_trend_model.csv", row.names = FALSE)
print(trend_tbl)

# Projection for the next 3 years using DOSM population (carried forward if missing)
nat_pop <- raw_pop %>%
  filter(sex == "both", age == "overall", ethnicity == "overall") %>%
  mutate(year = as.integer(substr(date, 1, 4))) %>%
  group_by(year) %>% summarise(population = sum(population) * 1000, .groups = "drop")
future <- data.frame(year = last_y + 1:3) %>% left_join(nat_pop, by = "year") %>%
  mutate(population = ifelse(is.na(population), max(syph_nat$population[syph_nat$year == last_y]),
                             population))
pr <- predict(fit, newdata = future, type = "link", se.fit = TRUE)
future <- future %>% mutate(cases_fc = exp(pr$fit),
                            lo95 = exp(pr$fit - 1.96 * pr$se.fit),
                            hi95 = exp(pr$fit + 1.96 * pr$se.fit),
                            incidence_fc = round(cases_fc / population * 1e5, 2))
write.csv(future %>% mutate(across(c(cases_fc, lo95, hi95), round)),
          "data/processed/delia_syphilis_projection.csv", row.names = FALSE)

p_proj <- ggplot() +
  geom_ribbon(data = future, aes(year, ymin = lo95, ymax = hi95), fill = syph_col, alpha = 0.15) +
  geom_line(data = syph_nat, aes(year, cases), colour = syph_col, linewidth = 1) +
  geom_point(data = syph_nat, aes(year, cases), colour = syph_col, size = 2.5) +
  geom_line(data = future, aes(year, cases_fc), colour = syph_col, linetype = "dashed", linewidth = 1) +
  geom_point(data = future, aes(year, cases_fc), colour = syph_col, shape = 21, fill = "white", size = 2.5) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(breaks = first_y:(last_y + 3)) +
  labs(title = sprintf("Syphilis cases are rising about %.0f%% a year", annual_pct),
       subtitle = "Observed (solid) and 3-year projection (dashed) from a quasi-Poisson trend model; band = 95% CI",
       x = NULL, y = "Reported cases", caption = SOURCE) +
  theme_std()
save_plot(p_proj, "trend_projection")

# ---- 5. Holdout forecast comparison (same models as the team) ------------------
# Uses Amirah's run_forecast() with Spark when `sc` is open; otherwise fits the
# same three models locally (spark_lm = OLS incidence ~ year + state, which is
# what ml_linear_regression fits with default settings).
run_forecast_local_any <- function(d, dis, test_years = 2023:2024) {
  train <- filter(d, !year %in% test_years); test <- filter(d, year %in% test_years)
  h <- length(test_years)
  local <- lapply(split(train, train$state), function(s) {
    s <- arrange(s, year); y <- ts(s$incidence, start = min(s$year))
    ets_fc <- tryCatch(as.numeric(forecast::forecast(forecast::ets(y), h = h)$mean),
                       error = function(e) rep(tail(s$incidence, 1), h))
    data.frame(state = s$state[1], year = test_years, naive = tail(s$incidence, 1), ets = ets_fc)
  }) %>% bind_rows()
  lm_fit <- lm(incidence ~ year + state, data = train)
  preds <- test %>% select(state, year, actual = incidence) %>%
    left_join(local, by = c("state", "year")) %>%
    mutate(spark_lm = as.numeric(predict(lm_fit, newdata = test))) %>%
    pivot_longer(c(naive, ets, spark_lm), names_to = "model", values_to = "predicted")
  metrics <- preds %>% group_by(model) %>% summarise(
    RMSE = sqrt(mean((actual - predicted)^2)), MAE = mean(abs(actual - predicted)),
    MAPE = mean(abs((actual - predicted) / actual)[actual > 0]) * 100, .groups = "drop") %>%
    mutate(disease = dis) %>% arrange(RMSE)
  list(predictions = mutate(preds, disease = dis), metrics = metrics)
}

if (requireNamespace("forecast", quietly = TRUE)) {
  fc <- if (exists("sc") && exists("run_forecast")) run_forecast("syphilis", sc) else
    run_forecast_local_any(syph, "syphilis")
  write.csv(fc$predictions, "data/processed/delia_syphilis_predictions.csv", row.names = FALSE)
  write.csv(fc$metrics,     "data/processed/delia_syphilis_forecast_metrics.csv", row.names = FALSE)
  print(fc$metrics)

  pal_model <- c(naive = "#257de0", ets = "#f47230", spark_lm = "#00b894")
  lim <- c(0, max(c(fc$predictions$actual, fc$predictions$predicted), na.rm = TRUE) * 1.05)
  p_fc <- ggplot(fc$predictions, aes(actual, predicted, colour = model)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
    geom_point(size = 2.4, alpha = 0.8) +
    facet_wrap(~ year) +
    scale_colour_manual(values = pal_model, name = "Model") +
    coord_equal(xlim = lim, ylim = lim) +
    labs(title = "Syphilis: forecast vs actual incidence, 2023-2024 holdout",
         subtitle = "Each point is one state; dashed line = perfect forecast",
         x = "Actual incidence per 100,000", y = "Predicted", caption = SOURCE) +
    theme_std()
  save_plot(p_fc, "forecast_holdout", height = 5.5)
} else {
  cat("Package 'forecast' not installed - skipping holdout forecast comparison.\n")
}

cat("Done: syphilis pipeline. Plots in dashboard/plots/, tables in data/processed/\n")
