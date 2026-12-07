# 05_aids_plots.R - AIDS exploratory and forecast plots (Thenershini)
# Needs data/std.db from 01_build_db.R and 02_preprocess.R.
# Writes PNG + .rds to dashboard/plots/ with the prefix thenershini_aids_.
# Model comparison across diseases is Amirah's plot, so it is not repeated here.
#
# Usage from the project root:
#   source("R/03_run_forecast.R")
#   sc <- sparklyr::spark_connect(master = "local")
#   source("R/05_aids_plots.R")      # picks up the open `sc`
#
# If no Spark connection is open, the script calls run_forecast_local() below,
# which fits the same three models without Spark. Its "spark_lm" column is an
# ordinary least squares fit of incidence ~ year + state, which is what
# ml_linear_regression() fits with its default settings (no regularisation).
library(DBI); library(RSQLite); library(dplyr); library(tidyr); library(ggplot2); library(forecast)

out_dir <- "dashboard/plots"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
# Saves each plot twice: PNG for the report, .rds (ggplot object) for the dashboard
save_plot <- function(p, name, w = 9, h = 5.5) {
  base <- file.path(out_dir, paste0("thenershini_aids_", name))
  ggsave(paste0(base, ".png"), p, width = w, height = h, dpi = 300, bg = "white")
  saveRDS(p, paste0(base, ".rds"))
}

# Palette: categorical slots in fixed order, one blue ramp for magnitude
pal_cat   <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac")
pal_model <- c(naive = "#257de0", ets = "#f47230", spark_lm = "#00b894")
pal_seq   <- c("#cce3fd", "#84b9f3", "#338ced", "#2370cd", "#0e3d7e")

# Shared team theme: if Izzati's theme file exists it is used automatically.
# It is expected to define theme_std() and a named vector disease_colours.
if (file.exists("R/theme_std.R")) source("R/theme_std.R")
if (!exists("theme_std")) theme_std <- function() theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "#666666"),
        panel.grid.minor = element_blank())
aids_col <- if (exists("disease_colours") && "aids" %in% names(disease_colours)) disease_colours[["aids"]] else "#257de0"
theme_set(theme_std())

con <- dbConnect(SQLite(), "data/std.db")
aids     <- dbReadTable(con, "std_clean") %>% filter(disease == "aids")
national <- dbReadTable(con, "std_national") %>% filter(disease == "aids")
dbDisconnect(con)

# Five states with the highest mean AIDS incidence, 2017-2024
top5 <- aids %>% group_by(state) %>% summarise(m = mean(incidence)) %>%
  arrange(desc(m)) %>% slice_head(n = 5) %>% pull(state)
state_cols <- setNames(pal_cat, top5)

# ---- EDA 1: national cases and incidence --------------------------------
p_nat <- national %>%
  select(year, `Reported cases` = cases, `Incidence per 100,000` = incidence) %>%
  pivot_longer(-year) %>%
  ggplot(aes(year, value)) +
  geom_line(colour = aids_col, linewidth = 0.9) +
  geom_point(colour = aids_col, size = 2.5) +
  facet_wrap(~ name, scales = "free_y", ncol = 1) +
  scale_x_continuous(breaks = 2017:2024) +
  labs(title = "Malaysia's AIDS cases dipped in 2018 and 2021, then rebounded from 2022",
       subtitle = "National totals, 2017-2024 (incidence recomputed from DOSM population)",
       x = NULL, y = NULL)
save_plot(p_nat, "national", h = 6)

# ---- EDA 2: state trends, five highest-burden states highlighted ----------
others <- filter(aids, !state %in% top5)
hi     <- filter(aids, state %in% top5)
p_trend <- ggplot() +
  geom_line(data = others, aes(year, incidence, group = state), colour = "grey80", linewidth = 0.5) +
  geom_line(data = national, aes(year, incidence), colour = "#191919", linewidth = 0.8, linetype = "dashed") +
  geom_line(data = hi, aes(year, incidence, colour = state), linewidth = 1) +
  geom_text(data = filter(hi, year == 2024), aes(2024.1, incidence, label = state, colour = state),
            hjust = 0, size = 3.3, show.legend = FALSE) +
  scale_colour_manual(values = state_cols, name = "State") +
  scale_x_continuous(breaks = 2017:2024, expand = expansion(add = c(0.2, 1.6))) +
  labs(title = "AIDS incidence by state, 2017-2024",
       subtitle = "Five highest-burden states in colour; other states grey; dashed line = Malaysia",
       x = NULL, y = "Incidence per 100,000") +
  theme(legend.position = "bottom")
save_plot(p_trend, "trend")

# ---- EDA 3: state x year heatmap ----------------------------------------
state_order <- aids %>% group_by(state) %>% summarise(m = mean(incidence)) %>% arrange(m) %>% pull(state)
p_heat <- aids %>% mutate(state = factor(state, levels = state_order),
                         dark = incidence > quantile(incidence, 0.6)) %>%
  ggplot(aes(factor(year), state, fill = incidence)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", incidence),
                colour = dark), size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = "#191919", `TRUE` = "white")) +
  scale_fill_gradientn(colours = pal_seq, name = "Per 100,000") +
  labs(title = "AIDS incidence per 100,000 by state and year",
       subtitle = "States ordered by mean incidence, 2017-2024", x = NULL, y = NULL) +
  theme(panel.grid = element_blank())
save_plot(p_heat, "heatmap", h = 6.5)

# ---- Forecast -----------------------------------------------------------
run_forecast_local <- function(dis, test_years = 2023:2024) {
  d <- filter(aids, disease == dis)
  train <- filter(d, !year %in% test_years); test <- filter(d, year %in% test_years)
  h <- length(test_years)
  local <- lapply(split(train, train$state), function(s) {
    s <- arrange(s, year); y <- ts(s$incidence, start = min(s$year))
    ets_fc <- tryCatch(as.numeric(forecast(ets(y), h = h)$mean),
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

fc <- if (exists("sc") && exists("run_forecast")) run_forecast("aids", sc) else run_forecast_local("aids")
write.csv(fc$predictions, "data/processed/aids_predictions.csv", row.names = FALSE)

# ---- Forecast 1: predicted vs actual, five highest-burden states ----------
p_fc <- fc$predictions %>% filter(state %in% top5) %>%
  ggplot(aes(actual, predicted, colour = model, shape = state)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(size = 3, stroke = 1) +
  facet_wrap(~ year) +
  scale_colour_manual(values = pal_model, breaks = names(pal_model), name = "Model") +
  scale_x_continuous(limits = c(0, 13), breaks = seq(0, 12, 4)) +
  scale_y_continuous(limits = c(0, 13), breaks = seq(0, 12, 4)) +
  coord_equal() +
  theme(panel.spacing = unit(2, "lines")) +
  scale_shape_manual(values = c(16, 17, 15, 3, 7), name = "State") +
  labs(title = "Naive forecasts track the actual AIDS rates most closely",
       subtitle = "Five highest-burden states, 2023-2024 holdout; dashed line = perfect forecast",
       x = "Actual incidence per 100,000", y = "Predicted")
save_plot(p_fc, "forecast")

# ---- Forecast 2: actual vs forecast lines per top state --------------------
p_lines <- bind_rows(
    filter(aids, state %in% top5) %>% transmute(state, year, model = "actual", value = incidence),
    fc$predictions %>% filter(state %in% top5) %>% transmute(state, year, model, value = predicted)) %>%
  mutate(model = factor(model, levels = c("actual", "naive", "ets", "spark_lm"))) %>%
  ggplot(aes(year, value, colour = model)) +
  annotate("rect", xmin = 2022.5, xmax = 2024.5, ymin = -Inf, ymax = Inf, fill = "grey94") +
  geom_line(linewidth = 0.8) + geom_point(size = 1.8) +
  facet_wrap(~ state, scales = "free_y") +
  scale_colour_manual(values = c(actual = "#191919", pal_model), name = NULL) +
  scale_x_continuous(breaks = seq(2017, 2024, 2)) +
  labs(title = "AIDS forecasts against the actual series",
       subtitle = "Models trained on 2017-2022; shaded band = 2023-2024 holdout",
       x = NULL, y = "Incidence per 100,000") +
  theme(legend.position = "bottom")
save_plot(p_lines, "forecast_lines", h = 6)

print(fc$metrics)
