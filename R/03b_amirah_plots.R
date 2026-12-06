# 03b_amirah_plots.R - HIV trend, forecast and benchmark plots (Amirah)
# AI-assisted (Claude), 6 Dec 2026
library(DBI); library(dplyr); library(ggplot2); library(sparklyr)
source("R/theme_std.R"); source("R/03_run_forecast.R")
save_both <- function(p, name, w = 9, h = 5.5) {
  ggsave(file.path("dashboard/plots", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
  saveRDS(p, file.path("dashboard/plots", paste0(name, ".rds")))
}
con <- dbConnect(RSQLite::SQLite(), "data/std.db")
std <- dbReadTable(con, "std_clean"); nat <- dbReadTable(con, "std_national")
dbDisconnect(con)
focus <- c("W.P. Kuala Lumpur", "W.P. Labuan", "Selangor", "Pulau Pinang", "Sabah")
hiv <- filter(std, disease == "hiv"); hiv_nat <- filter(nat, disease == "hiv")
p1 <- ggplot() +
  geom_line(data = filter(hiv, !state %in% focus), aes(year, incidence, group = state), colour = "grey85") +
  geom_line(data = filter(hiv, state %in% focus), aes(year, incidence, colour = state), linewidth = 1) +
  geom_line(data = hiv_nat, aes(year, incidence), colour = disease_colours[["hiv"]], linetype = "dashed", linewidth = 1) +
  scale_colour_brewer(palette = "Dark2") + scale_x_continuous(breaks = 2017:2024) +
  labs(title = "Kuala Lumpur has the highest HIV rate, though it is falling",
       subtitle = "New HIV cases per 100,000 by state; dashed red line = national rate",
       x = NULL, y = "Incidence per 100,000", colour = NULL) + theme_std()
save_both(p1, "amirah_hiv_trend")
m <- read.csv("data/processed/forecast_metrics.csv")
p2 <- ggplot(m, aes(disease, RMSE, fill = model)) + geom_col(position = "dodge") +
  scale_fill_manual(values = model_colours, name = "Model") +
  scale_x_discrete(labels = disease_labels) +
  labs(title = "The naive baseline had the lowest forecast error for every disease",
       subtitle = "RMSE on 2023-2024 holdout, incidence per 100,000", x = NULL, y = "RMSE") + theme_std()
save_both(p2, "amirah_model_comparison", 8, 5)
sc <- spark_connect(master = "local")
pred <- filter(run_forecast("hiv", sc)$predictions, state %in% focus)
spark_disconnect(sc)
p3 <- ggplot(pred, aes(actual, predicted, colour = model, shape = state)) +
  geom_abline(linetype = "dashed", colour = "grey50") + geom_point(size = 2.8) + facet_wrap(~ year) +
  scale_colour_manual(values = model_colours, name = "Model") +
  labs(title = "Naive forecasts sit closest to the actual HIV rates",
       subtitle = "Five highest-burden states, 2023-2024 holdout; dashed line = perfect forecast",
       x = "Actual incidence per 100,000", y = "Predicted", shape = "State") + theme_std() +
  theme(legend.box = "vertical", legend.box.just = "left")
save_both(p3, "amirah_hiv_forecast", 9, 5.8)
b <- tidyr::pivot_longer(read.csv("data/processed/benchmark_results.csv"),
  c(r_seconds, spark_seconds), names_to = "engine", values_to = "seconds")
p4 <- ggplot(b, aes(rows / 1e6, seconds, colour = engine)) + geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = setNames(pair_colours, c("r_seconds", "spark_seconds")),
                      labels = c("R (dplyr)", "Spark (local)"), name = NULL) +
  labs(title = "R is faster at this size, but Spark runtime grows far more slowly",
       subtitle = "Read CSV + aggregate by state, sex and year", x = "Rows (millions)", y = "Seconds") + theme_std()
save_both(p4, "amirah_benchmark", 8, 5)
