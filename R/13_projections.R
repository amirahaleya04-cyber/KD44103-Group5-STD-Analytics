# KD44103 Group 5 (Amirah)
# AI-assisted (Claude), 7 Dec 2026
#
# Run after R/02_preprocess.R:  source("R/13_projections.R")
# Complements R/03_run_forecast.R (which adds Spark MLlib regression):
# this script adds a drift model, selects the best model per disease, and
# projects 2025-2027 with 80% prediction intervals.
#
# Steps
#   1. Split    train 2017-2022, test 2023-2024 (by time, never random)
#   2. Train    naive, drift and ETS for every state and the national series
#   3. Evaluate RMSE / MAE on the test years; pick the best model per disease
#   4. Refit    the chosen model on all 8 years
#   5. Project  2025-2027 with 80% intervals; save tables and plots
suppressPackageStartupMessages({
library(DBI); library(RSQLite); library(dplyr); library(tidyr)
library(ggplot2); library(forecast)
})
source("R/theme_std.R")
con <- dbConnect(SQLite(), "data/std.db")
std <- dbReadTable(con, "std_clean")
nat <- dbReadTable(con, "std_national") %>% mutate(state = "Malaysia")
dbDisconnect(con)
# Chancroid is excluded: 111 of its 120 state rows are zero
series <- bind_rows(select(std, year, state, disease, incidence),
select(nat, year, state, disease, incidence)) %>%
filter(disease != "chancroid") %>%
arrange(disease, state, year)
models <- c("naive", "drift", "ets")
fit_model <- function(y, model, h, level = 80) {
tryCatch(switch(model,
naive = naive(y, h = h, level = level),
drift = rwf(y, drift = TRUE, h = h, level = level),
ets   = forecast(ets(y), h = h, level = level)),
error = function(e) naive(y, h = h, level = level))   # ETS can fail on short series
}
# ----------------------------------------------------------------------------
# 1-3. Split, train, evaluate
# ----------------------------------------------------------------------------
test_years <- 2023:2024
holdout <- series %>%
group_by(disease, state) %>%
group_modify(function(d, key) {
y_train <- ts(d$incidence[d$year < min(test_years)], start = min(d$year))
actual  <- d$incidence[d$year %in% test_years]
bind_rows(lapply(models, function(m) {
pred <- as.numeric(fit_model(y_train, m, h = length(test_years))$mean)
data.frame(model = m, year = test_years, actual = actual, predicted = pred)
}))
}) %>% ungroup()
# Select separately for the national series and the 15 state series:
# aggregation smooths out noise, so the best model can differ by level.
holdout <- mutate(holdout, level = ifelse(state == "Malaysia", "national", "state"))
metrics <- holdout %>%
group_by(level, disease, model) %>%
summarise(RMSE = round(sqrt(mean((actual - predicted)^2)), 2),
MAE  = round(mean(abs(actual - predicted)), 2),
.groups = "drop") %>%
arrange(level, disease, RMSE)
best <- metrics %>% group_by(level, disease) %>% slice_min(RMSE, n = 1, with_ties = FALSE) %>%
ungroup() %>% select(level, disease, best_model = model, best_RMSE = RMSE)
# National holdout accuracy of the chosen model, for the report
national_check <- holdout %>%
filter(level == "national") %>%
inner_join(filter(best, level == "national"), by = c("level", "disease", "model" = "best_model")) %>%
select(disease, model, year, actual, predicted) %>%
mutate(error_pct = round((predicted / actual - 1) * 100, 1))
# ----------------------------------------------------------------------------
# 4-5. Refit on 2017-2024 and project 2025-2027
# ----------------------------------------------------------------------------
proj <- series %>%
mutate(level = ifelse(state == "Malaysia", "national", "state")) %>%
inner_join(best, by = c("level", "disease")) %>%
group_by(disease, state, best_model) %>%
group_modify(function(d, key) {
f <- fit_model(ts(d$incidence, start = min(d$year)), key$best_model, h = 3)
data.frame(year = 2025:2027,
forecast = round(as.numeric(f$mean), 2),
lo80 = round(pmax(0, as.numeric(f$lower)), 2),
hi80 = round(as.numeric(f$upper), 2))
}) %>% ungroup()
dir.create("data/processed", showWarnings = FALSE)
write.csv(metrics,        "data/processed/projection_model_selection.csv", row.names = FALSE)
write.csv(national_check, "data/processed/projection_national_holdout.csv", row.names = FALSE)
write.csv(proj,           "data/processed/projections_2025_2027.csv",       row.names = FALSE)
# ----------------------------------------------------------------------------
# Plots
# ----------------------------------------------------------------------------
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
save_both <- function(p, name, w = 9, h = 5.5) {
ggsave(file.path("dashboard/plots", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
saveRDS(p, file.path("dashboard/plots", paste0(name, ".rds")))
}
disease_order <- c("syphilis", "gonorrhea", "hiv", "aids")
hist_nat <- filter(series, state == "Malaysia") %>% mutate(disease = factor(disease, levels = disease_order))
proj_nat <- filter(proj, state == "Malaysia") %>% mutate(disease = factor(disease, levels = disease_order))
# Join the projection to the last observed point so the lines connect
bridge <- hist_nat %>% filter(year == 2024) %>%
transmute(disease, year, forecast = incidence, lo80 = incidence, hi80 = incidence)
proj_line <- bind_rows(bridge, select(proj_nat, disease, year, forecast, lo80, hi80))
model_note <- filter(best, level == "national") %>% mutate(txt = paste0(disease_labels[disease], ": ", best_model)) %>%
pull(txt) %>% paste(collapse = "; ")
p_nat <- ggplot() +
geom_ribbon(data = proj_line, aes(year, ymin = lo80, ymax = hi80, fill = disease), alpha = 0.18) +
geom_line(data = hist_nat, aes(year, incidence, colour = disease), linewidth = 1) +
geom_line(data = proj_line, aes(year, forecast, colour = disease), linewidth = 1, linetype = "dashed") +
geom_vline(xintercept = 2024.5, colour = "grey60", linetype = "dotted") +
facet_wrap(~ disease, scales = "free_y", labeller = as_labeller(disease_labels)) +
scale_colour_disease(guide = "none") + scale_fill_disease(guide = "none") +
scale_x_continuous(breaks = seq(2017, 2027, 2)) +
labs(title = "Syphilis is projected to keep rising; the other STDs stay near 2024 levels",
subtitle = paste0("National incidence per 100,000; solid = observed, dashed = projection, band = 80% interval\n",
"Model chosen on the national 2023-24 holdout (", model_note, ")"),
x = NULL, y = "Incidence per 100,000") +
theme_std()
save_both(p_nat, "amirah_projection_national", 10, 6)
# State view for 2027: each panel sorted on its own; states whose whole 80% range
# sits above the national projection are coloured, all others grey
nat_2027 <- filter(proj, year == 2027, state == "Malaysia") %>%
transmute(disease = factor(disease, levels = disease_order), national = forecast)
proj_2027 <- filter(proj, year == 2027, state != "Malaysia") %>%
mutate(disease = factor(disease, levels = disease_order)) %>%
left_join(nat_2027, by = "disease") %>%
mutate(clearly_above = lo80 > national,
state_key = paste(state, disease, sep = "___"),
state_key = reorder(state_key, forecast))
p_state <- ggplot(proj_2027, aes(forecast, state_key)) +
geom_vline(data = nat_2027, aes(xintercept = national), linetype = "dashed", colour = "grey40") +
geom_errorbarh(aes(xmin = lo80, xmax = hi80, colour = ifelse(clearly_above, as.character(disease), "other")),
height = 0, linewidth = 0.9, alpha = 0.6) +
geom_point(aes(colour = ifelse(clearly_above, as.character(disease), "other")), size = 2.4) +
facet_wrap(~ disease, scales = "free", ncol = 2, labeller = as_labeller(disease_labels)) +
scale_y_discrete(labels = function(x) sub("___.*$", "", x)) +
scale_colour_manual(values = c(disease_colours, other = "grey70"), guide = "none") +
labs(title = "Sarawak and Kuala Lumpur are projected to remain the main STD hotspots in 2027",
subtitle = paste0("Dot = projected 2027 rate per 100,000 | line = 80% likely range | dashed = Malaysia\n",
"Coloured = whole range above the national rate; grey = not clearly different"),
x = "Projected incidence per 100,000 in 2027", y = NULL) +
theme_std() + theme(panel.grid.major.y = element_blank())
save_both(p_state, "amirah_projection_states_2027", 11, 9)
# ----------------------------------------------------------------------------
# Console summary
# ----------------------------------------------------------------------------
cat("\n== Holdout RMSE by model and level (2023-2024) ==\n"); print(as.data.frame(metrics), row.names = FALSE)
cat("\n== Chosen model per disease ==\n"); print(as.data.frame(best), row.names = FALSE)
cat("\n== Chosen model on the national series (holdout) ==\n"); print(as.data.frame(national_check), row.names = FALSE)
cat("\n== National projections 2025-2027 ==\n")
print(as.data.frame(filter(proj, state == "Malaysia") %>% select(-state)), row.names = FALSE)
