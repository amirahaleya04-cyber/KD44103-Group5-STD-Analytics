# Pipeline for gonorrhoea and chancroid

#Setup

library(tidyverse)   
library(skimr)       
library(broom)       

# AI-assisted (Claude), 5 Dec 2026
# DBI and RSQLite are used to read the SQL database that Amirah built.
library(DBI)
library(RSQLite)

# AI-assisted (Claude), 5 Dec 2026
# Load the group theme and disease colours (00_theme.R)
source("R/theme_std.R")

# AI-assisted (Claude), 5 Dec 2026
# Stop early with a clear message if the database does not exist yet.
if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")
}
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)


#Load data from SQL
# AI-assisted (Claude), 5 Dec 2026

con <- dbConnect(SQLite(), "data/std.db")
std_clean    <- dbReadTable(con, "std_clean")     |> as_tibble()
std_national <- dbReadTable(con, "std_national")  |> as_tibble()
dbDisconnect(con)

# SQLite stores TRUE/FALSE as 1/0, so change small_state back to logical
std_clean <- std_clean |> mutate(small_state = as.logical(small_state))

# Keep only my two diseases. The data uses the spelling "gonorrhea".
gono <- std_clean |> filter(disease == "gonorrhea")
chan <- std_clean |> filter(disease == "chancroid")

gono_nat <- std_national |> filter(disease == "gonorrhea") |> arrange(year)
chan_nat <- std_national |> filter(disease == "chancroid") |> arrange(year)

# Expect 15 states x 8 years = 120 rows per disease
stopifnot(nrow(gono) == 120, nrow(chan) == 120)
cat("Gonorrhoea rows:", nrow(gono), "| Chancroid rows:", nrow(chan), "\n")


# Inspect data

glimpse(gono)
head(gono)
summary(gono)
skim(gono)

# Data cleaning
#Missing values

colSums(is.na(gono))
colSums(is.na(chan))

# Zero values

cat("Chancroid rows with 0 cases:", sum(chan$cases == 0), "of", nrow(chan), "\n")
cat("Gonorrhoea rows with 0 cases:", sum(gono$cases == 0), "of", nrow(gono), "\n")

# recomputed incidence if its match the published incidence
gono |>
  summarise(max_diff = max(abs(incidence - incidence_published), na.rm = TRUE))

# find outliers using the IQR rule

q3          <- quantile(gono$incidence, 0.75)
iqr         <- IQR(gono$incidence)
upper_fence <- q3 + 1.5 * iqr

gono_outliers <- gono |>
  filter(incidence > upper_fence) |>
  arrange(desc(incidence)) |>
  select(year, state, cases, population, incidence, small_state)

cat("Upper fence:", round(upper_fence, 2), "| Outlier rows:", nrow(gono_outliers), "\n")
gono_outliers


# Wrangling and summary tables

# Gonorrhoea (2024), states (highest to lowest incidence)
gono_2024 <- gono |>
  filter(year == 2024) |>
  arrange(desc(incidence)) |>
  select(state, cases, population, incidence, small_state)
gono_2024

# Average incidence and total cases per state, (2017-2024)
gono_by_state <- gono |>
  group_by(state) |>
  summarise(
    total_cases   = sum(cases),
    avg_incidence = round(mean(incidence), 2),
    .groups = "drop"
  ) |>
  arrange(desc(avg_incidence))
gono_by_state

# Descriptive statistics, incidence per year (mean vs median)
gono_year_stats <- gono |>
  group_by(year) |>
  summarise(
    mean_inc   = round(mean(incidence), 2),
    median_inc = round(median(incidence), 2),
    sd_inc     = round(sd(incidence), 2),
    .groups = "drop"
  )
gono_year_stats

# Chancroid, national cases per year
chan_nat |> select(year, cases, incidence)


# Visualisation
# Simple plots only: one colour per disease (from theme_std.R)

gono_col <- disease_colours[["gonorrhea"]]
chan_col <- disease_colours[["chancroid"]]

# Plot 1: National gonorrhoea incidence over time (line + points)

p_gono_trend <- ggplot(gono_nat, aes(x = year, y = incidence)) +
  geom_line(colour = gono_col, linewidth = 1) +
  geom_point(colour = gono_col, size = 3) +
  scale_x_continuous(breaks = 2017:2024) +
  labs(
    title    = "Gonorrhoea Incidence in Malaysia (2017-2024)",
    subtitle = "National incidence per 100,000 population",
    x = "Year", y = "Incidence per 100,000",
    caption  = "Source: data.gov.my and DOSM population"
  ) +
  theme_std()
p_gono_trend

# Plot 2: Average gonorrhoea incidence by state, 2017-2024 (bar chart)
# AI-assisted (Claude), 6 Dec 2026
# One bar per state = mean of its 8 yearly incidence values, highest on top.
# Small states (population under 500,000) are grey: a few cases move their rate a lot.

gono_avg <- gono |>
  group_by(state) |>
  summarise(avg_incidence = mean(incidence),
            small_state   = first(small_state),
            .groups = "drop")

p_gono_state_avg <- ggplot(gono_avg,
                           aes(x = reorder(state, avg_incidence),
                               y = avg_incidence, fill = small_state)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.1f", avg_incidence)), hjust = -0.2, size = 3.3) +
  coord_flip() +
  scale_fill_manual(
    values = c("FALSE" = gono_col, "TRUE" = "grey60"),
    labels = c("FALSE" = "Normal state", "TRUE" = "Small population (<500,000)"),
    name   = NULL
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "Average Gonorrhoea Incidence by State, 2017 to 2024",
    subtitle = "Mean of the yearly incidence per 100,000",
    x = NULL, y = "Average incidence per 100,000"
  ) +
  theme_std()
p_gono_state_avg

# Plot 3: State x year heatmap (same style as the AIDS and syphilis heatmaps)
# AI-assisted (Claude), 6 Dec 2026
# Darker green = higher incidence. States are ordered by their average.

p_gono_heat <- gono |>
  mutate(state = factor(state, levels = gono_avg$state[order(gono_avg$avg_incidence)]),
         dark  = incidence > 0.6 * max(incidence)) |>
  ggplot(aes(x = factor(year), y = state, fill = incidence)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.1f", incidence), colour = dark),
            size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = c("FALSE" = "#191919", "TRUE" = "white")) +
  scale_fill_gradient(low = "#EAF0DA", high = "#3F5220", name = "Per 100,000") +
  labs(
    title    = "Gonorrhoea Incidence per 100,000 by State and Year",
    subtitle = "States ordered by average incidence; numbers are the incidence",
    x = NULL, y = NULL
  ) +
  theme_std() +
  theme(panel.grid = element_blank(), legend.position = "right")
p_gono_heat

# Plot 4: Chancroid national cases per year (bar chart with labels)

p_chan_bar <- ggplot(chan_nat, aes(x = factor(year), y = cases)) +
  geom_col(fill = chan_col, width = 0.6) +
  geom_text(aes(label = cases), vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Chancroid Cases in Malaysia, 2017 to 2024",
    subtitle = "Very few cases each year, so only counts are shown",
    x = "Year", y = "Cases"
  ) +
  theme_std()
p_chan_bar

# Plot 5: Chancroid total cases by state (bar chart with labels)
# AI-assisted (Claude), 6 Dec 2026

chan_state <- chan |>
  group_by(state) |>
  summarise(total_cases = sum(cases), .groups = "drop") |>
  arrange(desc(total_cases))

p_chan_state <- ggplot(chan_state,
                       aes(x = reorder(state, total_cases), y = total_cases)) +
  geom_col(fill = chan_col) +
  geom_text(aes(label = total_cases), hjust = -0.3) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Chancroid Cases by State, 2017 to 2024",
    subtitle = paste0(sum(chan_state$total_cases == 0), " of ", nrow(chan_state),
                      " states reported no case in eight years"),
    x = NULL, y = "Total cases"
  ) +
  theme_std()
p_chan_state


# Correlation and regression

# Correlation between population and cases

cor(gono$population, gono$cases)
cor.test(gono$population, gono$cases)

# Three simple models

model_pop      <- lm(cases ~ population, data = gono)
model_year     <- lm(incidence ~ year, data = gono)
model_pop_year <- lm(cases ~ population + year, data = gono)

summary(model_pop)
summary(model_year)
summary(model_pop_year)

# RMSE of each model, lower = better fit

rmse <- function(m) sqrt(mean(m$residuals^2))
cat("RMSE model_pop:", round(rmse(model_pop), 2), "\n")
cat("RMSE model_year:", round(rmse(model_year), 2), "\n")
cat("RMSE model_pop_year:", round(rmse(model_pop_year), 2), "\n")

# model_year predicts incidence, model_pop, model_pop_year predict cases,
# so later compare RMSE only between model_pop and model_pop_year.

# Side by side comparison using broom::glance()

comparison <- bind_rows(
  glance(model_pop)      |> mutate(Model = "cases ~ population"),
  glance(model_year)     |> mutate(Model = "incidence ~ year"),
  glance(model_pop_year) |> mutate(Model = "cases ~ population + year")
) |>
  select(Model, r.squared, adj.r.squared, sigma, AIC) |>
  mutate(across(where(is.numeric), ~ round(., 4)))
print(comparison)

# Save plots and tables
# AI-assisted (Claude), 5 Dec 2026
# save one plot as .rds for the dashboard and .png for the report.

save_plot <- function(p, name, width = 8, height = 5) {
  saveRDS(p, file.path("dashboard/plots", paste0("izzati_", name, ".rds")))
  ggsave(file.path("dashboard/plots", paste0("izzati_", name, ".png")),
         plot = p, width = width, height = height, dpi = 300)
}

save_plot(p_gono_trend,     "gono_trend")
save_plot(p_gono_state_avg, "gono_state_avg", height = 6)
save_plot(p_gono_heat,      "gono_heatmap",   height = 6.5)
save_plot(p_chan_bar,       "chancroid_bar")
save_plot(p_chan_state,     "chancroid_state", height = 6)

write_csv(gono_2024,     "data/processed/izzati_gono_2024.csv")
write_csv(gono_by_state, "data/processed/izzati_gono_by_state.csv")
write_csv(comparison,    "data/processed/izzati_gono_model_comparison.csv")

cat("Done. Plots saved in dashboard/plots/, tables in data/processed/\n")
