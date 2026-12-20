# 16_overview_analysis.R
# AI-assisted (Claude), 16 Dec 2026
# National and state-level overview statistics for all five STDs, 2017-2024.
# Run from the project root AFTER R/01_build_db.R and R/02_preprocess.R.
# Outputs are saved to data/processed/ and dashboard/plots/.

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
})

source("R/theme_std.R")

if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")
}

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("dashboard/plots", recursive = TRUE, showWarnings = FALSE)

con <- dbConnect(SQLite(), "data/std.db")
std_clean <- dbReadTable(con, "std_clean")
std_national <- dbReadTable(con, "std_national")
dbDisconnect(con)

# 1. National disease summary: total cases, average and SD across annual values.
disease_summary <- std_national %>%
  group_by(disease) %>%
  summarise(
    total_reported_cases = sum(cases, na.rm = TRUE),
    average_annual_cases = mean(cases, na.rm = TRUE),
    sd_annual_cases = sd(cases, na.rm = TRUE),
    average_annual_incidence = mean(incidence, na.rm = TRUE),
    sd_annual_incidence = sd(incidence, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_reported_cases))

# 2. National yearly totals and year-on-year differences.
yearly_totals <- std_national %>%
  group_by(year) %>%
  summarise(
    total_reported_cases = sum(cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year) %>%
  mutate(
    difference_from_previous_year = total_reported_cases - lag(total_reported_cases),
    percentage_change = 100 * (total_reported_cases / lag(total_reported_cases) - 1)
  )

# 3. State-year totals across all five diseases.
# These are reported case notifications, not unique people.
state_year_totals <- std_clean %>%
  group_by(state, year) %>%
  summarise(
    total_reported_cases = sum(cases, na.rm = TRUE),
    .groups = "drop"
  )

state_summary <- state_year_totals %>%
  group_by(state) %>%
  summarise(
    total_reported_cases_2017_2024 = sum(total_reported_cases, na.rm = TRUE),
    average_annual_reported_cases = mean(total_reported_cases, na.rm = TRUE),
    sd_annual_reported_cases = sd(total_reported_cases, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_reported_cases_2017_2024))

# 4. State x disease total cases for a more detailed comparison table.
state_disease_totals <- std_clean %>%
  group_by(state, disease) %>%
  summarise(
    total_reported_cases_2017_2024 = sum(cases, na.rm = TRUE),
    average_annual_incidence = mean(incidence, na.rm = TRUE),
    sd_annual_incidence = sd(incidence, na.rm = TRUE),
    .groups = "drop"
  )

write.csv(disease_summary,
          "data/processed/overview_disease_summary.csv", row.names = FALSE)
write.csv(yearly_totals,
          "data/processed/overview_yearly_totals.csv", row.names = FALSE)
write.csv(state_summary,
          "data/processed/overview_state_summary.csv", row.names = FALSE)
write.csv(state_disease_totals,
          "data/processed/overview_state_disease_totals.csv", row.names = FALSE)

# Plot A: total reported cases by disease.
p_disease <- disease_summary %>%
  mutate(disease = factor(disease, levels = disease)) %>%
  ggplot(aes(x = reorder(disease, total_reported_cases),
             y = total_reported_cases, fill = disease)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = comma(total_reported_cases)),
            hjust = -0.12, size = 3.4) +
  coord_flip() +
  scale_fill_disease() +
  scale_y_continuous(labels = comma,
                     expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Total reported STD cases by disease, 2017-2024",
    x = NULL, y = "Reported cases"
  ) +
  theme_std()

ggsave("dashboard/plots/overview_disease_total_cases.png",
       p_disease, width = 9, height = 5.5, dpi = 300, bg = "white")
saveRDS(p_disease, "dashboard/plots/overview_disease_total_cases.rds")

# Plot B: national yearly total reported cases.
p_year <- ggplot(yearly_totals,
                 aes(x = year, y = total_reported_cases)) +
  geom_line(colour = "#5C1F2E", linewidth = 1) +
  geom_point(colour = "#5C1F2E", size = 2.8) +
  scale_x_continuous(breaks = 2017:2024) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Total reported STD cases by year",
    subtitle = "Combined reported cases across the five diseases",
    x = NULL, y = "Reported cases"
  ) +
  theme_std()

ggsave("dashboard/plots/overview_yearly_total_cases.png",
       p_year, width = 9, height = 5.5, dpi = 300, bg = "white")
saveRDS(p_year, "dashboard/plots/overview_yearly_total_cases.rds")

# Plot C: year-on-year difference in reported case notifications.
p_change <- yearly_totals %>%
  filter(!is.na(difference_from_previous_year)) %>%
  ggplot(aes(x = year, y = difference_from_previous_year,
             fill = difference_from_previous_year > 0)) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = 0, colour = "grey35") +
  scale_fill_manual(values = c(`FALSE` = "#7A93AC", `TRUE` = "#5C1F2E"),
                    guide = "none") +
  scale_x_continuous(breaks = 2018:2024) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Year-on-year difference in reported STD cases",
    x = NULL, y = "Change in reported cases"
  ) +
  theme_std()

ggsave("dashboard/plots/overview_yearly_case_change.png",
       p_change, width = 9, height = 5.5, dpi = 300, bg = "white")
saveRDS(p_change, "dashboard/plots/overview_yearly_case_change.rds")

# Plot D: total reported cases by state across all five diseases.
p_state <- state_summary %>%
  ggplot(aes(x = reorder(state, total_reported_cases_2017_2024),
             y = total_reported_cases_2017_2024)) +
  geom_col(fill = "#5C1F2E") +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Total reported STD cases by state, 2017-2024",
    x = NULL, y = "Reported cases"
  ) +
  theme_std()

ggsave("dashboard/plots/overview_state_total_cases.png",
       p_state, width = 9, height = 6.5, dpi = 300, bg = "white")
saveRDS(p_state, "dashboard/plots/overview_state_total_cases.rds")

# Plot E: variation in annual total case notifications by state.
p_state_sd <- state_summary %>%
  ggplot(aes(x = reorder(state, sd_annual_reported_cases),
             y = sd_annual_reported_cases)) +
  geom_col(fill = "#7A93AC") +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Variation in annual reported STD cases by state",
    subtitle = "Standard deviation of each state's yearly combined case totals",
    x = NULL, y = "Standard deviation of reported cases"
  ) +
  theme_std()

ggsave("dashboard/plots/overview_state_case_sd.png",
       p_state_sd, width = 9, height = 6.5, dpi = 300, bg = "white")
saveRDS(p_state_sd, "dashboard/plots/overview_state_case_sd.rds")

cat("Overview analysis completed.\n")
cat("Note: reported case counts are notifications/cases, not necessarily unique individuals.\n")
cat("A true count of people not infected cannot be calculated from these datasets.\n")
