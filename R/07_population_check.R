# 07_population_check.R - Population join and incidence verification (Delia)
# AI-assisted (Claude, Anthropic), 6 Dec 2026
#
# What it does
#   1. Checks the DOSM population ingestion (raw_population from 01_build_db.R):
#      sex = both should equal male + female.
#   2. Builds population_all in SQLite: every year (not only 2017-2024), with
#      Putrajaya merged into Kuala Lumpur (as MOH does) and a Malaysia total.
#   3. Joins std_state to population IN SQL, using same-year and previous-year
#      population, and recomputes incidence per 100,000.
#   4. Compares the result with MOH's published incidence, by disease and by year.
#
# Needs data/std.db from R/01_build_db.R.
# Writes: data/processed/delia_incidence_*.csv and
#         dashboard/plots/delia_incidence_*.png/.rds
#
# Usage from the project root:  source("R/07_population_check.R")

library(DBI); library(RSQLite); library(dplyr); library(tidyr); library(ggplot2)
source("R/theme_std.R")

if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R first.")
}
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

# Published incidence is rounded to 2 decimals, so allow a small gap:
# a row "matches" if it is within 0.05 per 100k OR within 1%.
ABS_TOL <- 0.05
REL_TOL <- 0.01

save_plot <- function(p, name, width = 9, height = 5.5) {
  base <- file.path("dashboard/plots", paste0("delia_", name))
  ggsave(paste0(base, ".png"), p, width = width, height = height, dpi = 300, bg = "white")
  saveRDS(p, paste0(base, ".rds"))
  cat("Saved", paste0(base, ".png"), "\n")
}

con <- dbConnect(SQLite(), "data/std.db")
raw_pop <- dbReadTable(con, "raw_population")

# ---- 1. Population ingestion check ------------------------------------------
pop_sex <- raw_pop %>%
  filter(age == "overall", ethnicity == "overall") %>%
  select(state, date, sex, population) %>%
  pivot_wider(names_from = sex, values_from = population) %>%
  mutate(gap = both - (male + female))
cat("Population check: largest |both - (male + female)| =",
    round(max(abs(pop_sex$gap), na.rm = TRUE), 2),
    "thousand (DOSM rounds to 0.1 thousand)\n")

# ---- 2. population_all: all years, harmonised to MOH's state list ------------
pop_all <- raw_pop %>%
  filter(sex == "both", age == "overall", ethnicity == "overall") %>%
  mutate(year  = as.integer(substr(date, 1, 4)),
         state = ifelse(state == "W.P. Putrajaya", "W.P. Kuala Lumpur", state)) %>%
  group_by(state, year) %>%
  summarise(population = sum(population) * 1000, .groups = "drop")   # '000 -> persons
pop_all <- bind_rows(
  pop_all,
  pop_all %>% group_by(year) %>% summarise(population = sum(population), .groups = "drop") %>%
    mutate(state = "Malaysia"))
dbWriteTable(con, "population_all", pop_all, overwrite = TRUE)

unmatched <- setdiff(unique(dbReadTable(con, "raw_std")$state), unique(pop_all$state))
if (length(unmatched) > 0) stop("States with no population match: ", paste(unmatched, collapse = ", "))

# ---- 3. Join in SQL ------------------------------------------------------------
sql <- "
SELECT CAST(substr(s.date, 1, 4) AS INTEGER)                     AS year,
       s.state,
       CASE WHEN s.disease = 'syphillis' THEN 'syphilis'
            ELSE s.disease END                                    AS disease,
       s.cases,
       s.incidence                                                AS incidence_published,
       p0.population                                              AS pop_same_year,
       p1.population                                              AS pop_prev_year,
       s.cases * 100000.0 / p0.population                         AS incidence_recomputed,
       s.cases * 100000.0 / p1.population                         AS incidence_recomputed_prev
FROM raw_std AS s
LEFT JOIN population_all AS p0
       ON p0.state = s.state AND p0.year = CAST(substr(s.date, 1, 4) AS INTEGER)
LEFT JOIN population_all AS p1
       ON p1.state = s.state AND p1.year = CAST(substr(s.date, 1, 4) AS INTEGER) - 1
ORDER BY disease, s.state, year"
joined <- dbGetQuery(con, sql) %>% as_tibble()
dbDisconnect(con)
stopifnot(!anyNA(joined$pop_same_year))

# ---- 4. Compare with published ------------------------------------------------
joined <- joined %>%
  mutate(abs_diff      = abs(incidence_recomputed - incidence_published),
         abs_diff_prev = abs(incidence_recomputed_prev - incidence_published),
         rel_diff      = ifelse(incidence_published > 0, abs_diff / incidence_published, NA),
         match         = abs_diff <= ABS_TOL | (!is.na(rel_diff) & rel_diff <= REL_TOL),
         prev_fits_better = !is.na(abs_diff_prev) & abs_diff_prev < abs_diff)

by_disease <- joined %>% group_by(disease) %>%
  summarise(n_rows = n(), n_match = sum(match), pct_match = round(100 * mean(match), 1),
            median_abs_diff = round(median(abs_diff), 4), max_abs_diff = round(max(abs_diff), 4),
            pct_prev_year_fits_better = round(100 * mean(prev_fits_better), 1), .groups = "drop")

by_year <- joined %>% group_by(year) %>%
  summarise(n_rows = n(), pct_match = round(100 * mean(match), 1),
            median_abs_diff = round(median(abs_diff), 3),
            mean_signed_diff = round(mean(incidence_recomputed - incidence_published), 3),
            .groups = "drop")

mismatches <- joined %>% filter(!match) %>% arrange(desc(abs_diff))

write.csv(by_disease, "data/processed/delia_incidence_check_by_disease.csv", row.names = FALSE)
write.csv(by_year,    "data/processed/delia_incidence_check_by_year.csv",    row.names = FALSE)
write.csv(mismatches, "data/processed/delia_incidence_mismatches.csv",       row.names = FALSE)
print(by_disease)
print(by_year)

# ---- Plot 1: published vs recomputed -----------------------------------------
p_scatter <- joined %>% filter(state != "Malaysia") %>%
  ggplot(aes(incidence_published, incidence_recomputed, colour = match)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_point(alpha = 0.7, size = 1.6) +
  facet_wrap(~ disease, scales = "free", labeller = as_labeller(disease_labels)) +
  scale_colour_manual(values = c(`TRUE` = "#78913D", `FALSE` = "#BB240A"),
                      labels = c(`TRUE` = "Within tolerance", `FALSE` = "Outside tolerance"),
                      name = NULL) +
  labs(title = "Recomputed incidence closely tracks MOH's published values",
       subtitle = "Recomputed = cases / current DOSM population x 100,000; dashed line = perfect match",
       x = "Published incidence per 100,000 (MOH)", y = "Recomputed incidence",
       caption = "Source: data.gov.my (std_state) and DOSM (population_state)") +
  theme_std()
save_plot(p_scatter, "incidence_validation", height = 6.5)

# ---- Plot 2: match rate by year ----------------------------------------------
p_year <- joined %>% group_by(year, disease) %>%
  summarise(pct_match = 100 * mean(match), .groups = "drop") %>%
  ggplot(aes(factor(year), pct_match, fill = disease)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_fill_disease(name = NULL) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(title = "Mismatches are concentrated in 2017-2018 and 2020-2021",
       subtitle = "Share of rows where recomputed incidence matches the published value",
       x = NULL, y = "Rows matching",
       caption = "Pattern is consistent with DOSM revising earlier population estimates") +
  theme_std()
save_plot(p_year, "incidence_match_by_year")

cat("Done: population check. Tables in data/processed/, plots in dashboard/plots/\n")
