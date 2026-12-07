# 02_preprocess.R - Data audit, cleaning, validation and feature engineering
# KD44103 Group 5 (Thenershini)
# AI-assisted (Claude), 7 Dec 2026
# Run after R/01_build_db.R, from the project root: source("R/02_preprocess.R")
# Stages: 1 Load, 2 Audit, 3 Clean, 4 Validate, 5 Features, 6 Save
suppressPackageStartupMessages({
library(DBI); library(RSQLite); library(dplyr); library(tidyr)
})
con <- dbConnect(SQLite(), "data/std.db")
# 1. LOAD
raw     <- dbReadTable(con, "raw_std")
raw_pop <- dbReadTable(con, "raw_population")
# 2. AUDIT - check the raw data before changing anything
key <- c("date", "state", "disease")
audit <- tibble::tribble(
~check,                                   ~value,
"Rows",                                   nrow(raw),
"Columns",                                ncol(raw),
"Missing cells",                          sum(is.na(raw)),
"Duplicate state-disease-year rows",      sum(duplicated(raw[key])),
"Negative case counts",                   sum(raw$cases < 0, na.rm = TRUE),
"Non-integer case counts",                sum(raw$cases != round(raw$cases), na.rm = TRUE),
"Distinct years",                         n_distinct(raw$date),
"Distinct states (incl. Malaysia total)", n_distinct(raw$state),
"Distinct diseases",                      n_distinct(raw$disease),
"Rows with zero cases",                   sum(raw$cases == 0),
"Zero-case rows that are chancroid",      sum(raw$cases == 0 & raw$disease == "chancroid")
)
completeness <- raw %>% count(state, name = "rows") %>% mutate(expected = 5 * 8)
national_check <- raw %>%
mutate(is_national = state == "Malaysia") %>%
group_by(date, disease, is_national) %>% summarise(cases = sum(cases), .groups = "drop") %>%
pivot_wider(names_from = is_national, values_from = cases, names_prefix = "nat_") %>%
summarise(mismatching_rows = sum(nat_TRUE != nat_FALSE))
audit <- bind_rows(audit,
tibble::tibble(check = c("States with incomplete panel", "National row != sum of states"),
value = c(sum(completeness$rows != completeness$expected),
national_check$mismatching_rows)))
cat("\n== 2. AUDIT (raw data) ==\n"); print(as.data.frame(audit), row.names = FALSE)
cat("Disease labels in raw data:", paste(sort(unique(raw$disease)), collapse = ", "), "\n")
# 3. CLEAN - one step per problem found in the audit
# 3a. Population: one total per state-year; DOSM is in thousands; Putrajaya merged into KL
pop_total <- raw_pop %>%
filter(sex == "both", age == "overall", ethnicity == "overall") %>%
mutate(year  = as.integer(substr(date, 1, 4)),
state = ifelse(state == "W.P. Putrajaya", "W.P. Kuala Lumpur", state)) %>%
group_by(state, year) %>%
summarise(population = sum(population) * 1000, .groups = "drop")
std_clean <- raw %>%
filter(state != "Malaysia") %>%                                  # 3b. national row = sum of states
mutate(year    = as.integer(substr(date, 1, 4)),                  # 3c. annual data: keep year
state   = trimws(state),                                   # 3d. trim text
disease = recode(trimws(disease), syphillis = "syphilis"), #     fix source spelling
cases   = as.integer(cases)) %>%                           # 3e. whole-number counts
rename(incidence_published = incidence) %>%                       # 3f. keep published rate,
left_join(pop_total, by = c("state", "year")) %>%                 #     recompute from one source
mutate(incidence = round(cases / population * 1e5, 2)) %>%
select(year, state, disease, cases, population, incidence, incidence_published)
# 4. VALIDATE - stop if any rule is broken
stopifnot(
"600 rows expected"                    = nrow(std_clean) == 600,
"no duplicate state-disease-year rows" = !any(duplicated(std_clean[c("state", "disease", "year")])),
"every state matched a population"     = !anyNA(std_clean$population),
"no negative cases"                    = all(std_clean$cases >= 0),
"5 diseases, correctly spelled"        = setequal(unique(std_clean$disease),
c("hiv", "aids", "syphilis", "gonorrhea", "chancroid")),
"years 2017-2024"                      = setequal(unique(std_clean$year), 2017:2024)
)
incidence_gap <- std_clean %>%
filter(cases >= 20) %>%
mutate(diff_pct = (incidence / incidence_published - 1) * 100) %>%
group_by(year) %>%
summarise(max_abs_diff_pct = round(max(abs(diff_pct)), 1),
mean_diff_pct    = round(mean(diff_pct), 1), .groups = "drop")
cat("\n== 4. VALIDATION passed ==\n")
print(as.data.frame(incidence_gap), row.names = FALSE)
# 5. FEATURES
east <- c("Sabah", "Sarawak", "W.P. Labuan")
std_national <- std_clean %>%
group_by(year, disease) %>%
summarise(cases = sum(cases), population = sum(population), .groups = "drop") %>%
mutate(incidence = round(cases / population * 1e5, 2))
std_clean <- std_clean %>%
mutate(region       = ifelse(state %in% east, "East Malaysia", "Peninsular"),
small_state  = population < 500000,
covid_period = case_when(year <= 2019 ~ "pre-COVID (2017-19)",
year <= 2021 ~ "COVID (2020-21)",
TRUE         ~ "post-COVID (2022-24)")) %>%
left_join(select(std_national, year, disease,
national_incidence = incidence, national_cases = cases),
by = c("year", "disease")) %>%
mutate(rate_ratio_national = round(incidence / national_incidence, 2),
share_of_national   = round(cases / national_cases * 100, 2)) %>%
arrange(state, disease, year) %>%
group_by(state, disease) %>%
mutate(yoy_change_pct = round((incidence / lag(incidence) - 1) * 100, 1),
yoy_change_pct = ifelse(is.finite(yoy_change_pct), yoy_change_pct, NA)) %>%
ungroup() %>%
select(-national_cases)
demo <- raw_pop %>%
filter(substr(date, 1, 4) == "2024", ethnicity == "overall") %>%
mutate(state = ifelse(state == "W.P. Putrajaya", "W.P. Kuala Lumpur", state)) %>%
group_by(state) %>%
summarise(
population_2024 = sum(population[sex == "both" & age == "overall"]) * 1000,
pct_aged_20_39  = round(sum(population[sex == "both" & age %in% c("20-24", "25-29", "30-34", "35-39")]) /
sum(population[sex == "both" & age == "overall"]) * 100, 1),
pct_male        = round(sum(population[sex == "male" & age == "overall"]) /
sum(population[sex == "both" & age == "overall"]) * 100, 1),
.groups = "drop")
rate_wide <- std_clean %>%
filter(disease != "chancroid") %>%
group_by(state, disease) %>%
summarise(avg = mean(incidence),
growth = incidence[year == 2024] / incidence[year == 2017], .groups = "drop") %>%
pivot_wider(names_from = disease, values_from = c(avg, growth), names_glue = "{disease}_{.value}")
aids_hiv <- std_clean %>%
filter(disease %in% c("hiv", "aids")) %>%
group_by(state) %>%
summarise(aids_per_hiv = round(sum(cases[disease == "aids"]) / sum(cases[disease == "hiv"]), 2),
total_notifications = sum(cases), .groups = "drop")
state_profile <- demo %>%
left_join(rate_wide, by = "state") %>%
left_join(aids_hiv, by = "state") %>%
mutate(region = ifelse(state %in% east, "East Malaysia", "Peninsular"),
across(where(is.double) & !c(population_2024, pct_aged_20_39, pct_male, aids_per_hiv), ~ round(.x, 2)))
# 6. SAVE
dbWriteTable(con, "std_clean",     std_clean,     overwrite = TRUE)
dbWriteTable(con, "std_national",  std_national,  overwrite = TRUE)
dbWriteTable(con, "state_profile", state_profile, overwrite = TRUE)
dbDisconnect(con)
dir.create("data/processed", showWarnings = FALSE)
write.csv(audit,         "data/processed/data_audit.csv",            row.names = FALSE)
write.csv(incidence_gap, "data/processed/incidence_gap_by_year.csv", row.names = FALSE)
write.csv(state_profile, "data/processed/state_profile.csv",         row.names = FALSE)
cat("\n== 6. SAVED ==\nstd_clean:", nrow(std_clean), "rows | state_profile:", nrow(state_profile), "rows\n")
