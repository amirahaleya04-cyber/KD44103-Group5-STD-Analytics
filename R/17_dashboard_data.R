# 17_dashboard_data.R - Loads and prepares every table the final dashboard needs
# AI-assisted (Claude), 16 Dec 2026
#
# Needs data/std.db (R/01_build_db.R, R/02_preprocess.R, R/11_news_sql.R)
# and the CSV files in data/processed/ from scripts 03 to 14.
#
# Usage (from the project root):  source("R/17_dashboard_data.R")
# From inside dashboard/, set root <- ".." first.
#
# Creates: std, nat, news, by_year, by_state, dis_tot, k_sel, clusters,
# fc_metrics, proj, proj_nat, sel, best_nat_model, mentions, mentions_year,
# word_counts and the summary numbers used in the dashboard text.

# Find the project root: works from the project folder, R/ or dashboard/
if (!exists("root")) {
  root <- if (file.exists("data/std.db")) "." else if (file.exists("../data/std.db")) ".." else "."
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(DBI)
  library(RSQLite)
  library(tidytext)
})
source(file.path(root, "R/theme_dashboard.R"))

db_path  <- file.path(root, "data/std.db")
proc_dir <- file.path(root, "data/processed")
if (!file.exists(db_path)) stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")

read_proc <- function(f) read_csv(file.path(proc_dir, f), show_col_types = FALSE)


# ---- 1. Data from the SQL database ----------------------------------------
con  <- dbConnect(SQLite(), db_path)
std  <- dbReadTable(con, "std_clean")    |> as_tibble()
nat  <- dbReadTable(con, "std_national") |> as_tibble()
news <- if ("news_clean" %in% dbListTables(con)) {
  dbReadTable(con, "news_clean") |> as_tibble()
} else {
  tibble(headline = character(), text = character(), year = integer())
}
dbDisconnect(con)

std <- std |> mutate(disease = factor(disease, levels = dis_order))
nat <- nat |> mutate(disease = factor(disease, levels = dis_order))


# ---- 2. Part 1: descriptive numbers ---------------------------------------
by_year <- nat |>
  group_by(year) |>
  summarise(cases = sum(cases), population = first(population), .groups = "drop") |>
  mutate(rate = cases / population * 1e5)

total_cases <- sum(nat$cases)
avg_year    <- total_cases / n_distinct(nat$year)
peak_year   <- by_year |> slice_max(cases, n = 1)
low_year    <- by_year |> slice_min(cases, n = 1)
cases_2017  <- by_year$cases[by_year$year == 2017]
cases_2024  <- by_year$cases[by_year$year == 2024]

by_state  <- std |> group_by(state) |> summarise(cases = sum(cases)) |> arrange(desc(cases))
top_state <- by_state[1, ]

state_dis <- std |>
  group_by(state, disease) |>
  summarise(cases = sum(cases), .groups = "drop")

dis_tot <- nat |>
  group_by(disease) |>
  summarise(total = sum(cases), avg = mean(cases), .groups = "drop")

nat_cases <- function(d, y) nat$cases[nat$disease == d & nat$year == y]
nat_inc   <- function(d, y) nat$incidence[nat$disease == d & nat$year == y]
dis_total <- function(d) dis_tot$total[dis_tot$disease == d]
dis_avg   <- function(d) dis_tot$avg[dis_tot$disease == d]


# ---- 3. Part 2: trends and state patterns ---------------------------------
# Percentage change in cases, 2017 vs 2024
chg <- nat |>
  filter(year %in% c(2017, 2024), disease != "chancroid") |>
  select(disease, year, cases) |>
  pivot_wider(names_from = year, values_from = cases, names_prefix = "y") |>
  mutate(change = 100 * (y2024 - y2017) / y2017)

# Cases as an index, 2017 = 100
idx <- nat |>
  filter(disease != "chancroid") |>
  group_by(disease) |>
  mutate(index = 100 * cases / cases[year == 2017]) |>
  ungroup()

# Average incidence by state and disease (heatmap)
st_avg <- std |>
  filter(disease != "chancroid") |>
  group_by(state, disease) |>
  summarise(rate = mean(incidence), .groups = "drop") |>
  group_by(state) |> mutate(total = sum(rate)) |> ungroup() |>
  mutate(state = fct_reorder(state, total))

# Combined incidence by state, 2017 vs 2024
st_yr <- std |>
  filter(year %in% c(2017, 2024)) |>
  group_by(state, year) |>
  summarise(rate = sum(cases) / first(population) * 1e5, .groups = "drop") |>
  pivot_wider(names_from = year, values_from = rate, names_prefix = "y") |>
  mutate(state = fct_reorder(state, y2024))

up_states <- sum(st_yr$y2024 > st_yr$y2017)
top_2024  <- st_yr |> arrange(desc(y2024)) |> slice_head(n = 3)


# ---- 4. Part 2: K-means clustering ----------------------------------------
k_sel      <- read_proc("delia_cluster_k_selection.csv")
clusters   <- read_proc("delia_cluster_assignments.csv") |> mutate(cluster = as.character(cluster))
best_k_sil <- k_sel |> filter(!is.na(avg_silhouette)) |> slice_max(avg_silhouette, n = 1)
cluster1_states <- clusters |> filter(cluster == "1") |> pull(state)

# PCA on the same features as R/09_run_kmeans.R:
# log mean incidence and yearly slope for each disease
feats <- std |>
  group_by(state, disease) |>
  summarise(level = log1p(mean(incidence)),
            trend = unname(coef(lm(incidence ~ year))[2]), .groups = "drop") |>
  pivot_wider(names_from = disease, values_from = c(level, trend))
X <- as.data.frame(feats[, -1]); rownames(X) <- feats$state
X <- X[, vapply(X, function(v) sd(v) > 1e-12, logical(1))]   # drop zero-variance features
pca    <- prcomp(scale(X))
var_pc <- round(100 * summary(pca)$importance[2, 1:2], 1)

pca_df <- tibble(state = rownames(pca$x), PC1 = pca$x[, 1], PC2 = pca$x[, 2]) |>
  left_join(clusters, by = "state")

# Average incidence per disease in each cluster
prof <- std |>
  filter(disease != "chancroid") |>
  left_join(clusters, by = "state") |>
  group_by(cluster, disease) |>
  summarise(rate = mean(incidence), .groups = "drop") |>
  mutate(cluster = paste("Cluster", cluster))


# ---- 5. Part 2: forecasting and model evaluation --------------------------
fc_metrics <- read_proc("forecast_metrics.csv")         # state holdout: naive, ETS, Spark
proj       <- read_proc("projections_2025_2027.csv")    # 2025-2027 projections
sel        <- read_proc("projection_model_selection.csv")

best_state_model <- fc_metrics |> group_by(disease) |> slice_min(RMSE, n = 1) |> ungroup()
best_nat_model   <- sel |>
  filter(level == "national") |>
  group_by(disease) |>
  slice_min(RMSE, n = 1, with_ties = FALSE) |>
  ungroup()

proj_nat <- proj |> filter(state == "Malaysia")
pn <- function(d, y) proj_nat$forecast[proj_nat$disease == d & proj_nat$year == y]

syph <- fc_metrics |> filter(disease == "syphilis")


# ---- 5b. Data and pipeline page ---------------------------------------------
# R vs Spark run time (R/04_benchmark.R)
benchmark <- read_proc("benchmark_results.csv")
bench_small <- benchmark |> slice_min(rows, n = 1)
bench_big   <- benchmark |> slice_max(rows, n = 1)
r_growth     <- bench_big$r_seconds / bench_small$r_seconds
spark_growth <- bench_big$spark_seconds / bench_small$spark_seconds
size_growth  <- bench_big$rows / bench_small$rows

# JSON API against CSV check (01b_ingest_api.R)
api_check <- if (file.exists(file.path(proc_dir, "api_csv_validation.csv"))) {
  read_proc("api_csv_validation.csv")
} else {
  tibble(status = character())
}
api_rows    <- nrow(api_check)
api_matched <- sum(api_check$status == "match")

# Row counts for the three kinds of data
con <- dbConnect(SQLite(), db_path)
n_raw_std <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM raw_std")$n
n_raw_pop <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM raw_population")$n
n_api     <- if ("raw_std_api" %in% dbListTables(con)) dbGetQuery(con, "SELECT COUNT(*) AS n FROM raw_std_api")$n else NA
n_sources <- if ("news_clean" %in% dbListTables(con)) dbGetQuery(con, "SELECT COUNT(DISTINCT source) AS n FROM news_clean")$n else NA
dbDisconnect(con)


# ---- 5c. Extra results used in the group presentation --------------------
# Published vs recomputed incidence, share of rows that match (R/07_population_check.R)
inc_by_disease <- read_proc("delia_incidence_check_by_disease.csv")
inc_mismatch   <- read_proc("delia_incidence_mismatches.csv")
rows_per_cell  <- inc_by_disease$n_rows[1] / n_distinct(nat$year)   # states incl. Malaysia
inc_match <- expand_grid(year = sort(unique(nat$year)), disease = dis_order) |>
  left_join(inc_mismatch |> count(year, disease, name = "n_bad"), by = c("year", "disease")) |>
  mutate(n_bad = replace_na(n_bad, 0),
         pct_match = 100 * (rows_per_cell - n_bad) / rows_per_cell,
         disease = factor(disease, levels = dis_order))
inc_check_year <- read_proc("delia_incidence_check_by_year.csv")
max_gap_pct <- round(100 * max(inc_mismatch$rel_diff, na.rm = TRUE))

# East Malaysia vs Peninsular rate (R/12_insights.R)
region_rate <- read_proc("insight_region_rate.csv")
reg_gap <- region_rate |>
  pivot_wider(names_from = region, values_from = rate) |>
  mutate(gap = round(100 * (`East Malaysia` / Peninsular - 1)))
gap_2017 <- reg_gap$gap[reg_gap$year == 2017]
gap_2024 <- reg_gap$gap[reg_gap$year == 2024]

# COVID-19 change against 2019 (R/12_insights.R)
covid <- read_proc("insight_covid_impact.csv") |>
  mutate(disease = factor(disease, levels = dis_order))
cov_val <- function(d, col) round(covid[[col]][covid$disease == d])

# Growth in rate, 2024 vs 2017, by state and disease (R/12_insights.R)
growth <- read_proc("insight_growth_by_state.csv") |>
  mutate(disease = factor(disease, levels = c("syphilis", "gonorrhea", "hiv", "aids")))
top_growth <- growth |> filter(reliable) |> slice_max(growth_x, n = 1)

# All forecasting methods, holdout and rolling-origin tests (R/14_model_performance.R)
perf <- read_proc("model_performance.csv") |>
  mutate(disease = factor(disease, levels = c("syphilis", "gonorrhea", "hiv", "aids")))
perf_wins <- perf |>
  filter(evaluation == "Holdout 2023-24", rank == 1) |>
  count(model_label, name = "wins") |>
  arrange(desc(wins))
n_tests <- perf |> filter(evaluation == "Holdout 2023-24") |> distinct(level, disease) |> nrow()
perf_best <- function(lvl, d) {
  perf$model_label[perf$evaluation == "Holdout 2023-24" & perf$level == lvl &
                     perf$disease == d & perf$rank == 1][1]
}

# HIV and syphilis link across states (R/12_insights.R)
dis_cor <- read_proc("insight_disease_correlation.csv")
r_hiv_syph <- dis_cor$hiv[dis_cor[[1]] == "syphilis"]


# ---- 6. Part 3: news text mining ------------------------------------------
disease_patterns <- c(
  hiv       = "\\bhiv\\b",
  aids      = "\\baids\\b",
  syphilis  = "syphilis|sifilis",
  gonorrhea = "gonorrh?oea|gonorrhea|gonorea|gonore",
  chancroid = "chancroid"
)

news <- news |>
  mutate(full_text = str_squish(paste(headline, replace_na(text, ""))),
         text_lc   = str_to_lower(full_text))
n_items    <- nrow(news)
items_year <- news |> count(year)

# Number of news items that mention each disease
mentions <- tibble(
  disease = factor(names(disease_patterns), levels = dis_order),
  n = map_int(disease_patterns, ~ sum(str_detect(news$text_lc, .x)))
) |>
  mutate(pct = round(100 * n / max(n_items, 1)))

mentions_year <- map_dfr(names(disease_patterns), function(d) {
  news |>
    group_by(year) |>
    summarise(n = sum(str_detect(text_lc, disease_patterns[[d]])), .groups = "drop") |>
    mutate(disease = d)
}) |>
  mutate(disease = factor(disease, levels = dis_order))

# Share of each year's news items that mention each disease
mentions_year <- mentions_year |>
  left_join(items_year |> rename(n_items_year = n), by = "year") |>
  mutate(pct = 100 * n / n_items_year)

ment_n   <- function(d) mentions$n[mentions$disease == d]
ment_pct <- function(d) mentions$pct[mentions$disease == d]
n_syph_gono <- sum(str_detect(news$text_lc,
                              paste(disease_patterns[c("syphilis", "gonorrhea")], collapse = "|")))
share_gs <- round(100 * sum(dis_tot$total[dis_tot$disease %in% c("gonorrhea", "syphilis")]) / total_cases)

# Share of cases against share of news mentions
cov_df <- bind_rows(
  dis_tot  |> transmute(disease, share = 100 * total / sum(total), measure = "Share of reported cases"),
  mentions |> transmute(disease, share = 100 * n / sum(n),         measure = "Share of news mentions")
)

# Stop words: same list as R/10_text_mining.R
custom_stop <- tibble(word = c(
  "yang", "dan", "di", "ke", "dari", "daripada", "untuk", "pada", "dengan",
  "ini", "itu", "dalam", "oleh", "akan", "atau", "ada", "juga", "telah",
  "sudah", "masih", "lebih", "kini", "kerana", "bagi", "para", "adalah",
  "mereka", "kita", "kami", "saya", "beliau", "serta", "antara", "boleh",
  "perlu", "hanya", "sebanyak", "seramai", "namun", "tersebut", "sebagai",
  "selepas", "sebelum", "kepada", "mengikut", "menurut", "bahawa",
  "kata", "katanya", "berkata", "jelas", "turut", "tahun", "bulan", "hari",
  "tidak", "baharu", "bukan", "kuala", "mengenai", "anda", "baru", "home",
  "demikian", "ilaj", "disambut",
  "kes", "pihak", "negara", "negeri", "kementerian", "kesihatan", "jabatan",
  "menteri", "pengarah", "dilaporkan", "direkodkan", "mencatatkan",
  "malaysia", "malaysian", "malaysians", "says", "say", "said", "new",
  "cases", "case", "ministry", "health", "state", "year", "years", "reported"
))

word_counts <- news |>
  mutate(id = row_number()) |>
  unnest_tokens(word, full_text) |>
  filter(!str_detect(word, "^[0-9]+$"), nchar(word) > 2) |>
  anti_join(stop_words,  by = "word") |>
  anti_join(custom_stop, by = "word") |>
  count(word, sort = TRUE)

top_words <- word_counts |> slice_head(n = 15)

# cat("Dashboard data ready:", nrow(std), "state rows,", n_items, "news items\n")