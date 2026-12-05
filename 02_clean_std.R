# AI-assisted (Claude, Anthropic), December 2026
# Clean the raw STD table and build state-level and national tables.
# Original cleaning logic by Amirah; wrapped into clean_std() with data checks.
#
# Usage:
#   Rscript R/02_clean_std.R            # run from the project root, same as before
#   source("R/02_clean_std.R"); out <- clean_std(con)   # reuse inside other scripts
library(DBI); library(RSQLite); library(dplyr)

# Stop with a clear message when a data check fails.
check_data <- function(ok, msg) {
  if (!isTRUE(ok)) stop("clean_std check failed: ", msg, call. = FALSE)
  invisible(TRUE)
}

# Shared checks for NAs, duplicate keys and negative counts.
check_table <- function(df, name, keys, no_na, non_negative) {
  missing_cols <- setdiff(c(keys, no_na, non_negative), names(df))
  check_data(length(missing_cols) == 0,
             sprintf("%s is missing columns: %s", name, paste(missing_cols, collapse = ", ")))
  na_counts <- colSums(is.na(df[no_na]))
  check_data(all(na_counts == 0),
             sprintf("%s has NAs in: %s", name,
                     paste(names(na_counts)[na_counts > 0], collapse = ", ")))
  n_dup <- sum(duplicated(df[keys]))
  check_data(n_dup == 0,
             sprintf("%s has %d duplicate rows on (%s)", name, n_dup, paste(keys, collapse = ", ")))
  for (col in non_negative) {
    n_neg <- sum(df[[col]] < 0, na.rm = TRUE)
    check_data(n_neg == 0, sprintf("%s has %d negative values in %s", name, n_neg, col))
  }
  invisible(TRUE)
}

# con: an open DBI connection to data/std.db (built by R/01_build_db.R).
# write: if TRUE, overwrite the std_clean and std_national tables.
# Returns list(std_clean, std_national) invisibly.
clean_std <- function(con, write = TRUE, verbose = TRUE) {
  std <- dbReadTable(con, "raw_std")
  pop <- dbReadTable(con, "population_clean")

  # Checks on the inputs
  check_table(std, "raw_std", keys = c("date", "state", "disease"),
              no_na = c("date", "state", "disease", "cases"), non_negative = "cases")
  check_table(pop, "population_clean", keys = c("state", "year"),
              no_na = c("state", "year", "population"), non_negative = "population")
  check_data(all(pop$population > 0), "population_clean has zero population values")

  std_clean <- std %>%
    filter(state != "Malaysia") %>%
    mutate(year = as.integer(substr(date, 1, 4)),
           disease = recode(disease, syphillis = "syphilis"),
           cases = as.integer(cases)) %>%
    rename(incidence_published = incidence) %>%
    left_join(pop, by = c("state", "year")) %>%
    mutate(incidence = round(cases / population * 1e5, 2),
           small_state = population < 500000) %>%
    select(year, state, disease, cases, population, incidence, incidence_published, small_state)

  # Checks on the cleaned state table
  check_data(nrow(std_clean) == 600,
             sprintf("std_clean should have 600 rows (15 states x 5 diseases x 8 years), got %d",
                     nrow(std_clean)))
  check_table(std_clean, "std_clean", keys = c("year", "state", "disease"),
              no_na = c("year", "state", "disease", "cases", "population", "incidence"),
              non_negative = c("cases", "population", "incidence"))

  national <- std_clean %>% group_by(year, disease) %>%
    summarise(cases = sum(cases), population = sum(population), .groups = "drop") %>%
    mutate(incidence = round(cases / population * 1e5, 2))

  # Checks on the national table
  check_table(national, "std_national", keys = c("year", "disease"),
              no_na = c("cases", "population", "incidence"),
              non_negative = c("cases", "population", "incidence"))
  check_data(sum(national$cases) == sum(std_clean$cases),
             "std_national case total does not match std_clean")

  if (write) {
    dbWriteTable(con, "std_clean", std_clean, overwrite = TRUE)
    dbWriteTable(con, "std_national", national, overwrite = TRUE)
  }
  if (verbose) {
    print(count(std_clean, disease))
    print(summarise(std_clean,
                    max_diff_pct = max(abs(incidence / incidence_published - 1) * 100, na.rm = TRUE)))
  }
  invisible(list(std_clean = std_clean, std_national = national))
}

# Run the full step when called with Rscript, but not when sourced.
if (sys.nframe() == 0) {
  con <- dbConnect(SQLite(), "data/std.db")
  clean_std(con)
  dbDisconnect(con)
}
