# AI-assisted (Claude, Anthropic), December 2026
library(DBI); library(RSQLite); library(dplyr); library(jsonlite); library(httr2)
# Ingest std_state from the data.gov.my Open API, store it in data/std.db,
# and check it matches data/raw/std_state.csv row for row.
# Run after R/01_build_db.R. Set API_JSON_FILE to re-parse a saved response offline.
api_url <- "https://api.data.gov.my/data-catalogue"
dir.create("data/raw/api", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

json_file <- Sys.getenv("API_JSON_FILE")
if (json_file == "") {
  resp <- request(api_url) %>%
    req_url_query(id = "std_state", meta = "true", limit = 10000) %>%
    req_user_agent("kd44103-std-pipeline") %>%
    req_retry(max_tries = 4, is_transient = function(r) resp_status(r) %in% c(429, 500, 503)) %>%
    req_error(is_error = function(r) FALSE) %>%
    req_perform()
  body <- resp_body_string(resp)
  if (resp_status(resp) != 200) stop("API returned HTTP ", resp_status(resp), ": ", substr(body, 1, 300))
  json_file <- file.path("data/raw/api", paste0("std_state_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".json"))
  writeLines(body, json_file, useBytes = TRUE)
  fetched_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
} else {
  body <- paste(readLines(json_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  fetched_at <- format(file.mtime(json_file), "%Y-%m-%dT%H:%M:%S%z")
}
cat("Raw JSON:", json_file, "\n")

parsed <- fromJSON(body, simplifyVector = TRUE)
if (!all(c("meta", "data") %in% names(parsed))) stop("Expected 'meta' and 'data' keys, got: ", paste(names(parsed), collapse = ", "))
api <- as.data.frame(parsed$data) %>%
  mutate(date = as.character(date), state = as.character(state), disease = as.character(disease),
         cases = as.integer(cases), incidence = as.numeric(incidence))
stopifnot(all(c("date", "state", "disease", "cases", "incidence") %in% names(api)), nrow(api) > 0)

# Metadata: flatten the nested meta object to key/value rows, plus our own provenance fields.
meta_flat <- unlist(parsed$meta)
api_metadata <- data.frame(key = names(meta_flat), value = as.character(meta_flat), stringsAsFactors = FALSE) %>%
  bind_rows(data.frame(key = c("source_url", "dataset_id", "fetched_at", "raw_json_file", "n_records", "md5"),
                       value = c(api_url, "std_state", fetched_at, json_file, nrow(api),
                                 unname(tools::md5sum(json_file))),
                       stringsAsFactors = FALSE))

con <- dbConnect(SQLite(), "data/std.db")
dbWriteTable(con, "raw_std_api", api, overwrite = TRUE)
dbWriteTable(con, "api_metadata", api_metadata, overwrite = TRUE)
dbDisconnect(con)

# Row-for-row validation against the CSV on key (date, state, disease).
csv <- read.csv("data/raw/std_state.csv", stringsAsFactors = FALSE) %>%
  mutate(date = as.character(date), cases = as.integer(cases), incidence = as.numeric(incidence))
keys <- c("date", "state", "disease")
stopifnot(!anyDuplicated(api[keys]), !anyDuplicated(csv[keys]))
only_api <- anti_join(api, csv, by = keys)
only_csv <- anti_join(csv, api, by = keys)
validation <- full_join(select(csv, all_of(keys), cases_csv = cases, incidence_csv = incidence) %>% mutate(in_csv = TRUE),
                        select(api, all_of(keys), cases_api = cases, incidence_api = incidence) %>% mutate(in_api = TRUE),
                        by = keys) %>%
  mutate(in_csv = coalesce(in_csv, FALSE), in_api = coalesce(in_api, FALSE),
         cases_match = coalesce(cases_csv == cases_api, is.na(cases_csv) & is.na(cases_api)),
         incidence_match = coalesce(abs(incidence_csv - incidence_api) < 1e-9, is.na(incidence_csv) & is.na(incidence_api)),
         status = case_when(!in_csv ~ "only_in_api", !in_api ~ "only_in_csv",
                            !cases_match ~ "cases_mismatch", !incidence_match ~ "incidence_mismatch",
                            TRUE ~ "match")) %>%
  arrange(status == "match", date, state, disease)
write.csv(validation, "data/processed/api_csv_validation.csv", row.names = FALSE)

print(c(api_rows = nrow(api), csv_rows = nrow(csv), only_in_api = nrow(only_api), only_in_csv = nrow(only_csv)))
print(count(validation, status))
if (all(validation$status == "match")) cat("PASS: API matches std_state.csv row for row.\n") else
  warning("API and CSV differ; see data/processed/api_csv_validation.csv")
