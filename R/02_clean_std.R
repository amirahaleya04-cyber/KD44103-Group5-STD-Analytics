# AI-assisted (Claude), Dec 2026
library(DBI); library(RSQLite); library(dplyr)
con <- dbConnect(SQLite(), "data/std.db")
std <- dbReadTable(con, "raw_std")
pop <- dbReadTable(con, "population_clean")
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
stopifnot(nrow(std_clean) == 600, !anyNA(std_clean$population))
national <- std_clean %>% group_by(year, disease) %>%
  summarise(cases = sum(cases), population = sum(population), .groups = "drop") %>%
  mutate(incidence = round(cases / population * 1e5, 2))
dbWriteTable(con, "std_clean", std_clean, overwrite = TRUE)
dbWriteTable(con, "std_national", national, overwrite = TRUE)
print(count(std_clean, disease))
print(summarise(std_clean, max_diff_pct = max(abs(incidence / incidence_published - 1) * 100, na.rm = TRUE)))
dbDisconnect(con)
