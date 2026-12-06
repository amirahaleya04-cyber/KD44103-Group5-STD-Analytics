# AI-assisted (Claude), Dec 2026
library(DBI); library(RSQLite); library(dplyr)
std <- read.csv("data/raw/std_state.csv")
pop <- read.csv("data/raw/population_state.csv")
print(c(std_rows = nrow(std), pop_rows = nrow(pop)))
con <- dbConnect(SQLite(), "data/std.db")
dbWriteTable(con, "raw_std", std, overwrite = TRUE)
dbWriteTable(con, "raw_population", pop, overwrite = TRUE)
pop_clean <- pop %>%
  filter(sex == "both", age == "overall", ethnicity == "overall") %>%
  mutate(year = as.integer(substr(date, 1, 4)), population = population * 1000,
         state = ifelse(state == "W.P. Putrajaya", "W.P. Kuala Lumpur", state)) %>%
  filter(year >= 2017, year <= 2024) %>%
  group_by(state, year) %>% summarise(population = sum(population), .groups = "drop")
dbWriteTable(con, "population_clean", pop_clean, overwrite = TRUE)
std_states <- setdiff(unique(std$state), "Malaysia")
print(list(n_states = length(std_states), no_pop_match = setdiff(std_states, pop_clean$state), not_in_std = setdiff(pop_clean$state, std_states)))
print(dbListTables(con))
dbDisconnect(con)
