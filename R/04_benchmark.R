# AI-assisted (Claude), Dec 2026
library(dplyr); library(sparklyr)
pop <- read.csv("data/raw/population_state.csv")
dir.create("data/bench", showWarnings = FALSE)
make_file <- function(k) {
  f <- paste0("data/bench/pop_x", k, ".csv")
  if (!file.exists(f)) for (i in 1:k) write.table(pop, f, sep = ",", row.names = FALSE,
    col.names = (i == 1), append = (i > 1))
  normalizePath(f, winslash = "/")
}
bench_one <- function(k, sc) {
  f <- make_file(k)
  t_r <- system.time({ d <- readr::read_csv(f, show_col_types = FALSE)
    out_r <- summarise(group_by(d, state, sex, date), total = sum(population), .groups = "drop") })[3]
  t_s <- system.time({ s <- spark_read_csv(sc, "bench", f, memory = FALSE, overwrite = TRUE)
    out_s <- collect(summarise(group_by(s, state, sex, date), total = sum(population, na.rm = TRUE))) })[3]
  data.frame(rows = nrow(d), r_seconds = t_r, spark_seconds = t_s)
}
run_benchmark <- function(sc, k = c(1, 5, 10)) bind_rows(lapply(k, bench_one, sc = sc))
