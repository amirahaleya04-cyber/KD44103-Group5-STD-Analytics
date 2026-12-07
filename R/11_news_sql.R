
library(tidyverse)
library(DBI)         



#Check files

# AI-assisted (Claude), 5 Dec 2026

news_file <- "data/raw/news_headlines.csv"
if (!file.exists(news_file)) {
  stop("data/raw/news_headlines.csv not found. Put the news CSV in data/raw/ first.")
}
if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")
}


# Read the CSV
# AI-assisted (Claude), 5 Dec 2026

enc <- guess_encoding(news_file)$encoding[1]      
if (is.na(enc) || enc == "ASCII") enc <- "UTF-8"
cat("File encoding detected:", enc, "\n")

news_raw <- read_csv(
  news_file,
  locale     = locale(encoding = enc),
  col_types  = cols(.default = col_character()),
  skip_empty_rows = TRUE
)

# Make column names lower case
names(news_raw) <- str_to_lower(names(news_raw))

news_raw <- news_raw |>
  mutate(date = as.Date(lubridate::parse_date_time(date, orders = c("Ymd", "dmY"),
                                                   quiet = TRUE)))

glimpse(news_raw)
head(news_raw)


required_cols <- c("date", "source", "headline")
missing_cols  <- setdiff(required_cols, names(news_raw))
if (length(missing_cols) > 0) {
  stop("Missing column(s) in CSV: ", paste(missing_cols, collapse = ", "))
}
if (!"url"  %in% names(news_raw)) news_raw$url  <- NA_character_
if (!"type" %in% names(news_raw)) news_raw$type <- "headline"
if (!"text" %in% names(news_raw)) news_raw$text <- NA_character_



# Inspect and check for problems

cat("Rows in CSV:", nrow(news_raw), "\n")
colSums(is.na(news_raw))                     

# Rows where date could not be read
news_raw |> filter(is.na(date))

# Duplicate headlines
sum(duplicated(news_raw$headline))


# Cleaning

news_clean <- news_raw |>
  mutate(
    source   = str_squish(source),            
    headline = str_squish(headline),
    type     = str_to_lower(str_squish(type)),
    text     = str_squish(text),
    year     = as.integer(format(date, "%Y"))
  ) |>
  filter(!is.na(date), !is.na(headline), headline != "") |>   
  filter(year >= 2017, year <= 2024) |>                       
  distinct(headline, .keep_all = TRUE) |>                     
  arrange(date)

cat("Rows after cleaning:", nrow(news_clean),
    "| Removed:", nrow(news_raw) - nrow(news_clean), "\n")

# Items per year and per type
news_clean |> count(year)
news_clean |> count(type)

# Warn if there is too little text for meaningful analysis
if (nrow(news_clean) < 30) {
  warning("Only ", nrow(news_clean), " headlines. Collect at least 30 to 50 ",
          "for TF-IDF to give useful results.")
}


# Store in SQL

# AI-assisted (Claude), 5 Dec 2026
# SQLite has no date type, so dates are saved as text (YYYY-MM-DD).
con <- dbConnect(SQLite(), "data/std.db")

dbWriteTable(con, "news_raw",
             news_raw   |> mutate(date = as.character(date)), overwrite = TRUE)
dbWriteTable(con, "news_clean",
             news_clean |> mutate(date = as.character(date)), overwrite = TRUE)

# Check the data using SQL queries
dbGetQuery(con, "SELECT year, COUNT(*) AS n_headlines
                 FROM news_clean
                 GROUP BY year
                 ORDER BY year")

dbGetQuery(con, "SELECT source, COUNT(*) AS n_headlines
                 FROM news_clean
                 GROUP BY source
                 ORDER BY n_headlines DESC")

dbListTables(con)
dbDisconnect(con)

cat("Done. Tables news_raw and news_clean saved in data/std.db\n")
