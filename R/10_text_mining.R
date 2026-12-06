
#  Setup

library(tidyverse)   # dplyr, ggplot2, stringr
library(DBI)         
library(RSQLite)     
library(tidytext)    # AI-assisted (Claude)

source("R/theme_std.R")

dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed",  showWarnings = FALSE, recursive = TRUE)


# Load the cleaned headlines from SQL

con <- dbConnect(SQLite(), "data/std.db")
if (!"news_clean" %in% dbListTables(con)) {
  dbDisconnect(con)
  stop("Table news_clean not found. Run R/07_news_sql.R first.")
}
news <- dbReadTable(con, "news_clean") |> as_tibble()
dbDisconnect(con)

# Headline and statement text are joined into one piece of text per row.
news <- news |>
  mutate(date        = as.Date(date),
         full_text   = str_squish(paste(headline, replace_na(text, ""))),
         text_lc     = str_to_lower(full_text))   # lower case for matching

cat("News items loaded:", nrow(news), "\n")
news |> count(year)


# Text cleaning and tokenize


# AI-assisted (Claude), 5 Dec 2026

custom_stop <- tibble(word = c(
  # Malay function words
  "yang", "dan", "di", "ke", "dari", "daripada", "untuk", "pada", "dengan",
  "ini", "itu", "dalam", "oleh", "akan", "atau", "ada", "juga", "telah",
  "sudah", "masih", "lebih", "kini", "kerana", "bagi", "para", "adalah",
  "mereka", "kita", "kami", "saya", "beliau", "serta", "antara", "boleh",
  "perlu", "hanya", "sebanyak", "seramai", "namun", "tersebut", "sebagai",
  "selepas", "sebelum", "kepada", "mengikut", "menurut", "bahawa", "itu",
  "kata", "katanya", "berkata", "jelas", "turut", "tahun", "bulan", "hari", "tidak", "baharu", "bukan", "kuala",
  "mengenai", "anda", "baru", "home", "demikian", "ilaj", "disambut",
  # generic Malay news words
  "kes", "pihak", "negara", "negeri", "kementerian", "kesihatan", "jabatan",
  "menteri", "pengarah", "dilaporkan", "direkodkan", "mencatatkan",
  # generic English news words
  "malaysia", "malaysian", "malaysians", "says", "say", "said", "new",
  "cases", "case", "ministry", "health", "state", "year", "years", "reported"
))

# AI-assisted (Claude), 5 Dec 2026
news_words <- news |>
  mutate(id = row_number()) |>
  unnest_tokens(word, full_text) |>                  
  filter(!str_detect(word, "^[0-9]+$")) |>          
  filter(nchar(word) > 2) |>                         
  anti_join(stop_words,  by = "word") |>             
  anti_join(custom_stop, by = "word")                

cat("Words after cleaning:", nrow(news_words), "\n")
head(news_words)



# Most frequent words

word_counts <- news_words |>
  count(word, sort = TRUE)

top_words <- word_counts |> slice_head(n = 15)
top_words


# TF-IDF by year

# AI-assisted (Claude), 5 Dec 2026
words_year <- news_words |>
  count(year, word) |>
  bind_tf_idf(word, year, n)         

top_tfidf <- words_year |>
  group_by(year) |>
  slice_max(tf_idf, n = 3, with_ties = FALSE) |>
  ungroup() |>
  arrange(year, desc(tf_idf))

top_tfidf


# Disease keyword trend by year (the main keyword plot)

# AI-assisted (Claude), 5 Dec 2026
# Patterns include different spellings and Malay words.
disease_patterns <- c(
  gonorrhea = "gonorrh?oea|gonorrhea|gonorea|gonore",
  syphilis  = "syphilis|sifilis",
  hiv       = "\\bhiv\\b",
  aids      = "\\baids\\b",
  chancroid = "chancroid"
)

# AI-assisted (Claude), 5 Dec 2026
disease_mentions <- map_dfr(names(disease_patterns), function(d) {
  news |>
    group_by(year) |>
    summarise(
      n_headlines = n(),
      n_mention   = sum(str_detect(text_lc, disease_patterns[[d]])),
      .groups = "drop"
    ) |>
    mutate(disease = d,
           pct_mention = round(100 * n_mention / n_headlines, 1))
})

disease_mentions |> arrange(disease, year)


# Plots 
# Plot 1: Keyword plot, disease mentions by year

p_news_keywords <- ggplot(disease_mentions,
                          aes(x = year, y = pct_mention, colour = disease)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 2017:2024) +
  scale_colour_disease(name = "Disease") +
  labs(
    title    = "How Often News Items Mention Each Disease",
    subtitle = "Percentage of headlines and statements per year that mention the disease",
    x = "Year", y = "Items mentioning disease (%)",
    caption  = "Source: collected news headlines and statements on STDs in Malaysia"
  ) +
  theme_std()
p_news_keywords

# Plot 2: Top 15 most frequent words (bar chart)
p_news_words <- ggplot(top_words, aes(x = reorder(word, n), y = n)) +
  geom_col(fill = "#5C1F2E", alpha = 0.9) +
  coord_flip() +
  labs(
    title    = "Most Frequent Words in STD News",
    subtitle = "After removing stop words and very common news words",
    x = NULL, y = "Number of times used"
  ) +
  theme_std()
p_news_words

# Plot 3: Top TF-IDF words for each year
# AI-assisted (Claude), 5 Dec 2026
# reorder_within() and scale_x_reordered() sort the bars inside each panel.
p_news_tfidf <- ggplot(top_tfidf,
                       aes(x = reorder_within(word, tf_idf, year), y = tf_idf)) +
  geom_col(fill = "#5C1F2E", alpha = 0.9) +
  scale_x_reordered() +
  coord_flip() +
  facet_wrap(~ year, scales = "free_y") +
  labs(
    title    = "Words That Make Each Year Different (TF-IDF)",
    subtitle = "Top 3 words per year. Higher score = more special to that year",
    x = NULL, y = "TF-IDF score"
  ) +
  theme_std()
p_news_tfidf


# ----------------------------------------------------------------------
# STEP 8: Save plots and tables
# ----------------------------------------------------------------------
# AI-assisted (Claude), 5 Dec 2026
save_plot <- function(p, name, width = 8, height = 5) {
  saveRDS(p, file.path("dashboard/plots", paste0("izzati_", name, ".rds")))
  ggsave(file.path("dashboard/plots", paste0("izzati_", name, ".png")),
         plot = p, width = width, height = height, dpi = 300)
}

save_plot(p_news_keywords, "news_keywords")
save_plot(p_news_words,    "news_top_words", height = 6)
save_plot(p_news_tfidf,    "news_tfidf",     height = 6)

write_csv(top_words,        "data/processed/izzati_news_top_words.csv")
write_csv(top_tfidf,        "data/processed/izzati_news_top_tfidf.csv")
write_csv(disease_mentions, "data/processed/izzati_news_disease_mentions.csv")

cat("Done. Text mining plots saved in dashboard/plots/\n")
