# ======================================================================
# 06b_chancroid_extra.R
# Two extra chancroid plots (Izzati). Run after 02_clean_std.R.
#   source("R/06b_chancroid_extra.R")
#
# Chancroid has only 16 cases in 8 years, so most plots we used for
# gonorrhoea (boxplot, scatter, regression) would be meaningless.
# These two plots show WHERE and WHEN the few cases happened.
#
# Parts that follow Lab Practice A and B are not labelled.
# Parts that were NOT taught in the labs are labelled:
#   # AI-assisted (Claude), 6 Dec 2026
# ======================================================================

library(tidyverse)
library(DBI)       # AI-assisted (Claude), 6 Dec 2026
library(RSQLite)   # AI-assisted (Claude), 6 Dec 2026

source("R/theme_std.R")

dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)

# ---- Load chancroid data from SQL (same as 06_gono_chancroid.R) ----
if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_clean_std.R first.")
}
con <- dbConnect(SQLite(), "data/std.db")
chan <- dbReadTable(con, "std_clean") |>
  as_tibble() |>
  filter(disease == "chancroid")
dbDisconnect(con)

stopifnot(nrow(chan) == 120)
chan_col <- disease_colours[["chancroid"]]

# ---- Summary: total cases per state (Lab A, group_by + summarise) ----
chan_state <- chan |>
  group_by(state) |>
  summarise(total_cases = sum(cases), .groups = "drop") |>
  arrange(desc(total_cases))
chan_state

cat("States with at least one case:", sum(chan_state$total_cases > 0), "of",
    nrow(chan_state), "\n")
cat("State-years with at least one case:", sum(chan$cases > 0), "of",
    nrow(chan), "\n")

# ---- Plot A: total chancroid cases by state (bar chart, Lab B 2.3) ----
p_chan_state <- ggplot(chan_state,
                       aes(x = reorder(state, total_cases), y = total_cases)) +
  geom_col(fill = chan_col, alpha = 0.9) +
  geom_text(aes(label = total_cases), hjust = -0.3) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title    = "Chancroid Cases by State, 2017 to 2024",
    subtitle = paste0(sum(chan_state$total_cases == 0), " of ",
                      nrow(chan_state), " states reported no case in eight years"),
    x = NULL, y = "Total cases"
  ) +
  theme_std()
p_chan_state

# ---- Plot B: which state-years had cases (tile plot) ----
# AI-assisted (Claude), 6 Dec 2026
# fct_reorder() sorts the states by their total cases so the plot is tidy.
chan_tile <- chan |>
  mutate(state = fct_reorder(state, cases, .fun = sum))

p_chan_tiles <- ggplot(chan_tile, aes(x = factor(year), y = state,
                                      fill = cases > 0)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(data = filter(chan_tile, cases > 0),
            aes(label = cases), colour = "white", fontface = "bold") +
  scale_fill_manual(
    values = c("FALSE" = "grey90", "TRUE" = chan_col),
    labels = c("FALSE" = "No cases", "TRUE" = "At least one case"),
    name   = NULL
  ) +
  labs(
    title    = "Chancroid: Which States Had Cases in Which Years",
    subtitle = "Numbers show the case count. Most cells are empty.",
    x = "Year", y = NULL
  ) +
  theme_std() +
  theme(panel.grid = element_blank())
p_chan_tiles

# ---- Save (same naming as the other scripts) ----
# AI-assisted (Claude), 6 Dec 2026
save_plot <- function(p, name, width = 8, height = 5) {
  saveRDS(p, file.path("dashboard/plots", paste0("izzati_", name, ".rds")))
  ggsave(file.path("dashboard/plots", paste0("izzati_", name, ".png")),
         plot = p, width = width, height = height, dpi = 300, bg = "white")
}
save_plot(p_chan_state, "chancroid_state")
save_plot(p_chan_tiles, "chancroid_tiles", height = 6)

cat("Done. Saved izzati_chancroid_state and izzati_chancroid_tiles\n")
