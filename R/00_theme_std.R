# theme_dashboard.R - Colour palette and chart theme for the final dashboard
# AI-assisted (Claude), 16 Dec 2026
#
# Palette: Phthalo Green, Mustard Green, Light Gray, Deep Space Sparkle,
# Moonstone Blue. Same style as the group theme in R/theme_std.R, but this
# file does not load any other file, so it works on its own.
#
# Usage (from the project root):  source("R/theme_dashboard.R")

library(ggplot2)

# Disease labels for titles and legends
disease_labels <- c(
  hiv       = "HIV",
  aids      = "AIDS",
  syphilis  = "Syphilis",
  gonorrhea = "Gonorrhoea",
  chancroid = "Chancroid"
)

# ---- Palette colours ----
phthalo  <- "#19350C"   # Phthalo Green
mustard  <- "#687D31"   # Mustard Green
lgray    <- "#D5D3CC"   # Light Gray
sparkle  <- "#406768"   # Deep Space Sparkle
moon     <- "#6FA9BB"   # Moonstone Blue
gray_dk  <- "#9C998F"   # darker shade of Light Gray, so it shows on white

# One colour per disease (names match the disease column)
disease_colours <- c(
  hiv       = phthalo,
  aids      = moon,
  syphilis  = mustard,
  gonorrhea = sparkle,
  chancroid = gray_dk
)

# Disease order used in every chart
dis_order <- c("hiv", "aids", "syphilis", "gonorrhea", "chancroid")

# One colour per forecasting model
model_colours <- c(actual = phthalo, naive = moon, ets = mustard,
                   spark_lm = sparkle, drift = gray_dk,
                   ridge = phthalo, xgb = "#B7C48F")
model_labels  <- c(actual = "Actual", naive = "Naive", ets = "ETS",
                   spark_lm = "Spark regression", drift = "Drift",
                   ridge = "Pooled ridge", xgb = "Shallow XGBoost")
short_model   <- c(naive = "Naive", drift = "Drift", ets = "ETS")

# Two clusters
cluster_colours <- c("1" = mustard, "2" = moon)

# Light-to-dark scale for heatmaps
heat_scale <- c("#F2F1EC", "#B9D6DF", moon, sparkle, phthalo)

# ---- Chart theme: same layout as theme_std(), with palette colours ----
theme_dash <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1),
      plot.title.position = "plot",
      legend.position  = "bottom",
      panel.grid.minor = element_blank(),
      text             = element_text(colour = phthalo),
      axis.text        = element_text(colour = "#3C4A36"),
      plot.subtitle    = element_text(colour = sparkle),
      plot.caption     = element_text(colour = "#6B6A63"),
      panel.grid.major = element_line(colour = "#E6E4DE"),
      strip.text       = element_text(face = "bold", colour = phthalo),
      plot.background  = element_rect(fill = "white", colour = NA)
    )
}

scale_fill_dis <- function(...) {
  scale_fill_manual(values = disease_colours, labels = disease_labels, name = NULL, ...)
}
scale_colour_dis <- function(...) {
  scale_colour_manual(values = disease_colours, labels = disease_labels, name = NULL, ...)
}

# ---- Number formats used in charts and text ----
fmt  <- function(x) format(round(x), big.mark = ",", trim = TRUE)
fmt1 <- function(x) format(round(x, 1), nsmall = 1, trim = TRUE)
pct  <- function(new, old) round(100 * (new - old) / old)