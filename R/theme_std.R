# Shared ggplot2 theme and one colour per disease for the whole group
# How to use in any script:  source("R/00_theme.R")
# Then add + theme_std() to a plot, and use disease_colours["hiv"] etc.

library(ggplot2)

# AI-assisted (Claude), 5 Dec 2026
# One colour per disease. Names must match the values in the disease
disease_colours <- c(
  hiv       = "#BB240A",   # red
  aids      = "#EDCC4D",   # yellow
  syphilis  = "#322470",   # blue
  gonorrhea = "#78913D",   # green
  chancroid = "#623F1B"    # brown
)

# labels for titles and legends
disease_labels <- c(
  hiv       = "HIV",
  aids      = "AIDS",
  syphilis  = "Syphilis",
  gonorrhea = "Gonorrhoea",
  chancroid = "Chancroid"
)

# AI-assisted (Claude), 5 Dec 2026
# The group theme: built on theme_minimal(),

theme_std <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1),
      plot.title.position = "plot",
      plot.subtitle    = element_text(colour = "grey30"),
      plot.caption     = element_text(colour = "grey40", size = base_size - 3),
      legend.position  = "bottom",
      panel.grid.minor = element_blank()
    )
}

# AI-assisted (Claude), 5 Dec 2026
# Shortcuts for plots that show many diseases at once
scale_colour_disease <- function(...) {
  scale_colour_manual(values = disease_colours, labels = disease_labels, ...)
}
scale_fill_disease <- function(...) {
  scale_fill_manual(values = disease_colours, labels = disease_labels, ...)
}
