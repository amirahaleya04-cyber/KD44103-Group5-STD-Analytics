# Shared ggplot2 theme and one colour per disease for the whole group
# How to use in any script:  source("R/theme_std.R")
# Then add + theme_std() to a plot, and use disease_colours["hiv"] etc.

library(ggplot2)

# AI-assisted (Claude), 5 Dec 2026
# One colour per disease. Names must match the values in the disease
disease_colours <- c(
  hiv       = "#BB240A",   # red
  aids      = "#EDCC4D",   # yellow
  syphilis  = "#322470",   # dark purple-blue
  gonorrhea = "#78913D",   # green
  chancroid = "#AB92BF"    # lavender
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

# AI-assisted (Claude), 6 Dec 2026
# ---- Shared model and two-colour palettes ------------------------------
model_colours <- c(actual = "#191919", naive = "#7c48f8",
                   ets = "#fe5f34", spark_lm = "#b9cf54")

# For any graph with two colours. First = down/second group, second = up/main group
pair_colours <- c("#7A93AC", "#5C1F2E")

# Values that a saved plot maps to "colour" or "fill"
mapped_values <- function(p, aesthetic) {
  out <- character(0)
  for (layer in p$layers) {
    m <- layer$mapping[[aesthetic]]
    if (is.null(m) && isTRUE(layer$inherit.aes)) m <- p$mapping[[aesthetic]]
    if (is.null(m)) next
    d <- if (is.data.frame(layer$data)) layer$data else p$data
    v <- tryCatch(rlang::eval_tidy(m, d), error = function(e) NULL)
    v <- if (is.factor(v)) levels(droplevels(v)) else as.character(sort(unique(v)))
    out <- union(out, v)
  }
  out
}

# Same model = same colour, even if spelled "Naive", "ETS" or "Spark regression"
recolour_models <- function(p) {
  patterns <- c(actual = "actual|observed", naive = "na.ve",
                ets = "^ets|exponential", spark_lm = "spark|regress|\\blm\\b")
  for (a in c("colour", "fill")) {
    v <- mapped_values(p, a)
    key <- vapply(v, function(x) {
      hit <- names(patterns)[vapply(patterns, grepl, logical(1), x = tolower(x))]
      if (length(hit)) hit[1] else NA_character_
    }, character(1))
    if (all(is.na(key))) next
    cols <- setNames(ifelse(is.na(key), "grey70", model_colours[key]), v)
    p <- p + scale_discrete_manual(aesthetics = a, values = cols, name = "Model")
  }
  p
}

# Two-colour graphs: groups in sorted order (FALSE/TRUE, decrease/increase)
recolour_pair <- function(p) {
  for (a in c("colour", "fill")) {
    v <- mapped_values(p, a)
    if (length(v) != 2) next
    p <- p + scale_discrete_manual(aesthetics = a, values = setNames(pair_colours, v))
  }
  p
}

# AIDS heatmap in the AIDS colour (black numbers stay readable on every shade)
recolour_aids_heatmap <- function(p) {
  p + scale_fill_gradientn(
    colours = c("#FDF6DC", "#F5DF8A", disease_colours[["aids"]], "#D4AE22", "#B38F0A"),
    name = "Per 100,000") +
    scale_colour_manual(values = c(`FALSE` = "#191919", `TRUE` = "#191919"))
}

