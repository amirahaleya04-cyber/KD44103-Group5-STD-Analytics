# 15_disease_clustering.R
# AI-assisted (Claude), 16 Dec 2026
# Disease-specific K-means clustering: one independent analysis per STD.
# Run from the project root AFTER R/01_build_db.R and R/02_preprocess.R.
# Outputs:
#   dashboard/plots/<disease>_cluster_pca.png/.rds
#   dashboard/plots/<disease>_cluster_silhouette_by_k.png/.rds
#   dashboard/plots/<disease>_cluster_profile.png/.rds
#   data/processed/disease_cluster_assignments.csv
#   data/processed/disease_cluster_k_selection.csv
#   data/processed/<disease>_cluster_profiles.csv

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(cluster)
})

source("R/theme_std.R")

if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")
}

dir.create("dashboard/plots", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# Keep the disease names consistent with std_clean and theme_std.R.
diseases <- c("hiv", "aids", "syphilis", "gonorrhea", "chancroid")

# Save each plot as PNG (for dashboard) and RDS (for later editing).
save_disease_plot <- function(plot, disease, plot_type,
                              width = 9, height = 5.5) {
  file_base <- file.path(
    "dashboard/plots",
    paste0(disease, "_cluster_", plot_type)
  )
  ggsave(paste0(file_base, ".png"), plot,
         width = width, height = height, dpi = 300, bg = "white")
  saveRDS(plot, paste0(file_base, ".rds"))
  message("Saved: ", file_base, ".png")
}

# Build one row per state using the same two features for every disease:
# 1) log mean incidence (overall level)
# 2) linear slope of incidence over 2017-2024 (direction/rate of change)
build_one_disease_features <- function(data, disease_name) {
  disease_data <- data %>%
    filter(.data$disease == disease_name) %>%
    arrange(.data$state, .data$year)

  if (nrow(disease_data) == 0) {
    stop("No rows found for disease: ", disease_name)
  }

  features <- disease_data %>%
    group_by(.data$state) %>%
    summarise(
      mean_incidence = mean(.data$incidence, na.rm = TRUE),
      trend_slope = if (n_distinct(year) >= 2) {
        stats::cov(year, incidence) / stats::var(year)
      } else {
        NA_real_
      },
      years_available = n_distinct(.data$year),
      .groups = "drop"
    ) %>%
    mutate(log_mean_incidence = log1p(.data$mean_incidence))

  if (any(!is.finite(features$log_mean_incidence)) ||
      any(!is.finite(features$trend_slope))) {
    stop("Missing/non-finite feature values for ", disease_name,
         ". Check std_clean before clustering.")
  }

  features
}

# Run K-means for one disease. Candidate k values are limited by the number
# of distinct state profiles, which matters especially for sparse Chancroid.
cluster_one_disease <- function(features, disease_name, seed = 2026) {
  X <- features %>%
    select(log_mean_incidence, trend_slope) %>%
    as.data.frame()
  rownames(X) <- features$state

  # Remove any constant feature before scaling.
  feature_sd <- vapply(X, sd, numeric(1), na.rm = TRUE)
  keep_features <- names(feature_sd)[is.finite(feature_sd) & feature_sd > 1e-12]
  X <- X[, keep_features, drop = FALSE]

  if (ncol(X) == 0) {
    stop("All clustering features have zero variance for ", disease_name,
         ". Clustering is not meaningful for this disease.")
  }

  X_scaled <- scale(as.matrix(X))
  rownames(X_scaled) <- rownames(X)

  n_states <- nrow(X_scaled)
  n_unique_profiles <- nrow(unique(as.data.frame(X_scaled)))
  max_k <- min(6, n_states - 1, n_unique_profiles - 1)
  if (max_k < 2) {
    stop("Not enough distinct state profiles for K-means in ", disease_name)
  }
  k_values <- 2:max_k

  distance_matrix <- dist(X_scaled)
  set.seed(seed)
  fits <- lapply(k_values, function(k) {
    set.seed(seed + k)
    model <- kmeans(X_scaled, centers = k, nstart = 100, iter.max = 100)
    sil <- cluster::silhouette(model$cluster, distance_matrix)
    list(
      k = k,
      model = model,
      avg_silhouette = mean(sil[, "sil_width"], na.rm = TRUE),
      silhouette = sil
    )
  })

  k_scores <- data.frame(
    disease = disease_name,
    k = k_values,
    avg_silhouette = vapply(fits, function(x) x$avg_silhouette, numeric(1))
  )

  best_index <- which.max(k_scores$avg_silhouette)
  best <- fits[[best_index]]
  pca <- prcomp(X_scaled, center = FALSE, scale. = FALSE)

  assignments <- data.frame(
    disease = disease_name,
    state = rownames(X_scaled),
    cluster = factor(best$model$cluster),
    silhouette = round(best$silhouette[, "sil_width"], 3),
    PC1 = pca$x[, 1],
    PC2 = if (ncol(pca$x) >= 2) pca$x[, 2] else 0,
    stringsAsFactors = FALSE
  )

  list(
    k = best$k,
    avg_silhouette = best$avg_silhouette,
    assignments = assignments,
    k_scores = k_scores,
    scaled = X_scaled,
    pca = pca,
    features = features,
    kept_features = keep_features
  )
}

# Load cleaned state-level data once.
con <- dbConnect(SQLite(), "data/std.db")
std_clean <- dbReadTable(con, "std_clean")
dbDisconnect(con)

required_columns <- c("year", "state", "disease", "incidence")
missing_columns <- setdiff(required_columns, names(std_clean))
if (length(missing_columns) > 0) {
  stop("std_clean is missing columns: ", paste(missing_columns, collapse = ", "))
}

all_assignments <- list()
all_k_scores <- list()
all_profiles <- list()

for (dis in diseases) {
  message("\n----------------------------------------")
  message("Disease-specific clustering: ", toupper(dis))
  message("----------------------------------------")

  features <- build_one_disease_features(std_clean, dis)
  result <- cluster_one_disease(features, dis)

  # 1. PCA scatter plot: states coloured by their disease-specific cluster.
  pca_variance <- summary(result$pca)$importance[2, 1:2] * 100
  p_pca <- ggplot(result$assignments,
                  aes(x = .data$PC1, y = .data$PC2,
                      colour = .data$cluster, label = .data$state)) +
    geom_point(size = 3.2) +
    geom_text(vjust = -0.8, size = 3, show.legend = FALSE) +
    scale_colour_brewer(palette = "Set1", name = "Cluster") +
    labs(
      title = paste0(toupper(dis), ": state-specific clustering"),
      subtitle = paste0("K-means, k = ", result$k,
                        " | Average silhouette = ",
                        round(result$avg_silhouette, 3)),
      x = paste0("PC1 (", round(pca_variance[1], 1), "% variance)"),
      y = paste0("PC2 (", round(pca_variance[2], 1), "% variance)"),
      caption = "Features: log mean incidence and annual incidence trend, 2017-2024."
    ) +
    theme_std()
  save_disease_plot(p_pca, dis, "pca", height = 6)

  # 2. Silhouette score by candidate k.
  p_sil <- ggplot(result$k_scores,
                  aes(x = .data$k, y = .data$avg_silhouette)) +
    geom_line() +
    geom_point(size = 2.5) +
    geom_point(
      data = filter(result$k_scores, .data$k == result$k),
      colour = "#BB240A", size = 4
    ) +
    scale_x_continuous(breaks = result$k_scores$k) +
    labs(
      title = paste0(toupper(dis), ": selecting the number of clusters"),
      subtitle = paste0("Selected k = ", result$k,
                        " using the highest average silhouette score"),
      x = "Number of clusters (k)",
      y = "Average silhouette width"
    ) +
    theme_std()
  save_disease_plot(p_sil, dis, "silhouette_by_k")

  # 3. Cluster profile plot: average incidence level and trend by cluster.
  profile_data <- result$assignments %>%
    select(state, cluster) %>%
    left_join(result$features, by = "state")

  profile_summary <- profile_data %>%
    group_by(.data$cluster) %>%
    summarise(
      n_states = n(),
      mean_incidence = mean(.data$mean_incidence),
      mean_trend_slope = mean(.data$trend_slope),
      .groups = "drop"
    ) %>%
    mutate(disease = dis, .before = 1)

  p_profile <- profile_data %>%
    select(state, cluster, mean_incidence, trend_slope) %>%
    pivot_longer(
      cols = c(mean_incidence, trend_slope),
      names_to = "feature", values_to = "value"
    ) %>%
    ggplot(aes(x = .data$value, y = reorder(.data$state, .data$value),
               fill = .data$cluster)) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~ feature, scales = "free_x") +
    labs(
      title = paste0(toupper(dis), ": state profiles within each cluster"),
      x = "Feature value", y = NULL
    ) +
    theme_std()
  save_disease_plot(p_profile, dis, "profile", height = 7)

  # Export state assignments and cluster summary.
  all_assignments[[dis]] <- result$assignments %>%
    select(disease, state, cluster, silhouette)
  all_k_scores[[dis]] <- result$k_scores
  all_profiles[[dis]] <- profile_summary

  write.csv(
    profile_summary,
    file.path("data/processed", paste0(dis, "_cluster_profiles.csv")),
    row.names = FALSE
  )

  message("Selected k: ", result$k)
  message("Average silhouette: ", round(result$avg_silhouette, 3))
  message("States in each cluster:")
  print(result$assignments %>% count(.data$cluster, name = "number_of_states"))
}

# Combined files are convenient for the final dashboard and comparison.
write.csv(
  bind_rows(all_assignments),
  "data/processed/disease_cluster_assignments.csv",
  row.names = FALSE
)
write.csv(
  bind_rows(all_k_scores),
  "data/processed/disease_cluster_k_selection.csv",
  row.names = FALSE
)
write.csv(
  bind_rows(all_profiles),
  "data/processed/disease_cluster_profiles_all.csv",
  row.names = FALSE
)

message("\nDisease-specific clustering completed for all five STD datasets.")
message("Reminder: Chancroid has very sparse reported cases; interpret its clusters as exploratory only.")
