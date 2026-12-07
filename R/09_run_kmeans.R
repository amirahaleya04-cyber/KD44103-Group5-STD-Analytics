# 09_run_kmeans.R - Joint k-means clustering of states across all diseases (Delia)
# AI-assisted (Claude, Anthropic), 6 Dec 2026
#
# run_kmeans() chooses k with the elbow method (within-cluster sum of squares)
# and the average silhouette width, then clusters the 15 states on all five
# diseases together.
#
# Features (2 per disease, 10 in total, standardised):
#   level_<disease> = log1p(mean incidence 2017-2024)   - how high the burden is
#   trend_<disease> = slope of incidence on year         - whether it is rising
# Features with zero variance are dropped automatically.
#
# Needs data/std.db from R/01_build_db.R and R/02_preprocess.R.
# Writes PNG + .rds to dashboard/plots/delia_cluster_*, tables to
# data/processed/delia_cluster_*.csv.
#
# Usage from the project root:
#   source("R/09_run_kmeans.R")                 # runs everything, picks k automatically
#   km <- run_kmeans(X, k = 4)                  # re-run with a chosen k (sensitivity check)

library(DBI); library(RSQLite); library(dplyr); library(tidyr); library(ggplot2); library(cluster)
source("R/theme_std.R")

if (!file.exists("data/std.db")) {
  stop("data/std.db not found. Run R/01_build_db.R and R/02_preprocess.R first.")
}
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

save_plot <- function(p, name, width = 9, height = 5.5) {
  base <- file.path("dashboard/plots", paste0("delia_cluster_", name))
  ggsave(paste0(base, ".png"), p, width = width, height = height, dpi = 300, bg = "white")
  saveRDS(p, paste0(base, ".rds"))
  cat("Saved", paste0(base, ".png"), "\n")
}

# ---- 1. Feature matrix: one row per state ---------------------------------------
build_cluster_features <- function(std_clean, log_level = TRUE) {
  feats <- std_clean %>%
    group_by(state, disease) %>%
    summarise(level = mean(incidence),
              trend = unname(coef(lm(incidence ~ year))[2]),
              .groups = "drop") %>%
    mutate(level = if (log_level) log1p(level) else level) %>%
    pivot_wider(names_from = disease, values_from = c(level, trend), names_sep = "_")
  X <- as.data.frame(feats[, -1]); rownames(X) <- feats$state
  zero_var <- names(X)[vapply(X, function(v) isTRUE(sd(v) < 1e-12), logical(1))]
  if (length(zero_var)) {
    cat("Dropping zero-variance features:", paste(zero_var, collapse = ", "), "\n")
    X <- X[, setdiff(names(X), zero_var), drop = FALSE]
  }
  stopifnot(!anyNA(X))
  cat("Clustering matrix:", nrow(X), "states x", ncol(X), "features\n")
  X
}

# ---- 2. Elbow: point furthest from the line joining the first and last points ---
find_elbow <- function(k, wss) {
  x <- (k - min(k)) / diff(range(k)); y <- (wss - min(wss)) / diff(range(wss))
  n <- length(x)
  d <- abs((y[n] - y[1]) * x - (x[n] - x[1]) * y + x[n] * y[1] - y[n] * x[1]) /
    sqrt((y[n] - y[1])^2 + (x[n] - x[1])^2)
  k[which.max(d)]
}

# Rand index: share of state pairs grouped the same way by two partitions (1 = identical)
rand_index <- function(a, b) {
  sa <- outer(a, a, "=="); sb <- outer(b, b, "==")
  mean((sa == sb)[upper.tri(sa)])
}

# ---- 3. run_kmeans() -------------------------------------------------------------
#' X        numeric data frame, one row per state (row names = states)
#' k_range  k values to evaluate (capped at n - 1)
#' k        force a k; NULL = choose by best average silhouette
#' seed     random seed; nstart = random starts per k
run_kmeans <- function(X, k_range = 2:8, k = NULL, seed = 2026, nstart = 50) {
  Xs <- scale(as.matrix(X)); D <- dist(Xs)
  k_range <- k_range[k_range >= 2 & k_range <= nrow(Xs) - 1]
  
  set.seed(seed)
  fits <- lapply(k_range, function(kk) kmeans(Xs, centers = kk, nstart = nstart, iter.max = 100))
  metrics <- data.frame(
    k   = k_range,
    wss = sapply(fits, function(f) f$tot.withinss),
    between_over_total = sapply(fits, function(f) f$betweenss / f$totss),
    avg_silhouette = sapply(fits, function(f) mean(silhouette(f$cluster, D)[, "sil_width"])))
  metrics <- rbind(data.frame(k = 1, wss = sum(Xs^2), between_over_total = 0,
                              avg_silhouette = NA), metrics)
  
  k_elbow <- find_elbow(metrics$k, metrics$wss)
  k_sil   <- metrics$k[which.max(metrics$avg_silhouette)]
  k_final <- if (is.null(k)) k_sil else k
  cat(sprintf("Elbow suggests k = %d; silhouette suggests k = %d; using k = %d\n",
              k_elbow, k_sil, k_final))
  
  set.seed(seed)
  km  <- kmeans(Xs, centers = k_final, nstart = nstart, iter.max = 100)
  sil <- silhouette(km$cluster, D)
  
  # Stability: re-run with 20 other seeds and compare with the final partition
  stab <- sapply(1:20, function(s) {
    set.seed(seed + s)
    rand_index(km$cluster, kmeans(Xs, k_final, nstart = nstart, iter.max = 100)$cluster)
  })
  
  pca <- prcomp(Xs)
  assignments <- data.frame(state = rownames(Xs), cluster = factor(km$cluster),
                            silhouette = round(sil[, "sil_width"], 3),
                            PC1 = pca$x[, 1], PC2 = pca$x[, 2], row.names = NULL)
  profiles <- as.data.frame(X) %>% mutate(cluster = factor(km$cluster)) %>%
    group_by(cluster) %>%
    summarise(n_states = n(), across(everything(), ~ round(mean(.x), 3)), .groups = "drop")
  
  list(k = k_final, k_elbow = k_elbow, k_silhouette = k_sil, model = km,
       metrics = metrics, assignments = assignments, profiles = profiles,
       avg_silhouette = mean(sil[, "sil_width"]), scaled = Xs, pca = pca,
       stability = c(mean_rand = mean(stab), min_rand = min(stab)))
}

# ---- 4. Plots and tables -----------------------------------------------------------
plot_kmeans_results <- function(res) {
  m <- res$metrics
  p_elbow <- ggplot(m, aes(k, wss)) +
    geom_line() + geom_point(size = 2) +
    geom_point(data = m[m$k == res$k_elbow, ], colour = "#BB240A", size = 4) +
    scale_x_continuous(breaks = m$k) +
    labs(title = "Elbow method: within-cluster sum of squares",
         subtitle = paste0("Red = elbow (k = ", res$k_elbow, "); the curve has no sharp bend"),
         x = "Number of clusters k", y = "Total WSS (standardised features)") +
    theme_std()
  save_plot(p_elbow, "elbow")
  
  ms <- m[m$k >= 2, ]
  p_sil <- ggplot(ms, aes(k, avg_silhouette)) +
    geom_line() + geom_point(size = 2) +
    geom_point(data = ms[ms$k == res$k_silhouette, ], colour = "#BB240A", size = 4) +
    scale_x_continuous(breaks = ms$k) +
    labs(title = "Average silhouette width by k",
         subtitle = paste0("Red = highest silhouette (k = ", res$k_silhouette, ")"),
         x = "Number of clusters k", y = "Average silhouette width") +
    theme_std()
  save_plot(p_sil, "silhouette_by_k")
  
  ve <- round(100 * summary(res$pca)$importance[2, 1:2], 1)
  label_layer <- if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(aes(label = state), size = 3.2, show.legend = FALSE)
  } else {
    geom_text(aes(label = state), size = 3.2, vjust = -0.9, show.legend = FALSE)
  }
  p_pca <- ggplot(res$assignments, aes(PC1, PC2, colour = cluster)) +
    geom_point(size = 3.2) + label_layer +
    scale_colour_brewer(palette = "Set1", name = "Cluster") +
    labs(title = paste0("States clustered on all five STDs (k = ", res$k, ")"),
         subtitle = "Projected onto the first two principal components",
         x = paste0("PC1 (", ve[1], "% of variance)"), y = paste0("PC2 (", ve[2], "% of variance)"),
         caption = "Features: log mean incidence and yearly trend for each disease, 2017-2024") +
    theme_std()
  save_plot(p_pca, "pca_states", height = 6)
  
  sil_df <- res$assignments %>% arrange(cluster, silhouette) %>%
    mutate(state = factor(state, levels = state))
  p_sw <- ggplot(sil_df, aes(silhouette, state, fill = cluster)) +
    geom_col() + geom_vline(xintercept = 0) +
    scale_fill_brewer(palette = "Set1", name = "Cluster") +
    labs(title = "Silhouette width per state",
         subtitle = "Near 0 or negative = the state sits between clusters",
         x = "Silhouette width", y = NULL) +
    theme_std()
  save_plot(p_sw, "silhouette_states")
  
  heat_order <- res$assignments %>% arrange(cluster, state) %>% pull(state)
  heat <- as.data.frame(res$scaled) %>%
    mutate(state = rownames(res$scaled), cluster = res$assignments$cluster) %>%
    pivot_longer(-c(state, cluster), names_to = "feature", values_to = "z") %>%
    mutate(state = factor(state, levels = rev(heat_order)))
  p_prof <- ggplot(heat, aes(feature, state, fill = z)) +
    geom_tile(colour = "white") +
    facet_grid(cluster ~ ., scales = "free_y", space = "free_y") +
    scale_fill_gradient2(low = "#257de0", mid = "white", high = "#BB240A", name = "z-score") +
    labs(title = "Cluster profiles: standardised features",
         subtitle = "level_* = log mean incidence; trend_* = change per year",
         x = NULL, y = NULL) +
    theme_std() + theme(axis.text.x = element_text(angle = 45, hjust = 1),
                        legend.position = "right", panel.grid = element_blank())
  save_plot(p_prof, "profile_heatmap", height = 7)
  
  write.csv(m, "data/processed/delia_cluster_k_selection.csv", row.names = FALSE)
  write.csv(res$assignments[, c("state", "cluster", "silhouette")],
            "data/processed/delia_cluster_assignments.csv", row.names = FALSE)
  write.csv(res$profiles, "data/processed/delia_cluster_profiles.csv", row.names = FALSE)
  cat(sprintf("Average silhouette %.3f | stability over 20 reseeds: mean Rand %.3f, min %.3f\n",
              res$avg_silhouette, res$stability[["mean_rand"]], res$stability[["min_rand"]]))
  invisible(TRUE)
}

# ---- 5. Run --------------------------------------------------------------------------
con <- dbConnect(SQLite(), "data/std.db")
std_clean <- dbReadTable(con, "std_clean")
dbDisconnect(con)

X  <- build_cluster_features(std_clean)
km <- run_kmeans(X, k_range = 2:8)
plot_kmeans_results(km)
print(km$assignments[order(km$assignments$cluster), c("state", "cluster", "silhouette")], row.names = FALSE)

# Sensitivity check: k = 4 (the elbow suggestion). Tables only, plots are not overwritten.
km4 <- run_kmeans(X, k = 4)
write.csv(km4$assignments[, c("state", "cluster", "silhouette")],
          "data/processed/delia_cluster_assignments_k4.csv", row.names = FALSE)
cat(sprintf("k = 4 sensitivity: average silhouette %.3f\n", km4$avg_silhouette))

cat("Done: clustering. Plots in dashboard/plots/, tables in data/processed/\n")
