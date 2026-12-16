# 18_dashboard_charts.R - Every chart in the final dashboard, in the new palette
# AI-assisted (Claude), 16 Dec 2026
#
# Each plot_*() function returns a ggplot (draw_wordcloud() draws a base R plot).
# dashboard/dashboard.Rmd sources this file and calls the functions.
#
# Run on its own from the project root to save every chart as .png and .rds
# in dashboard/plots/ (file names start with "dash_"):
#   source("R/18_dashboard_charts.R")

# Find the project root: works from the project folder, R/ or dashboard/
if (!exists("root")) {
  root <- if (file.exists("data/std.db")) "." else if (file.exists("../data/std.db")) ".." else "."
}
if (!exists("dis_tot")) source(file.path(root, "R/17_dashboard_charts.R"))
library(wordcloud)


# =========================== PART 1: OVERVIEW ===========================

# Average yearly cases by disease
plot_avg_by_disease <- function() {
  ggplot(dis_tot, aes(x = reorder(disease, avg), y = avg, fill = disease)) +
    geom_col(width = 0.65, show.legend = FALSE) +
    geom_text(aes(label = fmt(avg)), hjust = -0.15, colour = phthalo, size = 4) +
    coord_flip() +
    scale_x_discrete(labels = disease_labels) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = scales::comma) +
    scale_fill_dis() +
    labs(title = "Average yearly reported cases, 2017 to 2024",
         subtitle = paste("All five diseases together average", fmt(avg_year), "cases a year"),
         x = NULL, y = "Average cases per year") +
    theme_dash()
}

# Total cases by year, stacked by disease
plot_cases_by_year <- function() {
  ggplot(nat, aes(x = factor(year), y = cases, fill = disease)) +
    geom_col(width = 0.7) +
    geom_text(data = by_year, aes(x = factor(year), y = cases, label = fmt(cases)),
              inherit.aes = FALSE, vjust = -0.5, size = 3.6, colour = phthalo) +
    scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.08))) +
    scale_fill_dis() +
    labs(title = "Reported cases each year, split by disease", x = NULL, y = "Cases") +
    theme_dash()
}

# Total cases by state, stacked by disease
plot_cases_by_state <- function() {
  lv <- rev(by_state$state)
  ggplot(state_dis |> mutate(state = factor(state, levels = lv)),
         aes(x = state, y = cases, fill = disease)) +
    geom_col(width = 0.72) +
    geom_text(data = by_state |> mutate(state = factor(state, levels = lv)),
              aes(x = state, y = cases, label = fmt(cases)), inherit.aes = FALSE,
              hjust = -0.12, size = 3.4, colour = phthalo) +
    coord_flip() +
    scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.12))) +
    scale_fill_dis() +
    labs(title = "Total reported cases by state, 2017 to 2024", x = NULL, y = "Cases") +
    theme_dash()
}

# Reported cases per 100,000 by year (used in place of infected vs non-infected,
# because the data has no testing numbers)
plot_rate_by_year <- function() {
  ggplot(by_year, aes(x = year, y = rate)) +
    geom_area(fill = moon, alpha = 0.25) +
    geom_line(colour = sparkle, linewidth = 1.2) +
    geom_point(colour = phthalo, size = 2.6) +
    geom_text(aes(label = fmt1(rate)), vjust = -1, size = 3.5, colour = phthalo) +
    scale_x_continuous(breaks = 2017:2024) +
    scale_y_continuous(limits = c(0, max(by_year$rate) * 1.2)) +
    labs(title = "Reported STD cases per 100,000 people (all five diseases)",
         x = NULL, y = "Per 100,000") +
    theme_dash()
}


# ======================= PART 2: TREND ANALYSIS ========================

# National incidence by disease
plot_trend_incidence <- function() {
  ggplot(nat |> filter(disease != "chancroid"),
         aes(x = year, y = incidence, colour = disease)) +
    geom_line(linewidth = 1.3) +
    geom_point(size = 2.4) +
    scale_x_continuous(breaks = 2017:2024) +
    scale_colour_dis() +
    labs(title = "National incidence per 100,000 people",
         subtitle = "Chancroid is left out because it has fewer than 5 cases a year",
         x = NULL, y = "Per 100,000") +
    theme_dash()
}

# Percentage change in cases, 2017 vs 2024
plot_change_2017_2024 <- function() {
  ggplot(chg, aes(x = reorder(disease, change), y = change, fill = change > 0)) +
    geom_col(width = 0.6, show.legend = FALSE) +
    geom_hline(yintercept = 0, colour = phthalo) +
    geom_text(aes(label = paste0(ifelse(change > 0, "+", ""), round(change), "%"),
                  hjust = ifelse(change > 0, -0.15, 1.15)), size = 4, colour = phthalo) +
    coord_flip() +
    scale_x_discrete(labels = disease_labels) +
    scale_y_continuous(expand = expansion(mult = 0.2)) +
    scale_fill_manual(values = c(`TRUE` = mustard, `FALSE` = moon)) +
    labs(title = "Percentage change in reported cases, 2017 vs 2024",
         x = NULL, y = "Change (%)") +
    theme_dash()
}

# Growth index with the COVID-19 years shaded
plot_growth_index <- function() {
  ggplot(idx, aes(x = year, y = index, colour = disease)) +
    annotate("rect", xmin = 2019.6, xmax = 2021.4, ymin = -Inf, ymax = Inf,
             fill = lgray, alpha = 0.5) +
    annotate("text", x = 2020.5, y = max(idx$index) * 0.98, label = "COVID-19\nperiod",
             colour = sparkle, size = 3.4) +
    geom_hline(yintercept = 100, linetype = "dashed", colour = gray_dk) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 2.2) +
    scale_x_continuous(breaks = 2017:2024) +
    scale_colour_dis() +
    labs(title = "Cases compared with the 2017 level",
         subtitle = "Above 100 means more cases than in 2017",
         x = NULL, y = "Index (2017 = 100)") +
    theme_dash()
}


# ======================= PART 2: STATE PATTERNS ========================

# Heatmap of average incidence by state and disease
plot_state_heatmap <- function() {
  ggplot(st_avg, aes(x = disease, y = state, fill = rate)) +
    geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = fmt1(rate), colour = rate > 12), size = 3.4, show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = phthalo)) +
    scale_fill_gradientn(colours = heat_scale, name = "Per 100,000") +
    scale_x_discrete(labels = disease_labels, position = "top") +
    labs(title = "Average incidence per 100,000, 2017 to 2024",
         subtitle = "States sorted by their combined rate", x = NULL, y = NULL) +
    theme_dash() +
    theme(panel.grid = element_blank(), legend.position = "right")
}

# Dumbbell: combined incidence in 2017 and 2024
plot_state_dumbbell <- function() {
  ggplot(st_yr) +
    geom_segment(aes(x = y2017, xend = y2024, y = state, yend = state),
                 colour = lgray, linewidth = 2.4) +
    geom_point(aes(x = y2017, y = state, colour = "2017"), size = 3.4) +
    geom_point(aes(x = y2024, y = state, colour = "2024"), size = 3.4) +
    scale_colour_manual(values = c("2017" = moon, "2024" = phthalo), name = NULL) +
    labs(title = "All STDs per 100,000 people",
         subtitle = "Each line joins a state's 2017 rate to its 2024 rate",
         x = "Per 100,000", y = NULL) +
    theme_dash()
}


# ===================== PART 2: K-MEANS CLUSTERING ======================

plot_elbow <- function() {
  ggplot(k_sel, aes(x = k, y = wss)) +
    geom_line(colour = sparkle, linewidth = 1.2) +
    geom_point(colour = phthalo, size = 2.8) +
    geom_point(data = filter(k_sel, k == 4), colour = mustard, size = 5) +
    annotate("text", x = 4.3, y = k_sel$wss[k_sel$k == 4] + 10, label = "Elbow at k = 4",
             hjust = 0, colour = mustard, size = 3.8) +
    scale_x_continuous(breaks = k_sel$k) +
    labs(title = "Within-cluster sum of squares", x = "Number of clusters (k)", y = "WSS") +
    theme_dash()
}

plot_silhouette_k <- function() {
  ks <- filter(k_sel, !is.na(avg_silhouette))
  ggplot(ks, aes(x = k, y = avg_silhouette, fill = k == best_k_sil$k)) +
    geom_col(width = 0.6, show.legend = FALSE) +
    geom_text(aes(label = round(avg_silhouette, 2)), vjust = -0.5, size = 3.6, colour = phthalo) +
    scale_fill_manual(values = c(`TRUE` = mustard, `FALSE` = moon)) +
    scale_x_continuous(breaks = ks$k) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Average silhouette width", x = "Number of clusters (k)", y = "Silhouette") +
    theme_dash()
}

plot_cluster_pca <- function() {
  labels_layer <- if (requireNamespace("ggrepel", quietly = TRUE)) {
    ggrepel::geom_text_repel(aes(label = state), size = 3.2, show.legend = FALSE,
                             seed = 2026, box.padding = 0.4)
  } else {
    geom_text(aes(label = state), vjust = -1, size = 3.2, show.legend = FALSE)
  }
  ggplot(pca_df, aes(PC1, PC2, colour = cluster)) +
    geom_point(size = 4.2) +
    labels_layer +
    scale_colour_manual(values = cluster_colours, name = "Cluster") +
    scale_x_continuous(expand = expansion(mult = 0.15)) +
    scale_y_continuous(expand = expansion(mult = 0.15)) +
    labs(title = "Each point is a state, coloured by its k-means cluster",
         x = paste0("PC1 (", var_pc[1], "%)"), y = paste0("PC2 (", var_pc[2], "%)")) +
    theme_dash()
}

plot_cluster_profile <- function() {
  ggplot(prof, aes(x = disease, y = rate, fill = cluster)) +
    geom_col(position = position_dodge(0.75), width = 0.7) +
    geom_text(aes(label = fmt1(rate)), position = position_dodge(0.75),
              vjust = -0.5, size = 3.4, colour = phthalo) +
    scale_x_discrete(labels = disease_labels) +
    scale_fill_manual(values = c("Cluster 1" = mustard, "Cluster 2" = moon), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Average incidence per 100,000 in each cluster, 2017 to 2024",
         x = NULL, y = "Per 100,000") +
    theme_dash()
}

plot_silhouette_states <- function() {
  ggplot(clusters, aes(x = reorder(state, silhouette), y = silhouette, fill = cluster)) +
    geom_col(width = 0.7) +
    geom_hline(yintercept = 0, colour = phthalo) +
    coord_flip() +
    scale_fill_manual(values = cluster_colours, name = "Cluster") +
    labs(title = "How well each state fits its cluster",
         subtitle = "Below zero means the state sits closer to the other cluster",
         x = NULL, y = "Silhouette width") +
    theme_dash()
}


# ======================== PART 2: FORECASTING ==========================

# Actual 2017-2024 and forecast 2025-2027 for each STD (national)
plot_forecast <- function() {
  hist_nat <- nat |>
    filter(disease != "chancroid") |>
    transmute(disease = as.character(disease), year, value = incidence)
  # add the 2024 actual value so the forecast line starts from it
  bridge  <- hist_nat |> filter(year == 2024) |>
    transmute(disease, year, forecast = value, lo80 = value, hi80 = value)
  fc_line <- bind_rows(bridge, proj_nat |> select(disease, year, forecast, lo80, hi80))
  
  facet_lab <- setNames(
    paste0(disease_labels[best_nat_model$disease], " (",
           short_model[best_nat_model$model], " model)"),
    best_nat_model$disease)
  
  ggplot() +
    geom_ribbon(data = fc_line, aes(x = year, ymin = lo80, ymax = hi80),
                fill = moon, alpha = 0.3) +
    geom_line(data = hist_nat, aes(year, value), colour = phthalo, linewidth = 1.2) +
    geom_point(data = hist_nat, aes(year, value), colour = phthalo, size = 2) +
    geom_line(data = fc_line, aes(year, forecast), colour = mustard,
              linewidth = 1.2, linetype = "dashed") +
    geom_point(data = proj_nat, aes(year, forecast), colour = mustard, size = 2.4) +
    geom_vline(xintercept = 2024.5, colour = gray_dk, linetype = "dotted") +
    facet_wrap(~ disease, scales = "free_y", nrow = 2,
               labeller = labeller(disease = facet_lab)) +
    scale_x_continuous(breaks = c(2017, 2020, 2024, 2027)) +
    labs(title = "National incidence per 100,000: actual (solid) and forecast (dashed)",
         subtitle = "Shaded band is the 80% prediction interval. Each disease uses the model with the lowest national holdout RMSE.",
         x = NULL, y = "Per 100,000") +
    theme_dash()
}

# Table of projected values
table_projection <- function() {
  proj_nat |>
    mutate(Disease = disease_labels[disease],
           Model   = short_model[best_model],
           value   = paste0(fmt1(forecast), " (", fmt1(lo80), " to ", fmt1(hi80), ")")) |>
    select(Disease, Model, year, value) |>
    pivot_wider(names_from = year, values_from = value)
}


# ===================== PART 2: MODEL COMPARISON ========================

metrics_long <- function() {
  fc_metrics |>
    mutate(disease = factor(disease, levels = dis_order),
           model   = factor(model, levels = c("naive", "ets", "spark_lm")))
}

plot_rmse <- function() {
  ggplot(metrics_long(), aes(x = disease, y = RMSE, fill = model)) +
    geom_col(position = position_dodge(0.8), width = 0.75) +
    geom_text(aes(label = round(RMSE, 2)), position = position_dodge(0.8),
              vjust = -0.5, size = 3.2, colour = phthalo) +
    scale_x_discrete(labels = disease_labels) +
    scale_fill_manual(values = model_colours, labels = model_labels, name = "Model") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Root mean squared error (lower is better)",
         subtitle = "State-level holdout: trained on 2017 to 2022, tested on 2023 and 2024",
         x = NULL, y = "RMSE (per 100,000)") +
    theme_dash()
}

plot_mape <- function() {
  ggplot(metrics_long(), aes(x = disease, y = MAPE, fill = model)) +
    geom_col(position = position_dodge(0.8), width = 0.75) +
    geom_text(aes(label = paste0(round(MAPE), "%")), position = position_dodge(0.8),
              vjust = -0.5, size = 3.2, colour = phthalo) +
    scale_x_discrete(labels = disease_labels) +
    scale_fill_manual(values = model_colours, labels = model_labels, name = "Model") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Mean absolute percentage error (lower is better)",
         subtitle = "Same holdout as the RMSE chart",
         x = NULL, y = "MAPE (%)") +
    theme_dash()
}

# RMSE / MAE / MAPE table with the best value marked
table_metrics <- function() {
  fc_metrics |>
    group_by(disease) |>
    mutate(best_rmse = RMSE == min(RMSE), best_mape = MAPE == min(MAPE)) |>
    ungroup() |>
    mutate(Disease = disease_labels[disease],
           Model   = model_labels[model],
           RMSE    = paste0(sprintf("%.2f", RMSE), ifelse(best_rmse, " (best)", "")),
           MAE     = sprintf("%.2f", MAE),
           MAPE    = paste0(sprintf("%.1f", MAPE), "%", ifelse(best_mape, " (best)", ""))) |>
    arrange(factor(disease, levels = dis_order)) |>
    select(Disease, Model, RMSE, MAE, MAPE)
}

# Best and second-best model for each national series
table_national_best <- function() {
  sel |>
    filter(level == "national") |>
    group_by(disease) |>
    arrange(RMSE, .by_group = TRUE) |>
    summarise(`Best model`     = short_model[first(model)],
              `Best RMSE`      = sprintf("%.2f", first(RMSE)),
              `Runner-up`      = short_model[nth(model, 2)],
              `Runner-up RMSE` = sprintf("%.2f", nth(RMSE, 2)), .groups = "drop") |>
    mutate(disease = disease_labels[disease]) |>
    rename(Disease = disease)
}


# ========================= PART 3: NEWS ANALYSIS ========================

plot_mentions <- function() {
  ggplot(mentions, aes(x = reorder(disease, n), y = n, fill = disease)) +
    geom_col(width = 0.62, show.legend = FALSE) +
    geom_text(aes(label = paste0(n, " (", pct, "%)")), hjust = -0.12, size = 3.8, colour = phthalo) +
    coord_flip() +
    scale_x_discrete(labels = disease_labels) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
    scale_fill_dis() +
    labs(title = "News items that mention each disease",
         subtitle = paste("Out of", n_items, "collected headlines and statements"),
         x = NULL, y = "Number of items") +
    theme_dash()
}

plot_news_vs_cases <- function() {
  ggplot(cov_df, aes(x = disease, y = share, fill = measure)) +
    geom_col(position = position_dodge(0.78), width = 0.72) +
    geom_text(aes(label = paste0(round(share), "%")), position = position_dodge(0.78),
              vjust = -0.5, size = 3.3, colour = phthalo) +
    scale_x_discrete(labels = disease_labels) +
    scale_fill_manual(values = c("Share of reported cases" = moon,
                                 "Share of news mentions"  = mustard), name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Do the news cover the diseases with the most cases?",
         x = NULL, y = "Share (%)") +
    theme_dash()
}

plot_top_words <- function() {
  ggplot(top_words, aes(x = reorder(word, n), y = n)) +
    geom_col(fill = sparkle, width = 0.68) +
    geom_text(aes(label = n), hjust = -0.25, size = 3.5, colour = phthalo) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Top 15 words after removing stop words",
         subtitle = "English and Malay common words removed",
         x = NULL, y = "Count") +
    theme_dash()
}

# Word cloud (base R graphics, so it is drawn rather than returned)
draw_wordcloud <- function(n_words = 80) {
  set.seed(2026)
  op <- par(mar = c(0, 0, 0, 0), bg = "white")
  on.exit(par(op))
  wc <- word_counts |> slice_head(n = n_words)
  wordcloud(words = wc$word, freq = wc$n, scale = c(5, 0.8),
            random.order = FALSE, rot.per = 0.15, min.freq = 1,
            colors = c(sparkle, moon, mustard, phthalo), family = "sans")
}

plot_mentions_year <- function() {
  ggplot(mentions_year, aes(x = year, y = pct, colour = disease)) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 2.4) +
    scale_x_continuous(breaks = 2017:2024) +
    scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
    scale_colour_dis() +
    labs(title = "How often news items mention each disease",
         subtitle = "Share of each year's headlines and statements that mention the disease",
         x = NULL, y = "Items mentioning the disease") +
    theme_dash()
}


# ======================= DATA AND PIPELINE PAGE ========================

# R vs Apache Spark run time as the data grows (R/04_benchmark.R)
plot_benchmark <- function() {
  bl <- benchmark |>
    pivot_longer(c(r_seconds, spark_seconds), names_to = "tool", values_to = "seconds") |>
    mutate(tool = ifelse(tool == "r_seconds", "R (one computer process)", "Apache Spark"))
  ggplot(bl, aes(x = rows, y = seconds, colour = tool)) +
    geom_line(linewidth = 1.3) +
    geom_point(size = 3) +
    geom_text(aes(label = paste0(round(seconds, 2), "s")), vjust = -1, size = 3.6,
              show.legend = FALSE) +
    scale_colour_manual(values = c("R (one computer process)" = moon,
                                   "Apache Spark" = mustard), name = NULL) +
    scale_x_continuous(labels = scales::label_comma(), breaks = benchmark$rows) +
    scale_y_continuous(limits = c(0, max(bl$seconds) * 1.25)) +
    labs(title = "Time to process the population data",
         subtitle = "Same task run on 1x, 5x and 10x the population rows",
         x = "Number of rows", y = "Seconds (lower is faster)") +
    theme_dash()
}


# Share of rows where our recomputed rate matches MOH's published rate
plot_incidence_match <- function() {
  ggplot(inc_match, aes(x = factor(year), y = pct_match, fill = disease)) +
    geom_col(position = position_dodge(0.85), width = 0.8) +
    scale_fill_dis() +
    scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100),
                       expand = expansion(mult = c(0, 0.03))) +
    labs(title = "Mismatches are concentrated in 2017-2018 and 2020-2021",
         subtitle = "Share of rows where our recomputed rate matches the published MOH rate",
         x = NULL, y = "Rows matching") +
    theme_dash()
}


# ===================== EXTRA TREND AND STATE CHARTS =====================

# Change in national cases compared with 2019 (COVID-19 and recovery)
plot_covid_change <- function() {
  cv <- covid |>
    select(disease, drop_2019_2021_pct, change_2019_2024_pct) |>
    pivot_longer(-disease, names_to = "period", values_to = "change") |>
    mutate(period = ifelse(period == "drop_2019_2021_pct",
                           "COVID-19: 2019 to 2021", "Recovery: 2019 to 2024"),
           disease = factor(disease, levels = c("syphilis", "gonorrhea", "hiv", "aids")))
  ggplot(cv, aes(x = disease, y = change, fill = period)) +
    geom_col(position = position_dodge(0.8), width = 0.75) +
    geom_hline(yintercept = 0, colour = phthalo) +
    geom_text(aes(label = paste0(ifelse(change > 0, "+", ""), round(change), "%"),
                  vjust = ifelse(change > 0, -0.5, 1.4)),
              position = position_dodge(0.8), size = 3.6, colour = phthalo) +
    scale_x_discrete(labels = disease_labels) +
    scale_y_continuous(expand = expansion(mult = 0.15)) +
    scale_fill_manual(values = c("COVID-19: 2019 to 2021" = moon,
                                 "Recovery: 2019 to 2024" = phthalo), name = NULL) +
    labs(title = "Syphilis barely dipped during COVID-19; gonorrhoea halved, then overshot",
         subtitle = "Change in national cases compared with 2019",
         x = NULL, y = "Change compared with 2019 (%)") +
    theme_dash()
}

# East Malaysia vs Peninsular Malaysia, combined rate
plot_region_rate <- function() {
  ggplot(region_rate, aes(x = year, y = rate, colour = region)) +
    geom_line(linewidth = 1.3) +
    geom_point(size = 2.6) +
    geom_text(data = filter(region_rate, year %in% c(2017, 2024)),
              aes(label = fmt1(rate)), vjust = -1, size = 3.5, show.legend = FALSE) +
    scale_colour_manual(values = c("East Malaysia" = phthalo, "Peninsular" = moon), name = NULL) +
    scale_x_continuous(breaks = 2017:2024) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.12))) +
    labs(title = paste0("East Malaysia's STD rate is ", gap_2024,
                        "% above Peninsular Malaysia, up from ", gap_2017, "% in 2017"),
         subtitle = "HIV, AIDS, syphilis and gonorrhoea per 100,000 people; East = Sabah, Sarawak, Labuan",
         x = NULL, y = "Cases per 100,000") +
    theme_dash()
}

# How many times higher each state's rate was in 2024 than in 2017
plot_growth_heatmap <- function() {
  g <- growth |>
    mutate(label = ifelse(reliable, paste0(sprintf("%.1f", growth_x), "x"), "n<30"),
           fill_val = ifelse(reliable, log2(pmax(growth_x, 0.25)), NA))
  syph_order <- g |> filter(disease == "syphilis") |>
    arrange(reliable, growth_x) |> pull(state)   # unreliable rows at the bottom
  g <- g |> mutate(state = factor(state, levels = syph_order))
  ggplot(g, aes(x = disease, y = state, fill = fill_val)) +
    geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = label, colour = !is.na(fill_val) & fill_val > 1.2),
              size = 3.4, show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = phthalo)) +
    scale_fill_gradient2(low = moon, mid = "#F6F5F1", high = phthalo, midpoint = 0,
                         na.value = "#E6E4DE", limits = c(-2, 2), oob = scales::squish,
                         breaks = c(-2, 0, 2), labels = c("0.25x", "no change", "4x"),
                         name = "Rate 2024 vs 2017") +
    scale_x_discrete(labels = disease_labels, position = "top") +
    labs(title = "Which states' rates grew the most since 2017?",
         subtitle = "Rate in 2024 divided by rate in 2017; grey (n<30) = fewer than 30 cases in 2017, too few to compare",
         x = NULL, y = NULL) +
    theme_dash() +
    theme(panel.grid = element_blank(), legend.position = "bottom",
          legend.key.width = unit(1.6, "cm"))
}


# ================== FORECASTING: ALL METHODS, ALL TESTS =================

# RMSE of every method, national and state, holdout and rolling-origin tests
plot_model_rmse_all <- function() {
  pf <- perf |>
    mutate(model = factor(model, levels = intersect(c("naive", "drift", "ets", "ridge", "xgb"),
                                                    unique(model))))
  ggplot(pf, aes(x = disease, y = RMSE, fill = model)) +
    geom_col(position = position_dodge(0.85), width = 0.8) +
    geom_text(aes(label = ifelse(rank == 1, "best", ""), group = model),
              position = position_dodge(0.85), vjust = -0.4, size = 2.8, colour = phthalo) +
    facet_grid(level ~ evaluation, scales = "free_y") +
    scale_x_discrete(labels = disease_labels) +
    scale_fill_manual(values = model_colours, labels = model_labels, name = NULL) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "No single method won everywhere",
         subtitle = "Forecast error (RMSE, per 100,000); lower is better; 'best' marks the winner for each disease",
         x = NULL, y = "RMSE") +
    theme_dash() +
    theme(strip.background = element_rect(fill = "#F6F5F1", colour = NA))
}


# ===================== SAVE ALL CHARTS (stand-alone run) =================
# Skipped when the dashboard sources this file (it sets in_dashboard <- TRUE).

if (!exists("in_dashboard") || !isTRUE(in_dashboard)) {
  plot_dir <- file.path(root, "dashboard/plots")
  dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)
  
  charts <- list(
    avg_by_disease    = list(plot_avg_by_disease,    9, 5.5),
    cases_by_year     = list(plot_cases_by_year,     9, 5.5),
    cases_by_state    = list(plot_cases_by_state,    9, 6.5),
    rate_by_year      = list(plot_rate_by_year,      9, 5),
    trend_incidence   = list(plot_trend_incidence,   9, 5.5),
    change_2017_2024  = list(plot_change_2017_2024,  9, 5.5),
    growth_index      = list(plot_growth_index,      9, 5.5),
    state_heatmap     = list(plot_state_heatmap,     9, 6.5),
    state_dumbbell    = list(plot_state_dumbbell,    9, 6.5),
    cluster_elbow     = list(plot_elbow,             9, 5),
    cluster_sil_k     = list(plot_silhouette_k,      9, 5),
    cluster_pca       = list(plot_cluster_pca,       9, 5.5),
    cluster_profile   = list(plot_cluster_profile,   9, 5.5),
    cluster_sil_state = list(plot_silhouette_states, 9, 5.5),
    forecast          = list(plot_forecast,         10, 6.5),
    model_rmse        = list(plot_rmse,              9, 5.5),
    model_mape        = list(plot_mape,              9, 5.5),
    news_mentions     = list(plot_mentions,          9, 5.5),
    news_vs_cases     = list(plot_news_vs_cases,     9, 5.5),
    news_top_words    = list(plot_top_words,         9, 5.5),
    news_mentions_yr  = list(plot_mentions_year,     9, 5),
    benchmark         = list(plot_benchmark,         9, 5),
    incidence_match   = list(plot_incidence_match,   9, 5.5),
    covid_change      = list(plot_covid_change,      9, 5.5),
    region_rate       = list(plot_region_rate,       9, 5.5),
    growth_heatmap    = list(plot_growth_heatmap,    9, 7.5),
    model_rmse_all    = list(plot_model_rmse_all,   10, 6.5)
  )
  
  for (nm in names(charts)) {
    p <- charts[[nm]][[1]]()
    base <- file.path(plot_dir, paste0("dash_", nm))
    ggsave(paste0(base, ".png"), p, width = charts[[nm]][[2]], height = charts[[nm]][[3]],
           dpi = 300, bg = "white")
    saveRDS(p, paste0(base, ".rds"))
  }
  
  png(file.path(plot_dir, "dash_news_wordcloud.png"), width = 7, height = 5.2,
      units = "in", res = 300, bg = "white")
  draw_wordcloud()
  dev.off()
  
  cat("Saved", length(charts) + 1, "dashboard charts to", plot_dir, "\n")
}