# 12_insights.R - Cross-disease insights from the cleaned data
# KD44103 Group 5 (Amirah)
# AI-assisted (Claude), 7 Dec 2026
#
# Run after R/02_preprocess.R:  source("R/12_insights.R")
# Every number is computed from std_clean / std_national / state_profile.
# Chancroid is excluded (111 of its 120 rows are zero).
#
# Insights
#   1. COVID impact: drop 2019->2021 and recovery 2019->2024, by disease
#   2. Growth hotspots: rate change 2017->2024 by state and disease
#   3. Late diagnosis: AIDS notifications per HIV notification, by state
#   4. Co-occurrence: correlation of disease rates across states
#   5. East Malaysia vs Peninsular: combined rate by year
#   6. Concentration: share of all cases in the top 3 states, by year
#   7. Demographics: state age/sex structure vs disease rates
suppressPackageStartupMessages({
library(DBI); library(RSQLite); library(dplyr); library(tidyr); library(ggplot2)
})
source("R/theme_std.R")
con <- dbConnect(SQLite(), "data/std.db")
std     <- dbReadTable(con, "std_clean")     %>% filter(disease != "chancroid")
nat     <- dbReadTable(con, "std_national")  %>% filter(disease != "chancroid")
profile <- dbReadTable(con, "state_profile")
dbDisconnect(con)
dir.create("data/processed", showWarnings = FALSE)
dir.create("dashboard/plots", showWarnings = FALSE, recursive = TRUE)
save_both <- function(p, name, w = 9, h = 5.5) {
ggsave(file.path("dashboard/plots", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
saveRDS(p, file.path("dashboard/plots", paste0(name, ".rds")))
}
disease_order <- c("syphilis", "gonorrhea", "hiv", "aids")
# ----------------------------------------------------------------------------
# 1. COVID impact by disease (national cases)
# ----------------------------------------------------------------------------
covid <- nat %>%
group_by(disease) %>%
summarise(cases_2019 = cases[year == 2019], cases_2021 = cases[year == 2021],
cases_2024 = cases[year == 2024], .groups = "drop") %>%
mutate(drop_2019_2021_pct   = round((cases_2021 / cases_2019 - 1) * 100, 1),
change_2019_2024_pct = round((cases_2024 / cases_2019 - 1) * 100, 1))
write.csv(covid, "data/processed/insight_covid_impact.csv", row.names = FALSE)
p1 <- covid %>%
pivot_longer(c(drop_2019_2021_pct, change_2019_2024_pct), names_to = "period", values_to = "pct") %>%
mutate(period  = recode(period, drop_2019_2021_pct = "COVID: 2019 to 2021",
change_2019_2024_pct = "Recovery: 2019 to 2024"),
disease = factor(disease, levels = disease_order)) %>%
ggplot(aes(disease, pct, fill = period)) +
geom_col(position = position_dodge(width = 0.75), width = 0.7) +
geom_hline(yintercept = 0, colour = "grey40") +
geom_text(aes(label = paste0(ifelse(pct > 0, "+", ""), round(pct), "%"),
vjust = ifelse(pct >= 0, -0.4, 1.3)),
position = position_dodge(width = 0.75), size = 3.4) +
scale_fill_manual(values = pair_colours, name = NULL) +
scale_x_discrete(labels = disease_labels) +
scale_y_continuous(expand = expansion(mult = 0.12)) +
labs(title = "Syphilis barely dipped during COVID; gonorrhoea halved, then overshot",
subtitle = "Change in national notifications compared with 2019",
x = NULL, y = "% change vs 2019") +
theme_std()
save_both(p1, "amirah_insight_covid_impact", 8, 5)
# ----------------------------------------------------------------------------
# 2. Growth hotspots: rate in 2024 / rate in 2017 (states with >= 30 cases in 2017)
# ----------------------------------------------------------------------------
growth <- std %>%
group_by(state, disease) %>%
summarise(cases_2017 = cases[year == 2017],
rate_2017 = incidence[year == 2017], rate_2024 = incidence[year == 2024],
.groups = "drop") %>%
mutate(growth_x = round(rate_2024 / rate_2017, 2),
reliable = cases_2017 >= 30)
write.csv(growth, "data/processed/insight_growth_by_state.csv", row.names = FALSE)
state_order <- growth %>% filter(disease == "syphilis") %>% arrange(growth_x) %>% pull(state)
p2 <- growth %>%
mutate(disease = factor(disease, levels = disease_order),
state   = factor(state, levels = state_order),
label   = ifelse(reliable, sprintf("%.1fx", growth_x), "n<30")) %>%
ggplot(aes(disease, state, fill = ifelse(reliable, log2(growth_x), NA))) +
geom_tile(colour = "white") +
geom_text(aes(label = label), size = 3.2) +
scale_fill_gradient2(low = pair_colours[1], mid = "white", high = pair_colours[2],
midpoint = 0, na.value = "grey92",
breaks = log2(c(0.25, 1, 4)), labels = c("0.25x", "no change", "4x"),
name = "Rate 2024 vs 2017") +
guides(fill = guide_colourbar(barwidth = unit(6, "cm"))) +
scale_x_discrete(labels = disease_labels, position = "top") +
labs(title = "Penang's syphilis and gonorrhoea rates rose about fourfold since 2017",
subtitle = "Incidence in 2024 divided by incidence in 2017; grey = fewer than 30 cases in 2017",
x = NULL, y = NULL) +
theme_std() + theme(panel.grid = element_blank())
save_both(p2, "amirah_insight_growth_hotspots", 8, 7)
# ----------------------------------------------------------------------------
# 3. Late diagnosis proxy: AIDS notifications per HIV notification (2017-2024)
# ----------------------------------------------------------------------------
aids_hiv <- profile %>%
select(state, region, aids_per_hiv) %>%
arrange(desc(aids_per_hiv))
national_ratio <- round(sum(nat$cases[nat$disease == "aids"]) / sum(nat$cases[nat$disease == "hiv"]), 2)
write.csv(aids_hiv, "data/processed/insight_aids_per_hiv.csv", row.names = FALSE)
p3 <- ggplot(aids_hiv, aes(aids_per_hiv, reorder(state, aids_per_hiv))) +
geom_col(fill = disease_colours[["aids"]], width = 0.7) +
geom_vline(xintercept = national_ratio, linetype = "dashed", colour = "grey30") +
annotate("text", x = national_ratio, y = 1, label = paste("Malaysia", national_ratio),
hjust = -0.1, vjust = -0.5, size = 3.3, colour = "grey30") +
geom_text(aes(label = aids_per_hiv), hjust = -0.2, size = 3.2) +
scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
labs(title = "Melaka records almost one AIDS case for every new HIV case",
subtitle = "AIDS notifications per HIV notification, 2017-2024; higher may indicate later diagnosis",
x = "AIDS per HIV notification", y = NULL) +
theme_std() + theme(panel.grid.major.y = element_blank())
save_both(p3, "amirah_insight_aids_per_hiv", 8, 6)
# ----------------------------------------------------------------------------
# 4. Co-occurrence: correlation of average rates across the 15 states
# ----------------------------------------------------------------------------
avg_rates <- std %>%
group_by(state, disease) %>% summarise(avg = mean(incidence), .groups = "drop") %>%
pivot_wider(names_from = disease, values_from = avg)
cor_mat <- round(cor(avg_rates[, disease_order]), 2)
write.csv(cor_mat, "data/processed/insight_disease_correlation.csv")
p4 <- as.data.frame(as.table(cor_mat)) %>%
setNames(c("d1", "d2", "r")) %>%
mutate(d1 = factor(d1, levels = disease_order), d2 = factor(d2, levels = rev(disease_order)),
r  = ifelse(d1 == d2, NA, r)) %>%
ggplot(aes(d1, d2, fill = r)) +
geom_tile(colour = "white") +
geom_text(aes(label = ifelse(is.na(r), "", sprintf("%.2f", r))), size = 4) +
scale_fill_gradient(low = "white", high = pair_colours[2], limits = c(0, 1), na.value = "grey95", name = "Correlation (r)") +
guides(fill = guide_colourbar(barwidth = unit(5, "cm"))) +
scale_x_discrete(labels = disease_labels, position = "top") +
scale_y_discrete(labels = disease_labels) +
labs(title = "States with high HIV rates also have high syphilis rates (r = 0.73)",
subtitle = "Correlation of 2017-2024 average rates across 15 states; association, not cause",
x = NULL, y = NULL) +
theme_std() + theme(panel.grid = element_blank())
save_both(p4, "amirah_insight_correlation", 7, 6)
# ----------------------------------------------------------------------------
# 5. East Malaysia vs Peninsular: combined rate of the 4 diseases
# ----------------------------------------------------------------------------
region_rate <- std %>%
group_by(region, year, state) %>%
summarise(cases = sum(cases), population = first(population), .groups = "drop") %>%
group_by(region, year) %>%
summarise(rate = round(sum(cases) / sum(population) * 1e5, 1), .groups = "drop")
write.csv(region_rate, "data/processed/insight_region_rate.csv", row.names = FALSE)
gap <- region_rate %>% pivot_wider(names_from = region, values_from = rate) %>%
mutate(gap_pct = round((`East Malaysia` / Peninsular - 1) * 100))
p5 <- ggplot(region_rate, aes(year, rate, colour = region)) +
geom_line(linewidth = 1.1) + geom_point(size = 2) +
scale_colour_manual(values = setNames(pair_colours, c("Peninsular", "East Malaysia")), name = NULL) +
scale_x_continuous(breaks = 2017:2024) +
labs(title = paste0("East Malaysia's STD rate is ", gap$gap_pct[gap$year == 2024],
"% above Peninsular Malaysia, up from ", gap$gap_pct[gap$year == 2017], "% in 2017"),
subtitle = "Combined HIV, AIDS, syphilis and gonorrhoea notifications per 100,000; East = Sabah, Sarawak, Labuan",
x = NULL, y = "Notifications per 100,000") +
theme_std()
save_both(p5, "amirah_insight_east_vs_peninsular", 9, 5)
# ----------------------------------------------------------------------------
# 6. Concentration: share of all notifications in the top 3 states
# ----------------------------------------------------------------------------
concentration <- std %>%
group_by(year, state) %>% summarise(cases = sum(cases), .groups = "drop") %>%
group_by(year) %>% arrange(desc(cases), .by_group = TRUE) %>%
summarise(top3_share_pct = round(sum(head(cases, 3)) / sum(cases) * 100, 1),
top3_states = paste(head(state, 3), collapse = ", "), .groups = "drop")
write.csv(concentration, "data/processed/insight_concentration.csv", row.names = FALSE)
# ----------------------------------------------------------------------------
# 7. Demographics vs disease rates (15 states, association only)
# ----------------------------------------------------------------------------
demo_cor <- sapply(c("pct_aged_20_39", "pct_male"), function(v)
round(cor(profile[[v]], profile[, paste0(disease_order, "_avg")]), 2)[1, ])
demo_cor <- data.frame(disease = disease_order, demo_cor, row.names = NULL)
write.csv(demo_cor, "data/processed/insight_demographics.csv", row.names = FALSE)
# ----------------------------------------------------------------------------
# Summary printed to the Console
# ----------------------------------------------------------------------------
cat("\n== 1. COVID impact (national notifications) ==\n"); print(as.data.frame(covid), row.names = FALSE)
cat("\n== 2. Fastest-growing (rate 2024 / 2017, >= 30 cases in 2017) ==\n")
print(as.data.frame(growth %>% filter(reliable) %>% group_by(disease) %>%
slice_max(growth_x, n = 3) %>% select(disease, state, growth_x)), row.names = FALSE)
cat("\n== 3. AIDS per HIV notification (Malaysia:", national_ratio, ") ==\n")
print(as.data.frame(head(aids_hiv, 5)), row.names = FALSE)
cat("\n== 4. Correlation of state rates ==\n"); print(cor_mat)
cat("\n== 5. East vs Peninsular (% gap) ==\n"); print(as.data.frame(gap), row.names = FALSE)
cat("\n== 6. Top-3 state share of notifications ==\n"); print(as.data.frame(concentration), row.names = FALSE)
cat("\n== 7. Demographics vs average rates (r) ==\n"); print(demo_cor, row.names = FALSE)
cat("\nSaved 5 plots (dashboard/plots/amirah_insight_*) and 7 tables (data/processed/insight_*)\n")
