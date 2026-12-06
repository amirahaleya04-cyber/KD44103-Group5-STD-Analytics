# AI-assisted (Claude), Dec 2026
library(DBI); library(dplyr); library(forecast); library(sparklyr)
run_forecast <- function(dis, sc, test_years = 2023:2024) {
  con <- dbConnect(RSQLite::SQLite(), "data/std.db")
  d <- dbReadTable(con, "std_clean") %>% filter(disease == dis)
  dbDisconnect(con)
  train <- filter(d, !year %in% test_years)
  test  <- filter(d, year %in% test_years)
  h <- length(test_years)
  # 1. Naive and ETS: one series per state
  local <- lapply(split(train, train$state), function(s) {
    s <- arrange(s, year)
    y <- ts(s$incidence, start = min(s$year))
    ets_fc <- tryCatch(as.numeric(forecast(ets(y), h = h)$mean),
                       error = function(e) rep(tail(s$incidence, 1), h))
    data.frame(state = s$state[1], year = test_years,
               naive = tail(s$incidence, 1), ets = ets_fc)
  }) %>% bind_rows()
  # 2. Linear regression in Spark MLlib: year trend + state effect
  train_sdf <- copy_to(sc, train, "train_sdf", overwrite = TRUE)
  test_sdf  <- copy_to(sc, test,  "test_sdf",  overwrite = TRUE)
  model <- ml_linear_regression(train_sdf, incidence ~ year + state)
  spark_pred <- ml_predict(model, test_sdf) %>%
    select(state, year, spark_lm = prediction) %>% collect()
  # 3. Compare with actual values
  preds <- test %>% select(state, year, actual = incidence) %>%
    left_join(local, by = c("state", "year")) %>%
    left_join(spark_pred, by = c("state", "year")) %>%
    tidyr::pivot_longer(c(naive, ets, spark_lm), names_to = "model", values_to = "predicted")
  metrics <- preds %>% group_by(model) %>% summarise(
    RMSE = sqrt(mean((actual - predicted)^2)),
    MAE  = mean(abs(actual - predicted)),
    MAPE = mean(abs((actual - predicted) / actual)[actual > 0]) * 100,
    .groups = "drop") %>% mutate(disease = dis) %>% arrange(RMSE)
  list(predictions = mutate(preds, disease = dis), metrics = metrics)
}
