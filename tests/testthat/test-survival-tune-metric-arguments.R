
test_that("metric inputs are checked for censored regression models", {
  skip_if_not_installed("censored")
  library(parsnip)
  library(workflows)
  library(yardstick)
  library(rsample)
  library(censored)

  stanford2$event_time <- Surv(stanford2$time, stanford2$status)
  stanford2 <- stanford2[, c("event_time", "age")]

  wflow <- workflow(event_time ~ age, survival_reg())
  sr_spec <- survival_reg(dist = tune())
  wflow_tune <- workflow(event_time ~ age, sr_spec)

  set.seed(1)
  split <- initial_split(stanford2)
  rs <- vfold_cv(stanford2)

  # ------------------------------------------------------------------------------
  # setup metric sets

  met_srv <- metric_set(concordance_survival)
  met_reg <- metric_set(rmse)
  met_cls <- metric_set(brier_class)

  # ------------------------------------------------------------------------------
  # check inputs

  expect_snapshot(check_metrics_arg(NULL, wflow), variant = tune_dev_variant())

  expect_snapshot(check_metrics_arg(met_reg, wflow), error = TRUE, variant = tune_dev_variant())
  expect_snapshot(check_metrics_arg(met_cls, wflow), error = TRUE, variant = tune_dev_variant())
  expect_snapshot(check_metrics_arg(met_srv, wflow), variant = tune_dev_variant())

  # ------------------------------------------------------------------------------
  # resampling

  expect_snapshot(fit_resamples(wflow, rs, metrics = met_cls), error = TRUE, variant = tune_dev_variant())
  expect_snapshot(fit_resamples(wflow, rs, metrics = met_reg), error = TRUE, variant = tune_dev_variant())

  # ------------------------------------------------------------------------------
  # tuning

  expect_snapshot(tune_grid(wflow_tune, rs, metrics = met_cls), error = TRUE, variant = tune_dev_variant())
  expect_snapshot(tune_grid(wflow_tune, rs, metrics = met_reg), error = TRUE, variant = tune_dev_variant())

  expect_snapshot(tune_bayes(wflow_tune, rs, metrics = met_cls), error = TRUE, variant = tune_dev_variant())
  expect_snapshot(tune_bayes(wflow_tune, rs, metrics = met_reg), error = TRUE, variant = tune_dev_variant())

  # ------------------------------------------------------------------------------
  # final fit

  expect_snapshot(last_fit(wflow, split, metrics = met_cls), error = TRUE, variant = tune_dev_variant())
  expect_snapshot(last_fit(wflow, split, metrics = met_reg), error = TRUE, variant = tune_dev_variant())

})


