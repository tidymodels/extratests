library(testthat)
library(tidymodels)
library(modeldata)
library(future)
data(two_class_dat)

# ------------------------------------------------------------------------------

rf_spec <-
  rand_forest(trees = 25) %>%
  set_engine("ranger") %>%
  set_mode("classification")

set.seed(123)
folds <- vfold_cv(two_class_dat)

test_that('parallel seeds', {
  plan(multisession, workers = 2)
  withr::defer(plan(sequential))

  set.seed(1)
  res_1 <- fit_resamples(rf_spec, Class ~ ., folds)
  expect_identical(nrow(res_1$.notes[[1]]), 0L)

  set.seed(1)
  res_2 <- fit_resamples(rf_spec, Class ~ ., folds)
  expect_identical(nrow(res_2$.notes[[1]]), 0L)

  expect_identical(
    collect_metrics(res_1),
    collect_metrics(res_2)
  )
})
