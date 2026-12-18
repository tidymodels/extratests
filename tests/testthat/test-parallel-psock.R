library(testthat)
suppressPackageStartupMessages(library(discrim))
library(themis)
library(tidymodels)
library(modeldata)
library(future)
data(two_class_dat)

# ------------------------------------------------------------------------------

discrim_mod <- discrim_linear() %>%
  set_engine("MASS")
set.seed(123)
folds <- vfold_cv(two_class_dat)


test_that('LDA parallel test', {
  plan(multisession, workers = 2)
  withr::defer(plan(sequential))

  expect_no_error(
    res <- fit_resamples(discrim_mod, Class ~ ., folds)
  )

  expect_all_equal(purrr::map_int(res$.notes, nrow), 0L)
})

# ------------------------------------------------------------------------------

rec <-
  recipe(Class ~ ., data = two_class_dat) %>%
  step_smote(Class)

discrim_wflow <-
  workflow() %>%
  add_model(discrim_mod) %>%
  add_recipe(rec)

test_that('recipe-adjacent parallel test', {
  plan(multisession, workers = 2)
  withr::defer(plan(sequential))

  expect_no_error(
    res <- fit_resamples(discrim_wflow, folds)
  )

  expect_all_equal(purrr::map_int(res$.notes, nrow), 0L)
})
