library(tidymodels)

test_that("linear regression via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_numeric_data()

  set.seed(2832)
  ols_fit <-
    linear_reg() %>%
    set_engine("brulee", epochs = 2) %>%
    fit(outcome ~ ., data = dat$train)
  expect_s3_class(ols_fit, c("_brulee_linear_reg", "model_fit"))

  ols_pred <- predict(ols_fit, dat$test)
  expect_s3_class(ols_pred, "data.frame")
  expect_shape(ols_pred, nrow = 2)
  expect_named(ols_pred, ".pred")
})

test_that("linear regression via brulee tunes without notes", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_numeric_data()
  rs <- vfold_cv(dat$train)

  lr_spec <-
    linear_reg(penalty = tune(), mixture = tune()) %>%
    set_engine(
      "brulee",
      epochs = tune(),
      learn_rate = tune(),
      stop_iter = tune()
    ) %>%
    set_mode("regression")

  lr_param <-
    lr_spec %>%
    extract_parameter_set_dials() %>%
    update(epochs = epochs(c(1, 10)))

  set.seed(487)
  lr_res <-
    lr_spec %>%
    tune_grid(outcome ~ ., rs, grid = 2, param_info = lr_param)

  expect_shape(collect_notes(lr_res), nrow = 0)
})
