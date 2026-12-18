library(tidymodels)

test_that("classification neural network via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_three_class_data()

  set.seed(232)
  nnet_fit <-
    mlp(hidden_units = 2, learn_rate = 0.01, epochs = 2) %>%
    set_engine("brulee", class_weights = 1 / 2) %>%
    set_mode("classification") %>%
    fit(class ~ ., data = dat$train)
  expect_s3_class(nnet_fit, c("_brulee_mlp", "model_fit"))

  nnet_class_pred <- predict(nnet_fit, dat$test, type = "class")
  expect_s3_class(nnet_class_pred, "data.frame")
  expect_shape(nnet_class_pred, nrow = 2)
  expect_named(nnet_class_pred, ".pred_class")

  nnet_prob_pred <- predict(nnet_fit, dat$test, type = "prob")
  expect_s3_class(nnet_prob_pred, "data.frame")
  expect_shape(nnet_prob_pred, nrow = 2)
  expect_named(nnet_prob_pred, c(".pred_one", ".pred_two", ".pred_three"))
})

test_that("regression neural network via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_numeric_data()

  set.seed(2832)
  nnet_fit <-
    mlp(hidden_units = 2, learn_rate = 0.01, epochs = 2) %>%
    set_engine("brulee") %>%
    set_mode("regression") %>%
    fit(outcome ~ ., data = dat$train)
  expect_s3_class(nnet_fit, c("_brulee_mlp", "model_fit"))

  nnet_pred <- predict(nnet_fit, dat$test)
  expect_s3_class(nnet_pred, "data.frame")
  expect_shape(nnet_pred, nrow = 2)
  expect_named(nnet_pred, ".pred")
})

test_that("regression neural network via brulee tunes without notes", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_numeric_data()
  rs <- vfold_cv(dat$train)

  nnet_spec <-
    mlp(
      hidden_units = tune(),
      learn_rate = tune(),
      epochs = tune(),
      penalty = tune(),
      activation = tune()
    ) %>%
    set_engine("brulee", stop_iter = tune()) %>%
    set_mode("regression")

  nnet_param <-
    nnet_spec %>%
    extract_parameter_set_dials() %>%
    update(
      hidden_units = hidden_units(c(2, 5)),
      epochs = epochs(c(1, 10))
    )

  set.seed(682)
  nnet_res <-
    nnet_spec %>%
    tune_grid(outcome ~ ., rs, grid = 2, param_info = nnet_param)

  expect_shape(collect_notes(nnet_res), nrow = 0)
})

test_that("classification neural network (2 hidden layers) via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.3.3")
  skip_if_not(is_torch_working())

  dat <- brulee_three_class_data()

  set.seed(28132)
  nnet_fit <-
    mlp(hidden_units = 2, learn_rate = 0.01, epochs = 2) %>%
    set_engine(
      "brulee_two_layer",
      class_weights = 1 / 2,
      hidden_units_2 = 3,
      activation_2 = "elu"
    ) %>%
    set_mode("classification") %>%
    fit(class ~ ., data = dat$train)
  expect_s3_class(nnet_fit, c("_brulee_two_layer_mlp", "model_fit"))

  nnet_class_pred <- predict(nnet_fit, dat$test, type = "class")
  expect_s3_class(nnet_class_pred, "data.frame")
  expect_shape(nnet_class_pred, nrow = 2)
  expect_named(nnet_class_pred, ".pred_class")

  nnet_prob_pred <- predict(nnet_fit, dat$test, type = "prob")
  expect_s3_class(nnet_prob_pred, "data.frame")
  expect_shape(nnet_prob_pred, nrow = 2)
  expect_named(nnet_prob_pred, c(".pred_one", ".pred_two", ".pred_three"))
})

test_that("classification neural network (2 hidden layers) via brulee tunes without notes", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.3.3")
  skip_if_not(is_torch_working())

  dat <- brulee_binary_data()
  rs <- vfold_cv(dat$train)

  nnet_spec <-
    mlp(
      hidden_units = tune(),
      learn_rate = tune(),
      epochs = tune(),
      penalty = tune(),
      activation = tune()
    ) %>%
    set_engine(
      "brulee_two_layer",
      class_weights = tune(),
      hidden_units_2 = tune(),
      activation_2 = tune()
    ) %>%
    set_mode("classification")

  nnet_param <-
    nnet_spec %>%
    extract_parameter_set_dials() %>%
    update(
      hidden_units = hidden_units(c(2, 5)),
      hidden_units_2 = hidden_units_2(c(2, 5)),
      epochs = epochs(c(1, 10))
    )

  set.seed(28132)
  nnet_res <-
    nnet_spec %>%
    tune_grid(class ~ ., rs, grid = 2, param_info = nnet_param)

  expect_shape(collect_notes(nnet_res), nrow = 0)
})

test_that("regression neural network (2 hidden layers) via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.3.3")
  skip_if_not(is_torch_working())

  dat <- brulee_numeric_data()

  set.seed(2832)
  nnet_fit <-
    mlp(hidden_units = 2, learn_rate = 0.01, epochs = 2) %>%
    set_engine("brulee_two_layer", hidden_units_2 = 3, activation_2 = "elu") %>%
    set_mode("regression") %>%
    fit(outcome ~ ., data = dat$train)
  expect_s3_class(nnet_fit, c("_brulee_two_layer_mlp", "model_fit"))

  nnet_pred <- predict(nnet_fit, dat$test)
  expect_s3_class(nnet_pred, "data.frame")
  expect_shape(nnet_pred, nrow = 2)
  expect_named(nnet_pred, ".pred")
})
