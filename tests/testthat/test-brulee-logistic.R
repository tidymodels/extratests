library(tidymodels)

test_that("logistic regression via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_binary_data()

  set.seed(2832)
  glm_fit <-
    logistic_reg() %>%
    set_engine("brulee", epochs = 2, class_weights = 1 / 2) %>%
    fit(class ~ ., data = dat$train)
  expect_s3_class(glm_fit, c("_brulee_logistic_reg", "model_fit"))

  glm_class_pred <- predict(glm_fit, dat$test, type = "class")
  expect_s3_class(glm_class_pred, "data.frame")
  expect_shape(glm_class_pred, nrow = 2)
  expect_named(glm_class_pred, ".pred_class")

  glm_prob_pred <- predict(glm_fit, dat$test, type = "prob")
  expect_s3_class(glm_prob_pred, "data.frame")
  expect_shape(glm_prob_pred, nrow = 2)
  expect_named(glm_prob_pred, c(".pred_one", ".pred_two"))
})

test_that("logistic regression via brulee tunes without notes", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_binary_data()
  rs <- vfold_cv(dat$train)

  lr_spec <-
    logistic_reg(penalty = tune(), mixture = tune()) %>%
    set_engine(
      "brulee",
      epochs = tune(),
      learn_rate = tune(),
      stop_iter = tune(),
      class_weights = tune()
    ) %>%
    set_mode("classification")

  lr_param <-
    lr_spec %>%
    extract_parameter_set_dials() %>%
    update(epochs = epochs(c(1, 10)))

  set.seed(473)
  lr_res <-
    lr_spec %>%
    tune_grid(class ~ ., rs, grid = 2, param_info = lr_param)

  expect_shape(collect_notes(lr_res), nrow = 0)
})
