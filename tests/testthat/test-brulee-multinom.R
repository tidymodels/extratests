library(tidymodels)

test_that("multinomial regression via brulee fits and predicts", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_three_class_data()

  set.seed(2832)
  mnl_fit <-
    multinom_reg() %>%
    set_engine("brulee", epochs = 2, class_weights = 1 / 2) %>%
    fit(class ~ ., data = dat$train)
  expect_s3_class(mnl_fit, c("_brulee_multinom_reg", "model_fit"))

  mnl_class_pred <- predict(mnl_fit, dat$test, type = "class")
  expect_s3_class(mnl_class_pred, "data.frame")
  expect_shape(mnl_class_pred, nrow = 2)
  expect_named(mnl_class_pred, ".pred_class")

  mnl_prob_pred <- predict(mnl_fit, dat$test, type = "prob")
  expect_s3_class(mnl_prob_pred, "data.frame")
  expect_shape(mnl_prob_pred, nrow = 2)
  expect_named(mnl_prob_pred, c(".pred_one", ".pred_two", ".pred_three"))
})

test_that("multinomial regression via brulee tunes without notes", {
  skip_if_not_installed("torch")
  skip_if_not_installed("parsnip", minimum_version = "1.2.0")
  skip_if_not(is_torch_working())

  dat <- brulee_three_class_data()
  rs <- vfold_cv(dat$train)

  mnl_spec <-
    multinom_reg(penalty = tune(), mixture = tune()) %>%
    set_engine(
      "brulee",
      epochs = tune(),
      learn_rate = tune(),
      stop_iter = tune(),
      class_weights = tune()
    ) %>%
    set_mode("classification")

  mnl_param <-
    mnl_spec %>%
    extract_parameter_set_dials() %>%
    update(epochs = epochs(c(1, 10)))

  set.seed(217)
  mnl_res <-
    mnl_spec %>%
    tune_grid(class ~ ., rs, grid = 2, param_info = mnl_param)

  expect_shape(collect_notes(mnl_res), nrow = 0)
})
