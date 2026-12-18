library(testthat)
library(parsnip)

R_version_too_small_for_glmnet <- utils::compareVersion(
  '3.6.0',
  as.character(getRversion())
) >
  0
skip_if(R_version_too_small_for_glmnet)

test_that('glmnet execution error', {
  skip_if_not_installed("glmnet")

  data("hpc_data", package = "modeldata", envir = rlang::current_env())
  hpc <- hpc_data[1:150, c(2:5, 8)]

  hpc_basic <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)

  # this error/test is not glmnet-specific,
  # the error comes from `parsnip::.convert_form_to_xy_fit()`
  hpc_bad_form <- as.formula(class ~ nonexistent_variable)
  expect_snapshot(
    error = TRUE,
    fit(
      hpc_basic,
      hpc_bad_form,
      data = hpc
    )
  )
})

test_that("glmnet model object", {
  skip_if_not_installed("glmnet")

  hpc <- hpc_data[1:150, c(2:5, 8)]
  hpc_x <- model.matrix(~ log(compounds) + class, data = hpc)[, -1]
  hpc_y <- hpc$input_fields

  exp_fit <- glmnet::glmnet(
    x = hpc_x,
    y = hpc_y,
    family = "gaussian",
    alpha = 0.3,
    nlambda = 15
  )

  lm_spec <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  expect_no_error(
    f_fit <- fit(lm_spec, input_fields ~ log(compounds) + class, data = hpc)
  )
  expect_no_error(
    xy_fit <- fit_xy(lm_spec, x = hpc_x, y = hpc_y)
  )

  expect_identical(f_fit$fit, xy_fit$fit)
  # removing call element
  expect_identical(f_fit$fit[-11], exp_fit[-11])
})

test_that("glmnet prediction: type numeric", {
  skip_if_not_installed("glmnet")

  hpc <- hpc_data[1:150, c(2:5, 8)]
  hpc_x <- model.matrix(~ log(compounds) + class, data = hpc)[, -1]
  hpc_y <- hpc$input_fields

  exp_fit <- glmnet::glmnet(
    x = hpc_x,
    y = hpc_y,
    family = "gaussian",
    alpha = 0.3,
    nlambda = 15
  )
  exp_pred <- predict(exp_fit, hpc_x, s = 0.1)

  lm_spec <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  f_fit <- fit(lm_spec, input_fields ~ log(compounds) + class, data = hpc)
  xy_fit <- fit_xy(lm_spec, x = hpc_x, y = hpc_y)

  f_pred <- predict(f_fit, hpc)
  xy_pred <- predict(xy_fit, hpc_x)
  expect_identical(f_pred, xy_pred)
  expect_identical(f_pred$.pred, as.vector(exp_pred))

  # check format
  expect_s3_class(f_pred, "tbl_df")
  expect_identical(names(f_pred), ".pred")
  expect_identical(nrow(f_pred), nrow(hpc))

  # single prediction
  f_pred_1 <- predict(f_fit, hpc[1, ])
  expect_identical(nrow(f_pred_1), 1L)
  xy_pred_1 <- predict(xy_fit, hpc_x[1, , drop = FALSE])
  expect_identical(nrow(xy_pred_1), 1L)
})

test_that('glmnet prediction: column order of `new_data` irrelevant', {
  skip_if_not_installed("glmnet")

  data("hpc_data", package = "modeldata", envir = rlang::current_env())
  hpc <- hpc_data[1:150, c(2:5, 8)]

  hpc_basic <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  num_pred <- c("compounds", "iterations", "num_pending")

  res_xy <- fit_xy(hpc_basic, x = hpc[, num_pred], y = hpc$input_fields)

  expect_identical(
    predict(res_xy, hpc[1:5, sample(num_pred)]),
    predict(res_xy, hpc[1:5, num_pred])
  )
})

test_that("glmnet prediction: type raw", {
  skip_if_not_installed("glmnet")

  hpc <- hpc_data[1:150, c(2:5, 8)]
  hpc_x <- model.matrix(~ log(compounds) + class, data = hpc)[, -1]
  hpc_y <- hpc$input_fields

  exp_fit <- glmnet::glmnet(
    x = hpc_x,
    y = hpc_y,
    family = "gaussian",
    alpha = 0.3,
    nlambda = 15
  )
  exp_pred <- predict(exp_fit, hpc_x, s = 0.1)

  lm_spec <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  f_fit <- fit(lm_spec, input_fields ~ log(compounds) + class, data = hpc)
  xy_fit <- fit_xy(lm_spec, x = hpc_x, y = hpc_y)

  f_pred <- predict(f_fit, hpc, type = "raw")
  xy_pred <- predict(xy_fit, hpc_x, type = "raw")
  expect_identical(f_pred, xy_pred)
  expect_identical(f_pred, exp_pred)

  # single prediction
  f_pred_1 <- predict(f_fit, hpc[1, ], type = "raw")
  expect_identical(nrow(f_pred_1), 1L)
  xy_pred_1 <- predict(xy_fit, hpc_x[1, , drop = FALSE], type = "raw")
  expect_identical(nrow(xy_pred_1), 1L)
})

test_that("formula interface can deal with missing values", {
  skip_if_not_installed("glmnet")

  hpc <- hpc_data[1:150, c(2:5, 8)]

  hpc$compounds[1] <- NA

  lm_spec <- linear_reg(penalty = 0.123) %>% set_engine("glmnet")
  f_fit <- fit(lm_spec, input_fields ~ log(compounds) + class, data = hpc)

  f_pred <- predict(f_fit, hpc)
  expect_identical(nrow(f_pred), nrow(hpc))
  expect_identical(f_pred$.pred[1], NA_real_)
})

test_that("glmnet multi_predict(): type numeric", {
  skip_if_not_installed("glmnet")

  hpc <- hpc_data[1:150, c(2:5, 8)]
  hpc_x <- model.matrix(~ log(compounds) + class, data = hpc)[, -1]
  hpc_y <- hpc$input_fields

  penalty_values <- c(0.01, 0.1)

  exp_fit <- glmnet::glmnet(
    x = hpc_x,
    y = hpc_y,
    family = "gaussian",
    alpha = 0.3
  )
  exp_pred <- predict(exp_fit, hpc_x, s = penalty_values)

  lm_spec <- linear_reg(penalty = 0.123, mixture = 0.3) %>% set_engine("glmnet")
  f_fit <- fit(lm_spec, input_fields ~ log(compounds) + class, data = hpc)
  xy_fit <- fit_xy(lm_spec, x = hpc_x, y = hpc_y)

  expect_true(has_multi_predict(xy_fit))
  expect_identical(multi_predict_args(xy_fit), "penalty")

  f_pred <- multi_predict(
    f_fit,
    hpc,
    type = "numeric",
    penalty = penalty_values
  )
  xy_pred <- multi_predict(
    xy_fit,
    hpc_x,
    type = "numeric",
    penalty = penalty_values
  )
  expect_identical(f_pred, xy_pred)

  f_pred_001 <- f_pred %>%
    tidyr::unnest(cols = .pred) %>%
    dplyr::filter(penalty == 0.01) %>%
    dplyr::pull(.pred)
  f_pred_01 <- f_pred %>%
    tidyr::unnest(cols = .pred) %>%
    dplyr::filter(penalty == 0.1) %>%
    dplyr::pull(.pred)
  expect_identical(f_pred_001, unname(exp_pred[, 1]))
  expect_identical(f_pred_01, unname(exp_pred[, 2]))

  # check format
  expect_s3_class(f_pred, "tbl_df")
  expect_identical(names(f_pred), ".pred")
  expect_identical(nrow(f_pred), nrow(hpc))
  expect_all_equal(purrr::map(f_pred$.pred, dim), list(c(2, 2)))
  expect_all_equal(purrr::map(f_pred$.pred, names), list(c("penalty", ".pred")))

  # single prediction
  f_pred_1 <- multi_predict(
    f_fit,
    hpc[1, ],
    type = "numeric",
    penalty = penalty_values
  )
  xy_pred_1 <- multi_predict(
    xy_fit,
    hpc_x[1, , drop = FALSE],
    type = "numeric",
    penalty = penalty_values
  )
  expect_identical(f_pred_1, xy_pred_1)
  expect_identical(nrow(f_pred_1), 1L)
  expect_identical(nrow(f_pred_1$.pred[[1]]), 2L)
})

test_that("glmnet multi_predict(): type NULL", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("parsnip", minimum_version = "1.0.4.9002")

  data("hpc_data", package = "modeldata", envir = rlang::current_env())
  hpc <- hpc_data[1:150, c(2:5, 8)]

  spec <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  f_fit <- fit(spec, input_fields ~ log(compounds) + class, data = hpc)

  pred <- predict(f_fit, hpc[1:5, ])
  pred_numeric <- predict(f_fit, hpc[1:5, ], type = "numeric")
  expect_identical(pred, pred_numeric)

  mpred <- multi_predict(f_fit, hpc[1:5, ])
  mpred_numeric <- multi_predict(f_fit, hpc[1:5, ], type = "numeric")
  expect_identical(mpred, mpred_numeric)
})

test_that('multi_predict() with default or single penalty value', {
  skip_if_not_installed("glmnet")

  hpc <- hpc_data[1:150, c(2:5, 8)]
  hpc_x <- model.matrix(~ log(compounds) + class, data = hpc)[, -1]
  hpc_y <- hpc$input_fields

  exp_fit <- glmnet::glmnet(
    x = hpc_x,
    y = hpc_y,
    family = "gaussian",
    alpha = 0.3
  )

  lm_spec <- linear_reg(penalty = 0.123, mixture = 0.3) %>% set_engine("glmnet")
  f_fit <- fit(lm_spec, input_fields ~ log(compounds) + class, data = hpc)
  xy_fit <- fit_xy(lm_spec, x = hpc_x, y = hpc_y)

  # Can deal with single penalty value
  expect_no_error(
    f_pred <- multi_predict(f_fit, new_data = hpc, penalty = 0.1),
  )
  expect_no_error(
    xy_pred <- multi_predict(xy_fit, new_data = hpc_x, penalty = 0.1),
  )
  expect_identical(f_pred, xy_pred)
  exp_pred <- predict(exp_fit, hpc_x, s = 0.1)
  f_pred_01 <- f_pred %>%
    tidyr::unnest(cols = .pred) %>%
    dplyr::pull(.pred)
  expect_identical(f_pred_01, unname(exp_pred[, 1]))

  # Can predict using default penalty. See #108
  expect_no_error(
    f_pred <- multi_predict(f_fit, new_data = hpc),
  )
  expect_no_error(
    xy_pred <- multi_predict(xy_fit, new_data = hpc_x),
  )
  expect_identical(f_pred, xy_pred)
  exp_pred <- predict(exp_fit, hpc_x, s = 0.123)
  f_pred_0123 <- f_pred %>%
    tidyr::unnest(cols = .pred) %>%
    dplyr::pull(.pred)
  expect_identical(f_pred_0123, unname(exp_pred[, 1]))
})

test_that('error traps', {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("parsnip", minimum_version = "1.6.0.9001")

  expect_snapshot(error = TRUE, {
    linear_reg(penalty = 0.01) %>%
      set_engine("glmnet") %>%
      fit(mpg ~ ., data = mtcars[-(1:4), ]) %>%
      predict(mtcars[-(1:4), ], penalty = 0:1)
  })
  expect_snapshot(error = TRUE, {
    linear_reg() %>%
      set_engine("glmnet") %>%
      fit(mpg ~ ., data = mtcars[-(1:4), ])
  })
  expect_snapshot(error = TRUE, {
    linear_reg(penalty = 0.01) %>%
      set_engine("glmnet") %>%
      fit(mpg ~ ., data = mtcars) %>%
      multi_predict(mtcars, type = "class")
  })
})

test_that("base-R families: type numeric", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("parsnip", minimum_version = "1.0.4.9002")

  data("hpc_data", package = "modeldata", envir = rlang::current_env())
  hpc <- hpc_data[1:150, c(2:5, 8)]

  # quasi() as an example for a base-R family
  spec <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15, family = stats::quasi())
  f_fit <- fit(spec, input_fields ~ log(compounds) + class, data = hpc)

  expect_true(has_multi_predict(f_fit))
  expect_identical(multi_predict_args(f_fit), "penalty")

  pred <- predict(f_fit, hpc[1:5, ], type = "numeric")
  pred_005 <- predict(f_fit, hpc[1:5, ], type = "numeric", penalty = 0.05)
  mpred <- multi_predict(f_fit, hpc[1:5, ], type = "numeric")
  mpred_005 <- multi_predict(
    f_fit,
    hpc[1:5, ],
    type = "numeric",
    penalty = 0.05
  )

  expect_identical(names(pred), ".pred")
  expect_all_equal(purrr::map(mpred$.pred, names), list(c("penalty", ".pred")))
  expect_identical(
    pred$.pred,
    mpred %>% tidyr::unnest(cols = .pred) %>% pull(.pred)
  )
  expect_identical(
    pred_005$.pred,
    mpred_005 %>% tidyr::unnest(cols = .pred) %>% pull(.pred)
  )

  mpred <- multi_predict(
    f_fit,
    hpc[1:5, ],
    type = "numeric",
    penalty = c(0.05, 0.1)
  )

  expect_all_equal(purrr::map(mpred$.pred, dim), list(c(2, 2)))
})

test_that("base-R families: type NULL", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("parsnip", minimum_version = "1.0.4.9002")

  data("hpc_data", package = "modeldata", envir = rlang::current_env())
  hpc <- hpc_data[1:150, c(2:5, 8)]

  # quasi() as an example for a base-R family
  spec <- linear_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15, family = stats::quasi())
  f_fit <- fit(spec, input_fields ~ log(compounds) + class, data = hpc)

  pred <- predict(f_fit, hpc[1:5, ])
  pred_numeric <- predict(f_fit, hpc[1:5, ], type = "numeric")
  expect_identical(pred, pred_numeric)

  mpred <- multi_predict(f_fit, hpc[1:5, ])
  mpred_numeric <- multi_predict(f_fit, hpc[1:5, ], type = "numeric")
  expect_identical(mpred, mpred_numeric)
})

test_that("data descriptors and quosures work", {
  skip_if_not_installed("glmnet")

  my_penalty <- 1
  my_mixture <- 0.3
  my_penalties <- c(0.05, 1)

  # use data descriptor .cols()
  # mtcars has 11 columns so 10 predictor columns, thus penalty is 1
  f_fit <- linear_reg(penalty = .cols() - 9, mixture = my_mixture) %>%
    set_engine("glmnet", nlambda = 15) %>%
    fit(mpg ~ ., data = mtcars)

  expect_identical(
    predict(f_fit, mtcars[1:3,]),
    predict(f_fit, mtcars[1:3,], penalty = 1)
  )

  expect_identical(
    predict(f_fit, mtcars[1:3,], penalty = my_penalty),
    predict(f_fit, mtcars[1:3,], penalty = 1)
  )

  expect_identical(
    multi_predict(f_fit, mtcars[1:3, ], penalty = my_penalties) %>%
      tidyr::unnest(cols = .pred) %>%
      dplyr::arrange(penalty) %>%
      dplyr::pull(.pred),
    c(
      predict(f_fit, mtcars[1:3,], penalty = 0.05) %>% pull(.pred),
      predict(f_fit, mtcars[1:3,], penalty = 1) %>% pull(.pred)
    )
  )
})
