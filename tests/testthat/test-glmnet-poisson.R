library(poissonreg)

test_that("glmnet model object", {
  skip_if_not_installed("glmnet")
  data(seniors, package = "poissonreg", envir = rlang::current_env())
  seniors_x <- model.matrix(~., data = seniors[, -4])[, -1]
  seniors_y <- seniors$count

  exp_fit <- glmnet::glmnet(
    x = seniors_x,
    y = seniors_y,
    family = "poisson",
    alpha = 0.3,
    nlambda = 15
  )

  spec <- poisson_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)

  expect_no_error({
    f_fit <- fit(spec, count ~ ., data = seniors)
  })
  expect_no_error({
    xy_fit <- fit_xy(spec, x = seniors_x, y = seniors_y)
  })

  expect_identical(f_fit$fit, xy_fit$fit)
  # removing call element
  expect_identical(f_fit$fit[-11], exp_fit[-11])
})

test_that("glmnet prediction: type numeric", {
  skip_if_not_installed("glmnet")

  data(seniors, package = "poissonreg", envir = rlang::current_env())
  seniors_x <- model.matrix(~., data = seniors[, -4])[, -1]
  seniors_y <- seniors$count

  exp_fit <- glmnet::glmnet(
    x = seniors_x,
    y = seniors_y,
    family = "poisson",
    alpha = 0.3,
    nlambda = 15
  )
  exp_pred <- predict(exp_fit, seniors_x, s = 0.1, type = "response")

  spec <- poisson_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  f_fit <- fit(spec, count ~ ., data = seniors)
  xy_fit <- fit_xy(spec, x = seniors_x, y = seniors_y)

  f_pred <- predict(f_fit, seniors)
  xy_pred <- predict(xy_fit, seniors_x)
  expect_identical(f_pred, xy_pred)
  expect_identical(f_pred$.pred, as.vector(exp_pred))

  # check format
  expect_s3_class(f_pred, "tbl_df")
  expect_identical(names(f_pred), ".pred")
  expect_identical(nrow(f_pred), nrow(seniors))

  # single prediction
  skip_if_not_installed("poissonreg", minimum_version = "1.0.1.9000")
  f_pred_1 <- predict(f_fit, seniors[1, ])
  expect_identical(nrow(f_pred_1), 1L)
  xy_pred_1 <- predict(xy_fit, seniors_x[1, , drop = FALSE])
  expect_identical(nrow(xy_pred_1), 1L)
})

test_that('glmnet prediction: column order of `new_data` irrelevant', {
  skip_if_not_installed("glmnet")

  data(seniors, package = "poissonreg", envir = rlang::current_env())
  seniors_x <- model.matrix(~., data = seniors[, -4])[, -1]
  seniors_y <- seniors$count

  spec <- poisson_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  xy_fit <- fit_xy(spec, x = seniors_x, y = seniors_y)

  expect_identical(
    predict(xy_fit, seniors_x[, 3:1]),
    predict(xy_fit, seniors_x)
  )
})

test_that("glmnet prediction: type raw", {
  skip_if_not_installed("glmnet")

  data(seniors, package = "poissonreg", envir = rlang::current_env())
  seniors_x <- model.matrix(~., data = seniors[, -4])[, -1]
  seniors_y <- seniors$count

  exp_fit <- glmnet::glmnet(
    x = seniors_x,
    y = seniors_y,
    family = "poisson",
    alpha = 0.3,
    nlambda = 15
  )
  exp_pred <- predict(exp_fit, seniors_x, s = 0.1)

  spec <- poisson_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  f_fit <- fit(spec, count ~ ., data = seniors)
  xy_fit <- fit_xy(spec, x = seniors_x, y = seniors_y)

  f_pred <- predict(f_fit, seniors, type = "raw")
  xy_pred <- predict(xy_fit, seniors_x, type = "raw")
  expect_identical(f_pred, xy_pred)
  expect_identical(f_pred, exp_pred)

  # single prediction
  skip_if_not_installed("poissonreg", minimum_version = "1.0.1.9000")
  f_pred_1 <- predict(f_fit, seniors[1, ], type = "raw")
  expect_identical(nrow(f_pred_1), 1L)
  xy_pred_1 <- predict(xy_fit, seniors_x[1, , drop = FALSE], type = "raw")
  expect_identical(nrow(xy_pred_1), 1L)
})

test_that("formula interface can deal with missing values", {
  skip_if_not_installed("glmnet")

  data(seniors, package = "poissonreg", envir = rlang::current_env())

  seniors$alcohol[1] <- NA

  spec <- poisson_reg(penalty = 0.1, mixture = 0.3) %>%
    set_engine("glmnet", nlambda = 15)
  f_fit <- fit(spec, count ~ ., data = seniors)

  f_pred <- predict(f_fit, seniors)
  expect_identical(nrow(f_pred), nrow(seniors))
  expect_identical(f_pred$.pred[1], NA_real_)
})

test_that("model errors on missing penalty value", {
  skip_if_not_installed("parsnip", minimum_version = "1.6.0.9001")
  skip_if_not_installed("glmnet")

  expect_snapshot(error = TRUE, {
    poisson_reg() %>%
      set_engine("glmnet") %>%
      fit(mpg ~ ., data = mtcars[-(1:4), ])
  })
})

test_that("data descriptors and quosures work", {
  skip_if_not_installed("glmnet")

  data(seniors, package = "poissonreg", envir = rlang::current_env())

  my_penalty <- 1
  my_mixture <- 0.3
  my_penalties <- c(0.05, 1)

  # use data descriptor .cols()
  # formula has 3 predictor columns, thus penalty is 1
  f_fit <- poisson_reg(penalty = .cols() - 2, mixture = my_mixture) %>%
    set_engine("glmnet", nlambda = 15) %>%
    fit(count ~ ., data = seniors)

  expect_identical(
    predict(f_fit, seniors[1:3,]),
    predict(f_fit, seniors[1:3,], penalty = 1)
  )

  expect_identical(
    predict(f_fit, seniors[1:3,], penalty = my_penalty),
    predict(f_fit, seniors[1:3,], penalty = 1)
  )

  expect_identical(
    multi_predict(f_fit, seniors[1:3, ], penalty = my_penalties) %>%
      tidyr::unnest(cols = .pred) %>%
      dplyr::arrange(penalty) %>%
      dplyr::pull(.pred),
    c(
      predict(f_fit, seniors[1:3,], penalty = 0.05) %>% pull(.pred),
      predict(f_fit, seniors[1:3,], penalty = 1) %>% pull(.pred)
    )
  )
})

test_that("predict() errors with multiple penalty values", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("parsnip", minimum_version = "1.2.1.9001")

  skip_if_not_installed("poissonreg", minimum_version = "1.0.1.9000")
  expect_snapshot(error = TRUE, {
    poisson_reg(penalty = 0.1) %>%
      set_engine("glmnet") %>%
      fit(mpg ~ ., data = mtcars[-(1:4), ]) %>%
      predict(mtcars[-(1:4), ], penalty = 0:1)
  })
})
