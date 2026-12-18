brulee_binary_data <- function() {
  set.seed(392)
  list(
    train = sim_logistic(200, ~ .1 + 2 * A - 3 * B + 1 * A * B, corr = .7),
    test = sim_logistic(2, ~ .1 + 2 * A - 3 * B + 1 * A * B, corr = .7)
  )
}

brulee_three_class_data <- function() {
  set.seed(392)
  list(
    train = sim_multinomial(
      500,
      ~ -0.5 + 0.6 * abs(A),
      ~ ifelse(A > 0 & B > 0, 1.0 + 0.2 * A / B, -2),
      ~ -0.6 * A + 0.50 * B - A * B
    ),
    test = sim_multinomial(
      2,
      ~ -0.5 + 0.6 * abs(A),
      ~ ifelse(A > 0 & B > 0, 1.0 + 0.2 * A / B, -2),
      ~ -0.6 * A + 0.50 * B - A * B
    )
  )
}

brulee_numeric_data <- function() {
  set.seed(392)
  list(
    train = sim_regression(200),
    test = sim_regression(2)
  )
}
