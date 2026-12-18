library(modeldata)
library(parsnip)

# Test tracker variables
.env_tests <- new.env()
.env_tests$spark_connection <- NULL

## -----------------------------------------------------------------------------

data("wa_churn")
data("lending_club")
data("hpc_data")

# ------------------------------------------------------------------------------

ctrl <- control_parsnip(verbosity = 1, catch = FALSE)
caught_ctrl <- control_parsnip(verbosity = 1, catch = TRUE)
quiet_ctrl <- control_parsnip(verbosity = 0, catch = TRUE)

run_glmnet <- utils::compareVersion("3.6.0", as.character(getRversion())) > 0

## --------------------------- Spark -------------------------------------------

# The dedicated spark workflow sets `REQUIRE_SPARK=true`. There, a missing
# Spark install or a failed connection is an error instead of a skip, so the
# job can't pass without running any Spark tests.
require_spark <- function() {
  isTRUE(as.logical(Sys.getenv("REQUIRE_SPARK", unset = "false")))
}

skip_if_no_spark <- function() {
  test_spark <- as.logical(Sys.getenv("TEST_SPARK", unset = TRUE))
  if (!isTRUE(test_spark)) {
    if (require_spark()) {
      stop("REQUIRE_SPARK is set but TEST_SPARK is false.", call. = FALSE)
    }
    skip("Skipping Spark related tests")
  }

  if (spark_not_installed()) {
    if (require_spark()) {
      stop(
        "REQUIRE_SPARK is set but Spark ",
        spark_test_version(),
        " is not installed.",
        call. = FALSE
      )
    }
    skip("Skipping Spark related tests (Spark not installed)")
  }

  if (is.null(spark_test_connection())) {
    skip("Skipping Spark related tests (could not connect)")
  }

  invisible()
}

spark_test_version <- function() {
  Sys.getenv("SPARK_VERSION", unset = "3.5.7")
}

spark_not_installed <- function() {
  info <- try(
    sparklyr::spark_install_find(version = spark_test_version()),
    silent = TRUE
  )
  inherits(info, "try-error") || !isTRUE(info$installed)
}

spark_test_connection <- function() {
  suppressPackageStartupMessages(library(sparklyr))
  if (is.null(.env_tests$spark_connection)) {
    sc <- try(
      sparklyr::spark_connect("local", version = spark_test_version()),
      silent = TRUE
    )
    if (inherits(sc, "try-error")) {
      if (require_spark()) {
        stop(
          "REQUIRE_SPARK is set but connecting to Spark failed:\n",
          conditionMessage(attr(sc, "condition")),
          call. = FALSE
        )
      }
      return(NULL)
    }
    .env_tests$spark_connection <- sc
  }
  .env_tests$spark_connection
}

# ------------------------------------------------------------------------------

expect_ptype <- function(x, ptype) {
  expect_identical(x[0, names(ptype)], ptype)
}

# ------------------------------------------------------------------------------

is_torch_working <- function() {
  res <- try(torch::torch_tensor(1), silent = TRUE)
  !inherits(res, "try-error")
}
