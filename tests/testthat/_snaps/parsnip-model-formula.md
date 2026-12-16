# error without model formula (workflow, no tune)

    Code
      gam_fit <- gam_wflow %>% fit(mtcars)
    Condition
      Error:
      ! When working with generalized additive models, please supply the model specification to `workflows::add_model()` along with a `formula` argument.
      i See `?parsnip::model_formula()` to learn more.

# error without model formula (workflow, with tune)

    Code
      gam_res <- suppressMessages(gam_wflow %>% fit_resamples(bootstraps(mtcars)))
    Condition
      Warning:
      All models failed. Run `show_notes(.Last.tune.result)` for more information.

---

    Code
      show_notes(gam_res)
    Output
      unique notes:
      --------------------------------------------------------------------------------
      ! When working with generalized additive models, please supply the model specification to `workflows::add_model()` along with a `formula` argument.
      i See `?parsnip::model_formula()` to learn more.

# error without model formula (no workflow, with tune)

    Code
      gam_res <- suppressMessages(gam_spec %>% fit_resamples(mpg ~ ., bootstraps(
        mtcars)))
    Condition
      Warning:
      All models failed. Run `show_notes(.Last.tune.result)` for more information.

---

    Code
      show_notes(gam_res)
    Output
      unique notes:
      --------------------------------------------------------------------------------
      ! When working with generalized additive models, please supply the model specification to `workflows::add_model()` along with a `formula` argument.
      i See `?parsnip::model_formula()` to learn more.

