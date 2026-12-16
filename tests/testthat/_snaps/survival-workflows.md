# can `predict()` a censored workflow with a formula

    Code
      predict(wf_fit, new_data = lung, type = "numeric")
    Condition
      Error in `predict.model_fit()`:
      ! For numeric predictions, the object should be a regression model.

# can `predict()` a censored workflow with a model formula

    Code
      predict(wf_fit, new_data = lung, type = "numeric")
    Condition
      Error in `predict()`:
      ! For numeric predictions, the object should be a regression model.

# can `predict()` a censored workflow with variables

    Code
      predict(wf_fit, new_data = lung, type = "numeric")
    Condition
      Error in `predict.model_fit()`:
      ! For numeric predictions, the object should be a regression model.

# can `predict()` a censored workflow with a recipe

    Code
      predict(wf_fit, new_data = lung, type = "numeric")
    Condition
      Error in `predict.model_fit()`:
      ! For numeric predictions, the object should be a regression model.

