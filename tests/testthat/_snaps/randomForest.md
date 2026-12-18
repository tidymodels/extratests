# randomForest classification execution

    Code
      fit(bad_rf_cls, funded_amnt ~ term, data = lending_club, control = ctrl)
    Condition
      Error in `fit()`:
      ! For a classification model, the outcome should be a <factor>, not an integer vector.

---

    Code
      fit_xy(bad_rf_cls, x = lending_club[, num_pred], y = lending_club$total_bal_il,
      control = caught_ctrl)
    Condition
      Error in `fit_xy()`:
      ! For a classification model, the outcome should be a <factor>, not an integer vector.

# argument checks for data dimensions

    Code
      f_fit <- spec %>% fit(body_mass_g ~ ., data = penguins)
    Condition
      Warning:
      ! 1000 columns were requested but there were 6 predictors in the data.
      i 6 predictors will be used.
      Warning:
      ! 1000 samples were requested but there were 333 rows in the data.
      i 333 samples will be used.

---

    Code
      xy_fit <- spec %>% fit_xy(x = penguins[, -6], y = penguins$body_mass_g)
    Condition
      Warning:
      ! 1000 columns were requested but there were 6 predictors in the data.
      i 6 predictors will be used.
      Warning:
      ! 1000 samples were requested but there were 333 rows in the data.
      i 333 samples will be used.

