# stan_glm execution

    Code
      res <- fit(lc_basic, funded_amnt ~ term, data = lending_club, control = ctrl)
    Condition
      Error in `fit()`:
      ! For a classification model, the outcome should be a <factor>, not an integer vector.

---

    Code
      fit_xy(lc_basic, control = caught_ctrl, x = lending_club[, num_pred], y = lending_club$
        total_bal_il)
    Condition
      Error in `fit_xy()`:
      ! For a classification model, the outcome should be a <factor>, not an integer vector.

