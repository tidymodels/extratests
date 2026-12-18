# parsnip models with xy interface

    Code
      parsnip_mod %>% fit_xy(x = ames[, c("Year_Built", "Alley")], y = ames$
      Sale_Price)
    Condition
      Error in `maybe_matrix()`:
      ! The column "Alley" is non-numeric, so the data cannot be converted to a numeric matrix.

