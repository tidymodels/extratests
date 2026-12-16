# Correct values

    Code
      print(rec)
    Message
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      outcome:   1
      predictor: 4
      
      -- Operations 
      * Non-negative matrix factorization for: all_predictors()

---

    Code
      rec <- prep(rec, training = iris, verbose = TRUE)
    Output
      oper 1 step nnmf sparse [training] 
      The retained training set is ~ 0 Mb  in memory.
      

# No NNF

    Code
      print(rec)
    Message
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      outcome:   1
      predictor: 4
      
      -- Training information 
      Training data contained 150 data points and no incomplete rows.
      
      -- Operations 
      * No non-negative matrix factorization was extracted from: Sepal.Length,
        Sepal.Width, Petal.Length, Petal.Width | Trained

# can prep recipes with no keep_original_cols

    Code
      nnmf_trained <- prep(rec, training = iris, verbose = FALSE)
    Condition
      Warning:
      `keep_original_cols` was added to `step_nnmf_sparse()` after this recipe was created.
      i Regenerate your recipe to avoid this warning.

