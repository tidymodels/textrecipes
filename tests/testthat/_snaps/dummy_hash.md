# check_name() is used

    Code
      prep(rec, training = dat)
    Condition
      Error in `step_dummy_hash()`:
      Caused by error in `bake()`:
      ! Name collision occurred. The following variable names already exist:
      * `dummyhash_text_01`

# bad args

    Code
      prep(step_dummy_hash(recipe(~., data = mtcars), signed = "yes"))
    Condition
      Error in `step_dummy_hash()`:
      Caused by error in `prep()`:
      ! `signed` must be `TRUE` or `FALSE`, not the string "yes".

---

    Code
      prep(step_dummy_hash(recipe(~., data = mtcars), num_terms = -4))
    Condition
      Error in `step_dummy_hash()`:
      Caused by error in `prep()`:
      ! `num_terms` must be a whole number larger than or equal to 1, not the number -4.

---

    Code
      prep(step_dummy_hash(recipe(~., data = mtcars), collapse = "yes"))
    Condition
      Error in `step_dummy_hash()`:
      Caused by error in `prep()`:
      ! `collapse` must be `TRUE` or `FALSE`, not the string "yes".

# num_terms = 0 errors cleanly instead of crashing (#314)

    Code
      prep(step_dummy_hash(recipe(~., data = mtcars), num_terms = 0))
    Condition
      Error in `step_dummy_hash()`:
      Caused by error in `prep()`:
      ! `num_terms` must be a whole number larger than or equal to 1, not the number 0.

# bake method errors when needed non-standard role columns are missing

    Code
      bake(trained, new_data = test_data[, -2])
    Condition
      Error in `step_dummy_hash()`:
      ! The following required column is missing from `new_data`: sponsor_code.

# empty printing

    Code
      rec
    Message
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      outcome:    1
      predictor: 10
      
      -- Operations 
      * Feature hashing with: <none>

---

    Code
      rec
    Message
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      outcome:    1
      predictor: 10
      
      -- Training information 
      Training data contained 32 data points and no incomplete rows.
      
      -- Operations 
      * Feature hashing with: <none> | Trained

# keep_original_cols - can prep recipes with it missing

    Code
      rec <- prep(rec)
    Condition
      Warning:
      `keep_original_cols` was added to `step_dummy_hash()` after this recipe was created.
      i Regenerate your recipe to avoid this warning.

# printing

    Code
      print(rec)
    Message
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      predictor: 5
      
      -- Operations 
      * Feature hashing with: Species

---

    Code
      prep(rec)
    Message
      
      -- Recipe ----------------------------------------------------------------------
      
      -- Inputs 
      Number of variables by role
      predictor: 5
      
      -- Training information 
      Training data contained 150 data points and no incomplete rows.
      
      -- Operations 
      * Feature hashing with: Species | Trained

# invalid UTF-8 errors in both hashing steps

    Code
      split_on_space(bad)
    Condition
      Error in `check_valid_utf8()`:
      ! Input contains strings with invalid UTF-8 encoding.

---

    Code
      list_to_hash(list(bad), 8, TRUE, "no")
    Condition
      Error in `check_valid_utf8()`:
      ! Input contains strings with invalid UTF-8 encoding.

