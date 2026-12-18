# Non-stats namespaces are required as expected

    Code
      run_pipeline({
        a <- head(mtcars)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid function call.
            - Cannot find definition for `head()`.

