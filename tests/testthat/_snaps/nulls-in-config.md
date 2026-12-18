# NULLs in config cause errors

    Code
      run_pipeline({
        raw <- setNames(1, "a")
      })
    Message
      
      --- Starting pipeline with `default` configuration --------------------
    Condition
      Error in `run_pipeline()`:
      ! 
      Failed to load `default` configuration as it contained NULL values.
            - Please use an alternative to NULL as these are disallowed in
              configuration files.

