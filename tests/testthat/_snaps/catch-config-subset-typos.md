# Config typos are caught

    Code
      run_pipeline({
        raw <- load_dat(CONFIG$bob)
      })
    Message
      
      --- Starting pipeline with `default` configuration --------------------
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid Configuration file.
            - `CONFIG$bob` cannot be NULL.

