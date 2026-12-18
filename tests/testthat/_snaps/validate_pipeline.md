# Argument checking works

    Code
      run_pipeline(load_dat(CONFIG$file, CONFIG$rows))
    Condition
      Error in `run_pipeline()`:
      ! 
      The pipeline can only contain assignments. E.g. the following expression is
        invalid:
            - load_dat(CONFIG$file, CONFIG$rows)

---

    Code
      run_pipeline({
        { }
        })
    Condition
      Error in `run_pipeline()`:
      ! 
      The pipeline can only contain assignments. E.g. the following expression is
        invalid:
            - { }

---

    Code
      run_pipeline({
        a <- 1
        a <- 2
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Pipeline targets must be uniquely named.
            - There are multiple targets named 'a'.

---

    Code
      run_pipeline({
        a[[2]] <- 1
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid pipeline target:
            - a[[2]]

---

    Code
      run_pipeline({
        load_dat <- 1
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid pipeline target.
            - Target name can not be the same as user supplied function `load_dat()`

---

    Code
      run_pipeline({
        CONFIG <- 1
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid pipeline target.
            - Target names can not match the special value, 'CONFIG'.

---

    Code
      run_pipeline({
        OUTFILE <- 1
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid pipeline target.
            - Target names can not match the special value, 'OUTFILE'.

---

    Code
      run_pipeline({
        a <- not_defined(CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid function call.
            - Cannot find definition for `not_defined()`.

---

    Code
      run_pipeline({
        a <- base::mean(1)
      })
    Condition
      Error in `run_pipeline()`:
      ! `::` can only be utilised via a wrapping function, not in the top-level of a pipeline declaration.

