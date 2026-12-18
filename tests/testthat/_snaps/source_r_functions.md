# Errors sourcing user functions appear as expected

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! Unable to load function directory as failed to parse `./R/load_dat.R`
      Caused by error in parse():
      ./R/load_dat.R:3:5: unexpected symbol
      2:     stopifnot(file.exists(file)
      3:     utils
             ^

---

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      The function directory should contain files with only assignments.
            - ./R/load_dat.R:6 contains non-assigments:
            - 5:
            - 6: library("bob")

---

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      The function directory should contain files with only function definitions.
            - ./R/load_dat.R:6 contains non-function assigments:
            - 5:
            - 6: a <- 1

---

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Functions across R files must be uniquely named.
            - There are multiple functions named 'load_dat' within `./R/load_dat.R`}.

---

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      Functions across R files must be uniquely named.
            - Definitions for `load_dat()` are found in both `./R/load_dat.R` and
              `./R/wrangle_dat.R`.

---

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      User defined functions must not mask those of base R or the stats package.
            - Function `mean()` in `./R/mean.R` would mask `base::mean()`.

---

    Code
      run_pipeline({
        a <- load_dat(CONFIG$in_csv)
        b <- wrangle_dat(a, CONFIG$rows)
      })
    Condition
      Error in `run_pipeline()`:
      ! 
      User defined functions must not be called CONFIG.
            - There is a function called CONFIG in `./R/badname.R`.

