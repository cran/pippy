# Argument checking works

    Code
      run_pipeline({
        a = 1
      }, scenario = 1)
    Condition
      Error in `run_pipeline()`:
      ! The `scenario` argument must be a non-missing character vector.

---

    Code
      run_pipeline({
        a = 1
      }, scenario_default = letters)
    Condition
      Error in `run_pipeline()`:
      ! The `scenario_default` argument must be a string.

---

    Code
      run_pipeline({
        a = 1
      }, pipeline_dir = NA_character_)
    Condition
      Error in `run_pipeline()`:
      ! The `pipeline_dir` argument must be a string.

---

    Code
      run_pipeline({
        a = 1
      }, pipeline_dir = "bob")
    Condition
      Error in `run_pipeline()`:
      ! 
      The `pipeline_dir` directory `bob` does not exist.

---

    Code
      run_pipeline({
        a = 1
      }, not_here = "bob")
    Condition
      Error in `run_pipeline()`:
      ! 
      `...` must be empty.
            - Problematic argument:
            - not_here = "bob"

---

    Code
      run_pipeline({
        a = 1
      }, relative_function_dir = "bob")
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! 
      The function directory `./bob` does not exist.

---

    Code
      run_pipeline({
        a = 1
      }, relative_output_dir = letters)
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! 
      `relative_output_dir` must be a non-missing character string.

---

    Code
      run_pipeline({
        a = 1
      }, force = 1)
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! The `force` argument must be boolean or a non-missing character string of object names.

---

    Code
      run_pipeline({
        a = 1
      }, expunge = 1)
    Condition
      Error in `run_pipeline()`:
      ! 
      `...` must be empty.
            - Problematic argument:
            - expunge = 1

---

    Code
      run_pipeline({
        a = 1
      }, saveRDS_args = 1)
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! The `saveRDS_args` argument must be a a list.

---

    Code
      run_pipeline({
        a = 1
      }, readRDS_args = 1)
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! The `readRDS_args` argument must be a a list.

---

    Code
      run_pipeline({
        a = 1
      }, return = 1)
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! The `return` argument must be boolean.

---

    Code
      run_pipeline({
        a = 1
      }, gc = 1)
    Condition
      Warning in `run_pipeline()`:
      The configuration file `./config.R` does not exist.
      Error in `run_pipeline()`:
      ! The `gc` argument must be boolean.

---

    Code
      run_pipeline({
        a = 1
      }, relative_config_file = "bob", scenario = "george")
    Condition
      Error in `run_pipeline()`:
      ! 
      The configuration file `./bob` does not exist but a non-default scenario has
        been given.

---

    Code
      run_pipeline()
    Condition
      Error in `run_pipeline()`:
      ! argument "x" is missing, with no default

---

    Code
      run_pipeline({
        a = 1
      }, 3, expunge = 1)
    Condition
      Error in `run_pipeline()`:
      ! 
      `...` must be empty.
            - Did you forget to name an argument?

---

    Code
      run_pipeline({
        a = 1
      }, 3)
    Condition
      Error in `run_pipeline()`:
      ! 
      `...` must be empty.
            - Problematic argument: 3

# nested functions work as expected (can be made but not subset)

    Code
      run_pipeline({
        raw <- load_dat(CONFIG$in_csv)
        clean <- list(wrangle_dat(raw, CONFIG$rows))
        plot <- plot_dat(clean[[1]], CONFIG$out_plot)
      }, scenario = c("default", "production"), scenario_default = "default")
    Message
      
      --- Starting pipeline with `default` configuration --------------------
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid pipeline expression, `clean[[1]].
            - Unable to subset a target object within the pipeline expression. Pass
              the object to a function and subset within.

# Invalid use of CONFIG errors

    Code
      run_pipeline({
        raw <- load_dat(CONFIG$in_csv)
        clean <- wrangle_dat(raw, CONFIG)
        plot <- plot_dat(clean, CONFIG$out_plot)
      })
    Message
      
      --- Starting pipeline with `default` configuration --------------------
    Condition
      Error in `run_pipeline()`:
      ! 
      Invalid pipeline dependency for target `clean`.
            - `CONFIG` can not be passed to a function as an entire object. Please
              use `$` to subset specific arguments.

# Corrupt cache errors for some cases

    Code
      dir.create(".pipeline_cache")
      cat("bob", file = ".pipeline_cache/bob.R")
      run_pipeline({
        a <- 1
      })
    Condition
      Error in `.run_pipeline()`:
      ! 
      The cache directory `./.pipeline_cache` is corrupted. Only rds files created by
        `run_pipeline` should be stored in this directory.
            - Please move any other files and run again.

# optimise_for_memory arguments are checked and it doesn't break things

    Code
      run_pipeline({
        a <- 1
      }, optimise_for_memory = NA)
    Condition
      Error in `run_pipeline()`:
      ! The `optimise_for_memory` argument must be boolean.

---

    Code
      run_pipeline({
        a <- 1
      }, optimise_for_memory = TRUE, return = TRUE)
    Condition
      Error in `run_pipeline()`:
      ! The `optimise_for_memory` argument can only be TRUE when `return == FALSE`.

# `force` cannot, currently, be a character vector

    Code
      run_pipeline({
        a <- 1
      }, force = "raw")
    Condition
      Error in `.run_pipeline()`:
      ! Using a character value for `force` is not yet implemented.

