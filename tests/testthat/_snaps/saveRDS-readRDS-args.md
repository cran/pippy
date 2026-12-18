# saveRDS_args and readRDS_args work as expected

    Code
      out <- run_pipeline(raw <- setNames(1, "a"), saveRDS_args = list(zzz = FALSE))
    Condition
      Error in `.save_rds_fun()`:
      ! 
      `zzz` is not a valid argument to `base::saveRDS()`.

---

    Code
      out <- run_pipeline(raw <- setNames(1, "a"), readRDS_args = list(zzz = FALSE))
    Condition
      Error in `.read_rds_fun()`:
      ! 
      `zzz` is not a valid argument to `base::readRDS()`.

---

    Code
      out <- run_pipeline(raw <- setNames(1, "a"), readRDS_args = "bob")
    Condition
      Error in `run_pipeline()`:
      ! The `readRDS_args` argument must be a a list.

---

    Code
      out <- run_pipeline(raw <- setNames(1, "a"), saveRDS_args = "bob")
    Condition
      Error in `run_pipeline()`:
      ! The `saveRDS_args` argument must be a a list.

