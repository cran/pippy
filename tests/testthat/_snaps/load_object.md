# loads correct objects 

    Code
      load_pipeline_object("clean", scenario = "default")
    Condition
      Error in `load_pipeline_object()`:
      ! Unable to find the pipeline cache. Has the pipeline been run?

---

    Code
      load_pipeline_object(1)
    Condition
      Error in `load_pipeline_object()`:
      ! `x` must be a non-missing character vector of object names.

---

    Code
      load_pipeline_object("clean", pipeline_dir = 1)
    Condition
      Error in `load_pipeline_object()`:
      ! The `pipeline_dir` argument must be a string.

---

    Code
      load_pipeline_object("clean", scenario = 1)
    Condition
      Error in `load_pipeline_object()`:
      ! `scenario` must be a non-missing character vector of scenario names.

---

    Code
      load_pipeline_object("clean", scenario = "bob")
    Condition
      Error in `load_pipeline_object()`:
      ! 
      Unable to find scenario 'bob' in pipeline cache.

