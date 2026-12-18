test_that("NULLs in config cause errors", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {
            cat("default = list(a=1,b=list(aa=1,bb=NULL))\n", file = "config.R", append = TRUE)
            expect_snapshot(error = TRUE, run_pipeline({raw <- setNames(1, "a")}))
        }
    )
})
