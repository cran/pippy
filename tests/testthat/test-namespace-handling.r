test_that("Non-stats namespaces are required as expected", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {
            out <- suppressMessages(run_pipeline({raw <- setNames(1, "a")}))
            expect_identical(out$default$raw, c(a = 1))
            expect_snapshot(error = TRUE, run_pipeline({a <- head(mtcars)}))
        }
    )
})
