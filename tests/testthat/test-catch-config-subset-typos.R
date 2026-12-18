test_that("Config typos are caught", { # TODO - what to do about partial matching?

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {
            out <- expect_snapshot(
                error = TRUE,
                run_pipeline({raw <- load_dat(CONFIG$bob)})
            )

        }
    )
})
