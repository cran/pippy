test_that("saveRDS_args and readRDS_args work as expected", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {
            out <- suppressMessages(run_pipeline(
                raw <- setNames(1, "a"),
                saveRDS_args = list(compress = FALSE)
            ))
            expect_identical(out$default$raw, c(a = 1))
            # Rerun to check we can't break things
            out <- suppressMessages(run_pipeline(
                raw <- setNames(1, "a"),
                readRDS_args = list(refhook = NULL)
            ))
            expect_identical(out$default$raw, c(a = 1))
            expect_snapshot(
                error = TRUE,
                out <- run_pipeline(
                    raw <- setNames(1, "a"),
                    saveRDS_args = list(zzz = FALSE)
                )

            )
            expect_snapshot(
                error = TRUE,
                out <- run_pipeline(
                    raw <- setNames(1, "a"),
                    readRDS_args = list(zzz = FALSE)
                )

            )

            expect_snapshot(
                error = TRUE,
                out <- run_pipeline(
                    raw <- setNames(1, "a"),
                    readRDS_args = "bob"
                )
            )

            expect_snapshot(
                error = TRUE,
                out <- run_pipeline(
                    raw <- setNames(1, "a"),
                    saveRDS_args = "bob"
                )
            )
        }
    )
})
