test_that("Argument checking works", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {
            # Pipelines must be assignments only
            expect_snapshot(error = TRUE, run_pipeline(load_dat(CONFIG$file, CONFIG$rows)))

            # Pipelines must be assignments only
            expect_snapshot(error = TRUE, run_pipeline({{}}))

            # Duplicate target names
            expect_snapshot(error = TRUE, run_pipeline({a <- 1; a <- 2})) # nolint: semicolon_linter.

            # Invalid LHS (for now)
            expect_snapshot(error = TRUE, run_pipeline({a[[2]] <- 1}))

            # Matches user supplied function name
            expect_snapshot(error = TRUE, run_pipeline({load_dat <- 1}))

            # Invalid name
            expect_snapshot(error = TRUE, run_pipeline({CONFIG <- 1}))

            # Invalid name
            expect_snapshot(error = TRUE, run_pipeline({OUTFILE <- 1}))

            # Could not find function
            expect_snapshot(error = TRUE, run_pipeline({a <- not_defined(CONFIG$rows)}))

            # Cannot use `::` at the top level of a pipeline
            expect_snapshot(error = TRUE, run_pipeline({a <- base::mean(1)}))
        }
    )

})
