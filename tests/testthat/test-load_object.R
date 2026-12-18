test_that("loads correct objects ", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {

            expect_snapshot(
                error = TRUE,
                load_pipeline_object("clean", scenario = "default")
            )

            out <- suppressMessages(run_pipeline(
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                scenario = c("default", "production"),
                scenario_default = "default"
            ))

            expect_equal(out$default$clean, load_pipeline_object("clean", scenario = "default")$default$clean)
            expect_equal(out$production$clean, load_pipeline_object("clean", scenario = "production")[["production"]][["clean"]]) # nolint: line_length_linter.
            expect_equal(out$production$clean, load_pipeline_object("clean")[["production"]][["clean"]])
            expect_equal(out$default$clean, load_pipeline_object("clean")$default$clean)

            expect_snapshot(
                error = TRUE,
                load_pipeline_object(1)
            )

            expect_snapshot(
                error = TRUE,
                load_pipeline_object("clean", pipeline_dir = 1)
            )

            expect_snapshot(
                error = TRUE,
                load_pipeline_object("clean", scenario = 1)
            )

            expect_snapshot(
                error = TRUE,
                load_pipeline_object("clean", scenario = "bob")
            )
        }
    )
})
