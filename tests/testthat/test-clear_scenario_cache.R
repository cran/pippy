test_that("INTERNALS: forcing a run works as expected", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {

            set.seed(1)
            out <- suppressMessages(run_pipeline(
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                scenario = c("default", "production"),
                scenario_default = "default"
            ))

            files <- list.files(".pipeline_cache")

            # first we prove that a normal second run (force=FALSE) won't chenge the files
            set.seed(1)

            out <- suppressMessages(run_pipeline(
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                scenario = c("default", "production"),
                scenario_default = "default",
                force = FALSE
            ))

            expect_identical(list.files(".pipeline_cache"), files)

            # Now expect 6 files to change
            set.seed(3)

            out <- suppressMessages(run_pipeline(
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                scenario = c("default", "production"),
                scenario_default = "default",
                force = TRUE
            ))

            expect_true(length(list.files(".pipeline_cache")) ==  6)
            expect_true(sum(list.files(".pipeline_cache") %in% files) == 1)


        }
    )

})
