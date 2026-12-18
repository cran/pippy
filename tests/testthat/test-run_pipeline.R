test_that("Argument checking works", {

    f <- tempfile()
    if (!dir.create(file.path(f, "R"), recursive = TRUE))
        stop("Unable to create directories to use in tests.")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expr = {
            expect_snapshot(error = TRUE, run_pipeline({a = 1}, scenario = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, scenario_default = letters))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, pipeline_dir = NA_character_))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, pipeline_dir = "bob"))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, not_here = "bob"))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, relative_function_dir = "bob"))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, relative_output_dir = letters))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, force = 1))

            # no longer an argument so will give a "... must be empty" type error
            expect_snapshot(error = TRUE, run_pipeline({a = 1}, expunge = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, saveRDS_args = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, readRDS_args = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, return = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, gc = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, relative_config_file = "bob", scenario = "george"))

            expect_snapshot(error = TRUE, run_pipeline())

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, 3, expunge = 1))

            expect_snapshot(error = TRUE, run_pipeline({a = 1}, 3))

        }
    )

})


test_that("INTERNALS: multiple scenarios generate expected output", {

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
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                scenario = c("default", "production"),
                scenario_default = "default"
            ))

            expected <- cbind(car = rownames(mtcars), mtcars)
            rownames(expected) <- NULL
            expect_equal(out$default$raw, expected)
            expect_equal(out$default$clean, head(expected, 10))

            expect_equal(out$production$raw, expected)
            expect_equal(out$production$clean, expected)


            dat <- load_pipeline_object(c("raw", "clean"))

            expect_equal(dat$default$raw, expected)
            expect_equal(dat$default$clean, head(expected, 10))
            expect_equal(dat$production$raw, expected)
            expect_equal(dat$production$clean, expected)
        }
    )

})

test_that("nested functions work as expected (can be made but not subset)", {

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
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- list(a = wrangle_dat(raw, CONFIG$rows))
                },
                scenario = c("default", "production"),
                scenario_default = "default"
            ))

            expected <- cbind(car = rownames(mtcars), mtcars)
            rownames(expected) <- NULL
            expect_equal(out$default$clean$a, head(expected, 10))
            expect_equal(out$production$clean$a, expected)

            expect_snapshot(error = TRUE, {
                run_pipeline(
                    {
                        raw   <- load_dat(CONFIG$in_csv)
                        clean <- list(wrangle_dat(raw, CONFIG$rows))
                        plot  <- plot_dat(clean[[1]], CONFIG$out_plot)
                    },
                    scenario = c("default", "production"),
                    scenario_default = "default"
                )
            })
        }
    )

})

test_that("Invalid use of CONFIG errors", {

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
                run_pipeline(
                    {
                        raw   <- load_dat(CONFIG$in_csv)
                        clean <- wrangle_dat(raw, CONFIG)
                        plot  <- plot_dat(clean, CONFIG$out_plot)
                    }
                )
            )
        }
    )
})

test_that("Corrupt cache errors for some cases", {
    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },

        expect_snapshot(
            error = TRUE,
            {
                dir.create(".pipeline_cache")
                cat("bob", file = ".pipeline_cache/bob.R")
                run_pipeline({a <- 1})
            }
        )
    )
})

test_that("optimise_for_memory arguments are checked and it doesn't break things", {
    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },
        expr = {
            expect_snapshot(error = TRUE, run_pipeline({a <- 1}, optimise_for_memory = NA))

            expect_snapshot(error = TRUE, run_pipeline({a <- 1}, optimise_for_memory = TRUE, return = TRUE))

            out <- suppressMessages(run_pipeline(
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                scenario = c("default", "production"),
                scenario_default = "default",
                optimise_for_memory = TRUE,
                return = FALSE
            ))

            expected <- cbind(car = rownames(mtcars), mtcars)
            rownames(expected) <- NULL

            dat <- load_pipeline_object(c("raw", "clean"))

            expect_equal(dat$default$raw, expected)
            expect_equal(dat$default$clean, head(expected, 10))
            expect_equal(dat$production$raw, expected)
            expect_equal(dat$production$clean, expected)
        }
    )
})

test_that("gc doesn't break things", {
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
                {
                    raw   <- load_dat(CONFIG$in_csv)
                    clean <- wrangle_dat(raw, CONFIG$rows)
                    plot  <- plot_dat(clean, CONFIG$out_plot)
                },
                gc = TRUE,
                scenario = c("default", "production"),
                scenario_default = "default",
                optimise_for_memory = TRUE,
                return = FALSE
            ))

            expected <- cbind(car = rownames(mtcars), mtcars)
            rownames(expected) <- NULL

            dat <- load_pipeline_object(c("raw", "clean"))

            expect_equal(dat$default$raw, expected)
            expect_equal(dat$default$clean, head(expected, 10))
            expect_equal(dat$production$raw, expected)
            expect_equal(dat$production$clean, expected)
        }
    )
})

test_that("`force` cannot, currently, be a character vector", {
    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f, recursive = TRUE)
        },
        expr = {
            expect_snapshot(error = TRUE, run_pipeline({a <- 1}, force = "raw"))
        }
    )
})
