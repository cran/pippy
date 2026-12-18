test_that("Errors sourcing user functions appear as expected", {

    f <- tempfile()
    res <- utils::capture.output(create_skeleton_pipeline(f), type = "message")
    #unlink(file.path(f,"R", c("load_dat", "wrangle_dat")))

    # This folder contains different function directories which should
    # trigger different errors
    error_dir <- normalizePath(test_path("functions"))

    .copy_dir <- function(from) {
        from <- list.files(file.path(error_dir, from), full.names = TRUE)
        if (!all(file.copy(from, "R", overwrite = TRUE))) {
            stop("Error copying files in test.")
        }

    }

    od <- setwd(f)

    tryCatch(
        finally = {
            setwd(od)
            unlink(f)
        },
        expr = {
            # Trigger parsing error
            .copy_dir("error01")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )

            # Trigger non-assignment error
            .copy_dir("error02")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )

            # Trigger non-function assignment error
            .copy_dir("error03")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )

            # Trigger duplicate names (within file) error
            .copy_dir("error04")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )

            # Trigger duplicate names (across files) error
            .copy_dir("error05")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )

            # Trigger error for masking base functions
            .copy_dir("error06")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )

            # Trigger error about not using CONFIG as function name
            .copy_dir("error07")
            expect_snapshot(
                error = TRUE,
                run_pipeline(
                    {
                        a <- load_dat(CONFIG$in_csv)
                        b <- wrangle_dat(a, CONFIG$rows)
                    }
                )
            )
        }
    )

})
