test_that("internal load_config works", {
    f <- tempfile()
    tryCatch(
        finally = unlink(f),
        {
            cat(
                file = f,
                'main <- list(penguins = 1:3,name = "bob")\nother <- list(name = "george")'
            )

            # loads as_is if no scenario specified
            expect_identical(
                load_config(output_dir = "output", config_file = f, scenario = NULL, scenario_default = "main"),
                expected = list(penguins = 1:3, name = "bob")
            )

            # loads main
            expect_identical(
                load_config(output_dir = "output", config_file = f, scenario = "main", scenario_default = "main"),
                expected = list(penguins = 1:3, name = "bob")
            )

            # layers correctly
            expect_identical(
                load_config(output_dir = "output", config_file = f, scenario = "other", scenario_default = "main"),
                expected = list(penguins = 1:3, name = "george")
            )
        }
    )
})
