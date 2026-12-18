test_that("Internal function debrace works as expected", {
    with <- quote({a <- 1})
    without <- quote(a <- 1) # nolint: implicit_assignment_linter.
    expect_identical(debrace(with), debrace(without))
    expect_identical(debrace(without), list(without))

    # Ensure we disallow empty pipelines now
    testy <- function(x) debrace(substitute(x))

    expect_snapshot(error = TRUE, testy({}))
})
