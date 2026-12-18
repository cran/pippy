test_that("Internal function rbind_df works as expected", {
    x <- head(mtcars, 2)
    y <- head(mtcars, 0)
    z <- tail(mtcars, 2)

    dat <- list(a = x, b = y, c = z)
    expected <- rbind(x,y,z)
    expected$target <- c("a", "a", "c", "c")
    rownames(expected) <- NULL
    expect_identical(rbind_df(dat, "target"), expected)
})
