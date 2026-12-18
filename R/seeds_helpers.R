get_seed <- function() {
    x <- get0(".Random.seed", envir = .GlobalEnv, ifnotfound = NULL)
    if (is.null(x)) {
        # trigger seed creation
        stats::runif(1)
        x <- get0(".Random.seed", envir = .GlobalEnv, ifnotfound = NULL)
    }
    if (is.null(x))
        stop("Internal problem with seed")

    x
}

set_seed <- function(x) {
    assign(".Random.seed", value = x, envir = .GlobalEnv)
}
