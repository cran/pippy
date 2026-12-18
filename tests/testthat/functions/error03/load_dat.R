load_dat <- function(file) {
    stopifnot(file.exists(file))
    utils::read.csv(file)
}

a <- 1
