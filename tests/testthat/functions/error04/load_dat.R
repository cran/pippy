load_dat <- function(file) {
    stopifnot(file.exists(file))
    utils::read.csv(file)
}

load_dat <- function(file, rows) {
    stopifnot(file.exists(file))
    dat <- read.csv(file)
    dat[seq_len(rows)]
}
