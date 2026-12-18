wrangle_dat <- function(dat, rows) {
    stopifnot(is.data.frame(dat), nrow(dat) >= rows, rows >= 0)
    dat <- dat[seq_len(rows), ]
    cbind(data.frame(car = rownames(dat)), dat)
}

load_dat <- function(file, rows) {
    stopifnot(file.exists(file))
    dat <- read.csv(file)
    dat[seq_len(rows)]
}
