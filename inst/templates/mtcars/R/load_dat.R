load_dat <- function(file) {
    stopifnot(file.exists(file))
    # Note: If function not in the base/stats namespace or function directory
    #       we must explictly namespace the call using `::`.
    utils::read.csv(file)
}
