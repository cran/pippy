# This is similar to list2DF(list(...)) but does automatic recycling for us
# and is still performant
.data_frame <- function(...) {
    n <- ...length()
    x <- list(...)
    nrow <- max(lengths(x), 0L)
    x <- lapply(x, rep_len, nrow)
    if (is.null(names(x)))
        names(x) <- character(n)
    class(x) <- "data.frame"
    attr(x, "row.names") <- .set_row_names(nrow)
    x
}
