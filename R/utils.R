# We add the stats namespace to our evaluation environment so it needs to be an
#   import. This is thus purely to keep R CMD check happy as we do not call any
#   stats functions directly.
set_names <- function(object = nm, nm) stats::setNames(object = object, nm = nm)  # nolint: function_argument_linter.

header_message <- function(msg) {
    if (!is.character(msg) || length(msg) != 1L || is.na(msg))
        stop("INTERNAL ERROR: Invalid header msg.")
    msg <- sprintf("\n--- %s", msg)
    n <- nchar(msg)
    if (n < 71) {
        pad <- strrep("-", 71 - n)
        msg <- sprintf("%s %s", msg, pad)
    }
    message(msg)
}

to_string <- function(x) {
    if (length(x) == 2)
        return(paste(x, collapse = " and "))

    x <- paste(x, collapse = ", ")
    sub(",([^,]*)$", " and\\1", x)
}

assert_dots_empty <- function(...) {
    call = sys.call(-1L)
    if (...length()) {
        nms <- ...names()
        tmp <- substitute(alist(...))
        val <- tmp[2]
        if (!is.null(nms)) {
            if (nms[[1]] != "") {
                nm <- names(val)
                tmp <- deparse1(val[[1]])
                stopitf(c("`...` must be empty.", "Problematic argument:", "  {nm} = {tmp}"), .call = call)

            }
            if (any(nms == "")) {
                stopitf(c("`...` must be empty.", "Did you forget to name an argument?"), .call = call)
            }
        }
        tmp <- deparse1(val[[1]])
        stopitf(c("`...` must be empty.", "Problematic argument: {tmp}"), .call = call)
    }
}

# drops row names but not a problem for our usage
rbind_df <- function(x, names = "name") {
    names_to <- names(x)
    nr <- vapply(x, nrow, 1)
    x <- do.call(function(...) rbind(..., make.row.names = FALSE), x)
    x[[names]] <- rep(names_to, times = nr)
    x
}
