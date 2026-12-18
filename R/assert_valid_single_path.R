.assert_valid_single_path <- function(x, arg = deparse(substitute(x)), call = sys.call(-1)) {
    if (!(is.character(x) && length(x) == 1) || anyNA(x))
        stopitf("`{arg}` must be a non-missing character string.", .call = call)

    if (grepl("[\\|\\/]", x))
        stopitf("`{arg}` must not be a nested directory", .call = call)
}
