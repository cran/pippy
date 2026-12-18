.is_named_or_empty_list <- function(x) {
    if (!is.list(x))
        return(FALSE)
    if (length(x)) {
        nms <- names(x)
        if (is.null(nms) || any(nms == ""))
            return(FALSE)
    }
    TRUE
}
