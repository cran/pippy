# Remove outer braces
# Remove any additional attributes and return list of expressions
debrace <- function(exprs, call = sys.call(-1)) {

    # TODO - eventually we want to handle files but for now we error if not expressions
    if (!is.language(exprs) || is.symbol(exprs)) {
        stopitf(
            "The input `x` must be an embraced set of expressions (or a single expression)",
            .call = call
        )

    }

    if (identical(exprs[[1]], as.symbol("{"))) {
        exprs <- as.list(exprs)
        out <- exprs[-1]
    } else {
        out <- list(exprs)
    }
    if (!length(out))
        stopitf("Pipeline cannot be empty.", .call = call)

    attributes(out) <- NULL
    lapply(out, removeSource)
}
