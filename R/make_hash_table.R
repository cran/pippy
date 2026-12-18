make_temp_hash_table <- function(out, fun_table, rhs) {

    # Add function hashes
    idx <- out$type == "pipeline-function"
    if (any(idx)) {
        funs <- out$dependency[idx]
        out$hash[idx] <- lapply(funs, function(x) fun_table[match(x, fun_table$to, nomatch = 0L), ]$hash)
    }

    out
}

make_order <- function(out) {
    is_call <- vapply(out$call, is.language, TRUE) # probably no longer needed
    is_target <- !duplicated(out$target)
    out$target[is_call & is_target]
}

make_hash_table <- function(out, order, rhs) {

    splits <- split(out, out$target)[order]
    hashes <- character(length(order))
    names(hashes) <- order
    for (o in order) {
        dat <- splits[[o]]
        nulls <- vapply(dat$hash, is.null, TRUE)
        if (any(nulls)) {
            idx <- which(nulls)
            for (i in idx) {
                dat$hash[[i]] <- hashes[[dat$dependency[[i]]]]
            }
        }
        hashes[[o]] <- hash(list(rhs[[o]], dat$hash))
        splits[[o]] <- dat
    }

    hashes

}
