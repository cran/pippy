.read_rds_fun <- function(readRDS_args) {
    if (!.is_named_or_empty_list(readRDS_args))
        stop("`readRDS_args` must be a named (or empty) list.")

    if (length(readRDS_args)) {
        nms <- names(readRDS_args)
        allowed <- names(formals(base::readRDS))
        idx <- !nms %in% allowed
        if (any(idx)) {
            idx <- match(TRUE, idx)
            arg <- nms[idx]
            stopitf("`{arg}` is not a valid argument to `base::readRDS()`.")
        }
        fn <- function(file) do.call(readRDS, modifyList(readRDS_args, list(file = file)))
    } else {
        fn <- function(file) readRDS(file = file)
    }
    fn
}
