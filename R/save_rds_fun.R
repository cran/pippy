.save_rds_fun <- function(saveRDS_args) {

    if (!.is_named_or_empty_list(saveRDS_args))
        stop("`saveRDS_args` must be a named (or empty) list.")

    if (length(saveRDS_args)) {
        nms <- names(saveRDS_args)
        allowed <- names(formals(base::saveRDS))
        idx <- !nms %in% allowed
        if (any(idx)) {
            idx <- match(TRUE, idx)
            arg <- nms[idx]
            stopitf("`{arg}` is not a valid argument to `base::saveRDS()`.")
        }
        fn <- function(object, file) {
            do.call(
                saveRDS,
                modifyList(saveRDS_args, list(object = object, file = file), keep.null = TRUE)
            )
        }
    } else {
        fn <- function(object, file) saveRDS(object = object, file = file)
    }
    fn
}
