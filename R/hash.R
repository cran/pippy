#' @useDynLib pippy, .registration = TRUE, .fixes = "C_"
NULL

hash <- function(x) {
    .Call(C_hash_, x)
}

hash_file <- function(path) {
    path <- normalizePath(path, mustWork = TRUE)
    .Call(C_hash_file, path)
}

# For tests only
ptr_init <- function() {
    .Call(C_ptr_init)
}
