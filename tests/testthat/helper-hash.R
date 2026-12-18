skip_if_big_endian <- function() {
    skip_if(
        identical(.Platform$endian, "big"),
        "Skipping on big-endian platform."
    )
}

with_srcref <- function(src, env = caller_env(), file = NULL) {
    file <- file %||% tempfile("sourced", fileext = ".R")
    on.exit(unlink(file))

    writeLines(src, file)
    source(file, local = env, keep.source = TRUE)
}
