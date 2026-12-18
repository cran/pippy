#' Create a demo pipeline
#'
# -------------------------------------------------------------------------
#' Sets up an example pipeline which can be used as the basis for your own.
#'
# -------------------------------------------------------------------------
#' @param dir
#'
#' Directory you wish to create the pipeline in.
#'
# -------------------------------------------------------------------------
#' @returns
#'
#' Absolute path of the created pipeline directory (invisibly).
#'
# -------------------------------------------------------------------------
#' @examples
#'
#' dir <- create_skeleton_pipeline(tempfile())
#'
#' # Note the configuration file and the folder of R functions
#' list.files(dir, all.files = TRUE, recursive = TRUE, no.. = TRUE)
#'
#' unlink(dir)
#'
# -------------------------------------------------------------------------
#' @export
create_skeleton_pipeline <- function(dir) {

    # trigger error if dir not supplied
    force(dir)

    if (!dir.create(dir, recursive = TRUE, showWarnings = TRUE)) {
        stopitf("Unable to create directory `{dir}`.")
    }

    root <- normalizePath(dir)

    from <- list.files(
        system.file("templates", "mtcars", package = "pippy"),
        full.names = TRUE,
        all.files = TRUE,
        recursive = FALSE,
        include.dirs = TRUE,
        no.. = TRUE
    )

    idx <- file.copy(from, root, recursive = TRUE)
    if (!all(idx)) {
        f <- from[match(FALSE, idx)]
        if (unlink(root, recursive = TRUE)) {
            stopitf(
                c(
                    "Unable to create template pipeline project.",
                    "File `{f}` failed to copy over.",
                    "Cleaning up of directory `{simple}` failed. Please remove manually."
                )
            )

        }
        stopitf(
            c(
                "Unable to create template pipeline project.",
                "File `{f}` failed to copy over."
            )
        )
    }
    path <- file.path(dir, "data")
    if (!dir.create(path, recursive = TRUE, showWarnings = FALSE)) {
        stopitf("Unable to create directory `{path}`.")
    }

    write.csv(
        cbind(car = rownames(datasets::mtcars), datasets::mtcars),
        file = file.path(path, "mtcars.csv"),
        row.names = FALSE
    )


    message(sprintf("\u2714 Template pipeline created in `%s`.", dir))

    invisible(root)
}
