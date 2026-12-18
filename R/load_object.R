#' Load an object from the cache
#'
# -------------------------------------------------------------------------
#' @param x `[character]`
#'
#' Object(s) to load.
#'
#' Corresponds to the target(s) of an already run pipeline.
#'
#' @param ...
#'
#' Not currently used.
#'
#' @param scenario `[character]`
#'
#' Which scenarios to consider.
#'
#' If `NULL`, objects from all scenarios present in the cache are returned.
#'
#' @param pipeline_dir `[character]`
#'
#' The main pipeline directory (where the `.pipeline_cache` is located).
#'
# -------------------------------------------------------------------------
#' @returns
#'
#' A nested list of requested scenarios and objects.
#'
# -------------------------------------------------------------------------
#' @examples
#'
#' # generate a demo pipeline with a single scenario
#' dir <- create_skeleton_pipeline(tempfile())
#'
#' # run with the 'default' and 'production' configuration but don't return
#' out <- run_pipeline(
#'     {
#'         raw   <- load_dat(CONFIG$in_csv)
#'         clean <- wrangle_dat(raw, CONFIG$rows)
#'         plot  <- plot_dat(clean, CONFIG$out_plot)
#'     },
#'     pipeline_dir = dir,
#'     scenario = c("default", "production"),
#'     return = FALSE
#' )
#'
#' str(out)
#'
#' # Loads both default and production
#' load_pipeline_object("clean", pipeline_dir = dir)
#'
#' # Loads just the production object
#' load_pipeline_object("clean", scenario = "production", pipeline_dir = dir)
#'
#' unlink(dir)
#'
#' @export
load_pipeline_object <- function(x, ..., scenario = NULL, pipeline_dir = ".") {
    if (!is.character(x) || anyNA(x) || !length(x)) {
        stop("`x` must be a non-missing character vector of object names.")
    }

    if (!is.character(pipeline_dir) || length(pipeline_dir) != 1L || is.na(pipeline_dir)) {
        stop("The `pipeline_dir` argument must be a string.")
    }

    cache_dir <- file.path(pipeline_dir, ".pipeline_cache")
    cache_file <- file.path(cache_dir, "_cache_.rds")

    if (!file.exists(cache_file)) {
        stop("Unable to find the pipeline cache. Has the pipeline been run?")
    }

    dat <- readRDS(cache_file)
    dat <- dat$data[c("scenario", "target", "hash_with_seed")]
    scenarios_present <- unique(dat$scenario)

    if (is.null(scenario)) {
        scenario <- scenarios_present
    } else {
        if (!is.character(scenario) || anyNA(scenario)) {
            stop("`scenario` must be a non-missing character vector of scenario names.")
        }
        idx <- which(!scenario %in% scenarios_present)
        if (length(idx)) {
            val <- scenario[idx[1]]
            stopitf("Unable to find scenario '{val}' in pipeline cache.")
        }
    }

    tmp <- vector("list", length = length(x))
    names(tmp) <- x
    out <- lapply(scenario, function(x) tmp)
    names(out) <- scenario

    h <- hashtab()

    for (s in scenario) {
        for (xx in x) {
            hash <- dat[dat$scenario == s & dat$target == xx, "hash_with_seed", drop = TRUE]
            if (length(hash) > 1) {
                # This shouldn't happen as we remove duplicates in run_pipeline()
                stop("Internal error")
            } else if (length(hash) == 1) {
                # This approach should help with memory by utilising shared objects where possible
                key <- file.path(cache_dir, sprintf("%s.rds", hash))
                current <- gethash(key = key, h = h, nomatch = NULL)
                if (is.null(current)) {
                    out[[s]][[xx]] <- readRDS(key)
                   sethash(h = h, key = key, value = c(s, xx))
                } else {
                    out[[s]][[xx]] <- out[[current[1]]][[current[2]]]
                }

            } else {
                out[[s]][[xx]] <- NULL
            }
        }
    }
    out


}
