.clear_scenario_cache <- function(cache_dir, cache_file, scenario) {
    if (file.exists(cache_file)) {
        dat <- readRDS(cache_file)
        dat <- dat$data
        dat <- dat[dat$scenario %in% scenario, , drop = FALSE]
        files <- file.path(cache_dir, sprintf("%s.rds", dat$hash_with_seed))
        unlink(files)
    }
    invisible(NULL)
}
