load_config <- function(output_dir, config_file, scenario, scenario_default, call) {

    # If people aren't using configuration files then create a dummy with the
    # default config name.
    if (!file.exists(config_file)) {
        config <- list(NULL)
        names(config) <- scenario_default
        return(config)
    }

    # helper function for quoting input (saves writing speech marks)
    cc <- function(...) as.character(substitute(list(...))[-1L])

    # function to tag a file as an input
    INFILE <- function(x) {
        if (!is.character(x) || length(x) != 1L || is.na(x)) {
            stop("`INFILE` marker must only be applied to character strings.")
        }

        if (!file.exists(x)) {
            stopitf("File `{x}` does not exist.")
        }

        `attr<-`(x, "INFILE", TRUE)
    }

    # function to tage a file as an output
    OUTFILE <- function(x) {
        if (!is.character(x) || length(x) != 1L || is.na(x)) {
            stop("`OUTFILE` marker must only be applied to character strings.")
        }
        x <- file.path(output_dir, x)
        `attr<-`(x, "OUTFILE", TRUE)
    }

    # Ensure modifyList is also available
    modifyList <- utils::modifyList

    allow_list <- list(
        c('<-', '=', '+', '-', '*', ':'),
        'as.Date',
        c('array', 'matrix'),
        c('list', 'data.frame'),
        c('c', 'cc'),
        c('[', '[[', '$'),
        c('$<-', '[<-'),
        c('Sys.Date', 'Sys.time'),
        c('seq', 'sequence', 'seq_len'),
        'file.path',
        'modifyList',
        'INFILE',
        'OUTFILE'
    )
    allowed <- unlist(allow_list)
    parent <- list2env(mget(allowed, inherits = TRUE), parent = emptyenv())

    # Now create an environment with the given parent
    envir <- new.env(parent = parent)

    # source the input file in to our minimal environment with custom error
    # handling
    withCallingHandlers(
        sys.source(file = config_file, envir = envir, chdir = FALSE, keep.source = FALSE),
        error = function(cond) {
            # Add additional information to the error message when functions are
            # not available in the environment. Errors from sys.source are not
            # classed so we condition on the content of the associated message.
            cnd_msg <- conditionMessage(cond)
            if (startsWith(cnd_msg, "could not find function ")) {
                allowed_strings <- vapply(allow_list, toString, "")
                stopitf(
                    c(
                        "Unable to load configuration file: {cnd_msg}",
                        "Only the following functions are available to use in configuration files:",
                        sprintf("  %s", allowed_strings)
                    ),
                    .call = call
                )
            }
            stopitf(
                c("Unable to load configuration file.", cnd_msg),
                .call = call
            )
        }
    )

    .all_named <- function(x) {
        names <- names(x)
        if (is.null(names) || !all(nzchar(names)) || anyDuplicated(names))
            return(FALSE)

        for (n in names) {
            xx <- x[[n]]
            if (is.list(xx) && !.all_named(xx))
                return(FALSE)
        }
        TRUE
    }

    .any_null <- function(x) any(unlist(if (is.list(x) && !is.object(x)) lapply(x, .any_null) else is.null(x)))

    # Check that the 'default' configuration exists in the environment
    if (is.null(out <- get0(scenario_default, envir, inherits = FALSE))) {
        stopitf(
            "Cannot find `scenario_default` entry ({scenario_default}) in the configuration file.",
            .call = call
        )
    }

    # Check that default is a list
    if (!is.list(out) || is.data.frame(out)) {
        stopitf(
            "`scenario_default` entry must be a named list.",
            .call = call
        )
    }

    # Check that default is a named list
    if (!.all_named(out)) {
        stopitf(
            "`scenario_default` entry ({scenario_default}) must be a non-empty and uniquely-named list.",
            .call = call
        )
    }

    if (missing(scenario) || is.null(scenario))
        return(out)

    # Check that the 'config' configuration exists in the environment
    if (is.null(conf <- get0(scenario, envir, inherits = FALSE))) {
        stopitf(
            "Cannot find `scenario` entry ({scenario}) in the configuration file.",
            .call = call
        )
    }

    # Check that config is a list
    if (!is.list(conf) || is.data.frame(conf)) {
        stopitf(
            "`scenario` entry ({scenario}) must be a named list.",
            .call = call
        )
    }

    # Check that config is a named list
    if (!.all_named(conf)) {
        stopitf(
            "`scenario` entry ({scenario}) must be a non-empty and uniquely-named list.",
            .call = call
        )
    }

    out <- modifyList(out, conf, keep.null = TRUE)

    if (.any_null(out)) {
        stopitf(
            c(
                "Failed to load `{scenario}` configuration as it contained NULL values.",
                "Please use an alternative to NULL as these are disallowed in configuration files."
            ),
            .call = call
        )
    }
    out

}
