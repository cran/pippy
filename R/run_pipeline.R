#' Run a pipeline
#'
#' `run_pipeline()` manages the running of a user-defined pipeline across
#' multiple scenarios. Different stages of analysis are defined as functions
#' which are then brought together as a pipeline using a syntax that is a
#' reduced subset of R. This pipeline is represented as a directed acyclic
#' graph allowing us to employ a robust approach to work planning and caching.
#'
# -------------------------------------------------------------------------
#' @param x `[expression]`
#'
#' \R Expression of pipeline assignments.
#'
#' See details for information on the supported syntax.
#'
#' @param ...
#'
#' Not currently used.
#'
#' @param scenario `[character]`
#'
#' Scenario(s) to run on top of `scenario_default`.
#'
#' These represent the file configurations you wish to loop over.
#'
#' The configuration file will first be parsed looking for a
#' named-list entry corresponding to the value of the `scenario_default`
#' argument. The chosen scenarios are then layered on top of this default using
#' `utils::modifyList()`. The default scenario is always run first.
#'
#' @param scenario_default `[character]`
#'
#' The default scenario to consider. That is, the scenario on which the
#' specified scenarios are layered.
#'
#' If no configuration file exists this will represent the folder under the
#' `output_dir` where file output and cached objects are stored as well as the
#' element of the resulting list output.
#'
#' @param pipeline_dir `[character]`
#'
#' The directory you wish to run the the pipeline relative to.
#'
#' @param relative_config_file `[character]`
#'
#' The configuration file.
#'
#' Must be a none-nested and given relative to `pipeline_dir`.
#'
#' See details for information on the configuration file format.
#'
#' @param relative_function_dir `[character]`
#'
#' The directory to look for user defined pipeline functions.
#'
#' Must be a none-nested and given relative to `pipeline_dir`.
#'
#' @param relative_output_dir `[character]`
#'
#' The directory for output.
#'
#' Must be a none-nested and given relative to `pipeline_dir`.
#'
#' @param force `[bool]`
#'
#' Do you want to force a run of the pipeline.
#'
#' If TRUE, then cached objects are removed and the pipeline is (re)run.
#'
#' @param saveRDS_args `[list]`
#'
#' List of additional arguments passed to `saveRDS()`.
#'
#' This argument allows you to pass additional arguments to that function
#' (e.g. `list(compress = "zstd")`)
#'
#' @param readRDS_args  `[list]`
#'
#' List of additional arguments passed to `readRDS()`.
#'
#' @param return `[bool]`
#'
#' Should the output be returned.
#'
#' Defaults to TRUE, but when running across multiple scenarios and with outputs
#' that use a large amount of memory it can be useful to set `FALSE`.
#'
#' If `FALSE`, a successful run will return `NULL` invisibly.
#'
#' @param gc `[bool]`
#'
#' Should we force calls to `gc()` whilst running the pipeline.
#'
#' For pipeline's creating large objects, setting this to TRUE *may* help reduce
#' memory consumption.
#'
#' @param optimise_for_memory `[bool]`
#'
#' If `TRUE` then when a target is no longer needed in the calculation of
#' subsequent targets they are removed from memory and a forced gc is called.
#'
#' When the objects are needed by subsequent scenarios they will be reloaded
#' from disk.
#'
#' This can only be `TRUE` when `return = FALSE`.
#'
#'
# -------------------------------------------------------------------------
#' @details
#'
#' Normally a pipeline expression will involve multiple assignments need
#' embracing to represent a single expression. The syntax has a few additional
#' requirements:
#'
#' - The left-hand-side (target) of each assignment must be uniquely named.
#'
#' - Function calls on the right-hand-side (rhs) must be defined in the function
#' directory (see `relative_function_dir`) or contained in the base R or stats
#' namespaces.
#'
#' - The target names cannot match the names of functions in base R, or those
#' contained in the function directory.
#'
#' - The order of assignments is not important as it is determined at runtime.
#'
#' - Values from the configuration file (see `relative_config_file`) are accessed
#' by the special `CONFIG` value (a list which can be subset using the `$`
#' symbol).
#'
#' - For serialising objects to disk we utilise R's rds format (with the ability
#' to pass arguments through via `saveRDS_args`). This means that functions seen
#' on the RHS of the expressions should only return objects that are
#' unserialisable by `readRDS()`.
#'
#' Configuration files are simply R scripts where scenarios are defined by named
#' lists. They are are evaluated in a dedicated environment where we enable two
#' special functions:
#'
#' - `INFILE()` marks a file as an input. This ensures that `run_pipeline()`
#'   knows to keep a hash of the object and to monitor it for future changes
#'   when the pipeline is rerun.
#'
#' - `OUTFILE()` marks a file name as an output. This ensures that outputs from
#'   different scenarios (see later) do not overwrite one another (output files
#'   get saved in a scenario-dependent directory). It also ensures that output
#'   files are recreated if they are deleted.
#'
#' # Caveats
#'
#' - When working out which stages of a pipeline need rerunning we take in to
#'   account functions defined by the user in the function directory. We do not
#'   account for functions of called packages or base R and stats. This means
#'   that updating packages (or R itself) can potentially invalidate the cache
#'   so it is the users responsibility to maintain a consistent environment, or
#'   `force` a rerun of the pipeline where necessary. Future versions of pippy
#'   will warn when underlying package versions (or R itself) change between runs.
#'
#' - The only global object we account for is `.Random.seed`. If you wish to
#'   take advantage of object caching then it is important to set a seed before
#'   running a pipeline. This seed will then be utilised at the start of each
#'   scenario run.
#'
# -------------------------------------------------------------------------
#' @returns
#'
#' A named list of outputs for each configuration.
#'
# -------------------------------------------------------------------------
#' @examples
#' # generate a demo pipeline with a single scenario
#' dir <- create_skeleton_pipeline(tempfile())
#'
#' # Note the configuration file and the folder of R functions
#' list.files(dir, all.files = TRUE, recursive = TRUE, no.. = TRUE)
#'
#' # Run the pipeline with the default configuration (see config.R)
#' out <- run_pipeline(
#'     {
#'         raw   <- load_dat(CONFIG$in_csv)
#'         clean <- wrangle_dat(raw, CONFIG$rows)
#'         plot  <- plot_dat(clean, CONFIG$out_plot)
#'     },
#'     pipeline_dir = dir,
#'     scenario = "default"
#' )
#'
#' # output in a list
#' str(out$default$raw)
#' str(out$default$clean)
#' out$default$plot
#'
#' # run with the 'production' configuration as well (see config.R)
#' out <- run_pipeline(
#'     {
#'         raw   <- load_dat(CONFIG$in_csv)
#'         clean <- wrangle_dat(raw, CONFIG$rows)
#'         plot  <- plot_dat(clean, CONFIG$out_plot)
#'     },
#'     pipeline_dir = dir,
#'     scenario = c("default", "production")
#' )
#'
#' unlink(dir)
#'
# -------------------------------------------------------------------------
#' @export
run_pipeline <- function(
    x,
    ...,
    scenario              = getOption("pipeline.scenario_default", "default"),
    scenario_default      = getOption("pipeline.scenario_default", "default"),
    pipeline_dir          = ".",
    relative_config_file  = getOption("pipeline.config_file", "config.R"),
    relative_function_dir = getOption("pipeline.function_dir", "R"),
    relative_output_dir   = getOption("pipeline.output_dir", "output"),
    force                 = FALSE,
    saveRDS_args          = list(),
    readRDS_args          = list(),
    return                = TRUE,
    gc                    = FALSE,
    optimise_for_memory   = FALSE
) {

    # Capture the calling function for error messaging
    call <- sys.call()

    # Ensure we trigger missing argument error at the top level
    # NOTE: this is done due to `x` only being used within the substitute call below
    if (missing(x))
        force(x)

    # Convert to a debraced list of expressions with any other attributes removed (e.g. srcref)
    exprs <- debrace(substitute(x))

    # We want all other arguments named if used
    assert_dots_empty(...)

    # Minimal type checking
    if (!is.character(scenario) || anyNA(scenario) || !length(scenario)) {
        stop("The `scenario` argument must be a non-missing character vector.")
    }

    if (!is.character(scenario_default) || length(scenario_default) != 1L || is.na(scenario_default)) {
        stop("The `scenario_default` argument must be a string.")
    }

    if (!is.character(pipeline_dir) || length(pipeline_dir) != 1L || is.na(pipeline_dir)) {
        stop("The `pipeline_dir` argument must be a string.")
    }

    if (!dir.exists(pipeline_dir)) {
        stopitf("The `pipeline_dir` directory `{pipeline_dir}` does not exist.")
    }

    .assert_valid_single_path(relative_config_file)
    config_file  <- file.path(pipeline_dir, relative_config_file)
    if (file.access(config_file, mode = 0)) {
        if (identical(scenario, scenario_default)) {
            # We only warn as a configuration file is not necessarily needed
            warnitf(
                "The configuration file `{config_file}` does not exist.",
                .call = call
            )
        } else {
            stopitf(
                "The configuration file `{config_file}` does not exist but a non-default scenario has been given.", # nolint: line_length_linter.
                .call = call
            )
        }
    } else {
        # Copy the configuration to a temporary file.
        # We do this as the file is read multiple times across a long period
        # TODO: is it worth reading the file in to memory just once?
        f <- tempfile()
        if (!file.copy(from = config_file, to = f)) {
            stop("Unable to copy configuration file.")
        }
        on.exit(unlink(f))
        config_file <- f
    }

    .assert_valid_single_path(relative_function_dir)
    function_dir <- file.path(pipeline_dir, relative_function_dir)
    if (!dir.exists(function_dir)) {
        stopitf("The function directory `{function_dir}` does not exist.")
    }

    .assert_valid_single_path(relative_output_dir)
    output_dir   <- file.path(pipeline_dir, relative_output_dir)

    if (.invalid_force_argument(force)) {
        stop("The `force` argument must be boolean or a non-missing character string of object names.")
    }

    if (!is.list(saveRDS_args)) {
        stop("The `saveRDS_args` argument must be a a list.")
    }

    if (!is.list(readRDS_args)) {
        stop("The `readRDS_args` argument must be a a list.")
    }

    if (!is.logical(return) || length(return) != 1 || is.na(return)) {
        stop("The `return` argument must be boolean.")
    }

    if (!is.logical(gc) || length(gc) != 1 || is.na(gc)) {
        stop("The `gc` argument must be boolean.")
    }

    if (!is.logical(optimise_for_memory) || length(optimise_for_memory) != 1 || is.na(optimise_for_memory)) {
        stop("The `optimise_for_memory` argument must be boolean.")
    }

    if (optimise_for_memory && return) {
        stop("The `optimise_for_memory` argument can only be TRUE when `return == FALSE`.")
    }




    tryCatch(
        expr = {
            od <- setwd(pipeline_dir)
            .run_pipeline(
                exprs,
                ...,
                scenario              = scenario,
                scenario_default      = scenario_default,
                pipeline_dir          = pipeline_dir,
                config_file           = config_file,
                function_dir          = function_dir,
                output_dir            = output_dir,
                force                 = force,
                saveRDS_args          = saveRDS_args,
                readRDS_args          = readRDS_args,
                return                = return,
                call_env              = call,
                gc = gc,
                optimise_for_memory = optimise_for_memory
            )
        },
        finally = setwd(od)
    )
}

.run_pipeline <- function(
    exprs,
    ...,
    scenario,
    scenario_default,
    pipeline_dir,
    config_file,
    function_dir,
    output_dir,
    force,
    expunge,
    saveRDS_args,
    readRDS_args,
    return,
    call_env,
    gc,
    optimise_for_memory
) {

    # Create our functions for loading and saving RDS files (allowing extra arguments from user)
    read_rds <- .read_rds_fun(readRDS_args)
    save_rds <- .save_rds_fun(saveRDS_args)

    # First source the r files in the function directory.
    # For these files we:
    #   - check that they only contain assignments of functions;
    #   - check that the function names are unique across the entire directory;
    #   - do not overload the names of base R functions;
    #   - source in a new environment whose parent is the base environment.
    env <- .source_r_functions(function_dir, call = call_env)

    # Make table of user functions, their dependencies and their hash
    function_dependencies <- .make_function_dependency_table(env)

    # Validate the pipeline and ensure no name clashes with user functions.
    # NOTE 1: The pipeline can still be invalid after this stage as no evaluation
    #         is performed (only parsing).
    # NOTE 2: There is no need to actually return here as the validation either
    #         succeeds, return exprs invisibly, or we error out.
    exprs <- .validate_pipeline(
        exprs,
        not_allowed_functions = names(env),
        not_allowed_special = c("CONFIG", "OUTFILE"),
        call = call_env
    )

    # Create a list of expressions of the form LHS = LHS <- RHS, based on the
    # LHS (target) and RHS (thing to evaluate) of the input
    named_exprs <- exprs
    names(named_exprs) <- vapply(exprs, function(y) deparse1(.subset2(y, 2)), "")

    # First pull out the right-hand side of the pipeline assignment
    # This will be the relevant function call
    rhs <- lapply(named_exprs, .subset2, 3)

    # The first scenario run must always be the default
    scenario <- unique(c(scenario_default, scenario))

    # Create cache directory
    cache_dir <- file.path(pipeline_dir, ".pipeline_cache")
    if (dir.exists(cache_dir)) {
        files <- list.files(cache_dir, all.files = TRUE, no.. = TRUE)
        extensions <- unique(tools::file_ext(files))
        if (length(files) && (length(extensions) != 1 || extensions != "rds")) {
            stopitf(
                c(
                    "The cache directory `{cache_dir}` is corrupted. Only rds files created by `run_pipeline` should be stored in this directory.", # nolint: line_length_linter.
                    "Please move any other files and run again."
                )
            )
        }
    } else if (!dir.create(cache_dir, recursive = TRUE)) {
        stopitf("Unable to create the cache directory `{cache_dir}`.")
    }

    # cache_file
    cache_file  <- file.path(cache_dir, "_cache_.rds")

    # Loop over scenarios
    output <- vector("list", length = length(scenario))
    names(output) <- scenario

    base_output_dir <- output_dir

    original_seed <- get_seed()

    # If `force` we clear out the relevant scenario
    # TODO - can we make these safer? Above we have already enforced only rds files.
    if (isTRUE(force)) {
        string <- to_string(scenario)
        msg <- (
            ngettext(
                length(scenario),
                sprintf("\u2139 Forcing fresh run of scenario: %s.", string),
                sprintf("\u2139 Forcing fresh run of scenarios: %s.", string)
            )
        )
        message(messageCondition(strwrap(msg, width = 80, exdent = 2)))
        .clear_scenario_cache(
            cache_dir = cache_dir,
            cache_file = cache_file,
            scenario = scenario
        )
    } else if (is.character(force)) {
        # TODO
        stop("Using a character value for `force` is not yet implemented.")
    }

    # get everything ready to save
    out_dat <- .load_cache_rds(file = cache_file, scenario = scenario, targets = names(named_exprs))

    # Keep track of what's in memory so we can possibly use
    in_memory <- character(length(named_exprs))
    names(in_memory) <- names(named_exprs)

    # Make an environment to return the result with the previously made
    # environment as a parent.
    result <- new.env(parent = env)

    for (i in seq_along(scenario)) {

        set_seed(original_seed)

        config <- scenario[i]

        header_message(sprintf("Starting pipeline with `%s` configuration", config))

        # Ensure there is an output directory
        output_dir <- file.path(base_output_dir, config)
        if (!dir.exists(output_dir) && !dir.create(output_dir, recursive = TRUE)) {
            stopitf("Unable to create directory `{output_dir}`.")
        }

        # Load the configuration and assign in to the created environment
        # TODO - config should first be saved to a temporary file and read from there
        #          to
        CONFIG <- load_config(
            output_dir = output_dir,
            config_file = config_file,
            scenario = config,
            scenario_default = scenario_default,
            call = call_env
        )
        assign("CONFIG", CONFIG, envir = env)

        # Make a call table with 1 row per dependency and an accompanying
        # - target (the lhs)
        # - call (the relevant call)
        # This table also includes a token 'type' and, where appropriate a value.
        # CONFIG values get a row each but have NA for 'dependency' and 'type'
        dependency_table <- withCallingHandlers(
            make_dependency_table(named_exprs, CONFIG, rhs),
            pipeline_internal = function(cnd) {
                which <- cnd$pipeline_target
                stopitf(
                    c("Invalid pipeline dependency for target `{which}`.", conditionMessage(cnd)),
                    .call = call_env
                )
            },
            pipeline_internal2 = function(cnd) {
                which <- cnd$pipeline_expression
                stopitf(
                    c("Invalid pipeline expression, `{which}.", conditionMessage(cnd)),
                    .call = call_env
                )
            },
            pipeline_internal3 = function(cnd) {
                stopitf(
                    c("Invalid Configuration file.", conditionMessage(cnd)),
                    .call = call_env
                )
            }
        )

        still_required <- dependency_table[, c("target", "dependency", "type")]
        still_required <- dependency_table[dependency_table$type == "pipeline-symbol", , drop = FALSE]

        temp_hash_table <- make_temp_hash_table(out = dependency_table, fun_table = function_dependencies, rhs = rhs)

        # the order in which we must evaluate the target calls
        ordered_calls <- make_order(temp_hash_table)

        for (name in ordered_calls) {

            # Get current seed
            current_seed <- get_seed()

            # Make an object hash with, and without, seed.
            hash_table <- make_hash_table(temp_hash_table, ordered_calls, rhs)
            hash_without_seed <- hash_table[[name]]
            hash_with_seed <- hash(c(current_seed, hash_without_seed))
            temp_hash_table[temp_hash_table$target == name,]$hash <- hash_with_seed
            filepath_with_seed <- file.path(cache_dir, sprintf("%s.rds", hash_with_seed))

            rerun <- FALSE
            if (file.exists(filepath_with_seed)) {

                if (!rerun) {
                    tmp <- dependency_table[dependency_table$target == name & (dependency_table$type %in% "config-outfile"),] # nolint: scalar_in_linter, line_length_linter.
                    for (d in tmp$value) {
                        if (!file.exists(d)) {
                            rerun <- TRUE
                            break
                        }
                    }
                }

                if (!rerun) {
                    # first look for object with seed
                    if (in_memory[name] == filepath_with_seed) {
                        message(sprintf("\u2139 Using object `%s` from memory.", name))
                    } else {
                        message(sprintf("\u2139 Loading object `%s` from disk cache.", name))
                        assign(name, read_rds(filepath_with_seed), envir = result)
                        in_memory[name] <- filepath_with_seed
                    }
                    end_seed <- out_dat[out_dat$hash_with_seed == hash_with_seed, "end_seed", drop = TRUE]
                    if (length(end_seed)) {
                        end_seed <- end_seed[[length(end_seed)]]
                        out_dat <- .update_out_dat(
                            out_dat,
                            scenario = config,
                            target = name,
                            hash_with_seed = hash_with_seed,
                            start_seed = list(current_seed),
                            end_seed = list(end_seed)
                        )
                        .save_cache_rds(out_dat, file = cache_file)
                        set_seed(end_seed)
                    } else {
                        # something must have gone wrong so we force a rerun
                        warning(gettextf("Problem with stored seeds. Forcing a rerun of `%s`.", name))
                        rerun <- TRUE
                    }
                }
            } else {
                rerun <- TRUE
            }

            if (rerun) {
                # Finally run from scratch
                message(sprintf("\u2139 Running function to generate object `%s`.", name))
                withCallingHandlers(
                    eval(named_exprs[[name]], result),
                    error = function(cond) {

                        # remove arguments (TODO - turn this to function)
                        string_expression <- named_exprs[[name]]
                        string_expression[[3L]] <- call(as.character(string_expression[[3L]][[1L]]))
                        string_expression <- deparse1(string_expression, collapse = '\n', width.cutoff = 60)

                        # just rethrow the message for now
                        stopitf(
                            c(
                                "Failed to evaluate the following assignment:",
                                "{string_expression}",
                                conditionMessage(cond)
                            ),
                            .call = call_env
                        )
                    }

                )
                message(sprintf("\u2139 Saving `%s` to disk.", name))
                save_rds(result[[name]], file = filepath_with_seed)
                in_memory[name] <- filepath_with_seed
                end_seed <- get_seed()
                out_dat <- .update_out_dat(
                    out_dat,
                    scenario = config,
                    target = name,
                    hash_with_seed = hash_with_seed,
                    start_seed = list(current_seed),
                    end_seed = list(end_seed)
                )
                .save_cache_rds(out_dat, file = cache_file)
            }

            if (optimise_for_memory) {
                still_required <- still_required[still_required$target != name, , drop = FALSE]
                if (!name %in% still_required$dependency) {
                    rm(list = name, envir = result)
                    in_memory[name] <- ""
                }
            }

            # TODO - Trying to see if we can force RStudio to release memory.
            #        It seems to have more issues than just using R CMD
            if (gc || optimise_for_memory) {
                gc(verbose = FALSE, reset = TRUE, full = TRUE)
            }

        }

        if (return) {
            output[[config]] <- as.list(result)
        }
    }

    # TODO: fix
    files <- list.files(cache_dir, full.names = TRUE)
    keep <- unique(out_dat$hash_with_seed)
    keep <- file.path(cache_dir, sprintf("%s.rds", keep))
    keep <- c(keep, cache_file)
    remove <- files[!files %in% keep]
    # TODO check this
    if (length(remove)) {
        header_message("Starting cleanup")
        message("\u2139 Removing old objects that are no longer needed.")
        file.remove(remove)
    }

    # FIXME - Trying to see if we can force RStudio to release memory.
    #         It seems to have more issues than just using R CMD
    if (gc) gc(verbose = FALSE, reset = TRUE, full = TRUE)

    header_message("pipeline(s) finished")

    if (return) output else invisible(NULL)
}

.invalid_force_argument <- function(x) {
    if (is.logical(x))
        return(length(x) != 1L || is.na(x))

    if (!is.character(x))
        return(TRUE)

    anyNA(x) || !length(x)
}

.update_out_dat <- function(
    x,
    scenario,
    target,
    hash_with_seed,
    start_seed,
    end_seed
) {
    tmp <- .data_frame(
        scenario = scenario,
        target = target,
        hash_with_seed = hash_with_seed,
        start_seed = start_seed,
        end_seed = end_seed
    )
    x <- rbind(x, tmp)
    dups <- duplicated(x[c("scenario", "target")], fromLast = TRUE)
    x[!dups, , drop = FALSE]
}

.save_cache_rds <- function(data, file, version = "0.0.0.1") {

    dat <- list(data = data, version = version)
    saveRDS(dat, file = file)
}

.load_cache_rds <- function(file, scenario, targets) {
    if (file.exists(file)) {
        # We allow for some form of versioning in future
        dat <- readRDS(file)
        version <- dat$version
        dat <- dat$data
    } else {
        dat <- list2DF(list(
            scenario = character(),
            target = character(),
            hash_with_seed = character(),
            start_seed = list(),
            end_seed = list()
        ))
    }
    dat[dat$scenario %in% scenario & dat$target %in% targets,]
}
