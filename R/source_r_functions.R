# For R files we:
#   - check that they only contain assignments of functions;
#   - check that the function names are unique across the entire directory;
#   - do not overload the names of base R or stats functions;
#   - do not have a function with the name CONFIG; and
#   - source in a new environment whose parent is the base environment.
#
# Return the aforementioned environment
.source_r_functions <- function(dir, call = sys.call(-1L)) {

    # Get the list of R files in the function directory.
    # NOTE: Use radix sort as this should use C collation and will remain consistent.
    files <- list.files(
        path = dir,
        "*.[rR]$",
        all.files = TRUE,
        full.names = TRUE,
        recursive = TRUE
    )
    files <- sort(files, method = "radix")

    # Capture a list of all function names we see and the file we see them in
    names <- NULL
    namefile <- hashtab(size = 32)

    # Get names of functions in the base name space to check that we do not overload
    basens <- getNamespaceExports("base")
    exported <- .data_frame(export = basens, package = "base")

    # Create environment to load things in to
    # NOTE: We only give access to the base and stats environment
    env <- new.env(parent = baseenv())
    statsns <- getNamespaceExports("stats")
    statsns <- statsns[!statsns %in% basens]
    stats_exports <- mget(statsns, envir = asNamespace("stats"))
    list2env(stats_exports, env)
    env <- new.env(parent = env)

    exported <- rbind(exported, .data_frame(export = statsns, package = "stats"))

    # Loop over all R files found in the given directory
    for (f in files) {

        # Parse the file.
        expr <- withCallingHandlers(
            parse(f, keep.source = TRUE),
            error = function(cond) {
                stopit(
                    paste(
                        c(
                            sprintf("Unable to load function directory as failed to parse `%s`", f),
                            "Caused by error in parse():",
                            conditionMessage(cond)
                        ),
                        sep = "\n"
                    ),
                    .call = call
                )
            }
        )

        # First check we have only assignments present in the file
        all_subexpr <- lapply(expr, .subset2, 1)
        idx <- vapply(all_subexpr, .is_assignment_symbol, TRUE)
        if (!all(idx)) {
            lines <- .pull_expression_lines(expr, match(FALSE, idx))
            line_number <- lines$line_number
            stopitf(
                c(
                    "The function directory should contain files with only assignments.",
                    "{f}:{line_number} contains non-assigments:",
                    lines$lines
                ),
                .call = call
            )
        }

        # TODO - I'm not sure why I'm restricting to only function definitions
        #      - Remove if I cannot remember a good reason!!!
        rhs <- lapply(expr, function(x) .subset2(.subset2(x, 3), 1))
        idx <- vapply(rhs, identical, TRUE, as.symbol("function"))
        if (!all(idx)) {
            lines <- .pull_expression_lines(expr, match(FALSE, idx))
            line_number <- lines$line_number
            stopitf(
                c(
                    "The function directory should contain files with only function definitions.",
                    "{f}:{line_number} contains non-function assigments:",
                    lines$lines
                ),
                .call = call
            )
        }

        # Enforce unique names to functions to so users do not need to worry
        #   about the order files are sourced

        # Unique names at the file level
        # TODO - Add line numbers to error message
        lhs <- lapply(expr, .subset2, 2)
        if (anyDuplicated(lhs)) {
            fun <- as.character(lhs[[match(TRUE, duplicated(lhs))]])
            stopitf(
                c(
                    "Functions across R files must be uniquely named.",
                    "There are multiple functions named '{fun}' within `{f}`}."
                ),
                .call = call
            )
        }

        # Unique names at the directory level
        # TODO - Add line numbers to error message
        fun_names <- vapply(lhs, as.character, "")
        idx <- fun_names %in% names
        if (any(idx)) {
            nm <- fun_names[match(TRUE, idx)]
            file1 <- namefile[[nm]]
            stopitf(
                c(
                    "Functions across R files must be uniquely named.",
                    "Definitions for `{nm}()` are found in both `{file1}` and `{f}`."
                ),
                .call = call
            )
        }

        # Don't allow functions that clash with the base R namespace
        # TODO - Add line numbers to error message
        idx <- fun_names %in% exported$export
        if (any(idx)) {
            nm <- fun_names[match(TRUE, idx)]
            pkg <- with(exported, package[export == nm][1])
            stopitf(
                c(
                    "User defined functions must not mask those of base R or the stats package.",
                    "Function `{nm}()` in `{f}` would mask `{pkg}::{nm}()`."
                ),
                .call = call
            )
        }

        # Don't allow functions that clash with the special CONFIG token
        # TODO - Add line numbers to error message
        idx <- fun_names == "CONFIG"
        if (any(idx)) {
            nm <- fun_names[match(TRUE, idx)]
            stopitf(
                c(
                    "User defined functions must not be called CONFIG.",
                    "There is a function called CONFIG in `{f}`."
                ),
                .call = call
            )
        }

        # Add the functions seen to the monitoring vector/hashtab
        names <- c(names, fun_names)
        for (nm in fun_names) {
            namefile[[nm]] <- f
        }


        # Finally source the file
        withCallingHandlers(
            sys.source(f, envir = env, chdir = TRUE, keep.source = TRUE, keep.parse.data = TRUE),
            error = function(cond) {
                stopit(
                    paste(
                        c(
                            "Unable to load function directory as failed to source `{f}`. Caused by error in sys.source():",
                            conditionMessage(cond)
                        ),
                        sep = "\n"
                    ),
                    .call = call
                )
            }
        )
    } # End of loop over files

    # Return the environment of functions
    env
}

# Used to pull out the relevant lines of code in the source for use in error messaging
.pull_expression_lines <- function(expr, id) {
    dat <- getParseData(expr)
    dat <- dat[dat$parent == 0, c("line1", "line2")][id,]
    #dat <- subset(getParseData(expr), parent == 0, c(line1, line2))[id, ]
    from <- dat$line1 - 1
    to <- dat$line2
    lines <- getSrcLines(attributes(expr)$srcfile, first = from, last = to)
    from <- from + (from == 0)
    lines <- sprintf("%d: %s", from:to, lines)
    names(lines) <- rep(" ", length(lines))
    list(lines = lines, line_number = dat$line1)
}

# Permit both `<-` and `=`
# TODO - should I restrict this to `<-` only. I'm inclined to but ...
.is_assignment_symbol <- function(x) {
    identical(x, as.symbol("<-")) || identical(x, as.symbol("="))
}
