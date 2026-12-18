# Make a call table with 1 row per dependency and an accompanying
# - target (the lhs)
# - call (the relevant call)
# This table also includes a token 'type' and, where appropriate a value.
# CONFIG values get a row each but have NA for 'dependency' and 'type'
make_dependency_table <- function(named_exprs, CONFIG, rhs) {

    # At this stage the targets are the names of the named_exprs
    targets <- names(named_exprs)

    # Now we to look at the arguments to these function calls and assign an
    # TYPE to them. These can be:
    #   - pipeline-symbol:   LHS expression name (target name). TODO - can this also be another symbol or unknown global?? # nolint: line_length_linter.
    #   - config-infile:     A value from the config file marked as INFILE.
    #   - config-constant:   All other none-file values from the config file.
    #   - config-outfile:    A value from the config file marked as OUTFILE.
    #   - pipeline-constant: I think this is atomics - TODO - seem to remember it being something else as well ...
    #
    # Returns a list of data frames (one for each target name)
    deps <- lapply(rhs, .get_single_target_deps, CONFIG = CONFIG, targets = targets)

    # Combine them in to one big table
    deps <- rbind_df(deps, names = "target")


    idx <- "CONFIG" == deps$dependency
    if (any(idx)) {
        pipeline_target <- deps$target[idx][1]
        stopitf(
            "`CONFIG` can not be passed to a function as an entire object. Please use `$` to subset specific arguments.", # nolint: line_length_linter.
            .subclass = "pipeline_internal",
            pipeline_target = pipeline_target
        )
    }
    out <- .make_plan(deps, named_exprs)

    # Add config hashes
    idx <- out$type %in% c("config-constant", "config-infile", "config-outfile")
    if (any(idx)) {
        tmp <- out[idx, c("dependency", "type", "value")]
        tmp <- tmp[!duplicated(tmp), ]
        tmp$hash <- Map(.config_hash, tmp$type, tmp$value)
        out <- dplyr::left_join(out, tmp, by = c("dependency", "type", "value"))
    } else {
        out$hash <- vector("list", nrow(out))
    }

    out[!is.na(out$dependency), ]
}
# Interpreting the dependencies (arguments) passed to a  function (the rhs of our expression).
# NOTE: we associate the target name with these dependencies (not the calling function).
.get_single_target_deps <- function(x, CONFIG, targets) {
    # recursive approach (the variables below will grow)
    dep_name  <- character()
    dep_type  <- character()
    dep_value <- list()
    .dependencies <- function(y) {
        if (is.symbol(y)) {
            # This should be the name of one of the targets or a base R function
            # TODO - anything else this could be
            dep_name  <<- c(dep_name, as.character(y))
            dep_type  <<- c(dep_type, "pipeline-symbol")
            dep_value <<- c(dep_value, list(NULL))
        } else if (is.call(y) && .is_subset_symbol(y[[1L]]) && .is_config(y)) {
            # Can now be a file value from the config (marked as INFILE or OUTFILE) or,
            #   a constant value from the configuration.
            result <- eval(y)
            dep_name  <<- c(dep_name, deparse1(y))
            if (is.null(result)) {
                code <- dep_name[[length(dep_name)]]
                stopitf("`{code}` cannot be NULL.", .subclass = "pipeline_internal3")
            }
            dep_value <<- c(dep_value, list(result))
            dep_type  <<- c(
                dep_type,
                if (is.null(attr(result, "INFILE")) && is.null(attr(result, "OUTFILE"))) {
                    "config-constant"
                } else if (is.null(attr(result, "INFILE"))) {
                    "config-outfile"
                } else {
                    "config-infile"
                }
            )
        } else if (is.call(y) && .is_subset_symbol(y[[1L]]) && as.character(y[[2L]]) %in% targets) {
            stopitf(
                "Unable to subset a target object within the pipeline expression. Pass the object to a function and subset within.", # nolint: line_length_linter.
                .subclass = "pipeline_internal2",
                pipeline_expression = deparse1(y)
            )
        } else if (is.call(y)) {
            if (length(y) > 1L) {
                # A function call so go through arguments recursively
                dep_type  <<- c(dep_type, "pipeline-function")
                dep_name  <<- c(dep_name, deparse1(y[[1L]]))
                dep_value <<- c(dep_value, list(NULL))
                for (i in seq_along(y)[-1L]) {
                    .dependencies(y[[i]])
                }
            } else {
                # TODO - what is this? Is it just atomics here.
                #      - need to remember why I added this. Things were broken but what ...
                dep_type  <<- c(dep_type, "pipeline-constant")
                dep_name  <<- c(dep_name, "")
                dep_value <<- c(dep_value, list(NULL))
            }
        } else {
            # This should be atomics
            dep_type  <<- c(dep_type, "pipeline-constant")
            dep_name  <<- c(dep_name, "")
            dep_value <<- c(dep_value, list(eval(y)))
        }
    }
    .dependencies(x)
    out <- .data_frame(dependency = dep_name, type = dep_type, value = dep_value)
    out[!is.na(out$type), ]
}

.is_subset_symbol <- function(x) {
    x == as.symbol("$") || x == as.symbol("[") || x == as.symbol("[[")
}

.is_config <- function(expr) {
    if (is.symbol(expr) && expr == quote(CONFIG)) {
        return(TRUE)
    }

    if (is.call(expr) && .is_subset_symbol(expr[[1L]])) {
        if (.is_config(expr[[3]]))
            stop("CONFIG cannot be used on the RHS of a subset")

        for (i in seq_along(expr)[-1L]) {
            if (.is_config(expr[[i]]))
                return(TRUE)
        }
    }
    FALSE
}


.make_plan <- function(deps, named_exprs) {
    # Filter out atomics (TODO - I think that's what these all are - see above)
    deps <- deps[deps$type != "pipeline-constant", ]

    # Handle (ignore) empty arguments
    deps <- deps[nzchar(deps$dependency),]

    # create igraph from edgelist so we can use igraphs topological sort to get
    # an ordering of argument/dependency resolution
    edgelist <- cbind(from = deps$dependency, to = deps$target)
    graph <- igraph::graph_from_edgelist(edgelist, directed = TRUE)
    order <- igraph::as_ids(igraph::topo_sort(graph))

    # This is for handling the CONFIG values
    x <- named_exprs[order]
    invalid <- vapply(x, is.null, TRUE)
    names(x)[invalid] <- order[invalid]

    # After this the CONFIG values will not be NULL but labelled as config-infile, config-outfile or config-constant
    # We use this later
    lu <- deps[c("dependency", "type")]
    lu <- lu[!duplicated(lu),]
    lu <- `names<-`(lu$type, lu$dependency)
    x[invalid] <- lu[order[invalid]]


    # Fill in the values from the configuration file
    dat <- .data_frame(target = names(x), call = unname(x))
    dat <- dplyr::left_join(dat, deps, by = "target")
    if (nrow(dat)) {
        lookup <- dat[dat$type %in% c("config-infile", "config-outfile", "config-constant"), c("dependency", "value")]
        lookup <- lookup[!duplicated(lookup),]
        lookup <- `names<-`(lookup$value, lookup$dependency)
        idx <- dat$target %in% names(lookup)
        dat$value[idx] <- lookup[dat$target[idx]]
    }

    # TODO - explain this!
    nodeps <- named_exprs[!(names(named_exprs) %in% dat$target)]
    nodeps <- lapply(nodeps, `attributes<-`, NULL)
    nodeps <- .data_frame(
        target = names(nodeps),
        call = unname(nodeps),
        dependency = NA_character_,
        type = NA_character_,
        value = list(NULL)
    )

    rbind(nodeps, dat)
}

.config_hash <- function(type, value) {
    # 'character' calls in this table will always be config-infile, config-outfile or config-constant
    if (identical(type, "config-infile")) {
        # for files we hash the file
        hash_file(path = value)
    } else if (identical(type, "config-constant") || identical(type, "config-outfile")) {
        # for constants or outfiles we can just use the value
        value
    } else {
        stop("Internal error")
    }
}
