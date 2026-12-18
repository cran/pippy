.make_function_dependency_table <- function(env) {

    # Get dependencies of all functions in the environment:
    # - This will be a tibble with 1 row per function with columns 'to', the function,
    #   and 'from', it's dependencies.
    # - The environment has already been checked (by .source_r_functions) to
    #   have only functions and no duplicate names.
    funs <- names(env)
    deps <- lapply(
        funs,
        function(x) {
            # NOTE: I couldn't get codetools::findGlobals to work in the
            #       environment how I wanted it to. Seems like `globals` has got
            #       this wrapping of codetools sussed so we use that.
            y <- globals::findGlobals(get(x, envir = env), envir = env)
            y <- eval(y, envir = env)
            y[y %in% funs]
        }
    )
    out <- .data_frame(to = funs, from = deps)

    # Make edgelist compatible with igraph:
    edgelist <- .mapply(
        FUN = function(to, from) {
            n <- length(from)
            out <- matrix(c(from, rep(to, n)), nrow = n, ncol = 2)
            `colnames<-`(out, c("from", "to"))
        },
        dots = list(from = out$from, to = out$to),
        NULL
    )
    edgelist <- do.call(rbind, edgelist)

    # create igraph from edgelist so we can use igraphs topological sort to get
    # an ordering of functions to call
    graph <- igraph::graph_from_edgelist(edgelist)
    order <- igraph::as_ids(igraph::topo_sort(graph))

    # order our dependency table by this
    if (length(order)) {
        out <- dplyr::right_join(
            .data_frame(to = order),
            out,
            by = "to"
        )
    }

    out <- .all_deps(out)

    # Pull out the function body for later use in hash
    out$body <- lapply(
        X = out$to,
        FUN = function(x) {
            fun <- get(x, envir = env)
            attributes(fun) <- NULL
            # TODO: is there a benefit to hashing this now (e.g. memory/copying)
            body(fun)
        }
    )

    # Create a hash using the function, and all it's dependencies
    out$hash <- lapply(
        X = seq_along(out$to),
        FUN = function(x) {
            hash <- out[match(unlist(out[x, "from"], use.names = FALSE), out$to), "body"]
            c(out$body[x], hash)
        }
    )

    out
}

.all_deps <- function(fun_table) {
    new <- lapply(
        fun_table$to,
        function(x) {
            deps <- character(0)
            .deps <- function(y) {
                current <- fun_table[fun_table$to == y, "from", drop = FALSE][[1]][[1]]
                current <- current[current != x]
                if (length(current)) {
                    for (i in current) {
                        if (!i %in% deps) {
                            deps <<- c(deps, i)
                            .deps(i)
                        }
                    }
                }
            }
            .deps(x)
            unique(deps)
        }
    )
    fun_table$from <- new
    fun_table
}
