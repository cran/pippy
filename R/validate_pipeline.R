.validate_pipeline <- function(
    exprs,
    not_allowed_functions,
    not_allowed_special,
    call = parent.frame(1)
) {

    # Only allow assignments (e.g. target <- fun(dependencies))
    .assert_all_assignments(exprs, call = call)

    # Ensure that each of the target symbols are unique and are valid (symbols)
    .assert_valid_targets(exprs, not_allowed_functions, not_allowed_special, call = call)

    # Ensure valid RHS
    .assert_valid_rhs(exprs, permitted = c(not_allowed_functions, not_allowed_special), call = call)

    # Return invisibly
    invisible(exprs)
}

.assert_all_assignments <- function(exprs, call = parent.frame(1)) {
    all_subexpr <- lapply(exprs, .subset2, 1)
    idx <- vapply(all_subexpr, identical, TRUE, as.symbol("<-"))
    if (!all(idx)) {
        invalid <- exprs[[match(FALSE, idx)]]
        expr_string <- deparse1(invalid, collapse = '\n', width.cutoff = 60)
        stopitf(
            c(
                "The pipeline can only contain assignments. E.g. the following expression is invalid:",
                "{expr_string}"
            ),
            .call = call
        )
    }
}

# TODO - Array syntax ... maybe?
.valid_target <- function(x) {
    is.symbol(x)
}

.assert_valid_targets <- function(
    exprs,
    not_allowed_functions,
    not_allowed_special,
    call = parent.frame(1)
) {

    # Pull out the left-hand side of all expressions as our targets.
    targets <- lapply(exprs, .subset2, 2)

    # Should have unique names
    if (anyDuplicated(targets)) {
        target <- as.character(targets[[match(TRUE, duplicated(targets))]])
        stopitf(
            c(
                "Pipeline targets must be uniquely named.",
                "There are multiple targets named '{target}'."
            ),
            .call = call
        )
    }

    # Must be valid
    idx <- vapply(targets, .valid_target, TRUE)
    if (!all(idx)) {
        # We know it is an assigment so pull out the left-hand side
        invalid <- exprs[[match(FALSE, idx)]][[2]]
        invalid <- c(" " = deparse1(invalid, collapse = "\n", width.cutoff = 60))
        stopitf(c("Invalid pipeline target:", invalid), .call = call)
    }

    # Check names are allowed
    target_names <- as.character(targets)
    idx <- target_names %in% not_allowed_functions
    if (any(idx)) {

        # We know it is an assigment so pull out the left-hand side
        invalid <- exprs[[match(TRUE, idx)]][[2]]
        invalid <- c(" " = deparse1(invalid, collapse = "\n", width.cutoff = 60))
        stopitf(
            c(
                "Invalid pipeline target.",
                "Target name can not be the same as user supplied function `{invalid}()`"
            ),
            .call = call)
    }

    idx <- target_names %in% not_allowed_special
    if (any(idx)) {

        # We know it is an assigment so pull out the left-hand side
        invalid <- exprs[[match(TRUE, idx)]][[2]]
        invalid <- c(" " = deparse1(invalid, collapse = "\n", width.cutoff = 60))
        stopitf(
            c(
                "Invalid pipeline target.",
                "Target names can not match the special value, '{invalid}'."
            ),
            .call = call
        )
    }

}

.valid_rhs <- function(x, permitted, call, targets) {

    if (is.symbol(x)) {
        cx <- as.character(x)
        if (!cx %in% c(getNamespaceExports("base"), getNamespaceExports("stats"), permitted, targets)) {
            stopitf(
                c(
                    "Invalid function call.",
                    "Cannot find definition for `{cx}()`."
                ),
                .call = call
            )
        }
        return(TRUE)
    } else if (is.language(x)) {
        for (i in seq_along(x)) {

            xx <- x[[i]]
            if (length(xx) == 3 && xx[[1]] == as.symbol("::")) {
                stopit(
                    "`::` can only be utilised via a wrapping function, not in the top-level of a pipeline declaration.", # nolint: line_length_linter.
                    .call = call
                )
            }

            # if (length(xx) == 3 && xx[[1]] == as.symbol("$") && xx[[2]] == as.symbol("CONFIG"))
            if (length(xx) == 3 && xx[[1]] == as.symbol("$") && .is_config(xx))
                next

            if (is.language(xx) && (.valid_rhs(xx, permitted = permitted, call = call, targets = targets)))
                next

        }
    }
        TRUE
}

.assert_valid_rhs <- function(exprs, permitted, call = parent.frame(1)) {

    # Pull out the left-hand side of all expressions as our targets.
    targets <- as.character(lapply(exprs, .subset2, 2))

    rhs <- lapply(exprs, .subset2, 3)
    for (i in seq_along(rhs)) {
        .valid_rhs(rhs[[i]], permitted = permitted, call = call, targets = targets)
    }


}
