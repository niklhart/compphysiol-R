
#' Helper function to uniformize input into an call
#'
#' @param input A character string, expression, numeric scalar, or call
#' @returns A call representation of the input
#' @noRd
.as_call <- function(input) {
    if (is.character(input)) {
        str2lang(input)
    } else if (is.expression(input)) {
        input[[1]]
    } else if (is.language(input) || is.null(input)) { # quote() returns a call
        input
    } else if (is.numeric(input) && length(input) == 1L) {
        as.call(list(as.name("("), input))
    } else {
        stop("Input must be a character, expression, numeric scalar, or quoted call.")
    }
}

#' Helper function to check for empty character input
#' @param x Input to check
#' @returns `TRUE` if `x` is `NULL`, of length zero, or a single empty string
#' @noRd
.is_emptychar <- function(x) {
    is.null(x) || length(x) == 0L || (length(x) == 1 && x == "")
}

#' Helper function to check whether a compartment volume is unavailable
#' @param x Input to check
#' @returns `TRUE` if `x` is `NULL` or a scalar missing atomic value
#' @noRd
.is_missing_volume <- function(x) {
    is.null(x) || (length(x) == 1L && is.atomic(x) && is.na(x))
}

#' Helper function to wrap objects into a list if they are not already lists
#' @param x Input object
#' @returns A list containing `x` if `x` is not already a list
#' @noRd
.wrap_into_list <- function(x) {
    if (is.list(x)) x else list(x)
}

#' Quickly construct a data frame from a validated column list
#'
#' `.quick_df()` is a small internal shortcut for hot paths where `x` is already
#' known to be a named list whose elements all have the same length. It is based
#' on the `quickdf()` example from Hadley Wickham's Advanced R, which shows how
#' to avoid the validation and coercion overhead of `as.data.frame()` when those
#' preconditions are guaranteed by the caller.
#'
#' @param x Named list of equal-length columns.
#' @returns A data frame containing the columns of `x`.
#' @noRd
.quick_df <- function(x) {
    class(x) <- "data.frame"
    attr(x, "row.names") <- .set_row_names(length(x[[1L]]))
    x
}

#' Treat expression-like constructor arguments as vectors of expressions
#' @param x Input expression argument
#' @returns A list of expression inputs
#' @noRd
.as_expr_arg_list <- function(x) {
    if (is.null(x)) return(list())
    if (is.call(x) || is.symbol(x)) return(list(x))
    as.list(x)
}

#' Treat const arguments as vectors of values or expressions
#' @param x Input const argument
#' @returns A list of const inputs
#' @noRd
.as_const_arg_list <- function(x) {
    if (is.null(x)) return(list())
    if (is.numeric(x) || inherits(x, "units")) return(as.list(x))
    .as_expr_arg_list(x)
}

#' Check whether a const element is a direct numeric value
#' @param x Const element
#' @returns `TRUE` for numeric values, including unit-bearing values.
#' @noRd
.is_const_value <- function(x) {
    is.numeric(x) || inherits(x, "units")
}

#' Check whether an unevaluated expression contains unit shorthand
#' @param expr An expression
#' @returns `TRUE` if the expression contains a non-DSL bracket call.
#' @noRd
.has_unit_shorthand <- function(expr) {
    if (!is.call(expr)) return(FALSE)
    if (identical(expr[[1]], quote(quote))) return(FALSE)
    if (length(expr) == 3 && identical(expr[[1]], quote(`[`)) && !.dsl_is_special(expr)) {
        return(TRUE)
    }

    any(vapply(as.list(expr)[-1], .has_unit_shorthand, logical(1)))
}

#' Evaluate value-like arguments only when they use unit shorthand
#' @param expr Unevaluated argument expression
#' @param value Lazily evaluated argument value
#' @param envir Environment for evaluating unit shorthand
#' @returns The evaluated unit value for unit shorthand, otherwise `value`.
#' @noRd
.process_unit_shorthand_arg <- function(expr, value, envir = parent.frame(n = 1)) {
    if (.has_unit_shorthand(expr)) {
        return(.process_nse_arg(expr = expr, envir = envir))
    }

    value
}


#' Helper function to check if an object inherits from a specified class
#' 
#' Throws an error if `x` does not inherit from `class`
#' 
#' @param x Object to check
#' @param class Expected class name (string)
#' @returns The function returns the input invisibly if the check passes, otherwise it throws an error
#' @noRd
.check_class <- function(x, class) {
    if (!inherits(x, class)) {
        stop(
            "Expected object of class '", .compphysiol_class_name_label(class),
            "', got '", .compphysiol_class_name_label(class(x)[1]), "'."
        )
    }
    invisible(x)
}

#' Match requested observable times to rows in model output
#'
#' @param t Numeric vector of requested times.
#' @param y Matrix or data frame with a `time` column.
#' @returns Integer row indices matching `t` in `y[, "time"]`.
#' @noRd
.obs_idx <- function(t, y) {
    if (is.null(dim(y)) || is.null(colnames(y)) || !("time" %in% colnames(y))) {
        stop(
            "Observable functions require model output 'y' with a 'time' column.",
            call. = FALSE
        )
    }

    i <- match(t, y[, "time"])
    if (anyNA(i)) {
        stop(
            "Some requested observable times are not present in model output.",
            call. = FALSE
        )
    }

    i
}

#' Evaluate unit shorthand inside an expression
#'
#' `with_units()` evaluates ordinary R arithmetic while interpreting calls of
#' the form `value[unit]` as `units::set_units(value, unit)`.
#'
#' @param expr Expression to evaluate. Single-bracket calls are interpreted as
#'   unit shorthand.
#' @returns The evaluated expression, usually a numeric or `units` object.
#' @examples
#' with_units(10 [mg] / 200 [g/mol])
#' with_units(c(1, 2) [h] + 30 [min])
#' @export
with_units <- function(expr) {
    expr <- substitute(expr)
    .eval_unit_expr(expr, envir = parent.frame())
}

.eval_unit_expr <- function(expr, envir = parent.frame(n = 1)) {
    eval(.rewrite_unit_shorthand(expr), envir = envir)
}

.rewrite_unit_shorthand <- function(expr) {
    if (!is.call(expr)) {
        return(expr)
    }

    if (length(expr) == 3 && identical(expr[[1]], quote(`[`))) {
        val <- .rewrite_unit_shorthand(expr[[2]])
        unit <- paste(deparse(expr[[3]]), collapse = "")
        return(substitute(
            units::set_units(value, unit, mode = "standard"),
            list(value = val, unit = unit)
        ))
    }

    as.call(lapply(as.list(expr), .rewrite_unit_shorthand))
}

#' Process a quoted call `expr` of the form `value` or `value[unit]` into a `units` object or numeric value
#' @param expr Quoted call to process
#' @returns A `units` object if a unit is specified, otherwise a numeric value
#' @noRd
.process_nse_arg <- function(expr, envir = parent.frame(n = 1)) {
    .eval_unit_expr(expr, envir = envir)
}


#' Helper function to forward the NSE logic from pipable add_x methods to the underlying constructors
#' @param object_arg_name Name of the argument in the constructor that takes the object being added to 
#'   (e.g. "comp" for `add_compartment()`, "dose" for `add_dosing()`)
#' @param constructor_name Name of the constructor function to call (e.g. "compartments" for `add_compartment()`, 
#'   "dosing" for `add_dosing()`)
#' @param call The matched call from the add_x method
#' @param parent_env The parent environment to evaluate the call in (usually `parent.frame()`)
#' @returns The object created by the constructor, which will then be added to the model by the add_x method
#' @noRd
.forward_or_use <- function(
    object_arg_name, # string, e.g. "comp"
    constructor_name, # string, e.g. "compartments"
    call,
    parent_env
) {
    if (!is.null(call[[object_arg_name]])) {
        if (length(call) > 3L) {
            stop(
                "Cannot supply both '", object_arg_name,
                "' and component constructor arguments.",
                call. = FALSE
            )
        }
        return(eval(call[[object_arg_name]], parent_env))
    }

    # Resolve the constructor here, but evaluate its arguments in the caller.
    call[[1]] <- get(
        constructor_name,
        envir = environment(.forward_or_use),
        inherits = TRUE
    )
    call$model <- NULL
    call$object <- NULL

    eval(call, parent_env)
}

#' Convert a variable with or without units to a specified set of dimensions.
#' 
#' This function is used to create a consistent internal representation of variables.
#' 
#' @param var A numeric variable, with or without units
#' @param length The unit to convert length dimensions to (default "m")
#' @param mass The unit to convert mass dimensions to (default "kg")
#' @param time The unit to convert time dimensions to (default "s")
#' @param amount The unit to convert amount of substance dimensions to (default "mol")
#' @param current The unit to convert electric current dimensions to (default "A")
#' @param temperature The unit to convert temperature dimensions to (default "K")
#' @param intensity The unit to convert luminous intensity dimensions to (default "cd")
#' @returns The variable converted to the specified dimensions if it has units, otherwise returned unchanged
#' @noRd
.to_dimensions <- function(var, length = "m", mass = "kg", time = "s", amount = "mol", current = "A", temperature = "K", intensity = "cd") {
    inherits(var, "units") || return(var)

    var <- .expand_registered_model_units(var)
    custom_units <- .custom_unit_axes(units(var))
    var_si <- .convert_to_si_base_without_custom(var, custom_units)
    var_si <- .restore_unit_symbols(var_si, custom_units)

    si_units <- c("m", "kg", "s", "mol", "A", "K", "cd")
    output_units <- c(length, mass, time, amount, current, temperature, intensity)

    is_convertible <- units::ud_are_convertible(si_units, output_units)
    all(is_convertible) || stop(
        sprintf(
            "The following SI dimensions cannot be converted to the specified output dimensions: %s",
            paste(si_units[!is_convertible], collapse = ", ")
        )
    )
    
    map <- setNames(output_units, nm = si_units)
    unit_obj <- units(var_si)
    numerator_is_si <- unit_obj$numerator %in% si_units
    denominator_is_si <- unit_obj$denominator %in% si_units
    unit_obj$numerator[numerator_is_si] <- unname(map[unit_obj$numerator[numerator_is_si]])
    unit_obj$denominator[denominator_is_si] <- unname(map[unit_obj$denominator[denominator_is_si]])
    units(var_si) <- unit_obj
    var_si
}

.expand_registered_model_units <- function(var) {
    registry <- model_unit_registry()
    if (nrow(registry) == 0) return(var)

    derived <- registry[nzchar(registry$def), , drop = FALSE]
    if (nrow(derived) == 0) return(var)

    for (pass in seq_len(nrow(derived))) {
        changed <- FALSE

        for (i in seq_len(nrow(derived))) {
            unit_obj <- units(var)
            if (!derived$symbol[[i]] %in% c(unit_obj$numerator, unit_obj$denominator)) next

            unit_obj$numerator[unit_obj$numerator == derived$symbol[[i]]] <- paste0("(", derived$def[[i]], ")")
            unit_obj$denominator[unit_obj$denominator == derived$symbol[[i]]] <- paste0("(", derived$def[[i]], ")")
            var <- units::set_units(var, .unit_expression(unit_obj), mode = "standard")
            changed <- TRUE
        }

        if (!changed) break
    }

    var
}

.unit_expression <- function(unit_obj) {
    numerator <- unit_obj$numerator
    denominator <- unit_obj$denominator

    if (length(numerator) == 0) {
        out <- "1"
    } else {
        out <- paste(numerator, collapse = "*")
    }
    if (length(denominator) > 0) {
        out <- paste0(out, "/", paste(denominator, collapse = "/"))
    }
    out
}

.custom_unit_axes <- function(unit_obj) {
    symbols <- c(unit_obj$numerator, unit_obj$denominator)
    symbols <- unique(symbols[nzchar(symbols)])
    custom_symbols <- symbols[
        !vapply(symbols, .can_convert_symbol_to_base, logical(1))
    ]
    .check_registered_custom_unit_symbols(custom_symbols)
    data.frame(
        symbol = custom_symbols,
        numerator = vapply(custom_symbols, function(symbol) sum(unit_obj$numerator == symbol), integer(1)),
        denominator = vapply(custom_symbols, function(symbol) sum(unit_obj$denominator == symbol), integer(1)),
        stringsAsFactors = FALSE
    )
}

.check_registered_custom_unit_symbols <- function(symbols) {
    if (length(symbols) == 0) return(invisible(TRUE))

    registry <- model_unit_registry()
    unregistered <- setdiff(symbols, registry$symbol)
    if (length(unregistered) > 0) {
        stop(
            "Custom model unit(s) are not registered with compphysiol: ",
            paste(unregistered, collapse = ", "),
            ". Use install_model_unit() or register_model_unit() before simulation.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}

.can_convert_symbol_to_base <- function(symbol) {
    unit_value <- try(units::set_units(1, symbol, mode = "standard"), silent = TRUE)
    if (inherits(unit_value, "try-error")) return(FALSE)

    converted <- try(units::convert_to_base(unit_value), silent = TRUE)
    !inherits(converted, "try-error")
}

.cancel_unit_symbols <- function(var, symbols) {
    if (nrow(symbols) == 0) return(var)

    for (row in seq_len(nrow(symbols))) {
        symbol <- symbols$symbol[[row]]
        custom_unit <- units::set_units(1, symbol, mode = "standard")

        for (i in seq_len(symbols$numerator[[row]])) {
            var <- var / custom_unit
        }
        for (i in seq_len(symbols$denominator[[row]])) {
            var <- var * custom_unit
        }
    }
    var
}

.convert_to_si_base_without_custom <- function(var, custom_units = .custom_unit_axes(units(var))) {
    var_without_custom <- .cancel_unit_symbols(var, custom_units)
    units::convert_to_base(var_without_custom)
}

.restore_unit_symbols <- function(var, symbols) {
    if (nrow(symbols) == 0) return(var)

    for (row in seq_len(nrow(symbols))) {
        symbol <- symbols$symbol[[row]]
        custom_unit <- units::set_units(1, symbol, mode = "standard")

        for (i in seq_len(symbols$numerator[[row]])) {
            var <- var * custom_unit
        }
        for (i in seq_len(symbols$denominator[[row]])) {
            var <- var / custom_unit
        }
    }
    var
}

#' Apply `.to_dimensions()` to a vector of variables (TODO: improve naming and documentation)
#' 
#' @param vars A vector of variables, each with or without units
#' @param dimensions A list of dimension specifications to pass to `.to_dimensions()`
#' @returns A numeric vector of the variables converted to the specified dimensions 
#'   if they have units, otherwise returned unchanged
#' @noRd
.to_dimensions_vec <- function(vars, dimensions) {
    if (is.list(vars) && !inherits(vars, "units")) {
        return(
            vars |>
                lapply(function(x) do.call(.to_dimensions, c(list(x), dimensions))) |>
                vapply(
                    function(x) {
                        if (inherits(x, "units")) units::set_units(x, NULL) else x
                    },
                    numeric(1)
                )
        )
    }

    if (!inherits(vars, "units")) return(vars)
    vars |>
        lapply(function(x) do.call(.to_dimensions, c(list(x), dimensions))) |>
        vapply(function(x) units::set_units(x, NULL), numeric(1))
}

# Equivalent to units::mixed_units(x, labels), which parses the unit label of
# every element; here each distinct label is parsed once and reused.
.mixed_units <- function(x, labels) {
    stopifnot(is.numeric(x), is.character(labels), length(x) == length(labels))
    distinct <- unique(labels)
    parsed <- lapply(distinct, function(label) {
        attr(units::set_units(1, label, mode = "standard"), "units")
    })
    which_unit <- match(labels, distinct)
    nms <- names(x)
    x <- as.numeric(x)
    out <- lapply(seq_along(x), function(i) {
        structure(x[[i]], units = parsed[[which_unit[[i]]]], class = "units")
    })
    names(out) <- nms
    structure(out, class = c("mixed_units", "list"))
}

.to_dimensions_value <- function(var, dimensions) {
    if (!inherits(var, "units")) return(var)
    var <- do.call(.to_dimensions, c(list(var), dimensions))
    units::set_units(var, NULL)
}

#' Substitute equations in transports
#' 
#' This function takes a `compphysiol_transports` object and a `compphysiol_equations` object, and substitutes 
#' the equations into the rate expressions of the transports.
#' 
#' @param trans A `compphysiol_transports` object
#' @param eqs A `compphysiol_equations` object
#' @returns A `compphysiol_transports` object with the equations substituted into the rate expressions
#' @noRd
.subst_eq <- function(trans, eqs) {
    substitute_equations <- function(expr) {
        if (is.null(expr)) return(NULL)
        do.call("substitute", list(expr, env = unclass(eqs)))
    }
    trans$rate <- I(lapply(trans$rate, substitute_equations))
    trans$const <- I(lapply(trans$const, substitute_equations))
    trans
}

.check_subset_index <- function(i) {
    if (anyNA(i)) {
        stop("Subsetting indices must not contain NA.", call. = FALSE)
    }
    invisible(NULL)
}

.check_unique_subset_index <- function(i, label = "Subset") {
    .check_subset_index(i)
    duplicated <- if (is.logical(i)) {
        FALSE
    } else if (is.character(i)) {
        anyDuplicated(i)
    } else if (is.numeric(i)) {
        anyDuplicated(i[i > 0 & !is.na(i)])
    } else {
        FALSE
    }
    if (duplicated) stop(label, " indices must be unique.", call. = FALSE)
    invisible(NULL)
}

.collection_identifiers <- function(x, label) {
    identifiers <- names(x)
    if (is.null(identifiers)) identifiers <- rep("", length(x))
    unnamed <- is.na(identifiers) | !nzchar(identifiers)
    if (any(!unnamed & grepl("^[1-9][0-9]*$", identifiers))) {
        stop(
            "Explicit ", label, " names must not be positive whole numbers; ",
            "these identifiers are reserved for unnamed elements.",
            call. = FALSE
        )
    }
    identifiers[unnamed] <- as.character(which(unnamed))
    if (anyDuplicated(identifiers)) {
        stop(label, " identifiers must be unique.", call. = FALSE)
    }
    identifiers
}

#' Subsetting logic for data frame-like classes (named or unnamed)
#' 
#' This function is used to implement the `[` method for classes like `compphysiol_molecules`, `compphysiol_compartments`, etc. 
#' It applies the subset to the underlying data frame. The caller restores the
#' package class with the corresponding low-level constructor.
#' 
#' @param x The object to subset (e.g. a `compphysiol_molecules` object)
#' @param i The row indices to subset
#' @param byname If `TRUE`, allows subsetting by name; if `FALSE` (default), only allows numeric indices
#' @param unique If `TRUE`, checks that the indices are unique; if `FALSE` (default), does not check
#' @param ... Additional arguments (not used)
#' @returns The subsetted underlying data frame.
#' @noRd
.subset_df_like <- function(x, i, byname = FALSE, unique = FALSE, ...) {
    if (missing(i)) i <- seq_len(length(x))
    .check_subset_index(i)
    if (unique) .check_unique_subset_index(i)
    if (is.character(i)) {
        if (!byname) stop(sprintf(
            "Subsetting by name is not allowed for class '%s'.", class(x)[1]
        ))
        i <- match(i, names(x))
        if (anyNA(i)) stop("Unknown name.", call. = FALSE)
    }

    df_subset <- as.data.frame(x)[i, , drop = FALSE]
    rownames(df_subset) <- NULL
    
    df_subset
}

#' Combine multiple data frame-like objects (e.g. `compphysiol_molecules`, `compphysiol_compartments`) into one
#'
#' @param ... Multiple objects of the same class to combine
#' @returns The combined underlying data frame.
#' @noRd
.combine_df_like <- function(...) {
    objs <- list(...)
    expected_class <- class(objs[[1]])[[1L]]
    if (!all(vapply(objs, inherits, logical(1), what = expected_class))) {
        stop(sprintf("All inputs must be of class '%s'.", expected_class))
    }

    # Combine the data frames by row-binding
    do.call(rbind, lapply(objs, as.data.frame))
}

#' Extraction method for data frame-like class
#' 
#' These methods are intentionally not implemented to prevent direct element access, 
#' which could lead to confusion given their internal data frame-like structure. 
#' Instead, users should use subsetting with `[` and a scalar index.
#' @param x The object to extract from
#' @param i Row index to access
#' @param ... Additional arguments (not used)
#' @returns Nothing (errors)
#' @noRd
.extract_df_like <- function(x, i, ...) {

    stop(sprintf(
        "Direct element access is not supported for class '%s'. Use [ to select entries, or as.data.frame(x) to inspect columns (see ?inspect).",
        class(x)[1]
    ))
}


#' Convert a data frame-like object to a list of lists, where each inner list represents a row of the data frame
#' @param x The data frame-like object to convert
#' @returns A list of lists, where each inner list represents a row of the data frame
#' @noRd
.listify_df_like <- function(x) {
    x <- as.data.frame(x)
    lapply(seq_len(nrow(x)), function(i) as.list(x[i, , drop = FALSE]))
}

.check_named_values <- function(x, label) {
    nm <- names(x)
    if (length(x) && (is.null(nm) || anyNA(nm) || any(!nzchar(nm)))) {
        stop("Every ", label, " must have a nonempty name.", call. = FALSE)
    }
    .check_unique_names(nm, label)
}

.check_unique_names <- function(nm, label) {
    if (anyDuplicated(nm)) {
        stop(paste0(tools::toTitleCase(label), " names must be unique."), call. = FALSE)
    }
    invisible(NULL)
}

.check_optional_unique_names <- function(x, label) {
    nm <- names(x)
    named <- !is.null(nm) & !is.na(nm) & nzchar(nm)
    .check_unique_names(nm[named], label)
}

#' Replace all occurrences of `[x]` in a call by `[x,val]` or `[val,x]`
#' @param expr A call
#' @param pos The position to insert the index in (1 for first argument, 2 for second)
#' @param val The value to insert as the index
#' @returns A call with the indices replaced
#' @noRd
.add_expr_index <- function(expr, pos, val) {

    # recursive substitution for calls
    if (is.call(expr)) {
        if (expr[[1]] == quote(`[`) && length(expr) == 3) {
            return(as.call(append(as.list(expr), values = list(as.name(val)), after = pos+1)))
        }
        elems <- lapply(as.list(expr), .add_expr_index, pos = pos, val = val)
        return(as.call(elems))
    }

    # leave numbers etc. untouched
    expr
}

#' Combine numeric or unit-bearing vectors
#'
#' `.c_units()` combines bare numeric vectors and `units` vectors while allowing
#' the `units` package to choose the most specific representation:
#'
#' * if all arguments are bare numeric vectors, a numeric vector is returned;
#' * if all unit-bearing arguments have consistent units, a `units` vector is
#'   returned;
#' * if unit-bearing arguments have mixed units, or bare numeric values are
#'   combined with unit-bearing values, a `mixed_units` vector is returned.
#'
#' Bare numeric values combined with unit-bearing values are treated as
#' dimensionless values.
#'
#' @param ... Bare numeric vectors or `units` vectors.
#' @returns A numeric, `units`, or `mixed_units` vector.
#' @note This helper is currently unused outside its tests. It is kept in case
#'   explicit temporary combination of unit values becomes useful.
#' @noRd
.c_units <- function(...) {
    args <- list(...)

    if (length(args) == 0) return(numeric(0))

    has_units <- vapply(args, inherits, logical(1), "units")
    is_bare_numeric <- vapply(
        args,
        function(x) is.numeric(x) && !inherits(x, "units"),
        logical(1)
    )

    if (!all(has_units | is_bare_numeric)) {
        stop("All arguments must be either numeric or unit-bearing.")
    }

    if (all(is_bare_numeric)) return(do.call(c, args))

    args[is_bare_numeric] <- lapply(
        args[is_bare_numeric],
        function(x) units::set_units(x, 1)
    )

    oldopt <- units::units_options(allow_mixed = TRUE)
    on.exit(units::units_options(oldopt), add = TRUE)
    do.call(what = c, args = args) %||% numeric(0)
}


# #' Evaluate a rate expression, handling `a[molec,cmt]` and `c[molec,cmt]` as variables
# #'
# #' The special syntax `a[molec,cmt]` and `c[molec,cmt]` is used in rate expressions
# #' to refer to the amount and concentration of a molecule in a compartment, respectively.
# #' This function allows to evaluate such an expression without decomposing it into a
# #' `[(a,molec,cmt)` call.
# #'
# #' @param rate A quoted call representing the rate expression to evaluate
# #' @param envir The environment to evaluate the expression in,
# #'   usually constructed from model parameters and initial values
# #' @returns The result of evaluating the rate expression
# #' @noRd
# .eval_rate <- function(rate, envir = parent.frame()) {

#     escape_rule <- function(vec) gsub(x = vec, pattern = "\\[|, |\\]", replacement = "_")
    
#     is_special <- function(expr) {
#         is.call(expr) &&
#             expr[[1]] == quote(`[`) &&
#             length(expr) > 2 &&
#             (expr[[2]] == as.name("a") || expr[[2]] == as.name("c"))
#     }
#     unspecial <- function(expr) {
#         expr |> 
#             deparse1() |> 
#             escape_rule() |> 
#             as.name()
#     }
#     replace_specials <- function(expr) {
#         if (is.call(expr)) {
#             if (is_special(expr)) return(unspecial(expr))

#             expr |> 
#                 as.list() |> 
#                 lapply(replace_specials) |> 
#                 as.call()

#         } else expr
#     }
#     expr <- replace_specials(expr)
#     envir <- setNames(envir, escape_rule(names(envir)))
# }
