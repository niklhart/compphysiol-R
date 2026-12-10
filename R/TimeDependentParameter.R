#' Construct a time-dependent parameter value
#'
#' `interpolate()` describes a known continuous parameter whose value changes
#' over model time. The resulting object is supplied as a value to
#' [parameters()]. Model expressions continue to refer to the parameter by its
#' bare name; the current value is selected at the solver's current time.
#'
#' Times are sorted together with their values. Evaluation before the first
#' scheduled time is an error, while the final value is carried forward after
#' the last scheduled time.
#'
#' A parameter uses one interpolation method across the model and all
#' experiments. When experiments are simulated or used for estimation with
#' deSolve, all time-dependent parameters must also share one method; rxode2
#' allows a different method for each parameter.
#'
#' @param time Unique finite numeric times, optionally with compatible units.
#'   Supports unit shorthand such as `c(0, 24) [h]`.
#' @param value Finite numeric values of the same length as `time`, optionally
#'   with compatible units. Supports unit shorthand such as `c(70, 72) [kg]`.
#' @param method Interpolation method: `"linear"` or `"locf"` (last
#'   observation carried forward).
#' @returns A structured time-dependent parameter value for use in
#'   [parameters()].
#' @examples
#' # Body weight increasing linearly over one day
#' bw <- interpolate(time = c(0, 24) [h], value = c(70, 72) [kg])
#' parameters(BW = bw)
#'
#' # A step function: each value holds until the next time point
#' interpolate(time = c(0, 12, 24), value = c(1, 2, 3), method = "locf")
#' @export
interpolate <- function(time, value, method = c("linear", "locf")) {
    time <- .process_nse_arg(substitute(time), envir = parent.frame())
    value <- .process_nse_arg(substitute(value), envir = parent.frame())
    method <- match.arg(method)
    if (!is.numeric(time) || !is.null(dim(time)) || !length(time)) {
        stop("'time' must be a nonempty numeric vector.", call. = FALSE)
    }
    if (!is.numeric(value) || !is.null(dim(value))) {
        stop("'value' must be a numeric vector.", call. = FALSE)
    }
    if (length(time) != length(value)) {
        stop("'time' and 'value' must have the same length.", call. = FALSE)
    }
    if (anyNA(time) || any(!is.finite(as.numeric(time)))) {
        stop("'time' must contain only finite values.", call. = FALSE)
    }
    if (anyNA(value) || any(!is.finite(as.numeric(value)))) {
        stop("'value' must contain only finite values.", call. = FALSE)
    }
    if (anyDuplicated(as.numeric(time))) {
        stop("'time' values must be unique.", call. = FALSE)
    }

    order <- order(as.numeric(time))
    structure(
        list(time = time[order], value = value[order], method = method),
        class = .compphysiol_class("compphysiol_interpolation")
    )
}

.is_interpolation <- function(x) inherits(x, "compphysiol_interpolation")

.interpolation_parameter_names <- function(parameters) {
    names(parameters)[vapply(unclass(parameters), .is_interpolation, logical(1))]
}

.interpolation_methods <- function(parameters) {
    names <- .interpolation_parameter_names(parameters)
    setNames(vapply(names, function(name) parameters[[name]]$method, character(1)), names)
}

.dynamic_parameter_schema <- function(defaults, supplied, backend = c("rxode2", "deSolve")) {
    backend <- match.arg(backend)
    supplied <- lapply(supplied, .simulation_parameters_object)
    default_methods <- .interpolation_methods(defaults)
    all_names <- unique(c(
        names(default_methods),
        unlist(lapply(supplied, .interpolation_parameter_names), use.names = FALSE)
    ))
    methods <- setNames(character(length(all_names)), all_names)
    for (name in all_names) {
        candidates <- if (name %in% names(default_methods)) default_methods[[name]] else NULL
        candidates <- c(candidates, unlist(lapply(supplied, function(parameters) {
            value <- parameters[[name]]
            if (.is_interpolation(value)) value$method else NULL
        }), use.names = FALSE))
        candidates <- unique(candidates)
        if (length(candidates) > 1L) {
            stop(
                "Time-dependent parameter '", name,
                "' must use one interpolation method across the model and experiments.",
                call. = FALSE
            )
        }
        methods[[name]] <- candidates[[1]]
    }
    if (identical(backend, "deSolve") && length(unique(methods)) > 1L) {
        stop(
            "deSolve requires all time-dependent parameters in a simulation or estimation problem to use the same interpolation method.",
            call. = FALSE
        )
    }
    methods
}

.normalize_dynamic_parameters <- function(parameters, defaults, schema, start) {
    merged <- .merge_ode_parameters(defaults, parameters)
    for (name in names(schema)) {
        value <- merged[[name]]
        if (is.null(value)) {
            stop("Missing time-dependent parameter: ", name, ".", call. = FALSE)
        }
        if (.is_interpolation(value)) next
        merged[[name]] <- interpolate(start, value, method = schema[[name]])
    }
    merged
}

# Internal constructor without NSE handling or validation, for profiles derived
# from an already valid interpolation.
.new_interpolation <- function(time, value, method) {
    structure(
        list(time = time, value = value, method = method),
        class = .compphysiol_class("compphysiol_interpolation")
    )
}

# Returns a function converting an interpolation into its unit-free solver
# form in `dimensions`. Conversions are memoized, so profiles shared across
# experiments or observable groups are converted once. Conversion to solver
# units is monotone, so knots stay sorted and unique.
.interpolation_solver_converter <- function(dimensions) {
    originals <- list()
    converted <- list()
    function(profile) {
        for (k in seq_along(originals)) {
            if (identical(originals[[k]], profile)) return(converted[[k]])
        }
        out <- .new_interpolation(
            as.numeric(.to_dimensions_value(profile$time, dimensions)),
            as.numeric(.to_dimensions_value(profile$value, dimensions)),
            profile$method
        )
        originals[[length(originals) + 1L]] <<- profile
        converted[[length(converted) + 1L]] <<- out
        out
    }
}

.interpolation_solver_profile <- function(x, dimensions) {
    cbind(
        time = as.numeric(.to_dimensions_value(x$time, dimensions)),
        value = as.numeric(.to_dimensions_value(x$value, dimensions))
    )
}

#' @export
format.compphysiol_interpolation <- function(x, ...) {
    paste0("<", x$method, " interpolation, ", length(x$time), " points>")
}

#' @export
print.compphysiol_interpolation <- function(x, ...) {
    cat(format(x), "\n", sep = "")
    invisible(x)
}

.interpolation_value <- function(x, time) {
    .interpolation_values(x, time)
}

# Vectorized over `time`. Knots are sorted and unique (guaranteed by
# interpolate()), so findInterval() gives the last knot at or before each time.
# The linear formula matches the former scalar evaluator term by term.
.interpolation_values <- function(x, time) {
    if (!.is_interpolation(x)) stop("Expected an interpolation parameter value.", call. = FALSE)
    profile_time <- x$time
    if (inherits(profile_time, "units") != inherits(time, "units")) {
        stop("Interpolation time and model time must both be unit-free or carry compatible units.", call. = FALSE)
    }
    if (inherits(profile_time, "units")) {
        time <- tryCatch(
            units::set_units(time, units::deparse_unit(profile_time), mode = "standard"),
            error = function(e) stop("Interpolation time and model time have incompatible units.", call. = FALSE)
        )
    }
    at <- as.numeric(time)
    scheduled <- as.numeric(profile_time)
    if (any(at < scheduled[[1]])) {
        stop("Cannot evaluate a time-dependent parameter before its first scheduled time.", call. = FALSE)
    }
    idx <- findInterval(at, scheduled)
    out <- x$value[idx]
    names(out) <- NULL
    n <- length(scheduled)
    if (identical(x$method, "locf") || n == 1L) return(out)
    inner <- idx < n
    if (any(inner)) {
        left <- idx[inner]
        right <- left + 1L
        fraction <- (at[inner] - scheduled[left]) / (scheduled[right] - scheduled[left])
        out[inner] <- x$value[left] + fraction * (x$value[right] - x$value[left])
    }
    out
}

.parameters_at_time <- function(parameters, time) {
    out <- lapply(unclass(parameters), function(x) {
        if (.is_interpolation(x)) .interpolation_value(x, time) else x
    })
    .new_parameters(out)
}

.parameter_representative_values <- function(parameters) {
    out <- lapply(unclass(parameters), function(x) {
        if (.is_interpolation(x)) x$value[[1]] else x
    })
    .new_parameters(out)
}

.parameter_dimension_values <- function(parameters) {
    unlist(lapply(unclass(parameters), function(x) {
        if (.is_interpolation(x)) list(x$time, x$value) else list(x)
    }), recursive = FALSE)
}

.interpolation_expression <- function(x, dimensions) {
    time <- as.numeric(.to_dimensions_value(x$time, dimensions))
    value <- as.numeric(.to_dimensions_value(x$value, dimensions))
    if (length(time) == 1L) return(value[[1]])

    if (identical(x$method, "locf")) {
        expr <- value[[1]]
        for (i in 2:length(time)) {
            expr <- call("ifelse", call(">=", quote(t), time[[i]]), value[[i]], expr)
        }
        return(expr)
    }

    expr <- value[[1]]
    for (i in seq_len(length(time) - 1L)) {
        elapsed <- call(
            "min",
            call("max", call("-", quote(t), time[[i]]), 0),
            time[[i + 1L]] - time[[i]]
        )
        slope <- (value[[i + 1L]] - value[[i]]) / (time[[i + 1L]] - time[[i]])
        expr <- call("+", expr, call("*", slope, elapsed))
    }
    expr
}

.substitute_interpolations <- function(expr, parameters, dimensions) {
    recurse <- function(x) {
        if (is.symbol(x)) {
            nm <- as.character(x)
            value <- parameters[[nm]]
            if (!is.null(value) && .is_interpolation(value)) {
                return(.interpolation_expression(value, dimensions))
            }
            return(x)
        }
        if (is.call(x)) return(as.call(lapply(as.list(x), recurse)))
        x
    }
    recurse(.as_call(expr))
}

.validate_interpolation_start <- function(parameters, time) {
    for (nm in names(parameters)) {
        value <- parameters[[nm]]
        if (!.is_interpolation(value)) next
        tryCatch(
            .interpolation_value(value, time),
            error = function(e) stop(
                "Cannot evaluate time-dependent parameter '", nm,
                "' at the simulation start: ", e$message,
                call. = FALSE
            )
        )
    }
    invisible(NULL)
}
