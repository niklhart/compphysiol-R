.simulate_experiments <- function(object, experiment, dimensions = NULL, engine = NULL, ...) {
    .check_class(experiment, "compphysiol_experiments")
    multiple <- length(experiment) > 1L
    homogeneity <- .experiments_component_homogeneity(experiment)
    experiments <- .experiments_elements(experiment)
    backend <- if (inherits(engine, "compphysiol_rxode2_engine")) "rxode2" else "deSolve"
    model_parameters <- if (inherits(object, c(
        "compphysiol_desolve_compiled_model", "compphysiol_rxode2_model"
    ))) object$ode_model$parameters else object$parameters
    dynamic_schema <- .dynamic_parameter_schema(
        model_parameters,
        lapply(experiments, `[[`, "parameters"),
        backend = backend
    )
    if (length(dynamic_schema)) {
        for (i in seq_along(experiments)) {
            experiments[[i]]$parameters <- .normalize_dynamic_parameters(
                experiments[[i]]$parameters,
                model_parameters,
                dynamic_schema,
                .experiment_effective_start(experiments[[i]]$start)
            )
        }
        # The template only fixes the time-dependent parameter interface; scalar
        # values stay per experiment and must not become model defaults.
        template_parameters <- .merge_ode_parameters(
            model_parameters,
            experiments[[1]]$parameters[names(dynamic_schema)]
        )
        if (inherits(object, "compphysiol_rxode2_model")) {
            if (exists("artifact", envir = object$cache, inherits = FALSE)) {
                artifact <- get("artifact", envir = object$cache, inherits = FALSE)
                if (!identical(artifact$dynamicParameterMethods, dynamic_schema)) {
                    stop("A compiled rxode2 model cannot change its time-dependent parameter interface.", call. = FALSE)
                }
            }
            ode <- object$ode_model
            ode$parameters <- template_parameters
            ode$freeParams <- setdiff(ode$freeParams, names(dynamic_schema))
            updated <- to_rxode2_model(ode)
            updated$cache <- object$cache
            object <- updated
        } else if (inherits(object, "compphysiol_desolve_compiled_model")) {
            if (!is.null(.compiled_ode_model_cached_artifact(object))) {
                artifact <- .compiled_ode_model_cached_artifact(object)
                if (!identical(artifact$dynamicParameterMethods, dynamic_schema)) {
                    stop("A compiled deSolve model cannot change its time-dependent parameter interface.", call. = FALSE)
                }
            }
            ode <- object$ode_model
            ode$parameters <- template_parameters
            ode$freeParams <- setdiff(ode$freeParams, names(dynamic_schema))
            updated <- to_compiled_ode_model(ode)
            updated$cache <- object$cache
            object <- updated
        } else {
            object$parameters <- template_parameters
        }
    }
    validation_indices <- if (!length(experiments)) {
        integer()
    } else if (homogeneity[["observation_plan"]]) {
        1L
    } else {
        seq_along(experiments)
    }
    for (i in validation_indices) {
        e <- experiments[[i]]
        if (!nrow(e$observations)) stop("Experiment simulation requires nonempty observations.", call. = FALSE)
        model <- if (inherits(object, c("compphysiol_desolve_compiled_model", "compphysiol_rxode2_model"))) object$ode_model else object
        unknown <- setdiff(e$observations$observable, names(model$observables))
        if (length(unknown)) stop("Unknown observable(s): ", paste(unknown, collapse = ", "), call. = FALSE)
    }
    .warn_unspecified_experiment_dosing(object, experiments)
    prepared_doses <- NULL
    if (inherits(object, "compphysiol_compartment_model") && length(experiments)) {
        depot <- .simulation_experiment_depot_template(object, experiments)
        prepared_doses <- depot$prepared_doses
        object <- depot$template
    }
    has_start_dependent_initials <- FALSE
    if (inherits(object, "compphysiol_compartment_model")) {
        time_dependent_compartments <- .model_time_dependent_volume_compartments(object)
        has_start_dependent_initials <- any(
            object$molecules$type == "concentration" &
                object$molecules$cmt %in% time_dependent_compartments
        )
    }
    if (multiple && inherits(engine, "compphysiol_rxode2_engine") &&
        !has_start_dependent_initials) {
        executable <- if (inherits(object, "compphysiol_rxode2_model")) object else to_rxode2_model(object)
        return(.simulate_rxode2_experiments(
            executable, experiments, dimensions = dimensions, engine = engine,
            homogeneity = homogeneity, ...
        ))
    }
    shared_time <- NULL
    if (length(experiments) && homogeneity[["start"]] && homogeneity[["observation_plan"]]) {
        shared_time <- .simulation_experiment_time(experiments[[1]])
    }
    shared_events <- NULL
    shared_observation_plan <- NULL
    if (multiple && inherits(object, "compphysiol_desolve_compiled_model")) {
        artifact <- .compiled_ode_model_cached_artifact(object)
        if (!is.null(artifact)) {
            if (homogeneity[["dosing"]]) {
                shared_events <- .simulation_experiment_events(
                    object$ode_model, experiments[[1]]$dosing, artifact$dimensions,
                    experiments[[1]]$parameters,
                    state_unit_values = artifact$stateUnitValues
                )
            }
            if (!is.null(shared_time)) {
                shared_observation_plan <- .simulation_prepare_observation_plan(
                    experiments[[1]]$observations,
                    .simulation_numeric_time(shared_time, artifact$dimensions),
                    artifact$dimensions
                )
            }
        }
    }
    out <- lapply(seq_along(experiments), function(i) {
        e <- experiments[[i]]
        model <- object
        if (inherits(model, "compphysiol_compartment_model")) {
            model$doses <- prepared_doses[[i]]
        } else {
            attr(model, "experiment_dosing") <- e$dosing
            attr(model, "prepared_experiment_events") <- shared_events
        }
        attr(model, "observation_schedule") <- e$observations
        attr(model, "prepared_observation_plan") <- shared_observation_plan
        time <- shared_time %||% .simulation_experiment_time(e)
        start <- .simulation_experiment_start(e)
        if (is.null(engine)) {
            simulate(model, time = time, start = start, parameters = e$parameters,
                     dimensions = dimensions, ...)
        } else {
            simulate(model, time = time, start = start, parameters = e$parameters,
                     dimensions = dimensions, engine = engine, ...)
        }
    })
    names(out) <- names(experiments)
    if (multiple) .simulation_bind_experiment_results(out, experiment) else out[[1]]
}

.model_has_dosing <- function(model) {
    if (inherits(model, c("compphysiol_desolve_compiled_model", "compphysiol_rxode2_model"))) {
        model <- model$ode_model
    }
    if (inherits(model, "compphysiol_compartment_model")) return(length(model$doses) > 0L)
    !is.null(model$dosing) && NROW(model$dosing) > 0L
}

# Model dosing is replaced by experiment dosing. Warn when this silently leaves
# experiments without doses because they did not specify dosing at all; an
# explicit `dosing = dosing()` states that no doses are intended.
.warn_unspecified_experiment_dosing <- function(model, experiments) {
    if (!.model_has_dosing(model)) return(invisible(FALSE))
    unspecified <- which(vapply(
        experiments, function(e) .dosing_is_unspecified(e$dosing), logical(1)
    ))
    if (!length(unspecified)) return(invisible(FALSE))
    labels <- names(experiments)[unspecified]
    if (is.null(labels)) labels <- rep("", length(unspecified))
    labels <- ifelse(is.na(labels) | !nzchar(labels), paste0("#", unspecified), labels)
    warning(
        "The model defines dosing, but ",
        if (length(experiments) == 1L) "the experiment does" else
            paste0("experiment(s) ", paste(labels, collapse = ", "), " do"),
        " not specify dosing. Model dosing is not used for experiments, so ",
        "these are simulated without doses. Specify the dosing in the ",
        "experiments, or use `dosing = dosing()` to simulate without doses ",
        "deliberately.",
        call. = FALSE
    )
    invisible(TRUE)
}

.simulation_experiment_depot_template <- function(object, experiments) {
    # Wire each protocol before adding auxiliaries, then prepare their union, so
    # that one model holds the depot structures needed by every experiment.
    prepared <- lapply(experiments, function(e) {
        m <- object
        m$doses <- e$dosing
        wire(m)
    })
    template <- prepared[[1]]
    template$doses <- do.call(c, c(list(dosing()), lapply(prepared, `[[`, "doses")))
    list(
        template = make_depot(template),
        prepared_doses = lapply(prepared, function(m) make_depot(m)$doses)
    )
}

.simulation_bind_experiment_results <- function(results, experiments) {
    identifiers <- .collection_identifiers(experiments, "Experiment")
    if (!length(results)) {
        states <- data.frame(
            experiment = factor(character(), levels = identifiers),
            time = numeric()
        )
        return(structure(
            list(states = states, observables = NULL),
            class = .compphysiol_class("compphysiol_simulation_result")
        ))
    }
    if (!all(vapply(results, inherits, logical(1), "compphysiol_simulation_result"))) {
        stop("Every experiment simulation must return a simulation result.", call. = FALSE)
    }

    states <- .simulation_bind_experiment_tables(
        lapply(results, `[[`, "states"), identifiers, "state output"
    )
    observable_tables <- lapply(results, `[[`, "observables")
    has_observables <- !vapply(observable_tables, is.null, logical(1))
    if (any(has_observables) && !all(has_observables)) {
        stop("Experiment simulations must consistently return observable output.", call. = FALSE)
    }
    observables <- if (all(has_observables)) {
        .new_observation_data(.simulation_bind_experiment_tables(
            observable_tables, identifiers, "observable output"
        ))
    } else {
        NULL
    }
    structure(
        list(states = states, observables = observables),
        class = .compphysiol_class("compphysiol_simulation_result")
    )
}

# Bind per-experiment tables column by column. Row-wise `rbind()` assigns each
# table into preallocated columns, which copies `units` and `mixed_units`
# columns once per table and costs O(N^2) in the number of experiments.
# Semantics follow `rbind.data.frame()`: columns are matched by name in the
# order of the first nonempty table, zero-row tables do not influence column
# types, compatible units are converted to the first table's unit, and a factor
# in the first table extends its levels. Value columns whose units cannot be
# combined into one unit become `mixed_units`.
.simulation_bind_experiment_tables <- function(tables, identifiers, what) {
    if (any(vapply(tables, function(x) "experiment" %in% names(x), logical(1)))) {
        stop(
            "Column 'experiment' is reserved for collection simulation identifiers in ",
            what, ".",
            call. = FALSE
        )
    }
    rows <- vapply(tables, nrow, integer(1))
    used <- if (any(rows > 0L)) which(rows > 0L) else 1L
    columns <- names(tables[[used[[1]]]])
    for (i in used[-1]) {
        if (length(tables[[i]]) != length(columns) || !setequal(names(tables[[i]]), columns)) {
            stop("Experiment tables in ", what, " must have the same columns.", call. = FALSE)
        }
    }
    out <- lapply(columns, function(column) {
        .simulation_bind_columns(lapply(tables[used], .subset2, column))
    })
    names(out) <- columns
    experiment <- factor(rep(identifiers, rows), levels = identifiers)
    out <- c(list(experiment = experiment), out)
    attr(out, "row.names") <- seq_len(sum(rows))
    class(out) <- "data.frame"
    out
}

.simulation_bind_columns <- function(parts) {
    first <- parts[[1]]
    if (length(parts) == 1L) return(first)
    if (is.factor(first)) {
        values <- unlist(lapply(parts, as.character), use.names = FALSE)
        levels <- unique(unlist(lapply(parts, function(x) {
            if (is.factor(x)) levels(x) else unique(as.character(x))
        }), use.names = FALSE))
        return(factor(values, levels = levels))
    }
    if (is.character(first)) {
        return(unlist(lapply(parts, as.character), use.names = FALSE))
    }
    is_mixed <- vapply(parts, inherits, logical(1), "mixed_units")
    is_units <- vapply(parts, inherits, logical(1), "units")
    if (all(is_units)) {
        unit_labels <- unique(vapply(parts, units::deparse_unit, character(1)))
        convertible <- all(vapply(unit_labels[-1], function(unit) {
            units::ud_are_convertible(unit, unit_labels[[1]])
        }, logical(1)))
        # c() converts compatible units to the first part's unit.
        if (convertible) return(do.call(c, unname(parts)))
    }
    if (all(is_mixed | is_units)) {
        parts[is_units] <- lapply(parts[is_units], units::mixed_units)
    }
    do.call(c, unname(parts))
}


.simulation_experiment_start <- function(experiment) {
    start <- .experiment_effective_start(experiment$start)
    if (inherits(experiment$observations$time, "units")) {
        start <- units::set_units(
            start, units::deparse_unit(experiment$observations$time), mode = "standard"
        )
    }
    start
}

.simulation_experiment_time <- function(experiment) {
    sort(unique(c(.simulation_experiment_start(experiment), experiment$observations$time)))
}

.simulation_prepare_compiled_experiments <- function(object, experiments) {
    if (!inherits(object, c(
        "compphysiol_desolve_compiled_model", "compphysiol_rxode2_model"
    ))) return(NULL)

    artifact <- if (inherits(object, "compphysiol_desolve_compiled_model")) {
        .compiled_ode_model_cached_artifact(object)
    } else if (exists("artifact", envir = object$cache, inherits = FALSE)) {
        get("artifact", envir = object$cache, inherits = FALSE)
    } else {
        NULL
    }
    if (is.null(artifact)) return(NULL)

    elements <- .experiments_elements(experiments)
    homogeneity <- .experiments_component_homogeneity(experiments)
    dimensions <- artifact$dimensions
    shared_time <- homogeneity[["start"]] && homogeneity[["observation_plan"]]
    times <- if (shared_time) {
        rep(list(.simulation_experiment_time(elements[[1]])), length(elements))
    } else {
        lapply(elements, .simulation_experiment_time)
    }
    solver_times <- lapply(times, .simulation_numeric_time, dimensions = dimensions)

    event_indices <- if (homogeneity[["dosing"]]) 1L else seq_along(elements)
    events <- lapply(event_indices, function(i) {
        .simulation_experiment_events(
            object$ode_model, elements[[i]]$dosing, dimensions,
            elements[[i]]$parameters,
            state_unit_values = artifact$stateUnitValues
        )
    })
    if (homogeneity[["dosing"]]) events <- rep(events, length(elements))

    plan_indices <- if (shared_time) 1L else seq_along(elements)
    observation_plans <- lapply(plan_indices, function(i) {
        .simulation_prepare_observation_plan(
            elements[[i]]$observations, solver_times[[i]], dimensions
        )
    })
    if (shared_time) observation_plans <- rep(observation_plans, length(elements))

    rx_records <- NULL
    if (inherits(object, "compphysiol_rxode2_model")) {
        if (shared_time && homogeneity[["dosing"]]) {
            rx_records <- .rxode2_shared_experiment_records(
                length(elements), solver_times[[1]], events[[1]]$data,
                object$identifiers$states
            )
        } else {
            records <- lapply(seq_along(elements), function(i) {
                .rxode2_individual_records(
                    i, solver_times[[i]], events[[i]]$data,
                    object$identifiers$states
                )
            })
            rx_records <- do.call(rbind, records)
            rx_records <- rx_records[
                order(rx_records$id, rx_records$time, -rx_records$evid),,
                drop = FALSE
            ]
        }
    }

    list(
        dimensions = dimensions,
        homogeneity = homogeneity,
        times = times,
        solver_times = solver_times,
        events = events,
        observation_plans = observation_plans,
        rx_records = rx_records
    )
}

.simulate_prepared_compiled_experiments <- function(
    object, experiments, prepared, engine, ...
) {
    elements <- .experiments_elements(experiments)
    if (inherits(object, "compphysiol_rxode2_model")) {
        return(.simulate_rxode2_experiments(
            object, elements, dimensions = prepared$dimensions, engine = engine,
            homogeneity = prepared$homogeneity, prepared = prepared, ...
        ))
    }

    out <- lapply(seq_along(elements), function(i) {
        model <- object
        attr(model, "experiment_dosing") <- elements[[i]]$dosing
        attr(model, "prepared_experiment_events") <- prepared$events[[i]]
        attr(model, "observation_schedule") <- elements[[i]]$observations
        attr(model, "prepared_observation_plan") <- prepared$observation_plans[[i]]
        attr(model, "prepared_solver_time") <- prepared$solver_times[[i]]
        simulate(
            model,
            time = prepared$times[[i]],
            start = .simulation_experiment_start(elements[[i]]),
            parameters = elements[[i]]$parameters,
            dimensions = prepared$dimensions,
            engine = engine,
            ...
        )
    })
    names(out) <- names(elements)
    .simulation_bind_experiment_results(out, experiments)
}

.simulation_experiment_events <- function(
    model, dosing, dimensions, parameters, state_unit_values = NULL
) {
    states <- lapply(model$states$dsl_name, .dsl_parse_state)
    state_molec <- vapply(states, `[[`, character(1), "molec")
    state_cmt <- vapply(states, `[[`, character(1), "cmt")
    biological <- !grepl("^(Depot|ReleaseRate)_", state_cmt)
    if (is.null(state_unit_values)) {
        parameters <- .merge_ode_parameters(model$parameters, parameters)
        state_units <- .ode_model_state_unit_values(model, parameters, allow_unresolved = FALSE)
    } else {
        state_units <- state_unit_values[model$states$output_name]
    }
    events <- list()
    append_event <- function(molec, cmt, time, value) {
        dsl <- .dsl_make_state(molec = molec, cmt = cmt, prefix = "a")
        idx <- match(dsl, model$states$dsl_name)
        if (is.na(idx)) stop("Dosing target is absent from this ODE model: ", dsl,
                            ". Prepare a compartment model with all required dosing targets first.", call. = FALSE)
        .ode_model_check_same_units(state_units[[idx]], value, dsl, what = "dosing event")
        events[[length(events) + 1L]] <<- data.frame(
            var = model$states$output_name[idx],
            time = as.numeric(.to_dimensions_value(time, dimensions)),
            value = as.numeric(.to_dimensions_value(value, dimensions)), method = "add")
    }
    for (i in seq_along(dosing$time)) {
        molec <- dosing$molec[i]
        cmt <- dosing$cmt[i]
        if (is.na(molec)) {
            candidates <- unique(state_molec[biological & (is.na(cmt) | state_cmt == cmt)])
            if (length(candidates) != 1L) stop("Specify the dosing molecule for this ODE model.", call. = FALSE)
            molec <- candidates
        }
        if (is.na(cmt)) {
            candidates <- unique(state_cmt[biological & state_molec == molec])
            if (length(candidates) != 1L) stop("Specify the dosing compartment for this ODE model.", call. = FALSE)
            cmt <- candidates
        }
        if (is_bolus(dosing)[i]) {
            append_event(molec, cmt, dosing$time[i], dosing$amount[[i]])
        } else {
            bag <- paste("Depot", molec, cmt, sep = "_")
            rate <- paste("ReleaseRate", molec, cmt, sep = "_")
            append_event(molec, bag, dosing$time[i], dosing$rate[[i]] * dosing$duration[i])
            append_event(molec, rate, dosing$time[i], dosing$rate[[i]])
            append_event(molec, rate, dosing$time[i] + dosing$duration[i], -dosing$rate[[i]])
        }
    }
    data <- if (length(events)) do.call(rbind, events) else {
        data.frame(var = character(), time = numeric(), value = numeric(), method = character())
    }
    list(data = data)
}
