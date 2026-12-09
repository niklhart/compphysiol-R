#' Configure the deSolve simulation engine
#'
#' Use this engine with [simulate()][simulation] or as the `simulation` argument of
#' [optim_engine()] to configure model preparation and numerical integration.
#'
#' @param compiled Whether to prepare a `compphysiol_desolve_compiled_model` before simulation.
#' @param ... Named solver options passed to [deSolve::ode()], such as `method`,
#'   `rtol`, and `atol`. Both tolerances default to `1e-10`. Model, parameter,
#'   initial-value, event, and compiled-code arguments are managed by compphysiol.
#' @returns A `compphysiol_desolve_engine` object.
#' @examples
#' model <- compartment_model() |>
#'     add_compartment(name = "Central", volume = 1) |>
#'     add_molecule(name = "drug", cmt = "Central", initial = 100, type = "amount") |>
#'     add_transport(from = "Central", to = NULL, const = "k") |>
#'     add_parameter(k = 0.1)
#'
#' # Solver options are passed on to deSolve::ode()
#' engine <- deSolve_engine(method = "lsoda", rtol = 1e-6, atol = 1e-6)
#' simulate(model, time = c(0, 1, 2, 4, 8), engine = engine)$states
#' @export
deSolve_engine <- function(compiled = FALSE, ...) {
    if (!is.logical(compiled) || length(compiled) != 1L || is.na(compiled)) {
        stop("compiled must be TRUE or FALSE.", call. = FALSE)
    }
    args <- list(...)
    if (length(args) && (is.null(names(args)) || anyNA(names(args)) ||
                         any(names(args) == "") || anyDuplicated(names(args)))) {
        stop("deSolve engine arguments must have unique, non-empty names.", call. = FALSE)
    }
    managed <- intersect(names(args), c(
        "y", "times", "func", "parms", "events", "dllname", "initfunc",
        "forcings", "initforc", "fcontrol", "nout", "outnames"
    ))
    if (length(managed)) {
        stop("deSolve engine argument(s) managed by compphysiol: ",
             paste(managed, collapse = ", "), ".", call. = FALSE)
    }
    args$rtol <- args$rtol %||% 1e-10
    args$atol <- args$atol %||% 1e-10
    structure(
        list(compiled = compiled, arguments = args),
        class = .compphysiol_class(
            "compphysiol_desolve_engine",
            parents = c("compphysiol_simulation_engine", "compphysiol_engine")
        )
    )
}

#' Configure the rxode2 simulation engine
#'
#' Use this engine with [simulate()][simulation] for numerical ODE simulation.
#'
#' @param ... Named arguments passed to [rxode2::rxSolve()]. Model, parameter,
#'   initial-value, event, and return-type arguments are managed by compphysiol.
#' @returns A `compphysiol_rxode2_engine` object.
#' @examplesIf requireNamespace("rxode2", quietly = TRUE)
#' model <- compartment_model() |>
#'     add_compartment(name = "Central", volume = 1) |>
#'     add_molecule(name = "drug", cmt = "Central", initial = 100, type = "amount") |>
#'     add_transport(from = "Central", to = NULL, const = "k") |>
#'     add_parameter(k = 0.1)
#' # Solver options are passed on to rxode2::rxSolve()
#' engine <- rxode2_engine(atol = 1e-8, rtol = 1e-8)
#' simulate(model, time = c(0, 1, 2, 4, 8), engine = engine)$states
#' @export
rxode2_engine <- function(...) {
    args <- list(...)
    if (length(args) && (is.null(names(args)) || any(names(args) == ""))) {
        stop("rxode2 engine arguments must be named.", call. = FALSE)
    }
    managed <- intersect(names(args), c("object", "params", "inits", "events", "returnType"))
    if (length(managed)) {
        stop("rxode2 engine argument(s) managed by compphysiol: ", paste(managed, collapse = ", "), ".", call. = FALSE)
    }
    structure(
        list(arguments = args),
        class = .compphysiol_class(
            "compphysiol_rxode2_engine",
            parents = c("compphysiol_simulation_engine", "compphysiol_engine")
        )
    )
}

.simulation_model_for_engine <- function(model, engine) {
    if (inherits(engine, "compphysiol_rxode2_engine")) {
        if (!inherits(model, "compphysiol_rxode2_model")) return(to_rxode2_model(model))
        return(model)
    }
    if (!inherits(engine, "compphysiol_desolve_engine")) {
        stop("Unsupported simulation engine: ", class(engine)[1], ".", call. = FALSE)
    }
    if (isTRUE(engine$compiled) && !inherits(model, "compphysiol_desolve_compiled_model")) {
        return(to_compiled_ode_model(model))
    }
    # Lower once so that repeated simulations (e.g. objective evaluations during
    # estimation) do not repeat wiring, depot construction, and ODE export.
    if (inherits(model, c("compphysiol_compartment_model", "compphysiol_process_model"))) {
        return(to_ode_model(model))
    }
    model
}

#' Simulate compartment models and lowered model representations
#'
#' `simulate()` runs a compartment model or a supported lowered representation
#' and returns state trajectories and observable predictions with output units.
#' For compartment models, the default route uses numerical ODE integration
#' through deSolve. Call the [stats::simulate()] generic to dispatch to these methods.
#'
#' @name simulation
#' @aliases simulate
#' @order 1
#' @details
#' Simulation is either unit-free or unit-aware with respect to time. If the
#' model uses a time dimension, `time` must carry units through the unit
#' shorthand or the `unit` argument. Conversely, unit-aware simulation times
#' require a model with a time dimension.
#' Model initial conditions apply at the simulation start, which defaults to
#' zero and can precede the first requested output time. Integration runs from
#' the start, and doses between the start and the first output time take
#' effect. The start is also used when a concentration initial must be
#' converted to an amount state using a time-dependent compartment volume.
#'
#' In unit-aware simulations, `dimensions` defines the solver-facing numerical
#' scale used when unit-bearing model quantities are converted to plain numbers
#' before calling [deSolve::ode()]. This scale also determines how solver
#' tolerances such as `atol` are interpreted. For example, if amounts are
#' converted to kilograms internally, an `atol` value is applied on the kilogram
#' scale even if results are displayed back in milligrams.
#'
#' @param object A compartment model or one of the lowered representations listed
#'   under Supported inputs.
#' @param nsim Number of stochastic realizations for SSA or hybrid simulation.
#'   Ignored by deterministic simulation routes.
#' @param seed Optional random seed for stochastic simulation routes.
#' @param time Simulation output time points. Units can be supplied with the
#'   unit shorthand, e.g. `seq(0, 24) [h]`. Output times cannot precede
#'   `start`.
#' @param unit Optional time unit used when `time` (and `start`) are numeric
#'   without units.
#' @param start Simulation start, a finite numeric scalar, optionally with
#'   units. Model initial conditions apply at this time and integration starts
#'   here, so doses before the first output time take effect. Supports unit
#'   shorthand such as `-1 [h]`. The default `NULL` means zero in the unit
#'   mode of `time`, as for [experiment()]. It does not mean the first output
#'   time. Output times and doses cannot precede the start; negative times
#'   require an explicit earlier start. Not used with `experiment`, which
#'   carries its own start.
#' @param parameters Runtime parameter values, as a named list or
#'   [compphysiol_parameters][parameters()] object, overriding model defaults.
#'   List entries support unit shorthand such as `list(k = 0.2 [1/h])`.
#' @param dimensions Named list of unit dimensions defining the numerical scale
#'   used at the solver boundary. These dimensions affect the scale of solver
#'   tolerances such as `atol`.
#' @param simulation_type Simulation route. `"ode"` uses the established
#'   numerical ODE path. `"analytical"` uses matrix exponentials for supported
#'   linear models. `"ssa"` uses Gillespie's stochastic simulation algorithm.
#'   `"hybrid"` uses the Alfonsi hybrid stochastic-deterministic algorithm.
#' @param engine Numerical ODE simulation engine. Defaults to
#'   [deSolve_engine()] for compartment and ODE models; use [rxode2_engine()]
#'   for rxode2. Executable models default to their own backend's engine.
#' @param partition Partitioning for `simulation_type = "hybrid"`. A logical
#'   vector marks stochastic reactions with `TRUE` and deterministic reactions
#'   with `FALSE`. A non-negative numeric scalar enables adaptive partitioning:
#'   reactions with propensities below this threshold are stochastic.
#' @param include_event_times Include stochastic event times in stochastic
#'   simulation output in addition to the requested `time` points. All events
#'   after `start` are reported, including those before the first requested
#'   time.
#' @param experiment A `compphysiol_experiments` collection, as an alternative
#'   to `time`, `unit`, and `parameters`. Currently supported for the ODE route
#'   and ODE, compiled deSolve, and rxode2 model inputs. Known parameters override model
#'   defaults; experiment dosing replaces model dosing, including when empty.
#'   If the model defines dosing and an experiment does not specify any (see
#'   [experiment()]), a warning is given; use `dosing = dosing()` in the
#'   experiment to simulate it without doses deliberately.
#'   Simulation starts at the experiment's initial time and evaluates only its
#'   scheduled observable-time pairs. Each experiment is one independent
#'   individual simulation unit. Collections return one simulation result, with
#'   experiment names serving as individual identifiers when combining runs.
#' @param max_events Maximum number of stochastic reaction events allowed per
#'   realization. The default `Inf` imposes no limit.
#' @param ... For ODE simulation, supply solver options through
#'   [deSolve_engine()] or [rxode2_engine()] instead. For hybrid simulation, additional arguments
#'   are passed to [deSolve::ode()].
#' @param x For `print()`, a `compphysiol_simulation_result` object.
#' @returns A `compphysiol_simulation_result` with rectangular `states` and long-format
#'   `observables` (`time`, `observable`, `value`, plus `rep` for stochastic
#'   replicates). Direct `time` input requests all observables at every output
#'   time. Values are numeric, `units`, or `mixed_units` depending on their units.
#'   Without observables the component is `NULL`. A `compphysiol_experiments`
#'   input with multiple experiments returns one result whose state and observable
#'   tables contain an `experiment` factor identifying each individual in input
#'   order. A length-one experiment returns ordinary tables without that factor. See
#'   [as_observables_long()] and
#'   [as_observables_wide()] for a storage-independent processing interface.
#' @section Supported inputs:
#' | Input class | Execution and restrictions |
#' | --- | --- |
#' | `compphysiol_compartment_model` | `simulation_type` selects ODE, analytical, SSA, or hybrid execution. Engines and experiments apply to the ODE route. |
#' | `compphysiol_ode_model` | ODE execution with [deSolve_engine()] or [rxode2_engine()]. |
#' | `compphysiol_desolve_compiled_model` | Requires [deSolve_engine()]; reuses compiled execution metadata. |
#' | `compphysiol_rxode2_model` | Requires [rxode2_engine()]; reuses compiled execution metadata. |
#' | `compphysiol_analytical_model` | Analytical execution; experiments are unsupported. |
#' | `compphysiol_stochastic_model` | `simulation_type` selects SSA or hybrid execution; experiments are unsupported. |
#'
#' Lower models with [to_ode_model()], [to_compiled_ode_model()],
#' [to_rxode2_model()], [to_analytical_model()], or [to_stochastic_model()]
#' to reuse their structure across runs with different runtime parameters.
#' A process model from [to_process_model()] must first be lowered to a
#' supported representation; it has no direct simulation method.
#' Compartment model inputs retain diagnostics in terms of model components.
#'
#' After their first execution, compiled deSolve and rxode2 models cache the
#' parameter interface, solver dimensions, and executable structure. Later runs
#' must use compatible parameter units and the same solver dimensions and
#' cannot introduce new parameters or change the state structure. Experiment
#' dosing can only target existing amount states, including any infusion depots.
#'
#' @section Output times and events:
#' Direct `time` input requests every observable at every supplied time.
#' States and observables are reported only at these times, even when
#' integration starts earlier at `start`.
#' An experiment instead evaluates its scheduled observable-time pairs,
#' preserving observation order and duplicate rows. Its state table includes
#' the initial time and sorted unique observation times. States and observables
#' at dosing times use the post-event state, including a bolus at time zero.
#'
#' @seealso [compartment_model()], [experiment()], [observation_schedule()],
#'   [deSolve_engine()], [rxode2_engine()], [as_observables_long()],
#'   [as_observables_wide()], [sample_observations()].
#'   For a worked example, see
#'   \href{../doc/simulation-plotting.html}{Simulating and plotting unit-aware models}
#'   (`vignette("simulation-plotting", package = "compphysiol")`).
#' @examples
#' M <- multiCompModel(ncomp = 1, type = "micro", unit = "mg") |>
#'     add_dosing(time = 0 [h], amount = 100 [mg], cmt = "cen") |>
#'     wire(what = "molec")
#'
#' out <- simulate(
#'     M,
#'     time = seq(0, 24, by = 1) [h],
#'     parameters = parameters(kc0 = 0.2 [1/h], Vcen = 10 [L])
#' )
#' out$states
#' out$observables
#'
#' # Reuse a lowered model with different runtime parameters
#' ode_model <- to_ode_model(M)
#' simulate(ode_model, time = seq(0, 24) [h],
#'          parameters = parameters(kc0 = 0.1 [1/h], Vcen = 10 [L]))
#'
#' # Evaluate selected observable-time pairs in independent experiments
#' e <- experiment(
#'     parameters = parameters(kc0 = 0.2 [1/h], Vcen = 10 [L]),
#'     dosing = dosing(time = 0 [h], amount = 100 [mg], cmt = "cen"),
#'     observations = observation_schedule(c(1, 4, 12) [h], "Ccen")
#' )
#' selected <- simulate(M, experiment = c(first = e, second = e))
#' as_observables_long(selected)
#' @importFrom stats simulate
#' @method simulate compphysiol_compartment_model
#' @export
simulate.compphysiol_compartment_model <- function(
    object,
    nsim = NULL,
    seed = NULL,
    time = numeric(0),
    unit = NULL,
    parameters = list(),
    dimensions = NULL,
    simulation_type = c("ode", "analytical", "ssa", "hybrid"),
    engine = deSolve_engine(),
    partition = NULL,
    include_event_times = FALSE,
    max_events = Inf,
    ...,
    start = NULL,
    experiment = NULL
) {
    if (!inherits(engine, "compphysiol_simulation_engine")) {
        stop("engine must be a compphysiol simulation engine.", call. = FALSE)
    }
    if (!is.null(experiment)) {
        .simulation_check_experiment_exclusive(
            !missing(time) || !missing(unit) || !missing(parameters) || !missing(start)
        )
        if (match.arg(simulation_type) != "ode") {
            stop("Experiment simulation currently supports ODE models only.", call. = FALSE)
        }
        return(.simulate_experiments(object, experiment, dimensions = dimensions, engine = engine, ...))
    }

    simulation_type <- match.arg(simulation_type)
    if (!identical(simulation_type, "ode") && !inherits(engine, "compphysiol_desolve_engine")) {
        stop("engine is only supported for simulation_type = 'ode'.", call. = FALSE)
    }

    parameters <- .process_nse_arg(substitute(parameters), envir = parent.frame())
    time <- .process_nse_arg(substitute(time), envir = parent.frame())
    partition <- .process_nse_arg(substitute(partition), envir = parent.frame())
    start <- .process_nse_arg(substitute(start), envir = parent.frame())
    time <- .simulation_apply_time_unit(time, unit)
    .simulation_validate_time(time)
    start <- .simulation_resolve_start(start, time, unit)

    sim_parameters <- .simulation_parameters_object(parameters)
    if (simulation_type %in% c("ssa", "hybrid")) {
        stochastic_model <- .simulation_model_with_parameters(object, sim_parameters) |>
            to_stochastic_model()
        return(simulate(
            stochastic_model,
            nsim = nsim,
            seed = seed,
            time = time,
            start = start,
            parameters = list(),
            dimensions = dimensions,
            simulation_type = simulation_type,
            partition = partition,
            include_event_times = include_event_times,
            max_events = max_events,
            ...
        ))
    }

    export_model <- .simulation_model_with_parameters(object, sim_parameters)
    export_model <- export_model |> wire() |> make_depot()
    .validate_interpolation_start(export_model$parameters, start)
    export_model <- .simulation_resolve_time_dependent_volume_initials(
        export_model,
        time = start
    )
    if (identical(simulation_type, "analytical")) {
        analytical_model <- to_analytical_model(export_model)
        .simulation_check_free_parameters_available(analytical_model, export_model$parameters)
        export_model <- .check_unit_consistency(export_model, time = start)
        .simulation_check_time_mode(export_model, time)

        dimensions <- .simulation_dimensions(export_model, time, dimensions)
        return(simulate(
            analytical_model,
            nsim = nsim,
            seed = seed,
            time = time,
            start = start,
            parameters = list(),
            dimensions = dimensions,
            ...
        ))
    }

    ode_model <- to_ode_model(export_model)
    attr(ode_model, "observation_schedule") <- attr(object, "observation_schedule")
    .simulation_check_free_parameters_available(ode_model, export_model$parameters)
    export_model <- .check_unit_consistency(export_model, time = start)
    .simulation_check_time_mode(export_model, time)

    dimensions <- .simulation_dimensions(export_model, time, dimensions)
    if (inherits(engine, "compphysiol_rxode2_engine")) {
        return(simulate(
            to_rxode2_model(ode_model), time = time, start = start,
            parameters = export_model$parameters,
            dimensions = dimensions, engine = engine, ...
        ))
    }
    if (!inherits(engine, "compphysiol_desolve_engine")) {
        stop("Unsupported simulation engine: ", class(engine)[1], ".", call. = FALSE)
    }
    odeinfo <- .to_deSolve(ode_model, dimensions = dimensions)

    .simulation_solve_ode_model(
        ode_model,
        odeinfo = odeinfo,
        time = time,
        start = start,
        dimensions = dimensions,
        parameters = export_model$parameters,
        engine = engine,
        ...
    )
}

.simulation_resolve_time_dependent_volume_initials <- function(model, time) {
    compartments <- .model_time_dependent_volume_compartments(model)
    convert <- model$molecules$type == "concentration" &
        model$molecules$cmt %in% compartments
    if (!any(convert)) return(model)

    evaluation_parameters <- .parameters_at_time(model$parameters, time)
    env <- list2env(
        c(unclass(evaluation_parameters), list(t = time)),
        parent = baseenv()
    )
    pending <- seq_along(model$equations)
    while (length(pending)) {
        resolved <- logical(length(pending))
        for (k in seq_along(pending)) {
            i <- pending[[k]]
            expr <- model$equations[[i]]
            if (!all(.dsl_all_vars(expr) %in% names(env))) next
            assign(names(model$equations)[[i]], .dsl_eval(expr, env), envir = env)
            resolved[[k]] <- TRUE
        }
        if (!any(resolved)) break
        pending <- pending[!resolved]
    }

    volume_by_cmt <- setNames(model$compartments$volume, names(model$compartments))
    for (i in which(convert)) {
        cmt <- model$molecules$cmt[[i]]
        initial <- model$molecules$init[[i]]
        if (.initial_is_expr(initial)) initial <- .dsl_eval(initial, env)
        volume <- tryCatch(
            .dsl_eval(.as_call(volume_by_cmt[[cmt]]), env),
            error = function(e) {
                stop(
                    "Cannot evaluate time-dependent volume for compartment '",
                    cmt,
                    "' at the first simulation time: ",
                    e$message,
                    call. = FALSE
                )
            }
        )
        model$molecules$init[[i]] <- initial * volume
        model$molecules$type[[i]] <- "amount"
    }

    model
}

#' @rdname simulation
#' @export
simulate.compphysiol_ode_model <- function(
    object,
    nsim = NULL,
    seed = NULL,
    time = numeric(0),
    unit = NULL,
    parameters = list(),
    dimensions = NULL,
    engine = deSolve_engine(),
    ...,
    start = NULL,
    experiment = NULL
) {
    if (!is.null(experiment)) {
        .simulation_check_experiment_exclusive(
            !missing(time) || !missing(unit) || !missing(parameters) || !missing(start)
        )
        return(.simulate_experiments(object, experiment, dimensions = dimensions, engine = engine, ...))
    }

    # Resolve unit shorthand here; the rxode2 branch and the backend receive values.
    time <- .process_nse_arg(substitute(time), envir = parent.frame())
    parameters <- .process_nse_arg(substitute(parameters), envir = parent.frame())
    start <- .process_nse_arg(substitute(start), envir = parent.frame())

    if (inherits(engine, "compphysiol_rxode2_engine")) {
        supplied <- .simulation_parameters_object(parameters)
        supplied_profiles <- vapply(unclass(supplied), .is_interpolation, logical(1))
        default_profiles <- vapply(unclass(object$parameters), .is_interpolation, logical(1))
        kind_changing_names <- names(supplied)[
            supplied_profiles |
                names(supplied) %in% names(default_profiles)[default_profiles]
        ]
        if (length(kind_changing_names)) {
            object$parameters <- .merge_ode_parameters(object$parameters, supplied)
            profile_names <- names(object$parameters)[vapply(
                unclass(object$parameters), .is_interpolation, logical(1)
            )]
            object$freeParams <- setdiff(object$freeParams, profile_names)
            supplied <- .new_parameters()
        }
        return(simulate(to_rxode2_model(object), time = time, unit = unit, start = start,
                        parameters = supplied, dimensions = dimensions, engine = engine, ...))
    }
    if (!inherits(engine, "compphysiol_desolve_engine")) {
        stop("Unsupported simulation engine: ", class(engine)[1], ".", call. = FALSE)
    }

    .simulate_ode_backend(
        object,
        time = substitute(time),
        unit = unit,
        start = start,
        parameters = parameters,
        dimensions = dimensions,
        envir = parent.frame(),
        export = .to_deSolve,
        check_unit_consistency = TRUE,
        engine = engine,
        ...
    )
}

#' @rdname simulation
#' @export
simulate.compphysiol_desolve_compiled_model <- function(
    object,
    nsim = NULL,
    seed = NULL,
    time = numeric(0),
    unit = NULL,
    parameters = list(),
    dimensions = NULL,
    engine = deSolve_engine(compiled = TRUE),
    ...,
    start = NULL,
    experiment = NULL
) {
    if (!inherits(engine, "compphysiol_desolve_engine")) {
        stop("A compiled deSolve model requires deSolve_engine().", call. = FALSE)
    }
    if (!is.null(experiment)) {
        .simulation_check_experiment_exclusive(
            !missing(time) || !missing(unit) || !missing(parameters) || !missing(start)
        )
        return(.simulate_experiments(
            object, experiment, dimensions = dimensions, engine = engine, ...
        ))
    }

    ode_model <- object$ode_model
    attr(ode_model, "observation_schedule") <- attr(object, "observation_schedule")
    attr(ode_model, "experiment_dosing") <- attr(object, "experiment_dosing")
    attr(ode_model, "prepared_experiment_events") <- attr(object, "prepared_experiment_events")
    attr(ode_model, "prepared_observation_plan") <- attr(object, "prepared_observation_plan")
    attr(ode_model, "prepared_solver_time") <- attr(object, "prepared_solver_time")
    .check_class(ode_model, "compphysiol_ode_model")

    parameters <- .process_nse_arg(substitute(parameters), envir = parent.frame())
    time <- .process_nse_arg(substitute(time), envir = parent.frame())
    start <- .process_nse_arg(substitute(start), envir = parent.frame())
    time <- .simulation_apply_time_unit(time, unit)
    .simulation_validate_time(time)
    start <- .simulation_resolve_start(start, time, unit)

    sim_parameters <- .simulation_parameters_object(parameters)
    .compiled_ode_model_check_parameter_names(
        names(sim_parameters),
        c(object$parameterNames, object$dynamicParameterNames)
    )
    artifact <- .compiled_ode_model_cached_artifact(object)

    if (is.null(artifact)) {
        merged_parameters <- .merge_ode_parameters(ode_model$parameters, sim_parameters)
        .validate_interpolation_start(merged_parameters, start)
        .simulation_check_free_parameters_available(ode_model, merged_parameters)
        .simulation_check_time_mode(ode_model, time, parameters = merged_parameters)
        dimensions <- .compiled_ode_model_dimensions(
            object,
            ode_model = ode_model,
            time = time,
            dimensions = dimensions,
            parameters = merged_parameters
        )
        odeinfo <- .to_deSolve_compiled(
            object,
            parameters = sim_parameters,
            dimensions = dimensions,
            merged_parameters = merged_parameters
        )
        output_parameters <- merged_parameters
    } else {
        .compiled_ode_model_check_runtime_parameter_signature(
            artifact$parameterSignature,
            sim_parameters[!vapply(unclass(sim_parameters), .is_interpolation, logical(1))]
        )
        .compiled_ode_model_check_time_mode(artifact, time)
        dimensions <- .compiled_ode_model_dimensions(
            object,
            ode_model = ode_model,
            time = time,
            dimensions = dimensions,
            parameters = sim_parameters
        )
        odeinfo <- .to_deSolve_compiled(
            object,
            parameters = sim_parameters,
            dimensions = dimensions,
            validate = FALSE
        )
        output_parameters <- sim_parameters
        .validate_interpolation_start(output_parameters, start)
    }

    .simulation_solve_ode_model(
        ode_model,
        odeinfo = odeinfo,
        time = time,
        start = start,
        dimensions = dimensions,
        parameters = output_parameters,
        engine = engine,
        ...
    )
}

#' @rdname simulation
#' @export
simulate.compphysiol_analytical_model <- function(
    object,
    nsim = NULL,
    seed = NULL,
    time = numeric(0),
    unit = NULL,
    parameters = list(),
    dimensions = NULL,
    ...,
    start = NULL,
    experiment = NULL
) {
    if (!is.null(experiment)) {
        .simulation_check_experiment_exclusive(
            !missing(time) || !missing(unit) || !missing(parameters) || !missing(start)
        )
        stop("Experiment simulation currently supports ODE models only.", call. = FALSE)
    }

    parameters <- .process_nse_arg(substitute(parameters), envir = parent.frame())
    time <- .process_nse_arg(substitute(time), envir = parent.frame())
    start <- .process_nse_arg(substitute(start), envir = parent.frame())
    time <- .simulation_apply_time_unit(time, unit)
    .simulation_validate_time(time)
    start <- .simulation_resolve_start(start, time, unit)

    sim_parameters <- .simulation_parameters_object(parameters)
    merged_parameters <- .merge_ode_parameters(object$parameters, sim_parameters)
    .analytical_model_check_unit_consistency(object, merged_parameters)
    .simulation_check_time_mode(object, time, parameters = merged_parameters)

    dimensions <- .simulation_dimensions(object, time, dimensions, parameters = merged_parameters)
    solver_time <- .simulation_numeric_time(time, dimensions)
    system <- .analytical_model_numeric_system(object, sim_parameters, dimensions)
    state_matrix <- .analytical_model_solve_states(
        A = system$A,
        b = system$b,
        y0 = system$y0,
        time = solver_time - .simulation_numeric_time(start, dimensions)
    )
    solver_output <- cbind(time = solver_time, state_matrix)
    colnames(solver_output) <- c("time", object$states$output_name)

    analytical_info <- .to_analytical(object, parameters = sim_parameters, dimensions = dimensions)
    states <- as.data.frame(solver_output)
    states <- .simulation_attach_state_units(states, object, analytical_info, dimensions, parameters = merged_parameters)
    states$time <- .simulation_attach_time_units(states$time, time, dimensions)
    observables <- .simulation_observables(
        solver_output,
        states$time,
        object,
        analytical_info,
        solver_time,
        dimensions,
        parameters = merged_parameters
    )

    structure(
        list(
            states = states,
            observables = observables
        ),
        class = .compphysiol_class(
            "compphysiol_simulation_result"
        )
    )
}

#' @rdname simulation
#' @export
simulate.compphysiol_stochastic_model <- function(
    object,
    nsim = NULL,
    seed = NULL,
    time = numeric(0),
    unit = NULL,
    parameters = list(),
    dimensions = NULL,
    simulation_type = c("ssa", "hybrid"),
    partition = NULL,
    include_event_times = FALSE,
    max_events = Inf,
    ...,
    start = NULL,
    experiment = NULL
) {
    if (!is.null(experiment)) {
        .simulation_check_experiment_exclusive(
            !missing(time) || !missing(unit) || !missing(parameters) || !missing(start)
        )
        stop("Experiment simulation currently supports ODE models only.", call. = FALSE)
    }

    simulation_type <- match.arg(simulation_type)
    parameters <- .process_nse_arg(substitute(parameters), envir = parent.frame())
    time <- .process_nse_arg(substitute(time), envir = parent.frame())
    partition <- .process_nse_arg(substitute(partition), envir = parent.frame())
    start <- .process_nse_arg(substitute(start), envir = parent.frame())
    time <- .simulation_apply_time_unit(time, unit)
    .simulation_validate_time(time)
    start <- .simulation_resolve_start(start, time, unit)
    nsim <- .stochastic_simulation_nsim(nsim)
    include_event_times <- .simulation_include_event_times(include_event_times)
    max_events <- .stochastic_simulation_max_events(max_events)

    sim_parameters <- .simulation_parameters_object(parameters)
    merged_parameters <- .merge_ode_parameters(object$parameters, sim_parameters)
    .simulation_check_time_mode(object, time, parameters = merged_parameters)

    dimensions <- .simulation_dimensions(object, time, dimensions, parameters = merged_parameters)
    y0_storage_mode <- if (identical(simulation_type, "hybrid")) "double" else "integer"
    y0 <- .stochastic_model_initial_counts(object, merged_parameters, storage_mode = y0_storage_mode)
    solver_time <- .simulation_numeric_time(time, dimensions)
    # The stochastic simulators start at their first time point; integrate from
    # the simulation start and drop that row again if it was not requested.
    solver_start <- .simulation_numeric_time(start, dimensions)
    prepend_start <- solver_start < solver_time[[1]]
    integration_time <- if (prepend_start) c(solver_start, solver_time) else solver_time
    propensity_validator <- if (identical(simulation_type, "hybrid")) {
        ".hybrid_validate_propensities"
    } else {
        ".ssa_validate_propensities"
    }
    propfun <- .stochastic_model_propensity_function(
        object,
        merged_parameters,
        dimensions,
        validator = propensity_validator
    )
    solver_parameters <- .simulation_solver_parameters(merged_parameters, dimensions)
    partition <- .hybrid_simulation_partition(partition, ncol(object$stoichiometry), simulation_type, dimensions)

    if (!is.null(seed)) set.seed(seed)

    trajectories <- lapply(seq_len(nsim), function(rep_idx) {
        trajectory <- if (identical(simulation_type, "hybrid")) {
            .hybrid_simulate(
                stoichiometry = object$stoichiometry,
                propensity_function = propfun,
                time = integration_time,
                y0 = y0,
                parameters = solver_parameters,
                partition = partition,
                input_states = object$processes$input_states,
                input_stoich = object$processes$input_stoich,
                include_event_times = include_event_times,
                max_events = max_events,
                ...
            )
        } else {
            .ssa_simulate(
                stoichiometry = object$stoichiometry,
                propensity_function = propfun,
                time = integration_time,
                y0 = y0,
                parameters = solver_parameters,
                include_event_times = include_event_times,
                max_events = max_events
            )
        }
        if (prepend_start) trajectory <- trajectory[-1L, , drop = FALSE]

        states <- as.data.frame(trajectory)
        names(states) <- c("time", object$states$output_name)
        states$time <- .simulation_attach_time_units(states$time, time, dimensions)
        if (nsim > 1L) {
            states <- cbind(states["time"], rep = rep_idx, states[object$states$output_name])
        }

        observables <- .stochastic_simulation_observables(
            states = states,
            solver_time = solver_time,
            model = object,
            dimensions = dimensions,
            parameters = merged_parameters
        )
        if (nsim > 1L && !is.null(observables)) {
            observables <- cbind(
                observables["time"],
                rep = rep_idx,
                observables[setdiff(names(observables), "time")]
            )
        }

        list(states = states, observables = observables)
    })

    states <- do.call(rbind, lapply(trajectories, `[[`, "states"))
    rownames(states) <- NULL
    observables <- .stochastic_simulation_bind_observables(lapply(trajectories, `[[`, "observables"))

    structure(
        list(
            states = states,
            observables = observables
        ),
        class = .compphysiol_class(
            "compphysiol_simulation_result"
        )
    )
}

.simulation_stop_unimplemented_type <- function(simulation_type) {
    label <- switch(
        simulation_type,
        ssa = "SSA",
        hybrid = "Hybrid",
        simulation_type
    )
    stop(label, " simulation is not implemented yet.", call. = FALSE)
}

.simulate_ode_backend <- function(
    ode_model,
    time,
    unit,
    start = NULL,
    parameters,
    dimensions,
    envir,
    export,
    check_unit_consistency = TRUE,
    dimensions_resolver = .simulation_dimensions,
    engine = deSolve_engine(),
    ...
) {
    .check_class(ode_model, "compphysiol_ode_model")

    time <- .process_nse_arg(time, envir = envir)
    time <- .simulation_apply_time_unit(time, unit)
    .simulation_validate_time(time)
    start <- .simulation_resolve_start(start, time, unit)

    sim_parameters <- .simulation_parameters_object(parameters)
    merged_parameters <- .merge_ode_parameters(ode_model$parameters, sim_parameters)
    .validate_interpolation_start(merged_parameters, start)
    .simulation_check_free_parameters_available(ode_model, merged_parameters)
    if (isTRUE(check_unit_consistency)) {
        .ode_model_check_unit_consistency(ode_model, merged_parameters)
    }
    .simulation_check_time_mode(ode_model, time, parameters = merged_parameters)

    dimensions <- dimensions_resolver(ode_model, time, dimensions, parameters = merged_parameters)
    odeinfo <- export(
        ode_model,
        parameters = sim_parameters,
        dimensions = dimensions,
        merged_parameters = merged_parameters
    )

    .simulation_solve_ode_model(
        ode_model,
        odeinfo = odeinfo,
        time = time,
        start = start,
        dimensions = dimensions,
        parameters = merged_parameters,
        engine = engine,
        ...
    )
}

.simulation_check_free_parameters_available <- function(model, parameters) {
    .simulation_check_free_parameter_names_available(model, names(parameters))
}

.simulation_check_free_parameter_names_available <- function(model, parameter_names) {
    missing <- setdiff(model$freeParams, parameter_names)
    if (length(missing) > 0) {
        stop(
            "Missing parameter(s) for simulation: ",
            paste(missing, collapse = ", "),
            ".",
            call. = FALSE
        )
    }

    invisible(model)
}

.simulation_apply_time_unit <- function(time, unit) {
    if (!is.null(unit)) {
        if (inherits(time, "units")) {
            stop("Argument 'unit' can only be used when 'time' does not already have units.", call. = FALSE)
        }
        time <- units::set_units(time, unit, mode = "standard")
    }
    time
}

.simulation_solve_ode_model <- function(
    model, odeinfo, time, start, dimensions, parameters, engine = deSolve_engine(), ...
) {
    if (length(list(...))) {
        stop("Supply ODE solver options through deSolve_engine(), not simulate() or estimate().",
             call. = FALSE)
    }
    solver_time <- attr(model, "prepared_solver_time") %||%
        .simulation_numeric_time(time, dimensions)
    solver_start <- .simulation_numeric_time(start, dimensions)
    experiment_dosing <- attr(model, "experiment_dosing")
    prepared_events <- attr(model, "prepared_experiment_events")
    if (!is.null(prepared_events)) {
        odeinfo$events <- prepared_events
    } else if (!is.null(experiment_dosing)) {
        odeinfo$events <- .simulation_experiment_events(model, experiment_dosing, dimensions, parameters)
    }

    solver_args <- engine$arguments
    solver_args$y <- odeinfo$y0
    solver_args$times <- solver_time
    solver_args$func <- odeinfo$odefun
    solver_args$parms <- odeinfo$parms %||% .simulation_solver_parameters(parameters, dimensions)
    solver_args$events <- odeinfo$events
    if (!is.null(odeinfo$dllname)) solver_args$dllname <- odeinfo$dllname
    if (!is.null(odeinfo$initfunc)) solver_args$initfunc <- odeinfo$initfunc
    if (length(odeinfo$forcings)) {
        solver_args$forcings <- odeinfo$forcings
        solver_args$initforc <- odeinfo$initforc
        solver_args$fcontrol <- odeinfo$fcontrol
    }

    # Integrate from the simulation start; output is reported at solver_time only.
    integration_time <- sort(unique(c(solver_start, solver_time)))
    event_data <- odeinfo$events$data
    if (!is.null(event_data)) {
        .simulation_check_events_after_start(event_data$time, solver_start)
        # Events after the last output time cannot affect the output.
        event_data <- event_data[event_data$time <= max(solver_time), , drop = FALSE]
        event_data <- event_data[order(event_data$time), , drop = FALSE]
        odeinfo$events$data <- event_data
        # Keep coincident events separate; deSolve otherwise averages them.
        odeinfo$events$ties <- "ordered"
        solver_args$events <- odeinfo$events
        integration_time <- sort(unique(c(integration_time, event_data$time)))
    }
    solver_args$times <- integration_time
    if (length(integration_time) == 1L) {
        out <- matrix(c(integration_time[1], odeinfo$y0), nrow = 1L,
                      dimnames = list(NULL, c("time", names(odeinfo$y0))))
    } else {
        out <- do.call(deSolve::ode, solver_args)
    }
    out <- .simulation_apply_output_events(out, odeinfo$events)
    out <- out[match(solver_time, out[, "time"]), , drop = FALSE]

    states <- as.data.frame(out)
    states <- .simulation_attach_state_units(states, model, odeinfo, dimensions, parameters = parameters)
    states$time <- .simulation_attach_time_units(states$time, time, dimensions)
    observables <- .simulation_observables(
        out,
        states$time,
        model,
        odeinfo,
        solver_time,
        dimensions,
        parameters = parameters,
        observation_plan = attr(model, "prepared_observation_plan")
    )

    structure(
        list(
            states = states,
            observables = observables
        ),
        class = .compphysiol_class(
            "compphysiol_simulation_result"
        )
    )
}

.simulation_apply_output_events <- function(out, events) {
    event_data <- events$data
    if (is.null(event_data) || nrow(event_data) == 0) return(out)

    output_times <- out[, "time"]
    for (i in seq_len(nrow(event_data))) {
        row_idx <- which(output_times == event_data$time[[i]])
        if (length(row_idx) == 0) next

        var <- event_data$var[[i]]
        if (!(var %in% colnames(out))) next

        value <- event_data$value[[i]]
        method <- event_data$method[[i]]
        if (method %in% c("add", "2")) {
            out[row_idx, var] <- out[row_idx, var] + value
        } else if (method %in% c("replace", "rep", "1")) {
            out[row_idx, var] <- value
        } else if (method %in% c("multiply", "mult", "3")) {
            out[row_idx, var] <- out[row_idx, var] * value
        } else {
            stop("Unknown event method: ", method, call. = FALSE)
        }
    }

    out
}

#' @describeIn simulation Print a simulation result; returns `x` invisibly.
#' @export
print.compphysiol_simulation_result <- function(x, ...) {
    has_experiments <- "experiment" %in% names(x$states)
    has_replicates <- "rep" %in% names(x$states)
    n_rep <- if (has_replicates) length(unique(x$states$rep)) else 1L
    n_time <- if (has_replicates) {
        nrow(x$states) / n_rep
    } else {
        nrow(x$states)
    }
    state_names <- setdiff(names(x$states), c("experiment", "time", "rep"))
    observable_names <- if (is.null(x$observables)) character(0) else unique(x$observables$observable)
    n_states <- length(state_names)
    n_observables <- length(observable_names)
    time_values <- if (has_replicates) x$states$time[x$states$rep == x$states$rep[[1]]] else x$states$time
    time_span <- if (length(time_values) > 0) {
        sprintf("%s to %s", format(time_values[[1]]), format(time_values[[length(time_values)]]))
    } else {
        "empty"
    }

    cat(" Simulation result:\n")
    if (has_experiments) {
        cat(sprintf("  experiments: %s\n", length(levels(x$states$experiment))))
    }
    cat(sprintf("  time: %s (%s points)\n", time_span, n_time))
    if (has_replicates) {
        cat(sprintf("  replicates: %s\n", n_rep))
    }
    cat(sprintf("  states: %s", n_states))
    if (n_states > 0) {
        cat(sprintf(" (%s)", .simulation_format_names(state_names, prefix = "  states: ")))
    }
    cat("\n")
    cat(sprintf("  observables: %s", n_observables))
    if (n_observables > 0) {
        cat(sprintf(" (%s)", .simulation_format_names(observable_names, prefix = "  observables: ")))
    }
    cat("\n")

    invisible(x)
}

.simulation_format_names <- function(names, prefix) {
    width <- getOption("width", 80)
    max_chars <- max(width - nchar(prefix) - 8, 20)
    shown <- character(0)

    for (name in names) {
        candidate <- paste(c(shown, name), collapse = ", ")
        remaining <- length(names) - length(shown) - 1
        suffix <- if (remaining > 0) sprintf(", ... +%s more", remaining) else ""
        if (nchar(candidate) + nchar(suffix) > max_chars) break
        shown <- c(shown, name)
    }

    if (length(shown) == 0) {
        suffix <- if (length(names) > 1) sprintf(", ... +%s more", length(names) - 1) else ""
        name_width <- max(max_chars - nchar(suffix), 8)
        return(sprintf("%s%s", .simulation_shorten_name(names[[1]], name_width), suffix))
    }

    remaining <- length(names) - length(shown)
    out <- paste(shown, collapse = ", ")
    if (remaining > 0) {
        out <- sprintf("%s, ... +%s more", out, remaining)
    }
    out
}

.simulation_shorten_name <- function(name, width) {
    if (nchar(name) <= width) return(name)
    paste0(substr(name, 1, max(width - 3, 1)), "...")
}

.simulation_check_experiment_exclusive <- function(conflict) {
    if (conflict) {
        stop("experiment cannot be combined with time, unit, start, or parameters.", call. = FALSE)
    }
    invisible(NULL)
}

# Resolve the simulation start like an experiment start: NULL means zero in the
# unit mode of `time`. A supplied start is converted to the unit of `time`.
.simulation_resolve_start <- function(start, time, unit = NULL) {
    time_has_units <- inherits(time, "units")
    if (is.null(start)) {
        start <- 0
        if (time_has_units) {
            start <- units::set_units(start, units::deparse_unit(time), mode = "standard")
        }
    }
    if (!is.null(unit) && !inherits(start, "units")) {
        start <- units::set_units(start, unit, mode = "standard")
    }
    if (!is.numeric(start) || length(start) != 1L || !is.finite(as.numeric(start))) {
        stop("Argument 'start' must be a finite numeric scalar.", call. = FALSE)
    }
    if (inherits(start, "units") != time_has_units) {
        stop("Arguments 'start' and 'time' must both have time units or both be unit-free.", call. = FALSE)
    }
    if (time_has_units) {
        start <- tryCatch(
            units::set_units(start, units::deparse_unit(time), mode = "standard"),
            error = function(e) {
                stop("Argument 'start' must have units compatible with 'time'.", call. = FALSE)
            }
        )
    }
    if (any(as.numeric(time) < as.numeric(start))) {
        stop(
            "Simulation output times cannot be before the simulation start (",
            format(start), "). Supply an earlier 'start'.",
            call. = FALSE
        )
    }
    start
}

.simulation_check_events_after_start <- function(event_time, solver_start) {
    if (any(event_time < solver_start)) {
        stop(
            "Dosing cannot be before the simulation start. ",
            "Supply 'start' at or before the first dosing time.",
            call. = FALSE
        )
    }
    invisible(NULL)
}

.simulation_validate_time <- function(time) {
    if (!is.numeric(time)) {
        stop("Argument 'time' must be numeric.", call. = FALSE)
    }
    if (length(time) == 0) {
        stop("Argument 'time' must contain at least one time point.", call. = FALSE)
    }
    time_values <- as.numeric(time)
    if (anyNA(time_values) || any(!is.finite(time_values))) {
        stop("Argument 'time' must not contain missing or non-finite values.", call. = FALSE)
    }
    if (any(diff(time_values) < 0)) {
        stop("Argument 'time' must be sorted in non-decreasing order.", call. = FALSE)
    }

    invisible(NULL)
}

.simulation_dimensions <- function(model, time, dimensions, parameters = model$parameters) {
    dimensions <- dimensions %||% list()

    if (inherits(time, "units") && is.null(dimensions$time)) {
        dimensions$time <- .unit_label(time)
    }

    for (value in .simulation_dimension_values(model, parameters = parameters)) {
        dimensions <- .infer_dimensions_from_unit(value, dimensions)
    }

    dimensions
}

.simulation_check_time_mode <- function(model, time, parameters = model$parameters) {
    model_uses_time <- any(vapply(.simulation_dimension_values(model, parameters = parameters), .has_time_dimension, logical(1)))
    model_has_time_dependent_process <- .simulation_has_time_dependent_process(model)
    time_has_units <- inherits(time, "units")

    if (model_uses_time && !time_has_units) {
        stop("Cannot simulate: model uses time units but simulation time is unit-free.", call. = FALSE)
    }
    if (!model_uses_time && model_has_time_dependent_process && time_has_units) {
        stop("Cannot simulate: simulation time has units but the model is unit-free in time.", call. = FALSE)
    }

    invisible(NULL)
}

.simulation_has_time_dependent_process <- function(model) {
    if (inherits(model, "compphysiol_ode_model")) {
        has_rhs <- any(vapply(model$rhs, function(expr) !identical(expr, 0), logical(1)))
        return(has_rhs || length(model$dosing$state) > 0)
    }
    if (inherits(model, "compphysiol_analytical_model")) {
        has_A <- any(!vapply(as.list(model$A), .analytical_model_is_zero, logical(1)))
        has_b <- any(!vapply(model$b, .analytical_model_is_zero, logical(1)))
        return(has_A || has_b)
    }
    if (inherits(model, "compphysiol_stochastic_model")) {
        return(length(model$propensities) > 0)
    }
    model <- model |> wire() |> make_depot()
    length(model$transports) > 0 ||
        length(model$reactions) > 0 ||
        length(model$doses) > 0
}

.simulation_numeric_time <- function(time, dimensions) {
    if (!inherits(time, "units")) return(time)
    converted <- do.call(.to_dimensions, c(list(time), dimensions))
    units::set_units(converted, NULL)
}

.simulation_attach_time_units <- function(time, original_time, dimensions) {
    if (inherits(original_time, "units")) {
        return(units::set_units(time, .unit_label(do.call(.to_dimensions, c(list(original_time), dimensions))), mode = "standard"))
    }
    time
}

.simulation_attach_state_units <- function(states, model, odeinfo, dimensions, parameters = model$parameters) {
    state_units <- odeinfo$stateUnitValues
    if (is.null(state_units)) {
        state_units <- .simulation_state_unit_values(model, parameters = parameters)
        state_units <- lapply(state_units[odeinfo$dslStateNames], function(x) {
            if (inherits(x, "units")) do.call(.to_dimensions, c(list(x), dimensions)) else x
        })
        names(state_units) <- odeinfo$stateNames
    }

    for (state_name in intersect(names(state_units), names(states))) {
        unit_value <- state_units[[state_name]]
        if (inherits(unit_value, "units")) {
            state_scale <- odeinfo$stateUnitScales[[state_name]]
            if (is.null(state_scale)) state_scale <- 1
            states[[state_name]] <- units::set_units(
                states[[state_name]] * state_scale,
                .unit_label(unit_value),
                mode = "standard"
            )
        }
    }

    states
}

.simulation_observable_columns <- function(solver_output, time, model, odeinfo, solver_time, dimensions, parameters = model$parameters,
                                           solver_profile = .interpolation_solver_converter(dimensions)) {
    if (length(odeinfo$obsFuncs) == 0) return(NULL)

    obs_params <- odeinfo$obsParams
    if (is.null(obs_params)) obs_params <- list()
    obs_params <- as.list(obs_params)
    effective_parameters <- .merge_ode_parameters(model$parameters, parameters)
    for (name in .interpolation_parameter_names(effective_parameters)) {
        obs_params[[name]] <- .interpolation_values(
            solver_profile(effective_parameters[[name]]), solver_time
        )
    }
    obs_names <- names(odeinfo$obsFuncs)
    observables <- lapply(odeinfo$obsFuncs, function(fun) {
        rep_len(fun(solver_time, solver_output, obs_params), length(time))
    })

    obs_units <- odeinfo$observableUnitValues
    if (is.null(obs_units)) {
        obs_units <- .simulation_observable_unit_values(model, parameters = parameters)
    }
    obs_export_units <- odeinfo$observableExportUnitValues
    obs_scales <- odeinfo$observableUnitScales
    for (obs_name in intersect(names(obs_units), names(observables))) {
        unit_value <- obs_units[[obs_name]]
        if (inherits(unit_value, "units")) {
            obs_scale <- obs_scales[[obs_name]]
            if (!is.null(obs_scale)) {
                observables[[obs_name]] <- units::set_units(
                    observables[[obs_name]] * obs_scale,
                    .unit_label(unit_value),
                    mode = "standard"
                )
            } else {
                export_unit_value <- obs_export_units[[obs_name]]
                if (is.null(export_unit_value)) {
                    export_unit_value <- do.call(.to_dimensions, c(list(unit_value), dimensions))
                }
                value_with_export_units <- units::set_units(
                    observables[[obs_name]],
                    .unit_label(export_unit_value),
                    mode = "standard"
                )
                observables[[obs_name]] <- units::set_units(
                    value_with_export_units,
                    .unit_label(unit_value),
                    mode = "standard"
                )
            }
        }
    }

    observables
}

.simulation_observable_unit_values <- function(model, parameters = model$parameters) {
    if (inherits(model, "compphysiol_ode_model") ||
        inherits(model, "compphysiol_stochastic_model") ||
        inherits(model, "compphysiol_analytical_model")) {
        return(.ode_model_observable_unit_values(model, parameters))
    }
    if (length(model$observables) == 0) return(list())

    unit_env <- .simulation_unit_env(model)
    lapply(model$observables, function(obs_expr) {
        .dsl_eval(obs_expr, envir = unit_env)
    })
}

.simulation_unit_env <- function(model) {
    model <- model |> wire() |> make_depot()
    evaluation_parameters <- .parameter_representative_values(model$parameters)
    inits <- initials(model) |>
        .evaluate_initials(evaluation_parameters, allow_unresolved = TRUE)
    values <- c(unclass(inits), unclass(evaluation_parameters))
    env <- list2env(values)

    if (length(.time_dependent_equation_names(model$equations))) {
        assign("t", .equation_unit_time_value(model$parameters), envir = env)
    }

    .simulation_add_derived_states(env, model)
    .simulation_add_equations(env, model)
    .simulation_add_derived_states(env, model)

    env
}

.simulation_add_derived_states <- function(env, model) {
    volume_by_cmt <- setNames(model$compartments$volume, names(model$compartments))

    for (i in seq_along(model$molecules)) {
        molec <- model$molecules$name[[i]]
        cmt <- model$molecules$cmt[[i]]
        vol <- .simulation_eval_volume(volume_by_cmt[[cmt]], env)
        if (is.null(vol)) next

        amount_nm <- .dsl_make_state(molec, cmt, prefix = "a")
        conc_nm <- .dsl_make_state(molec, cmt, prefix = "c")

        if (exists(amount_nm, envir = env, inherits = FALSE) &&
            !exists(conc_nm, envir = env, inherits = FALSE)) {
            assign(
                conc_nm,
                get(amount_nm, envir = env, inherits = FALSE) / vol,
                envir = env
            )
        }

        if (exists(conc_nm, envir = env, inherits = FALSE) &&
            !exists(amount_nm, envir = env, inherits = FALSE)) {
            assign(
                amount_nm,
                get(conc_nm, envir = env, inherits = FALSE) * vol,
                envir = env
            )
        }
    }

    invisible(env)
}

.simulation_eval_volume <- function(vol, env) {
    if (is.null(vol)) return(NULL)
    if (length(vol) == 1 && is.atomic(vol) && is.na(vol)) return(NULL)

    tryCatch(
        .dsl_eval(.as_call(vol), envir = env),
        error = function(e) NULL
    )
}

.simulation_add_equations <- function(env, model) {
    pending_eq <- seq_along(model$equations)
    while (length(pending_eq) > 0) {
        resolved <- logical(length(pending_eq))
        varnames <- names(env)
        for (k in seq_along(pending_eq)) {
            i <- pending_eq[[k]]
            eq_expr <- model$equations[[i]]
            if (!all(.dsl_all_vars(eq_expr) %in% varnames)) next

            assign(names(model$equations)[[i]], .dsl_eval(eq_expr, envir = env), envir = env)
            .simulation_add_derived_states(env, model)
            resolved[[k]] <- TRUE
        }
        if (!any(resolved)) break
        pending_eq <- pending_eq[!resolved]
    }

    invisible(env)
}

.simulation_state_unit_values <- function(model, parameters = model$parameters) {
    if (inherits(model, "compphysiol_ode_model") ||
        inherits(model, "compphysiol_stochastic_model") ||
        inherits(model, "compphysiol_analytical_model")) {
        return(.ode_model_state_unit_values(model, parameters))
    }
    model <- model |> wire() |> make_depot()
    initials(model) |>
        .evaluate_initials(model$parameters, allow_unresolved = TRUE)
}

.simulation_dimension_values <- function(model, parameters = model$parameters) {
    if (inherits(model, "compphysiol_ode_model")) {
        return(.ode_model_dimension_values(model, parameters))
    }
    if (inherits(model, "compphysiol_analytical_model")) {
        return(.analytical_model_dimension_values(model, parameters))
    }
    if (inherits(model, "compphysiol_stochastic_model")) {
        return(.stochastic_model_dimension_values(model, parameters))
    }
    model <- model |> wire() |> make_depot()
    inits <- initials(model) |>
        .evaluate_initials(model$parameters, allow_unresolved = TRUE)
    c(
        inits,
        as.list(model$compartments$volume),
        .parameter_dimension_values(model$parameters),
        as.list(model$doses$time),
        as.list(model$doses$amount),
        as.list(model$doses$rate),
        as.list(model$doses$duration)
    )
}

.simulation_parameters_object <- function(parameters) {
    if (inherits(parameters, "compphysiol_parameters")) {
        return(parameters)
    }
    if (!is.list(parameters)) {
        stop("Argument 'parameters' must be a named list or parameters object.", call. = FALSE)
    }
    .new_parameters(parameters)
}

.simulation_model_with_parameters <- function(model, parameters) {
    if (length(parameters) == 0) return(model)
    if (is.null(names(parameters)) || any(names(parameters) == "")) {
        stop("Argument 'parameters' must be named.", call. = FALSE)
    }

    for (nm in names(parameters)) {
        if (nm %in% names(model$parameters)) {
            model$parameters[nm] <- parameters[nm]
        } else {
            model$parameters <- c(model$parameters, parameters[nm])
        }
    }

    model
}

.simulation_solver_parameters <- function(parameters, dimensions) {
    if (inherits(parameters, "compphysiol_parameters")) {
        parameters <- unclass(parameters)
    }
    if (!is.list(parameters)) {
        stop("Argument 'parameters' must be a named list or parameters object.", call. = FALSE)
    }

    parameters <- parameters[!vapply(parameters, .is_interpolation, logical(1))]

    lapply(parameters, function(x) {
        if (inherits(x, "units")) {
            x <- do.call(.to_dimensions, c(list(x), dimensions))
            units::set_units(x, NULL)
        } else {
            x
        }
    })
}

.stochastic_simulation_nsim <- function(nsim) {
    if (is.null(nsim)) return(1L)
    if (is.numeric(nsim) && length(nsim) == 1L && is.finite(nsim) && nsim >= 1 && nsim == round(nsim)) {
        return(as.integer(nsim))
    }

    stop("Argument 'nsim' must be a positive integer scalar for SSA simulation.", call. = FALSE)
}

.simulation_include_event_times <- function(include_event_times) {
    if (is.logical(include_event_times) && length(include_event_times) == 1L && !is.na(include_event_times)) {
        return(include_event_times)
    }

    stop("Argument 'include_event_times' must be a logical scalar.", call. = FALSE)
}

.stochastic_simulation_max_events <- function(max_events) {
    if (identical(max_events, Inf)) return(max_events)
    if (is.numeric(max_events) &&
        length(max_events) == 1L &&
        is.finite(max_events) &&
        max_events >= 0 &&
        max_events == round(max_events)) {
        return(as.numeric(max_events))
    }

    stop("Argument 'max_events' must be a non-negative integer scalar or Inf.", call. = FALSE)
}

.hybrid_simulation_partition <- function(partition, n_reactions, simulation_type, dimensions) {
    if (!identical(simulation_type, "hybrid")) return(NULL)

    if (is.null(partition)) {
        stop("Argument 'partition' is required for hybrid simulation.", call. = FALSE)
    }
    if (inherits(partition, "units")) {
        if (is.null(dimensions$time)) {
            stop(
                "Unit-bearing hybrid partition thresholds require unit-aware simulation time or model time units.",
                call. = FALSE
            )
        }
        if (!.hybrid_partition_is_inverse_time(partition)) {
            stop("Unit-bearing hybrid partition thresholds must be convertible to inverse time.", call. = FALSE)
        }
        partition <- do.call(.to_dimensions, c(list(partition), dimensions))
        partition <- units::set_units(partition, NULL)
    }
    if (is.numeric(partition) && length(partition) == 1L && is.finite(partition) && partition >= 0) {
        return(unname(partition))
    }
    if (is.logical(partition) && length(partition) == n_reactions && !anyNA(partition)) {
        return(partition)
    }

    stop(
        "Argument 'partition' must be a non-negative numeric scalar or a logical vector with one value per reaction.",
        call. = FALSE
    )
}

.stochastic_model_initial_counts <- function(model, parameters, storage_mode = "integer") {
    initials <- .evaluate_initials(
        setNames(model$initials, model$states$dsl_name),
        parameters,
        allow_unresolved = FALSE
    )
    .stochastic_model_check_initials(initials, allow_unresolved = FALSE)
    initials <- lapply(initials, .stochastic_model_normalize_count_initial)
    counts <- unlist(initials)
    if (identical(storage_mode, "integer") && any(counts > .Machine$integer.max)) {
        state_name <- names(counts)[[which(counts > .Machine$integer.max)[[1L]]]]
        stop(
            "Initial value for stochastic state '",
            state_name,
            "' exceeds the maximum supported integer count for SSA simulation.",
            call. = FALSE
        )
    }
    counts <- unname(counts)
    storage.mode(counts) <- storage_mode
    counts
}

.ssa_simulate <- function(
    stoichiometry,
    propensity_function,
    time,
    y0,
    parameters,
    include_event_times = FALSE,
    max_events = Inf
) {
    if (length(time) == 0) {
        return(matrix(NA_real_, nrow = 0L, ncol = length(y0) + 1L))
    }

    t <- time[[1]]
    y <- as.numeric(y0)
    event_count <- 0
    rows <- list(c(t, y))

    for (i in seq_along(time)[-1L]) {
        target_time <- time[[i]]

        while (t < target_time) {
            a <- propensity_function(y, parameters)
            if (length(a) == 0 || sum(a) <= 0) break

            a0 <- sum(a)
            tau <- stats::rexp(1, rate = a0)
            if ((t + tau) <= target_time) {
                event_count <- event_count + 1
                .stochastic_simulation_check_max_events(event_count, max_events)
                j <- sample(seq_along(a), size = 1, prob = a / a0)
                y <- y + stoichiometry[, j]
                t <- t + tau
                if (include_event_times) rows[[length(rows) + 1L]] <- c(t, y)
            } else {
                break
            }
        }

        rows[[length(rows) + 1L]] <- c(target_time, y)
    }

    do.call(rbind, rows)
}

.hybrid_simulate <- function(
    stoichiometry,
    propensity_function,
    time,
    y0,
    parameters,
    partition,
    input_states,
    input_stoich,
    include_event_times = FALSE,
    max_events = Inf,
    ...
) {
    if (length(time) == 0) {
        return(matrix(NA_real_, nrow = 0L, ncol = length(y0) + 1L))
    }

    nx <- length(y0)
    t <- time[[1]]
    tf <- time[[length(time)]]
    y <- as.numeric(y0)
    event_count <- 0
    rows <- list(c(t, y))

    get_partitioning <- .hybrid_partition_function(partition, propensity_function, parameters)
    feasibility <- .hybrid_stochastic_event_feasibility(input_states, input_stoich, ncol(stoichiometry))
    is_stochastic_reaction <- get_partitioning(y)

    solver_args <- list(...)
    solver_args$method <- solver_args$method %||% "lsodar"

    while (t < tf) {
        xi <- stats::rexp(1, rate = 1)

        ode_function <- function(t, Y, parms) {
            current_y <- .hybrid_clamp_state(Y[seq_len(nx)])
            a <- propensity_function(current_y, parms)
            a[a < 0] <- 0

            stochastic_propensity <- .hybrid_stochastic_event_propensities(
                a,
                current_y,
                feasibility
            )
            stochastic_hazard <- sum(stochastic_propensity[is_stochastic_reaction])
            deterministic_propensity <- a * !is_stochastic_reaction
            dydt <- as.vector(stoichiometry %*% deterministic_propensity)

            list(c(dydt, stochastic_hazard))
        }
        root_function <- function(t, Y, parms) {
            Y[[nx + 1L]] - xi
        }

        integration_times <- c(t, time[time > t])
        solver_args$y <- c(y, stochastic_hazard = 0)
        solver_args$times <- integration_times
        solver_args$func <- ode_function
        solver_args$parms <- parameters
        solver_args$rootfunc <- root_function

        out <- do.call(deSolve::ode, solver_args)
        if (nrow(out) > 1L) {
            for (i in seq.int(2L, nrow(out))) {
                out_time <- out[i, "time"]
                out_y <- .hybrid_clamp_state(unname(out[i, 1L + seq_len(nx)]))
                if (include_event_times || out_time %in% time) {
                    rows[[length(rows) + 1L]] <- c(out_time, out_y)
                }
            }
        }

        t <- out[nrow(out), "time"]
        y <- .hybrid_clamp_state(unname(out[nrow(out), 1L + seq_len(nx)]))
        root_reached <- isTRUE(attr(out, "iroot") == 1) && t < tf
        if (!root_reached) break

        a <- propensity_function(y, parameters)
        a[a < 0] <- 0
        a <- .hybrid_stochastic_event_propensities(a, y, feasibility)
        a[!is_stochastic_reaction] <- 0
        a0 <- sum(a)
        if (a0 <= 0) {
            is_stochastic_reaction <- get_partitioning(y)
            next
        }

        j <- sample(seq_along(a), size = 1, prob = a / a0)
        event_count <- event_count + 1
        .stochastic_simulation_check_max_events(event_count, max_events)
        y <- .hybrid_clamp_state(y + stoichiometry[, j])
        if (include_event_times) rows[[length(rows) + 1L]] <- c(t, y)
        is_stochastic_reaction <- get_partitioning(y)
    }

    do.call(rbind, rows)
}

.hybrid_stochastic_event_feasibility <- function(input_states, input_stoich, n_reactions) {
    input_lengths <- lengths(input_states)
    constrained <- input_lengths > 0L
    if (!any(constrained)) {
        return(list(n_reactions = n_reactions, reaction = integer(0), state = integer(0), stoich = numeric(0)))
    }

    list(
        n_reactions = n_reactions,
        reaction = rep(seq_along(input_states), input_lengths),
        state = unlist(input_states, use.names = FALSE),
        stoich = unlist(input_stoich, use.names = FALSE)
    )
}

.hybrid_stochastic_event_propensities <- function(propensities, y, feasibility) {
    if (length(feasibility$reaction) == 0L) return(propensities)

    met <- y[feasibility$state] >= feasibility$stoich
    met_by_reaction <- tabulate(feasibility$reaction[met], nbins = feasibility$n_reactions)
    required_by_reaction <- tabulate(feasibility$reaction, nbins = feasibility$n_reactions)
    infeasible <- met_by_reaction < required_by_reaction
    propensities[infeasible] <- 0

    propensities
}

.stochastic_simulation_check_max_events <- function(event_count, max_events) {
    if (event_count <= max_events) return(invisible(NULL))

    stop(
        "Stochastic simulation exceeded 'max_events' (",
        max_events,
        ") before reaching the final simulation time.",
        call. = FALSE
    )
}

.hybrid_partition_function <- function(partition, propensity_function, parameters) {
    if (is.numeric(partition)) {
        threshold <- partition
        return(function(y) propensity_function(y, parameters) < threshold)
    }

    force(partition)
    function(y) partition
}

.hybrid_partition_is_inverse_time <- function(partition) {
    partition <- .expand_registered_model_units(partition)
    unit_obj <- units(.convert_to_si_base_without_custom(partition))
    numerator <- setdiff(unit_obj$numerator, "1")
    denominator <- setdiff(unit_obj$denominator, "1")

    length(numerator) == 0L && identical(denominator, "s")
}

.hybrid_clamp_state <- function(y, negative_tolerance = sqrt(.Machine$double.eps), zero_tolerance = .Machine$double.eps) {
    y[abs(y) < zero_tolerance] <- 0
    y[y < 0 & y > -negative_tolerance] <- 0
    y
}

.ssa_falling <- function(x, n) {
    n <- as.integer(n)
    if (n <= 0L) return(1)
    if (x < n) return(0)
    prod(seq(from = x - n + 1, to = x))
}

.stochastic_model_propensity_function <- function(model, parameters, dimensions, validator = ".ssa_validate_propensities") {
    param_values <- .to_dimensions_vec(parameters, dimensions)
    free_params <- new.env(parent = emptyenv())
    free_params$list <- character()
    eq_names <- names(model$equations)

    subst <- function(expr) {
        .ode_model_substitute_parameters(expr, eq_names, param_values, free_params, dimensions)
    }

    lines <- "function(y, params) {"
    for (i in seq_along(model$equations)) {
        lines <- c(lines, paste0("    ", names(model$equations)[[i]], " <- ", deparse1(subst(model$equations[[i]]))))
        if (i == length(model$equations)) lines <- c(lines, "")
    }
    lines <- c(lines, paste0("    prop <- numeric(", length(model$propensities), ")"))
    for (i in seq_along(model$propensities)) {
        lines <- c(lines, paste0("    prop[", i, "] <- ", deparse1(subst(model$propensities[[i]]))))
    }
    lines <- c(lines, paste0("    ", validator, "(prop)"), "}")

    eval(parse(text = paste(lines, collapse = "\n")))
}

.hybrid_validate_propensities <- function(prop) {
    if (!is.numeric(prop) || anyNA(prop) || any(!is.finite(prop))) {
        stop("Hybrid propensity evaluated to a missing, non-finite, or non-numeric value.", call. = FALSE)
    }
    unname(prop)
}

.ssa_validate_propensities <- function(prop) {
    if (!is.numeric(prop) || anyNA(prop) || any(!is.finite(prop))) {
        stop("SSA propensity evaluated to a missing, non-finite, or non-numeric value.", call. = FALSE)
    }
    if (any(prop < 0)) {
        stop("SSA propensity evaluated to a negative value.", call. = FALSE)
    }
    unname(prop)
}

.stochastic_simulation_observables <- function(states, solver_time, model, dimensions, parameters) {
    if (length(model$observables) == 0) return(NULL)

    solver_output <- cbind(
        time = solver_time,
        as.matrix(states[, model$states$output_name, drop = FALSE])
    )
    storage.mode(solver_output) <- "numeric"

    output_state_names <- model$states$output_name
    param_values <- .to_dimensions_vec(parameters, dimensions)
    free_params <- new.env(parent = emptyenv())
    free_params$list <- character()
    eq_names <- names(model$equations)

    obs_funcs <- lapply(model$observables, function(obs) {
        expr <- .ode_model_substitute_parameters(obs, eq_names, param_values, free_params, dimensions)
        expr <- .ode_model_observable_backend_expr(expr, output_state_names)
        eval(parse(text = paste0("function(t,y,params) unname(", deparse1(expr), ")")))
    })
    names(obs_funcs) <- names(model$observables)

    odeinfo <- list(
        obsFuncs = obs_funcs,
        stateNames = output_state_names,
        dslStateNames = model$states$dsl_name
    )
    .simulation_observables(
        solver_output,
        states$time,
        model,
        odeinfo,
        solver_time,
        dimensions,
        parameters = parameters
    )
}

.stochastic_simulation_bind_observables <- function(observables) {
    observables <- Filter(Negate(is.null), observables)
    if (length(observables) == 0) return(NULL)

    out <- do.call(rbind, observables)
    rownames(out) <- NULL
    out
}

.stochastic_model_dimension_values <- function(model, parameters) {
    y0 <- tryCatch(
        .ode_model_state_unit_values(model, parameters, allow_unresolved = TRUE),
        error = function(e) list()
    )
    propensities <- tryCatch(
        .stochastic_raw_propensity_values(model, y0, parameters),
        error = function(e) list()
    )

    c(y0, unclass(parameters), propensities)
}

.stochastic_raw_propensity_values <- function(model, y0, parameters) {
    if (length(y0) != nrow(model$states)) return(list())
    if (any(vapply(y0, .initial_is_expr, logical(1)))) return(list())

    env <- list2env(unclass(parameters), parent = baseenv())
    env$y <- unname(unlist(y0))
    env$.ssa_falling <- .ssa_falling
    .ode_model_add_equations(model, env, y0)

    lapply(model$propensities, function(expr) eval(expr, envir = env))
}

.infer_dimensions_from_unit <- function(x, dimensions) {
    if (!inherits(x, "units")) return(dimensions)

    x <- .expand_registered_model_units(x)
    x_base <- .convert_to_si_base_without_custom(x)
    unit_obj <- units(x_base)
    si_units <- c("m", "kg", "s", "mol", "A", "K", "cd")
    dimension_names <- c("length", "mass", "time", "amount", "current", "temperature", "intensity")
    original_unit <- units(x)

    for (i in seq_along(si_units)) {
        if (!is.null(dimensions[[dimension_names[[i]]]])) next

        in_base <- si_units[[i]] %in% c(unit_obj$numerator, unit_obj$denominator)
        if (!in_base) next

        original_matches <- c(original_unit$numerator, original_unit$denominator)
        original_matches <- original_matches[
            vapply(original_matches, function(u) units::ud_are_convertible(u, si_units[[i]]), logical(1))
        ]
        if (length(original_matches) > 0) {
            dimensions[[dimension_names[[i]]]] <- original_matches[[1]]
        }
    }

    dimensions
}

.unit_label <- function(x) {
    as.character(units(x))
}

.has_time_dimension <- function(x) {
    if (!inherits(x, "units")) return(FALSE)
    x <- .expand_registered_model_units(x)
    unit_obj <- units(.convert_to_si_base_without_custom(x))
    "s" %in% c(unit_obj$numerator, unit_obj$denominator)
}
