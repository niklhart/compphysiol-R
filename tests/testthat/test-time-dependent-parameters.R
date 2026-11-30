test_that("interpolate validates and sorts schedules", {
    profile <- interpolate(time = c(2, 0, 1), value = c(4, 1, 2))
    expect_equal(profile$time, 0:2)
    expect_equal(profile$value, c(1, 2, 4))
    expect_identical(profile$method, "linear")

    expect_error(interpolate(numeric(), numeric()), "nonempty numeric vector")
    expect_error(interpolate(c(0, 0), c(1, 2)), "must be unique")
    expect_error(interpolate(0:1, 1), "same length")
    expect_error(interpolate(c(0, Inf), 1:2), "only finite")
    expect_error(interpolate(0:1, c(1, NA)), "only finite")
    expect_error(interpolate(0:1, 1:2, "constant"), "arg")
    expect_error(interpolate(0:1, 1:2, "spline"), "arg")
})

test_that("interpolation methods use agreed boundary behavior", {
    linear <- interpolate(0:2, c(1, 2, 4), method = "linear")
    locf <- interpolate(0:2, c(1, 2, 4), method = "locf")

    expect_equal(compphysiol:::.interpolation_value(linear, 0.5), 1.5)
    expect_equal(compphysiol:::.interpolation_value(linear, 3), 4)
    expect_equal(compphysiol:::.interpolation_value(locf, 0.5), 1)
    expect_equal(compphysiol:::.interpolation_value(locf, 1), 2)
    expect_equal(compphysiol:::.interpolation_value(locf, 3), 4)
    expect_error(
        compphysiol:::.interpolation_value(linear, -1),
        "before its first scheduled time"
    )
})

.time_parameter_model <- function(profile, initial = 10) {
    compartment_model() |>
        add_compartment(name = "central") |>
        add_molecule(name = "drug", cmt = "central", initial = initial, type = "amount") |>
        add_transport(from = "central", to = "", molec = "drug", const = "k") |>
        add_observable(amount = a[drug, central]) |>
        add_parameter(k = profile)
}

test_that("linear time-dependent parameters work in ODE backends", {
    model <- .time_parameter_model(interpolate(0:2, c(1, 2, 4)))
    time <- seq(0, 3, by = 0.5)
    integrated_rate <- ifelse(
        time <= 1,
        time + time^2 / 2,
        ifelse(
            time <= 2,
            1.5 + 2 * (time - 1) + (time - 1)^2,
            4.5 + 4 * (time - 2)
        )
    )
    expected <- 10 * exp(-integrated_rate)

    interpreted <- simulate(model, time = time, engine = deSolve_engine())
    expect_equal(interpreted$observables$value, expected, tolerance = 1e-6)

    compiled <- simulate(to_compiled_ode_model(model), time = time)
    expect_equal(compiled$observables$value, expected, tolerance = 1e-6)

    if (compiled_backend_available("rxode2")) {
        rxode <- simulate(model, time = time, engine = rxode2_engine())
        expect_equal(rxode$observables$value, expected, tolerance = 1e-5)
    }
})

test_that("a time-dependent parameter can override a scalar or free parameter", {
    base <- .time_parameter_model(1)
    ode <- to_ode_model(base)
    profile <- parameters(k = interpolate(0:1, c(1, 2)))
    expected <- 10 * exp(-c(0, 1.5, 3.5))

    interpreted <- simulate(ode, time = 0:2, parameters = profile)
    expect_equal(interpreted$observables$value, expected, tolerance = 1e-6)

    if (compiled_backend_available("rxode2")) {
        rxode <- simulate(ode, time = 0:2, parameters = profile, engine = rxode2_engine())
        expect_equal(rxode$observables$value, expected, tolerance = 1e-5)
    }
})

test_that("a scalar parameter can override a time-dependent default", {
    ode <- to_ode_model(.time_parameter_model(interpolate(0:1, c(1, 2))))
    expected <- 10 * exp(-2 * (0:2))
    interpreted <- simulate(ode, time = 0:2, parameters = parameters(k = 2))
    expect_equal(interpreted$observables$value, expected, tolerance = 1e-6)

    if (compiled_backend_available("rxode2")) {
        rxode <- simulate(
            ode, time = 0:2, parameters = parameters(k = 2), engine = rxode2_engine()
        )
        expect_equal(rxode$observables$value, expected, tolerance = 1e-5)
    }
})

test_that("LOCF time-dependent parameters carry observations forward", {
    model <- .time_parameter_model(
        interpolate(0:2, c(1, 2, 4), method = "locf")
    )
    time <- c(0, 0.5, 1, 1.5, 2, 2.5, 3)
    integrated_rate <- c(0, 0.5, 1, 2, 3, 5, 7)
    result <- simulate(model, time = time)
    expect_equal(result$observables$value, 10 * exp(-integrated_rate), tolerance = 1e-5)
    compiled <- simulate(to_compiled_ode_model(model), time = time)
    expect_equal(compiled$observables$value, 10 * exp(-integrated_rate), tolerance = 1e-5)
})

test_that("time-dependent parameters cannot be evaluated before their schedule", {
    model <- .time_parameter_model(interpolate(1:2, c(1, 2)))
    expect_error(
        simulate(model, time = 0:2),
        "parameter 'k' at the simulation start",
        fixed = TRUE
    )
    expect_silent(simulate(model, time = 1:3))
})

test_that("time-dependent parameters retain time and value units", {
    skip_if_not_installed("units")
    profile <- interpolate(
        units::set_units(0:2, "h"),
        units::set_units(c(1, 2, 4), "1/h")
    )
    model <- .time_parameter_model(profile, initial = units::set_units(10, "mg"))
    result <- simulate(model, time = units::set_units(0:2, "h"))

    expect_true(inherits(result$observables$value, "units"))
    expect_equal(units::deparse_unit(result$observables$value), "mg")
    expect_error(
        simulate(model, time = units::set_units(0:2, "s")),
        NA
    )
    expect_error(simulate(model, time = 0:2), "must both be unit-free")
})

test_that("analytical and stochastic models reject time-dependent parameters", {
    process <- to_process_model(.time_parameter_model(interpolate(0:1, 1:2)))
    expect_error(to_analytical_model(process), "time-dependent parameter(s): k", fixed = TRUE)
    expect_error(to_stochastic_model(process), "time-dependent parameter(s): k", fixed = TRUE)
})

test_that("compiled backends reuse one model for experiment-specific profiles", {
    model <- .time_parameter_model(interpolate(0:1, c(1, 1)))
    design <- c(
        first = experiment(
            parameters = parameters(k = interpolate(0:1, c(1, 2))),
            observations = observation_schedule(0:2, "amount")
        ),
        second = experiment(
            parameters = parameters(k = interpolate(c(0, 2), c(2, 4))),
            observations = observation_schedule(0:2, "amount")
        )
    )

    compiled <- to_compiled_ode_model(model)
    deSolve_result <- simulate(compiled, experiment = design)
    expect_equal(
        deSolve_result$observables$value,
        c(10, 10 * exp(-1.5), 10 * exp(-3.5),
          10, 10 * exp(-2.5), 10 * exp(-6)),
        tolerance = 1e-5
    )
    artifact <- compphysiol:::.compiled_ode_model_cached_artifact(compiled)
    expect_identical(artifact$dynamicParameterMethods, c(k = "linear"))
    expect_match(paste(readLines(artifact$source), collapse = "\n"), "initforc", fixed = TRUE)

    if (compiled_backend_available("rxode2")) {
        executable <- to_rxode2_model(model)
        rxode_result <- simulate(executable, experiment = design)
        expect_equal(
            rxode_result$observables$value,
            deSolve_result$observables$value,
            tolerance = 1e-5
        )
        artifact <- get("artifact", envir = executable$cache)
        expect_match(artifact$source, "linear\\(cp_par_k\\)")
    }
})

test_that("compiled backend interpolation contracts are validated", {
    mixed_parameters <- compartment_model() |>
        add_compartment(name = "central") |>
        add_molecule(name = "drug", cmt = "central", initial = 10, type = "amount") |>
        add_transport(from = "central", to = "", molec = "drug", rate = "(k1 + k2) * a[drug, central]") |>
        add_observable(amount = a[drug, central]) |>
        add_parameter(k1 = interpolate(0:1, 1:2, method = "linear")) |>
        add_parameter(k2 = interpolate(0:1, 1:2, method = "locf"))
    design <- experiment(observations = observation_schedule(0:1, "amount"))
    expect_error(
        simulate(to_compiled_ode_model(mixed_parameters), experiment = design),
        "deSolve requires all time-dependent parameters"
    )

    conflicting <- c(
        a = experiment(
            parameters = parameters(k = interpolate(0:1, 1:2, method = "linear")),
            observations = observation_schedule(0:1, "amount")
        ),
        b = experiment(
            parameters = parameters(k = interpolate(0:1, 1:2, method = "locf")),
            observations = observation_schedule(0:1, "amount")
        )
    )
    expect_error(
        simulate(.time_parameter_model(1), experiment = conflicting,
                 engine = rxode2_engine()),
        "must use one interpolation method"
    )
})

test_that("interpolate accepts unit shorthand for time and value", {
    shorthand <- interpolate(time = c(0, 24) [h], value = c(70, 72) [kg])
    explicit <- interpolate(
        time = units::set_units(c(0, 24), "h"),
        value = units::set_units(c(70, 72), "kg")
    )
    expect_equal(shorthand, explicit)
})

test_that("vectorized interpolation evaluates linear profiles at, between and after knots", {
    profile <- interpolate(c(0, 2, 4), c(1, 5, 3))
    time <- c(0, 1, 2, 3, 4, 5, 100)
    expect_identical(
        .interpolation_values(profile, time),
        c(1, 3, 5, 4, 3, 3, 3)
    )
    expect_identical(.interpolation_values(profile, numeric()), numeric())
})

test_that("vectorized interpolation evaluates locf and single-knot profiles", {
    locf <- interpolate(c(0, 2, 4), c(1, 5, 3), method = "locf")
    expect_identical(
        .interpolation_values(locf, c(0, 1.9, 2, 3, 4, 10)),
        c(1, 1, 5, 5, 3, 3)
    )
    single <- interpolate(1, 7)
    expect_identical(.interpolation_values(single, c(1, 2, 50)), c(7, 7, 7))
})

test_that("vectorized interpolation rejects times before the first knot", {
    profile <- interpolate(c(1, 2), c(1, 2))
    expect_error(
        .interpolation_values(profile, c(1, 0.5, 2)),
        "before its first scheduled time"
    )
    expect_error(
        .interpolation_value(profile, 0),
        "before its first scheduled time"
    )
})

test_that("vectorized interpolation matches scalar evaluation", {
    set.seed(42)
    for (method in c("linear", "locf")) {
        for (n in c(1, 2, 9)) {
            knots <- sort(runif(n, 0, 10))
            profile <- interpolate(knots, rnorm(n), method = method)
            time <- c(knots, runif(50, knots[[1]], 15))
            expect_identical(
                .interpolation_values(profile, time),
                vapply(time, function(t) .interpolation_value(profile, t), numeric(1))
            )
        }
    }
    # unit-aware profiles keep converting the evaluation time
    bw <- interpolate(c(0, 1) [d], c(70, 72) [kg])
    expect_equal(
        .interpolation_values(bw, units::set_units(c(0, 12, 48), "h")),
        units::set_units(c(70, 71, 72), "kg")
    )
})

test_that("solver profile converter converts to solver units once per profile", {
    dimensions <- list(time = "h", mass = "g")
    convert <- .interpolation_solver_converter(dimensions)
    bw <- interpolate(c(0, 1) [d], c(70, 72) [kg])
    solver <- convert(bw)
    expect_identical(solver$time, c(0, 24))
    expect_identical(solver$value, c(70000, 72000))
    expect_identical(solver$method, "linear")
    expect_s3_class(solver, "compphysiol_interpolation")
    expect_identical(convert(bw), solver)
    other <- interpolate(c(0, 1) [d], c(60, 62) [kg], method = "locf")
    expect_identical(convert(other)$value, c(60000, 62000))
    expect_identical(convert(other)$method, "locf")
})

test_that("internal mixed_units builder is identical to units::mixed_units", {
    value <- c(1.5, 2, 3, -4)
    labels <- c("ug/L", "1", "ug/L", "mg/kg/h")
    expect_identical(.mixed_units(value, labels), units::mixed_units(value, labels))
    named <- setNames(value, letters[1:4])
    expect_identical(.mixed_units(named, labels), units::mixed_units(named, labels))
})
