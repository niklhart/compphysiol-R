output_test_model <- function() {
    compartment_model() |>
        add_compartment(name = "Central", volume = 10 [L]) |>
        add_molecule(name = "drug", cmt = "Central", initial = 100 [mg], type = "amount") |>
        add_transport(from = "Central", to = "", const = "k") |>
        add_parameter(k = 0.2 [1/h]) |>
        add_observable(A = a[drug, Central], C = c[drug, Central])
}

test_that("direct simulation returns long observables and rectangular states", {
    m <- output_test_model()
    out <- simulate(m, time = c(0, 1, 2) [h])
    expect_s3_class(out, "compphysiol_simulation_result")
    expect_s3_class(out$observables, "compphysiol_observation_data")
    expect_s3_class(out$observables, "compphysiol_observation_schedule")
    expect_named(out$observables, c("time", "observable", "value"))
    expect_equal(nrow(out$observables), 6L)
    expect_s3_class(out$observables$value, "mixed_units")
    expect_equal(nrow(out$states), 3L)
    wide <- as_observables_wide(out)
    expect_equal(wide$A, out$states$a_drug_Central)
    expect_equal(wide$C, wide$A / with_units(10 [L]))
    expect_identical(as_observables_long(out), out$observables)
    m$observables <- observables(A = a[drug, Central], B = a[drug, Central] * 2)
    same <- simulate(m, time = c(0, 1) [h])
    expect_s3_class(same$observables$value, "units")
})

test_that("experiments preserve sparse schedule order and parameter overrides", {
    e <- experiment(parameters = parameters(k = 0.1 [1/h]), observations = observation_schedule(
        time = c(120, 60, 120) [min], observable = c("C", "A", "C")))
    out <- simulate(output_test_model(), experiment = e)
    expect_identical(out$observables$time, .experiment_entry(e)$observations$time)
    expect_identical(out$observables$observable, .experiment_entry(e)$observations$observable)
    expect_equal(as.numeric(out$observables$value[[1]]), 10 * exp(-0.2), tolerance = 1e-6)
    expect_equal(as.numeric(out$states$time), c(0, 60, 120))
    expect_error(as_observables_wide(out), "duplicate")
    e <- experiment(parameters = parameters(k = 0.1 [1/h]),
                    observations = .experiment_entry(e)$observations[1:2, ])
    wide <- as_observables_wide(simulate(output_test_model(), experiment = e))
    expect_true(is.na(wide$A[1]))
    expect_true(is.na(wide$C[2]))
    expect_s3_class(wide$A, "units")
    expect_s3_class(wide$C, "units")
})

test_that("simulation predictions plug into another experiment as observation data", {
    design <- experiment(observations = observation_schedule(c(0, 1, 2) [h], "C"))
    predictions <- simulate(output_test_model(), experiment = design)$observables
    calibration <- experiment(observations = predictions)

    expect_s3_class(predictions, "compphysiol_observation_data")
    expect_s3_class(predictions, "compphysiol_observation_schedule")
    expect_identical(.experiment_entry(calibration)$observations, predictions)
    expect_equal(
        simulate(output_test_model(), experiment = calibration)$observables,
        predictions
    )
})

test_that("experiment collections bind results with identifiers", {
    m <- output_test_model() |> add_dosing(time = 0 [h], amount = 999 [mg])
    schedule <- observation_schedule(c(0, 1) [h], "A")
    a <- experiment(observations = schedule, dosing = dosing())
    b <- experiment(observations = schedule, dosing = dosing(time = 0 [h], amount = 10 [mg]))
    out <- simulate(m, experiment = c(control = a, treated = b))
    expect_s3_class(out, "compphysiol_simulation_result")
    expect_named(out, c("states", "observables"))
    expect_named(out$states, c("experiment", "time", "a_drug_Central"))
    expect_named(out$observables, c("experiment", "time", "observable", "value"))
    expect_identical(levels(out$states$experiment), c("control", "treated"))
    expect_identical(levels(out$observables$experiment), c("control", "treated"))
    expect_equal(as.numeric(out$observables$value[out$observables$experiment == "control"][[1]]), 100)
    expect_equal(as.numeric(out$observables$value[out$observables$experiment == "treated"][[1]]), 110)
    wide <- as_observables_wide(out)
    expect_named(wide, c("experiment", "time", "A"))
    expect_equal(nrow(wide), 4L)
    expect_error(simulate(m, experiment = a, time = 0:1), "cannot.*time")
    expect_error(simulate(m, experiment = a, parameters = list()), "cannot.*parameters")
    expect_error(simulate(m, experiment = experiment()), "observations")
    a <- experiment(observations = observation_schedule(
        .experiment_entry(a)$observations$time, "unknown"
    ))
    expect_error(simulate(m, experiment = a), "Unknown observable")
})

test_that("ODE and compiled experiment simulation reuse the sparse contract", {
    m <- output_test_model()
    e <- experiment(observations = observation_schedule(c(0, 1) [h], "A"),
                    dosing = dosing(time = 0 [h], amount = 10 [mg]))
    expected <- simulate(m, experiment = e)
    for (obj in list(to_ode_model(m), to_compiled_ode_model(m))) {
        actual <- simulate(obj, experiment = e)
        expect_equal(actual$observables, expected$observables, tolerance = 1e-6)
        entry <- .experiment_entry(e)
        e2 <- experiment(
            parameters = entry$parameters, dosing = dosing(),
            observations = entry$observations, start = entry$start
        )
        expect_equal(as.numeric(simulate(obj, experiment = e2)$observables$value[1]), 100)
    }
})

test_that("wide helpers handle unit-free outputs and no observables", {
    m <- compartment_model() |> add_compartment(name = "Central", volume = NA_real_) |>
        add_molecule(name = "drug", initial = 1, type = "amount") |> add_observable(A = a[drug, Central])
    out <- simulate(m, time = 0:1)
    expect_type(out$observables$value, "double")
    expect_equal(subset(out$observables, observable == "A")$value, c(1, 1))
    m$observables <- observables()
    out <- simulate(m, time = 0:1)
    expect_null(out$observables)
    expect_equal(as_observables_wide(out)$time, out$states$time)
    expect_equal(nrow(as_observables_long(out)), 0L)
})

test_that("empty observable extraction retains collection identifiers", {
    m <- output_test_model()
    m$observables <- observables()
    individual <- simulate(m, time = c(0, 1) [h])
    designs <- c(first = experiment(), second = experiment())
    out <- .simulation_bind_experiment_results(
        list(individual, individual), designs
    )

    long <- as_observables_long(out)
    expect_named(long, c("experiment", "time", "observable", "value"))
    expect_identical(levels(long$experiment), c("first", "second"))
})

test_that("experiment collections prepare inactive infusion structures", {
    m <- output_test_model()
    schedule <- observation_schedule(c(0, 1, 2) [h], "A")
    a <- experiment(observations = schedule,
        dosing = dosing(time = 0 [h], amount = 10 [mg], duration = 1 [h], cmt = "Central"))
    b <- experiment(observations = schedule, dosing = dosing())
    out <- simulate(m, experiment = c(infusion = a, control = b))
    expect_true(any(grepl("Depot", names(out$states))))
    infusion <- out$observables[out$observables$experiment == "infusion", ]
    control <- out$observables[out$observables$experiment == "control", ]
    infusion$experiment <- NULL
    control$experiment <- NULL
    rownames(control) <- NULL
    expect_equal(.new_observation_data(control), simulate(m, experiment = b)$observables)
    expect_gt(as.numeric(infusion$value[2]), as.numeric(control$value[2]))
    compiled <- to_compiled_ode_model(m |> add_dosing(dose = .experiment_entry(a)$dosing))
    actual <- simulate(compiled, experiment = c(infusion = a, control = b))
    expect_equal(actual$observables, out$observables, tolerance = 1e-6)
    expect_error(simulate(to_compiled_ode_model(m), experiment = a), "absent")
})

test_that("collection simulation uses transient identifiers and reserves experiment", {
    m <- output_test_model()
    schedule <- observation_schedule(c(0, 1) [h], "A")
    out <- simulate(
        m,
        experiment = c(named = experiment(observations = schedule),
                                 experiment(observations = schedule))
    )
    expect_identical(levels(out$states$experiment), c("named", "2"))
    expect_identical(levels(out$observables$experiment), c("named", "2"))

    conflicting <- experiment(
        observations = observation_schedule(0 [h], "A", experiment = "source")
    )
    expect_error(
        simulate(m, experiment = c(conflicting, conflicting)),
        "experiment.*reserved|reserved.*experiment"
    )
})

test_that("compiled homogeneous preparation agrees with the fallback path", {
    m <- output_test_model()
    schedule <- observation_schedule(c(0, 1, 2) [h], c("A", "C", "A"))
    dose <- dosing(time = 0.5 [h], amount = 10 [mg])
    designs <- c(
        first = experiment(parameters = parameters(k = 0.2 [1/h]),
                           dosing = dose, observations = schedule),
        second = experiment(parameters = parameters(k = 0.1 [1/h]),
                            dosing = dose, observations = schedule)
    )
    fallback <- designs
    attr(fallback, "component_homogeneity")[] <- FALSE
    compiled <- to_compiled_ode_model(m |> add_dosing(dose = dose))
    simulate(compiled, experiment = designs[1])

    optimized <- simulate(compiled, experiment = designs)
    unoptimized <- simulate(compiled, experiment = fallback)

    expect_equal(optimized, unoptimized, tolerance = 1e-6)
})

test_that("simulation trusts constructed experiment objects", {
    m <- output_test_model()
    e <- experiment(observations = observation_schedule(c(0, 1) [h], "A"))
    x <- c(subject = e)

    expect_no_error(simulate(m, experiment = e))
    expect_no_error(simulate(m, experiment = x))
})

test_that("only scheduled observable-time pairs are evaluated", {
    m <- to_ode_model(output_test_model())
    e <- experiment(observations = observation_schedule(c(1, 1) [h], "A"))
    info <- .to_deSolve(m, dimensions = list(time = "h", mass = "mg"))
    calls <- 0L
    original <- info$obsFuncs$A
    info$obsFuncs$A <- function(t, y, params) {
        calls <<- calls + length(t)
        original(t, y, params)
    }
    info$obsFuncs$C <- function(...) stop("Unrequested observable was evaluated")
    attr(m, "observation_schedule") <- .experiment_entry(e)$observations
    out <- .simulation_solve_ode_model(m, info, with_units(c(0, 1) [h]),
        start = with_units(0 [h]), dimensions = list(time = "h", mass = "mg"), parameters = m$parameters)
    expect_equal(calls, 1L)
    expect_equal(nrow(out$observables), 2L)
})

test_that("observation plans group matching evaluation grids and preserve rows", {
    schedule <- observation_schedule(
        c(2, 1, 1, 2) [h], c("A", "A", "C", "C"),
        sample = c("a2", "a1", "c1", "c2")
    )
    plan <- .simulation_prepare_observation_plan(
        schedule, solver_time = 0:2, dimensions = list(time = "h")
    )

    expect_length(plan$evaluations, 1L)
    expect_identical(plan$evaluations[[1]]$observable_indices, 1:2)
    expect_identical(plan$evaluations[[1]]$solver_indices, 2:3)

    out <- simulate(output_test_model(), experiment = experiment(observations = schedule))
    expect_identical(out$observables$time, schedule$time)
    expect_identical(out$observables$observable, schedule$observable)
    expect_identical(out$observables$sample, schedule$sample)

    sparse <- observation_schedule(c(1, 2) [h], c("A", "C"))
    sparse_plan <- .simulation_prepare_observation_plan(
        sparse, solver_time = 0:2, dimensions = list(time = "h")
    )
    expect_length(sparse_plan$evaluations, 2L)
})

test_that("single initial-time observations and intermediate dosing work", {
    m <- output_test_model()
    e <- experiment(observations = observation_schedule(0 [h], "A"))
    expect_equal(as.numeric(simulate(m, experiment = e)$observables$value), 100)
    e <- experiment(
        observations = observation_schedule(2 [h], "A"),
        dosing = dosing(time = 1 [h], amount = 10 [mg])
    )
    out <- simulate(m, experiment = e)
    expect_equal(as.numeric(out$observables$value), 100 * exp(-0.4) + 10 * exp(-0.2), tolerance = 1e-6)
})

test_that("constant observables repeat and reserved names remain valid in long output", {
    m <- output_test_model() |> add_observable(K = k, time = a[drug, Central])
    e <- experiment(observations = observation_schedule(c(1, 2) [h], "K"))
    out <- simulate(m, experiment = e)
    expect_equal(as.numeric(out$observables$value), c(0.2, 0.2))
    direct <- simulate(m, time = c(0, 1) [h])
    values <- direct$observables$value[direct$observables$observable == "time"]
    expect_equal(as.numeric(units::as_units(values)), c(100, 100 * exp(-0.2)), tolerance = 1e-6)
    expect_error(as_observables_wide(direct), "collide")
})

test_that("compiled experiments retain defaults and do not modify direct dosing", {
    m <- output_test_model()
    m$molecules <- molecules("drug", cmt = "Central", initial = "initial", type = "amount")
    m <- m |> add_parameter(initial = 100 [mg]) |> add_dosing(time = 0 [h], amount = 20 [mg])
    compiled <- to_compiled_ode_model(m)
    e <- experiment(observations = observation_schedule(c(0, 1) [h], "A"), dosing = dosing())
    first <- simulate(compiled, experiment = e)
    expect_equal(simulate(compiled, experiment = e)$observables, first$observables)
    direct <- simulate(compiled, time = c(0, 1) [h])
    expect_equal(as.numeric(subset(direct$observables, observable == "A")$value[[1]]), 120)
    e <- experiment(
        observations = .experiment_entry(e)$observations,
        dosing = dosing(time = 0 [h], amount = 1 [L])
    )
    expect_error(simulate(compiled, experiment = e), "unit")
})

test_that("wide output keeps replicate keys and dimensionless mixed observables", {
    out <- structure(list(states = data.frame(time = 0:1), observables = data.frame(
        time = c(0, 1, 0, 1), rep = c(1L, 1L, 2L, 2L), observable = "A")),
        class = "compphysiol_simulation_result")
    out$observables$value <- with_units((1:4) [mg])
    wide <- as_observables_wide(out)
    expect_equal(wide$rep, c(1L, 1L, 2L, 2L))
    expect_equal(wide$A, with_units((1:4) [mg]))
    m <- output_test_model() |> add_observable(F = 1)
    wide <- as_observables_wide(simulate(m, time = c(0, 1) [h]))
    expect_equal(as.numeric(wide$F), c(1, 1))
})

test_that("observable helpers operate directly on filtered long tables", {
    out <- simulate(output_test_model(), time = c(0, 1, 2) [h])
    before <- out
    selected <- subset(out$observables, observable == "C" & time > with_units(0 [h]))
    expect_identical(as_observables_long(selected), selected)
    wide <- as_observables_wide(selected)
    expect_named(wide, c("time", "C"))
    expect_equal(wide$time, with_units(c(1, 2) [h]))
    expect_equal(wide$C, units::as_units(selected$value))
    expect_identical(out, before)
    empty <- as_observables_wide(selected[FALSE, ])
    expect_equal(nrow(empty), 0L)
    expect_named(empty, "time")
    expect_s3_class(empty$time, "units")
    expect_error(as_observables_wide(data.frame(time = 1, value = 2)), "observable")
})

test_that("filtered unit-free and replicated observable tables can be widened", {
    tab <- data.frame(time = c(0, 0, 1, 1), rep = c(1L, 2L, 1L, 2L),
                      observable = "A", value = 1:4)
    expect_equal(as_observables_wide(subset(tab, rep == 2L)),
                 data.frame(time = c(0, 1), rep = c(2L, 2L), A = c(2L, 4L)))
})
