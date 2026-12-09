test_that("rxode2 model and engine have the public taxonomy", {
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = NA_real_) |>
        add_molecule(name = "drug", initial = 1, type = "amount")

    executable <- to_rxode2_model(model)
    engine <- rxode2_engine(rtol = 1e-8)

    expect_s3_class(executable, "compphysiol_rxode2_model")
    expect_true(is_rxode2_model(executable))
    expect_true(is_executable_model(executable))
    expect_s3_class(engine, "compphysiol_rxode2_engine")
    expect_true(is_rxode2_engine(engine))
    expect_true(is_simulation_engine(engine))
    expect_equal(engine$arguments$rtol, 1e-8)
    expect_error(rxode2_engine(1), "named")
    expect_error(rxode2_engine(events = data.frame()), "managed")
})

test_that("rxode2 agrees with deSolve for equations, nonlinear rates, and units", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = "V") |>
        add_molecule(name = "drug", initial = "A0", type = "amount") |>
        add_equation(elim = "Vmax * a[drug, Central] / (Km + a[drug, Central])") |>
        add_transport(from = "Central", to = "", rate = "elim") |>
        add_observable(A = a[drug, Central], C = c[drug, Central]) |>
        add_parameter(V = 10 [L], Vmax = 5 [mg/h], Km = 20 [mg])
    params <- parameters(A0 = 100 [mg])
    time <- with_units(seq(0, 4, by = 0.5) [h])

    expected <- simulate(model, time = time, parameters = params)
    actual <- simulate(model, time = time, parameters = params, engine = rxode2_engine())

    expect_equal(actual$states, expected$states, tolerance = 1e-5)
    expect_equal(actual$observables, expected$observables, tolerance = 1e-5)
})

test_that("rxode2 handles bolus, infusion, experiments, and cache reuse", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = 10 [L]) |>
        add_molecule(name = "drug", initial = 100 [mg], type = "amount") |>
        add_transport(from = "Central", to = "", const = 0.2 [1/h]) |>
        add_observable(A = a[drug, Central])
    schedule <- observation_schedule(c(0, 1, 2) [h], c("A", "A", "A"))
    design <- experiment(
        start = 0 [h],
        observations = schedule,
        dosing = dosing(time = 1 [h], amount = 20 [mg], duration = 1 [h])
    )
    executable <- to_rxode2_model(model |> add_dosing(dose = .experiment_entry(design)$dosing))

    expected <- simulate(model, experiment = design)
    first <- simulate(executable, experiment = design)
    artifact <- get("artifact", executable$cache)
    second <- simulate(executable, experiment = design)

    expect_equal(first$states, expected$states, tolerance = 1e-5)
    expect_equal(first$observables, expected$observables, tolerance = 1e-5)
    expect_identical(get("artifact", executable$cache)$compiled, artifact$compiled)
    expect_named(
        artifact,
        c(
            "source", "compiled", "dimensions", "parameterIndex", "defaultParms",
            "parameterSignature", "parameterTransforms", "obsFuncs",
            "stateUnitValues", "stateUnitScales",
            "observableUnitValues", "observableExportUnitValues", "observableUnitScales",
            "events", "modelUsesTime", "modelHasTimeDependentProcess",
            "dynamicParameterMethods", "usesTimeShift"
        )
    )
    expect_equal(second, first)
    expect_match(artifact$source, "d/dt\\(cp_state_")
})

test_that("rxode2 identifiers are safe and unsupported calls are diagnosed", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "rx_central", volume = NA_real_) |>
        add_molecule(name = "nlmixr_drug", initial = "rx_initial", type = "amount") |>
        add_transport(from = "rx_central", to = "", rate = "rx_k * a[nlmixr_drug, rx_central]")
    executable <- to_rxode2_model(model)
    expect_true(all(grepl("^cp_", unlist(executable$identifiers))))
    expect_no_error(simulate(executable, time = 0:1,
                             parameters = parameters(rx_initial = 10, rx_k = 0.2)))

    bad <- to_ode_model(model)
    bad$rhs[[1]] <- quote(stats::runif(1))
    expect_error(
        simulate(to_rxode2_model(bad), time = 0:1,
                 parameters = parameters(rx_initial = 10, rx_k = 0.2)),
        "Unsupported call.*stats::runif"
    )
})

test_that("non-ODE routes reject the rxode2 engine", {
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = NA_real_) |>
        add_molecule(name = "drug", initial = 1, type = "amount")
    expect_error(
        simulate(model, time = 0:1, simulation_type = "analytical", engine = rxode2_engine()),
        "only supported.*ode"
    )
})

test_that("rxode2 batches experiment collections by individual", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = 10 [L]) |>
        add_molecule(name = "drug", initial = "A0", type = "amount") |>
        add_transport(from = "Central", to = "", const = "k") |>
        add_observable(A = a[drug, Central], C = c[drug, Central])
    schedule_a <- observation_schedule(c(0, 1, 2) [h], c("A", "C", "A"))
    schedule_b <- observation_schedule(c(0, 30, 120) [min], c("C", "A", "C"))
    designs <- c(
        control = experiment(
            parameters = parameters(A0 = 100 [mg], k = 0.2 [1/h]),
            observations = schedule_a,
            start = 0 [h]
        ),
        treated = experiment(
            parameters = parameters(A0 = 50 [mg], k = 0.1 [1/h]),
            dosing = dosing(time = 0.5 [h], amount = 20 [mg], duration = 0.5 [h]),
            observations = schedule_b,
            start = 0 [h]
        )
    )

    expected <- simulate(model, experiment = designs)
    actual <- simulate(model, experiment = designs, engine = rxode2_engine())

    expect_s3_class(actual, "compphysiol_simulation_result")
    expect_identical(levels(actual$states$experiment), names(designs))
    expect_equal(actual, expected, tolerance = 1e-5)
})

test_that("rxode2 uses length-one output shape for a one-experiment collection", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = 10 [L]) |>
        add_molecule(name = "drug", initial = "A0", type = "amount") |>
        add_transport(from = "Central", to = "", const = "k") |>
        add_observable(C = c[drug, Central])
    designs <- c(only = experiment(
        parameters = parameters(A0 = 100 [mg], k = 0.2 [1/h]),
        observations = observation_schedule(c(0, 1, 2) [h], "C"),
        start = 0 [h]
    ))

    expected <- simulate(model, experiment = designs)
    actual <- simulate(model, experiment = designs, engine = rxode2_engine())

    expect_false("experiment" %in% names(actual$states))
    expect_false("experiment" %in% names(actual$observables))
    expect_equal(actual, expected, tolerance = 1e-5)
})

test_that("rxode2 homogeneous preparation agrees with the fallback path", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = 10 [L]) |>
        add_molecule(name = "drug", initial = "A0", type = "amount") |>
        add_transport(from = "Central", to = "", const = "k") |>
        add_observable(A = a[drug, Central], C = c[drug, Central])
    schedule <- observation_schedule(c(0, 1, 2) [h], c("A", "C", "A"))
    dose <- dosing(time = 0.5 [h], amount = 20 [mg])
    designs <- c(
        first = experiment(parameters = parameters(A0 = 100 [mg], k = 0.2 [1/h]),
                           dosing = dose, observations = schedule),
        second = experiment(parameters = parameters(A0 = 50 [mg], k = 0.1 [1/h]),
                            dosing = dose, observations = schedule)
    )
    fallback <- designs
    attr(fallback, "component_homogeneity")[] <- FALSE

    optimized <- simulate(model, experiment = designs, engine = rxode2_engine())
    unoptimized <- simulate(model, experiment = fallback, engine = rxode2_engine())

    expect_equal(optimized, unoptimized, tolerance = 1e-5)
})

test_that("batched rxode2 experiments use per-experiment parameters in initials", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "cen", volume = 1 [L]) |>
        add_molecule(name = "A", cmt = "cen", type = "amount", initial = "A0 * r") |>
        add_transport(from = "cen", to = NULL, molec = "A", rate = "k * Q * a[A,cen]") |>
        add_observable(C = c[A, cen]) |>
        add_parameter(A0 = 10 [mg])
    model_default_r <- add_parameter(model, r = 1)
    individuals <- parameter_sets(
        parameters(r = 1, k = 0.1 [1/h]),
        parameters(r = 3, k = 1 [1/h])
    )
    schedule <- observation_schedule(time = c(0, 1) [h], observable = c("C", "C"))
    prototype <- function(Q) {
        experiment(parameters = parameters(Q = Q), dosing = dosing(),
                   observations = schedule, start = 0 [h])
    }
    scalar <- overlay_parameter(prototype(1), individuals)
    dynamic <- overlay_parameter(
        prototype(interpolate(time = c(0, 10) [h], value = c(1, 2))),
        individuals
    )
    C0 <- function(sim) {
        obs <- as_observables_long(sim)
        as.numeric(obs$value[as.numeric(obs$time) == 0])
    }
    engine <- rxode2_engine()

    # time-dependent parameter must not freeze experiment 1's initial values
    expect_equal(C0(simulate(model, experiment = dynamic, engine = engine)), c(10, 30))
    # model defaults for initial parameters must not freeze them either
    expect_equal(C0(simulate(model_default_r, experiment = scalar, engine = engine)), c(10, 30))
    expect_equal(C0(simulate(model_default_r, experiment = dynamic, engine = engine)), c(10, 30))
    expect_equal(C0(simulate(to_rxode2_model(model_default_r), experiment = scalar, engine = engine)), c(10, 30))
    expect_equal(C0(simulate(to_compiled_ode_model(model_default_r), experiment = scalar)), c(10, 30))
})

rxode2_start_values <- function(sim) as.numeric(as_observables_long(sim)$value)

rxode2_start_decay_model <- function() {
    compartment_model() |>
        add_compartment(name = "A") |>
        add_molecule(name = "drug", cmt = "A", initial = 10, type = "amount") |>
        add_transport(from = "A", to = "", const = "k") |>
        add_parameter(k = 0.5) |>
        add_observable(amount = a[drug, A])
}

test_that("rxode2 applies initial conditions at a positive simulation start", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- rxode2_start_decay_model()
    engine <- rxode2_engine()
    expected <- 10 * exp(-0.5 * c(0, 1))

    single <- experiment(start = 1, dosing = dosing(),
                         observations = observation_schedule(c(1, 2), "amount"))
    expect_equal(rxode2_start_values(simulate(model, experiment = single, engine = engine)),
                 expected, tolerance = 1e-5)
    direct <- simulate(model, time = c(1, 2), start = 1, engine = engine)
    expect_equal(direct$states$a_drug_A, expected, tolerance = 1e-5)
    expect_equal(direct$states$time, c(1, 2))

    # Batched collections with a different start per individual.
    later <- experiment(start = 3, dosing = dosing(time = 4, amount = 5, cmt = "A", molec = "drug"),
                        observations = observation_schedule(c(3, 4, 5), "amount"))
    designs <- c(first = single, second = later)
    batched <- simulate(model, experiment = designs, engine = engine)
    reference <- simulate(model, experiment = designs)
    expect_equal(rxode2_start_values(batched), rxode2_start_values(reference), tolerance = 1e-5)
    expect_equal(as_observables_long(batched)$time, as_observables_long(reference)$time)
    expect_equal(batched$states$time, reference$states$time)

    # Prepared route used by estimation.
    rx <- to_rxode2_model(model)
    invisible(simulate(rx, experiment = designs))
    prepared <- compphysiol:::.simulation_prepare_compiled_experiments(rx, designs)
    via_prepared <- compphysiol:::.simulate_prepared_compiled_experiments(
        rx, designs, prepared = prepared, engine = engine
    )
    expect_equal(rxode2_start_values(via_prepared), rxode2_start_values(reference), tolerance = 1e-5)
})

test_that("rxode2 keeps explicit model time absolute after a positive start", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    # A linear volume: an exponential one would hide a missing time correction.
    model <- compartment_model() |>
        add_compartment(name = "cell", volume = "V") |>
        add_molecule(name = "x", cmt = "cell", initial = 5) |>
        add_transport(from = "cell", to = "", const = "k") |>
        add_observable(conc = c[x, cell]) |>
        add_equation(V = V0 + mu * t) |>
        add_parameter(V0 = 2, mu = 0.5, k = 0.5)
    engine <- rxode2_engine()
    vol <- function(t) 2 + 0.5 * t
    expected <- 5 * vol(2) * exp(-0.5 * c(0, 2)) / vol(c(2, 4))

    direct <- simulate(model, time = c(2, 4), start = 2, engine = engine)
    expect_equal(rxode2_start_values(direct), expected, tolerance = 1e-5)

    designs <- c(
        a = experiment(start = 2, dosing = dosing(),
                       observations = observation_schedule(c(2, 4), "conc")),
        b = experiment(start = 1, dosing = dosing(),
                       observations = observation_schedule(c(1, 3), "conc"))
    )
    expect_equal(
        rxode2_start_values(simulate(model, experiment = designs, engine = engine)),
        rxode2_start_values(simulate(model, experiment = designs)),
        tolerance = 1e-5
    )
})

test_that("rxode2 evaluates interpolated parameters at absolute time after a positive start", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- compartment_model() |>
        add_compartment(name = "A") |>
        add_molecule(name = "drug", cmt = "A", initial = 10, type = "amount") |>
        add_transport(from = "A", to = "", const = "k") |>
        add_parameter(k = interpolate(c(1, 2, 3), c(0.5, 1, 0.2)))
    expected <- simulate(model, time = c(1, 1.5, 2, 3), start = 1)
    rxode <- simulate(model, time = c(1, 1.5, 2, 3), start = 1, engine = rxode2_engine())
    expect_equal(rxode$states$a_drug_A, expected$states$a_drug_A, tolerance = 1e-5)
})

test_that("rxode2 handles negative starts without initialization warnings", {
    skip_if_not_installed("rxode2")
    skip_on_cran()
    model <- rxode2_start_decay_model() |>
        add_dosing(time = -1, amount = 100, cmt = "A", molec = "drug")
    expect_no_warning(
        rxode <- simulate(model, time = c(0, 1), start = -2, engine = rxode2_engine())
    )
    expected <- 10 * exp(-0.5 * c(2, 3)) + 100 * exp(-0.5 * c(1, 2))
    expect_equal(rxode$states$a_drug_A, expected, tolerance = 1e-5)
})
