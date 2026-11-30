# Testing the `initials()` function

test_that("initials retrieves initial concentrations/amounts if volumes are specified", {
    # Initial conditions specified as amounts, volumes provided
    model <- compartment_model() |>
        add_compartment(name = c("cyt", "nuc"), volume = 1[L]) |>
        add_molecule(name = c("A", "B"), unit = "g", type = "amount") |>
        wire()

    A0 <- initials(model, type = "a[] only")
    C0 <- initials(model, type = "c[] only")

    expect_equal(names(A0), c("a[A, cyt]", "a[A, nuc]", "a[B, cyt]", "a[B, nuc]"))
    expect_equal(unname(A0), rep(list(units::set_units(0, "g")),4))

    expect_equal(names(C0), c("c[A, cyt]", "c[A, nuc]", "c[B, cyt]", "c[B, nuc]"))
    expect_equal(unname(C0), rep(list(units::set_units(0, "g/L")),4))

    # Initial conditions specified as concentrations, volumes provided
    model2 <- compartment_model() |>
        add_compartment(name = c("cyt", "nuc"), volume = 1[L]) |>
        add_molecule(name = c("A", "B"), unit = "g/L", type = "concentration") |>
        wire()

    A02 <- initials(model2, type = "a[] only")
    C02 <- initials(model2, type = "c[] only")

    expect_equal(names(A02), c("a[A, cyt]", "a[A, nuc]", "a[B, cyt]", "a[B, nuc]"))
    expect_equal(unname(A02), rep(list(units::set_units(0, "g")),4))

    expect_equal(names(C02), c("c[A, cyt]", "c[A, nuc]", "c[B, cyt]", "c[B, nuc]"))
    expect_equal(unname(C02), rep(list(units::set_units(0, "g/L")),4))
})

test_that("initials may fail if some volumes unspecified", {

    # Initial conditions specified as amounts, no volumes provided
    model <- compartment_model() |>
        add_compartment(name = c("cyt", "nuc"), volume = NA_real_) |>
        add_molecule(name = c("A", "B"), unit = "g", type = "amount") |>
        wire()

    A0 <- initials(model, type = "a[] only")
 
    expect_error(initials(model, type = "c[] only"), "Cannot extract concentration initials")

    A0b <- initials(model, type = "c[] or a[]")
    expect_identical(A0, A0b)

})

test_that("initials retrieves parametrized amount initials", {
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = NA_real_) |>
        add_molecule(name = "drug", cmt = "Central", initial = "A0", type = "amount")

    A0 <- initials(model, type = "a[] only")

    expect_named(A0, "a[drug, Central]")
    expect_equal(A0[[1]], as.name("A0"))
})

test_that("initials converts parametrized concentration initials using parametrized volumes", {
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = "V") |>
        add_molecule(name = "drug", cmt = "Central", initial = "C0", type = "concentration")

    A0 <- initials(model, type = "a[] only")
    C0 <- initials(model, type = "c[] only")

    expect_named(A0, "a[drug, Central]")
    expect_equal(A0[[1]], quote(C0 * V))
    expect_named(C0, "c[drug, Central]")
    expect_equal(C0[[1]], as.name("C0"))
})

test_that("initials converts parametrized amount initials using fixed volumes", {
    model <- compartment_model() |>
        add_compartment(name = "Central", volume = 2) |>
        add_molecule(name = "drug", cmt = "Central", initial = "A0", type = "amount")

    C0 <- initials(model, type = "c[] only")

    expect_named(C0, "c[drug, Central]")
    expect_equal(deparse1(C0[[1]]), "A0/2")
})

test_that("initials resolves conversions through model parameters", {
    model <- compartment_model() |>
        add_compartment(name = "cmt", volume = "V") |>
        add_molecule(name = "molec", unit = "g", type = "amount") |>
        add_parameter(V = 1 [L]) |>
        wire()

    C0 <- initials(model, type = "c[] only")

    expect_named(C0, "c[molec, cmt]")
    expect_equal(C0[[1]], units::set_units(0, "g/L", mode = "standard"))
})

.parametrized_initial_model <- function() {
    compartment_model() |>
        add_compartment(name = "cen", volume = 1 [L]) |>
        add_molecule(name = "A", cmt = "cen", type = "amount", initial = "A0 * r") |>
        add_transport(from = "cen", to = NULL, molec = "A", rate = "k * a[A,cen]") |>
        add_observable(C = c[A, cen]) |>
        add_parameter(A0 = 10 [mg], r = 1, k = 0.1 [1/h])
}

test_that("lowering keeps parametrized initials symbolic even when defaults are known", {
    model <- .parametrized_initial_model()

    # the public extractor still evaluates with model defaults
    expect_equal(initials(model)[[1]], units::set_units(10, "mg"))
    # lowered models keep the expression
    expect_identical(to_ode_model(model)$initials[[1]], quote(A0 * r))
})

test_that("lowered models honour overrides of parameters in initials", {
    model <- .parametrized_initial_model()
    time <- units::set_units(c(0, 1), "h")
    params <- parameters(r = 3)
    C0 <- function(sim) as.numeric(as_observables_long(sim)$value[[1]])

    expect_equal(C0(simulate(model, time = time, parameters = params)), 30)
    expect_equal(C0(simulate(to_ode_model(model), time = time, parameters = params)), 30)
    expect_equal(C0(simulate(to_compiled_ode_model(model), time = time, parameters = params)), 30)
})
