
test_that("Scalar parameter substitution works in ODE", {
    M <- compartment_model() |>
        add_compartment(name = "Central", volume = 10) |>
        add_compartment(name = "Peripheral", volume = 0) |>
        add_molecule(
            name = c("drug", "drug"),
            cmt = c("Central", "Peripheral"),
            initial = c(10, 0),
            type = "amount"
        ) |>
        add_transport(from = "Central", to = "Peripheral", const = "k12") |>
        add_parameter(k12 = 0.2)

    # Provide k12 as scalar
    odeinfo <- .to_ode(M)
    y0 <- odeinfo$y0
    dydt <- odeinfo$odefun(0, y0, list())
    # Should evaluate using k12 = 0.2
    expect_equal(dydt[[1]][1], -0.2 * 10)
    expect_equal(dydt[[1]][2], 0.2 * 10)
    # No free parameters left
    expect_equal(length(odeinfo$freeParams), 0)
})

test_that("Free parameters remain in ODE", {
    M <- compartment_model() |>
        add_compartment(name = "Central", volume = 10) |>
        add_compartment(name = "Peripheral", volume = 0) |>
        add_molecule(
            name = c("drug", "drug"),
            cmt = c("Central", "Peripheral"),
            initial = c(10, 0),
            type = "amount"
        ) |>
        add_transport(from = "Central", to = "Peripheral", const = "k12")

    # Do not provide k12
    odeinfo <- .to_ode(M)
    y0 <- odeinfo$y0
    dydt <- odeinfo$odefun(0, y0, list(k12 = 0.1))
    expect_equal(dydt[[1]][1], -0.1 * 10)
    expect_equal(dydt[[1]][2], 0.1 * 10)
    # k12 should be listed as free parameter
    expect_true("k12" %in% odeinfo$freeParams)
})

test_that("Merging ODE parameters overrides by name and appends new names", {
    defaults <- parameters(a = 1, b = 2 [h], c = 3)
    merged <- .merge_ode_parameters(
        defaults,
        .new_parameters(list(z = 9, b = units::set_units(5, "h"), y = 8))
    )

    expect_s3_class(merged, "compphysiol_parameters")
    expect_named(merged, c("a", "b", "c", "z", "y"))
    expect_equal(merged$b, units::set_units(5, "h"))
    expect_equal(merged$z, 9)
    expect_identical(.merge_ode_parameters(defaults, parameters()), defaults)
    expect_identical(.merge_ode_parameters(defaults, list()), defaults)
})

test_that("Merging ODE parameters keeps the first of repeated override names", {
    merged <- .merge_ode_parameters(
        parameters(a = 1),
        .new_parameters(list(a = 4, a = 7, z = 1, z = 2))
    )
    expect_named(merged, c("a", "z"))
    expect_equal(unclass(merged), list(a = 4, z = 1))
})

test_that("Merging ODE parameters keeps NULL and interpolated values", {
    profile <- interpolate(time = c(0, 1), value = c(1, 2))
    merged <- .merge_ode_parameters(
        parameters(a = 1, c = 3),
        .new_parameters(list(a = NULL, c = profile))
    )
    expect_named(merged, c("a", "c"))
    expect_null(merged$a)
    expect_identical(merged$c, profile)
})

test_that("Merging ODE parameters preserves plain-list defaults", {
    merged <- .merge_ode_parameters(list(a = 1, b = 2), .new_parameters(list(b = 5, d = 6)))
    expect_identical(merged, list(a = 1, b = 5, d = 6))
    expect_identical(
        .merge_ode_parameters(list(a = 1, b = 2), list(b = 5, d = 6)),
        list(a = 1, b = 5, d = 6)
    )
})

test_that("Merging ODE parameters rejects invalid overrides", {
    defaults <- parameters(a = 1)
    expect_error(.merge_ode_parameters(defaults, list(1)), "must be named")
    expect_error(.merge_ode_parameters(defaults, list(b = 1)), "Expected object of class")
    expect_error(
        .merge_ode_parameters(defaults, .new_parameters(list(t = 1))),
        "reserved for the current model time"
    )
})
