# Reference: the row-wise implementation that the column-wise binding replaces.
# Cases it handled must give identical results; cases where it failed are
# pinned separately.
bind_reference <- function(tables, identifiers) {
    for (i in seq_along(tables)) {
        tables[[i]]$experiment <- factor(
            rep(identifiers[[i]], nrow(tables[[i]])), levels = identifiers
        )
        tables[[i]] <- tables[[i]][
            c("experiment", setdiff(names(tables[[i]]), "experiment"))
        ]
    }
    out <- do.call(rbind, lapply(tables, as.data.frame))
    rownames(out) <- NULL
    out
}

bind_new <- function(...) {
    tables <- list(...)
    .simulation_bind_experiment_tables(tables, paste0("e", seq_along(tables)), "test output")
}

expect_bind_identical <- function(...) {
    tables <- list(...)
    expect_identical(
        do.call(bind_new, tables),
        bind_reference(tables, paste0("e", seq_along(tables)))
    )
}

bind_u <- function(x, unit) units::set_units(x, unit, mode = "standard")

unit_labels <- function(x) {
    if (inherits(x, "mixed_units")) return(vapply(unclass(x), units::deparse_unit, character(1)))
    rep(units::deparse_unit(x), length(x))
}

unit_values <- function(x) {
    if (inherits(x, "mixed_units")) return(vapply(unclass(x), as.numeric, numeric(1)))
    as.numeric(x)
}

bind_table <- function(time = bind_u(1:2, "h"), observable = "A", value = bind_u(c(1, 2), "mg")) {
    out <- data.frame(time = seq_along(value), observable = observable, stringsAsFactors = FALSE)
    out$time <- time
    out$value <- value
    out
}

test_that("binding matches row-wise binding for unit-bearing and plain columns", {
    mixed <- bind_table(observable = c("A", "C"),
                        value = units::mixed_units(c(1, 3), c("mg", "mg/L")))
    expect_bind_identical(bind_table(), bind_table())
    expect_bind_identical(bind_table(), bind_table(), bind_table())
    expect_bind_identical(bind_table())
    expect_bind_identical(mixed, mixed)
    expect_bind_identical(
        data.frame(time = 1:2, observable = "A", value = c(1, 2)),
        data.frame(time = 3:4, observable = "A", value = c(3, 4))
    )
})

test_that("binding keeps the units of values appended to mixed units", {
    # Row-wise binding drops these units with units 1.0-1 (#16), so the value
    # column is checked explicitly and only the other columns against rbind().
    mixed <- bind_table(observable = c("A", "C"),
                        value = units::mixed_units(c(1, 3), c("mg", "mg/L")))
    expect_mixed_value <- function(tables, labels, values) {
        out <- do.call(bind_new, tables)
        reference <- bind_reference(tables, paste0("e", seq_along(tables)))
        expect_identical(out[names(out) != "value"], reference[names(reference) != "value"])
        expect_s3_class(out$value, "mixed_units")
        expect_equal(unit_labels(out$value), labels)
        expect_equal(unit_values(out$value), values)
    }
    expect_mixed_value(
        list(mixed, bind_table()),
        c("mg", "mg L-1", "mg", "mg"), c(1, 3, 1, 2)
    )
    expect_mixed_value(
        list(mixed, bind_table(observable = "C", value = bind_u(c(3, 4), "mg/L")), bind_table()),
        c("mg", "mg L-1", "mg L-1", "mg L-1", "mg", "mg"), c(1, 3, 3, 4, 1, 2)
    )
})

test_that("binding converts compatible units to the first table's unit", {
    minutes <- bind_table(time = bind_u(c(60, 120), "min"))
    expect_bind_identical(bind_table(), minutes)
    expect_bind_identical(minutes, bind_table())
    out <- bind_new(bind_table(), minutes)
    expect_equal(out$time, bind_u(c(1, 2, 1, 2), "h"))
})

test_that("binding matches columns by name and keeps the first table's order", {
    reordered <- bind_table()[c("value", "observable", "time")]
    expect_bind_identical(bind_table(), reordered)
    expect_named(bind_new(bind_table(), reordered), c("experiment", "time", "observable", "value"))

    extra <- function(sample) {
        x <- bind_table()
        x$sample <- sample
        x
    }
    expect_bind_identical(extra(c("s1", "s2")), extra(c("s3", "s4")))
    expect_error(bind_new(bind_table(), extra(c("s1", "s2"))), "same columns")
    expect_error(bind_new(extra(c("s1", "s2")), bind_table()), "same columns")
})

test_that("binding follows the first table for factor and character columns", {
    with_factor <- function(observable) {
        x <- bind_table()
        x$observable <- factor(observable)
        x
    }
    expect_bind_identical(with_factor("A"), with_factor("B"))
    expect_bind_identical(with_factor("A"), bind_table(observable = "D"))
    expect_bind_identical(bind_table(), with_factor("B"))
    expect_equal(levels(bind_new(with_factor("A"), bind_table(observable = "D"))$observable), c("A", "D"))
})

test_that("binding ignores zero-row tables when choosing column types", {
    mixed <- bind_table(observable = c("A", "C"),
                        value = units::mixed_units(c(1, 3), c("mg", "mg/L")))
    expect_bind_identical(bind_table()[0, ], bind_table())
    expect_bind_identical(bind_table(), bind_table()[0, ])
    expect_bind_identical(bind_table()[0, ], bind_table()[0, ])
    expect_bind_identical(mixed[0, ], bind_table())
    out <- bind_new(bind_table()[0, ], bind_table())
    expect_equal(levels(out$experiment), c("e1", "e2"))
    expect_equal(as.character(out$experiment), c("e2", "e2"))
})

test_that("binding resets row names and keeps the reserved experiment column error", {
    out <- bind_new(bind_table(), bind_table())
    expect_identical(attr(out, "row.names"), 1:4)
    reserved <- bind_table()
    reserved$experiment <- "x"
    expect_error(bind_new(reserved, bind_table()), "experiment.*reserved")
})

test_that("binding combines differing value units into mixed units in table order", {
    mg <- bind_table()
    mg_per_l <- bind_table(observable = "C", value = bind_u(c(3, 4), "mg/L"))
    mixed <- bind_table(observable = c("A", "C"),
                        value = units::mixed_units(c(1, 3), c("mg", "mg/L")))

    later_mixed <- bind_new(mg_per_l, mixed)
    expect_s3_class(later_mixed$value, "mixed_units")
    expect_equal(unit_labels(later_mixed$value), c("mg L-1", "mg L-1", "mg", "mg L-1"))
    expect_equal(unit_values(later_mixed$value), c(3, 4, 1, 3))

    one_unit_each <- bind_new(mg_per_l, mg)
    expect_s3_class(one_unit_each$value, "mixed_units")
    expect_equal(unit_labels(one_unit_each$value), c("mg L-1", "mg L-1", "mg", "mg"))
    expect_equal(unit_values(one_unit_each$value), c(3, 4, 1, 2))
})

test_that("experiment collections simulate observables with differing units", {
    model <- compartment_model() |>
        add_compartment(name = "cen", volume = 10 [L]) |>
        add_molecule(name = "drug", cmt = "cen", initial = 0 [mg], type = "amount") |>
        add_transport(from = "cen", to = "", const = "k") |>
        add_parameter(k = 0.2 [1/h]) |>
        add_observable(C = c[drug, cen], A = a[drug, cen])
    with_observables <- function(obs) experiment(
        dosing = dosing(time = 0 [h], amount = 100 [mg], cmt = "cen", molec = "drug"),
        observations = observation_schedule(rep(c(1, 2), length(obs)) [h], rep(obs, each = 2))
    )
    alone <- function(obs) {
        value <- as_observables_long(simulate(model, experiment = with_observables(obs)))$value
        list(units = unit_labels(value), values = unit_values(value))
    }
    joined <- function(a, b) list(units = c(a$units, b$units), values = c(a$values, b$values))
    designs <- list(
        first_mixed = c(e1 = with_observables(c("C", "A")), e2 = with_observables("C")),
        later_mixed = c(e1 = with_observables("C"), e2 = with_observables(c("C", "A"))),
        one_unit_each = c(e1 = with_observables("C"), e2 = with_observables("A"))
    )
    expected <- list(
        first_mixed = joined(alone(c("C", "A")), alone("C")),
        later_mixed = joined(alone("C"), alone(c("C", "A"))),
        one_unit_each = joined(alone("C"), alone("A"))
    )
    engines <- list(deSolve_engine())
    if (compiled_backend_available("rxode2")) engines <- c(engines, list(rxode2_engine()))
    for (engine in engines) {
        for (name in names(designs)) {
            out <- as_observables_long(simulate(model, experiment = designs[[name]], engine = engine))
            expect_equal(unit_labels(out$value), expected[[name]]$units)
            expect_equal(unit_values(out$value), expected[[name]]$values, tolerance = 1e-6)
        }
    }
})
