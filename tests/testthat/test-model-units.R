test_that("install_model_unit installs and registers base model units", {
    reset_model_unit_registry()
    on.exit(units::remove_unit("celltest"), add = TRUE)

    expect_invisible(install_model_unit("celltest"))

    expect_true(units::ud_are_convertible("celltest", "celltest"))
    expect_equal(
        model_unit_registry(),
        data.frame(symbol = "celltest", def = "", stringsAsFactors = FALSE)
    )
})

test_that("install_model_unit installs and registers derived model units", {
    reset_model_unit_registry()
    on.exit(units::remove_unit("twocelltest"), add = TRUE)
    on.exit(units::remove_unit("celltesttwo"), add = TRUE)
    install_model_unit("celltesttwo")

    expect_invisible(install_model_unit("twocelltest", "2 celltesttwo"))

    expect_true(units::ud_are_convertible("twocelltest", "celltesttwo"))
    expect_equal(
        units::set_units(units::set_units(1, "twocelltest", mode = "standard"), "celltesttwo", mode = "standard"),
        units::set_units(2, "celltesttwo", mode = "standard")
    )
    expect_equal(
        model_unit_registry(),
        data.frame(
            symbol = c("celltesttwo", "twocelltest"),
            def = c("", "2 celltesttwo"),
            stringsAsFactors = FALSE
        )
    )
})

test_that("register_model_unit records definitions without installation", {
    reset_model_unit_registry()

    expect_invisible(register_model_unit("cellperL", "cell/L"))

    expect_equal(
        model_unit_registry(),
        data.frame(symbol = "cellperL", def = "cell/L", stringsAsFactors = FALSE)
    )
})

test_that("model unit registry replaces existing symbols", {
    reset_model_unit_registry()
    register_model_unit("cellcount")

    register_model_unit("cellcount", "2 cell")

    expect_equal(
        model_unit_registry(),
        data.frame(symbol = "cellcount", def = "2 cell", stringsAsFactors = FALSE)
    )
})

test_that("model unit registration treats NULL definitions as base units", {
    reset_model_unit_registry()

    register_model_unit("cellnull", NULL)

    expect_equal(
        model_unit_registry(),
        data.frame(symbol = "cellnull", def = "", stringsAsFactors = FALSE)
    )
})

test_that("model unit registration rejects unsupported definitions and compound symbols", {
    expect_error(register_model_unit("cell", "unitless"), "definition 'unitless'")
    expect_error(register_model_unit("cell/L"), "single unit symbol")
    expect_error(register_model_unit("cell per L"), "single unit symbol")
    expect_error(register_model_unit("cell_per_L"), "single unit symbol")
})

test_that("custom units are recognised without the udunits database", {
    # units::valid_udunits() needs the suggested package xml2 (#15).
    local_mocked_bindings(
        valid_udunits = function(...) stop("valid_udunits() must not be called"),
        .package = "units"
    )
    reset_model_unit_registry()
    on.exit(units::remove_unit("xmlcell"), add = TRUE)
    install_model_unit("xmlcell")

    expect_true(.can_convert_symbol_to_base("mg"))
    expect_true(.can_convert_symbol_to_base("rad"))
    expect_false(.can_convert_symbol_to_base("xmlcell"))

    model <- compartment_model() |>
        add_compartment(name = "cen", volume = 2 [L]) |>
        add_molecule(name = "D", cmt = "cen", type = "amount", initial = 4 [xmlcell]) |>
        add_transport(from = "cen", to = NULL, const = "k") |>
        add_parameter(k = 0.5 [1/h]) |>
        add_observable(C = c[D, cen])
    out <- simulate(model, time = c(0, 2) [h])
    expect_equal(
        subset(out$observables, observable == "C")$value,
        units::set_units(2 * exp(-c(0, 1)), "xmlcell/L", mode = "standard")
    )
})

test_that("custom-unit detection agrees with the udunits database", {
    skip_on_cran()
    skip_if_not_installed("xml2")
    db <- suppressMessages(units::valid_udunits())
    db_symbols <- unique(db$symbol[nzchar(db$symbol)])
    # The rule used before #15: base symbols of the simplified conversion must
    # occur in the udunits database.
    database_rule <- function(symbol) {
        value <- try(units::set_units(1, symbol, mode = "standard"), silent = TRUE)
        if (inherits(value, "try-error")) return(FALSE)
        converted <- try(units::convert_to_base(value), silent = TRUE)
        if (inherits(converted, "try-error")) return(FALSE)
        base <- units(converted)
        all(c(base$numerator, base$denominator) %in% db_symbols)
    }
    symbols <- c(db_symbols, "mg/L", "L/h/kg", "umol/L", "percent")
    expect_identical(
        vapply(symbols, .can_convert_symbol_to_base, logical(1)),
        vapply(symbols, database_rule, logical(1))
    )
})
