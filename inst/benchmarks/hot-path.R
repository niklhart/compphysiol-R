# Compare hot-path runtime of the working branch against a base branch.
#
# The hot path is the repeated execution of compiled models (see AGENTS.md,
# "Performance And The Hot Path"). This script drives it through the public
# estimation API: Nelder-Mead with `reltol = 0` performs exactly `maxit + 1`
# objective evaluations, so differences between a short and a long run give
# per-evaluation costs with model preparation, compilation and the unprepared
# first evaluation cancelled out.
#
# For each scenario the script reports
#   - time per objective evaluation, split into the solver call
#     (deSolve::ode / rxode2::rxSolve) and the remaining R-side work;
#   - calls per objective evaluation of every function in the compphysiol
#     namespace, listed where base and head differ. Work inside compiled
#     code is not counted;
#   - for information, the setup time of one estimate() call, outside the hot
#     path: on the first call in a fresh R process it includes compilation.
#
# Usage, from the repository root of the working branch:
#
#   Rscript inst/benchmarks/hot-path.R --base development
#
# Options:
#   --base <ref or path>  Git ref to compare against (checked out in a temporary
#                         worktree) or the path of an existing checkout.
#                         Default: development.
#   --head <path>         Checkout to benchmark. Default: current directory.
#   --rounds <n>          Alternating base/head timing rounds, each in fresh R
#                         processes. Default: 3.
#   --quick               Small populations and few evaluations; a smoke run
#                         only, timings are not meaningful.
#   --out <dir>           Report directory. Default: benchmark-results.
#
# Both sides run this file from the working branch with the same scenarios;
# only the loaded package differs. Scenarios use the public API only, so the
# comparison survives refactoring of internals. A scenario that fails on one
# side is reported as such.
#
# Timings depend on the machine and on its load. Interpret ratios together
# with the spread across repetitions, and rerun if they look implausible.

# ---------------------------------------------------------------------------
# Argument handling
# ---------------------------------------------------------------------------

hp_args <- function(args = commandArgs(trailingOnly = TRUE)) {
    out <- list(
        base = "development", head = ".", rounds = 3L, quick = FALSE,
        out = "benchmark-results", worker = NULL
    )
    i <- 1L
    while (i <= length(args)) {
        key <- args[[i]]
        if (key == "--quick") {
            out$quick <- TRUE
            i <- i + 1L
        } else if (key == "--worker") {
            # Internal: --worker <mode> <package path> <result file> <quick>
            out$worker <- list(
                mode = args[[i + 1L]], path = args[[i + 2L]],
                result = args[[i + 3L]], quick = identical(args[[i + 4L]], "TRUE")
            )
            i <- i + 5L
        } else if (key %in% c("--base", "--head", "--rounds", "--out")) {
            if (i == length(args)) stop("Missing value for ", key, call. = FALSE)
            out[[sub("^--", "", key)]] <- args[[i + 1L]]
            i <- i + 2L
        } else {
            stop("Unknown argument: ", key, call. = FALSE)
        }
    }
    out$rounds <- as.integer(out$rounds)
    if (is.na(out$rounds) || out$rounds < 1L) stop("--rounds must be a positive integer.", call. = FALSE)
    out
}

hp_script_path <- function() {
    file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
    if (!length(file_arg)) stop("Run this script with Rscript.", call. = FALSE)
    normalizePath(sub("^--file=", "", file_arg[[1]]))
}

# ---------------------------------------------------------------------------
# Scenarios (worker side; public API only)
# ---------------------------------------------------------------------------

hp_settings <- function(quick) {
    list(
        n_population = if (quick) 3L else 20L,
        evals_short = 5L,
        evals_long = if (quick) 10L else 45L,
        repetitions = if (quick) 1L else 5L
    )
}

hp_pbpk_model <- function() {
    sMD_PBPK_12CMT_wellstirred() |>
        add_parameter(
            BP = 1, CL = 5,
            Kadi = 1, Kbon = 1, Kgut = 1, Khea = 1, Kkid = 1,
            Kliv = 1, Klun = 1, Kmus = 1, Kski = 1, Kspl = 1,
            Qadi = 0.5, Qbon = 0.5, Qgut = 0.5, Qhea = 0.5,
            Qkid = 0.5, Qliv = 1, Qmus = 0.5, Qski = 0.5, Qspl = 0.5,
            Vadi = 1, Vart = 1, Vbon = 1, Vgut = 1, Vhea = 1,
            Vkid = 1, Vliv = 1, Vlun = 1, Vmus = 1, Vski = 1,
            Vspl = 1, Vven = 1
        )
}

# Explicit model time and a per-individual interpolated covariate: exercises
# time handling in the solver records and the generated model code.
hp_time_dependent_model <- function() {
    compartment_model() |>
        add_compartment(name = "cen", volume = "V") |>
        add_molecule(name = "drug", cmt = "cen", initial = 0, type = "amount") |>
        add_transport(from = "cen", to = "", const = "CL * f / V") |>
        add_equation(V = V0 * (1 + 0.01 * t)) |>
        add_observable(C = c[drug, cen]) |>
        add_parameter(CL = 5, V0 = 10, f = 1)
}

hp_design <- function(i, n, heterogeneous) {
    frac <- i / n
    if (!heterogeneous) {
        return(list(
            parameters = parameters(BP = 0.8 + 0.4 * frac),
            dosing = dosing(time = 0, amount = 1, cmt = "ven", molec = "drug"),
            times = c(0.25, 1, 4, 8, 24)
        ))
    }
    list(
        parameters = if (i %% 2L) {
            parameters(BP = 0.8 + 0.4 * frac)
        } else {
            parameters(BP = 0.8 + 0.4 * frac, Kadi = 0.9 + 0.2 * frac)
        },
        dosing = dosing(time = 0, amount = 0.75 + 0.5 * frac, cmt = "ven", molec = "drug"),
        times = if (i %% 2L) c(0.25, 1, 4, 8, 24) else c(0.5, 2, 6, 12, 18, 24)
    )
}

# Observations are simulated at the true parameter values with a fixed
# deterministic perturbation, so both sides estimate from comparable data.
hp_experiments <- function(model, designs, observable) {
    exps <- lapply(designs, function(d) {
        e <- experiment(
            parameters = d$parameters, dosing = d$dosing,
            observations = observation_schedule(d$times, observable)
        )
        truth <- simulate(model, experiment = e)$observables$value
        noise <- rep(c(-1, 0.5, 1, -0.5), length.out = length(truth)) * 0.03 * max(abs(truth))
        experiment(
            parameters = d$parameters, dosing = d$dosing,
            observations = observation_data(
                time = d$times, observable = observable, value = truth + noise
            )
        )
    })
    names(exps) <- paste0("id", seq_along(exps))
    do.call(c, exps)
}

hp_scenarios <- function(settings) {
    n <- settings$n_population
    pbpk <- function(heterogeneous) {
        model <- hp_pbpk_model()
        designs <- lapply(seq_len(n), hp_design, n = n, heterogeneous = heterogeneous)
        list(
            model = model,
            experiments = hp_experiments(model, designs, "Cpla"),
            specs = c(
                CL = parameter_spec(3, transform = "log"),
                sigma = parameter_spec(0.01, transform = "log")
            ),
            statistics = statistical_model(Cpla = normal(sd = "sigma"))
        )
    }
    time_dependent <- function() {
        model <- hp_time_dependent_model()
        designs <- lapply(seq_len(n), function(i) list(
            parameters = parameters(f = interpolate(c(0, 12), c(1, 0.5 + i / n), method = "locf")),
            dosing = dosing(time = 0, amount = 100, cmt = "cen", molec = "drug"),
            times = c(0.5, 2, 6, 12, 18, 24)
        ))
        list(
            model = model,
            experiments = hp_experiments(model, designs, "C"),
            specs = c(
                CL = parameter_spec(3, transform = "log"),
                sigma = parameter_spec(0.5, transform = "log")
            ),
            statistics = statistical_model(C = normal(sd = "sigma"))
        )
    }
    compiled_desolve <- function(s) {
        s$model <- to_compiled_ode_model(s$model)
        s$engine <- deSolve_engine(compiled = TRUE)
        s
    }
    rxode2 <- function(s) {
        s$model <- to_ode_model(s$model)
        s$engine <- rxode2_engine()
        s
    }
    list(
        desolve_compiled_population = function() compiled_desolve(pbpk(FALSE)),
        rxode2_population = function() rxode2(pbpk(FALSE)),
        rxode2_heterogeneous = function() rxode2(pbpk(TRUE)),
        desolve_compiled_time_dependent = function() compiled_desolve(time_dependent()),
        rxode2_time_dependent = function() rxode2(time_dependent())
    )
}

hp_estimate <- function(problem, engine, evals) {
    fit <- estimate(problem, engine = optim_engine(
        "Nelder-Mead",
        control = list(maxit = evals - 1L, reltol = 0),
        simulation = engine,
        hessian = FALSE
    ))
    # Nelder-Mead evaluations plus the final diagnostics evaluation; the
    # unprepared initial evaluation is part of the setup and cancels out.
    fit$engine_result$counts[["function"]] + 1L
}

# ---------------------------------------------------------------------------
# Instrumentation (worker side)
# ---------------------------------------------------------------------------

hp_solver_timer <- function() {
    timer <- new.env(parent = emptyenv())
    timer$seconds <- 0
    timer$depth <- 0L
    options(compphysiol.hot_path_solver_timer = timer)
    entry <- quote({
        .hp <- getOption("compphysiol.hot_path_solver_timer")
        if (.hp$depth == 0L) .hp$started <- proc.time()[["elapsed"]]
        .hp$depth <- .hp$depth + 1L
    })
    exit <- quote({
        .hp <- getOption("compphysiol.hot_path_solver_timer")
        .hp$depth <- .hp$depth - 1L
        if (.hp$depth == 0L) .hp$seconds <- .hp$seconds + proc.time()[["elapsed"]] - .hp$started
    })
    suppressMessages(trace("ode", tracer = entry, exit = exit, print = FALSE,
                           where = asNamespace("deSolve")))
    if (requireNamespace("rxode2", quietly = TRUE)) {
        suppressMessages(trace("rxSolve", tracer = entry, exit = exit, print = FALSE,
                               where = asNamespace("rxode2")))
    }
    timer
}

# Wrap every function in the compphysiol namespace with a call counter. The
# tracer creates no local variables, so traced functions see an unchanged
# evaluation environment.
hp_call_counter <- function() {
    counter <- new.env(parent = emptyenv())
    options(compphysiol.hot_path_counter = counter)
    ns <- asNamespace("compphysiol")
    names <- Filter(function(nm) {
        f <- get(nm, envir = ns)
        is.function(f) && !is.primitive(f)
    }, ls(ns, all.names = TRUE))
    for (nm in names) {
        tracer <- bquote(assign(
            .(nm),
            get0(.(nm), envir = getOption("compphysiol.hot_path_counter"),
                 inherits = FALSE, ifnotfound = 0L) + 1L,
            envir = getOption("compphysiol.hot_path_counter")
        ))
        suppressMessages(try(trace(nm, tracer = tracer, print = FALSE, where = ns), silent = TRUE))
    }
    counter
}

hp_counts <- function(counter) {
    nms <- ls(counter, all.names = TRUE)
    setNames(vapply(nms, function(nm) as.numeric(counter[[nm]]), numeric(1)), nms)
}

# ---------------------------------------------------------------------------
# Worker
# ---------------------------------------------------------------------------

hp_worker <- function(spec) {
    suppressMessages(pkgload::load_all(spec$path, quiet = TRUE, helpers = FALSE))
    settings <- hp_settings(spec$quick)
    scenarios <- hp_scenarios(settings)
    results <- list()
    timer <- if (spec$mode == "timing") hp_solver_timer() else NULL

    for (name in names(scenarios)) {
        results[[name]] <- tryCatch({
            s <- scenarios[[name]]()
            problem <- estimation_problem(s$model, s$experiments, s$specs, s$statistics)
            if (spec$mode == "timing") {
                run <- function(evals) {
                    timer$seconds <- 0
                    gc()
                    elapsed <- system.time(n <- hp_estimate(problem, s$engine, evals))[["elapsed"]]
                    c(evals = n, total = elapsed, solver = timer$seconds)
                }
                # Warm-up: compiles the model (rxode2 and compiled deSolve cache
                # per R session) and fills the caches. Clearing rxode2's cache
                # keeps scenarios sharing a model from reusing its compilation.
                if (requireNamespace("rxode2", quietly = TRUE)) {
                    suppressMessages(rxode2::rxClean())
                }
                warm_up <- run(settings$evals_short)
                reps <- lapply(seq_len(settings$repetitions), function(r) {
                    short <- run(settings$evals_short)
                    long <- run(settings$evals_long)
                    d <- long - short
                    per_eval <- d[["total"]] / d[["evals"]]
                    c(total = per_eval, solver = d[["solver"]] / d[["evals"]],
                      repeat_setup = short[["total"]] - short[["evals"]] * per_eval)
                })
                per_eval <- do.call(rbind, reps)
                # Setup of one estimate() call is its time minus its objective
                # evaluations; on the first call it includes compilation.
                first_setup <- warm_up[["total"]] -
                    warm_up[["evals"]] * stats::median(per_eval[, "total"])
                list(per_eval = per_eval[, c("total", "solver"), drop = FALSE],
                     setup = list(first = first_setup, repeated = per_eval[, "repeat_setup"]))
            } else {
                # Warm-up: compilation and caches.
                invisible(hp_estimate(problem, s$engine, settings$evals_short))
                counter <- hp_call_counter()
                rm(list = ls(counter, all.names = TRUE), envir = counter)
                n_short <- hp_estimate(problem, s$engine, settings$evals_short)
                short <- hp_counts(counter)
                rm(list = ls(counter, all.names = TRUE), envir = counter)
                n_long <- hp_estimate(problem, s$engine, settings$evals_long)
                long <- hp_counts(counter)
                untrace_all <- ls(asNamespace("compphysiol"), all.names = TRUE)
                for (nm in untrace_all) {
                    suppressMessages(try(untrace(nm, where = asNamespace("compphysiol")), silent = TRUE))
                }
                all <- union(names(short), names(long))
                short <- setNames(ifelse(is.na(short[all]), 0, short[all]), all)
                long <- setNames(ifelse(is.na(long[all]), 0, long[all]), all)
                list(per_eval_calls = (long - short) / (n_long - n_short))
            }
        }, error = function(e) list(error = conditionMessage(e)))
    }

    versions <- vapply(c("compphysiol", "deSolve", "rxode2", "units"), function(p) {
        tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
    }, character(1))
    saveRDS(list(results = results, settings = settings, versions = versions), spec$result)
}

# ---------------------------------------------------------------------------
# Driver
# ---------------------------------------------------------------------------

hp_git <- function(path, ...) {
    out <- suppressWarnings(system2("git", c("-C", shQuote(path), ...), stdout = TRUE, stderr = FALSE))
    if (!is.null(attr(out, "status"))) return(NA_character_)
    paste(out, collapse = "\n")
}

hp_revision <- function(path) {
    branch <- hp_git(path, "rev-parse", "--abbrev-ref", "HEAD")
    if (identical(branch, "HEAD")) branch <- "detached"
    sha <- hp_git(path, "rev-parse", "--short", "HEAD")
    dirty <- nzchar(hp_git(path, "status", "--porcelain", "--untracked-files=no") %||% "")
    list(branch = branch, sha = sha, dirty = isTRUE(dirty),
         label = paste0(gsub("/", "-", branch), "-", sha, if (isTRUE(dirty)) "-dirty"))
}

`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1L && is.na(x))) y else x

hp_resolve_base <- function(base, head) {
    if (dir.exists(base)) return(list(path = normalizePath(base), cleanup = function() NULL))
    sha <- hp_git(head, "rev-parse", "--verify", "--quiet", paste0(base, "^{commit}"))
    if (is.na(sha)) stop("--base is neither a directory nor a git ref: ", base, call. = FALSE)
    path <- file.path(tempdir(), paste0("hot-path-base-", substr(sha, 1, 10)))
    status <- system2("git", c("-C", shQuote(head), "worktree", "add", "--detach", shQuote(path), sha),
                      stdout = FALSE, stderr = FALSE)
    if (status != 0L) stop("Could not create a worktree for ", base, call. = FALSE)
    list(path = path, ref = base, cleanup = function() {
        system2("git", c("-C", shQuote(head), "worktree", "remove", "--force", shQuote(path)),
                stdout = FALSE, stderr = FALSE)
    })
}

hp_run_worker <- function(script, mode, path, quick, label) {
    result <- tempfile(fileext = ".rds")
    message(sprintf("  %-8s %-6s %s", mode, label, format(Sys.time(), "%H:%M:%S")))
    status <- system2(
        file.path(R.home("bin"), "Rscript"),
        c(shQuote(script), "--worker", mode, shQuote(path), shQuote(result), if (quick) "TRUE" else "FALSE"),
        stdout = FALSE, stderr = FALSE
    )
    if (status != 0L || !file.exists(result)) {
        stop("Benchmark worker failed (", mode, ", ", label, "). Rerun the worker command by hand to see its output.",
             call. = FALSE)
    }
    readRDS(result)
}

hp_fmt_ms <- function(x) ifelse(is.na(x), "n/a", sprintf("%.2f", 1000 * x))

hp_timing_table <- function(base_runs, head_runs) {
    scenarios <- names(head_runs[[1]]$results)
    rows <- lapply(scenarios, function(name) {
        collect <- function(runs) {
            parts <- lapply(runs, function(r) r$results[[name]])
            errors <- unlist(lapply(parts, `[[`, "error"))
            if (length(errors)) return(list(error = errors[[1]]))
            per_eval <- do.call(rbind, lapply(parts, `[[`, "per_eval"))
            list(total = per_eval[, "total"], solver = per_eval[, "solver"],
                 r_side = per_eval[, "total"] - per_eval[, "solver"])
        }
        b <- collect(base_runs)
        h <- collect(head_runs)
        if (!is.null(b$error) || !is.null(h$error)) {
            return(data.frame(
                scenario = name, measure = "error", base_ms = NA, head_ms = NA, ratio = NA,
                head_spread = paste0(if (!is.null(b$error)) paste("base:", b$error),
                                     if (!is.null(h$error)) paste(" head:", h$error))
            ))
        }
        do.call(rbind, lapply(c("total", "solver", "r_side"), function(m) {
            data.frame(
                scenario = name, measure = m,
                base_ms = stats::median(b[[m]]), head_ms = stats::median(h[[m]]),
                ratio = stats::median(h[[m]]) / stats::median(b[[m]]),
                head_spread = sprintf("%s to %s", hp_fmt_ms(min(h[[m]])), hp_fmt_ms(max(h[[m]])))
            )
        }))
    })
    do.call(rbind, rows)
}

hp_setup_table <- function(base_runs, head_runs) {
    scenarios <- names(head_runs[[1]]$results)
    rows <- lapply(scenarios, function(name) {
        collect <- function(runs, which) {
            parts <- lapply(runs, function(r) r$results[[name]])
            if (any(vapply(parts, function(x) !is.null(x$error), logical(1)))) return(NULL)
            unlist(lapply(parts, function(x) x$setup[[which]]))
        }
        do.call(rbind, lapply(c("first", "repeated"), function(which) {
            b <- collect(base_runs, which)
            h <- collect(head_runs, which)
            if (is.null(b) || is.null(h)) return(NULL)
            data.frame(
                scenario = name,
                call = if (which == "first") "first (incl. compilation)" else "repeated",
                base_s = sprintf("%.2f", stats::median(b)),
                head_s = sprintf("%.2f", stats::median(h)),
                ratio = sprintf("%.2f", stats::median(h) / stats::median(b)),
                `head range (s)` = sprintf("%.2f to %.2f", min(h), max(h)),
                check.names = FALSE
            )
        }))
    })
    do.call(rbind, rows)
}

hp_count_diff <- function(base_counts, head_counts) {
    scenarios <- names(head_counts$results)
    rows <- lapply(scenarios, function(name) {
        b <- base_counts$results[[name]]
        h <- head_counts$results[[name]]
        if (!is.null(b$error) || !is.null(h$error)) return(NULL)
        b <- b$per_eval_calls
        h <- h$per_eval_calls
        all <- union(names(b), names(h))
        b <- setNames(ifelse(is.na(b[all]), 0, b[all]), all)
        h <- setNames(ifelse(is.na(h[all]), 0, h[all]), all)
        changed <- abs(h - b) > 1e-9
        if (!any(changed)) return(NULL)
        data.frame(scenario = name, fun = all[changed], base = b[changed], head = h[changed],
                   row.names = NULL)
    })
    do.call(rbind, rows)
}

hp_markdown <- function(timing, setup, counts, base_rev, head_rev, settings, versions, rounds, quick) {
    md_table <- function(df) {
        if (is.null(df) || !nrow(df)) return("None.")
        header <- paste0("| ", paste(names(df), collapse = " | "), " |")
        sep <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
        body <- apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
        paste(c(header, sep, body), collapse = "\n")
    }
    timing_out <- timing
    timing_out$base_ms <- hp_fmt_ms(timing_out$base_ms)
    timing_out$head_ms <- hp_fmt_ms(timing_out$head_ms)
    timing_out$ratio <- ifelse(is.na(timing_out$ratio), "n/a", sprintf("%.2f", timing_out$ratio))
    names(timing_out)[names(timing_out) == "head_spread"] <- "head range (ms)"
    counts_out <- counts
    if (!is.null(counts_out) && nrow(counts_out)) {
        counts_out$base <- sprintf("%.2f", counts_out$base)
        counts_out$head <- sprintf("%.2f", counts_out$head)
    }
    paste(c(
        "# Hot-path benchmark",
        "",
        sprintf("- Date: %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
        sprintf("- Head: `%s` (%s)%s", head_rev$sha, head_rev$branch,
                if (head_rev$dirty) ", with uncommitted changes" else ""),
        sprintf("- Base: `%s` (%s)%s", base_rev$sha, base_rev$branch,
                if (base_rev$dirty) ", with uncommitted changes" else ""),
        sprintf("- Mode: %s; %d alternating rounds x %d repetitions; population size %d; %d vs %d objective evaluations",
                if (quick) "quick (smoke run, timings not meaningful)" else "full",
                rounds, settings$repetitions, settings$n_population,
                settings$evals_short, settings$evals_long),
        sprintf("- %s; %s", R.version.string, utils::sessionInfo()$running),
        sprintf("- Packages: %s", paste(names(versions), versions, collapse = ", ")),
        "",
        "## Time per objective evaluation",
        "",
        "Medians over all repetitions, in milliseconds. `solver` is time inside",
        "`deSolve::ode` / `rxode2::rxSolve`, `r_side` the remainder. Ratio is head/base.",
        "",
        md_table(timing_out),
        "",
        "## Setup per estimate() call (not hot path)",
        "",
        "Time of an `estimate()` call minus its objective evaluations, in seconds:",
        "lowering, experiment preparation and the unprepared first evaluation. The",
        "first call in a fresh R process also compiles the model; later calls reuse",
        "the session cache. First-call values come from one warm-up per round and",
        "are rough estimates.",
        "",
        md_table(setup),
        "",
        "## Calls per objective evaluation that differ",
        "",
        "Functions of the compphysiol namespace whose number of calls per objective",
        "evaluation differs between base and head. Renamed or new functions appear here",
        "as well; every other entry needs an explanation.",
        "",
        md_table(counts_out),
        ""
    ), collapse = "\n")
}

hp_driver <- function(opts) {
    script <- hp_script_path()
    head <- normalizePath(opts$head)
    base <- hp_resolve_base(opts$base, head)
    on.exit(base$cleanup(), add = TRUE)
    head_rev <- hp_revision(head)
    base_rev <- hp_revision(base$path)
    if (!is.null(base$ref)) base_rev$branch <- base$ref
    base_rev$label <- paste0(gsub("/", "-", base_rev$branch), "-", base_rev$sha)

    message("Hot-path benchmark: ", head_rev$label, " vs ", base_rev$label)
    base_runs <- list()
    head_runs <- list()
    for (round in seq_len(opts$rounds)) {
        order <- if (round %% 2L) c("base", "head") else c("head", "base")
        for (side in order) {
            path <- if (side == "base") base$path else head
            run <- hp_run_worker(script, "timing", path, opts$quick, side)
            if (side == "base") base_runs[[round]] <- run else head_runs[[round]] <- run
        }
    }
    base_counts <- hp_run_worker(script, "counts", base$path, opts$quick, "base")
    head_counts <- hp_run_worker(script, "counts", head, opts$quick, "head")

    timing <- hp_timing_table(base_runs, head_runs)
    setup <- hp_setup_table(base_runs, head_runs)
    counts <- hp_count_diff(base_counts, head_counts)
    report <- hp_markdown(timing, setup, counts, base_rev, head_rev, head_runs[[1]]$settings,
                          head_runs[[1]]$versions, opts$rounds, opts$quick)

    out_dir <- file.path(head, opts$out)
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    file <- file.path(out_dir, sprintf("%s_%s_vs_%s.md", format(Sys.Date()), head_rev$label, base_rev$label))
    writeLines(report, file)
    cat(report, "\n")
    message("Report written to ", file)
    invisible(file)
}

# ---------------------------------------------------------------------------

if (!interactive()) {
    opts <- hp_args()
    if (is.null(opts$worker)) hp_driver(opts) else hp_worker(opts$worker)
}
