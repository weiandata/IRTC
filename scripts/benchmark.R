# IRTC - GPL-2.0-or-later
# Rscript --vanilla scripts/benchmark.R [quick|full|legacy] [output] [repeats] [tarball]
Sys.setenv(LANGUAGE = "en")

# Generate once per case. The legacy case preserves the original seed,
# sampled rows, Q matrix, nodes and automatic routing.
fixture <- function(name) {
    if (name == "legacy") {
        sample_data <- new.env()
        data("data.sim.rasch", package = "IRTC", envir = sample_data)
        set.seed(1)
        source_rows <- sample_data$data.sim.rasch
        x <- source_rows[sample(seq_len(nrow(source_rows)), 2000), 1:30]
        d <- 3L
        q <- 15L
        y <- NULL
    } else {
        set.seed(910)
        stress <- name %in% c("repeated", "continuous", "large")
        d <- if (stress) 3L else 2L
        q <- 21L
        n <- if (name == "large") 2000L else 500L
        items <- if (stress) 12L else 8L
        y <- if (stress) matrix(if (name == "repeated") rep(1:5, length.out = n) else seq_len(n))
        if (stress) y <- scale(y)
        sigma <- matrix(.3, d, d)
        diag(sigma) <- 1
        latent <- matrix(rnorm(n * d), n) %*% chol(sigma)
        if (stress) latent <- latent + y %*% matrix(c(.3, -.4, .25), 1L)
        x <- sapply(seq_len(items), function(j) {
            rbinom(n, 1, plogis(latent[, (j - 1L) %% d + 1L] - (j - items / 2) / 4))
        })
        colnames(x) <- paste0("I", seq_len(items))
    }
    list(resp = x, Q = diag(d)[rep(seq_len(d), length.out = ncol(x)), , drop = FALSE],
         Y = y, verbose = FALSE, control = list(nodes = seq(-5, 5, length.out = q)))
}

plan <- function(profile) {
    if (!profile %in% c("quick", "full", "legacy")) stop("Unknown profile")
    cases <- function(id, method, threads, fast = FALSE, budget = NA_integer_) {
        data.frame(id = id, requested_engine = method, threads = threads, fast = fast,
                   budget = budget, stringsAsFactors = FALSE)
    }
    quick <- rbind(cases("paired", "grid", 1L), cases("paired", "streaming", 1:2),
                   cases("paired", "auto", 1L))
    legacy <- rbind(cases("legacy", "auto", 1:2), cases("legacy", "auto", 2L, TRUE))
    switch(profile, quick = quick, legacy = legacy,
           full = rbind(quick, legacy,
                        cases(c("repeated", "continuous", "large"), "streaming", 1L, budget = 2L)))
}

run_command <- function(exe, args) {
    status <- system2(exe, shQuote(args))
    if (status != 0L) stop("Command failed: ", exe, " (", status, ")")
}

install_candidate <- function(tarball, lib) {
    r <- file.path(R.home("bin"), "R")
    if (is.null(tarball)) {
        root <- getwd()
        on.exit(setwd(root))
        setwd(dirname(lib))
        run_command(r, c("CMD", "build", root))
        tarball <- list.files(pattern = "^IRTC_.*[.]tar[.]gz$", full.names = TRUE)
    }
    if (length(tarball) != 1L || !file.exists(tarball)) stop("Expected one source package")
    dir.create(lib)
    run_command(r, c("CMD", "INSTALL", "-l", lib, tarball))
    .libPaths(c(lib, .libPaths()))
    invisible(normalizePath(tarball))
}

measure <- function(job, lib, python) {
    input <- tempfile()
    output <- tempfile()
    rss <- tempfile()
    saveRDS(job, input, compress = FALSE)
    run_command(python, c("scripts/benchmark.py", rss, file.path(R.home("bin"), "Rscript"),
                          "--vanilla", "scripts/benchmark-worker.R", lib, input, output))
    fit <- readRDS(output)
    fit$row$peak_bytes <- scan(rss, quiet = TRUE, nmax = 1L)
    fit$row$peak_mib <- fit$row$peak_bytes / 1024^2
    fit
}

# Only compare identical data, engine, approximation mode and iteration policy.
compare_fit <- function(fit, ref) {
    keys <- c("engine", "iterations", "converged", "termination", "nodes",
              "tolerance", "kept", "verified")
    if (!identical(fit$row[keys], ref$row[keys])) stop("Inconsistent fitting outcomes")
    delta <- mapply(function(x, y) {
        if (!identical(dim(x), dim(y)) || length(x) != length(y)) stop("Different shapes")
        max(c(0, abs(x - y)))
    }, fit$values, ref$values)
    if (any(!is.finite(delta)) || any(delta > 1e-6)) {
        stop("Numerical drift in ", paste(names(delta)[delta > 1e-6], collapse = ", "))
    }
    as.data.frame(as.list(setNames(delta, paste0("diff_", names(delta)))))
}

benchmark <- function(args) {
    profile <- if (length(args)) args[1L] else "quick"
    schedule <- plan(profile)
    path <- if (length(args) >= 2L) args[2L] else tempfile("run-", tmpdir = "scripts/benchmark-results")
    repeats <- if (length(args) >= 3L) args[3L] else "3"
    if (length(args) > 4L || !grepl("^[1-9][0-9]{0,3}$", repeats)) stop("Invalid arguments")
    if (file.exists(path) && (!dir.exists(path) || length(list.files(path, all.files = TRUE, no.. = TRUE)))) {
        stop("Choose a new or empty output directory")
    }
    python <- Sys.which(c("python3", "python"))
    if (!any(nzchar(python))) stop("Python 3 is required to measure process peak memory")
    python <- unname(python[which(nzchar(python))[1L]])
    Sys.setenv(OPENBLAS_NUM_THREADS = 1, MKL_NUM_THREADS = 1,
               VECLIB_MAXIMUM_THREADS = 1, OMP_NUM_THREADS = 1)
    lib <- file.path(tempdir(), "bench-lib")
    archive <- install_candidate(if (length(args) == 4L) args[4L], lib)
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    message("Benchmark output: ", normalizePath(path, mustWork = TRUE))
    capture.output(list(profile = profile, package = as.character(packageVersion("IRTC")),
                        source = basename(archive), archive_md5 = unname(tools::md5sum(archive)),
                        session = sessionInfo()),
                   file = file.path(path, "environment.txt"))
    inputs <- lapply(unique(schedule$id), fixture)
    names(inputs) <- unique(schedule$id)
    results <- list()
    refs <- list()
    for (i in seq_len(as.integer(repeats))) {
        order <- seq_len(nrow(schedule))
        if (i %% 2L == 0L) order <- rev(order)
        for (j in order) {
            spec <- schedule[j, ]
            job <- inputs[[spec$id]]
            job$method <- spec$requested_engine
            job$control$n_threads <- spec$threads
            job$control$fast <- spec$fast
            fixed <- !is.na(spec$budget)
            if (fixed) job$control$maxiter <- spec$budget
            fit <- measure(job, lib, python)
            r <- fit$row
            if (fixed && r$iterations != spec$budget) stop("Unexpected iteration count")
            if (!fixed && !r$converged) stop("Did not converge: ", spec$id, " ", r$engine)
            if (spec$fast && !isTRUE(r$verified)) stop("Fast fit failed accuracy verification")
            key <- paste(spec$id, r$engine, spec$fast, spec$budget)
            if (is.null(refs[[key]])) refs[[key]] <- fit
            delta <- compare_fit(fit, refs[[key]])
            row <- data.frame(case = spec$id, repetition = i, N = nrow(job$resp),
                items = ncol(job$resp), dimensions = ncol(job$Q), requested_engine = job$method,
                fast = spec$fast, mode = if (fixed) "fixed" else "convergence",
                reference_threads = refs[[key]]$row$threads_configured, r, delta)
            results[[length(results) + 1L]] <- row
            print(row[c("case", "engine", "fast", "threads_configured", "iterations",
                        "converged", "elapsed_s", "peak_mib", "deviance")], row.names = FALSE)
        }
    }
    runs <- do.call(rbind, results)
    summary <- aggregate(cbind(elapsed_s, cpu_s, peak_mib, iterations, deviance) ~
        case + requested_engine + engine + threads_configured + fast + mode + converged,
        runs, median)
    write.csv(runs, file.path(path, "runs.csv"), row.names = FALSE)
    write.csv(summary, file.path(path, "medians.csv"), row.names = FALSE)
    print(summary, row.names = FALSE)
}

if (sys.nframe() == 0L) benchmark(commandArgs(TRUE))
