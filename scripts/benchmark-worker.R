# IRTC - GPL-2.0-or-later
# Each invocation reads one fixed fixture and loads one isolated installation.
Sys.setenv(LANGUAGE = "en")
options(irtc.lang = "en")
args <- commandArgs(TRUE)
lib <- normalizePath(args[1], mustWork = TRUE)
library(IRTC, lib.loc = lib)
stopifnot(identical(normalizePath(find.package("IRTC")), normalizePath(file.path(lib, "IRTC"))))
job <- readRDS(args[2])
set.seed(904)
invisible(gc())
elapsed <- system.time({
    m <- do.call(irtc.mml.2pl, job)
}, gcFirst = FALSE)
accuracy <- m$accuracy_report
metric <- function(x) if (is.null(x)) NA_real_ else unname(x["p95"])
scores <- function(person, pattern) as.matrix(person[grep(pattern, names(person))])
values <- list(deviance = m$deviance, a = as.numeric(m$B), xsi = m$xsi$xsi,
               beta = m$beta, variance = unlist(m$variance), eap = scores(m$person, "^EAP"),
               sd = scores(m$person, "^SD.EAP"), reliability = m$EAP.rel,
               criteria = unlist(m$ic[c("AIC", "BIC", "aBIC")]))
stopifnot(length(values$eap) > 0L, length(values$sd) > 0L,
          all(is.finite(unlist(values))), is.finite(elapsed[["elapsed"]]))
correlations <- cov2cor(m$variance)
row <- data.frame(
    engine = m$routing$engine, threads_requested = job$control$n_threads,
    threads_configured = m$control$n_threads, nodes = m$nnodes,
    input_patterns = m$routing$n_patterns, iterations = m$iter,
    predicted_step_speedup = m$routing$predicted_speedup,
    max_abs_correlation = max(abs(correlations[upper.tri(correlations)])),
    converged = m$converged, termination = m$termination_reason,
    tolerance = m$control$conv, deviance = m$deviance,
    AIC = m$ic$AIC, BIC = m$ic$BIC,
    elapsed_s = elapsed[["elapsed"]], cpu_s = sum(elapsed[1:2]),
    verified = if (is.null(accuracy)) NA else accuracy$met,
    kept = if (is.null(accuracy)) m$nnodes else accuracy$nodes_kept,
    verification_eap_p95 = metric(accuracy$eap_abs),
    verification_deviance_p95 = metric(accuracy$deviance_rel)
)
saveRDS(list(row = row, values = values), args[3], compress = FALSE)
