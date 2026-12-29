# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## SP5.3: calibrated controlled-accuracy quadrature helpers.

# Keep-set calibrated to a mass budget eps. Importance combines normalized prior
# (per pattern) with normalized aggregate posterior occupancy (protects extreme
# responders' low-prior/high-likelihood nodes). Each pattern retains >= 1-eps of
# its combined mass; the union is returned (so small/special groups are not masked).
irtc_calibrate_keep <- function(gw, counts, postocc = NULL, eps = 1e-3) {
  gw <- as.matrix(gw); TP <- nrow(gw); npat <- ncol(gw)
  po <- if (is.null(postocc) || sum(postocc) <= 0) numeric(TP) else postocc / sum(postocc)
  keep <- logical(TP)
  for (k in seq_len(npat)) {
    imp <- gw[, k] / sum(gw[, k]) + po                 # prior(pattern k) + posterior
    ord <- order(imp)                                   # ascending: smallest first
    cum <- cumsum(imp[ord]) / sum(imp)
    drop_k <- ord[cum <= eps]                           # drop smallest mass up to eps
    kp <- rep(TRUE, TP); kp[drop_k] <- FALSE
    keep <- keep | kp                                   # union across patterns
  }
  which(keep)
}

# Every pattern votes on the same full grid. Take the union across all
# blocks before evaluating any respondent on the pruned grid.
irtc_proto_keep <- function(inputs, postocc, eps) {
  if (!is.null(inputs$gw)) return(irtc_calibrate_keep(inputs$gw, NULL, postocc, eps))
  keep <- logical(nrow(inputs$gridx))
  for (start in seq.int(1L, inputs$n_patterns, by = inputs$capacity)) {
    ids <- seq.int(start, min(start + inputs$capacity - 1, inputs$n_patterns))
    gw <- irtc_proto_mass(inputs, ids)
    keep[irtc_calibrate_keep(gw, NULL, postocc, eps)] <- TRUE
    if (all(keep)) break
  }
  which(keep)
}

# Stratified verification sample: ordinary, small groups, high-weight, extreme
# responders (near 0/perfect score), high-missingness. Fixed seed -> reproducible.
irtc_verify_sample <- function(resp, group = NULL, pweights = NULL, n = 3000, seed = 1) {
  N <- nrow(resp)
  if (length(n) != 1L || !is.finite(n) || n < 1) {
    irtc_stop(code="E414", en="verify_n must be positive.", zh="verify_n \u5fc5\u987b\u4e3a\u6b63\u6570\u3002",
              fix_en="Choose a verification sample size of at least one.",
              fix_zh="\u8bf7\u81f3\u5c11\u62bd\u53d6\u4e00\u4eba\u3002", class="irtc_error_estimation")
  }
  old_seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (is.null(old_seed)) {
      rm(".Random.seed", envir = .GlobalEnv)
    } else {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    }
  })
  set.seed(seed)
  score <- rowMeans(resp, na.rm = TRUE); miss <- rowMeans(is.na(resp))
  strata <- rep("ordinary", N)
  strata[score <= stats::quantile(score, 0.02, na.rm = TRUE)] <- "extreme_low"
  strata[score >= stats::quantile(score, 0.98, na.rm = TRUE)] <- "extreme_high"
  if (any(miss > 0)) strata[miss >= stats::quantile(miss[miss > 0], 0.9)] <- "high_missing"
  if (!is.null(group)) for (g in unique(group))
    if (sum(group == g) < 0.05 * N) strata[group == g] <- paste0("group_", g)
  if (!is.null(pweights) && max(pweights) > min(pweights)) {
    cutoff <- stats::quantile(pweights, 0.99)
    strata[pweights > min(pweights) & pweights >= cutoff] <- "high_weight"
  }
  # Keep the stratified design. Filling unused tail quotas with ordinary
  # records would dilute the tail errors this check is meant to detect.
  idx <- seq_len(N)
  if (n < N) {
    pools <- split(idx, factor(strata, levels = unique(strata)))
    if (n < length(pools)) {
      pools <- pools[order(names(pools) != "high_weight", lengths(pools))]
    }
    quota <- as.integer(n) %/% length(pools)
    extra <- as.integer(n) %% length(pools)
    idx <- unlist(lapply(seq_along(pools), function(k) {
      si <- pools[[k]]
      take <- min(length(si), quota + as.integer(k <= extra))
      si[sample.int(length(si), take)]
    }), use.names = FALSE)
  }
  list(idx = idx, strata = strata[idx])
}

# Keep original row indices when verifying a stratified subset.
irtc_verify_inputs <- function(dim_of, fit, Q, maxK, rows) {
  x <- fit$nodes
  Q <- length(x)
  D <- max(dim_of)
  coord <- as.matrix(do.call(expand.grid, rep(list(seq_len(Q) - 1L), D)))
  storage.mode(coord) <- "integer"
  gridx <- matrix(x[coord + 1L], ncol = D)
  group0 <- if (is.null(fit$group)) integer(length(rows)) else fit$group[rows] - 1L
  Y <- if (!is.null(fit$Y)) fit$Y[rows, , drop = FALSE]
  inputs <- irtc_proto_inputs(gridx, x, fit$a, fit$b, maxK, fit$Sigma, group0,
                              fit$gmean, Y, fit$beta)
  inputs$coord <- coord
  inputs$group0 <- group0
  inputs$w <- fit$pweights[rows]
  inputs
}

irtc_proto_estep_at <- function(resp, dim_of, fit, Q, maxK, keep = NULL,
                                rows = seq_len(nrow(resp)), inputs = NULL) {
  storage.mode(resp) <- "integer"
  if (is.null(inputs)) inputs <- irtc_verify_inputs(dim_of, fit, Q, maxK, rows)
  E <- irtc_proto_estep(resp, as.integer(dim_of - 1L), inputs, inputs$coord,
                         inputs$w, inputs$group0, fit$G, fit$nodes, maxK,
                         1L, TRUE, keep)
  D <- max(dim_of)
  # The C++ kernel stores only the upper triangle, in row-major order.
  moments <- lapply(which(E$wsum > 0), function(g) {
    block <- matrix(E$M2[(g - 1) * D^2 + seq_len(D^2)], D, D, byrow = TRUE)
    block[lower.tri(block)] <- t(block)[lower.tri(block)]
    as.vector(block) / E$wsum[g]
  })
  list(dev = E$deviance, eap = E$eap, sd = E$eapsd, M2 = unlist(moments), nik = E$nik)
}

irtc_mstep_delta <- function(nik_full, nik_pruned, fit, maxK) {
  I <- length(fit$a); x <- fit$nodes; Q <- length(x)
  af <- array(nik_full, c(Q, maxK, I)); ap <- array(nik_pruned, c(Q, maxK, I))
  b <- if (is.matrix(fit$b)) fit$b else matrix(fit$b, I, maxK - 1)
  d <- numeric(0)
  for (j in 1:I) {
    step <- function(counts) {
      irtc_proto_mstep_item(fit$a[j], b[j, ], t(counts[, , j]), x, maxK,
                            slope_penalty = fit$regularization$slope_penalty,
                            slope_max = fit$regularization$slope_max)
    }
    mf <- step(af)
    mp <- step(ap)
    d <- c(d, abs(mf$a - mp$a), abs(mf$bvec - mp$bvec))
  }
  d
}

# Stratified, fixed-seed verified-error report: full vs pruned grid at final
# parameters; per-metric quantiles; met = all p95 within their tolerances.
irtc_proto_verify <- function(resp, dim_of, fit, Q, maxK, group = NULL, pweights = NULL,
                              verify_n = 3000, verify_seed = 1, tol = list()) {
  tol <- utils::modifyList(list(deviance = 1e-3, eap = 1e-2, moment = 1e-2, par = 1e-2), tol)
  if (is.null(group)) group <- fit$group
  if (is.null(pweights)) pweights <- fit$pweights
  s <- irtc_verify_sample(resp, group, pweights, verify_n, verify_seed)
  rr <- resp[s$idx, , drop = FALSE]
  inputs <- irtc_verify_inputs(dim_of, fit, Q, maxK, s$idx)
  ef <- irtc_proto_estep_at(rr, dim_of, fit, Q, maxK, inputs = inputs)
  ep <- irtc_proto_estep_at(rr, dim_of, fit, Q, maxK, keep = fit$keep, inputs = inputs)
  qq <- function(v) stats::setNames(as.numeric(stats::quantile(abs(v), c(.5, .95, 1))),
                                    c("median", "p95", "max"))
  out <- list(
    checked_n = length(s$idx), verify_seed = verify_seed, strata = unique(s$strata),
    deviance_rel = qq((ep$dev - ef$dev) / max(abs(ef$dev), 1e-8)),
    eap_abs      = qq(ep$eap - ef$eap),
    moment_abs   = qq(ep$M2 - ef$M2),
    par_change   = qq(irtc_mstep_delta(ef$nik, ep$nik, fit, maxK)),
    prior_mass_dropped = fit$prior_mass_dropped,
    node_fraction_dropped = 1 - fit$nodes_kept / fit$nodes_full,
    nodes_full = fit$nodes_full, nodes_kept = fit$nodes_kept, tol = tol)
  out$met <- unname(out$deviance_rel["p95"] <= tol$deviance &&
                    out$eap_abs["p95"] <= tol$eap &&
                    out$moment_abs["p95"] <= tol$moment &&
                    out$par_change["p95"] <= tol$par)
  if (!out$met)
    warning("accuracy verification did not meet tolerance; see accuracy_report.", call. = FALSE)
  if (fit$nodes_kept / fit$nodes_full > 0.7)
    message("fast mode kept >70% of nodes; speed benefit is limited.")
  out
}
