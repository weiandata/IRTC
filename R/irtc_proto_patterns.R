# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## SP5.2 helpers: case-weight prep, unique (mu, group) pattern building, GLS beta.

# Validate & normalize case weights; return list(w, n_eff).
irtc_proto_prep_weights <- function(pweights, N) {
  if (is.null(pweights)) return(list(w = rep(1, N), n_eff = N))
  if (length(pweights) != N || any(!is.finite(pweights)) || any(pweights < 0) ||
      sum(pweights) <= 0)
    stop("pweights must be non-negative, finite, length N, not all zero.", call. = FALSE)
  w <- pweights * N / sum(pweights)                 # normalize to sum = N
  n_eff <- sum(w)^2 / sum(w^2)                       # Kish effective sample size
  if (max(w) / mean(w) > 50) warning("extreme case weights (max/mean > 50).", call. = FALSE)
  list(w = w, n_eff = n_eff)
}

# Build unique (mu, group) patterns. mu = N x D person means; group 0-based.
# Returns pattern (0-based length N) + the unique mu rows and groups.
irtc_proto_build_patterns <- function(mu, group, tol = 1e-8) {
  key <- paste(do.call(paste, c(as.data.frame(round(mu / tol) * tol), sep = "_")),
               group, sep = "|")
  u <- which(!duplicated(key))
  pat <- match(key, key[u]) - 1L                     # 0-based pattern index
  list(pattern = pat, mu = mu[u, , drop = FALSE], group = group[u])
}

# Weighted GLS of E[theta] (N x D) on Y (N x P) via QR; warns on rank deficiency.
irtc_proto_gls_beta <- function(Y, Etheta, w) {
  sw <- sqrt(w)
  qrY <- qr(sw * Y)
  if (qrY$rank < ncol(Y)) {
    aliased <- setdiff(seq_len(ncol(Y)), qrY$pivot[seq_len(qrY$rank)])
    warning(sprintf("collinear covariates (columns %s) are not identified.",
                    paste(aliased, collapse = ",")), call. = FALSE)
  }
  beta <- qr.coef(qrY, sw * Etheta)                  # P x D (NA rows for aliased cols)
  beta[is.na(beta)] <- 0
  matrix(beta, ncol = ncol(Etheta))
}

# Shared by EM, final scoring and both verification passes. Each prior
# column belongs to a (conditional mean, group) pattern.
irtc_proto_inputs <- function(gridx, x, a, b, maxK, Sigma, group0, gmean, Y, beta) {
  if (is.null(Y) && !is.list(Sigma)) {
    pattern <- integer(length(group0))
    gw <- matrix(.mvn_grid_mass(gridx, Sigma), ncol = 1L)
  } else {
    mu <- if (is.null(Y)) gmean[group0 + 1L, , drop = FALSE] else Y %*% beta
    patt <- irtc_proto_build_patterns(mu, group0)
    pattern <- patt$pattern
    gw <- vapply(seq_len(nrow(patt$mu)), function(k) {
      S <- if (is.list(Sigma)) Sigma[[patt$group[k] + 1L]] else Sigma
      .mvn_grid_mass(sweep(gridx, 2, patt$mu[k, ]), S)
    }, numeric(nrow(gridx)))
    dim(gw) <- c(nrow(gridx), nrow(patt$mu))
  }
  block <- maxK * length(x)
  probs <- numeric(length(a) * block)
  for (j in seq_along(a)) {
    probs[(j - 1L) * block + seq_len(block)] <- irtc_proto_item_probs(a[j], b[j, ], x, maxK)
  }
  list(pattern = pattern, gw = gw, probs = probs)
}

irtc_proto_dropped_mass <- function(inputs, keep, w) {
  if (length(keep) == nrow(inputs$gw)) return(0)
  dropped <- 1 - vapply(seq_len(ncol(inputs$gw)), function(k) {
    sum(inputs$gw[keep, k])
  }, numeric(1))
  max(0, sum(w * dropped[inputs$pattern + 1L]) / sum(w))
}
