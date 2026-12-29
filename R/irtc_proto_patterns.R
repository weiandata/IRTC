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

# Target at most 4 MiB of doubles per prior block (at least one column).
irtc_pattern_capacity <- function(nodes) {
  max(1, floor(4 * 1024^2 / (8 * nodes)))
}

# Shared by EM, final scoring and both verification passes. A pattern is
# always identified on the entire sample before assigning it to a block.
irtc_proto_inputs <- function(gridx, x, a, b, maxK, Sigma, group0, gmean, Y, beta,
                              capacity = irtc_pattern_capacity(nrow(gridx))) {
  if (is.null(Y) && !is.list(Sigma)) {
    # A weights-only design has a single prior regardless of case weights.
    inputs <- list(pattern = integer(length(group0)), n_patterns = 1L,
                   gw = matrix(.mvn_grid_mass(gridx, Sigma), ncol = 1L))
  } else {
    if (is.null(Y)) {
      groups <- unique(group0)
      patt <- list(pattern = match(group0, groups) - 1L, group = groups,
                   mu = gmean[groups + 1L, , drop = FALSE])
    } else {
      patt <- irtc_proto_build_patterns(Y %*% beta, group0)
    }
    factors <- lapply(if (is.list(Sigma)) Sigma else list(Sigma), chol)
    d <- ncol(gridx)
    precision <- vapply(factors, function(f) as.vector(chol2inv(f)), numeric(d^2))
    dim(precision) <- c(d^2, length(factors))
    constant <- vapply(factors, function(f) {
      d * log(2 * pi) + 2 * sum(log(diag(f)))
    }, numeric(1))
    inputs <- list(pattern = patt$pattern, n_patterns = nrow(patt$mu),
                   gridx = gridx, mu = patt$mu, groups = patt$group,
                   precision = precision, constant = constant, gw = NULL)
    if (inputs$n_patterns <= capacity) {
      inputs$gw <- irtc_proto_mass(inputs, seq_len(inputs$n_patterns))
    }
  }
  inputs$capacity <- capacity
  block <- maxK * length(x)
  probs <- numeric(length(a) * block)
  for (j in seq_along(a)) {
    probs[(j - 1L) * block + seq_len(block)] <- irtc_proto_item_probs(a[j], b[j, ], x, maxK)
  }
  inputs$probs <- probs
  inputs
}

irtc_proto_mass <- function(inputs, ids) {
  if (!is.null(inputs$gw)) return(inputs$gw[, ids, drop = FALSE])
  irtc_rcpp_pattern_mass(inputs$gridx, inputs$mu, inputs$groups,
                         inputs$precision, inputs$constant, ids)
}

# The native kernel uses zero-based local pattern indices. Partition once
# by pattern, not by respondent, so repeated means share one prior column.
irtc_proto_estep <- function(resp, dimj0, inputs, coord, w, group0, G, x,
                             maxK, n_threads, want_eap, keep = NULL,
                             occupancy = FALSE, measure_keep = NULL) {
  prune <- !is.null(keep) && length(keep) < nrow(coord)
  measure <- length(measure_keep) > 0L && length(measure_keep) < nrow(coord)
  if (prune) coord <- coord[keep, , drop = FALSE]
  run <- function(r, gw, pat, weights, groups) {
    if (prune) gw <- gw[keep, , drop = FALSE]
    irtc_rcpp_proto_estep(r, dimj0, inputs$probs, coord, gw, pat,
        weights, groups, G, x, length(x), maxK, n_threads, want_eap, occupancy)
  }
  omitted <- function(gw) {
    1 - vapply(seq_len(ncol(gw)), function(j) sum(gw[measure_keep, j]), numeric(1))
  }
  if (!is.null(inputs$gw)) {
    ans <- run(resp, inputs$gw, inputs$pattern, w, group0)
    if (measure) dropped <- omitted(inputs$gw)
  } else {
    width <- inputs$capacity
    blocks <- split(seq_len(nrow(resp)), inputs$pattern %/% width)
    if (measure) dropped <- numeric(inputs$n_patterns)
    if (want_eap) {
      eap <- matrix(0, nrow(resp), ncol(coord))
      sd_eap <- matrix(0, nrow(resp), ncol(coord))
    }
    for (k in seq_along(blocks)) {
      rows <- blocks[[k]]
      offset <- (k - 1L) * width
      ids <- seq.int(offset + 1, min(offset + width, inputs$n_patterns))
      gw <- irtc_proto_mass(inputs, ids)
      if (measure) dropped[ids] <- omitted(gw)
      part <- run(resp[rows, , drop = FALSE], gw,
                  as.integer(inputs$pattern[rows] - offset), w[rows], group0[rows])
      if (k == 1L) {
        ans <- part
      } else {
        for (field in c("deviance", "wsum", "nik", "M2", "nodeocc")) {
          ans[[field]] <- ans[[field]] + part[[field]]
        }
      }
      if (want_eap) {
        eap[rows, ] <- part$eap
        sd_eap[rows, ] <- part$eapsd
      }
    }
    if (want_eap) {
      ans$eap <- eap
      ans$eapsd <- sd_eap
    }
  }
  ans$prior_mass_dropped <- if (measure) {
    max(0, sum(w * dropped[inputs$pattern + 1L]) / sum(w))
  } else 0
  ans
}
