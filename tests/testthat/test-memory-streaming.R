# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later

test_that("prior kernel checks block indices and handles vanishing density", {
    mass <- function(group = 0L, id = 1L, center = matrix(0)) {
        IRTC:::irtc_rcpp_pattern_mass(matrix(-1:1), center, group, matrix(1), 0, id)
    }
    expect_error(mass(center = matrix(1:2)), "dimensions")
    expect_error(mass(id = 2L), "pattern index")
    expect_error(mass(group = -1L), "group index")
    expect_equal(mass(center = matrix(1e200)), matrix(1 / 3, 3))
})

test_that("conditional blocks match a full grid including pruned mass and occupancy", {
    set.seed(181)
    x <- seq(-3, 3, length.out = 7)
    coord <- as.matrix(expand.grid(0:6, 0:6))
    grid <- matrix(x[coord + 1L], ncol = 2)
    n <- 67L
    y <- matrix(sample(0:7, n, TRUE) / 10)
    g <- sample(0:1, n, TRUE)
    w <- rep(c(0, 1, 2, 3), length.out = n)
    r <- matrix(sample(c(0:2, NA_integer_), 6 * n, TRUE), n)
    sig <- list(matrix(c(1, .45, .45, 1), 2), diag(c(1.2, .8)))
    beta <- matrix(c(.6, -.25), 1)
    make <- function(size) {
        IRTC:::irtc_proto_inputs(grid, x, rep(1, 6), matrix(rep(c(-1, 1), each = 6), 6),
            3, sig, g, NULL, y, beta, capacity = size)
    }
    full <- make(n)
    blocks <- make(3)
    expect_null(blocks$gw)
    expect_gt(blocks$n_patterns, 3)
    for (j in seq_len(ncol(full$gw))) {
        i <- match(j - 1, full$pattern)
        z <- sweep(grid, 2, (y %*% beta)[i, ])
        density <- exp(-rowSums((z %*% solve(sig[[g[i] + 1L]])) * z) / 2)
        expect_equal(full$gw[, j], density / sum(density), tolerance = 1e-13)
    }
    run <- function(input, nt, keep = NULL, measure = NULL, score = TRUE) {
        IRTC:::irtc_proto_estep(r, rep(0:1, 3), input, coord, w, g, 2L, x,
            3L, nt, score, keep, occupancy = TRUE, measure_keep = measure)
    }
    occ <- run(full, 1)$nodeocc
    keep <- IRTC:::irtc_proto_keep(full, occ, .05)
    expect_lt(length(keep), nrow(grid))
    expect_identical(IRTC:::irtc_proto_keep(blocks, occ, .05), keep)
    for (nt in 1:2) {
        for (size in c(1, 3, 7)) {
            short <- make(size)
            expect_equal(run(short, nt, keep), run(full, nt, keep), tolerance = 1e-11)
            expect_equal(run(short, nt, measure = keep), run(full, nt, measure = keep),
                         tolerance = 1e-11)
            expect_equal(run(short, nt, score = FALSE), run(full, nt, score = FALSE),
                         tolerance = 1e-11)
        }
    }
    omitted <- colSums(full$gw[-keep, , drop = FALSE])[full$pattern + 1L]
    expect_equal(run(blocks, 2, measure = keep)$prior_mass_dropped,
                 weighted.mean(omitted, w), tolerance = 1e-12)
})

test_that("actual EM and verification cross the block limit without dropping rows", {
    set.seed(182)
    n <- 120L
    dim_of <- rep(1:3, 3)
    y <- matrix(seq(-1, 1, length.out = n))
    r <- matrix(rbinom(n * 9, 1, plogis(y)), n)
    g <- rep(c("B", "A"), n / 2)
    w <- rep(1:3, n / 3)
    z <- IRTC:::irtc_mml_fast_proto(r, dim_of, Q = 17, group = g, Y = y,
        maxiter = 3L, pweights = w, fast = TRUE, burnin = 1, want_eap = TRUE)
    input <- IRTC:::irtc_verify_inputs(dim_of, z, 17, 2, seq_len(n))
    expect_null(input$gw)
    expect_gt(input$n_patterns, input$capacity)
    expect_lte(input$capacity * 17^3 * 8, 4 * 1024^2)
    expect_equal(IRTC:::irtc_pattern_capacity(1024^2), 1)
    ref <- IRTC:::irtc_proto_estep_at(r, dim_of, z, 17, 2)
    expect_equal(ref$dev, z$deviance, tolerance = 1e-11)
    expect_equal(ref$eap, z$eap, tolerance = 1e-11)
    expect_equal(ref$sd, z$eap_sd, tolerance = 1e-11)
    expect_equal(sum(ref$nik), 9 * n)
    expect_true(is.finite(z$prior_mass_dropped))
    expect_gt(z$nodes_kept, 0)
})

test_that("group-only prior mapping works in arbitrary sample order", {
    x <- -2:2
    g <- c(2L, 0L, 2L)
    inputs <- IRTC:::irtc_proto_inputs(matrix(x), x, 1, matrix(0), 2,
        rep(list(matrix(1)), 3), g, matrix(c(0, 1, -1)), NULL, NULL)
    expect_identical(inputs$pattern, c(0L, 1L, 0L))
    expect_equal(inputs$gw[, 1], dnorm(x + 1) / sum(dnorm(x + 1)))
    expect_equal(inputs$gw[, 2], dnorm(x) / sum(dnorm(x)))
})
