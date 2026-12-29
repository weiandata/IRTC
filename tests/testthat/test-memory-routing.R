# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later

test_that("routing compares both working sets before the speed heuristic", {
    decide <- IRTC:::irtc_route_decide
    r <- decide("auto", 85035, 10, 3, 21, 2, TRUE, TRUE, 85035, 16)
    expect_equal(r$predicted_mem_gb, 85035 * 21^3 * 8 / 1024^3)
    expect_gt(r$predicted_grid_gb, 5 * r$predicted_mem_gb)
    expect_lt(r$predicted_streaming_gb, 1)
    expect_equal(r$pattern_block_size, 56)
    expect_identical(r$engine, "streaming")
    expect_equal(r$memory_budget_gb, 16)

    tight <- decide("auto", 2e4, 4, 1, 21, 2, TRUE, mem_budget_gb = .01)
    expect_lt(tight$predicted_speedup, 1)
    expect_lt(tight$predicted_mem_gb, tight$memory_budget_gb)
    expect_identical(tight$engine, "streaming")
    tiny <- decide("auto", 1, 1, 1, 21, 2, TRUE, mem_budget_gb = 3e-6, fast = TRUE)
    expect_match(tiny$reason, "streaming exceeds")
    grid <- decide("auto", 2e4, 4, 1, 21, 2, FALSE)
    expect_true(is.na(grid$predicted_streaming_gb))
    expect_true(is.na(grid$pattern_block_size))
})

test_that("huge grids fail before expansion in both engines and fixed-slope fits", {
    x <- matrix(rep(0:1, 250), 50)
    for (method in c("auto", "grid", "streaming")) {
        expect_error(irtc.mml.2pl(x, Q = diag(10), verbose = FALSE, method = method),
                     "E409", class = "irtc_error_estimation")
    }
    expect_error(irtc.mml(x, Q = diag(10), verbose = FALSE), "E409")
    expect_error(IRTC:::irtc_grid_memory_guard(1, Inf, 10), "E409")
    expect_error(IRTC:::irtc_grid_memory_guard(1, 2^31, 1, budget_gb = Inf), "E409")
})

test_that("public fits report actual quadrature dimensions and prior counts", {
    set.seed(413)
    x <- matrix(sample(0:1, 720, TRUE), 120, 6)
    q <- diag(2)[rep(1:2, 3), ]
    grid <- as.matrix(expand.grid(-2:2, -2:2))
    fit <- function(control, ...) {
        irtc.mml.2pl(x, Q = q, verbose = FALSE, control = c(control, list(maxiter = 1)), ...)
    }
    for (ctrl in list(list(nodes = grid), list(snodes = 32, QMC = FALSE))) {
        f <- fit(ctrl)
        expected <- if (is.null(ctrl$nodes)) 32 else 25
        expect_equal(f$nnodes, expected)
        expect_identical(f$routing$engine, "grid")
        expect_equal(f$routing$predicted_mem_gb, nrow(x) * expected * 8 / 1024^3)
    }
    w <- fit(list(), method = "streaming", pweights = seq_len(nrow(x)))
    expect_equal(w$routing$n_patterns, 1)
    g <- fit(list(), method = "streaming", group = rep(c("z", "a"), 60),
             Y = matrix(rep(1:3, 40)))
    expect_equal(g$routing$n_patterns, 6)
    expect_equal(g$routing$pattern_block_size, 6)
})
