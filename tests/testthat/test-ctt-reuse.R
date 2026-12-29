# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later

## Rebuild each subset independently, as in the original implementation.
ctt_reference <- function(x, weights = NULL) {
    w <- IRTC:::irtc_prep_case_weights(weights, nrow(x))
    alpha <- function(z) {
        k <- ncol(z)
        if (k < 2L) return(NA_real_)
        pw <- IRTC:::irtc_prep_case_weights(w, nrow(z))
        s <- IRTC:::irtc_weighted_cov(z, pw)
        if (is.null(s)) {
            keep <- complete.cases(z)
            if (sum(keep) < 3L) return(NA_real_)
            s <- IRTC:::irtc_weighted_cov(z[keep, , drop = FALSE], pw[keep])
        }
        if (is.null(s) || !is.finite(sum(s)) || sum(s) <= 0) return(NA_real_)
        round(k / (k - 1) * (1 - sum(diag(s)) / sum(s)), 4)
    }
    c(alpha(x), vapply(seq_len(ncol(x)), function(j) {
        alpha(x[, -j, drop = FALSE])
    }, numeric(1L)))
}

test_that("alpha and every deletion agree with separate pairwise calculations", {
    set.seed(143)
    x <- matrix(sample(0:3, 600, replace = TRUE), 100, 6)
    colnames(x) <- letters[1:6]
    x[sample.int(length(x), 60)] <- NA
    for (w in list(NULL, 7, runif(100), rep(c(0, 1, 1e8, 1e-8), 25))) {
        ans <- irtc_ctt(x, weights = w)
        expect_identical(c(ans$alpha, ans$items$alpha_if_deleted),
                         ctt_reference(x, w))
    }
    s <- cov(x, use = "pairwise.complete.obs")
    expect_equal(irtc_ctt(x)$alpha, round(6 / 5 * (1 - sum(diag(s)) / sum(s)), 4))
    expect_true(all(is.na(irtc_ctt(x[, 1:2])$items$alpha_if_deleted)))
})

test_that("unsupported pairs do not invalidate usable deletions", {
    x <- cbind(a = c(0, 1, 2, NA, NA, NA), b = c(NA, NA, NA, 0, 1, 2),
               c = rep(0:2, 2), d = c(0, 1, 0, 1, 0, 1))
    for (w in list(NULL, c(0, 0, 0, 2, 2, 2), c(1, 2, 3, 3, 2, 1))) {
        ans <- irtc_ctt(x, weights = w)
        expect_identical(c(ans$alpha, ans$items$alpha_if_deleted),
                         ctt_reference(x, w))
        expect_true(is.finite(ans$items$alpha_if_deleted[1]))
        expect_true(is.na(ans$alpha))
    }
    ## Three complete rows can still have too little total weight.
    x[1:3, 2] <- 0:2
    w <- c(0.1, 0.2, 0.3, 1, 2, 3)
    ans <- irtc_ctt(x, weights = w)
    expect_identical(c(ans$alpha, ans$items$alpha_if_deleted), ctt_reference(x, w))
})

test_that("deletion retains summation order at cancellation and rounding ties", {
    a <- rep(c(-1, 1), 4)
    b <- rep(c(-1, -1, 1, 1), 2)
    target <- 0.45675
    r <- target / (2 - target)
    for (z in list(-a, -a + b * 1e-6, a * r + sqrt(1 - r^2) * b,
                   rep(0, 8), rep(NA_real_, 8))) {
        for (scale in c(0, 2, 1e10)) {
            x <- cbind(large = scale * b, a = a, z = z)
            ans <- irtc_ctt(x)
            expect_identical(c(ans$alpha, ans$items$alpha_if_deleted),
                             ctt_reference(x))
        }
    }
})

test_that("regular CTT builds one covariance matrix regardless of item count", {
    ## Local wrappers leave the package namespace and other tests untouched.
    env <- new.env(parent = asNamespace("IRTC"))
    env$ctt <- IRTC::irtc_ctt
    env$irtc_ctt_alpha <- IRTC:::irtc_ctt_alpha
    environment(env$ctt) <- environment(env$irtc_ctt_alpha) <- env
    calls <- 0L
    env$irtc_weighted_cov <- function(...) {
        calls <<- calls + 1L
        IRTC:::irtc_weighted_cov(...)
    }
    x <- matrix(rep(0:2, 60), 30, dimnames = list(NULL, letters[1:6]))
    expect_equal(env$ctt(x)$alpha, 1)
    expect_identical(calls, 1L)
})
