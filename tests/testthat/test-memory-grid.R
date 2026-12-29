# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later

test_that("grid summaries match direct centered moments with unequal weights", {
    set.seed(71)
    h <- matrix(rexp(187), 17, dimnames = list(paste0("S", 1:17), NULL))
    h <- h / rowSums(h)
    nodes <- matrix(rnorm(33), 11)
    w <- rep(c(0, .5, 2, 4), length.out = nrow(h))
    p <- IRTC:::irtc_mml_person_posterior(rownames(h), nrow(h), w, NULL,
        NULL, 0, NULL, h, 3, nodes)
    for (j in 1:3) {
        x <- nodes[, j]
        mu <- apply(h, 1, function(row) sum(row * x))
        v <- rowSums(h * outer(mu, x, "-")^2)
        expect_equal(IRTC:::irtc_mml_person_EAP(h, x), mu, tolerance = 1e-13)
        expect_equal(p$person[[paste0("EAP.Dim", j)]], unname(mu))
        expect_equal(p$person[[paste0("SD.EAP.Dim", j)]], unname(sqrt(v)))
        overall <- weighted.mean(mu, w)
        expect_equal(p$M_post[j], overall)
        expect_equal(p$SD_post[j], sqrt(weighted.mean(v + (mu - overall)^2, w)))
    }
})

test_that("concentrated posteriors retain nonnegative centered variances", {
    x <- 1e8 + c(-1, 0, 1)
    h <- rbind(c(.25, .5, .25), c(0, 1, 0), c(0, .5, .5))
    mu <- IRTC:::irtc_mml_person_EAP(h, x)
    expect_equal(IRTC:::irtc_mml_person_SD_EAP(h, x, mu), c(sqrt(.5), 0, .5))
    p <- IRTC:::irtc_mml_person_posterior(1:3, 3, c(2, 1, 0), NULL, NULL,
        0, NULL, h, 1, matrix(x))
    expect_equal(p$SD_post, sqrt(1 / 3))
})

test_that("unit-prior likelihood preserves missing items and importance factors", {
    prob <- array(c(.8, .6, .2, .4, .4, .3, .6, .7), c(2, 2, 2))
    resp <- rbind(c(0, 1), c(1, NA), c(NA, NA))
    obs <- list(1:2, 1L)
    expected <- rbind(c(.8 * .4, .4 * .7), c(.2, .6), c(1, 1))
    for (nt in 1:2) {
        expect_equal(IRTC:::irtc_grid_likelihood(prob, resp, obs, 0, NULL, nt),
                     expected)
        expect_equal(IRTC:::irtc_grid_likelihood(prob, resp, obs, 2, c(.25, .5), nt),
                     sweep(expected, 2, c(2, 1), "*"))
    }
    prior <- matrix(rep(c(.25, .75), each = 3), 3)
    full <- IRTC:::irtc_calc_posterior(prob, prior, resp, 2, obs)
    slim <- IRTC:::irtc_calc_posterior(prob, prior, resp, 2, obs, return_fx1 = FALSE)
    expect_equal(full$fx1, expected)
    expect_null(slim$fx1)
    expect_identical(slim$hwt, full$hwt)
    expect_identical(slim$rfx, full$rfx)
})

test_that("grid counts conserve weighted observations in singleton groups", {
    r <- rbind(c(0, 1), c(1, 0), c(1, 0))
    obs <- matrix(TRUE, 3, 2)
    obs[2, 2] <- FALSE
    h <- rbind(c(.3, .7), c(.2, .8), c(.9, .1))
    for (g in list(NULL, c(1, 2, 1))) {
        a <- IRTC:::irtc_calc_counts(r, matrix(1:2), obs, g, 2, c(1, 3, 0), h)
        expect_equal(apply(a$n.ik, 2, sum), c(4, 1))
        expect_equal(colSums(a$pi.k), rep(1, ncol(a$pi.k)))
        if (!is.null(g)) expect_equal(a$pi.k[, 2], h[2, ])
    }
})
