# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later

diagnostic_sample <- function() {
    sample_data <- new.env()
    data("data.sim.rasch", package = "IRTC", envir = sample_data)
    as.matrix(sample_data$data.sim.rasch[1:240, 1:6])
}

test_that("one-stop ratings compute each diagnostic once and only if requested", {
    x <- diagnostic_sample()
    env <- new.env(parent = asNamespace("IRTC"))
    env$run <- IRTC::irtc
    env$irtc_quality <- IRTC::irtc_quality
    environment(env$run) <- environment(env$irtc_quality) <- env
    counts <- c(0L, 0L)
    env$irtc_ctt <- function(...) {
        counts[1] <<- counts[1] + 1L
        IRTC::irtc_ctt(...)
    }
    env$irtc_itemfit <- function(...) {
        counts[2] <<- counts[2] + 1L
        IRTC::irtc_itemfit(...)
    }
    plain <- env$run(x, model = "1PL", quality = FALSE, verbose = FALSE)
    expect_identical(counts, c(0L, 0L))
    expect_null(plain$usability$quality)
    m <- env$run(x, model = "1PL", verbose = FALSE)
    expect_identical(counts, c(1L, 1L))
    expect_identical(m$usability$quality, irtc_quality(m))
    expect_identical(m$deviance, plain$deviance)
    expect_identical(irtc_results(m), irtc_results(plain))

    env$irtc_itemfit <- function(...) stop("item fit unavailable")
    partial <- env$run(x, model = "1PL", verbose = FALSE)
    expect_s3_class(partial$usability$ctt, "irtc_ctt")
    expect_null(partial$usability$itemfit)
    expect_null(partial$usability$quality)
    expect_identical(counts, c(2L, 1L))
})

test_that("ratings use the fitted sample while explicit inputs remain independent", {
    x <- diagnostic_sample()
    x[seq(1, 240, 5), 3] <- NA
    w <- ifelse(x[, 1] == 1, 8, 1)
    m <- irtc(x, model = "1PL", pweights = w, verbose = FALSE)
    u <- m$usability
    expect_identical(u$quality, irtc_quality(m, resp = x, weights = w))
    expect_identical(attr(u$quality, "alpha"), u$ctt$alpha)
    expect_identical(u$quality$discr, u$ctt$items$discr)
    expect_identical(u$quality$outfit, u$itemfit$outfit)
    expect_identical(u$quality$infit, u$itemfit$infit)
    expect_identical(u$quality$item, colnames(x))
    expect_false(identical(u$quality$pvalue, irtc_quality(m, weights = 1)$pvalue))

    x[, 1] <- 1 - x[, 1]
    th <- list(p_hard = 1)
    q <- irtc_quality(m, resp = x, weights = 1, thresholds = th)
    expect_identical(q$pvalue, irtc_ctt(x)$items$pvalue)
    expect_identical(q$outfit, irtc_itemfit(m, resp = x, weights = 1)$outfit)
    expect_true(all(grepl("very hard", q$reasons_en)))
    expect_identical(attr(q, "thresholds")$p_hard, 1)
    expect_identical(m$usability, u)
    expect_error(irtc_quality(NULL), "E401")
    expect_error(irtc_quality(m, resp = x[, 6:1]), "E403")
    expect_error(irtc_quality(m, weights = 0), "E410")
    m$resp <- NULL
    expect_error(irtc_quality(m), "E402")
})
