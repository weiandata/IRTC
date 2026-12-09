# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

streaming_result_data <- function(item_max = rep(1L, 8L), n = 240L) {
  set.seed(9231)
  group <- rep(1:2, length.out = n)
  theta <- rnorm(n, mean = 0.6 * (group == 2L))
  response <- vapply(seq_along(item_max), function(j) {
    rbinom(n, item_max[j], plogis((0.8 + j / 12) * (theta + (j - 4) / 4)))
  }, integer(n))
  colnames(response) <- paste0("Q", seq_along(item_max))
  response
}

test_that("streaming GPCM exports the maximum score of the answered items", {
  resp <- streaming_result_data(rep(2L, 8L))
  resp[1, 1] <- NA
  fit <- irtc(resp, model = "GPCM", method = "streaming", verbose = FALSE)
  expected_max <- unname(2 * rowSums(!is.na(resp)))

  expect_identical(fit$routing$engine, "streaming")
  expect_equal(fit$person$max, expected_max)
  expect_true(all(fit$person$score <= fit$person$max))
  expect_equal(irtc_results(fit)$persons$max_score, expected_max)
})

test_that("streaming GPCM writes the maximum score to Excel and JSON", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("jsonlite")
  resp <- streaming_result_data(rep(2L, 8L))
  resp[1, 1] <- NA
  fit <- irtc(resp, model = "GPCM", method = "streaming", verbose = FALSE)
  expected_max <- unname(2 * rowSums(!is.na(resp)))

  files <- irtc_excel(fit, dir = tempfile(), lang = "en", verbose = FALSE)
  expect_equal(openxlsx::read.xlsx(files[["ability"]])$max_score, expected_max)
  json <- jsonlite::fromJSON(irtc_json(fit))
  expect_equal(json$persons$max_score, expected_max)
})

test_that("unanswered items and persons add zero to the maximum", {
  resp <- streaming_result_data()
  resp[, 1] <- NA
  resp[1, ] <- NA
  fit <- irtc.mml.2pl(resp, method = "streaming", verbose = FALSE)

  expect_equal(fit$person$max, unname(rowSums(!is.na(resp))))
  expect_equal(fit$person$max[1], 0)
})

test_that("streaming counts identified latent regression effects", {
  resp <- streaming_result_data()
  x <- rep(c(-0.5, 0.5), length.out = nrow(resp))
  fit <- irtc.mml.2pl(resp, Y = cbind(1, x), method = "streaming",
                      verbose = FALSE)
  ic <- fit$ic

  expect_equal(ic$Nparsbeta, 1)
  expect_equal(ic$Npars, 17)
  expect_equal(attr(logLik(fit), "df"), 17)
  expect_equal(AIC(fit) - ic$deviance, 2 * 17)
  expect_equal(BIC(fit) - ic$deviance, log(nrow(resp)) * 17)
})

test_that("streaming counts group mean and free covariance parameters", {
  resp <- streaming_result_data()
  group <- rep(1:2, length.out = nrow(resp))
  for (structure in c("full", "mean")) {
    fit <- irtc.mml.2pl(resp, group = group, method = "streaming",
                        control = list(group_structure = structure),
                        verbose = FALSE)
    ic <- fit$ic
    covariance_count <- as.integer(structure == "full")
    count <- 17 + covariance_count

    expect_equal(ic$Nparsbeta, 1)
    expect_equal(ic$Nparscov, covariance_count)
    expect_equal(ic$Npars, count)
    expect_equal(ic$AIC - ic$deviance, 2 * count)
    expect_equal(ic$BIC - ic$deviance, log(nrow(resp)) * count)
  }
})

test_that("grid fits the correct thresholds for mixed-category GPCM", {
  resp <- streaming_result_data(rep(1:2, each = 4))
  control <- list(nodes = seq(-6, 6, length.out = 21))
  grid <- irtc.mml.2pl(resp, irtmodel = "GPCM", method = "grid",
                       control = control, verbose = FALSE)

  for (method in c("auto", "streaming")) {
    fit <- irtc.mml.2pl(resp, irtmodel = "GPCM", method = method,
                        control = control, verbose = FALSE)
    expect_identical(fit$routing$engine, "grid")
    expect_true(fit$routing$fell_back)
    expect_equal(fit$ic$Nparsxsi, 12)
    expect_equal(fit$ic$Npars, 20)
    expect_equal(fit$ic, grid$ic)
  }
})

test_that("streaming applies the caller's iteration and convergence controls", {
  resp <- streaming_result_data()
  capped <- irtc.mml.2pl(resp, method = "streaming",
                         control = list(maxiter = 1), verbose = FALSE)
  loose <- irtc.mml.2pl(resp, method = "streaming",
                        control = list(conv = 1e9), verbose = FALSE)
  tight <- irtc.mml.2pl(resp, method = "streaming",
                        control = list(conv = 1e-10), verbose = FALSE)

  expect_equal(capped$iter, 1)
  expect_equal(loose$iter, 2)
  expect_gt(tight$iter, loose$iter)
})
