test_that("GPCM uses cumulative adjacent log odds at each ability", {
  theta <- c(-2, -.8, 0, .4, 2)
  b <- c(-1.3, .1, 1.7)
  p <- sp4_probabilities(theta, 1.4, b)
  expect_equal(rowSums(p), rep(1, length(theta)))
  for (k in seq_along(b)) {
    expect_equal(log(p[, k + 1] / p[, k]), 1.4 * (theta - b[k]))
  }
  expect_equal(sp4_probabilities(theta, 1.4, b[1])[, 2],
               plogis(1.4 * (theta - b[1])))
  extreme <- sp4_probabilities(c(-1000, 1000), 2, b)
  expect_equal(extreme[cbind(1:2, c(1, 4))], c(1, 1))
})

test_that("simulated draws match a seeded independent replay", {
  n <- 73L
  for (k in c(2L, 4L)) {
    d <- sp4_simulate(n, 6, 2, maxK = k, seed = 207)
    set.seed(207)
    a <- runif(6, .7, 1.8)
    steps <- matrix(rnorm(6 * (k - 1)), 6)
    theta <- matrix(rnorm(n * 2), n) %*% chol(d$Sigma)
    for (j in seq_len(6)) {
      u <- runif(n)
      expected <- vapply(seq_len(n), function(i) {
        odds <- exp(a[j] * (theta[i, d$dim_of[j]] - sort(steps[j, ])))
        w <- c(1, cumprod(odds))
        sum(cumsum(w) / sum(w) < u[i])
      }, integer(1))
      expect_identical(d$resp[, j], expected)
    }
  }
})
