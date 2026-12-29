test_that("engine survives pathological inputs without crashing or producing NA", {
  kinds <- c("empty_cat", "extreme_item", "low_disc", "high_disc",
             "corr_thresh", "sparse_region", "bad_init", "weak_dim")
  for (kind in kinds) {
    d <- sp4_simulate_pathology(kind, N = 3000, seed = 1)
    if (kind == "bad_init") {
      # The streaming wrapper does not accept starts. Exercise the public
      # grid API with actual adverse thresholds and keep the streaming check.
      run <- function(iter, init = d$xsi.inits) {
        irtc.mml.2pl(d$resp, Q = diag(2)[d$dim_of, ], method = "grid",
                     xsi.inits = init, verbose = FALSE,
                     control = list(nodes = -5:5, maxiter = iter))
      }
      first <- run(1)
      later <- run(5)
      expect_gt(first$deviance, run(1, NULL)$deviance)
      expect_lt(later$deviance, first$deviance)
      expect_true(all(is.finite(later$xsi$xsi)))
    }
    warnings <- testthat::capture_warnings(
      obj <- IRTC:::irtc_proto_run_and_build(d$resp, d$dim_of, maxK = d$maxK, Q = 21,
                                             maxiter = 60))
    correlation <- cov2cor(obj$variance)
    boundary <- any(abs(correlation[upper.tri(correlation)]) >= 0.999)
    expect_equal(length(warnings), as.integer(boundary), info = kind)
    if (boundary) expect_match(warnings, "W427")
    expect_true(all(is.finite(c(obj$a, as.numeric(obj$variance)))), info = kind)
    expect_true(all(eigen(obj$variance, symmetric = TRUE)$values > 0), info = kind)
    expect_true(is.finite(obj$deviance), info = kind)
  }
})
