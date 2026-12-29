test_that("long forms retain log likelihood, posterior mass and counts", {
    k <- 1100L
    resp <- matrix(0L, 2, k)
    kernel <- function(resp, threads, probs=rep(0.5, 4L * k)) {
        IRTC:::irtc_rcpp_proto_estep(resp, integer(k), probs, matrix(0:1),
            matrix(c(0.25, 0.75)), integer(2), c(0.5, 1.5), integer(2), 1L,
            c(-1, 1), 2L, 2L, threads, 1L, 1L)
    }
    for (threads in 1:2) {
        z <- kernel(resp, threads)
        expect_equal(z$wsum, 2)
        expect_equal(z$deviance, 4 * k * log(2), tolerance=1e-11)
        expect_equal(z$nodeocc, c(0.5, 1.5))
        expect_equal(z$eap[, 1], c(0.5, 0.5))
        expect_equal(z$M2, 2)
        expect_equal(sum(z$nik), 2 * k)
    }
    resp[1, 1] <- NA
    uneven <- kernel(resp, 2L, rep(c(0.5, 0.25, 0.5, 0.75), k))
    expect_equal(uneven$deviance, 2 * ((2 * k - 0.5) * log(2) - 2 * log(0.25)))
    expect_equal(uneven$nodeocc, c(2, 0))
    expect_equal(sum(uneven$nik), 2 * k - 0.5)
    expect_error(kernel(resp, 2L, numeric(4L * k)), "marginal likelihood")
})
