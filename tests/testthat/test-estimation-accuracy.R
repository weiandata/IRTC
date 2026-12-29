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

test_that("verification samples unique rows, including singleton strata, without RNG leaks", {
    set.seed(911)
    x <- matrix(rbinom(100 * 8, 1, 0.5), 100)
    w <- c(rep(1, 99), 100)
    seed <- .Random.seed
    for (n in c(12, 100, 3000)) {
        s <- IRTC:::irtc_verify_sample(x, pweights=w, n=n)
        expect_lte(length(s$idx), min(n, 100))
        if (n >= 100) expect_setequal(s$idx, seq_len(100))
        expect_equal(anyDuplicated(s$idx), 0)
        expect_equal(sum(s$idx == 100), 1)
        expect_identical(seed, .Random.seed)
    }
    expect_false(any(IRTC:::irtc_verify_sample(x, pweights=rep(1, 100))$strata == "high_weight"))
    expect_error(IRTC:::irtc_verify_sample(x, n=0), "E414")
})

test_that("verification reproduces the fitted weighted conditional distribution", {
    set.seed(912)
    group <- rep(c("T", "C"), each=100)
    w <- rep(1:5, 40)
    dim_of <- rep(1:2, 4)
    y <- matrix(rep(c(-1, 0, 1, 0), 50))
    theta <- matrix(rnorm(400), 200) + as.vector(y) * 0.5 + (group == "T") * 0.3
    r <- matrix(rbinom(1600, 1, plogis(theta[, dim_of])), 200)
    r[1:4, 2] <- NA
    for (Y in list(NULL, y)) {
        z <- IRTC:::irtc_mml_fast_proto(r, dim_of, Q=11, group=group, Y=Y,
            maxiter=5, pweights=w, want_eap=TRUE, fast=TRUE, burnin=1)
        e <- IRTC:::irtc_proto_estep_at(r, dim_of, z, 11, 2)
        expect_equal(e$eap, z$eap, tolerance=1e-11)
        expect_equal(e$sd, z$eap_sd, tolerance=1e-11)
        expect_equal(e$dev, z$deviance, tolerance=1e-11)
        expect_equal(sum(e$nik), sum(rowSums(!is.na(r)) * w / mean(w)))
        rows <- c(107, 11, 3, 126)
        sub <- IRTC:::irtc_proto_estep_at(r[rows, ], dim_of, z, 11, 2, rows=rows)
        expect_equal(sub$eap, z$eap[rows, ], tolerance=1e-11)
        for (g in 1:2) {
            ii <- z$group == g
            direct <- weighted.mean(z$eap[ii, 1]^2 + z$eap_sd[ii, 1]^2, w[ii])
            expect_equal(e$M2[1 + 4 * (g - 1)], direct)
        }
    }
})

test_that("node fraction and omitted prior probability are distinct", {
    set.seed(913)
    x <- matrix(rbinom(120 * 6, 1, 0.5), 120)
    dims <- rep(1L, 6)
    z <- IRTC:::irtc_mml_fast_proto(x, dims, Q=21, fast=TRUE, burnin=1, maxiter=4)
    warnings <- testthat::capture_warnings(
        v <- IRTC:::irtc_proto_verify(x, dims, z, 21, 2))
    expect_equal(length(warnings), as.integer(!v$met))
    if (!v$met) expect_match(warnings, "accuracy verification")
    mass <- dnorm(z$nodes)
    expect_equal(v$prior_mass_dropped, sum(mass[-z$keep]) / sum(mass), tolerance=1e-10)
    expect_equal(v$node_fraction_dropped, 1 - length(z$keep) / length(mass))
    expect_lt(v$prior_mass_dropped, v$node_fraction_dropped)
})
