## Reference calculation uses the returned logits and base R only.
check_binary_marginal <- function(m, x, weights) {
    t <- m$control$nodes
    intercept <- if (is.null(m$AXsi)) -m$xsi$xsi else m$AXsi[, 2]
    p <- plogis(sweep(outer(t, m$B[, 2, 1]), 2, intercept, "+"))
    mass <- dnorm(t, sd=sqrt(m$variance[1, 1]))
    mass <- mass / sum(mass)
    joint <- t(apply(x, 1, function(row) {
        prob <- mass
        for (j in which(!is.na(row))) {
            prob <- prob * if (row[j]) p[, j] else (1 - p[, j])
        }
        prob
    }))
    posterior <- joint / rowSums(joint)
    w <- weights / mean(weights)
    ll <- sum(w * log(rowSums(joint)))
    eap <- as.vector(posterior %*% t)
    sd <- sqrt(as.vector(posterior %*% (t^2)) - eap^2)
    testthat::expect_equal(m$ic$loglike, ll, tolerance=1e-10)
    testthat::expect_equal(m$deviance, -2 * ll, tolerance=1e-10)
    testthat::expect_equal(m$person[[grep("^EAP", names(m$person))[1]]], eap, tolerance=1e-9)
    testthat::expect_equal(m$person[[grep("^SD.EAP", names(m$person))[1]]], sd, tolerance=1e-9)
    testthat::expect_equal(m$ic$n, sum(rowSums(!is.na(x)) > 0))
    testthat::expect_equal(m$ic$AIC, -2 * ll + 2 * m$ic$np)
    testthat::expect_equal(m$ic$aBIC, -2 * ll + log((m$ic$n + 2) / 24) * m$ic$np)
    testthat::expect_equal(m$ic$GHP, m$ic$AIC / (2 * sum(w * rowSums(!is.na(x)))))
    if (!is.null(m$post)) {
        testthat::expect_equal(m$post, posterior, ignore_attr=TRUE, tolerance=1e-9)
        testthat::expect_equal(unname(m$itemweight), crossprod(posterior, w * !is.na(x)),
                     ignore_attr=TRUE, tolerance=1e-9)
        testthat::expect_equal(unname(m$deviance.history[m$selected_iteration, 2]),
                     -2 * m$ic$logpost, ignore_attr=TRUE, tolerance=1e-9)
    }
}

test_that("finite-step and converged fits score their own parameters", {
    set.seed(903)
    x <- matrix(rbinom(160 * 6, 1, plogis(rep(rnorm(160), 6))), 160)
    x[1:10, ] <- NA
    x[11:16, 2] <- NA
    w <- rep(1:4, 40)
    for (iterations in c(1, 100)) {
        ctl <- list(maxiter=iterations, nodes=seq(-4, 4, length.out=17))
        for (method in c("grid", "streaming")) {
            m <- irtc.mml.2pl(x, method=method, pweights=w, control=ctl, verbose=FALSE)
            check_binary_marginal(m, x, w)
            if (iterations == 1) {
                expect_false(m$converged)
                expect_identical(m$termination_reason, "maxiter")
            }
        }
        ctl$prior_list_xsi <- list(NULL, list("norm", list(mean=0.2, sd=0.3)))
        m <- irtc.mml(x, pweights=w, control=ctl, verbose=FALSE)
        check_binary_marginal(m, x, w)
        expect_equal(m$ic$logprior, dnorm(m$xsi$xsi[2], 0.2, 0.3, log=TRUE))
        expect_equal(m$ic$logpost, m$ic$loglike + m$ic$logprior)
        expect_equal(nrow(m$deviance.history), m$iter)
    }
})

test_that("fixed slopes count once and small-sample AICc can be undefined", {
    set.seed(908)
    x <- matrix(rbinom(120 * 6, 1, 0.5), 120)
    m <- irtc.mml.2pl(x, B.fixed=matrix(c(1, 2, 1, 1), 1), verbose=FALSE,
                       control=list(maxiter=2, conv=1e6, convD=1e6))
    expect_equal(m$ic$NparsB, 5)
    expect_true(m$converged)
    expect_identical(m$termination_reason, "converged")
    expect_true(is.na(irtc_mml_ic_criteria(data.frame(n=5, np=4, deviance=7))$AICc))
})
