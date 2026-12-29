test_that("a sparse prior moves the correct free threshold to the scalar MAP", {
    A <- array(0, c(2, 2, 2))
    A[1, 2, 1] <- A[2, 2, 2] <- -1
    B <- array(c(0, 0, 1, 1), c(2, 2, 1))
    counts <- array(0, c(3, 2, 2, 2))
    counts[2, , , ] <- 25
    for (mu in c(-0.5, 0, 0.5)) {
        priors <- IRTC:::irtc_mml_proc_prior_list_xsi(
            list(NULL, list("norm", list(mean=mu, sd=0.1))), c(0, 0))
        fit <- IRTC:::irtc_mml_mstep_intercept_optim(
            c(0, 0), counts, priors, 2, A, matrix(0, 2, 2), B,
            matrix(-1:1), 3, 2, 50, matrix(c(1, 0.3), 1))
        posterior <- function(x) {
            50 * (log(plogis(x)) + log(plogis(-x))) + dnorm(x, mu, 0.1, log=TRUE)
        }
        ref <- optimize(posterior, c(-1, 1), maximum=TRUE, tol=1e-10)
        expect_identical(fit$xsi[1], 0.3)
        expect_equal(fit$se.xsi[1], 0)
        expect_equal(fit$xsi[2], ref$maximum, tolerance=1e-6)
        expect_equal(fit$logprior_xsi, c(0, dnorm(fit$xsi[2], mu, 0.1, log=TRUE)))
    }
})

test_that("a prior alone selects numerical optimization", {
    x <- expand.grid(rep(list(0:1), 4))
    p <- list(NULL, list("norm", list(mean=0.5, sd=0.1)))
    m <- irtc.mml(x, verbose=FALSE, control=list(maxiter=1, prior_list_xsi=p))
    expect_gt(m$xsi$xsi[2], 0.4)
    expect_equal(m$xsi$xsi[-2], rep(0, 3), tolerance=1e-6)
})

test_that("prior mode restores an unkeyed internal gap after import", {
    set.seed(450)
    x <- data.frame(A=sample(c(0, 2), 150, TRUE), B=sample(0:2, 150, TRUE),
                    C=sample(0:2, 150, TRUE), D=sample(0:2, 150, TRUE))
    d <- irtc_read(x, verbose=FALSE)
    for (model in c("PCM", "GPCM")) {
        expect_warning(m <- irtc(d, model=model, rare_categories="prior",
                                  control=list(maxiter=3), verbose=FALSE), "W425")
        expect_equal(m$resp[, 1], x$A)
        expect_true(m$usability$rare_categories$prior_dominated[1])
        if (model == "PCM") {
            expect_equal(m$prior_list_xsi[[1]][[2]]$sd, 2)
        } else {
            expect_equal(m$xsi$xsi[1], 0)
        }
    }
    scored <- irtc_score(d, key=c(A=2))
    restored <- IRTC:::irtc_rare_restore_scores(scored$resp, scored)
    expect_equal(restored$A, as.numeric(x$A == 2))
    d$recode_map$A <- c(0, 99)
    expect_equal(IRTC:::irtc_rare_restore_scores(d$resp, d), d$resp)
})
