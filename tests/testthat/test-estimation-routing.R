test_that("formula predictors reach auto and explicit fits without losing rows", {
    set.seed(317)
    x <- matrix(rbinom(240 * 8, 1, 0.5), 240)
    q <- diag(2)[rep(1:2, 4), ]
    d <- data.frame(z=rep(c(-1, 1), 120))
    run <- function(method, ...) irtc.mml.2pl(x, Q=q, method=method, ...,
        verbose=FALSE, control=list(maxiter=3, nodes=seq(-4, 4, length.out=9)))
    for (method in c("auto", "streaming", "grid")) {
        y <- run(method, Y=as.matrix(d))
        m <- run(method, formulaY=~z, dataY=d)
        expect_equal(m$beta, y$beta, ignore_attr=TRUE)
        expect_equal(m$ic$Nparsbeta, 2)
        expect_equal(m$deviance, y$deviance)
        if (method == "auto") expect_identical(m$routing$engine, "streaming")
        expect_equal(run(method, formulaY=~0+z, dataY=d)$deviance, y$deviance)
    }
    expect_error(run("auto", formulaY=~z, dataY=d[-1, , drop=FALSE]), "E412")
    d$z[1] <- NA
    expect_error(run("auto", formulaY=~z, dataY=d), "E412")
    expect_error(run("streaming", group=1:2), "E412")
    expect_error(run("streaming", group=rep(1:2, 120), pweights=rep(0:1, 120)), "E412")
})

test_that("grid-only options cannot disappear during routing", {
    set.seed(318)
    x <- matrix(rbinom(200 * 8, 1, 0.5), 200)
    q <- diag(2)[rep(1:2, 4), ]
    run <- function(...) irtc.mml.2pl(x, Q=q, ..., verbose=FALSE,
                                        control=list(maxiter=2))
    m <- run(beta.fixed=matrix(c(1, 1, 0.3), 1))
    expect_equal(m$routing$engine, "grid")
    expect_equal(unname(m$beta[1, 1]), 0.3)
    expect_true(run(variance.inits=diag(2))$routing$fell_back)
    expect_error(run(variance.inits=diag(2), method="streaming"), "unsupported")
    expect_error(irtc.mml.2pl(x, control=list(prior_list_xsi=list(1))), "E413")
})

test_that("group summaries keep observed factor levels in both dimensions", {
    set.seed(319)
    x <- matrix(rbinom(200 * 8, 1, 0.5), 200)
    group <- factor(rep(c("A", "B"), 100), levels=c("B", "unused", "A"))
    for (d in 1:2) {
        m <- irtc.mml.2pl(x, group=group, Q=diag(d)[rep(seq_len(d), length.out=8), , drop=FALSE],
            method="streaming", verbose=FALSE, control=list(maxiter=3))
        expect_equal(as.character(m$groups), c("B", "A"))
        expect_equal(as.character(m$groups[m$group]), as.character(group))
        expect_length(m$variance, 2)
        out <- capture.output(summary(m))
        expect_true(all(vapply(c("GroupA", "GroupB", "Group means"),
            function(s) any(grepl(s, out)), logical(1))))
    }
})

test_that("grid regression solves conditional normal equations for a fixed intercept", {
    h <- matrix(c(.75, .25, .25, .75), 2)
    x <- c(1, 2)
    Y <- cbind(1, x)
    for (b in c(0, 0.4)) {
        result <- irtc_mml_mstep_regression(
            matrix(0, 2, 1), h, matrix(1, 2, 1), c(1, 1), matrix(1, 2, 1),
            Y, matrix(c(-1, 1)), matrix(1, 2), solve(crossprod(Y)), 1, 2,
            matrix(c(1, 1, b), 1), matrix(2), NULL, NULL, 1, beta=matrix(0, 2))
        e <- c(-0.5, 0.5)
        a <- sum(x * (e - b)) / sum(x^2)
        expect_equal(as.numeric(result$beta), c(b, a))
        expect_equal(as.numeric(result$variance), mean(0.75 + (e - b - a * x)^2) + 1e-10)
    }
})

test_that("grid group moments and counts support a singleton", {
    set.seed(916)
    x <- matrix(rbinom(100 * 6, 1, 0.5), 100)
    g <- c(rep("north", 99), "south")
    w <- c(rep(1, 99), 4)
    m <- irtc.mml.2pl(x, method="grid", group=g, pweights=w, verbose=FALSE,
                       control=list(maxiter=2))
    expect_true(all(is.finite(m$variance)))
    expect_equal(m$pi.k[, 2], m$post[100, ], tolerance=1e-10)
    expect_equal(sum(m$n.ik[, , , 2]), ncol(x) * w[100] / mean(w))
    expect_error(irtc.mml.2pl(x, method="grid", group=g, verbose=FALSE,
                 pweights=c(rep(1, 99), 0)), "E412")
})

test_that("a single beta initializer changes one entry and respects constraints", {
    b <- irtc_mml_inits_beta(matrix(1:4), NULL, NULL, 1, NULL, NULL, 4,
        rep(1, 4), 0, matrix(c(1, 1, 0.2), 1), NULL, "cases", 2,
        matrix(c(2, 2, -0.4), 1))
    expect_equal(b$beta, diag(c(0.2, -0.4)))
    expect_null(b$restrictions[[2]])
    expect_equal(b$restrictions[[1]]$free, 2)
})

test_that("a fully constrained regression has no free coefficients", {
    set.seed(529)
    x <- matrix(rbinom(120 * 8, 1, 0.5), 120)
    y <- data.frame(z=seq(0, 2, length.out=120))
    fixed <- rbind(c(1, 1, 0), c(2, 1, 0.1))
    m <- irtc.mml(x, formulaY=~z, dataY=y, beta.fixed=fixed,
                  control=list(maxiter=2), verbose=FALSE)
    expect_equal(as.numeric(m$beta), c(0, 0.1))
    expect_equal(m$ic$Nparsbeta, 0)
})
