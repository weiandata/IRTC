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
