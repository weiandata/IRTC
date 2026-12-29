# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_mml_mstep_intercept_optim.R

irtc_mml_mstep_intercept_optim <- function( xsi, n.ik, prior_list_xsi, nitems, A,
        AXsi, B, theta, nnodes, maxK, Msteps, xsi.fixed, eps=1E-40)
{
    free <- seq_along(xsi)
    if (!is.null(xsi.fixed)) {
        xsi[xsi.fixed[, 1]] <- xsi.fixed[, 2]
        free <- setdiff(free, xsi.fixed[, 1])
    }
    counts <- array(0, dim=dim(n.ik)[1:3])
    for (g in seq_len(dim(n.ik)[4])) {
        counts <- counts + n.ik[, , , g]
    }

    posterior_xsi <- function(candidate) {
        x <- xsi
        x[free] <- candidate
        rprobs <- irtc_mml_calc_prob(
            iIndex=1:nitems, A=A, AXsi=AXsi, B=B,
            xsi=x, theta=theta, nnodes=nnodes, maxK=maxK,
            recalc=TRUE
        )$rprobs

        rprobs <- aperm(rprobs, c(3, 1, 2))
        rprobs[is.na(rprobs)] <- 0
        rprobs <- rprobs + eps

        log_likelihood <- 0
        for (category in 1:maxK) {
            log_likelihood <- log_likelihood + sum(
                counts[, , category] * log(rprobs[, , category])
            )
        }

        logprior <- irtc_evaluate_prior(
            prior_list=prior_list_xsi, parameter=x, derivatives=FALSE
        )$d0
        -(log_likelihood + sum(logprior))
    }

    se.xsi <- numeric(length(xsi))
    if (length(free)) {
        optimization <- stats::optim(
            par=xsi[free], fn=posterior_xsi, method="L-BFGS-B",
            control=list(maxit=Msteps)
        )
        increment <- irtc_trim_increment(
            increment=optimization$par - xsi[free], max.increment=1,
            trim_increment="cut"
        )
        xsi[free] <- xsi[free] + increment
        hessian <- stats::optimHess(xsi[free], posterior_xsi)
        se.xsi[free] <- tryCatch(
            sqrt(diag(chol2inv(chol(hessian)))),
            error=function(e) NA_real_
        )
    }
    logprior_xsi <- irtc_evaluate_prior(
        prior_list=prior_list_xsi, parameter=xsi, derivatives=FALSE
    )$d0

    list(xsi=xsi, se.xsi=se.xsi, logprior_xsi=logprior_xsi)
}
