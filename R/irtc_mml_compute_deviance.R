# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_mml_compute_deviance.R

irtc_mml_compute_deviance <- function( loglike_num, loglike_sto, snodes,
    thetawidth, pweights, deviance=NA, deviance.history=NULL, iter=NULL,
    logprior_xsi=NULL )
{
    previous_deviance <- deviance
    penalty_xsi <- 0
    deviance <- 0

    if (!is.null(logprior_xsi)) {
        penalty_xsi <- -2 * sum(logprior_xsi)
        deviance <- deviance + penalty_xsi
    }

    if (snodes == 0) {
        weighted_log_likelihood <- sum(
            pweights * log(loglike_num * thetawidth)
        )
    } else {
        weighted_log_likelihood <- sum(pweights * log(loglike_sto))
    }
    deviance <- deviance - 2 * weighted_log_likelihood

    signed_change <- deviance - previous_deviance
    relative_change <- abs(signed_change / deviance)
    absolute_change <- abs(signed_change)

    if (!is.null(deviance.history)) {
        deviance.history[iter, 2] <- deviance
    }

    list(
        deviance=deviance,
        deviance_change=absolute_change,
        rel_deviance_change=relative_change,
        deviance.history=deviance.history,
        penalty_xsi=penalty_xsi,
        deviance_change_signed=signed_change
    )
}

## Each E-step scores the parameters that generated it and supplies the
## sufficient statistics for the next update. No second pass per iteration.
irtc_grid_estep <- function(A, B, xsi, maxcat, theta, theta2, theta0.samp,
        snodes, Y, beta, variance, YSD, unidim_simplify, resp, resp.ind,
        resp.ind.list, n_threads, fast, fast_threshold)
{
    nitems <- ncol(resp)
    maxK <- dim(B)[2]
    density <- NULL
    if (snodes > 0) {
        draws <- irtc_mml_update_stochastic_nodes(
            theta0.samp, variance, snodes, beta, theta
        )
        theta <- draws$theta
        theta2 <- draws$theta2
        density <- draws$thetasamp.density
    }
    probs <- irtc_mml_calc_prob(
        seq_len(nitems), A, matrix(0, nitems, maxK), B, xsi, theta,
        nrow(theta), maxK, maxcat=maxcat, use_rcpp=TRUE
    )
    prior <- irtc_stud_prior(
        theta, Y, beta, variance, nrow(resp), nrow(theta), ncol(theta),
        YSD, unidim_simplify, snodes
    )
    posterior <- irtc_calc_posterior(
        probs$rprobs, prior, resp, nitems, resp.ind.list, normalization=TRUE,
        thetasamp.density=density, snodes=snodes, resp.ind=resp.ind,
        avoid.zerosum=TRUE, n_threads=n_threads, fast=fast,
        fast_threshold=fast_threshold, return_fx1=FALSE
    )
    ## On an equally spaced grid the cell width cancels when normalizing
    ## the discrete prior. Importance sampling already accounts for density.
    marginal <- posterior$rfx
    if (!snodes) marginal <- marginal / rowSums(prior)
    list(theta=theta, theta2=theta2, density=density, AXsi=probs$AXsi,
         rprobs=probs$rprobs, hwt=posterior$hwt, marginal=marginal)
}
