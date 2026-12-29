# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_mml_inits_beta.R

irtc_regression_design <- function(Y, formulaY, dataY, nstud)
{
    if (!is.null(formulaY)) {
        formulaY <- stats::as.formula(formulaY)
        frame <- stats::model.frame(formulaY, dataY, na.action=stats::na.pass)
        design <- stats::model.matrix(formulaY, frame)
        Y <- design[, attr(design, "assign") != 0L, drop=FALSE]
    }
    if (is.null(Y)) return(NULL)
    Y <- as.matrix(Y)
    if (nrow(Y) != nstud || !is.numeric(Y) || any(!is.finite(Y))) {
        irtc_stop(code="E412",
            en="Y must have one numeric row per respondent and no missing values or infinities.",
            zh="Y \u5fc5\u987b\u6bcf\u4eba\u4e00\u884c\u4e14\u4e3a\u6709\u9650\u6570\u503c\uff0c\u4e0d\u80fd\u5305\u542b\u7f3a\u5931\u503c (missing values)\u3002",
            fix_en="Align Y or dataY with the response rows and check the covariates.",
            fix_zh="\u8bf7\u5c06 Y \u6216 dataY \u4e0e\u4f5c\u7b54\u884c\u5bf9\u9f50\u5e76\u68c0\u67e5\u534f\u53d8\u91cf\u3002",
            class="irtc_error_estimation")
    }
    if (ncol(Y)) Y else NULL
}

irtc_mml_inits_beta <- function(Y, formulaY, dataY, G, group, groups, nstud,
        pweights, ridge, beta.fixed, xsi.fixed, constraint, ndim, beta.inits)
{
    if (!is.null(formulaY)) {
        formulaY <- stats::as.formula(formulaY)
        Y <- irtc_regression_design(Y, formulaY, dataY, nstud)
    }
    nullY <- is.null(Y)
    if (!nullY) {
        Y <- as.matrix(Y)
        nreg <- ncol(Y)
        if (is.null(colnames(Y))) {
            colnames(Y) <- paste0("Y", seq_len(nreg))
        }
        Y <- cbind(1, Y)
        colnames(Y)[1L] <- "Intercept"
    } else {
        Y <- matrix(1, nrow=nstud, ncol=1)
        nreg <- 0
    }

    if (G > 1 & nullY) {
        Y <- matrix(0, nrow=nstud, ncol=G)
        colnames(Y) <- paste0("group", groups)
        for (group_index in seq_len(G)) {
            Y[, group_index] <- as.numeric(group == group_index)
        }
        nreg <- G - 1
    }

    W <- t(Y * pweights) %*% Y
    if (ridge > 0) {
        diag(W) <- diag(W) + ridge
    }
    YYinv <- irtc_ginv_scaled(x=W)

    if (is.null(beta.fixed) & is.null(xsi.fixed) & constraint == "cases") {
        beta.fixed <- cbind(rep(1, ndim), seq_len(ndim), rep(0, ndim))
    }

    if (!is.matrix(beta.fixed)) {
        if (!is.null(beta.fixed)) {
            if (!beta.fixed) {
                beta.fixed <- NULL
            }
        }
    }

    beta <- matrix(0, nrow=nreg+1, ncol=ndim)
    if (!is.null(beta.inits)) {
        beta[beta.inits[, 1:2]] <- beta.inits[, 3]
    }

    list(
        Y=Y, nullY=nullY, formulaY=formulaY, nreg=nreg,
        W=W, YYinv=YYinv, beta.fixed=beta.fixed, beta=beta
    )
}
