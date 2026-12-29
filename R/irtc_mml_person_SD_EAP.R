# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_mml_person_SD_EAP.R

irtc_mml_person_SD_EAP <- function( hwt, theta, EAP )
{
    nodes <- as.vector(theta)
    second <- irtc_mml_person_EAP(hwt, nodes^2)
    variance <- second - EAP^2
    ## Recenter only near cancellation, one row at a time. A point mass
    ## has SD zero even if the raw moments differ by a rounding unit.
    small <- which(variance <= sqrt(.Machine$double.eps) * second)
    for (i in small) {
        variance[i] <- sum(hwt[i, ] * (nodes - EAP[i])^2)
    }
    sqrt(variance)
}
