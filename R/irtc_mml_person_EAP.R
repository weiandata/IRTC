# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_mml_person_EAP.R

irtc_mml_person_EAP <- function( hwt, theta )
{
    ans <- as.vector(hwt %*% as.vector(theta))
    names(ans) <- rownames(hwt)
    ans
}
