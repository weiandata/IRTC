# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

step_sample <- function(k=2L) {
    set.seed(118)
    theta <- stats::rnorm(400)
    x <- sapply(seq(-1, 1, length.out=6), function(b) {
        stats::rbinom(400, k, stats::plogis(theta - b))
    })
    colnames(x) <- paste0("Q", 1:6)
    x
}

test_that("exported steps equate adjacent category logits in each engine", {
    x <- step_sample()
    for (engine in c("PCM", "grid", "streaming")) {
        m <- if (engine == "PCM") {
            irtc.mml(x, irtmodel="PCM", verbose=FALSE)
        } else {
            irtc.mml.2pl(x, irtmodel="GPCM", method=engine, verbose=FALSE)
        }
        tbl <- irtc_param_table(m)
        ax <- irtc_extract_axsi(m)
        b <- m$B[, , 1L]
        for (k in 1:2) {
            step <- tbl[[c("b_partial", "b_full")[k]]]
            delta <- b[, k + 1L] - b[, k]
            gap <- ax[, k + 1L] - ax[, k] + delta * step
            expect_true(all(abs(gap) <= abs(delta) * 0.000051), info=engine)
            expect_lt(max(abs(step - tbl$difficulty_b - tbl[[paste0("tau_", k)]])),
                0.000151)
        }
    }
})

test_that("mixed items expose the binary boundary as full credit in all exports", {
    skip_if_not_installed("jsonlite")
    skip_if_not_installed("openxlsx")
    x <- step_sample()
    x[, 1] <- as.numeric(x[, 1] == 2)
    m <- irtc.mml(x, irtmodel="PCM", verbose=FALSE)
    out <- tempfile()
    on.exit(unlink(out, recursive=TRUE))
    paths <- irtc_excel(m, dir=out, verbose=FALSE)
    for (tbl in list(irtc_results(m)$items, jsonlite::fromJSON(irtc_json(m))$items,
        openxlsx::read.xlsx(paths[["parameters"]]))) {
        expect_true(is.na(tbl$b_partial[1]))
        expect_equal(tbl$b_full[1], tbl$difficulty_b[1])
        expect_equal(tbl$b_full[2], unname(round(-diff(irtc_extract_axsi(m)[2, 2:3]) /
            diff(m$B[2, 2:3, 1]), 4)))
    }
})

test_that("numbered steps follow actual adjacent slopes", {
    m <- irtc.mml(step_sample(3L), irtmodel="PCM", verbose=FALSE)
    m$B[1, 4, 1] <- 4
    steps <- unlist(irtc_param_table(m)[1, paste0("b_step", 1:3)])
    expect_equal(unname(steps), unname(round(-diff(irtc_extract_axsi(m)[1, ]) /
        diff(m$B[1, , 1]), 4)))
})
