# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

alignment_sample <- function() {
    set.seed(72)
    x <- matrix(stats::rbinom(180 * 6, 1, 0.52), 180, 6)
    colnames(x) <- paste0("Q", 1:6)
    x
}

test_that("row and column selectors agree with original data", {
    d <- data.frame(id=1:6, school=11:16, wt=6:1, Q1=c(1, 0, NA, 1, 0, 1),
        Q2=c(1, 1, NA, 0, 0, 1))
    by_name <- irtc_read(d, id=c("id", "school"), weights="wt", verbose=FALSE)
    by_index <- irtc_read(d, id=1:2, weights=3, verbose=FALSE)
    expect_equal(by_index, by_name)
    expect_equal(by_index$weights, d$wt[-3])
    expect_equal(by_index$dropped$school, d$school[-3])
    expect_equal(irtc_read(d, weights=3, verbose=FALSE)$weights, d$wt)
    for (i in list(0, -1, 1, 2.5, Inf, c(2, 3), NA_integer_)) {
        expect_error(irtc_read(d, id=1, weights=i, verbose=FALSE), "E109")
    }
    expect_error(irtc_read(d, id=0, verbose=FALSE), "E106")
    d$wt[1] <- Inf
    expect_error(irtc_read(d, verbose=FALSE), "E108")
})

test_that("delimited identifiers keep their lexical form", {
    path <- tempfile(fileext=".csv")
    on.exit(unlink(path))
    for (id in c("id", "custom")) {
        writeLines(c(paste0(id, ",Q1,Q2"), '"001",0,1', '"01",1,0', '"1",1,1'), path)
        rd <- irtc_read(path, id=if (id == "custom") 1 else NULL, verbose=FALSE)
        expect_identical(rd$pid, c("001", "01", "1"))
        expect_false("W113" %in% rd$log$code)
        expect_true(is.numeric(rd$resp$Q1))
    }
})

test_that("reserved codes cannot mask one another and empty items stay traceable", {
    d <- data.frame(a=c(0, 1, 99, 999), b=c(0, 99, 100, 1))
    for (codes in list(c(99, 999), c(999, 99))) {
        r <- irtc_read(d, missing_codes=codes, recode=FALSE, verbose=FALSE)
        expect_equal(r$resp$a, c(0, 1, NA, NA))
        expect_equal(r$resp$b, d$b)
    }
    df <- data.frame(alignment_sample(), blank=NA_real_, flat=1)
    expect_warning(m <- irtc(df, model="1PL", verbose=FALSE), "W410")
    items <- irtc_results(m)$items
    expect_equal(items$status[items$item_id == "blank"], "dropped_no_response")
    expect_equal(items$drop_reason[items$item_id == "blank"], "no_response")
    expect_equal(items$drop_reason[items$item_id == "flat"], "zero_variance")
})

test_that("all summaries use effective weights and respect overrides", {
    x <- alignment_sample()
    w <- ifelse(x[, 1] == 1, 8, 1)
    d <- irtc_read(data.frame(wt=rev(w), x), verbose=FALSE)
    expect_equal(irtc_ctt(d)$items, irtc_ctt(x, weights=rev(w))$items)
    expect_error(irtc(d, model="1PL", weights="absent", verbose=FALSE), "E109")
    expect_error(irtc(d, model="1PL", id="absent", verbose=FALSE), "E106")
    expect_warning(m <- irtc(d, model="1PL", pweights=w, verbose=FALSE), "W418")
    expect_equal(m$usability$weights, w)
    expect_equal(m$usability$input_weights, rev(w))
    expect_equal(m$usability$weight_source, "pweights")
    expect_equal(irtc_ctt(m)$items$pvalue[1], round(stats::weighted.mean(x[, 1], w), 4))
    expect_equal(irtc_results(m)$items$p_value[1], round(stats::weighted.mean(x[, 1], w), 4))
    alt <- rep(1, nrow(x))
    r <- irtc_results(m, weights=alt)
    q <- irtc_quality(m, weights=alt)
    expect_equal(r$items$p_value, unname(round(colMeans(x), 4)))
    for (field in c("infit", "outfit", "rating", "reasons_en", "advice_zh")) {
        expect_equal(r$items[[field]], q[[field]])
    }
    expect_equal(r$items$discr_ctt, q$discr)
    expect_equal(r$persons$t_score, round(as.numeric(scale(m$person$EAP)) * 10 + 50, 1))
    expect_equal(r$persons$eap, irtc_results(m)$persons$eap)
    expect_null(irtc_read(x, verbose=FALSE)$recode_map)
    m$usability$quality$rating <- "stale"
    expect_equal(irtc_results(m, resp=x)$items$rating, irtc_quality(m, resp=x)$rating)
    m2 <- irtc(x, model="1PL", pweights=w, verbose=FALSE)
    file <- tempfile(fileext=".html")
    on.exit(unlink(file))
    irtc_report(m2, file, audience="stat", lang="en", verbose=FALSE)
    expect_true(any(grepl(paste0("weighted N = ", sum(w)), readLines(file), fixed=TRUE)))
})

test_that("bad overrides fail before returning partial results", {
    x <- alignment_sample()
    m <- irtc(x, model="1PL", verbose=FALSE)
    for (w in list(1:7, -1, Inf, NA_real_, 0, "bad", matrix(1, 90, 2))) {
        expect_error(irtc_results(m, weights=w), "E410")
        expect_error(irtc(x, model="1PL", pweights=w, verbose=FALSE), "E410")
    }
    expect_error(irtc_results(m, resp=x[-1, ]), "E403")
    expect_error(irtc_results(m, resp=x[, -1]), "E403")
    expect_error(irtc_results(m, resp=x[, 6:1]), "E403")
    expect_error(irtc_itemfit(m, resp=x[, 6:1]), "E403")
    expect_error(irtc_param_table(m, resp=x[, 6:1]), "E403")
    expect_equal(irtc_results(m, resp=unname(x))$items$item_id, colnames(x))
    expect_false(irtc_ctt(m)$weighted)
    m$resp <- NULL
    expect_error(irtc_results(m, weights=1), "E402")
    x[11, ] <- NA
    w <- seq_len(nrow(x))
    fit <- irtc(x, model="1PL", pweights=w, verbose=FALSE)
    expect_equal(fit$usability$weights, w[-11])
    expect_equal(irtc_ctt(fit)$items, irtc_ctt(x[-11, ], weights=w[-11])$items)
})

test_that("ignored q cannot filter the data or supply stale dimension names", {
    x <- alignment_sample()
    Q <- diag(2)[rep(1:2, 3), ]
    dimnames(Q) <- list(colnames(x), c("X", "Y"))
    ignored <- Q[-1, ]
    colnames(ignored) <- c("A", "B")
    expect_warning(m <- irtc(x, model="1PL", Q=Q, q=ignored, on_mismatch="error",
        control=list(maxiter=10), verbose=FALSE), "W419")
    r <- irtc_results(m)
    expect_equal(r$items$item_id, colnames(x))
    expect_equal(r$items$dimension, rep(c("X", "Y"), 3))
    expect_equal(r$model_info$dimension_names, "X|Y")
    expect_true(all(c("eap_X", "eap_Y") %in% names(r$persons)))
})

test_that("older weighted fits and explicit response reports use the right sample", {
    x <- alignment_sample()
    w <- rep(1:3, 60)
    m <- irtc(x, model="1PL", pweights=w, verbose=FALSE)
    m$usability$weights <- m$usability$weight_source <- NULL
    file <- tempfile(fileext=".html")
    on.exit(unlink(file))
    irtc_report(m, file, audience="stat", resp=x, lang="en", verbose=FALSE)
    expect_true(any(grepl("Sampling weights were applied", readLines(file))))
    expect_error(irtc_report(m, tempfile(fileext=".html"), resp=x[, 2:6]), "E403")
    rownames(m$resp) <- paste0("s", seq_len(nrow(x)))
    expect_error(irtc_results(m, resp=m$resp[rev(seq_len(nrow(x))), ]), "E403")
})

test_that("Excel uses supplied responses for quality and parameters together", {
    skip_if_not_installed("openxlsx")
    x <- alignment_sample()
    m <- irtc(x, model="1PL", verbose=FALSE)
    dest <- tempfile()
    on.exit(unlink(dest, recursive=TRUE))
    expect_error(irtc_excel(m, dir=dest, resp=x[, 6:1], verbose=FALSE), "E403")
    x[, 1] <- as.numeric(seq_len(nrow(x)) <= 18L)
    result <- irtc_excel(m, dir=dest, resp=x, overwrite=TRUE, verbose=FALSE)
    params <- openxlsx::read.xlsx(result[["parameters"]])
    quality <- openxlsx::read.xlsx(result[["quality"]])
    expect_equal(params$p_value[1], round(mean(x[, 1]), 4))
    expect_equal(quality[[3]][1], round(100 * params$p_value[1], 1))
})

test_that("zero-based codes become plain vectors without a recoding event", {
    x <- data.frame(A=structure(c(0, 1, 1), format.spss="F8.2"),
        B=structure(c(1, 0, 1), format.stata="%10.0g"))
    out <- irtc_read(x, verbose=FALSE)
    expect_identical(out$resp$A, c(0, 1, 1))
    expect_identical(out$resp$B, c(1, 0, 1))
    expect_false("I124" %in% out$log$code)
    expect_null(out$recode_map)
})
