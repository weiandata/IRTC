# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

test_that("positional, named and CTT keys use the original options", {
    set.seed(888)
    raw <- as.data.frame(matrix(sample(1:4, 1200, TRUE), 200, 6))
    key <- rep(2, 6)
    rd <- irtc_read(raw, verbose=FALSE)
    named <- stats::setNames(key, names(raw))
    expect_equal(as.matrix(irtc_score(rd, key=key)$resp), 1 * (as.matrix(raw) == 2))
    expect_equal(irtc_score(rd, key=unname(as.list(key)))$resp,
        irtc_score(rd, key=rev(named))$resp)
    expect_equal(irtc_ctt(rd, key=key)$items$pvalue,
        unname(colMeans(as.matrix(raw) == 2)))
    expect_equal(irtc_ctt(rd, key=named)$items, irtc_ctt(irtc_score(rd, key=key))$items)
    mod <- irtc(raw, model="1PL", key=key, verbose=FALSE)
    expect_equal(unname(as.matrix(mod$resp)), unname(1 * (as.matrix(raw) == 2)))
    expect_error(irtc_score(rd, key=1:2), "E203")
})

test_that("absent original options cannot collide with recoded indices", {
    rd <- irtc_read(data.frame(A=c(1, 3, 4, NA), B=c(1, 0, 0, 1)), verbose=FALSE)
    expect_warning(full <- irtc_score(rd, key=c(A=2)), "W205")
    expect_equal(full$resp$A, c(0, 0, 0, NA))
    path <- tempfile(fileext=".csv")
    on.exit(unlink(path))
    writeLines(c("item,answer,partial_answer", "A,2,3"), path)
    expect_warning(part <- irtc_score(rd, key=path), "W205")
    expect_equal(part$resp$A, c(0, 1, 0, NA))
    writeLines(c("item,answer,partial_answer", "A,3,2"), path)
    expect_warning(part <- irtc_score(rd, key=path, na_as_wrong=TRUE), "W205")
    expect_equal(part$resp$A, c(0, 2, 0, 0))
    rules <- data.frame(item=factor("A"), response=factor(c(1:4, NA)), score=0:4)
    expect_warning(sc <- irtc_score(rd, rules=rules), "W205")
    expect_equal(sc$resp$A, c(0, 2, 3, NA))
    expect_equal(irtc_audit_scoring(sc$log)$status, "affected_if_before_1.1.2")
    plain <- irtc_score(irtc_read(rd$resp["B"], verbose=FALSE), key=1)
    expect_equal(irtc_audit_scoring(plain$log)$status, "not_affected")
})

test_that("re-export preserves audit history and the exact scored subset", {
    set.seed(27)
    raw <- data.frame(A=sample(1:3, 140, TRUE), B=sample(1:3, 140, TRUE),
        C=sample(0:1, 140, TRUE), D=sample(0:1, 140, TRUE))
    m <- irtc(raw, model="PCM", key=c(A=2), verbose=FALSE)
    ver <- as.character(utils::packageVersion("IRTC"))
    info <- irtc_results(m)$model_info
    expect_equal(info$scoring_version, ver)
    expect_equal(info$fit_version, ver)
    expect_equal(info$package_version, ver)
    for (v in list(ver, "1.1.1", NULL)) {
        m$usability$package_version <- v
        a <- irtc_audit_scoring(m)
        b <- irtc_audit_scoring(irtc_results(m))
        expect_identical(a, b)
        expect_identical(b$items$item, "A")
    }
    m$usability$package_version <- ver
    m$usability$score_info$scoring_revision <- NULL
    expect_equal(irtc_audit_scoring(m)$status, "review_required")
    expect_output(print(irtc_audit_scoring(m), lang="en"), "REVIEW")
    archived <- irtc_results(m)
    archived$model_info <- data.frame(package_version=ver)
    expect_false(irtc_audit_scoring(archived)$status == "ok_fixed")
    m$usability$score_info$scoring_version <- "1.1.1"
    expect_equal(irtc_audit_scoring(irtc_results(m))$status, "affected")
})
