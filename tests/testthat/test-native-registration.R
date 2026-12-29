# IRTC - GPL-2.0-or-later
test_that("native calls require registered symbols and the R wrappers work", {
    x <- matrix(c(1, 2, 3, 4), nrow = 2)
    routine <- "_IRTC_irtc_rcpp_rowCumsums"
    calls <- getDLLRegisteredRoutines("IRTC")$.Call
    expect_true(routine %in% names(calls))
    expect_equal(irtc_rcpp_rowCumsums(x), matrix(c(1, 2, 4, 6), nrow = 2))
    expect_error(.Call(routine, x, PACKAGE = "IRTC"), routine, fixed = TRUE)
})
