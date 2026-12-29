# IRTC - GPL-2.0-or-later
Sys.setenv(LANGUAGE = "en")

# The robustness file took 74 of 162 seconds in the phase 4 profile.
# Complementary filters automatically pick up newly added tests.
test_partition <- function(part) {
    if (length(part) != 1L || !part %in% c("all", "fast", "slow")) {
        stop("Use all, fast or slow.")
    }
    list(filter = if (part != "all") "^sp5-robustness$", invert = part == "fast")
}

run_tests <- function(part) {
    selection <- test_partition(part)
    args <- c(list(path = "tests/testthat"), selection)
    files <- do.call(testthat::find_test_scripts, c(args, list(full.names = FALSE)))
    if (!length(files)) stop("Empty partition: ", part)
    message("Running ", part, " (", length(files), " files)")
    result <- do.call(testthat::test_dir, c(args, list(
        package = "IRTC", load_package = "source", reporter = "summary",
        stop_on_failure = TRUE, stop_on_warning = TRUE
    )))
    rows <- as.data.frame(result)
    if (!setequal(basename(rows$file), files)) stop("Incomplete test partition")
    totals <- colSums(rows[c("passed", "failed", "error", "warning", "skipped")])
    print(totals)
    timing <- stats::aggregate(cbind(real, passed) ~ file, rows, sum)
    print(utils::head(timing[order(-timing$real), ], 10L), row.names = FALSE)
    output <- Sys.getenv("IRTC_TIMINGS_FILE")
    if (nzchar(output)) utils::write.csv(timing, output, row.names = FALSE)
    invisible(result)
}

if (sys.nframe() == 0L) {
    args <- commandArgs(TRUE)
    run_tests(if (length(args)) args else "all")
}
