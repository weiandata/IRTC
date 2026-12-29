# IRTC - GPL-2.0-or-later
Sys.setenv(LANGUAGE = "en")
checks <- new.env()
source("scripts/verify-tests.R", local = checks)
source("scripts/verify-lint.R", local = checks)
source("scripts/verify-coverage.R", local = checks)
source("scripts/benchmark.R", local = checks)

files <- function(part) {
    do.call(testthat::find_test_scripts, c(list(path = "tests/testthat", full.names = FALSE),
                                          checks$test_partition(part)))
}
fast <- files("fast")
slow <- files("slow")
all_files <- files("all")
stopifnot(length(fast) > 0,
          setequal(slow, c("test-sp5-robustness.R", "test-streaming-quadrature.R", "test-sp53-api.R")),
          !length(intersect(fast, slow)),
          setequal(all_files, c(fast, slow)), inherits(try(files("other"), silent = TRUE), "try-error"))
message("Disjoint test partitions cover all ", length(all_files), " test files.")

known <- read.csv("scripts/lint-baseline.csv", stringsAsFactors = FALSE)
stopifnot(checks$verify_lints(known[-1, ], known))
extra <- rbind(known[-1, ], known[2, ])
invisible(capture.output(suppressMessages(
    stopifnot(inherits(try(checks$verify_lints(extra, known), silent = TRUE), "try-error"))
)))

# Test the unrounded thresholds and a missing key file without installing covr.
full <- data.frame(filename = list.files("R", pattern = "[.]R$", full.names = TRUE),
                   value = 1, line = 1L, stringsAsFactors = FALSE)
reject <- function(overall, data, reason) {
    result <- tryCatch(checks$verify_coverage(overall, data), error = conditionMessage)
    stopifnot(is.character(result), any(grepl(reason, result, fixed = TRUE)))
}
invisible(capture.output(suppressMessages({
    checks$verify_coverage(90, full)
    reject(89.999, full, "overall coverage")
    reject(100, subset(full, filename != "R/irtc.R"), "Missing coverage")
    key <- data.frame(filename = "R/irtc.R", line = 2:10000,
                      value = c(rep(1, 9498), rep(0, 501)))
    reject(99, rbind(full, key), "R/irtc.R at")
})))
ref <- list(row = data.frame(engine = "streaming", iterations = 2, converged = FALSE,
            termination = "maxiter", nodes = 21, tolerance = .0001, kept = 21, verified = NA),
            values = list(eap = c(.5, 1)))
candidate <- ref
candidate$values$eap[1] <- .51
stopifnot(inherits(try(checks$compare_fit(candidate, ref), silent = TRUE), "try-error"))
candidate <- ref
candidate$row$converged <- TRUE
stopifnot(inherits(try(checks$compare_fit(candidate, ref), silent = TRUE), "try-error"))
message("PASS partition, lint, coverage and numerical guards")
