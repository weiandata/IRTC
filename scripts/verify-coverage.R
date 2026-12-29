# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
#
Sys.setenv(LANGUAGE="en")

verify_coverage <- function(overall, tal) {
    per_file <- stats::aggregate(value ~ filename, data=tal,
        FUN=function(v) 100 * mean(v > 0))
    names(per_file) <- c("file", "coverage")
    per_file <- per_file[order(per_file$coverage), ]
    message("Files with the lowest coverage:")
    print(utils::head(per_file, 20), row.names=FALSE)
    message(sprintf("Overall coverage: %.1f%%", overall))

    ## key nodes: user-facing entry points of both API layers
    key_files <- c("R/irtc.R", "R/irtc_read.R", "R/irtc_score.R",
        "R/irtc_qmatrix.R", "R/irtc_rare_categories.R",
        "R/irtc_check_data.R", "R/irtc_ctt.R", "R/irtc_itemfit.R",
        "R/irtc_quality.R", "R/irtc_excel.R", "R/irtc_results.R",
        "R/irtc_report.R", "R/irtc.mml.R", "R/irtc.mml.2pl.R",
        "R/irtc_audit.R", "R/irtc_weighted_stats.R",
        "R/summary_irtc.R", "R/irtc_proto_to_irtc.R")
    key <- per_file[per_file$file %in% key_files, ]
    message("Key-node coverage:")
    print(key, row.names=FALSE)

    missing <- setdiff(key_files, per_file$file)
    if (length(missing)) stop("Missing coverage for ", paste(missing, collapse=", "))
    if (!is.finite(overall) || any(!is.finite(key$coverage))) stop("Invalid coverage")
    shortfall <- character(0)
    if (overall < 90) {
        shortfall <- c(shortfall,
            sprintf("overall coverage %.1f%% is below 90%%", overall))
    }
    low_key <- key[key$coverage < 95, ]
    if (nrow(low_key) > 0L) {
        shortfall <- c(shortfall, sprintf("%s at %.1f%% is below 95%%",
            low_key$file, low_key$coverage))
    }
    if (length(shortfall) > 0L) {
        if (nrow(low_key) > 0L) {
            message("Uncovered lines in key files below target:")
            uncov <- tal[tal$value == 0 & tal$filename %in% low_key$file, ]
            for (f in unique(uncov$filename)) {
                lines <- sort(unique(uncov$line[uncov$filename == f]))
                message("  ", f, ": ", paste(lines, collapse=","))
            }
        }
        stop("Coverage targets not met:\n  ",
            paste(shortfall, collapse="\n  "))
    }
    message("Coverage targets met.")
    invisible(per_file)
}

run_coverage <- function() {
    cov <- covr::package_coverage(type="tests", quiet=TRUE)
    files <- verify_coverage(covr::percent_coverage(cov), covr::tally_coverage(cov, by="line"))
    output <- Sys.getenv("IRTC_COVERAGE_FILE")
    if (nzchar(output)) utils::write.csv(files, output, row.names=FALSE)
    invisible(files)
}

if (sys.nframe() == 0L) run_coverage()
