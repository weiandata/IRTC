# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
#
# Release verification for IRTC 1.1.2. Run from the repository root:
#   Rscript scripts/verify-release-1.1.2.R
#
# Steps: (1) optional deps, (2) testthat suite, (3) coverage, (4) build,
# (5) R CMD check --as-cran WITH the PDF manual, (6) PDF manual is ASCII,
# (7) end-to-end smoke test, (8) regression guards for the 1.1.2 defects.
# The script stops at the first failure.
#
# WHY THIS SCRIPT EXISTS SEPARATELY FROM verify-release-1.1.R
#
# That script ran `rcmdcheck` with `--as-cran` AND `--no-manual`, which skips
# building the PDF reference manual. CRAN's incoming pre-tests do build it,
# and they rejected 1.1.0 on a LaTeX failure that was therefore invisible
# locally: "0 WARNING" was true for --no-manual and said nothing about the
# manual. This script never passes --no-manual, and additionally asserts that
# the generated manual is free of CJK characters, which is the specific
# condition that failed.
#
# STILL NOT COVERED BY THIS SCRIPT: r-devel. The other 1.1.0 rejection was a
# test that matched the released-R wording "R version", which does not hold on
# r-devel. That reproduces on no released-R flavor, so a win-builder r-devel
# run remains a required manual step before submission. See step 9.

## Force untranslated base-R error messages: several legacy tests match
## them literally, so a zh_CN locale would make those tests fail. Must be
## set before any translated message is emitted (child processes inherit it).
Sys.setenv(LANGUAGE="en")

## Non-interactive Rscript sessions have no CRAN mirror set; pick one here.
## Override with e.g. IRTC_CRAN_MIRROR=https://mirrors.tuna.tsinghua.edu.cn/CRAN
mirror <- Sys.getenv("IRTC_CRAN_MIRROR", "https://cloud.r-project.org")
options(repos=c(CRAN=mirror))

EXPECTED_VERSION <- "1.1.2"

message("== 1/9 optional dependencies =========================")
opt <- c("readxl", "writexl", "haven", "openxlsx", "officer", "jsonlite",
    "mvtnorm", "sfsmisc", "testthat", "devtools", "rcmdcheck", "covr")
missing <- opt[!vapply(opt, requireNamespace, logical(1L), quietly=TRUE)]
if (length(missing) > 0L) {
    message("Installing: ", paste(missing, collapse=", "))
    install.packages(missing)
}

## The PDF manual cannot be built without LaTeX, and silently skipping it is
## exactly the failure mode this script exists to prevent.
if (nzchar(Sys.which("pdflatex")) == FALSE) {
    stop("pdflatex not found. The PDF reference manual must be built as part\n",
         "  of verification -- skipping it is what let the 1.1.0 LaTeX failure\n",
         "  reach CRAN. Install TeX Live / MacTeX and re-run.")
}

message("== 2/9 testthat suite ================================")
source("scripts/verify-tests.R", local=TRUE)
run_tests("all")

message("== 3/9 coverage (targets: overall >= 90%, key >= 95%) =")
source("scripts/verify-coverage.R", local=TRUE)
run_coverage()

message("== 4/9 build =========================================")
tarball <- devtools::build()
message("Built: ", tarball)
if (!grepl(paste0("IRTC_", EXPECTED_VERSION, ".tar.gz"), tarball, fixed=TRUE)) {
    stop("Tarball is not version ", EXPECTED_VERSION, ": ", tarball,
         "\n  Update DESCRIPTION (Version and Date) before verifying.")
}

message("== 5/9 R CMD check --as-cran (PDF manual INCLUDED) ===")
## Deliberately no --no-manual. See the header note.
## check_dir is set explicitly so step 6 knows where to find the built manual.
check_dir <- file.path(tempdir(), "irtc-check")
unlink(check_dir, recursive=TRUE)
dir.create(check_dir, recursive=TRUE, showWarnings=FALSE)
chk <- rcmdcheck::rcmdcheck(tarball, args="--as-cran", check_dir=check_dir,
    error_on="warning")
print(chk)

## Notes that are this machine's toolchain rather than the package. Anything
## else must be looked at before submitting: a real NOTE is a real finding
## now that "New submission" no longer applies.
local_toolchain <- c("HTML Tidy", "math rendering", "package 'V8'")
real_notes <- Filter(function(nt)
    !any(vapply(local_toolchain, grepl, logical(1L), x=nt, fixed=TRUE)),
    chk$notes)
if (length(real_notes) > 0L) {
    message("NOTEs that are NOT explained by this machine's toolchain:")
    for (nt in real_notes) message("  ", nt)
    stop("Resolve the NOTEs above, or record why each is acceptable in\n",
         "  cran-comments.md, before submitting.")
}
message("check: 0 errors, 0 warnings, no package-level notes.")

message("== 6/9 PDF reference manual is ASCII =================")
## The 1.1.0 rejection was CJK characters reaching LaTeX. The \zh macro keeps
## them out of the PDF; assert that it still does, now and after any Rd edit.
pdf <- file.path(check_dir, "IRTC.Rcheck", "IRTC-manual.pdf")
if (!file.exists(pdf)) {
    found <- list.files(check_dir, pattern="IRTC-manual[.]pdf$",
        recursive=TRUE, full.names=TRUE)
    if (length(found) == 0L) {
        stop("IRTC-manual.pdf was not produced under ", check_dir,
             "\n  The PDF manual must be built during verification: check that\n",
             "  --no-manual was not passed and that LaTeX is installed.")
    }
    pdf <- found[1L]
}
message("Manual: ", pdf, " (", round(file.size(pdf) / 1024), " KB)")
if (nzchar(Sys.which("pdftotext"))) {
    txt <- suppressWarnings(system2("pdftotext", c(shQuote(pdf), "-"),
        stdout=TRUE, stderr=FALSE))
    cjk <- sum(vapply(strsplit(paste(txt, collapse=""), "")[[1]],
        function(ch) {
            cp <- utf8ToInt(ch)
            isTRUE(cp >= 0x4E00 && cp <= 0x9FFF)
        }, logical(1L)))
    if (cjk > 0L) {
        stop("The PDF manual contains ", cjk, " CJK character(s).\n",
             "  Rd sources reaching LaTeX must stay ASCII: wrap Chinese text\n",
             "  in the \\zh macro (man/macros/irtc.Rd), which renders the\n",
             "  characters in HTML/text help and a \\uxxxx escape in the PDF.")
    }
    message("PDF manual contains 0 CJK characters.")
} else {
    message("NOTE: pdftotext not installed; could not verify the manual is ",
        "ASCII.\n  Install poppler (brew install poppler) for this check.")
}

message("== 7/9 end-to-end smoke test =========================")
status <- system2(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "scripts/verify-smoke.R", shQuote(normalizePath(tarball))))
if (status != 0L) stop("The candidate smoke test or regression checks failed.")

message("== 9/9 remaining manual step =========================")
message("")
message("  win-builder R-devel has NOT been run by this script.")
message("")
message("  It is required before submission. The 1.1.0 rejection included a")
message("  test failure that reproduces on r-devel only, because r-devel's")
message("  R.version.string reads 'R Under development (unstable)' rather")
message("  than 'R version'. No released-R flavor can catch that class of")
message("  problem, so a local green run does not imply a CRAN green run.")
message("")
message("  Submit the tarball at https://win-builder.r-project.org/upload.aspx")
message("  to R-devel, and wait for the emailed result before proceeding.")
message("")
message("Tarball: ", tarball)
message("Check outputs: ", check_dir)
