# CRAN comments

## Submission: IRTC 1.1.2 (update)

This is an update to IRTC 1.1.1, which is on CRAN. It is a correctness
release: it fixes defects found when the package was used on a national
survey (85,035 respondents, 10 dichotomous items, three content dimensions,
sampling weights), and further defects found by validating the whole
pipeline against that survey's raw SPSS source file. Full user-facing
account in NEWS.md.

### User-visible changes

* The streaming engine normalizes quadrature mass, producing comparable
  marginal likelihoods across engines and node settings. Information
  criteria count identified latent regression effects and estimated group
  means and covariances.
* Person maximum scores sum the observed maxima of the items answered.
  Mixed-category GPCM fits use grid. Streaming applies the requested
  iteration limit and convergence tolerance.
* Case weights are used for the classical item statistics, item fit,
  quality ratings, and norm-referenced person scores.
* Answer keys use the category coding of the input file. The new
  `irtc_audit_scoring()` function checks archived analyses for the
  previous scoring error.
* Existing calls and output field names are supported. The results and
  linking-workbook schemas gain fields for multidimensional item tables.

### Memory-safety fix

The C++ E-step of the streaming engine indexed a probability array with the
raw response code, so `NA_INTEGER` produced an out-of-bounds read and a
segmentation fault. Missing responses are now handled natively in that
kernel, and the index is bounds-checked.

## Release candidate validation

The seven added streaming regression cases cover person maximum scores
in Excel and JSON, latent regression and multiple-group parameter counts,
mixed-category routing, and iteration controls. The numerical checks use
mirt 1.48 and TAM 4.3-25 as references.

The source candidate was built and checked with R 4.6.2 on macOS arm64.
`R CMD check --as-cran` reported 0 errors, 0 warnings, and 1 note. The note
records that local HTML Tidy is too old for validation and V8 is unavailable
for math rendering. The PDF reference manual built successfully and
contains zero CJK ideographs. Testthat passed 1,377 assertions.

The same source tarball was sent to win-builder R-devel. The current
Windows result and the status of the required GitHub checks are tracked
in [the release issue](https://github.com/weiandata/IRTC/issues/15). The
August 2026 win-builder checks apply to an earlier candidate.

## Downstream dependencies

The CRAN listing for IRTC 1.1.1 has no reverse dependencies.

## Optional dependencies

readxl, writexl, haven, openxlsx, officer and jsonlite are Suggests and are
used conditionally (guarded by requireNamespace() with an actionable error
message); all examples and tests that need them are skipped when they are
not installed. mvtnorm and sfsmisc are likewise used conditionally.

## Non-ASCII content

R sources are ASCII (Chinese UI strings are \uxxxx escaped). DESCRIPTION
declares Encoding: UTF-8. Three Rd files (irtc_read.Rd, irtc_read_q.Rd,
irtc_score.Rd) document recognised Chinese column-name aliases. They
declare \encoding{UTF-8} and keep the Chinese characters only as the
first argument of the \zh macro defined in man/macros/irtc.Rd, which
resolves to the characters for HTML and text help and to an ASCII \uxxxx
escape for the LaTeX/PDF manual. Everything reaching LaTeX is ASCII.

## Ownership and licensing

Copyright in IRTC is held by WEIAN DATA TECH (Beijing) Co., Ltd. The package is
distributed under GPL (>= 2), with ownership and external runtime dependency
boundaries recorded in DESCRIPTION and inst/COPYRIGHTS. The dependencies are declared in DESCRIPTION and their source code is
not bundled in IRTC.

Maintainer: Kunxiang Ma <makunxiang@weiandata.com>
Company contact: <contact@weiandata.com>

---

## Previous submission: IRTC 1.1.1 (accepted, 2026-07)

Kept for reference. 1.1.1 was the first CRAN release, itself a resubmission
after the incoming pre-tests rejected 1.1.0 with 2 ERRORs, 1 WARNING and
1 NOTE:

* **ERROR (tests, Windows and Debian).** Two assertions in
  `tests/testthat/test-print-session.R` matched the literal string
  `"R version"`, which holds for released R but not for r-devel
  (`"R Under development (unstable)"`). They now compare against
  `R.version.string` itself. The package code was not at fault.

* **WARNING / ERROR (PDF version of manual).** Three Rd files documented
  recognised Chinese column-name aliases as literal CJK characters, which
  have no definition in the LaTeX encoding used to build the manual. The Rd
  sources were made ASCII: `\usage` writes the affected default arguments as
  `\uxxxx` escapes, and prose uses the `\zh` macro described above.

* **NOTE (possibly misspelled words in DESCRIPTION).** A false positive.
  "MML" (marginal maximum likelihood), "Rasch" (Georg Rasch, after whom the
  model is named) and "unidimensional" are standard item response theory
  terminology; "pre" is the prefix of the hyphenated compound
  "pre-estimation". All are spelled as intended.
