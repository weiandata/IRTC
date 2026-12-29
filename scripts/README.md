# Scripts

- `verify-release-1.1.3.R` is the release gate. Run it from the repository
  root before every submission: `Rscript scripts/verify-release-1.1.3.R`. It
  runs the test suite, enforces coverage targets, builds the tarball, runs
  `R CMD check --as-cran` **with the PDF manual** (never `--no-manual` —
  skipping it is what let the LaTeX failure that got 1.1.0 rejected pass
  unnoticed locally), asserts the built manual contains no CJK characters,
  smoke-tests the whole workflow, and re-checks each defect fixed in 1.1.2.
  The check directory is retained alongside the archive. Install Poppler
  for `pdftotext` and use the same verified archive for win-builder R-devel
  and CRAN submission. Save the SHA-256 digest and check the email result
  before uploading to CRAN. Older verification scripts are historical.
- `build-manual-pdf.sh` rebuilds the designed Chinese user-manual PDF
  (`docs/manuals/IRTC使用手册_中文_V1.1.3.pdf`) from
  `docs/manuals/IRTC手册-中文-V1.1.3.md` using Pandoc and XeLaTeX. The design
  lives in `scripts/manual-pdf/`: `preprocess.py` (Markdown to book
  structure), `style.tex` (palette, fonts, chapter openers, callouts, code
  blocks, tables), `front.tex` (cover, colophon, preface), `back.tex` (end
  page) and `tables.lua` (table header styling and line-break hints). It needs
  the macOS system fonts Songti SC, Kaiti SC, PingFang SC, Palatino, Avenir Next and
  Menlo.
- `build-workload-pdf.sh` builds the 5-page Chinese workload statement
  (`docs/IRTC工作量说明_中文_V1.1.2.pdf`) from
  `scripts/manual-pdf/workload.tex`, which shares the manual's design.

Use this directory only for small utility scripts that support repository tasks
such as setup, validation, documentation, release preparation, or maintenance.

Business logic lives in the package source (`R/`, `src/`), not in `scripts/`.
Do not place credentials, client data, or environment-specific secrets in
scripts.

All scripts are run from the repository root, for example
`Rscript scripts/benchmark.R`. Scripts that load the package with
`devtools::load_all(".")` require the `devtools` package and a C++ toolchain.

## Contents

- `verify-release-1.1.3.R` — the release gate; see above.
- `verify-release-1.1.2.R` records the previous release checks.
- `verify-release-1.1.R` — superseded; kept as the record of the 1.1.0
  verification and of why `--no-manual` must not be used.
- `benchmark.R` — isolated time, memory and numerical comparisons. See below.
- `gen_reference.R` — regenerates regression fixtures from IRTC's estimation
  engine and bundled simulated datasets. Run only when intentionally
  re-baselining the numerical regression oracle.
- `sp4_simulate.R` — shared simulation helpers used by the SP4/SP5 scripts.
- `sp4_feasibility.R` — feasibility measurements for the streaming engine
  (memory/time scaling).
- `sp4_correctness.R` — correctness comparison between engines.
- `sp5_scale_smoke.R` — large-scale smoke test of the streaming engine.
- `sp5_threading_notes.md` — notes on threading behavior and thread-safety
  considerations.

## Performance measurements

Run the following from the repository root with R, a package build toolchain
and Python 3.8 or newer. Python uses only its standard library.

```sh
Rscript --vanilla scripts/benchmark.R quick scripts/benchmark-results/quick 3
python3 scripts/check-benchmark.py scripts/benchmark-results/quick
Rscript --vanilla scripts/benchmark.R full scripts/benchmark-results/full 3
```

The default is `quick`, a new directory under `scripts/benchmark-results`,
and three repetitions. Supply an empty destination. An optional fourth
argument selects an existing source tarball. Otherwise the script builds the
checkout. One private installation serves all workers in that invocation.

- `quick` fits the same seeded 500-person, eight-item two-dimensional model
  with grid, streaming (one and two configured threads), and auto routing.
- `legacy` retains the historical 2,000-person 30-item Rasch sample and
  three-dimensional assignment. Expect W427 for indistinguishable dimensions.
  Use it for timing continuity only. Fast mode must pass accuracy verification.
- `full` includes both profiles and three fixed two-iteration stress cases
  with 5, 500 and 2,000 input patterns. Never interpret a fixed-budget time
  as time to convergence.

Each row of `runs.csv` comes from a new R process. The model timer excludes
setup, compilation, installation and writing results. Peak memory includes
the process and its inputs. The reader uses wait4 on Linux and macOS and
the peak working set on Windows. Thread fields report the requested and
fitted control values. Small kernels may use fewer workers. BLAS thread
limits are set to one. The routing speed prediction refers to one step.
The iteration count, stopping reason and actual engine describe the fit.

The first fit of each case, engine, precision mode and iteration budget
provides the reference for `diff_*` absolute maxima. The script fails on
inconsistent stopping outcomes or differences over 1e-6 within that group.
The quick check separately compares converged engine deviances within 0.01.
Compare approximate fits using their verification metrics. The schedule
reverses on alternate repetitions. `medians.csv` summarizes each configuration
and `environment.txt` identifies the source archive and R session. Timings
vary with machine load and are recorded without a fixed speed requirement.

## CI and release checks

Run `Rscript --vanilla scripts/verify-tests.R fast` for the ordinary source
suite and `slow` for the three expensive robustness, quadrature and SP5.3
API files. The partitions run on separate CI workers. Use `all` to run
both together.
Set `IRTC_TIMINGS_FILE` to write per-file seconds and assertion counts.
`scripts/check-verification.R` checks the partition and negative cases.

- `scripts/verify-coverage.R` runs the full instrumented suite on macOS in
  CI. The source partitions and artifact checks use Ubuntu. Coverage enforces
  90% overall and 95% in each of 18 required files before rounding. Missing
  files fail. Set `IRTC_COVERAGE_FILE` for the full per-file CSV.
- `scripts/verify-lint.R` uses lintr and pkgload. New non-style diagnostics
  fail even when another finding disappears. Review each baseline change
  by source line, linter and message. Style counts are reported separately.
- `Rscript --vanilla scripts/verify-smoke.R IRTC_1.1.3.tar.gz` installs
  the built archive into a fresh library and checks its namespace location.
  Both CSV and XLSX Q matrices must exercise actual collapse and prior paths.
- The three R-release platforms and Ubuntu R-devel run complete package
  checks independently. A new revision cancels only older runs on that PR.
  Full local release verification still includes the PDF manual and
  requires the separate win-builder R-devel check before submission.
