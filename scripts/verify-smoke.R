# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
#
# Use a new Rscript process, even if the caller has used load_all().
Sys.setenv(LANGUAGE="en")
args <- commandArgs(trailingOnly=TRUE)
if (length(args) != 1L || !file.exists(args[1L])) stop("Supply the built source archive.")
tarball <- normalizePath(args[1L], mustWork=TRUE)
expected_version <- read.dcf("DESCRIPTION", fields = "Version")[[1L]]
if (basename(tarball) != paste0("IRTC_", expected_version, ".tar.gz")) {
    stop("Unexpected source archive.")
}
entries <- utils::untar(tarball, list=TRUE)
if (!"IRTC/DESCRIPTION" %in% entries || any(grepl("(^|/)[.](codegraph|waef)(/|$)", entries))) {
    stop("Missing package metadata or local files in source archive.")
}
if ("IRTC" %in% loadedNamespaces()) stop("Start a fresh Rscript process.")
lib <- tempfile("candidate-")
dir.create(lib)
status <- system2(file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "-l", shQuote(lib), shQuote(tarball)))
if (status != 0L) stop("Cannot install the candidate.")
.libPaths(c(lib, .libPaths()))
library(IRTC, lib.loc=lib)
installed <- normalizePath(file.path(lib, "IRTC"), mustWork=TRUE)
stopifnot(identical(normalizePath(find.package("IRTC")), installed),
    identical(normalizePath(getNamespaceInfo(asNamespace("IRTC"), "path")), installed),
    identical(as.character(utils::packageVersion("IRTC")), expected_version))
message("Verified candidate ", tarball, " in ", installed)
stopifnot(identical(irtc_quality_thresholds(), list(
    p_hard = 0.10, p_easy = 0.95, discr_poor = 0.15, discr_weak = 0.25,
    fit_mild = c(0.70, 1.30), fit_severe = c(0.50, 1.50)
)))
set.seed(1)
theta <- rnorm(300)
resp <- as.data.frame(sapply(seq(-1.5, 1.5, length.out=10), function(b) {
    as.numeric(runif(300) < plogis(theta - b))
}))
colnames(resp) <- paste0("I", 1:10)
csv <- tempfile(fileext=".csv")
write.csv(cbind(id=paste0("S", 1:300), resp), csv, row.names=FALSE)

mod <- irtc(csv, model="2PL", verbose=FALSE)
stopifnot(inherits(mod, "irtc"), mod$nitems == 10L)
plain_summary(mod, lang="zh")
plain_summary(mod, lang="en")

out_dir <- file.path(tempdir(), "irtc-smoke")
paths <- irtc_excel(mod, dir=out_dir, overwrite=TRUE, verbose=FALSE)
stopifnot(all(file.exists(paths)))

for (aud in c("decision", "survey", "stat")) {
    f <- file.path(out_dir, paste0("report-", aud, ".html"))
    irtc_report(mod, f, audience=aud, overwrite=TRUE, verbose=FALSE)
    stopifnot(file.exists(f))
}
f <- file.path(out_dir, "report.docx")
irtc_report(mod, f, audience="survey", overwrite=TRUE, verbose=FALSE)
stopifnot(file.exists(f))

irtc_json(mod, file.path(out_dir, "results.json"))
stopifnot(file.exists(file.path(out_dir, "results.json")))

## --- GPCM workflow: weighted csv + Q matrix + partial-credit key ---
message("-- GPCM end-to-end (weights + Q matrix + partial key) --")
set.seed(2)
n <- 400
theta <- rnorm(n)
gen_item <- function(shift) {
    u <- plogis(theta - shift)
    r <- runif(n)
    ifelse(r < u * 0.5, "A", ifelse(r < u, "B",
        sample(c("C", "D"), n, replace=TRUE)))
}
raw <- data.frame(
    id = paste0("S", seq_len(n)),
    Q1 = gen_item(0), Q2 = gen_item(0.4), Q3 = gen_item(-0.4),
    Q4 = gen_item(0.8), Q5 = gen_item(-0.2), Q6 = gen_item(0.2),
    weight = runif(n, 0.5, 2), stringsAsFactors = FALSE)
data_csv <- tempfile(fileext = ".csv")
# Force a missing middle category so collapse and prior must diverge.
raw$Q1[raw$Q1 == "B"] <- "C"
write.csv(raw, data_csv, row.names = FALSE)

key_csv <- tempfile(fileext = ".csv")
write.csv(data.frame(item = paste0("Q", 1:6), answer = rep("A", 6),
    partial_answer = rep("B", 6)), key_csv, row.names = FALSE)

q <- data.frame(item = paste0("Q", 1:6),
    reasoning = c(1, 1, 1, 0, 0, 0), fluency = c(0, 0, 0, 1, 1, 1),
    partial = rep(1, 6))
q_csv <- tempfile(fileext = ".csv")
q_xlsx <- tempfile(fileext = ".xlsx")
write.csv(q, q_csv, row.names = FALSE)
writexl::write_xlsx(q, q_xlsx)
for (q_file in c(q_csv, q_xlsx)) {
    for (mode in c("collapse", "prior")) {
        modg <- suppressWarnings(irtc(data_csv, model = "GPCM", key = key_csv,
            q = q_file, rare_categories = mode, verbose = FALSE,
            control = list(maxiter = 60)))
        stopifnot(inherits(modg, "irtc"))
        res <- irtc_results(modg)
        stopifnot(res$model_info$schema_version == "1.2",
            !is.null(res$model_info$dimension_names),
            any(grepl("reasoning", colnames(res$persons))))
        i <- match("Q1", res$items$item_id)
        stopifnot(!is.na(i), identical(res$items$prior_dominated[i], mode == "prior"),
            identical(res$items$categories_collapsed[i] == "0->0, 2->1", mode == "collapse"),
            isTRUE(all.equal(modg$pweights, raw$weight, tolerance = 1e-8)),
            isTRUE(all.equal(modg$person$pweight, raw$weight / mean(raw$weight), tolerance = 1e-8)))
        message("Verified ", tools::file_ext(q_file), " ", mode)
        tbl <- irtc_param_table(modg)
        stopifnot(any(c("b_partial", "b_full") %in% colnames(tbl)))
        gdir <- file.path(out_dir, paste("gpcm", tools::file_ext(q_file), mode, sep="-"))
        irtc_report(modg, file.path(gdir, "report-stat.html"),
            audience = "stat", overwrite = TRUE, verbose = FALSE)
        stopifnot(file.exists(file.path(gdir, "report-stat.html")))
    }
}

## extreme data: unobserved middle category + a nobody-answered item
set.seed(3)
ext <- data.frame(
    E1 = 2 * as.numeric(runif(200) < plogis(rnorm(200))),   # 0/2 only
    E2 = as.numeric(runif(200) < 0.5),
    E3 = as.numeric(runif(200) < 0.5),
    E4 = rep(1, 200))                                        # zero variance
extd <- irtc_read(ext, recode = FALSE, verbose = FALSE)
modx <- suppressWarnings(irtc(extd, model = "PCM", verbose = FALSE,
    control = list(maxiter = 60)))
resx <- irtc_results(modx)
stopifnot("E4" %in% resx$items$item_id,
    resx$items$status[resx$items$item_id == "E4"] == "dropped_no_response")

message("== 8/9 regression guards for the 1.1.2 defects =======")
## The testthat suite covers these in detail; these are the release-level
## smoke versions, so a broken build cannot ship even if a test file is
## accidentally skipped.
sim2d <- function(n = 500, J = 6, seed = 11) {
    set.seed(seed)
    Q <- matrix(0, J, 2)
    Q[seq(1, J, 2), 1] <- 1
    Q[seq(2, J, 2), 2] <- 1
    th <- MASS::mvrnorm(n, c(0, 0), matrix(c(1, .5, .5, 1), 2))
    a0 <- runif(J, .8, 1.6); b0 <- rnorm(J)
    thj <- sapply(seq_len(J), function(j) th[, which(Q[j, ] == 1)])
    r <- matrix(rbinom(n * J, 1, plogis(t(a0 * (t(thj) - b0)))), n, J)
    colnames(r) <- paste0("I", seq_len(J))
    list(resp = r, Q = Q)
}
d <- sim2d()

## S1-01 NA in the streaming engine must not crash the session
holed <- d$resp; holed[1, 1] <- NA; holed[5, 3] <- NA
mna <- irtc.mml.2pl(resp = holed, irtmodel = "GPCM", ndim = 2, Q = d$Q,
    verbose = FALSE, method = "streaming")
stopifnot(is.finite(mna$ic$deviance))

## S1-02 the reported log-likelihood is a log-probability and does not
## depend on the node count; the two engines agree on the same model
lls <- vapply(c(21, 31), function(nq) {
    m <- irtc.mml.2pl(resp = d$resp, irtmodel = "GPCM", ndim = 2, Q = d$Q,
        verbose = FALSE, method = "streaming",
        control = list(nodes = seq(-6, 6, length.out = nq)))
    m$ic$loglike
}, numeric(1))
stopifnot(all(lls < 0), abs(diff(lls)) < 1)
uni <- sim2d(n = 600, J = 8, seed = 13)$resp
g <- irtc.mml.2pl(resp = uni, irtmodel = "2PL", ndim = 1, verbose = FALSE,
    method = "grid")
st <- irtc.mml.2pl(resp = uni, irtmodel = "2PL", ndim = 1, verbose = FALSE,
    method = "streaming")
stopifnot(abs(g$ic$deviance - st$ic$deviance) / abs(g$ic$deviance) < 1e-4)

## S2-04/05, S3-07 multidimensional parameters, ids, weights and SEs
set.seed(17); wt <- runif(nrow(d$resp), .5, 3)
Qn <- d$Q; dimnames(Qn) <- list(colnames(d$resp), c("DimA", "DimB"))
dd <- data.frame(pid = seq_len(nrow(d$resp)) + 90000L, d$resp, wt = wt)
m2 <- suppressWarnings(irtc(dd, model = "GPCM", q = Qn, ndim = 2,
    id = "pid", weights = "wt", verbose = FALSE))
pt <- irtc_param_table(m2)
stopifnot(!any(pt$slope_a == 0), !anyNA(pt$difficulty_b),
    identical(pt$item_id, colnames(d$resp)),
    identical(pt$dimension, colnames(Qn)[apply(Qn != 0, 1, which.max)]),
    identical(as.character(irtc_results(m2)$persons$person_id),
        as.character(dd$pid)),
    isTRUE(all.equal(m2$person$pweight,
        wt * nrow(d$resp) / sum(wt), tolerance = 1e-8)),
    all(c("SD.EAP.Dim1", "SD.EAP.Dim2") %in% colnames(m2$person)))

## S2-06 weights reach the classical statistics and the person norms, and
## constant weights reproduce the unweighted values exactly
ct <- irtc_ctt(as.data.frame(d$resp), weights = wt)
stopifnot(isTRUE(all.equal(ct$items$pvalue,
    round(as.numeric(apply(d$resp, 2, function(x) sum(wt * x) / sum(wt))), 4))))
stopifnot(isTRUE(all.equal(
    irtc_ctt(as.data.frame(d$resp), weights = rep(2, nrow(d$resp)))$items,
    irtc_ctt(as.data.frame(d$resp))$items)))
pw <- IRTC:::irtc_prep_case_weights(m2$pweights, nrow(m2$person))
tsc <- irtc_results(m2)$persons[[grep("^t_score",
    names(irtc_results(m2)$persons))[1]]]
stopifnot(abs(sum(pw * tsc) / sum(pw) - 50) < 0.05)

## S1-10 an answer key is written in the data file's own category coding
set.seed(19); nk <- 200
kraw <- data.frame(pid = seq_len(nk),
    Q1 = sample(1:4, nk, TRUE), Q2 = sample(1:4, nk, TRUE),
    Q3 = sample(1:3, nk, TRUE), Q4 = sample(1:3, nk, TRUE))
kcsv <- tempfile(fileext = ".csv")
write.csv(kraw, kcsv, row.names = FALSE)
mk <- irtc(kcsv, model = "2PL", key = c(Q1 = 2, Q2 = 4, Q3 = 1, Q4 = 2),
    id = "pid", verbose = FALSE)
stopifnot(isTRUE(all.equal(as.numeric(colMeans(mk$resp)),
    as.numeric(c(mean(kraw$Q1 == 2), mean(kraw$Q2 == 4),
        mean(kraw$Q3 == 1), mean(kraw$Q4 == 2))))))
stopifnot(irtc_audit_scoring(mk)$status == "ok_fixed")
archived <- mk; archived$usability$package_version <- "1.1.1"
stopifnot(irtc_audit_scoring(archived)$status == "affected",
    length(irtc_audit_scoring(archived)$affected_items) == 4L)

## S3-08 the grid engine refuses a hopeless allocation with advice
e409 <- tryCatch(IRTC:::irtc_grid_memory_guard(N = 85035, nnodes = 21^3,
    D = 3, streaming_possible = TRUE, budget_gb = 16),
    error = function(e) e)
stopifnot(inherits(e409, "irtc_error"), e409$code == "E409")

message("All 1.1.2 regression guards passed.")
