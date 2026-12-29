% Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
% SPDX-License-Identifier: GPL-2.0-or-later
\name{irtc_results}
\alias{irtc_results}
\alias{irtc_json}
\alias{print.irtc_results}
\title{Machine-Readable Results with a Stable Schema}
\description{
Extracts fitted-model results as tidy data frames with a stable,
documented schema aimed at automated callers (pipelines, AI agents).
Column names are fixed English snake_case identifiers and never depend on
the language option. \code{irtc_json} exports the same content as JSON
(requires the optional \pkg{jsonlite} package).

Schema v1.2 components: \code{model_info} (one row: schema and package
version, model, sizes, deviance, AIC/BIC, EAP reliability, iterations,
and \code{dimension_names} when a Q matrix was supplied),
\code{items} (per item: parameters, classical statistics, fit, quality
rating and bilingual reasons/advice, plus a \code{status} column, for
polytomous items semantic step difficulties and rare-category
annotations, and for multidimensional models \code{dimension} and
\code{n_loadings}), \code{persons} (per person: ID, number answered, raw
score, EAP, SE, percentile, T score; ability/SE headers use the Q
dimension names when available), \code{cleaning_log} and
\code{check_issues} (present when the model was fitted via
\code{\link{irtc}}). Schema 1.2 is additive over 1.1: existing column
names and meanings are unchanged.

In \code{model_info}, \code{package_version} identifies the exporter.
The separate \code{fit_version}, \code{scoring_version} and
\code{scoring_revision} fields retain the recorded provenance, with
\code{NA} for missing stamps. Save the R object with \code{saveRDS}
to preserve the exact scored item set and original codes for auditing.

Sampling weights given to \code{\link{irtc}} are honoured throughout: the
item statistics share one population with the IRT parameters, and the
norm-referenced person columns \code{percentile} and \code{t_score} are
computed on the weighted sample, so a percentile is the share of the
represented population below that person. Pass \code{weights} to override
the weights stored on the model. The ability estimates and their standard
errors are person-level quantities and are never weighted. Items declared in the Q matrix but not
estimated keep a row with \code{status} \code{"dropped_no_response"} or
\code{"declared_not_estimated"}. When rows were excluded, the additional
\code{drop_reason} field distinguishes \code{no_response},
\code{zero_variance} and \code{absent_from_data}. See the package file
\code{inst/llms.txt} for the full schema reference.
}
\usage{
irtc_results(mod, resp = NULL, weights = NULL)

irtc_json(mod, file = NULL, resp = NULL, pretty = TRUE)

\method{print}{irtc_results}(x, lang = irtc_lang(), \dots)
}
\arguments{
\item{mod}{A fitted \code{irtc} model object; \code{irtc_json} also
    accepts an \code{irtc_results} object.}
\item{resp}{The response data; only needed when the model object does not
    store it. Supply the cleaned sample in fitted row and column order.
    Mismatched dimensions or labels raise \code{E403}.}
\item{weights}{Optional case (sampling) weights, one per person, used for
    the norm-referenced \code{percentile} and \code{t_score} columns and
    for the item statistics. Defaults to the case weights stored on the
    model. Overrides recompute item diagnostics and ratings. Constant
    weights reproduce the unweighted values exactly. Invalid vectors
    raise \code{E410} before extraction.}
\item{file}{Optional path; when given, the JSON is written there (UTF-8)
    and the path is returned invisibly.}
\item{pretty}{Logical: pretty-print the JSON?}
\item{x}{An \code{irtc_results} object.}
\item{lang}{Output language, \code{"zh"} or \code{"en"}.}
\item{\dots}{Ignored.}
}
\value{
\code{irtc_results} returns an object of class \code{irtc_results}, a list
of data frames as described above. \code{irtc_json} returns a JSON string,
or invisibly the file path when \code{file} is given.
}
\seealso{\code{\link{irtc}}, \code{\link{irtc_excel}}}
\examples{
set.seed(1)
theta <- rnorm(150)
resp <- as.data.frame(sapply(seq(-1, 1, length.out = 5), function(b) {
    as.numeric(runif(150) < plogis(theta - b))
}))
mod <- irtc(resp, model = "1PL", verbose = FALSE)

res <- irtc_results(mod)
res$model_info
head(res$items)

if (requireNamespace("jsonlite", quietly = TRUE)) {
    json <- irtc_json(mod)
    substr(json, 1, 80)
}
}
