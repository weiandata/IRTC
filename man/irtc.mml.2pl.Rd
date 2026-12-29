% Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
% SPDX-License-Identifier: GPL-2.0-or-later
\name{irtc.mml.2pl}
\alias{irtc.mml.2pl}
\title{
Marginal Maximum Likelihood Estimation of Slope (Discrimination) Item Response Models
}
\description{
Estimates unidimensional and multidimensional item response models with
estimated item slopes (discriminations) by marginal maximum likelihood
(MML). Supported models are the two-parameter logistic model (\code{"2PL"}),
the generalized partial credit model (\code{"GPCM"}), their design-matrix
and slope-group variants (\code{"GPCM.design"}, \code{"2PL.groups"},
\code{"GPCM.groups"}).
}
\usage{
irtc.mml.2pl(resp, Y = NULL, group = NULL, irtmodel = "2PL",
   formulaY = NULL, dataY = NULL, ndim = 1, pid = NULL,
   xsi.fixed = NULL, xsi.inits = NULL, beta.fixed = NULL, beta.inits = NULL,
   variance.fixed = NULL, variance.inits = NULL, est.variance = FALSE,
   A = NULL, B = NULL, B.fixed = NULL, Q = NULL, est.slopegroups = NULL,
   E = NULL, gamma.init = NULL, pweights = NULL, userfct.variance = NULL,
   variance.Npars = NULL, item.elim = TRUE, verbose = TRUE,
   method = c("auto", "grid", "streaming"), control = list())
}
\arguments{
\item{resp}{A data frame or matrix of item responses (\code{NA} = missing).}
\item{Y}{Optional covariate matrix for the latent regression.}
\item{group}{Optional integer vector of group identifiers for multiple groups.}
\item{irtmodel}{The estimated model: one of \code{"2PL"}, \code{"GPCM"}, \code{"GPCM.design"}, \code{"2PL.groups"}, \code{"GPCM.groups"}.}
\item{formulaY}{Optional formula for the latent regression (with \code{dataY}).
It takes precedence over \code{Y}. Both engines use the same predictors
with the formula intercept removed. Supply complete, row-aligned data.}
\item{dataY}{Optional covariate data frame used with \code{formulaY}.}
\item{ndim}{Number of latent dimensions (when no \code{Q}/\code{B} is given).}
\item{pid}{Optional vector of person identifiers.}
\item{xsi.fixed}{Optional matrix (index, value) fixing item intercept parameters.}
\item{xsi.inits}{Optional matrix of initial item parameters.}
\item{beta.fixed}{Optional matrix fixing regression coefficients, or \code{FALSE}.}
\item{beta.inits}{Optional matrix of initial regression coefficients.
Each row gives a predictor index, dimension index and starting value.
Fixed coefficients take precedence.}
\item{variance.fixed}{Optional matrix fixing covariance entries.}
\item{variance.inits}{Optional initial covariance matrix.}
\item{est.variance}{Logical: estimate the covariance matrix? (default \code{FALSE}).}
\item{A}{Optional design array for item intercepts.}
\item{B}{Optional design array for item slopes.}
\item{B.fixed}{Optional matrix fixing entries of the slope array \code{B}.}
\item{Q}{Optional loading (Q-) matrix mapping items to dimensions.}
\item{est.slopegroups}{Optional vector grouping items that share a common estimated slope.}
\item{E}{Optional design array used with \code{est.slopegroups} / \code{GPCM.design}.}
\item{gamma.init}{Optional initial values for the estimated slope parameters.}
\item{pweights}{Optional vector of person (case) weights.}
\item{userfct.variance}{Optional user function constraining the covariance matrix.}
\item{variance.Npars}{Number of estimated parameters in a user-constrained covariance.}
\item{item.elim}{Logical: eliminate items with empty response categories?}
\item{verbose}{Logical: print estimation progress?}
\item{method}{Estimation engine. \code{"grid"} is the standard full-quadrature path. \code{"streaming"} routes to a dimension-factorized streaming engine for large between-item (simple-structure) multidimensional 2PL/GPCM models; it supports latent regression (\code{Y}), multiple groups (\code{group}, with per-group covariances), and case weights (\code{pweights}), but not the advanced item-design arguments (\code{A}, \code{B}, \code{xsi.fixed}, etc.), which force \code{"grid"}. \code{"auto"} (default) predicts which engine is faster from \code{(N, items, dims, nodes, unique covariate patterns)} and routes accordingly (falling back to \code{"grid"} for unidimensional/small/unsupported models); the chosen engine and reasoning are returned in the \code{routing} component of the result. With case weights the result also reports the Kish effective sample size in \code{n_eff}.}
\item{control}{List of control arguments (e.g. \code{maxiter}, \code{conv}, \code{nodes}, \code{Msteps}). Performance-related elements: \code{n_threads} (threads for the parallel E-step and slope M-step; default and maximum = 2), \code{fast} (logical, default \code{FALSE}; approximate mode pruning negligible-weight quadrature nodes), \code{fast_threshold} (pruning cutoff, default \code{1e-6}), and \code{acceleration} (\code{"none"} default, or \code{"squarem"}/\code{"Ramsay"}/\code{"Yu"} to accelerate the grid EM). The streaming engine additionally accepts \code{reg} for opt-in statistical regularization (\code{slope_penalty}, \code{slope_max}, \code{sigma_shrink}, and \code{sigma_shrink_pooled} for shrinking per-group covariances toward the pooled estimate; default off), and \code{group_structure} (\code{"full"} = independent per-group covariances, default; \code{"mean"} = shared covariance with free group means).

With \code{fast=TRUE}, the streaming engine prunes low-mass nodes
after a full-grid burn-in. The budget \code{mass_budget} (default
\code{1e-3}) controls the combined prior and posterior mass used in
pruning. The engine takes the union of the nodes retained for each
covariate and group pattern. The budget does not bound estimation error.

By default, \code{verify="stratified"} compares full and pruned grids
at the fitted parameters on a stratified sample of respondents
(\code{verify_n}, \code{verify_seed}). The sample covers groups, high
weights, extreme responses and high missingness. The \code{accuracy_report}
contains error quantiles. Its \code{met} flag checks four 95th percentiles
against their tolerances: relative deviance error (\code{tol_deviance}),
absolute EAP error (\code{tol_eap}), posterior moment error
(\code{tol_moment}) and one-step parameter change (\code{tol_par}).
If verification fails, \code{refine=TRUE} allows up to three additional
fits, each with one quarter of the preceding budget. Check \code{met}
again before using the results.}
}
\value{
The fit includes \code{converged} and \code{termination_reason}
(\code{"converged"} or \code{"maxiter"}). Grid fits also identify the
lowest objective iteration in \code{selected_iteration}. The reported
likelihood and posterior scores use the returned parameters. Deterministic
quadrature normalizes the prior over the nodes. Information criteria use
the number of persons with at least one observed response. The adjusted
BIC penalty is \eqn{p \log((n+2)/24)}. AICc is undefined when
\eqn{n \le p+1} and is returned as \code{NA}.


An object of class \code{irtc} (see \code{\link{irtc.mml}}) with, in addition,
the estimated slope array \code{B} and the slope parameter vector. \code{ic} is a
one-row data frame from either engine. The \code{person} table carries the
caller's \code{pid}, the case weights normalised to mean 1, the EAP estimates and
their posterior standard errors (\code{SD.EAP.Dim1}, ...). Streaming-engine
fits also carry a \code{routing} component (chosen engine and reasoning) and, when
\code{fast=TRUE} with verification on, an \code{accuracy_report}: a measured,
stratified approximation check (per-metric error quantiles plus a \code{met}
verdict). The check estimates pruning error at the fitted parameters,
without bounding differences between separately refitted models.
\code{prior_mass_dropped} is the case-weighted average discarded prior
probability across the fitted population. \code{node_fraction_dropped}
is the fraction of grid points removed. Sampling uses up to \code{verify_n}
distinct respondents and restores the caller's random number state.
}
\section{Missing responses}{
Both engines treat \code{NA} as missing at random: the item contributes a
likelihood factor of 1 for that person and no expected counts, so no case has
to be dropped. Persons with no responses at all are kept and sit at the prior
mean.
}
\section{Comparing models}{
The reported \code{deviance}, \code{loglike} and the information criteria in
\code{ic} are marginal log-probabilities of the discretised model, on the same
scale for both engines. They may therefore be compared across the \code{"grid"}
and \code{"streaming"} paths, across different \code{ndim}, and across
different \code{control$nodes} settings, up to the quadrature accuracy itself.
Use \code{\link{logLik}}, \code{AIC}, \code{BIC} or \code{anova} on the
fitted objects.

Two cautions. First, quadrature accuracy is finite: comparisons are only as
good as the node grid, so keep the nodes fixed when comparing models. Second,
when an estimated latent correlation reaches the boundary the model has
degenerated to a lower-dimensional one; a warning with code \code{W427} is
raised, and the criteria and EAP reliabilities of such a fit are computed on a
grid that can no longer resolve the collapsed covariance.
}
\section{Model choice for dichotomous items}{
For strictly dichotomous (0/1) data \code{irtmodel = "GPCM"} is mathematically
equivalent to \code{irtmodel = "2PL"}: with two categories the generalised
partial credit model reduces to the two-parameter logistic. Switching to
\code{"GPCM"} therefore does not by itself change the model; only
\code{ndim} / \code{Q} do.
}
\section{Routing and groups}{
Automatic routing uses the grid engine for fixed or initial parameters,
free latent variances, custom variance functions, ridge regression and
stochastic nodes. Explicit streaming rejects incompatible specifications.
Use \code{xsi.fixed} for fixed thresholds. Threshold priors are unsupported
in these slope models. A grouped streaming fit stores one-based \code{group}
codes into \code{groups}, a covariance matrix per group and, in the absence
of predictors, group means in \code{gmean}. With covariates the mean is
\code{Y} times \code{beta}. Include any desired group contrasts in the design.
}
\section{Mixed-category GPCM}{
When GPCM items have different observed maximum scores, estimation uses the
grid engine, including when \code{method = "streaming"} is requested.
The reason is recorded in \code{routing}. Person maximum scores sum the
item maxima for the items each person answered.
}
\section{Streaming convergence}{
The streaming engine defaults to \code{maxiter = 80} and
\code{conv = 1e-4}. Supply them in \code{control} to set the outer iteration
limit and the absolute deviance change used for convergence.
}
\section{Memory}{
The streaming engine forms conditional prior probabilities in blocks
targeting 4 MiB per table, with at least one full node column per block.
Patterns shared across people use the same column. Fast mode takes the
union of retained nodes over all blocks before pruning. Final scoring
still uses the full grid. Blocking can change floating-point summation
order but does not change the nodes or convergence criteria.

The \code{routing} component retains \code{predicted_mem_gb} for one
person-by-node matrix. \code{predicted_grid_gb} and
\code{predicted_streaming_gb} estimate working memory in GiB, including
temporary arrays. The latter is missing for grid-only designs.
\code{n_patterns} estimates the number of distinct input patterns.
\code{pattern_block_size} estimates the number of columns per prior block.
These are planning estimates, excluding R startup, allocator overhead
and unrelated objects. Actual peak resident memory can differ.

Automatic selection considers the memory estimates before comparing
predicted speed. The budget (\code{memory_budget_gb}) is the R vector
heap limit when finite, otherwise 8 GiB. An explicit engine request
still respects this limit. Error \code{E409} signals a working estimate
above budget or a grid exceeding the matrix row limit. The number of
nodes is never reduced automatically.
}
\seealso{
\code{\link{irtc.mml}} for fixed-slope (Rasch / PCM / RSM) models.
}
\examples{
\donttest{
data(data.sim.rasch)
mod1 <- irtc.mml.2pl(resp = data.sim.rasch, irtmodel = "2PL")
summary(mod1)

data(data.gpcm)
mod2 <- irtc.mml.2pl(resp = data.gpcm, irtmodel = "GPCM")
summary(mod2)
}
}
\keyword{models}
