// IRTC
// Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
// SPDX-License-Identifier: GPL-2.0-or-later
// See inst/COPYRIGHTS for licensing details.

#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

// A block of conditional Gaussian priors, each normalized on the full grid.
// Precision matrices are column-major, one flattened matrix per group.
// [[Rcpp::export]]
Rcpp::NumericMatrix irtc_rcpp_pattern_mass(Rcpp::NumericMatrix grid,
        Rcpp::NumericMatrix means, Rcpp::IntegerVector groups,
        Rcpp::NumericMatrix precision, Rcpp::NumericVector constant,
        Rcpp::IntegerVector ids) {
    const int n = grid.nrow(), d = grid.ncol();
    if (n == 0 || d == 0 || means.ncol() != d || groups.size() != means.nrow() ||
        precision.nrow() != static_cast<R_xlen_t>(d) * d ||
        precision.ncol() != constant.size())
        Rcpp::stop("Incompatible conditional prior dimensions.");
    Rcpp::NumericMatrix out(n, ids.size());
    std::vector<double> delta(d);
    for (int j = 0; j < ids.size(); ++j) {
        Rcpp::checkUserInterrupt();
        if (ids[j] < 1 || ids[j] > means.nrow())
            Rcpp::stop("Invalid prior pattern index.");
        const int k = ids[j] - 1, g = groups[k];
        if (g < 0 || g >= precision.ncol())
            Rcpp::stop("Invalid prior group index.");
        const double* inv = precision.begin() + static_cast<R_xlen_t>(g) * d * d;
        double* mass = out.begin() + static_cast<R_xlen_t>(j) * n;
        double peak = -std::numeric_limits<double>::infinity();
        for (int i = 0; i < n; ++i) {
            for (int h = 0; h < d; ++h) delta[h] = grid(i, h) - means(k, h);
            long double quad = 0;
            for (int h = 0; h < d; ++h) {
                double z = 0;
                for (int l = 0; l < d; ++l) z += delta[l] * inv[h * d + l];
                quad += z * delta[h];
            }
            mass[i] = -0.5 * (constant[g] + static_cast<double>(quad));
            peak = std::max(peak, mass[i]);
        }
        long double total = 0;
        for (int i = 0; i < n; ++i) {
            mass[i] = std::exp(mass[i] - peak);
            total += mass[i];
        }
        const double sum = static_cast<double>(total);
        if (!(sum > 0) || !std::isfinite(sum)) {
            std::fill(mass, mass + n, 1.0 / n);
        } else {
            for (int i = 0; i < n; ++i) mass[i] /= sum;
        }
    }
    return out;
}
