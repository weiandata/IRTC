# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

# Working-set estimates in GiB, excluding R startup and allocator overhead.
# Include the previous/best fit while the next E-step is being evaluated.
irtc_grid_working_gb <- function(N, I, D, nnodes, maxK, groups = 1L, stochastic = FALSE) {
  cells <- as.double(N) * nnodes
  posterior <- cells * (if (stochastic) 8 else 5)
  # Item probabilities, counts by group, node products and response work.
  items <- as.double(nnodes) * (I * maxK * (3 + groups) + D * (D + 1))
  (posterior + items + 4 * N * I + 3 * N * D) * 8 / 1024^3
}

irtc_route_decide <- function(method, N, I, D, Q, maxK, simple_structure,
                              has_covariates = FALSE, n_patterns = 1, mem_budget_gb = 6,
                              nnodes = Q^D, groups = 1L, n_threads = 2L,
                              stochastic = FALSE, fast = FALSE) {
  supported <- simple_structure && D >= 1 && !stochastic
  if (method == "streaming" && !supported)
    stop("method='streaming' unsupported for this model ",
         "(non-simple structure or grid-only options); use method='grid'.", call. = FALSE)
  grid <- irtc_grid_working_gb(N, I, D, nnodes, maxK, groups, stochastic)
  width <- min(n_patterns, irtc_pattern_capacity(nnodes))
  # Full coordinates, density work, retained-node copies and occupancy.
  # Prior blocks can overlap during replacement or subsetting.
  lattice <- nnodes * (4 * D + 2 + (if (fast) 10 + n_threads else 0))
  tables <- nnodes * width * (if (fast) 3 else 2)
  persons <- N * (2 * I + 5 * D + 5)
  accum <- (n_threads + 3) * (as.double(I) * maxK * Q + groups * D^2)
  stream <- (lattice + tables + persons + accum) * 8 / 1024^3
  speedup <- NA_real_
  route <- function(engine, reason, fallback = FALSE) {
    list(engine = engine, reason = reason, fell_back = fallback,
         predicted_mem_gb = as.double(N) * nnodes * 8 / 1024^3,
         predicted_speedup = speedup, predicted_grid_gb = grid,
         predicted_streaming_gb = if (supported) stream else NA_real_,
         memory_budget_gb = mem_budget_gb, n_patterns = n_patterns,
         pattern_block_size = if (supported) width else NA_real_)
  }
  if (method != "auto") return(route(method, paste("user:", method)))
  if (!supported) return(route("grid", "non-simple structure or grid-only options -> grid", TRUE))

  t_grid <- as.double(N) * I * nnodes
  t_stream <- as.double(N) * I * Q + (N + n_patterns) * nnodes * D
  speedup <- t_grid / t_stream
  if (stream > mem_budget_gb && grid <= mem_budget_gb)
    return(route("grid", "streaming exceeds memory budget -> grid"))
  if (grid > mem_budget_gb)
    return(route("streaming", "grid exceeds memory budget -> streaming"))
  if (isTRUE(speedup > 1.5))
    return(route("streaming", sprintf("streaming faster (pred %.1fx)", speedup)))
  route("grid", sprintf("grid as fast (pred speedup %.2fx)", speedup))
}

# Honor supplied axes, explicit multidimensional grids and stochastic draws.
irtc_grid_size <- function(nodes, D, snodes) {
  if (snodes > 0) return(snodes)
  if (D > 1L && is.matrix(nodes)) return(nrow(nodes))
  length(nodes)^D
}

# Check the selected engine before expanding a tensor grid. The legacy
# copies argument still supports standalone single-posterior estimates.
irtc_grid_memory_guard <- function(N, nnodes, D, streaming_possible=FALSE,
    budget_gb=NULL, copies=3, required_gb=NULL, engine="grid")
{
    if (is.null(budget_gb)) budget_gb <- irtc_memory_budget_gb()
    posterior_gb <- as.double(N) * nnodes * 8 / 1024^3
    need_gb <- if (is.null(required_gb)) copies * posterior_gb else required_gb
    if (is.finite(need_gb) && need_gb <= budget_gb && nnodes <= .Machine$integer.max) {
        return(invisible(NULL))
    }
    if (streaming_possible) {
        fix_en <- "Use method=\"streaming\" or reduce the number of quadrature nodes."
        fix_zh <- "\u8bf7\u6539\u7528 method=\"streaming\" \u6216\u51cf\u5c11\u79ef\u5206\u8282\u70b9\u6570\u3002"
    } else {
        fix_en <- "Reduce the number of dimensions or quadrature nodes."
        fix_zh <- "\u8bf7\u51cf\u5c11\u7ef4\u5ea6\u6216\u79ef\u5206\u8282\u70b9\u6570\u3002"
    }
    irtc_stop(code="E409",
        en=paste0("The ", engine, " engine exceeds the memory budget or matrix limits (",
            N, " persons, ", nnodes, " nodes, ", D, " dimensions, estimated ",
            signif(need_gb, 4), " GiB, budget ", signif(budget_gb, 4), " GiB)."),
        zh=paste0(engine, " \u5f15\u64ce\u8d85\u51fa\u5185\u5b58\u9884\u7b97\u6216\u77e9\u9635\u4e0a\u9650\uff08",
            N, " \u4eba\uff0c", nnodes, " \u8282\u70b9\uff0c", D, " \u7ef4\uff0c\u9884\u8ba1 ",
            signif(need_gb, 4), " GiB\uff0c\u9884\u7b97 ", signif(budget_gb, 4), " GiB\uff09\u3002"),
        fix_en=fix_en, fix_zh=fix_zh, class="irtc_error_estimation",
        data=list(required_gb=need_gb, posterior_gb=posterior_gb, engine=engine,
            budget_gb=budget_gb, streaming_possible=streaming_possible))
}

# Working-memory budget for the selected engine. mem.maxVSize() reports
# R's vector memory limit in MB (Inf when unlimited); fall back to a conservative
# default when there is no limit to read.
irtc_memory_budget_gb <- function(default_gb=8)
{
    limit_mb <- tryCatch(mem.maxVSize(), error=function(e) NA_real_)
    if (!is.finite(limit_mb) || limit_mb <= 0) {
        return(default_gb)
    }
    limit_mb / 1024
}
