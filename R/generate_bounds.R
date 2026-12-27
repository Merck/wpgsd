# Copyright (c) 2023 Merck & Co., Inc., Rahway, NJ, USA and its affiliates.
# All rights reserved.
#
# This file is part of the wpgsd program.
#
# wpgsd is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

#' Compute p-value boundaries of the parametric MTP method with overall
#' alpha spending for all hypotheses
#'
#' @param type Boundary type.
#'   - `0` = Bonferroni. Separate alpha spending for each hypothesis.
#'   - `1` = Fixed alpha spending for all hypotheses. Method 3a in the manuscript.
#'   - `2` = Overall alpha spending for all hypotheses. Method 3b in the manuscript.
#'   - `3` = Separate alpha spending for each hypothesis. Method 3c in the manuscript.
#' @param k Number of analyses up to the current analysis.
#' @param w Initial weights.
#' @param m Transition matrix.
#' @param corr A labeled correlation matrix of dimension `k * length(w)`
#'   from [generate_corr()] or [compute_correlations()], or a
#'   [CorrelationMatrix] from [generate_corr_s7()].
#' @param corr_order For an unlabeled matrix with multiple hypotheses and
#'   analyses, specify `"analysis"` for H1_A1, H2_A1, H1_A2, ... or
#'   `"hypothesis"` for H1_A1, H1_A2, H2_A1, ... . Labels take precedence.
#' @param alpha Overall one-sided significance level.
#' @param cum_alpha For type 1 only, a nondecreasing vector of `k` cumulative
#'   error probabilities in `[0, alpha]`. A zero increment skips the analysis.
#' @param sf Spending function, or a list of functions for each hypothesis.
#' @param sfparm Spending function parameter, or a list by hypothesis.
#' @param t Spending times, or a list of time vectors by hypothesis.
#'   Each vector has length `k`. Spending times may differ from information
#'   fractions. Types 0 and 3 allow separate specifications. Type 2 uses
#'   a shared specification (the first element for a list). Type 1 ignores
#'   `sf`, `sfparm` and `t`.
#' @param maxpts GenzBretz function maximum number of function values
#'   as integer.
#' @param abseps GenzBretz function absolute error tolerance.
#' @param tol Find root tolerance.
#' @param ... Additional arguments.
#'
#' @return A tibble with `k * (2^length(w) - 1)` rows of nominal p-value
#'   boundaries, one for each analysis and local intersection. A zero
#'   marks an inactive test. `NA` indicates a nonmember. Type 3 includes
#'   the inflation factor `xi` for each active analysis.
#'
#' @importFrom dplyr %>% bind_rows arrange mutate
#' @importFrom gMCPLite gMCP getWeights
#' @importFrom tibble tibble
#' @importFrom stats pnorm uniroot
#'
#' @export
#'
#' @examples
#' # Build the transition matrix
#' m <- matrix(c(
#'   0, 0.5, 0.5,
#'   0.5, 0, 0.5,
#'   0.5, 0.5, 0
#' ), nrow = 3, byrow = TRUE)
#'
#' # Initialize weights
#' w <- c(1 / 3, 1 / 3, 1 / 3)
#'
#' # Input information fraction
#' IF_IA <- c(155 / 305, 160 / 320, 165 / 335)
#'
#' # Input event count of intersection of paired hypotheses - Table 2
#' event <- tibble::tribble(
#'   ~H1, ~H2, ~Analysis, ~Event,
#'   1, 1, 1, 155,
#'   2, 2, 1, 160,
#'   3, 3, 1, 165,
#'   1, 2, 1, 85,
#'   1, 3, 1, 85,
#'   2, 3, 1, 85,
#'   1, 1, 2, 305,
#'   2, 2, 2, 320,
#'   3, 3, 2, 335,
#'   1, 2, 2, 170,
#'   1, 3, 2, 170,
#'   2, 3, 2, 170
#' )
#'
#' # Treat Table 2 as cumulative null information for a shared control
#' gs_corr <- generate_corr(event, type = "common_control")
#'
#' # Generate bounds
#' generate_bounds(
#'   type = 3,
#'   k = 2,
#'   w = w,
#'   m = m,
#'   corr = gs_corr,
#'   alpha = 0.025,
#'   sf = list(gsDesign::sfLDOF, gsDesign::sfLDOF, gsDesign::sfLDOF),
#'   sfparm = list(0, 0, 0),
#'   t = list(c(IF_IA[1], 1), c(IF_IA[2], 1), c(IF_IA[3], 1))
#' )
generate_bounds <- function(type = 1, k = 2, w, m, corr, alpha = 0.025, cum_alpha = NULL,
                            maxpts = 50000, abseps = 0.00001, tol = 1e-10,
                            sf = gsDesign::sfHSD, sfparm = -4, t = seq_len(k) / k,
                            ..., corr_order = NULL) {
  if (length(k) != 1L || !is.numeric(k) || !is.finite(k) || k < 1 || k != floor(k)) {
    stop("k must be a positive integer.", call. = FALSE)
  }
  corr <- testing_correlation(corr, length(w), k, corr_order)
  weights <- intersection_weights(w, m)
  bounds <- lapply(seq_len(nrow(weights)), function(j) {
    local_bounds(weights[j, ], type, k, corr, alpha, cum_alpha, sf, sfparm, t,
                 maxpts, abseps, tol)
  })
  dplyr::arrange(dplyr::bind_rows(bounds), Analysis, Hypotheses)
}

# Compute one local test. Sequential p-value inversion calls only the requested
# intersection, with its fixed weights and already ordered correlation matrix.
local_bounds <- function(weights, type, k, corr, alpha, cum_alpha, sf, sfparm, t,
                         maxpts = 50000, abseps = 1e-5, tol = 1e-10) {
  if (length(type) != 1L || !type %in% 0:3) stop("Unknown boundary type.", call. = FALSE)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("alpha must be between 0 and 1.", call. = FALSE)
  }
  if (type == 1 && is.null(cum_alpha)) stop("Type 1 requires cum_alpha.", call. = FALSE)
  if (type != 1 && !is.null(cum_alpha)) stop("Only type 1 accepts cum_alpha.", call. = FALSE)
  n <- length(weights)
  members <- which(!is.na(weights))
  active <- which(weights > 0)
  p <- matrix(NA_real_, k, n, dimnames = list(NULL, paste0("H", seq_len(n))))
  p[, members] <- 0
  xi <- rep(NA_real_, k)
  if (type %in% c(1, 2)) {
    if (type == 2) {
      fun <- spending_argument(sf, 1, n)
      cum_alpha <- fun(alpha = alpha, t = spending_argument(t, 1, n),
                       param = spending_argument(sfparm, 1, n))$spend
    }
    spend <- check_spend(cum_alpha, k, alpha)
    base <- matrix(weights[active], k, length(active), byrow = TRUE)
  } else {
    # Construct the Bonferroni reference once for all analyses.
    base <- matrix(0, k, length(active))
    spend <- numeric(k)
    for (j in seq_along(active)) {
      h <- active[j]
      idx <- h + (seq_len(k) - 1) * n
      level <- alpha * weights[h]
      fun <- spending_argument(sf, h, n)
      param <- spending_argument(sfparm, h, n)
      time <- spending_argument(t, h, n)
      target <- check_spend(fun(alpha = level, t = time, param = param)$spend, k, level)
      spend <- spend + target
      looks <- which(diff(c(0, target)) > 0)
      if (length(looks) == 1L) {
        base[looks, j] <- target[looks]
      } else if (length(looks) > 1L) {
        # Omit inactive looks so an unchanged spend is exactly zero.
        info <- corr[idx[looks], idx[looks[length(looks)]]]^2
        if (any(diff(c(0, info)) <= 0)) {
          stop("Information must increase at active analyses.", call. = FALSE)
        }
        gs <- gsDesign::gsDesign(
          k = length(looks), test.type = 1, usTime = time[looks], n.I = info,
          alpha = level, beta = min(.1, (1 - level) / 2), sfu = fun, sfupar = param
        )
        base[looks, j] <- pnorm(gs$upper$bound, lower.tail = FALSE)
      }
    }
  }

  if (type == 0 || (type == 3 && length(active) == 1L)) {
    p[, active] <- base
    if (type == 3) xi[spend > 0] <- 1
  } else if (length(active)) {
    for (i in which(diff(c(0, spend)) > 0)) {
      # Only statistics actually tested contribute to cumulative crossing.
      idx <- as.vector(outer(active, (seq_len(i) - 1) * n, "+"))
      previous <- as.vector(t(p[seq_len(i - 1), active, drop = FALSE]))
      current <- base[i, ]
      keep <- c(previous, current) > 0
      sig <- corr[idx[keep], idx[keep], drop = FALSE]
      previous <- previous[previous > 0]
      current <- current[current > 0]
      if (!length(current)) stop("No positive boundary at an active analysis.", call. = FALSE)
      if (!length(previous) && length(current) == 1L) {
        scale <- spend[i] / current
      } else {
        # A local boundary cannot exceed the entire cumulative error budget.
        # Use a wider bracket if needed for very small weights.
        upper <- min(1 / max(current), if (type == 3) 10 else 5 * spend[i])
        upper <- max(upper, spend[i] / max(current))
        objective <- function(x) {
          find_astar(spend[i], previous, x, current, sig, maxpts, abseps)
        }
        lower <- if (type == 3) 0.5 else 0
        left <- objective(lower)
        if (left > 0 && lower > 0) {
          lower <- 0
          left <- objective(lower)
        }
        scale <- uniroot(objective, lower = lower, upper = upper, f.lower = left, tol = tol)$root
      }
      p[i, active] <- scale * base[i, ]
      if (type == 3) xi[i] <- scale
    }
  }
  out <- tibble::tibble(Analysis = seq_len(k),
                        Hypotheses = paste0("H", members, collapse = ", "))
  out <- dplyr::bind_cols(out, as.data.frame(p))
  if (type == 3) out$xi <- xi
  out
}
