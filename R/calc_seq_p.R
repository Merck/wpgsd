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

#' Sequential p-value for an intersection or elementary hypothesis
#'
#' @param test_analysis The index of the analysis to be tested, such as 1, 2, ...
#' @param test_hypothesis The label of the intersection or elementary hypothesis,
#'   such as `"H1, H2, H3"`, `H1, H2`, `"H1"`.
#' @param p_obs Data frame of nominal p-values with one row per look
#'   through `test_analysis`, an `Analysis` or `analysis` index and numeric
#'   columns `H1`, `H2`, etc. All observed p-values must be in `[0, 1]`.
#' @param n_analysis Total number of analyses.
#' @param alpha_spending_type Boundary type as in [generate_bounds()].
#'   - `0` - Bonferroni. Separate alpha spending for each hypothesis.
#'   - `1` - Fixed alpha spending for all hypotheses. Method 3a in the manuscript.
#'   - `2` - Overall alpha spending for all hypotheses. Method 3b in the manuscript.
#'   - `3` - Separate alpha spending for each hypothesis. Method 3c in the manuscript.
#' @param initial_weight Initial weight assigned to the elementary hypothesis.
#' @param transition_mat Transition matrix.
#' @param z_corr Correlation matrix of the Z statistics.
#' @param spending_fun Spending function.
#' @param spending_fun_par Parameter of the spending function.
#' @param info_frac Information fractions.
#' @param interval Initial search interval. The search expands as necessary
#'   towards 0 or 1. If no crossing is attainable the result is 1.
#' @inheritParams generate_bounds
#' @details For type 1, the cumulative spending fractions `cum_alpha / alpha`
#'   are fixed while the candidate significance level varies. Inversion uses
#'   all active looks through `test_analysis`. Numerical integration may
#'   affect the last digits. Set a seed for reproducible comparisons.
#'
#' @return The sequential p-values of the `test_hypothesis` at the `test_analysis`.
#'
#' @importFrom dplyr %>% filter num_range select
#' @importFrom stats uniroot
#'
#' @export
#'
#' @examples
#' \donttest{
#' calc_seq_p(
#'   test_analysis = 2,
#'   test_hypothesis = "H1, H2, H3",
#'   p_obs = tibble::tibble(
#'     analysis = 1:2,
#'     H1 = c(0.02, 0.0015),
#'     H2 = c(0.01, 0.01),
#'     H3 = c(0.01, 0.004)
#'   ),
#'   alpha_spending_type = 2,
#'   n_analysis = 2,
#'   initial_weight = c(0.3, 0.3, 0.4),
#'   transition_mat = matrix(c(
#'     0.0000000, 0.4285714, 0.5714286,
#'     0.4285714, 0.0000000, 0.5714286,
#'     0.5000000, 0.5000000, 0.0000000
#'   ), nrow = 3, byrow = TRUE),
#'   z_corr = matrix(
#'     c(
#'       1.0000000, 0.7627701, 0.6666667, 0.7071068, 0.5393599, 0.4714045,
#'       0.7627701, 1.0000000, 0.6992059, 0.5393599, 0.7071068, 0.4944132,
#'       0.6666667, 0.6992059, 1.0000000, 0.4714045, 0.4944132, 0.7071068,
#'       0.7071068, 0.5393599, 0.4714045, 1.0000000, 0.7627701, 0.6666667,
#'       0.5393599, 0.7071068, 0.4944132, 0.7627701, 1.0000000, 0.6992059,
#'       0.4714045, 0.4944132, 0.7071068, 0.6666667, 0.6992059, 1.0000000
#'     ),
#'     nrow = 6, byrow = TRUE
#'   ),
#'   corr_order = "analysis",
#'   spending_fun = gsDesign::sfHSD,
#'   spending_fun_par = -4,
#'   info_frac = c(0.5, 1),
#'   interval = c(1e-4, 0.2)
#' )
#' }
calc_seq_p <- function(
  test_analysis = 2,
  test_hypothesis = "H1, H2, H3",
  p_obs = tibble::tibble(
    analysis = 1:2,
    H1 = c(0.02, 0.0015),
    H2 = c(0.01, 0.01),
    H3 = c(0.01, 0.004)
  ),
  alpha_spending_type = 2,
  n_analysis = 2,
  initial_weight = c(0.3, 0.3, 0.4),
  transition_mat = matrix(c(
    0.0000000, 0.4285714, 0.5714286,
    0.4285714, 0.0000000, 0.5714286,
    0.5000000, 0.5000000, 0.0000000
  ), nrow = 3, byrow = TRUE),
  z_corr = matrix(
    c(
      1.0000000, 0.7627701, 0.6666667, 0.7071068, 0.5393599, 0.4714045,
      0.7627701, 1.0000000, 0.6992059, 0.5393599, 0.7071068, 0.4944132,
      0.6666667, 0.6992059, 1.0000000, 0.4714045, 0.4944132, 0.7071068,
      0.7071068, 0.5393599, 0.4714045, 1.0000000, 0.7627701, 0.6666667,
      0.5393599, 0.7071068, 0.4944132, 0.7627701, 1.0000000, 0.6992059,
      0.4714045, 0.4944132, 0.7071068, 0.6666667, 0.6992059, 1.0000000
    ),
    nrow = 6, byrow = TRUE
  ),
  spending_fun = gsDesign::sfHSD,
  spending_fun_par = -4,
  info_frac = seq_len(n_analysis) / n_analysis,
  interval = c(1e-4, 0.2),
  cum_alpha = NULL, alpha = 0.025, corr_order = NULL
) {
  if (missing(z_corr)) corr_order <- "analysis"
  evaluate <- sequential_evaluator(
    test_analysis, p_obs, alpha_spending_type, n_analysis, initial_weight, transition_mat,
    z_corr, spending_fun, spending_fun_par, info_frac, interval, cum_alpha, alpha, corr_order
  )
  evaluate(test_hypothesis)
}

#' Adjusted sequential p-values for a family of hypotheses
#'
#' @description Calculate each local sequential p-value once, then take the
#' maximum over all intersections containing each elementary hypothesis.
#' The same calibration inputs as [generate_bounds()] are used.
#' @inheritParams generate_bounds
#' @inheritParams calc_seq_p
#' @inherit calc_seq_p details
#' @param test_analysis Last observed look to include.
#' @return A list with a local p-value table and an adjusted table containing
#'   each hypothesis, its adjusted p-value and one limiting intersection.
#' @examples
#' obs <- data.frame(Analysis = 1, H1 = .01, H2 = .03)
#' adjusted_seq_p(obs,
#'   w = c(.5, .5), m = matrix(c(0, 1, 1, 0), 2),
#'   corr = diag(2), k = 1
#' )
#' @export
adjusted_seq_p <- function(p_obs, w, m, corr, k, test_analysis = k, type = 2,
                           alpha = 0.025, cum_alpha = NULL, sf = gsDesign::sfHSD,
                           sfparm = -4, t = seq_len(k) / k, interval = c(1e-4, 0.2),
                           corr_order = NULL) {
  weights <- intersection_weights(w, m)
  evaluate <- sequential_evaluator(
    test_analysis, p_obs, type, k, w, m, corr, sf, sfparm,
    t, interval, cum_alpha, alpha, corr_order, weights
  )
  labels <- rownames(weights)
  values <- vapply(labels, evaluate, numeric(1), USE.NAMES = FALSE)
  limiting <- vapply(seq_along(w), function(j) {
    idx <- which(!is.na(weights[, j]))
    idx[which.max(values[idx])]
  }, integer(1))
  list(
    local = tibble::tibble(Analysis = test_analysis, Hypotheses = labels, p = values),
    adjusted = tibble::tibble(
      Analysis = test_analysis, Hypothesis = colnames(weights),
      p = values[limiting], limiting = labels[limiting]
    )
  )
}

sequential_evaluator <- function(look, p_obs, type, k, w, m, corr, sf, sfparm, t, interval,
                                 cum_alpha, alpha, corr_order, weights = intersection_weights(w, m)) {
  if (length(look) != 1L || !is.numeric(look) || !is.finite(look) || look < 1 ||
    look > k || look != floor(look)) {
    stop("test_analysis must be an integer between 1 and n_analysis.", call. = FALSE)
  }
  if (!is.numeric(interval) || length(interval) != 2L || any(!is.finite(interval)) ||
    interval[1] < 0 || interval[2] > 1 || interval[1] >= interval[2]) {
    stop("interval must have two increasing endpoints in [0, 1].", call. = FALSE)
  }
  if (length(alpha) != 1L || !is.numeric(alpha) || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("alpha must be between 0 and 1.", call. = FALSE)
  }
  fractions <- NULL
  if (type == 1) {
    if (is.null(cum_alpha)) stop("Type 1 requires cum_alpha at the reference alpha.", call. = FALSE)
    fractions <- check_spend(cum_alpha, k, alpha) / alpha
  } else if (!is.null(cum_alpha)) {
    stop("Only type 1 accepts cum_alpha.", call. = FALSE)
  }
  corr <- testing_correlation(corr, length(w), k, corr_order)
  p <- observed_p_values(p_obs, colnames(weights), look)
  function(label) {
    members <- intersection_members(label, colnames(weights))
    local <- weights[paste(members, collapse = ", "), ]
    observed <- p[, members, drop = FALSE]
    difference <- function(x) {
      spend <- if (type == 1) x * fractions else NULL
      b <- local_bounds(local, type, k, corr, x, spend, sf, sfparm, t)
      limits <- as.matrix(b[seq_len(look), members, drop = FALSE])
      tested <- limits > 0
      if (!any(tested)) {
        return(1)
      }
      min((observed - limits)[tested])
    }
    # The supplied interval is a starting bracket. Search outside it for
    # strong signals and for weak evidence, staying inside the alpha domain.
    lo <- max(1e-12, interval[1])
    hi <- min(1 - 1e-10, interval[2])
    if (lo >= hi) stop("Search interval too narrow for inversion.", call. = FALSE)
    left <- difference(lo)
    while (left < 0 && lo > 1e-12) {
      lo <- max(1e-12, lo / 10)
      left <- difference(lo)
    }
    if (left <= 0) {
      return(if (left == 0) lo else 0)
    }
    right <- difference(hi)
    while (right > 0 && hi < 1 - 1e-10) {
      hi <- min(1 - 1e-10, 2 * hi)
      right <- difference(hi)
    }
    if (right > 0) {
      return(1)
    }
    uniroot(difference,
      lower = lo, upper = hi, f.lower = left, f.upper = right,
      tol = 1e-9
    )$root
  }
}
