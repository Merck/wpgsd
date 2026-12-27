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

#' Check event data for correlation computation
#'
#' @description
#' This function validates event data before correlation computation.
#' It ensures the data has the correct structure and satisfies all mathematical
#' requirements for computing correlations.
#'
#' @param event A data.frame or tibble containing event data with columns
#'   H1, H2, Analysis, and Event
#'
#' @return `TRUE` if validation passes (invisible), otherwise stops with
#'   descriptive error message
#'
#' @details
#' This function performs comprehensive validation including:
#' - Required columns and data types
#' - H1 <= H2 requirement for correlation computation
#' - Sequential hypothesis and analysis indices
#' - Diagonal entries exist for all off-diagonal entries
#' - Unique combinations of H1, H2, Analysis
#'
#' @examples
#' library(tibble)
#'
#' # Valid event data
#' event_data <- tibble(
#'   H1 = c(1, 2, 1, 1, 2, 1),
#'   H2 = c(1, 2, 2, 1, 2, 2),
#'   Analysis = c(1, 1, 1, 2, 2, 2),
#'   Event = c(155, 160, 85, 305, 320, 170)
#' )
#' check_event_data(event_data)
#'
#' @export
check_event_data <- function(event) {
  # Check that event is a data frame
  if (!is.data.frame(event)) {
    stop("'event' must be a data frame", call. = FALSE)
  }

  # Use core validation function with strict level (includes H1 <= H2 requirement)
  validate_event_data_core(event, validation_level = "strict")
}

#' Compute correlations from event data
#'
#' @description
#' Computes correlations for overlapping populations or for comparisons
#' against a common control. See [generate_corr()] for the assumptions and
#' event-table layout for each design.
#'
#' @param event A data frame with columns H1, H2, Analysis, and Event containing
#'   event count data for correlation computation
#' @param check Logical indicating whether to perform input validation (default: TRUE)
#' @param return_matrix Logical indicating whether to return as matrix (TRUE) or
#'   data frame (FALSE). Default: TRUE
#' @inheritParams generate_corr
#'
#' @return If return_matrix=TRUE, returns a symmetric correlation matrix
#'   ordered by hypothesis then analysis. Use [generate_corr()] for the
#'   analysis-first ordering expected by [generate_bounds()].
#'   If return_matrix=FALSE, returns a data frame with columns H1, H2, Analysis1,
#'   Analysis2, Correlation.
#'
#' @examples
#' library(tibble)
#'
#' # Sample event data for overlapping populations
#' event_data <- tribble(
#'   ~H1, ~H2, ~Analysis, ~Event,
#'   1, 1, 1, 80,
#'   2, 2, 1, 100,
#'   1, 2, 1, 60,
#'   1, 1, 2, 120,
#'   2, 2, 2, 150,
#'   1, 2, 2, 80
#' )
#'
#' # Get correlation matrix
#' corr_matrix <- compute_correlations(event_data)
#'
#' # Get detailed data frame
#' corr_df <- compute_correlations(event_data, return_matrix = FALSE)
#'
#' @export
compute_correlations <- function(event, check = TRUE, return_matrix = TRUE,
                                 type = c("overlap_population", "common_control"),
                                 allocation = NULL) {
  type <- match.arg(type)
  if (!is.null(allocation) && type != "common_control") {
    stop("Specify type = 'common_control' to use allocation.", call. = FALSE)
  }

  # Perform input validation if requested
  if (check) {
    check_event_data(event)
  }

  M <- max(event$H1, event$H2)
  K <- max(event$Analysis)

  if (type == "common_control") {
    results <- common_control_pairs(event, M, K, allocation)
    if (!return_matrix) return(results)
    return(gen_corr(results, M = M, K = K))
  }

  results <- data.frame(
    H1 = integer(0),
    H2 = integer(0),
    Analysis1 = integer(0),
    Analysis2 = integer(0),
    Correlation = numeric(0)
  )

  # Compute correlations for all pairs of test statistics
  for (m1 in seq_len(M)) {
    for (k1 in seq_len(K)) {
      for (m2 in seq_len(M)) {
        for (k2 in seq_len(K)) {
          if (m1 == m2 && k1 == k2) {
            # Diagonal correlation is 1
            corr_val <- 1
          } else if (m1 == m2) {
            # Same hypothesis, different analyses: n_mk1 / sqrt(n_mk1 * n_mk2)
            n_mk1_row <- event[event$H1 == m1 & event$H2 == m1 & event$Analysis == k1, ]
            n_mk2_row <- event[event$H1 == m2 & event$H2 == m2 & event$Analysis == k2, ]

            if (nrow(n_mk1_row) > 0 && nrow(n_mk2_row) > 0) {
              n_mk1 <- n_mk1_row$Event[1]
              n_mk2 <- n_mk2_row$Event[1]
              if (k1 <= k2) {
                corr_val <- n_mk1 / sqrt(n_mk1 * n_mk2)
              } else {
                corr_val <- n_mk2 / sqrt(n_mk1 * n_mk2)
              }
            } else {
              next # Skip if data not available
            }
          } else if (k1 == k2) {
            # Same analysis, different hypotheses: n_m1m2k / sqrt(n_m1k * n_m2k)
            # Find the off-diagonal entry
            if (m1 < m2) {
              off_diag_row <- event[event$H1 == m1 & event$H2 == m2 & event$Analysis == k1, ]
            } else {
              off_diag_row <- event[event$H1 == m2 & event$H2 == m1 & event$Analysis == k1, ]
            }

            n_m1k_row <- event[event$H1 == m1 & event$H2 == m1 & event$Analysis == k1, ]
            n_m2k_row <- event[event$H1 == m2 & event$H2 == m2 & event$Analysis == k1, ]

            if (nrow(off_diag_row) > 0 && nrow(n_m1k_row) > 0 && nrow(n_m2k_row) > 0) {
              n_m1m2k <- off_diag_row$Event[1]
              n_m1k <- n_m1k_row$Event[1]
              n_m2k <- n_m2k_row$Event[1]
              corr_val <- n_m1m2k / sqrt(n_m1k * n_m2k)
            } else {
              next # Skip if data not available
            }
          } else {
            # Different hypotheses and analyses: n_m1m2k1 / sqrt(n_m1k1 * n_m2k2)
            # Find the off-diagonal entry for the earlier analysis
            if (m1 < m2) {
              off_diag_row <- event[event$H1 == m1 & event$H2 == m2 & event$Analysis == min(k1, k2), ]
            } else {
              off_diag_row <- event[event$H1 == m2 & event$H2 == m1 & event$Analysis == min(k1, k2), ]
            }

            n_m1k1_row <- event[event$H1 == m1 & event$H2 == m1 & event$Analysis == k1, ]
            n_m2k2_row <- event[event$H1 == m2 & event$H2 == m2 & event$Analysis == k2, ]

            if (nrow(off_diag_row) > 0 && nrow(n_m1k1_row) > 0 && nrow(n_m2k2_row) > 0) {
              n_m1m2_early <- off_diag_row$Event[1]
              n_m1k1 <- n_m1k1_row$Event[1]
              n_m2k2 <- n_m2k2_row$Event[1]
              corr_val <- n_m1m2_early / sqrt(n_m1k1 * n_m2k2)
            } else {
              next # Skip if data not available
            }
          }

          # Add result
          results <- rbind(results, data.frame(
            H1 = m1,
            H2 = m2,
            Analysis1 = k1,
            Analysis2 = k2,
            Correlation = corr_val
          ))
        }
      }
    }
  }

  if (return_matrix) {
    return(gen_corr(results, M = M, K = K))
  } else {
    return(results)
  }
}

#' Convert correlation data frame to correlation matrix
#'
#' @description
#' Transforms a data frame of correlation results into a symmetric correlation matrix
#' with proper labeling.
#'
#' @param corr_df A data frame with columns H1, H2, Analysis1, Analysis2, Correlation
#' @param M Number of hypotheses (if NULL, inferred from data)
#' @param K Number of analyses (if NULL, inferred from data)
#'
#' @return A symmetric correlation matrix of size (M*K) x (M*K)
#'
#' @examples
#' # Create sample correlation data frame
#' corr_df <- data.frame(
#'   H1 = c(1, 1, 2, 1, 2, 2),
#'   H2 = c(1, 2, 2, 1, 1, 2),
#'   Analysis1 = c(1, 1, 1, 2, 2, 2),
#'   Analysis2 = c(1, 1, 1, 2, 2, 2),
#'   Correlation = c(1, 0.5, 1, 1, 1, 1)
#' )
#'
#' corr_matrix <- gen_corr(corr_df, M = 2, K = 2)
#'
#' @export
gen_corr <- function(corr_df, M = NULL, K = NULL) {
  # Infer M and K if not provided
  if (is.null(M)) M <- max(corr_df$H1, corr_df$H2)
  if (is.null(K)) K <- max(corr_df$Analysis1, corr_df$Analysis2)

  # Create matrix dimensions: M * K
  n_dim <- M * K

  # Initialize correlation matrix
  corr_matrix <- matrix(0, nrow = n_dim, ncol = n_dim)

  # Create row and column names (hypothesis-major order: H1A1, H1A2, H2A1, H2A2)
  row_names <- character(n_dim)
  for (m in seq_len(M)) {
    for (k in seq_len(K)) {
      idx <- (m - 1) * K + k
      row_names[idx] <- paste0("H", m, "_A", k)
    }
  }
  rownames(corr_matrix) <- row_names
  colnames(corr_matrix) <- row_names

  # Fill matrix using proper indexing (hypothesis-major)
  for (i in seq_len(nrow(corr_df))) {
    h1 <- corr_df$H1[i]
    h2 <- corr_df$H2[i]
    k1 <- corr_df$Analysis1[i]
    k2 <- corr_df$Analysis2[i]
    corr_val <- corr_df$Correlation[i]

    # Convert to matrix indices (hypothesis-major: H1A1, H1A2, H2A1, H2A2)
    row_idx <- (h1 - 1) * K + k1
    col_idx <- (h2 - 1) * K + k2

    # Fill both symmetric positions
    corr_matrix[row_idx, col_idx] <- corr_val
    corr_matrix[col_idx, row_idx] <- corr_val
  }

  return(corr_matrix)
}

# Convert hypothesis-major ordering to the analysis blocks used for testing.
analysis_order <- function(corr, K) {
  idx <- order(rep(seq_len(K), length.out = nrow(corr)))
  corr[idx, idx, drop = FALSE]
}

# Recover cumulative information for each experimental arm and the control.
# Each column corresponds to one analysis.
common_control_pairs <- function(event, M, K, allocation) {
  if (M < 2) {
    stop("At least two comparisons are needed to identify the shared control.", call. = FALSE)
  }

  info <- vapply(seq_len(K), function(k) {
    at_look <- event$Analysis == k
    diag_rows <- at_look & event$H1 == event$H2
    control <- event$Event[at_look & event$H1 != event$H2]
    if (length(control) != choose(M, 2) || length(unique(control)) != 1L) {
      stop("All pairs must share the same control count at analysis ", k, ".", call. = FALSE)
    }
    totals <- event$Event[diag_rows][match(seq_len(M), event$H1[diag_rows])]
    c(totals - control[1], control[1])
  }, numeric(M + 1))

  if (any(!is.finite(info)) || any(info < 0)) {
    stop("Every arm needs finite, non-negative cumulative counts.", call. = FALSE)
  }
  if (K > 1 && any(info[, -1] < info[, -K])) {
    stop("Cumulative counts for each arm must be non-decreasing.", call. = FALSE)
  }
  if (!is.null(allocation)) {
    if (!is.numeric(allocation) || !is.null(dim(allocation)) || length(allocation) != M + 1 ||
        any(!is.finite(allocation)) || any(allocation <= 0)) {
      stop("Supply one positive finite allocation weight per arm, with control last.", call. = FALSE)
    }
    # Pool all arms once, then impose the planned null information ratios.
    info <- outer(allocation / sum(allocation), colSums(info))
  }
  if (any(info <= 0)) {
    stop("Every arm must have positive information at every analysis.", call. = FALSE)
  }

  # For looks k <= l, Cov(estimate_k, estimate_l) = 1 / information_l.
  # Distinct contrasts share only the control contribution.
  variance <- 1 / info
  control_var <- variance[M + 1, ]
  contrast_var <- sweep(variance[seq_len(M), , drop = FALSE], 2, control_var, "+")
  pairs <- expand.grid(
    Analysis2 = seq_len(K), H2 = seq_len(M),
    Analysis1 = seq_len(K), H1 = seq_len(M), KEEP.OUT.ATTRS = FALSE
  )
  later <- pmax(pairs$Analysis1, pairs$Analysis2)
  covariance <- control_var[later]
  same <- pairs$H1 == pairs$H2
  covariance[same] <- contrast_var[cbind(pairs$H1[same], later[same])]
  v1 <- contrast_var[cbind(pairs$H1, pairs$Analysis1)]
  v2 <- contrast_var[cbind(pairs$H2, pairs$Analysis2)]
  pairs$Correlation <- covariance / sqrt(v1 * v2)
  pairs[c("H1", "H2", "Analysis1", "Analysis2", "Correlation")]
}
