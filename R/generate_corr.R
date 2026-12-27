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

#' Generate correlation matrix based on event counts
#'
#' @param event Event count of each hypothesis at each analysis, including
#'   event count of the intersection of hypotheses.
#'   It contains 4 columns: `H1`, `H2`, `Analysis`, `Event`.
#'   `H1` needs to be listed as 1, 2, 3, etc. as numbers.
#'
#' @param type Use `"overlap_population"` (default) for overlapping or nested
#'   populations. Specify `"common_control"` for distinct experimental arms
#'   each compared with the same control.
#' @param allocation Optional fixed positive randomization weights for
#'   `type = "common_control"`, one per experimental arm in hypothesis order
#'   followed by the control. For example, `c(1, 1, 2)` allocates twice as
#'   many participants to control as to either experimental arm.
#'
#' @details
#' For overlapping populations the numerator is the count shared at the
#' earlier analysis. For a common control, supply the upper triangle at each
#' analysis. Each diagonal contains the experimental plus control total and
#' every off-diagonal contains the same control count. Counts are cumulative.
#'
#' With `allocation = NULL`, the common-control calculation treats the
#' arm counts as cumulative null information. With fixed `allocation`, it
#' divides the pooled count (counting control once) in the specified ratios.
#' For survival endpoints this approximation assumes comparable follow-up
#' and event rates under the null. If relative information changes over
#' time, supply cumulative arm information in the table and omit `allocation`.
#' Observed event differences alone need not reflect randomization.
#'
#' For independent arm scores with independent increments, an arm estimate
#' has variance equal to the reciprocal of its information. Its covariance
#' across two analyses equals its variance at the later analysis. Distinct
#' comparisons share only the control term. Standardizing the resulting
#' contrast covariances gives the correlations.
#'
#' @return A correlation matrix ordered by analysis then hypothesis, suitable
#'   for [generate_bounds()].
#'
#' @importFrom dplyr filter select %>%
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
#' # initialize weights
#' w <- c(1 / 3, 1 / 3, 1 / 3)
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
#' # Treat the Table 2 counts as cumulative null information by arm
#' gs_corr <- generate_corr(event, type = "common_control")
#'
#' # Two doses with twice as many participants on control
#' doses <- data.frame(H1 = c(1, 2, 1), H2 = c(1, 2, 2),
#'                     Analysis = 1, Event = c(300, 300, 200))
#' generate_corr(doses, type = "common_control", allocation = c(1, 1, 2))
generate_corr <- function(event, type = c("overlap_population", "common_control"),
                          allocation = NULL) {
  type <- match.arg(type)
  if (type == "common_control" || !is.null(allocation)) {
    corr <- compute_correlations(event, type = type, allocation = allocation)
    corr <- analysis_order(corr, max(event$Analysis))
    rownames(corr) <- NULL
    return(corr)
  }

  elem <- event %>% subset(H1 == H2)
  inter <- event %>% subset(H1 != H2)
  n_hypotheses <- max(as.numeric(elem$H1))
  n_analyses <- max(elem$Analysis)

  # Diagonal
  D <- diag(elem$Event)

  # Within hypothesis across analyses
  # For each hypothesis i and each pair of analyses (j, k) where j < k,

  # the shared event count is the diagonal entry at the earlier analysis j.
  if (n_analyses > 1) {
    for (i in 1:n_hypotheses) {
      for (j in 1:(n_analyses - 1)) {
        count <- D[(j - 1) * n_hypotheses + i, (j - 1) * n_hypotheses + i]
        for (k in (j + 1):n_analyses) {
          D[(j - 1) * n_hypotheses + i, (k - 1) * n_hypotheses + i] <- count
          D[(k - 1) * n_hypotheses + i, (j - 1) * n_hypotheses + i] <- count
        }
      }
    }
  }

  # Between hypotheses
  for (i in 1:(n_hypotheses - 1)) {
    for (j in (i + 1):n_hypotheses) {
      for (k in 1:n_analyses) {
        count1 <- as.numeric(event %>%
          subset(((H1 == i & H2 == j) | (H1 == j & H2 == i)) & Analysis == k) %>%
          select(Event))[1]
        for (l in k:n_analyses) {
          D[n_hypotheses * (l - 1) + i, n_hypotheses * (k - 1) + j] <- count1
          D[n_hypotheses * (l - 1) + j, n_hypotheses * (k - 1) + i] <- count1
          D[n_hypotheses * (k - 1) + j, n_hypotheses * (l - 1) + i] <- count1
          D[n_hypotheses * (k - 1) + i, n_hypotheses * (l - 1) + j] <- count1
        }
      }
    }
  }

  corr_mat <- d_corr(D)

  col_names <- NULL
  for (k in 1:n_analyses) {
    for (i in 1:n_hypotheses) {
      name_tmp <- paste("H", i, "_A", k, sep = "")
      col_names <- c(col_names, name_tmp)
    }
  }

  colnames(corr_mat) <- col_names

  return(corr_mat)
}
