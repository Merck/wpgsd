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

#' Perform closed testing procedure
#'
#' @param bounds A tibble of nominal p-value boundaries from [generate_bounds()]
#'   containing columns `Analysis`, `Hypotheses`, `H1`, `H2`, etc.
#' @param p_obs A tibble of observed p-values containing columns
#'   `Analysis`, `H1`, `H2`, etc.
#'
#' @details Each local intersection remains rejected once any member crosses
#'   a positive boundary (including equality). Zero means no test. An elementary
#'   hypothesis succeeds once all its intersections have crossed by that look.
#'   Provide one row of finite p-values per analysis, starting at 1.
#' @return A data frame with cumulative decisions at each analysis.
#'   `Success` means rejected and `Fail` means not rejected so far.
#'
#' @importFrom dplyr %>% filter num_range select
#'
#' @export
#'
#' @examples
#' p_obs <- dplyr::bind_rows(
#'   tibble::tibble(Analysis = 1, H1 = 0.001, H2 = 0.001),
#'   tibble::tibble(Analysis = 2, H1 = 0.001, H2 = 0.001)
#' )
#' bound <- tibble::tribble(
#'   ~Analysis, ~Hypotheses, ~H1, ~H2,
#'   1, "H1", 0.02, NA,
#'   1, "H1, H2", 0.0001, 0.00001,
#'   1, "H2", NA, 0.003,
#'   2, "H1", 0.02, NA,
#'   2, "H1, H2", 0.02, 0.00001,
#'   2, "H2", NA, 0.003
#' )
#'
#' closed_test <- closed_test(bound, p_obs)
closed_test <- function(bounds, p_obs) {
  if (!is.data.frame(bounds) || !all(c("Analysis", "Hypotheses") %in% names(bounds))) {
    stop("Supply a boundary table from generate_bounds().", call. = FALSE)
  }
  bounds <- as.data.frame(bounds)
  h <- hypothesis_columns(bounds)
  p <- observed_p_values(p_obs, h)
  labels <- unique(as.character(bounds$Hypotheses))
  sets <- lapply(labels, intersection_members, h = h)
  keys <- vapply(sets, paste, collapse = ", ", FUN.VALUE = character(1))
  if (anyDuplicated(keys) || length(keys) != 2^length(h) - 1) {
    stop("Missing or duplicate intersection hypotheses.", call. = FALSE)
  }
  # Membership is a property of the design, independent of observations.
  member <- do.call(rbind, lapply(sets, function(s) h %in% s))
  crossed <- rep(FALSE, length(labels))
  result <- matrix("Fail", nrow(p), length(h), dimnames = list(NULL, h))
  for (i in seq_len(nrow(p))) {
    at_look <- bounds[bounds$Analysis == i, , drop = FALSE]
    idx <- match(labels, at_look$Hypotheses)
    if (nrow(at_look) != length(labels) || anyNA(idx)) {
      stop("Each analysis needs one row per intersection.", call. = FALSE)
    }
    limits <- as.matrix(at_look[idx, h, drop = FALSE])
    if (!is.numeric(limits) || any(!is.na(limits[!member])) ||
        any(!is.finite(limits[member]) | limits[member] < 0 | limits[member] > 1)) {
      stop("Invalid or missing boundary for an intersection.", call. = FALSE)
    }
    # Zero is an inactive boundary, even if an observed p-value underflows.
    hit <- member & limits > 0 & sweep(limits, 2, p[i, ], ">=")
    crossed <- crossed | rowSums(hit) > 0
    for (j in seq_along(h)) {
      if (all(crossed[member[, j]])) result[i, j] <- "Success"
    }
  }
  data.frame(result, Analysis = paste("Analysis", seq_len(nrow(p))), stringsAsFactors = FALSE)
}

hypothesis_columns <- function(x) {
  h <- grep("^H[0-9]+$", names(x), value = TRUE)
  expected <- paste0("H", seq_along(h))
  if (!length(h) || !setequal(h, expected)) {
    stop("Expected consecutive hypothesis columns H1, H2, ...", call. = FALSE)
  }
  expected
}

intersection_members <- function(label, h) {
  if (!is.character(label) || length(label) != 1L || is.na(label)) {
    stop("Expected one intersection label.", call. = FALSE)
  }
  ids <- trimws(strsplit(label, ",", fixed = TRUE)[[1]])
  if (!length(ids) || anyDuplicated(ids) || !all(ids %in% h)) {
    stop("Invalid intersection label: ", label, call. = FALSE)
  }
  h[h %in% ids]
}

# Join by analysis ID, never by row position. Later observations are not
# required when computing a sequential p-value at an earlier analysis.
observed_p_values <- function(p_obs, h, look = NULL) {
  if (!is.data.frame(p_obs) || anyDuplicated(names(p_obs)) ||
      !identical(hypothesis_columns(p_obs), h)) {
    stop("Observed hypothesis columns must match the design.", call. = FALSE)
  }
  id <- intersect(c("Analysis", "analysis"), names(p_obs))
  if (length(id) != 1L) stop("Supply an Analysis column in p_obs.", call. = FALSE)
  times <- p_obs[[id]]
  if (!length(times) || !is.numeric(times) || any(!is.finite(times)) ||
      any(times < 1 | times != floor(times)) || anyDuplicated(times)) {
    stop("Analysis IDs must be unique positive integers.", call. = FALSE)
  }
  if (is.null(look)) look <- max(times)
  if (look > length(times) || !all(seq_len(look) %in% times)) {
    stop("Missing analysis in p_obs.", call. = FALSE)
  }
  p <- as.matrix(as.data.frame(p_obs)[match(seq_len(look), times), h, drop = FALSE])
  if (!is.numeric(p) || any(!is.finite(p)) || any(p < 0 | p > 1)) {
    stop("Observed p-values must be finite and in [0, 1] at every tested look.", call. = FALSE)
  }
  p
}
