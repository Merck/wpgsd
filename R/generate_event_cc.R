#' This function generates a table of events for given experimental arms and a control group based on specified hypotheses.
#'
#' @param event A dataframe containing the following columns:
#'   - `Population`: A character vector listing the population groups (e.g., experimental arms and control).
#'   - `IA`: A numeric vector indicating the number of events observed in each group during interim analysis.
#'   - `FA`: A numeric vector indicating the number of events observed in each group during final analysis.
#'   The dataframe must contain at least these columns and can include additional analysis columns as needed.
#' @param hypothesis A list containing hypotheses specifying comparisons between experimental arms and the control group,
#'                   as well as comparisons among experimental arms.
#'
#' @return A tibble with hypothesis indices `H1` and `H2`, the `Analysis`
#'   index in column order, and cumulative `Event` counts. Diagonal rows
#'   contain totals and off-diagonal rows contain shared counts.
#'   For a shared reference arm, pass the result to [generate_corr()] with
#'   `type = "common_control"`. Mixed contrasts return descriptive counts
#'   only. Computing their signed covariance requires additional information.
#'
#' @examples
#' #------------------------Example of IA and FA
#' event <- data.frame(
#'   Population = c("Experimental 1", "Experimental 2", "Experimental 3", "Control"),
#'   # Interim Analysis values indicating the number of events observed in each group
#'   IA = c(70, 75, 80, 85), 
#'   FA = c(135, 150, 165, 170)
#' )
#'
#' hypothesis <- list(
#'   H1 = "Experimental 1 vs. Control",
#'   H2 = "Experimental 2 vs. Control",
#'   H3 = "Experimental 1 vs. Experimental 2"
#' )
#'
#' generate_event_table_cc(event, hypothesis)
#'
#' #----------------------Example of two IAs and FA
#' event <- data.frame(
#'   Population = c("Experimental 1", "Experimental 2", "Experimental 3", "Control"),
#'   # First Interim Analysis values indicating the number of events observed in each group
#'   IA1 = c(70, 75, 80, 85), 
#'   # Second Interim Analysis values indicating the number of events observed in each group
#'   IA2 = c(90, 95, 100, 105),
#'   FA = c(135, 150, 165, 170)
#' )
#'
#' hypothesis <- list(
#'   H1 = "Experimental 1 vs. Control",
#'   H2 = "Experimental 2 vs. Control",
#'   H3 = "Experimental 1 vs. Experimental 2"
#' )
#'
#' generate_event_table_cc(event, hypothesis)
#' @export
generate_event_table_cc <- function(event, hypothesis) {
  arms <- lapply(hypothesis, function(label) {
    pair <- strsplit(label, " vs. ", fixed = TRUE)[[1]]
    if (length(pair) != 2L || anyDuplicated(pair) || any(!nzchar(pair))) {
      stop("Specify two distinct arms as 'Arm A vs. Arm B'.", call. = FALSE)
    }
    pair
  })
  out <- event_pairs(event, hypothesis, function(i, j) intersect(arms[[i]], arms[[j]]))
  # A mixed contrast may share an arm with opposite signs. Its counts alone
  # cannot specify the covariance of the signed contrasts.
  reference <- vapply(arms, function(pair) pair[2], character(1))
  treatment <- vapply(arms, function(pair) pair[1], character(1))
  attr(out, "comparison_type") <- if (length(unique(reference)) == 1L && !anyDuplicated(treatment)) {
    "common_control"
  } else {
    "mixed_contrasts"
  }
  out
}
