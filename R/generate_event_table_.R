#' This function creates a table summarizing event counts based on specified hypotheses and user input data.
#' It can handle two types of analysis: one comparing experimental groups to a common control and another analyzing the overlap of populations.
#'
#' @param event dataframe should have the following structure:
#'   - `Population`: A character vector indicating the population groups. For example, "Population 1", "Population 2", "Overall population" in overlap population situation; or experimental arms and control in common control situation.
#'   - `IA`: Numeric vector indicating the number of events observed in each group during interim analysis.
#'   - `FA`: Numeric vector indicating the number of events observed in each group during final analysis.
#'   The dataframe must contain at least these columns and can include additional analysis columns as needed.
#' @param hypothesis A list containing hypotheses that specify the comparisons to be made between the groups:
#'                   - For example:
#'                     - "Experimental 1 vs. Control"
#'                     - "Efficacy in Population 1"
#'
#' @param type A character string specifying the type of analysis to conduct. It should be one of the following:
#'             - `"common_control"`: Analyze the event counts comparing experimental groups to common control.
#'             - `"overlap_population"`: Analyze the event counts to assess overlap in populations.
#'
#' @return A tibble with hypothesis indices `H1` and `H2`, the `Analysis`
#'   index in column order, and cumulative `Event` counts. Diagonal rows
#'   contain totals and off-diagonal rows contain shared counts.
#'   For a shared reference arm, pass the result to [generate_corr()] with
#'   `type = "common_control"`. Mixed contrasts return descriptive counts
#'   only. Computing their signed covariance requires additional information.
#'
#' @export
#'
#' @examples
#' # ----------------------- Example of common control
#' event <- data.frame(
#'   Population = c("Experimental 1", "Experimental 2", "Experimental 3", "Control"),
#'   # Interim analysis values indicating the number of events observed in each experimental group.
#'   IA = c(70, 75, 80, 85),
#'   # Final analysis values indicating the cumulative number of events observed in each group.
#'   FA = c(135, 150, 165, 170)
#' )
#'
#' hypothesis <- list(
#'   H1 = "Experimental 1 vs. Control",
#'   H2 = "Experimental 2 vs. Control",
#'   H3 = "Experimental 1 vs. Experimental 2"
#' )
#'
#' generate_event_table_(event, hypothesis, type = "common_control")
#'
#' # ------------------------ Example of overall population
#' event <- data.frame(
#'   Population = c("Population 1", "Population 2", "Population 1 Intersection 2",
#'                  "Overall population"),
#'   IA = c(100, 110, 80, 225), # Interim analysis values for the overall population.
#'   FA = c(200, 220, 160, 450) # Final analysis values for the overall population.
#' )
#'
#' hypothesis <- list(
#'   H1 = "Efficacy in Population 1",
#'   H2 = "Efficacy in Population 2",
#'   H3 = "Efficacy in Overall population"
#' )
#'
#' generate_event_table_(event, hypothesis, type = "overlap_population")
#'
generate_event_table_ <- function(event, hypothesis, type = c("common_control", "overlap_population")) {
  type <- match.arg(type)

  switch(type,
    common_control = generate_event_table_cc(event, hypothesis),
    overlap_population = generate_event_table_ol(event, hypothesis)
  )
}

# Resolve labels once, before counting. Population order need not coincide
# with hypothesis order. Each row in the result indexes a hypothesis pair.
event_pairs <- function(event, hypothesis, populations) {
  if (!is.data.frame(event) || !"Population" %in% names(event) ||
      ncol(event) < 2L || anyNA(event$Population) || anyDuplicated(event$Population)) {
    stop("Supply unique Population labels and one or more analysis columns.", call. = FALSE)
  }
  values <- as.data.frame(event)[setdiff(names(event), "Population")]
  if (!all(vapply(values, is.numeric, logical(1)))) {
    stop("Analysis columns must be numeric.", call. = FALSE)
  }
  if (any(!is.finite(as.matrix(values))) || any(as.matrix(values) < 0) ||
      any(apply(values, 1, function(row) any(diff(row) < 0)))) {
    stop("Supply finite, non-negative cumulative counts by population.", call. = FALSE)
  }
  ids <- seq_along(hypothesis)
  if (!length(ids)) stop("Supply at least one hypothesis.", call. = FALSE)
  pairs <- which(upper.tri(diag(length(ids)), diag = TRUE), arr.ind = TRUE)
  pairs <- pairs[order(pairs[, 1], pairs[, 2]), , drop = FALSE]
  rows <- lapply(seq_len(nrow(pairs)), function(r) {
    labels <- populations(pairs[r, 1], pairs[r, 2])
    at <- match(labels, event$Population)
    if (anyNA(at)) {
      stop("Missing population: ", paste(labels[is.na(at)], collapse = ", "), call. = FALSE)
    }
    at
  })
  out <- lapply(seq_along(values), function(k) {
    counts <- vapply(rows, function(at) sum(values[[k]][at]), numeric(1))
    tibble::tibble(H1 = pairs[, 1], H2 = pairs[, 2], Analysis = k, Event = counts)
  })
  out <- dplyr::bind_rows(out)
  check_event_data(out)
  out
}
