#' This function generates a table of events for specified populations based on the provided hypotheses.
#'
#' @param event dataframe should have the following structure:
#'   - `Population`: A character vector indicating the population groups (e.g., "Population 1", "Population 2", "Population 1 Intersection 2", and "Overall population").
#'   - `IA`: Numeric vector indicating the number of events observed in each group during interim analysis.
#'   - `FA`: Numeric vector indicating the number of events observed in each group during final analysis.
#'   The dataframe must contain at least these columns and can include additional analysis columns as needed.
#' @param hypothesis A list of strings where each item represents a hypothesis regarding efficacy, formatted as follows:
#'                   - H1: "Efficacy in Population 1"
#'                   - H2: "Efficacy in Population 2"
#'                   - H3: "Efficacy in Overall population"
#'                   Each hypothesis is used for comparisons in the generated event table.
#'
#' @return A tibble with hypothesis indices `H1` and `H2`, the `Analysis`
#'   index in column order, and cumulative `Event` counts. Diagonal rows
#'   contain totals and off-diagonal rows contain shared counts.
#'
#' @export
#'
#' @examples
#' #------------------------Example of IA and FA
#' event <- data.frame(
#'   Population = c(
#'     "Population 1", "Population 2", "Population 1 Intersection 2",
#'     "Overall population"
#'   ),
#'   # Interim Analysis values indicating the number of events observed in each group
#'   IA = c(100, 110, 80, 225),
#'   FA = c(200, 220, 160, 450)
#' )
#'
#' hypothesis <- list(
#'   H1 = "Efficacy in Population 1",
#'   H2 = "Efficacy in Population 2",
#'   H3 = "Efficacy in Overall population"
#' )
#'
#' generate_event_table_ol(event, hypothesis)
#'
#' #----------------------Example of two IAs and FA
#' event <- data.frame(
#'   Population = c(
#'     "Population 1", "Population 2", "Population 1 Intersection 2",
#'     "Overall population"
#'   ),
#'   # First Interim Analysis values indicating the number of events observed in each group
#'   IA1 = c(100, 110, 80, 225),
#'   # Second Interim Analysis values indicating the number of events observed in each group
#'   IA2 = c(120, 130, 90, 240),
#'   FA = c(200, 220, 160, 450)
#' )
#'
#' hypothesis <- list(
#'   H1 = "Efficacy in Population 1",
#'   H2 = "Efficacy in Population 2",
#'   H3 = "Efficacy in Overall population"
#' )
#'
#' generate_event_table_ol(event, hypothesis)
#'
generate_event_table_ol <- function(event, hypothesis) {
  labels <- vapply(hypothesis, function(label) {
    if (!startsWith(label, "Efficacy in ")) stop("Expected 'Efficacy in <population>'.", call. = FALSE)
    sub("^Efficacy in ", "", label)
  }, character(1))
  event_pairs(event, hypothesis, function(i, j) {
    a <- labels[[i]]
    b <- labels[[j]]
    if (i == j || b == "Overall population") {
      return(a)
    }
    if (a == "Overall population") {
      return(b)
    }
    # Accept either order and the original abbreviated intersection labels.
    possible <- c(
      paste(a, "Intersection", b), paste(b, "Intersection", a),
      paste(a, "Intersection", sub("^Population ", "", b)),
      paste(b, "Intersection", sub("^Population ", "", a))
    )
    found <- intersect(possible, event$Population)
    if (length(found) != 1L) {
      stop("Supply a unique intersection count for ", a, " and ", b, ".", call. = FALSE)
    }
    found
  })
}
