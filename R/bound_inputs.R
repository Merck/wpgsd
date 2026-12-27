# Calibration always indexes by analysis first, then hypothesis. Convert only
# when the source order is known, before removing names for mvtnorm.
testing_correlation <- function(corr, n, k, corr_order = NULL) {
  if (S7::S7_inherits(corr, CorrelationMatrix)) {
    if (corr@n_hypotheses != n || corr@n_analyses != k) {
      stop("CorrelationMatrix dimensions do not match the design.", call. = FALSE)
    }
    labels <- corr@column_names
    corr <- corr@matrix
    if (is.null(colnames(corr))) colnames(corr) <- labels
  }
  if (!is.matrix(corr) || any(dim(corr) != n * k)) {
    stop("corr must be a square matrix of size k * length(w).", call. = FALSE)
  }
  expected <- paste0("H", rep(seq_len(n), k), "_A", rep(seq_len(k), each = n))
  rows <- rownames(corr)
  cols <- colnames(corr)
  if (is.null(rows) && is.null(cols)) {
    if (n > 1 && k > 1 && is.null(corr_order)) {
      stop("For an unlabeled matrix specify corr_order = 'analysis' or 'hypothesis'.", call. = FALSE)
    }
    if (!is.null(corr_order) && match.arg(corr_order, c("analysis", "hypothesis")) == "hypothesis") {
      corr <- analysis_order(corr, k)
    }
  } else {
    if (is.null(rows)) rows <- cols
    if (is.null(cols)) cols <- rows
    if (!setequal(rows, expected) || !setequal(cols, expected)) {
      stop("Correlation labels must uniquely identify each H<i>_A<k>.", call. = FALSE)
    }
    corr <- corr[match(expected, rows), match(expected, cols), drop = FALSE]
  }
  corr <- unname(corr)
  validate_correlation(corr)
  corr
}

check_spend <- function(spend, k, alpha) {
  if (!is.numeric(spend) || length(spend) != k || any(!is.finite(spend)) ||
    any(spend < 0) || any(diff(spend) < 0) || any(spend > alpha + 8 * .Machine$double.eps)) {
    stop("Cumulative spending must have k finite, non-decreasing values between 0 and alpha.",
      call. = FALSE
    )
  }
  pmin(spend, alpha)
}

# The graph weights for a local intersection do not depend on the candidate
# alpha in a p-value inversion. A zero p-value removes a node from the graph.
intersection_weights <- function(w, m) {
  n <- length(w)
  if (!is.numeric(w) || !n || any(!is.finite(w)) || any(w < 0) ||
    sum(w) <= 0 || sum(w) > 1 + 1e-12) {
    stop("Invalid initial hypothesis weights.", call. = FALSE)
  }
  if (!is.matrix(m) || !is.numeric(m) || any(dim(m) != n) || any(!is.finite(m)) ||
    any(m < 0) || any(diag(m) != 0) || any(rowSums(m) > 1 + 1e-10)) {
    stop("Invalid transition matrix.", call. = FALSE)
  }
  graph <- gMCPLite::setWeights(gMCPLite::matrix2graph(m), w)
  masks <- expand.grid(rep(list(0:1), n), KEEP.OUT.ATTRS = FALSE)
  res <- matrix(NA_real_, nrow(masks) - 1L, n)
  for (i in seq_len(nrow(res))) {
    mask <- as.numeric(masks[i + 1L, ])
    local <- gMCPLite::gMCP(graph = graph, pvalues = mask, alpha = 0.025)
    weights <- as.numeric(gMCPLite::getWeights(local))
    res[i, mask == 1] <- weights[mask == 1]
  }
  colnames(res) <- paste0("H", seq_len(n))
  rownames(res) <- apply(res, 1, function(row) paste(colnames(res)[!is.na(row)], collapse = ", "))
  res
}

# Allow a common spending specification or one entry per hypothesis.
spending_argument <- function(x, h, n) {
  if (!is.list(x)) {
    return(x)
  }
  if (length(x) == 1L) {
    return(x[[1]])
  }
  if (length(x) != n) stop("Supply one spending specification per hypothesis.", call. = FALSE)
  x[[h]]
}
