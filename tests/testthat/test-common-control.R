# Rows are comparisons against the same control. Entries are cumulative.
two_doses <- function(dose1, dose2, control) {
  data.frame(
    H1 = c(1, 2, 1), H2 = c(1, 2, 2),
    Analysis = rep(seq_along(control), each = 3),
    Event = as.vector(rbind(dose1 + control, dose2 + control, control))
  )
}

test_that("shared-control correlations follow arm contrasts at unequal allocation", {
  contrasts <- rbind(c(1, 0, -1), c(0, 1, -1))
  for (arms in list(c(1, 1, 1), c(1, 1, 2), c(2, 2, 1), c(1, 2, 3))) {
    event <- two_doses(arms[1], arms[2], arms[3])
    expected <- cov2cor(contrasts %*% diag(1 / arms) %*% t(contrasts))
    corr <- generate_corr(event, type = "common_control")
    expect_equal(unname(corr), expected)
    expect_equal(unname(compute_correlations(event, type = "common_control")), expected)
    s7 <- generate_corr_s7(EventTable(data = event), type = "common_control")
    expect_equal(unname(s7@matrix), expected)
  }
})

test_that("the same counts can represent overlapping populations or shared controls", {
  event <- two_doses(100, 100, 200)
  expect_equal(unname(generate_corr(event)[1, 2]), 2 / 3)
  expect_equal(compute_correlations(event, type = "overlap_population")[1, 2], 2 / 3)
  expect_equal(unname(generate_corr(event, type = "common_control")[1, 2]), 1 / 3)
})

test_that("shared-control correlations cover all looks in each interface's order", {
  d <- c(100, 200, 400)
  event <- two_doses(d, d, 2 * d)
  event <- event[rev(seq_len(nrow(event))), ]
  by_look <- sqrt(outer(d, d, pmin) / outer(d, d, pmax))
  by_arm <- matrix(c(1, 1 / 3, 1 / 3, 1), 2)
  corr <- generate_corr(event, type = "common_control")
  expect_equal(unname(corr), kronecker(by_look, by_arm))
  expect_equal(colnames(corr), paste0("H", 1:2, "_A", rep(1:3, each = 2)))
  s7 <- generate_corr_s7(EventTable(data = event), type = "common_control")
  expect_equal(colnames(corr), s7@column_names)
  expect_equal(unname(s7@matrix), unname(corr))
  mat <- compute_correlations(event, type = "common_control")
  expect_equal(unname(mat), kronecker(by_arm, by_look))
  long <- compute_correlations(event, type = "common_control", return_matrix = FALSE)
  expect_equal(nrow(long), 36)
  expect_equal(gen_corr(long), mat)
})

test_that("nonproportional accrual uses the later arm-estimate covariance", {
  event <- two_doses(c(10, 30), c(20, 50), c(30, 40))
  corr <- generate_corr(event, type = "common_control")
  # Independent arm score increments at IA and from IA to FA.
  weights <- rbind(
    c(1 / 10, 0, -1 / 30, 0, 0, 0),
    c(0, 1 / 20, -1 / 30, 0, 0, 0),
    c(1 / 30, 0, -1 / 40, 1 / 30, 0, -1 / 40),
    c(0, 1 / 50, -1 / 40, 0, 1 / 50, -1 / 40)
  )
  increments <- diag(c(10, 20, 30, 20, 30, 10))
  expect_equal(unname(corr), cov2cor(weights %*% increments %*% t(weights)))
})

test_that("planned allocation uses pooled accrual despite event imbalance", {
  # Total events double even though the observed arm counts do not.
  event <- two_doses(c(18, 44), c(23, 40), c(39, 76))
  allocation <- c(1, 1, 2)
  expected <- generate_corr(two_doses(c(20, 40), c(20, 40), c(40, 80)), type = "common_control")
  corr <- generate_corr(event, type = "common_control", allocation = allocation)
  expect_equal(corr, expected)
  s7 <- generate_corr_s7(EventTable(data = event), type = "common_control", allocation = 2 * allocation)
  expect_equal(unname(s7@matrix), unname(expected))
})

test_that("inconsistent control counts and invalid arm information are rejected", {
  event <- data.frame(
    H1 = c(1, 2, 3, 1, 1, 2), H2 = c(1, 2, 3, 2, 3, 3),
    Analysis = 1, Event = c(40, 50, 60, 30, 30, 30)
  )
  corr <- generate_corr(event, type = "common_control")
  expect_equal(unname(corr[1, 3]), sqrt(10 * 30 / (40 * 60)))
  event$Event[6] <- 28
  expect_error(generate_corr(event, type = "common_control"), "control")
  expect_error(generate_corr(two_doses(0, 1, 1), type = "common_control"), "positive")
  expect_error(generate_corr(two_doses(1, 1, 0), type = "common_control"), "positive")
  decreasing <- two_doses(c(10, 9), c(20, 21), c(20, 30))
  expect_error(generate_corr(decreasing, type = "common_control"), "non-decreasing")
  for (bad in list(c(1, 1), c(1, 0, 1), c(1, NA, 2), c(1, 1, Inf))) {
    expect_error(generate_corr(two_doses(1, 1, 1), type = "common_control", allocation = bad), "allocation")
  }
  expect_error(generate_corr(two_doses(1, 1, 1), type = "overlap_population", allocation = c(1, 1, 2)), "allocation")
})

test_that("the SAS event table feeds all common-control interfaces", {
  skip_if_not_installed("haven")
  selection <- tibble::tibble(
    Hypothesis = 1:2,
    Crit = c(
      "PARAMCD == 'OS' & TRT01P %in% c('Xanomeline High Dose', 'Placebo')",
      "PARAMCD == 'OS' & TRT01P %in% c('Xanomeline Low Dose', 'Placebo')"
    )
  )
  event <- generate_event_table(
    system.file("extdata", package = "wpgsd"), selection, "adsl", "adtte", "USUBJID", "CNSR"
  )$event
  corr <- generate_corr(event, type = "common_control", allocation = c(1, 2, 3))
  s7 <- generate_corr_s7(EventTable(data = event), type = "common_control", allocation = c(1, 2, 3))
  expect_equal(unname(corr[1, 2]), sqrt(1 / 10))
  expect_equal(unname(s7@matrix), unname(corr))
})

test_that("one-look Dunnett bounds spend the requested familywise alpha", {
  corr <- generate_corr(two_doses(100, 100, 200), type = "common_control")
  bounds <- generate_bounds(
    type = 1, k = 1, w = c(0.5, 0.5), m = matrix(c(0, 1, 1, 0), 2),
    corr = corr, cum_alpha = 0.025
  )
  cutoff <- qnorm(1 - bounds$H1[bounds$Hypotheses == "H1, H2"])
  expect_equal(cutoff, 2.22666088, tolerance = 1e-7)
  null_corr <- matrix(c(1, 1 / 3, 1 / 3, 1), 2)
  fwer <- 1 - mvtnorm::pmvnorm(upper = rep(cutoff, 2), corr = null_corr)
  expect_equal(as.numeric(fwer), 0.025, tolerance = 1e-7)
})
