test_that("Generate event table returns the expected sorted data", {
  expected_data <- tibble(
    H1 = as.integer(c(1, 1, 1, 2, 2, 3, 1, 1, 1, 2, 2, 3)),
    H2 = as.integer(c(1, 2, 3, 2, 3, 3, 1, 2, 3, 2, 3, 3)),
    Analysis = as.integer(c(1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2)),
    Event = c(155, 85, 70, 160, 75, 145, 305, 170, 135, 320, 150, 285)
  )

  event <- data.frame(
    Population = c("Experimental 1", "Experimental 2", "Experimental 3", "Control"),
    IA = c(70, 75, 80, 85),
    FA = c(135, 150, 165, 170)
  )

  hypothesis <- list(
    H1 = "Experimental 1 vs. Control",
    H2 = "Experimental 2 vs. Control",
    H3 = "Experimental 1 vs. Experimental 2"
  )

  result_table <- generate_event_table_cc(event, hypothesis)
  attr(expected_data, "comparison_type") <- "mixed_contrasts"
  expect_identical(result_table, expected_data)
  expect_error(generate_corr(result_table), "signed covariance")
  expect_identical(generate_event_table_cc(event[4:1, ], hypothesis), result_table)
  doses <- generate_event_table_cc(event[4:1, ], hypothesis[1:2])
  expect_error(generate_corr(doses), "common_control")
  corr <- generate_corr(doses, type = "common_control")
  expect_equal(unname(corr[1, 2]), sqrt(70 * 75 / (155 * 160)))
})
