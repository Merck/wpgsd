test_that("Generate event table ol returns the expected sorted data", {
  expected_data <- tibble(
    H1 = as.integer(c(1, 1, 1, 2, 2, 3, 1, 1, 1, 2, 2, 3)),
    H2 = as.integer(c(1, 2, 3, 2, 3, 3, 1, 2, 3, 2, 3, 3)),
    Analysis = as.integer(c(1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2)),
    Event = c(100, 80, 100, 110, 110, 225, 200, 160, 200, 220, 220, 450)
  )

  event <- data.frame(
    Population = c("Population 1", "Population 2", "Population 1 Intersection 2", "Overall population"),
    IA = c(100, 110, 80, 225),
    FA = c(200, 220, 160, 450)
  )

  hypothesis <- list(
    H1 = "Efficacy in Population 1",
    H2 = "Efficacy in Population 2",
    H3 = "Efficacy in Overall population"
  )

  result_table <- generate_event_table_ol(event, hypothesis)
  expect_identical(result_table, expected_data)
  expect_identical(generate_event_table_ol(event[4:1, ], hypothesis), result_table)
  expect_equal(unname(generate_corr(result_table)[1, 2]), 80 / sqrt(100 * 110))
})
