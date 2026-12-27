# Two doses with 1:1:2 allocation and a spending clock distinct from information.
events <- data.frame(
  H1 = rep(c(1, 2, 1), 2), H2 = rep(c(1, 2, 2), 2),
  Analysis = rep(1:2, each = 3), Event = c(300, 300, 200, 600, 600, 400)
)
corr <- generate_corr(events, type = "common_control")
w <- c(.5, .5)
m <- matrix(c(0, 1, 1, 0), 2)
obs <- data.frame(Analysis = 1:2, H1 = c(.004, .2), H2 = c(.5, .001))
spend <- c(.005, .025)
calibrate <- function(x = corr, order = NULL, schedule = spend) {
  set.seed(55)
  generate_bounds(1, 2, w, m, x, cum_alpha = schedule, corr_order = order)
}

test_that("closure retains local crossings and matches observations by ID", {
  b <- calibrate()
  # H1 crosses its singleton at look 1, then H2 crosses the joint test at look 2.
  decisions <- closed_test(b, obs)
  expect_equal(decisions$H1, c("Fail", "Success"))
  expect_equal(decisions$H2, c("Fail", "Success"))
  expect_identical(closed_test(b[6:1, ], obs[2:1, c(3, 1, 2)]), decisions)
  expect_equal(closed_test(b, transform(obs, H1 = c(.005, .2)))$H1, decisions$H1)
  expect_equal(closed_test(b, transform(obs, H1 = c(.001, .5)))$H1, rep("Success", 2))
  expect_error(closed_test(b, transform(obs, H1 = c(NA, .2))), "finite")
  expect_error(closed_test(b, transform(obs, H1 = c(.3, 1.1))), "finite")
  expect_error(closed_test(b, obs[2, ]), "Missing analysis")
  expect_error(closed_test(b, obs[c(1, 1), ]), "unique")
  expect_error(closed_test(b[-1, ], obs), "intersection")
  expect_error(closed_test(b[b$Hypotheses != "H1, H2", ], obs), "intersection")
})

test_that("labeled correlations agree across both orders, permutations and S7", {
  h <- compute_correlations(events, type = "common_control")
  s <- generate_corr_s7(as_event_table(events), type = "common_control")
  expected <- calibrate()
  expect_equal(calibrate(h), expected)
  expect_equal(calibrate(h[4:1, c(2, 3, 1, 4)]), expected)
  expect_equal(calibrate(s), expected)
  expect_equal(calibrate(s@matrix), expected)
  expect_equal(calibrate(as_correlation_matrix(h)), expected)
  expect_equal(calibrate(unname(corr), "analysis"), expected)
  expect_equal(calibrate(unname(h), "hypothesis"), expected)
  expect_error(calibrate(unname(h)), "corr_order")
  colnames(h)[1] <- "H2_A2"
  expect_error(calibrate(h), "labels")
  bad <- diag(4)
  bad[1, 2:3] <- bad[2:3, 1] <- .9
  expect_error(calibrate(bad, "analysis"), "semidefinite")
})

test_that("overlap counts are keyed by comparison and look", {
  x <- transform(events, Event = c(100, 110, 80, 200, 220, 160))
  r <- generate_corr(x)
  expect_equal(generate_corr(x[6:1, ]), r)
  expect_equal(unname(r[1, 4]), 80 / sqrt(100 * 220))
  expect_error(generate_corr(x[-3, ]), "including zero overlaps")
  expect_error(generate_corr(transform(x, Event = c(0, 110, 0, 200, 220, 160))), "positive")
  expect_error(generate_corr(transform(x, Event = Inf)), "finite")
  expect_error(generate_corr(transform(x, Event = c(100, 110, 101, 200, 220, 160))), "Diagonal")
  a <- subset_event_table(as_event_table(x), analysis = 2)
  expect_equal(attr(a@data, "analysis_ids"), 2)
  expect_equal(unique(a@data$Analysis), 1)
  expect_equal(unname(generate_corr_s7(a)@matrix), unname(r[3:4, 3:4]))
  h <- subset_event_table(as_event_table(x), hypotheses = 2)
  expect_equal(attr(h@data, "hypothesis_ids"), 2)
  expect_equal(unname(generate_corr_s7(h)@matrix), unname(r[c(2, 4), c(2, 4)]))
})

test_that("a zero increment or weight cannot cause rejection", {
  for (invalid in list(c(.005, .05), c(.01, .005), c(0, NA), -.01, c(-.01, .01))) {
    expect_error(calibrate(schedule = invalid), "spending")
  }
  b <- calibrate(schedule = c(0, .025))
  expect_equal(b$H1[1:2], c(0, 0))
  expect_equal(closed_test(b, transform(obs, H1 = c(0, .2)))$H1, c("Fail", "Fail"))
  flat <- calibrate(schedule = c(.005, .005))
  expect_equal(flat$H1[4:5], c(0, 0))
  expect_equal(closed_test(flat, obs)$H2, c("Fail", "Fail"))
  for (method in 0:3) {
    b <- generate_bounds(method, 2, c(1, 0), m, corr, t = c(0, 1),
                         cum_alpha = if (method == 1) c(0, .025))
    expect_equal(b$H2[b$Hypotheses == "H1, H2"], c(0, 0))
    expect_equal(b$H1[b$Hypotheses == "H1"], c(0, .025))
  }
})

test_that("one-look boundaries and adjusted p-values have analytic references", {
  p <- data.frame(Analysis = 1, H1 = .01, H2 = .03)
  for (method in 0:3) {
    schedule <- if (method == 1) .025
    b <- generate_bounds(method, 1, w, m, diag(2), cum_alpha = schedule)
    expected <- if (method == 0) .0125 else 1 - sqrt(1 - .025)
    expect_equal(b$H1[2], expected, tolerance = 1e-7)
    a <- adjusted_seq_p(p, w, m, diag(2), 1, type = method, cum_alpha = schedule)
    joint <- if (method == 0) .02 else 1 - .99^2
    expect_equal(a$adjusted$p, c(joint, .03), tolerance = 1e-7)
    expect_equal(a$adjusted$limiting, c("H1, H2", "H2"))
  }
})

test_that("sequential inversion agrees with cumulative closure and scales fixed spending", {
  set.seed(55)
  a <- adjusted_seq_p(obs[2:1, ], w, m, corr, 2, type = 1, cum_alpha = spend)
  expect_equal(a$adjusted$p[1], .02, tolerance = 1e-6)
  expect_equal(a$adjusted$limiting, c("H1", "H1, H2"))
  expect_equal(a$adjusted$p <= .025, unname(unlist(closed_test(calibrate(), obs)[2, 1:2])) == "Success")
  interim <- adjusted_seq_p(obs[1, ], w, m, corr, 2, 1, type = 1, cum_alpha = spend)
  expect_true(all(interim$adjusted$p > .025))
  expect_equal(interim$adjusted$p[2], 1)
  expect_equal(calc_seq_p(2, "H1", obs, 1, 2, w, m, corr, cum_alpha = spend), .02)
  expect_error(calc_seq_p(2, "H1", obs, 1, 2, w, m, corr), "cum_alpha")
  expect_error(calc_seq_p(2, "H3", obs, 2, 2, w, m, corr), "label")
  for (p in c(1e-7, .45, 1)) {
    x <- data.frame(analysis = 1, H1 = p)
    expect_equal(calc_seq_p(1, "H1", x, 2, 1, 1, matrix(0), diag(1)), p, tolerance = 1e-7)
  }
})

test_that("the joint test spends the target alpha under the known null", {
  b <- calibrate(compute_correlations(events, type = "common_control"))
  # Independently integrate the four-dimensional null using Miwa's method.
  truth <- kronecker(matrix(c(1, sqrt(.5), sqrt(.5), 1), 2),
                     matrix(c(1, 1/3, 1/3, 1), 2))
  both <- b[b$Hypotheses == "H1, H2", ]
  z <- qnorm(as.vector(rbind(both$H1, both$H2)), lower.tail = FALSE)
  crossed <- 1 - as.numeric(mvtnorm::pmvnorm(
    upper = z, corr = truth, algorithm = mvtnorm::Miwa(steps = 128)
  ))
  expect_lt(abs(crossed - .025), 2e-5)
})

test_that("subsetting hypothesis-first S7 matrices matches reindexed event subsets", {
  x <- transform(events, Event = c(100, 110, 80, 200, 220, 160))
  r <- as_correlation_matrix(compute_correlations(x))
  z <- subset_correlation_matrix(r, analysis = 2)
  expect_equal(z@matrix, generate_corr_s7(subset_event_table(as_event_table(x), analysis = 2))@matrix)
  expect_equal(subset_correlation_matrix(r, hypotheses = 2)@matrix,
               generate_corr_s7(subset_event_table(as_event_table(x), hypotheses = 2))@matrix)
  expect_error(subset_correlation_matrix(r, analysis = 3), "indices")
})

test_that("small Lan-DeMets spends tolerate floating point roundoff", {
  z <- generate_bounds(3, 2, w, m, corr, alpha = .0001, sf = gsDesign::sfLDOF)
  expect_true(all(is.finite(z$H1[!is.na(z$H1)])))
  expect_gt(z$H1[2], 0)
  p <- calc_seq_p(2, "H1, H2", obs, 0, 2, w, m, corr, gsDesign::sfLDOF)
  expect_true(p > 0 && p < .025)
})
