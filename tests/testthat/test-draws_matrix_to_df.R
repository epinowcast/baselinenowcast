# Test-specific constants
reference_dates <- as.Date("2024-01-01") + 0:3

test_that(".draws_matrix_to_df returns a long data.frame indexed by draw", {
  draws_matrix <- matrix(1:12, nrow = 4, ncol = 3)
  result <- .draws_matrix_to_df(draws_matrix, reference_dates, draws = 3)

  expect_s3_class(result, "data.frame")
  expect_named(result, c("pred_count", "reference_date", "draw"))
  expect_identical(nrow(result), 12L)
  # Rows are ordered by draw, then by reference date
  expect_identical(result$pred_count, 1:12)
  expect_identical(result$reference_date, rep(reference_dates, times = 3))
  expect_identical(result$draw, rep(1:3, each = 4))
})

test_that(".draws_matrix_to_df pads with leading NAs when aggregating", {
  # e.g. a ref_time_aggregator that returns fewer reference times
  draws_matrix <- matrix(c(5, 6, 7, 8), nrow = 2, ncol = 2)
  result <- .draws_matrix_to_df(draws_matrix, reference_dates, draws = 2)

  expect_identical(result$pred_count, c(NA, NA, 5, 6, NA, NA, 7, 8))
})

test_that(".draws_matrix_to_df repeats a one-column matrix across draws", {
  # When there is nothing to predict, a single column of values is returned
  draws_matrix <- matrix(c(1, 2, 3, 4), ncol = 1)
  result <- .draws_matrix_to_df(draws_matrix, reference_dates, draws = 3)

  expect_identical(result$pred_count, rep(c(1, 2, 3, 4), times = 3))
  expect_identical(result$draw, rep(1:3, each = 4))
})

test_that(".draws_matrix_to_df accepts a vector for a single draw", {
  result <- .draws_matrix_to_df(c(1, 2, 3, 4), reference_dates, draws = 1)

  expect_identical(result$pred_count, c(1, 2, 3, 4))
  expect_identical(result$draw, rep(1L, 4))
})
