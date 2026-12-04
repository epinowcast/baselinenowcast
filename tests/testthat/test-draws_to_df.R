# Test-specific constants
reference_dates <- as.Date("2024-01-01") + 0:3

test_that(".draws_to_df returns a long data.frame indexed by draw", {
  draw_fn <- function() {
    return(c(1, 2, 3, 4))
  }
  result <- .draws_to_df(draw_fn, draws = 3, reference_dates = reference_dates)

  expect_s3_class(result, "data.frame")
  expect_named(result, c("pred_count", "reference_date", "draw"))
  expect_identical(nrow(result), 12L)
  expect_identical(result$pred_count, rep(c(1, 2, 3, 4), times = 3))
  expect_identical(result$reference_date, rep(reference_dates, times = 3))
  # Rows are ordered by draw, then by reference date
  expect_identical(result$draw, rep(1:3, each = 4))
})

test_that(".draws_to_df pads shorter draws with leading NAs", {
  # e.g. a ref_time_aggregator that returns fewer reference times
  draw_fn <- function() {
    return(c(5, 6))
  }
  result <- .draws_to_df(draw_fn, draws = 2, reference_dates = reference_dates)

  expect_identical(
    result$pred_count,
    rep(c(NA, NA, 5, 6), times = 2)
  )
})

test_that(".draws_to_df flattens one-column matrix draws", {
  draw_fn <- function() {
    return(matrix(c(1, 2, 3, 4), ncol = 1))
  }
  result <- .draws_to_df(draw_fn, draws = 2, reference_dates = reference_dates)

  expect_identical(result$pred_count, rep(c(1, 2, 3, 4), times = 2))
})

test_that(".draws_to_df calls draw_fn once per draw", {
  counter <- new.env()
  counter$n <- 0
  draw_fn <- function() {
    counter$n <- counter$n + 1
    return(rep(counter$n, 4))
  }
  result <- .draws_to_df(draw_fn, draws = 5, reference_dates = reference_dates)

  expect_identical(counter$n, 5)
  # Each draw's values come from its own call
  expect_identical(result$pred_count, rep(1:5, each = 4) + 0)
})
