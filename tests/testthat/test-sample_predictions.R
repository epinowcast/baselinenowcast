point_nowcast_matrix <- matrix(
  c(
    100, 50, 30, 20,
    90, 45, 25, 16.8,
    80, 40, 21.2, 19.5,
    70, 34.5, 15.4, 9.1
  ),
  nrow = 4,
  byrow = TRUE
)
dispersion <- c(0.8, 12.4, 9.1)
reporting_triangle <- apply_reporting_structure(
  make_test_triangle(data = point_nowcast_matrix)
)
test_that(
  "sample_predictions: returns a dataframe with correct structure",
  {
    result <- sample_predictions(
      point_nowcast_matrix,
      reporting_triangle,
      dispersion,
      draws = 100
    )

    expect_is(result, "data.frame")
    expect_identical(
      nrow(result),
      as.integer(100 * nrow(point_nowcast_matrix))
    )
    expect_identical(ncol(result), 3L)
    expect_true(
      all(c("pred_count", "reference_date", "draw") %in% names(result))
    )
    expect_length(unique(result$draw), 100L)
    expect_identical(nrow(result), as.integer(100 * nrow(point_nowcast_matrix)))
    expect_false(all(is.na(result$pred_count)))
  }
)


test_that("sample_predictions: draws are distinct and properly indexed", {
  # Setup test data
  point_nowcast_matrix <- matrix(
    c(
      100, 50, 30, 20,
      90, 45, 25, 16.8,
      80, 40, 21.2, 19.5
    ),
    nrow = 3,
    byrow = TRUE
  )
  dispersion <- c(0.8, 12.4)
  reporting_triangle <- apply_reporting_structure(
    make_test_triangle(data = point_nowcast_matrix),
    structure = 2
  )
  n_draws <- 5

  # Force seed for reproducibility
  set.seed(123)
  result <- sample_predictions(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    draws = n_draws
  )

  # Check draws are indexed correctly
  expect_identical(sort(unique(result$draw)), as.integer(1:n_draws))

  # Check that we have the correct number of rows per draw
  draws_count <- table(result$draw)
  expect_identical(
    as.vector(draws_count), rep(nrow(point_nowcast_matrix), n_draws)
  )

  # Check that draws are distinct (should have stochasticity)
  draw_vals <- split(result$pred_count, result$draw)
  expect_false(identical(draw_vals[[1]], draw_vals[[2]]))
  expect_gt(length(unique(unlist(draw_vals))), n_draws)
})

test_that("sample_predictions: draws match repeated sample_prediction() calls for a fixed seed", { # nolint
  skip_if_not_installed("zoo")
  n_draws <- 5
  # Draws per call to sample_prediction(), as before the deterministic steps
  # were hoisted out of the per-draw loop
  draws_one_at_a_time <- function(...) {
    draws <- lapply(seq_len(n_draws), function(i) sample_prediction(...))
    return(unlist(draws))
  }

  set.seed(123)
  result <- sample_predictions(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    draws = n_draws
  )
  set.seed(123)
  expected <- draws_one_at_a_time(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion
  )
  expect_identical(result$pred_count, expected)

  # Also holds with deterministic ref time and delay aggregators
  rolling_sum <- function(x) zoo::rollsum(x, k = 2, align = "right")
  delay_sum <- function(x) rowSums(x[, 1:2, drop = FALSE], na.rm = TRUE)
  set.seed(123)
  result_agg <- sample_predictions(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    draws = n_draws,
    ref_time_aggregator = rolling_sum,
    delay_aggregator = delay_sum
  )
  set.seed(123)
  expected_agg <- draws_one_at_a_time(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    ref_time_aggregator = rolling_sum,
    delay_aggregator = delay_sum
  )
  # sample_predictions() pads the reference times lost to aggregation with NA
  expect_identical(
    result_agg$pred_count[!is.na(result_agg$pred_count)],
    expected_agg
  )
})

test_that("sample_predictions: time index is correctly assigned", {
  # Setup test data
  point_nowcast_matrix <- matrix(
    c(
      100, 50, 30, 20,
      90, 45, 25, 16.8,
      80, 40, 21.2, 19.5
    ),
    nrow = 3,
    byrow = TRUE
  )
  dispersion <- c(0.8, 12.4)
  reporting_triangle <- apply_reporting_structure(
    make_test_triangle(data = point_nowcast_matrix),
    structure = 2
  )
  n_draws <- 3

  result <- sample_predictions(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    draws = n_draws
  )

  # For each draw, reference_date should match reporting_triangle dates
  expected_dates <- get_reference_dates(reporting_triangle)
  for (i in 1:n_draws) {
    draw_data <- result[result$draw == i, ]
    expect_identical(
      draw_data$reference_date,
      expected_dates
    )
    # Check data is ordered by reference_date within each draw
    expect_identical(draw_data$reference_date, sort(draw_data$reference_date))
  }
})

test_that("sample_predictions works with different number of draws", {
  # Setup test data
  point_nowcast_matrix <- matrix(
    c(
      100, 50, 30, 20,
      90, 45, 25, 16.8,
      80, 40, 21.2, 19.5
    ),
    nrow = 3,
    byrow = TRUE
  )
  dispersion <- c(0.8, 0.2)
  reporting_triangle <- apply_reporting_structure(
    make_test_triangle(data = point_nowcast_matrix),
    structure = 2
  )
  n_draws <- 100

  result <- sample_predictions(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    draws = n_draws
  )

  # Check that all draws were created
  expect_length(unique(result$draw), as.integer(n_draws))
  expect_identical(
    nrow(result),
    as.integer(n_draws * 3L)
  )
})

test_that("sample_predictions: errors when too many or too few uncertainty parameters", { # nolint
  # Should we relax these to warnings since we want this to be flexible
  # (e.g. the number of uncertainty parameters doesn't have to equal
  # the number of horizons?
  expect_error(
    sample_predictions(
      point_nowcast_matrix,
      reporting_triangle,
      dispersion[1:2],
      draws = 10
    ),
    regexp = "Vector of uncertainty parameters is less than the number"
  )

  expect_error(
    sample_predictions(
      point_nowcast_matrix,
      reporting_triangle,
      c(dispersion, rep(3, 3)),
      draws = 10
    ),
    regexp = "Vector of uncertainty parameters is greater than the number"
  )
})

test_that("sample_predictions errors if delay agrgegator returns a matrix", {
  expect_error(
    sample_predictions(
      point_nowcast_matrix,
      reporting_triangle,
      dispersion,
      delay_aggregator = identity,
      draws = 100
    ),
    regexp = "Got 4 columns from `delay_aggregator`"
  )
})
