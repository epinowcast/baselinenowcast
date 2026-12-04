point_nowcast_matrix <- matrix(
  c(
    10, 70, 90, 6,
    100, 50, 30, 20,
    90, 45, 25, 16.8,
    80, 40, 21.2, 19.5
  ),
  nrow = 4,
  byrow = TRUE
)
dispersion <- c(0.8, 12.4, 8)
# Row 1 is complete; rows 2-4 are missing the last 1, 2 and 3 delays
reporting_triangle <- apply_reporting_structure(
  make_test_triangle(data = point_nowcast_matrix)
)

# A deterministic sampler that returns its mean, so the output is known
mean_sampler <- function(pred, uncertainty_params) {
  return(pred)
}

test_that("sample_prediction: returns a one-column matrix with one row per reference time", { # nolint
  set.seed(2026)
  result <- sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion
  )

  expect_is(result, "matrix")
  expect_identical(dim(result), c(nrow(point_nowcast_matrix), 1L))
  expect_true(all(is.finite(result)))
  expect_true(all(result >= 0))
  # The fully observed reference time has nothing to predict
  expect_identical(result[1, 1], 0)
})

test_that("sample_prediction: draws are centred on the predicted elements only", { # nolint
  result <- sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    uncertainty_sampler = mean_sampler
  )
  # Sum of the unobserved cells in each row:
  # row 2: 20, row 3: 25 + 16.8, row 4: 40 + 21.2 + 19.5
  expect_equal(as.vector(result), c(0, 20, 41.8, 80.7))
})

test_that("sample_prediction: passes reversed uncertainty params to the sampler", { # nolint
  received <- new.env()
  capture_sampler <- function(pred, uncertainty_params) {
    assign("uncertainty_params", uncertainty_params, envir = received)
    return(pred)
  }
  sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    uncertainty_sampler = capture_sampler
  )
  # Params are ordered from horizon 1 but predictions by reference time,
  # where horizon 1 is the last row
  expect_identical(received$uncertainty_params, rev(dispersion))
})

test_that("sample_prediction: mean of many draws is close to the predicted elements", { # nolint
  set.seed(123)
  draws <- replicate(
    1000,
    sample_prediction(point_nowcast_matrix, reporting_triangle, dispersion)
  )
  expect_equal(rowMeans(draws), c(0, 20, 41.8, 80.7), tolerance = 0.1)
})

test_that("sample_prediction: plus observed counts gives sample_nowcast", {
  set.seed(42)
  pred <- sample_prediction(
    point_nowcast_matrix, reporting_triangle, dispersion
  )
  set.seed(42)
  nowcast <- sample_nowcast(
    point_nowcast_matrix, reporting_triangle, dispersion
  )
  observed <- rowSums(reporting_triangle, na.rm = TRUE)
  expect_identical(nowcast, observed + pred)
})

test_that("sample_prediction: ref_time_aggregator reduces the number of rows", {
  skip_if_not_installed("zoo")
  result <- sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    dispersion,
    uncertainty_sampler = mean_sampler,
    ref_time_aggregator = function(x) zoo::rollsum(x, k = 2, align = "right")
  )
  expect_identical(dim(result), c(3L, 1L))
  # The aggregator is applied to both the point nowcast and the reporting
  # triangle, so an aggregated cell is unobserved if it is missing in either
  # of the summed rows:
  # rows 1 + 2: 6 + 20 (delay 3)
  # rows 2 + 3: (30 + 25) + (20 + 16.8) (delays 2-3)
  # rows 3 + 4: (45 + 40) + (25 + 21.2) + (16.8 + 19.5) (delays 1-3)
  expect_equal(as.vector(result), c(26, 91.8, 167.5))
})

test_that("sample_prediction: returns zeros when the triangle is fully observed", { # nolint
  full_triangle <- make_test_triangle(data = point_nowcast_matrix)
  result <- sample_prediction(
    point_nowcast_matrix,
    full_triangle,
    dispersion
  )
  expect_identical(result, matrix(0, nrow = 4, ncol = 1))
})

test_that("sample_prediction: errors when uncertainty_params is wrong length", {
  expect_error(
    sample_prediction(
      point_nowcast_matrix,
      reporting_triangle,
      dispersion[1:2]
    ),
    regexp = "Vector of uncertainty parameters is less than the number"
  )
  expect_error(
    sample_prediction(
      point_nowcast_matrix,
      reporting_triangle,
      c(dispersion, 1, 2)
    ),
    regexp = "Vector of uncertainty parameters is greater than the number"
  )
})

test_that("sample_prediction: errors when delay_aggregator returns a matrix", {
  expect_error(
    sample_prediction(
      point_nowcast_matrix,
      reporting_triangle,
      dispersion,
      delay_aggregator = identity
    ),
    regexp = "Got [0-9]+ columns from `delay_aggregator`"
  )
})
