# Test-specific constants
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
prep <- .prepare_sampling(point_nowcast_matrix, reporting_triangle, dispersion)

# A deterministic sampler that returns its mean, so the output is known
mean_sampler <- function(pred, uncertainty_params) {
  return(pred)
}

test_that(".draw_prediction returns a one-column matrix with one row per reference time", { # nolint
  result <- .draw_prediction(prep, mean_sampler)

  expect_true(is.matrix(result))
  expect_identical(dim(result), c(prep$max_t, 1L))
  # Fully observed reference times are padded with 0, the partially
  # observed ones hold the draws
  expect_equal(as.vector(result), c(0, 16.8, 40.7, 59.0))
})

test_that(".draw_prediction passes the prepared components to the sampler", {
  received <- new.env()
  capture_sampler <- function(pred, uncertainty_params) {
    assign("pred", pred, envir = received)
    assign("uncertainty_params", uncertainty_params, envir = received)
    return(pred)
  }
  .draw_prediction(prep, capture_sampler)

  expect_identical(received$pred, prep$mean_pred)
  expect_identical(received$uncertainty_params, prep$uncertainty_params_use)
})

test_that(".draw_prediction gives non-negative integer draws with sample_nb", {
  withr::local_seed(123)
  result <- .draw_prediction(prep, sample_nb)

  expect_identical(dim(result), c(prep$max_t, 1L))
  expect_identical(result[1, 1], 0)
  expect_true(all(result >= 0))
  expect_true(all(result == round(result)))
})

test_that(".draw_prediction returns a zero matrix without calling the sampler when fully observed", { # nolint
  full_prep <- .prepare_sampling(
    point_nowcast_matrix,
    make_test_triangle(data = point_nowcast_matrix),
    dispersion
  )
  erroring_sampler <- function(pred, uncertainty_params) {
    stop("sampler should not be called", call. = FALSE)
  }
  result <- .draw_prediction(full_prep, erroring_sampler)

  expect_identical(result, matrix(0, nrow = 4, ncol = 1))
})
