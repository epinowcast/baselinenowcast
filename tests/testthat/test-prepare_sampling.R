# Test-specific constants
# Small example where the prepared components can be computed by hand.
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
# Uncertainty parameters ordered from horizon 1 to horizon 3
dispersion <- c(0.8, 12.4, 9.1)
# Reporting triangle: row 1 complete, rows 2-4 missing the last 1, 2, 3 delays
reporting_triangle <- apply_reporting_structure(
  make_test_triangle(data = point_nowcast_matrix)
)

test_that(".prepare_sampling returns the expected components", {
  prep <- .prepare_sampling(
    point_nowcast_matrix, reporting_triangle, dispersion
  )

  expect_type(prep, "list")
  expect_named(prep, c(
    "max_t", "n_horizons", "n_cols", "mean_pred",
    "uncertainty_params_use", "obs_counts_agg"
  ))
  expect_identical(prep$max_t, 4L)
  expect_identical(prep$n_horizons, 3L)
  expect_identical(prep$n_cols, 1L)

  # mean_pred is a one-column matrix of the summed predicted (unobserved)
  # cells for the 3 partially observed rows, ordered by reference time:
  # row 2: 16.8, row 3: 21.2 + 19.5, row 4: 34.5 + 15.4 + 9.1
  expect_true(is.matrix(prep$mean_pred))
  expect_identical(dim(prep$mean_pred), c(3L, 1L))
  expect_equal(as.vector(prep$mean_pred), c(16.8, 40.7, 59.0))

  # Uncertainty params are reversed to match reference time order, so that
  # horizon 1 (the most recent reference time) is last
  expect_identical(prep$uncertainty_params_use, c(9.1, 12.4, 0.8))

  # Observed counts are only computed when combine_obs = TRUE
  expect_null(prep$obs_counts_agg)
})

test_that(".prepare_sampling computes observed counts if combine_obs = TRUE", {
  prep <- .prepare_sampling(
    point_nowcast_matrix, reporting_triangle, dispersion,
    combine_obs = TRUE
  )
  # Row sums of the observed cells only
  expect_identical(unname(prep$obs_counts_agg), c(200, 160, 120, 70))
  expect_length(prep$obs_counts_agg, prep$max_t)
})

test_that(".prepare_sampling applies the ref_time_aggregator", {
  skip_if_not_installed("zoo")
  prep <- .prepare_sampling(
    point_nowcast_matrix, reporting_triangle, dispersion,
    ref_time_aggregator = function(x) zoo::rollsum(x, k = 2, align = "right"),
    combine_obs = TRUE
  )

  # A rolling sum over 2 reference times leaves 3 aggregated reference times,
  # all of which contain at least one unobserved cell
  expect_identical(prep$max_t, 3L)
  expect_identical(prep$n_horizons, 3L)
  expect_equal(as.vector(prep$mean_pred), c(36.8, 82.5, 139.7))
  expect_identical(unname(prep$obs_counts_agg), c(340, 255, 150))
})

test_that(".prepare_sampling returns no predictions when fully observed", {
  full_triangle <- make_test_triangle(data = point_nowcast_matrix)
  prep <- .prepare_sampling(
    point_nowcast_matrix, full_triangle, dispersion,
    combine_obs = TRUE
  )

  expect_identical(prep$n_horizons, 0L)
  expect_identical(prep$max_t, 4L)
  expect_null(prep$mean_pred)
  expect_null(prep$uncertainty_params_use)
  expect_identical(
    unname(prep$obs_counts_agg), rowSums(point_nowcast_matrix)
  )
})

test_that(".prepare_sampling errors on invalid inputs", {
  # More uncertainty parameters than reference times
  expect_error(
    .prepare_sampling(
      point_nowcast_matrix, reporting_triangle, c(dispersion, 1, 1)
    ),
    regexp = "greater than the number"
  )
  # Fewer uncertainty parameters than horizons
  expect_error(
    .prepare_sampling(
      point_nowcast_matrix, reporting_triangle, dispersion[1:2]
    ),
    regexp = "less than the number"
  )
  # delay_aggregator returning more than one column
  expect_error(
    .prepare_sampling(
      point_nowcast_matrix, reporting_triangle, dispersion,
      delay_aggregator = function(x) cbind(x[, 1], x[, 2])
    ),
    regexp = "Wrap your `delay_aggregator` to return a vector"
  )
})
