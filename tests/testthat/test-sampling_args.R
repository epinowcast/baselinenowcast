test_that(".sampling_args returns the defaults", {
  result <- .sampling_args()

  expect_named(result, c(
    "uncertainty_sampler", "ref_time_aggregator", "delay_aggregator"
  ))
  expect_identical(result$uncertainty_sampler, sample_nb)
  expect_identical(result$ref_time_aggregator, identity)
  mat <- matrix(c(1, NA, 3, 4), nrow = 2)
  expect_identical(result$delay_aggregator(mat), rowSums(mat, na.rm = TRUE))
})

test_that(".sampling_args passes through supplied arguments", {
  sampler <- function(pred, uncertainty_params) {
    return(pred)
  }
  ref_agg <- function(x) {
    return(x * 2)
  }
  delay_agg <- function(x) {
    return(rowSums(x))
  }
  result <- .sampling_args(
    uncertainty_sampler = sampler,
    ref_time_aggregator = ref_agg,
    delay_aggregator = delay_agg
  )

  expect_identical(result$uncertainty_sampler, sampler)
  expect_identical(result$ref_time_aggregator, ref_agg)
  expect_identical(result$delay_aggregator, delay_agg)
})

test_that(".sampling_args errors on unknown arguments", {
  expect_error(.sampling_args(not_an_arg = 1), regexp = "unused argument")
})
