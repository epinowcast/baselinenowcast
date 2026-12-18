test_that(".repeat_sampler returns one column per draw", {
  sampler <- .repeat_sampler(sample_nb, draws = 5)
  result <- sampler(pred = c(10, 20, 30), uncertainty_params = c(5, 5, 5))

  expect_true(is.matrix(result))
  expect_identical(dim(result), c(3L, 5L))
})

test_that(".repeat_sampler gives the same draws as calling the sampler repeatedly", { # nolint
  pred <- matrix(c(10, 20, 30), ncol = 1)
  params <- c(5, 8, 2)

  withr::local_seed(123)
  repeated <- .repeat_sampler(sample_nb, draws = 4)(pred, params)
  withr::local_seed(123)
  one_at_a_time <- do.call(cbind, lapply(1:4, function(i) {
    return(sample_nb(pred, params))
  }))

  expect_identical(repeated, one_at_a_time)
})

test_that(".repeat_sampler calls the sampler once per draw with its inputs", {
  calls <- new.env()
  calls$n <- 0
  capture_sampler <- function(pred, uncertainty_params) {
    calls$n <- calls$n + 1
    assign("pred", pred, envir = calls)
    assign("uncertainty_params", uncertainty_params, envir = calls)
    return(pred)
  }
  result <- .repeat_sampler(capture_sampler, draws = 3)(
    pred = c(1, 2), uncertainty_params = c(9, 10)
  )

  expect_identical(calls$n, 3)
  expect_identical(calls$pred, c(1, 2))
  expect_identical(calls$uncertainty_params, c(9, 10))
  expect_identical(result, matrix(c(1, 2), nrow = 2, ncol = 3))
})

test_that(".repeat_sampler returns a matrix for a single horizon", {
  # With one prediction, each draw is a single value; the result must still
  # be a one-row matrix rather than a vector
  sampler <- .repeat_sampler(sample_nb, draws = 3)
  result <- sampler(pred = 10, uncertainty_params = 5)

  expect_true(is.matrix(result))
  expect_identical(dim(result), c(1L, 3L))
})
