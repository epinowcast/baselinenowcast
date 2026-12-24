make_retro_test_triangle <- function() {
  return(make_test_triangle(data = matrix(
    c(
      65, 46, 21, 7,
      70, 40, 20, 5,
      80, 50, 10, 10,
      100, 40, 31, 20,
      95, 45, 21, NA,
      82, 42, NA, NA,
      70, NA, NA, NA
    ),
    nrow = 7,
    byrow = TRUE
  )))
}

n_incomplete_rows <- function(triangle) {
  return(sum(is.na(rowSums(triangle))))
}

test_that(
  "estimate_uncertainty_retro returns positive numeric vector",
  {
    triangle <- make_retro_test_triangle()

    result <- estimate_uncertainty_retro(
      triangle,
      n_history_delay = 5,
      n_retrospective_nowcasts = 2
    )

    expect_valid_retro_uncertainty(
      result,
      expected_length = n_incomplete_rows(triangle)
    )
    expect_true(all(result > 0))
  }
)

test_that("estimate_uncertainty_retro matches manual workflow", {
  triangle <- make_retro_test_triangle()

  # Manual workflow
  n_retrospective_nowcasts <- 2
  max_delay <- ncol(triangle) - 1
  structure <- 1

  trunc_rep_tri_list <- truncate_to_rows(
    triangle,
    n = n_retrospective_nowcasts
  )
  reporting_triangle_list <- apply_reporting_structures(
    trunc_rep_tri_list,
    structure = structure
  )
  n_history_delay <- min(sapply(reporting_triangle_list, nrow))
  pt_nowcast_mat_list <- estimate_and_apply_delays(
    reporting_triangle_list,
    n = n_history_delay
  )
  manual_result <- estimate_uncertainty(
    point_nowcast_matrices = pt_nowcast_mat_list,
    truncated_reporting_triangles = trunc_rep_tri_list,
    retro_reporting_triangles = reporting_triangle_list,
    n = n_retrospective_nowcasts
  )

  wrapper_result <- estimate_uncertainty_retro(
    triangle,
    n_history_delay = n_history_delay,
    n_retrospective_nowcasts = n_retrospective_nowcasts
  )

  expect_identical(wrapper_result, manual_result)
})

test_that(
  "estimate_uncertainty_retro returns numeric with custom n_history_delay",
  {
    triangle <- make_retro_test_triangle()

    result <- estimate_uncertainty_retro(
      triangle,
      n_retrospective_nowcasts = 2,
      n_history_delay = 5
    )

    expect_valid_retro_uncertainty(
      result,
      expected_length = n_incomplete_rows(triangle)
    )
  }
)

test_that(
  "estimate_uncertainty_retro returns numeric vector with custom n_retro",
  {
    triangle <- make_retro_test_triangle()

    result <- estimate_uncertainty_retro(
      triangle,
      n_history_delay = 4,
      n_retrospective_nowcasts = 3
    )

    expect_valid_retro_uncertainty(
      result,
      expected_length = n_incomplete_rows(triangle)
    )
  }
)

test_that(
  "estimate_uncertainty_retro returns numeric vector with custom aggregators",
  {
    triangle <- make_retro_test_triangle()

    if (requireNamespace("zoo", quietly = TRUE)) {
      result <- estimate_uncertainty_retro(
        triangle,
        n_history_delay = 5,
        n_retrospective_nowcasts = 2,
        ref_time_aggregator = function(x) {
          return(zoo::rollsum(x, k = 2, align = "right"))
        }
      )

      expect_valid_retro_uncertainty(result)
    } else {
      skip("zoo package not available")
    }
  }
)

test_that(
  "estimate_uncertainty_retro returns numeric vector with custom structure",
  {
    triangle <- make_retro_test_triangle()

    result <- estimate_uncertainty_retro(
      triangle,
      n_history_delay = 5,
      n_retrospective_nowcasts = 2,
      structure = 2
    )

    expect_valid_retro_uncertainty(result)
  }
)

test_that("estimate_uncertainty_retro validates triangle input", {
  expect_error(
    estimate_uncertainty_retro(data.frame(a = 1:5, b = 6:10)),
    "matrix"
  )

  invalid_triangle <- matrix(
    c(10, -5, NA, 8, NA, NA),
    nrow = 2,
    byrow = TRUE
  )
  expect_error(
    estimate_uncertainty_retro(invalid_triangle)
  )
})

test_that(
  "estimate_uncertainty_retro validates n_history_delay and n_retro",
  {
    triangle <- make_retro_test_triangle()

    expect_error(
      estimate_uncertainty_retro(
        triangle,
        n_retrospective_nowcasts = 2,
        n_history_delay = -1
      ),
      "n_history_delay"
    )

    expect_error(
      estimate_uncertainty_retro(
        triangle,
        n_history_delay = 5,
        n_retrospective_nowcasts = 0
      ),
      "n_retrospective_nowcasts"
    )
  }
)


test_that(
  "estimate_uncertainty_retro returns numeric with all custom params",
  {
    triangle <- make_retro_test_triangle()

    result <- estimate_uncertainty_retro(
      reporting_triangle = triangle,
      n_retrospective_nowcasts = 2,
      n_history_delay = 5,
      ref_time_aggregator = identity,
      delay_aggregator = function(x) rowSums(x, na.rm = TRUE),
      structure = 2,
      uncertainty_model = fit_by_horizon
    )

    expect_valid_retro_uncertainty(result)
  }
)

test_that("estimate_uncertainty_retro validates insufficient data", {
  triangle <- make_test_triangle(data = matrix(
    c(
      10, 5, 2, 1,
      8, 6, 3, NA,
      12, 7, NA, NA,
      15, NA, NA, NA
    ),
    nrow = 4,
    byrow = TRUE
  ))

  expect_error(
    estimate_uncertainty_retro(
      triangle,
      n_retrospective_nowcasts = 1,
      n_history_delay = 2
    ),
    "Insufficient `n_history_delay`"
  )
})

test_that("estimate_uncertainty_retro works with custom delay_pmf", {
  triangle <- make_retro_test_triangle()

  custom_delay_pmf <- c(0.4, 0.3, 0.2, 0.1)

  result <- estimate_uncertainty_retro(
    triangle,
    n_history_delay = 5,
    n_retrospective_nowcasts = 2,
    delay_pmf = custom_delay_pmf
  )

  expect_valid_retro_uncertainty(
    result,
    expected_length = n_incomplete_rows(triangle)
  )
  expect_true(all(result > 0))

  result_default <- estimate_uncertainty_retro(
    triangle,
    n_history_delay = 5,
    n_retrospective_nowcasts = 2
  )

  expect_false(identical(result, result_default))
})

test_that(
  "estimate_uncertainty_retro returns numeric vector despite warnings",
  {
    triangle <- make_retro_test_triangle()

    result <- estimate_uncertainty_retro(
      triangle,
      n_history_delay = 4,
      n_retrospective_nowcasts = 3
    )

    expect_valid_retro_uncertainty(
      result,
      expected_length = n_incomplete_rows(triangle)
    )
  }
)

test_that(
  "estimate_uncertainty_retro passes normal and Skellam models through to estimate_uncertainty", # nolint
  {
    triangle <- make_retro_test_triangle()
    for (fit_model in list(fit_normal, fit_skellam)) {
      result <- estimate_uncertainty_retro(
        triangle,
        n_history_delay = 5,
        n_retrospective_nowcasts = 2,
        uncertainty_model = fit_by_horizon_with(fit_model)
      )
      expect_valid_retro_uncertainty(
        result,
        expected_length = n_incomplete_rows(triangle)
      )
    }
  }
)

test_that(
  "estimate_uncertainty_retro supports downward corrections with normal and Skellam models", # nolint
  {
    triangle <- example_downward_corr_rt
    expect_error(
      estimate_uncertainty_retro(
        triangle,
        n_history_delay = 5,
        n_retrospective_nowcasts = 2
      ),
      regexp = "Negative values detected"
    )
    for (fit_model in list(fit_normal, fit_skellam)) {
      result <- estimate_uncertainty_retro(
        triangle,
        n_history_delay = 5,
        n_retrospective_nowcasts = 2,
        uncertainty_model = fit_by_horizon_with(fit_model)
      )
      expect_valid_retro_uncertainty(
        result,
        expected_length = n_incomplete_rows(triangle)
      )
    }
  }
)

test_that(
  "estimate_uncertainty_retro enforces n_min_retro_nowcasts on successful runs", # nolint
  {
    make_partial_tri <- function(row5_col1) {
      return(make_test_triangle(data = matrix(
        c(
          0, 10, 5, 2,
          0, 12, 6, 3,
          0, 14, 7, 4,
          0, 16, 8, 5,
          row5_col1, 18, 9, NA,
          12, 20, NA, NA,
          15, NA, NA, NA
        ),
        nrow = 7,
        byrow = TRUE
      )))
    }

    # 1 of 3 succeeds -> below default n_min_retro_nowcasts = 2
    tri_one_ok <- make_partial_tri(0)
    expect_error(
      suppressMessages(
        estimate_uncertainty_retro(
          tri_one_ok,
          n_history_delay = 4,
          n_retrospective_nowcasts = 3
        )
      ),
      regexp = "Insufficient successful retrospective nowcasts"
    )

    # Lowering n_min_retro_nowcasts = 1 allows 1 of 3 to succeed
    result_one_ok <- expect_warning(
      suppressMessages(
        estimate_uncertainty_retro(
          tri_one_ok,
          n_history_delay = 4,
          n_retrospective_nowcasts = 3,
          n_min_retro_nowcasts = 1
        )
      ),
      regexp = "Only the first 1 retrospective nowcast times were used"
    )
    expect_valid_retro_uncertainty(
      result_one_ok,
      expected_length = n_incomplete_rows(tri_one_ok)
    )

    # 2 of 3 succeed -> meets default n_min_retro_nowcasts = 2
    tri_two_ok <- make_partial_tri(10)
    result_two_ok <- expect_warning(
      suppressMessages(
        estimate_uncertainty_retro(
          tri_two_ok,
          n_history_delay = 4,
          n_retrospective_nowcasts = 3
        )
      ),
      regexp = "Only the first 2 retrospective nowcast times were used"
    )
    expect_valid_retro_uncertainty(
      result_two_ok,
      expected_length = n_incomplete_rows(tri_two_ok)
    )

    # Raising n_min_retro_nowcasts = 3 rejects 2 of 3 succeeding
    expect_error(
      suppressMessages(
        estimate_uncertainty_retro(
          tri_two_ok,
          n_history_delay = 4,
          n_retrospective_nowcasts = 3,
          n_min_retro_nowcasts = 3
        )
      ),
      regexp = "Insufficient successful retrospective nowcasts"
    )
  }
)

test_that("a positional argument after validate reaches ...", {
  tri <- make_test_triangle(data = matrix(
    c(
      1, 10, 5, 2,
      2, 12, 6, 3,
      3, 14, 7, 4,
      4, 16, 8, 5,
      5, 18, 9, NA,
      6, 20, NA, NA,
      7, NA, NA, NA
    ),
    nrow = 7,
    byrow = TRUE
  ))
  expect_identical(
    estimate_uncertainty_retro(
      tri, 4, 3, get_reporting_structure(tri), NULL, TRUE, fit_by_horizon
    ),
    estimate_uncertainty_retro(tri, 4, 3, uncertainty_model = fit_by_horizon)
  )
})
