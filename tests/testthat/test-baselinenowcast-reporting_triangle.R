data_as_of_df <- syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
data_as_of_df$age_group <- "00+"
rep_tri <- as_reporting_triangle(
  data = data_as_of_df,
  strata = "00+"
) |>
  truncate_to_delay(max_delay = 25)
expected_cols <- c("pred_count", "draw", "reference_date", "output_type")

test_that(
  "baselinenowcast.reporting_triangle returns baselinenowcast_df with draws",
  {
    nowcast_df <- baselinenowcast(rep_tri, draws = 100)
    expect_blnc_structure(
      nowcast_df,
      expected_cols,
      output_type = "samples"
    )
    pt_nowcast_df <- baselinenowcast(rep_tri,
      output_type = "point"
    )
    expect_blnc_structure(
      pt_nowcast_df,
      expected_cols,
      output_type = "point"
    )
    expect_identical(pt_nowcast_df$draw[1], 1)

    # Expect draws are ordered
    expect_identical(
      nowcast_df$draw[nowcast_df$reference_date == "2026-04-01"],
      1:100
    )
  }
)

test_that("baselinenowcast.reporting_triangle() errors sensibly with inappropriate inputs", { # nolint
  expect_error(
    baselinenowcast(rep_tri,
      output_type = "pt"
    ),
    regexp = "`output_type` must be one of "
  )
  expect_error(
    baselinenowcast(rep_tri,
      draws = TRUE
    ),
    regexp = "Assertion on 'draws' failed: Must be of type 'integerish'"
  )
})

test_that("baselinenowcast.reporting_triangle() handles separate delay and uncertainty estimates appropriately", { # nolint
  expect_error(
    baselinenowcast(rep_tri,
      delay_pmf = rep(1 / 24, 24),
      draws = 100
    ),
    regexp = "Length of the delay PMF is not the same as the number of delays"
  )
  test_df <- expect_no_error(baselinenowcast(rep_tri,
    delay_pmf = rep(1 / 26, 26),
    draws = 100
  ))
  expect_blnc_structure(test_df, expected_cols)

  # Note: subsetting warnings are expected during internal operations
  result <- suppressWarnings(
    baselinenowcast(rep_tri,
      delay_pmf = rep(0.2, 26),
      draws = 100
    )
  )
  expect_s3_class(result, "data.frame")

  expect_error(
    baselinenowcast(rep_tri,
      uncertainty_params = rep(1, 10)
    ),
    regexp = "Vector of uncertainty parameters is less than the number of"
  )

  test_df2 <- baselinenowcast(rep_tri,
    uncertainty_params = rep(1, 25),
    draws = 100
  )

  expect_blnc_structure(test_df2, expected_cols)
})

test_that(
  "baselinenowcast output_type='point' returns single draw without uncertainty",
  {
    skip_if_not_installed("dplyr")
    pt_nowcast <- baselinenowcast(rep_tri,
      output_type = "point"
    )
    expect_blnc_structure(pt_nowcast, expected_cols,
      output_type = "point"
    )

    set.seed(2026)
    prob_nowcast <- baselinenowcast(rep_tri)

    summarised_prob_nowcast <- prob_nowcast |>
      dplyr::group_by(reference_date) |>
      dplyr::summarise(mean_nowcast = mean(pred_count))

    expect_equal(summarised_prob_nowcast$mean_nowcast,
      pt_nowcast$pred_count,
      tol = 0.02
    )
    expect_identical(nrow(summarised_prob_nowcast), nrow(pt_nowcast))
  }
)

test_that("baselinenowcast passing in a separate delay/uncertainty parameters returns something different than using the triangle", { # nolint
  skip_if_not_installed("dplyr")
  dif_delay_df <- baselinenowcast(rep_tri,
    delay_pmf = rep(1 / 26, 26),
    draws = 100
  )
  mean_dif_delay <- dif_delay_df |>
    dplyr::group_by(reference_date) |>
    dplyr::summarise(mean_nc = mean(pred_count))
  nowcast_df <- baselinenowcast(rep_tri,
    draws = 100
  )
  mean_nowcast <- nowcast_df |>
    dplyr::group_by(reference_date) |>
    dplyr::summarise(
      mean_nc = mean(pred_count),
      sd_nc = sd(pred_count)
    )

  expect_estimates_differ(
    mean_dif_delay$mean_nc,
    mean_nowcast$mean_nc,
    tol = 0.1
  )

  dif_uq <- baselinenowcast(rep_tri,
    uncertainty_params = rep(1, 25),
    draws = 100
  )
  sd_uq <- dif_uq |>
    dplyr::group_by(reference_date) |>
    dplyr::summarise(sd_nc = sd(pred_count))

  expect_estimates_differ(
    sd_uq$sd_nc,
    mean_nowcast$sd_nc,
    tol = 0.1
  )
})

test_that("assert_baselinenowcast_df errors when appropriate", {
  nowcast_df <- baselinenowcast(rep_tri, draws = 100)
  expect_no_error(assert_baselinenowcast_df(nowcast_df))
  pt_nowcast_df <- baselinenowcast(rep_tri,
    output_type = "point"
  )
  expect_no_error(assert_baselinenowcast_df(pt_nowcast_df))

  expect_error(
    assert_baselinenowcast_df(
      nowcast_df[, -1]
    ),
    regexp = "Required columns missing from data"
  )

  nowcast_df2 <- rbind(nowcast_df, nowcast_df)
  expect_error(
    assert_baselinenowcast_df(
      nowcast_df2
    ),
    regexp = "Data contains multiple estimates"
  )

  nowcast_df_dates <- nowcast_df
  nowcast_df_dates$reference_date <- "dates"
  expect_error_wrong_date_class(
    assert_baselinenowcast_df(nowcast_df_dates)
  )

  expect_error(
    assert_baselinenowcast_df(
      list(nowcast_df)
    ),
    regexp = "Assertion on 'data' failed: Must be of type 'data.frame', not 'list'" # nolint
  )
})

test_that("baselinenowcast.reporting_triangle errors if nothing to nowcast", {
  skip_if_not_installed("tidyr")
  skip_if_not_installed("dplyr")
  data <- tidyr::expand_grid(
    reference_date = seq(as.Date("2021-04-01"), as.Date("2021-04-30"),
      by = "day"
    ),
    report_date = seq(as.Date("2021-04-01"), as.Date("2021-05-15"), by = "day")
  ) |>
    dplyr::mutate(count = 5)

  # Truncate to smaller max_delay to test complete triangle behavior
  # Check that no NAs are present and error is raised
  rep_tri <- suppressMessages(as_reporting_triangle(data)) |>
    truncate_to_delay(max_delay = 10)
  expect_false(anyNA(rep_tri))

  expect_error(baselinenowcast(rep_tri),
    regexp = "doesn't contain any missing values"
  ) # nolint
})

test_that(
  "baselinenowcast with preprocess = NULL produces point nowcast with downard corrections maintained", # nolint
  {
    # Use example reporting triangle with downward corrections
    triangle <- example_downward_corr_rt

    # Test that baselinenowcast() completes with preprocess = NULL
    # Using output_type = "point" since the default negative binomial
    # uncertainty model does not support negative predictions from negative
    # PMF (see below for observation models that do)
    result <- expect_no_error(
      suppressWarnings(
        baselinenowcast(
          data = triangle,
          preprocess = NULL,
          output_type = "point"
        )
      )
    )

    # Verify output structure
    result_expected_cols <- c(
      "reference_date",
      "pred_count",
      "draw",
      "output_type"
    )
    expect_blnc_structure(
      result,
      result_expected_cols,
      output_type = "point"
    )

    # Verify nowcast values exist
    expect_false(anyNA(result$pred_count))

    # Verify output has rows
    expect_gt(nrow(result), 0)
  }
)

test_that(
  "baselinenowcast returns the correct error message if trying to use nb on negative values", # nolint
  { # nolint
    # Use example reporting triangle with downward corrections
    triangle <- example_downward_corr_rt

    # Test that baselinenowcast() errors with default negative binomial
    result <- expect_error(
      suppressWarnings(
        baselinenowcast(
          data = triangle,
          preprocess = NULL
        )
      ),
      regexp = "Negative values detected in observations for uncertainty estimation" # nolint
    )
  }
)

test_that(
  "baselinenowcast with preprocess = NULL produces probabilistic nowcasts with normal and Skellam models", # nolint
  {
    triangle <- example_downward_corr_rt
    models <- list(
      normal = list(
        uncertainty_model = fit_by_horizon_with(fit_normal),
        uncertainty_sampler = sample_normal_rounded
      ),
      skellam = list(
        uncertainty_model = fit_by_horizon_with(fit_skellam),
        uncertainty_sampler = sample_skellam_robust
      )
    )
    observed <- rowSums(triangle, na.rm = TRUE)
    for (model in models) {
      set.seed(123)
      result <- baselinenowcast(
        data = triangle,
        scale_factor = 2,
        preprocess = NULL,
        draws = 100,
        uncertainty_model = model$uncertainty_model,
        uncertainty_sampler = model$uncertainty_sampler
      )
      expect_blnc_structure(
        result,
        c("reference_date", "pred_count", "draw", "output_type"),
        output_type = "samples"
      )
      expect_false(anyNA(result$pred_count))
      expect_identical(result$pred_count, round(result$pred_count))
      expect_nowcast_draws(result, n_draws = 100, n_dates = nrow(triangle))

      # The incomplete reference time with an expected net downward
      # correction (missing delay 2) has draws below the count already
      # observed
      ref_date_neg <- get_reference_dates(triangle)[7]
      expect_true(any(
        result$pred_count[result$reference_date == ref_date_neg] <
          observed[7]
      ))
    }
  }
)

test_that(
  "baselinenowcast with Skellam model errors informatively without robust sampling", # nolint
  {
    expect_error(
      baselinenowcast(
        data = example_downward_corr_rt,
        scale_factor = 2,
        preprocess = NULL,
        draws = 10,
        uncertainty_params = c(1, 1, 1),
        uncertainty_sampler = sample_skellam
      ),
      regexp = "robust = TRUE"
    )
    # Robust sampling widens the variance instead
    expect_no_error(
      baselinenowcast(
        data = example_downward_corr_rt,
        scale_factor = 2,
        preprocess = NULL,
        draws = 10,
        uncertainty_params = c(1, 1, 1),
        uncertainty_sampler = sample_skellam_robust
      )
    )
  }
)

test_that("baselinenowcast can handle custom preprocessing", {
  custom_preprocess <- function(triangle, validate = TRUE) {
    return(triangle * 2)
  }

  triangle <- rep_tri

  # Test that baselinenowcast() produces something when using custom
  # preprocessing
  result <- baselinenowcast(
    data = triangle,
    preprocess = custom_preprocess,
    output_type = "point"
  )

  result_orig <- baselinenowcast(
    data = triangle,
    output_type = "point"
  )

  # Expect the first to be double the original
  expect_true(all(result$pred_count > result_orig$pred_count))
  expect_equal(result$pred_count, result_orig$pred_count * 2, tol = 0.01)
})

test_that("baselinenowcast works on example reporting triangle", {
  result <- expect_no_error(
    suppressWarnings(
      baselinenowcast(example_reporting_triangle)
    )
  )
  expect_false(anyNA(result$pred_count))
  expect_gt(nrow(result), 0)
})

test_that("baselinenowcast point estimate works with just enough reference times", { # nolint
  rep_tri_min <- tail(
    example_reporting_triangle,
    ncol(example_reporting_triangle) + 1
  )
  result <- expect_no_error(
    suppressWarnings(
      baselinenowcast(rep_tri_min,
        output_type = "point"
      )
    )
  )
  expect_false(anyNA(result$pred_count))
  expect_gt(nrow(result), 0)
})

test_that("baselinenowcast works with custom ref_time_aggregator", {
  set.seed(123)
  result_2d_sum <- suppressWarnings(baselinenowcast(
    example_reporting_triangle,
    ref_time_aggregator = function(x) zoo::rollsum(x, k = 2, align = "right")
  ))
  set.seed(123)
  result_default <- suppressWarnings(baselinenowcast(
    example_reporting_triangle
  ))
  # Both return a data frame with the same structure
  expect_s3_class(result_2d_sum, "data.frame")
  expect_named(result_2d_sum, c(
    "pred_count", "reference_date", "draw",
    "output_type",
    "nowcast"
  ))

  # The aggregated result should differ numerically from the default
  # (k=2 rolling sum applies to nowcast targets, changing pred_count values)
  expect_false(
    identical(result_default$pred_count, result_2d_sum$pred_count)
  )

  max_ref_date <- max(result_default$reference_date)
  mean_default <- mean(
    result_default$pred_count[result_default$reference_date == max_ref_date],
    na.rm = TRUE
  )
  mean_2d <- mean(
    result_2d_sum$pred_count[result_2d_sum$reference_date == max_ref_date],
    na.rm = TRUE
  )

  # 2-day sum draws should be larger in expectation than 1-day
  expect_gt(mean_2d, mean_default)
})

test_that(
  "baselinenowcast errors when fewer than n_min_retro_nowcasts succeed",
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

    # Only 1 of 3 retrospective nowcasts succeeds -> errors
    expect_error(
      suppressMessages(
        baselinenowcast(
          make_partial_tri(0),
          scale_factor = 7 / 3,
          prop_delay = 4 / 7,
          draws = 10
        )
      ),
      regexp = "Insufficient successful retrospective nowcasts"
    )

    # 2 of 3 retrospective nowcasts succeed -> succeeds with warning
    result <- expect_warning(
      suppressMessages(
        baselinenowcast(
          make_partial_tri(10),
          scale_factor = 7 / 3,
          prop_delay = 4 / 7,
          draws = 10
        )
      ),
      regexp = "Only the first 2 retrospective nowcast times were used"
    )
    expect_blnc_structure(result, expected_cols, output_type = "samples")
  }
)

test_that("point output with shared uncertainty needs no retrospective runs", {
  # Only 1 of 3 retrospective nowcasts succeeds on this triangle
  counts <- matrix(
    c(
      0, 10, 5, 2,
      0, 12, 6, 3,
      0, 14, 7, 4,
      0, 16, 8, 5,
      0, 18, 9, NA,
      12, 20, NA, NA,
      15, NA, NA, NA
    ),
    nrow = 7,
    byrow = TRUE
  )
  cases <- expand.grid(row = seq_len(7), delay = 0:3)
  cases$count <- counts[cbind(cases$row, cases$delay + 1)]
  cases$reference_date <- as.Date("2024-01-01") + cases$row - 1
  cases$report_date <- cases$reference_date + cases$delay
  cases$group <- "a"
  cases <- cases[
    !is.na(cases$count),
    c("reference_date", "report_date", "count", "group")
  ]

  result <- suppressMessages(baselinenowcast(
    cases,
    scale_factor = 7 / 3,
    prop_delay = 4 / 7,
    output_type = "point",
    strata_cols = "group",
    strata_sharing = "uncertainty"
  ))
  expect_identical(nrow(result), 7L)
})
