# Regression tests for #489: hoisting the deterministic work out of the
# per-draw loop must not change the draws for a fixed seed.

rep_tri_reg <- as_reporting_triangle(
  syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
) |>
  truncate_to_delay(max_delay = 5) |>
  tail(n = 20)
pt_nowcast_reg <- estimate_and_apply_delay(rep_tri_reg, n = 20)
rt_reg <- apply_reporting_structure(rep_tri_reg)
params_reg <- estimate_uncertainty_retro(
  rep_tri_reg,
  n_history_delay = 12,
  n_retrospective_nowcasts = 4
)

agg_options <- list(
  default = list(),
  rollsum = list(
    ref_time_aggregator = function(x) zoo::rollsum(x, k = 3, align = "right")
  ),
  sampler = list(
    uncertainty_sampler = function(pred, uncertainty_params) {
      return(stats::rpois(length(pred), lambda = pred))
    }
  )
)

for (nm in names(agg_options)) {
  test_that(paste0(
    "sample_nowcasts gives identical draws to the per-draw loop: ", nm
  ), {
    if (nm == "rollsum") skip_if_not_installed("zoo")
    extra <- agg_options[[nm]]
    withr::local_seed(123)
    new <- do.call(sample_nowcasts, c(
      list(pt_nowcast_reg, rt_reg, params_reg, draws = 25), extra
    ))
    withr::local_seed(123)
    old <- do.call(ref_sample_draws, c(
      list(ref_sample_nowcast, pt_nowcast_reg, rt_reg, params_reg,
        draws = 25
      ),
      extra
    ))
    expect_identical(new, old)
  })

  test_that(paste0(
    "sample_predictions gives identical draws to the per-draw loop: ", nm
  ), {
    if (nm == "rollsum") skip_if_not_installed("zoo")
    extra <- agg_options[[nm]]
    withr::local_seed(123)
    new <- do.call(sample_predictions, c(
      list(pt_nowcast_reg, rt_reg, params_reg, draws = 25), extra
    ))
    withr::local_seed(123)
    old <- do.call(ref_sample_draws, c(
      list(ref_sample_prediction, pt_nowcast_reg, rt_reg, params_reg,
        draws = 25
      ),
      extra
    ))
    expect_identical(new, old)
  })

  test_that(paste0(
    "single-draw functions match the per-draw reference: ", nm
  ), {
    if (nm == "rollsum") skip_if_not_installed("zoo")
    extra <- agg_options[[nm]]
    args <- c(list(pt_nowcast_reg, rt_reg, params_reg), extra)
    withr::local_seed(42)
    new_pred <- do.call(sample_prediction, args)
    withr::local_seed(42)
    expect_identical(new_pred, do.call(ref_sample_prediction, args))
    withr::local_seed(42)
    new_nc <- do.call(sample_nowcast, args)
    withr::local_seed(42)
    expect_identical(new_nc, do.call(ref_sample_nowcast, args))
  })
}

test_that("sample_nowcasts still errors on unknown arguments", {
  expect_error(
    sample_nowcasts(pt_nowcast_reg, rt_reg, params_reg,
      draws = 2, not_an_arg = 1
    ),
    regexp = "unused argument"
  )
})
