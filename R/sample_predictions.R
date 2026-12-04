#' Get a draw of only the predicted elements of the nowcast vector
#'
#' @param point_nowcast_matrix Matrix of point nowcast predictions and
#'   observations, with rows representing the reference times and columns
#'   representing the delays.
#' @param uncertainty_params Vector of uncertainty parameters ordered from
#'   horizon 1 to the maximum horizon. Note that these will be reversed
#'   internally to match the ordering of the `point_nowcast_matrix` (where
#'   a horizon of 1 is the last entry).
#' @param uncertainty_sampler Function that ingests a vector or matrix of
#'    predictions and a vector of uncertainty parameters and generates draws
#'    from the observation model. Default is `sample_nb` which expects
#'    arguments `pred` for the vector of predictions and uncertainty parameters
#'    for the corresponding vector of uncertainty parameters, and draws from a
#'    negative binomial for each element of the vector.
#' @inheritParams estimate_delay
#' @inheritParams estimate_uncertainty
#' @returns Matrix of predicted draws at each reference date, for all reference
#'    dates in the input `point_nowcast_matrix` (or fewer if using
#'    `ref_time_aggregator`).
#' @family generate_probabilistic_nowcasts
#' @export
#' @importFrom cli cli_abort cli_warn
#' @importFrom utils tail
#' @examples
#' # Generate point nowcast and uncertainty params from example data
#' data_as_of <- syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
#' rep_tri <- as_reporting_triangle(data_as_of) |>
#'   truncate_to_delay(max_delay = 5) |>
#'   tail(n = 10)
#' point_nowcast_matrix <- estimate_and_apply_delay(rep_tri, n = 10)
#' reporting_triangle <- apply_reporting_structure(rep_tri)
#' uncertainty_params <- estimate_uncertainty_retro(
#'   rep_tri,
#'   n_history_delay = 8,
#'   n_retrospective_nowcasts = 2
#' )
#' nowcast_pred_draw <- sample_prediction(
#'   point_nowcast_matrix,
#'   reporting_triangle,
#'   uncertainty_params
#' )
#' nowcast_pred_draw
#'
#' # Get draws on the rolling sum
#' if (requireNamespace("zoo", quietly = TRUE)) {
#'   nowcast_pred_draw_agg <- sample_prediction(
#'     point_nowcast_matrix,
#'     reporting_triangle,
#'     uncertainty_params,
#'     ref_time_aggregator = function(x) zoo::rollsum(x, k = 2, align = "right")
#'   )
#'   nowcast_pred_draw_agg
#' }
sample_prediction <- function(
  point_nowcast_matrix,
  reporting_triangle,
  uncertainty_params,
  uncertainty_sampler = sample_nb,
  ref_time_aggregator = identity,
  delay_aggregator = function(x) rowSums(x, na.rm = TRUE)
) {
  prep <- .prepare_sampling(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    ref_time_aggregator,
    delay_aggregator,
    combine_obs = FALSE
  )
  # `.draw_prediction()` returns a one-column matrix with one row per
  # (aggregated) reference time: 0 for the fully observed reference times and
  # a sampled predicted count for each partially observed reference time.
  draw_pred_agg <- .draw_prediction(prep, uncertainty_sampler)
  return(draw_pred_agg)
}

#' Prepare the deterministic components needed to sample predictions
#'
#' Computes everything that does not change between draws (aggregation,
#'   extraction of the predicted elements, validation, and optionally the
#'   aggregated observed counts) so that it can be reused across draws.
#'
#' @inheritParams sample_prediction
#' @param combine_obs Logical; if `TRUE` also compute the aggregated observed
#'   counts needed to combine observations with predicted draws.
#' @returns A list with elements `max_t`, `n_horizons`, `n_cols`, `mean_pred`,
#'   `uncertainty_params_use`, and `obs_counts_agg` (`NULL` unless
#'   `combine_obs = TRUE`). `obs_counts_agg` is a vector of the observed
#'   counts at each (aggregated) reference time, which `sample_nowcast()` and
#'   `sample_nowcasts()` add to each predicted draw.
#' @keywords internal
.prepare_sampling <- function(point_nowcast_matrix,
                              reporting_triangle,
                              uncertainty_params,
                              ref_time_aggregator = identity,
                              delay_aggregator = function(x) {
                                return(rowSums(x, na.rm = TRUE))
                              },
                              combine_obs = FALSE) {
  if (length(uncertainty_params) > nrow(point_nowcast_matrix)) {
    cli_abort(
      message = c(
        "Vector of uncertainty parameters is greater than the number ",
        "of reference times in `point_nowcast_matrix`. Check ",
        "to make sure this is expected behavior."
      )
    )
  }

  aggr_nowcast <- ref_time_aggregator(point_nowcast_matrix)
  aggr_rt <- ref_time_aggregator(reporting_triangle)
  aggr_nowcast_pred_matrix <- .extract_predictions(
    aggr_nowcast,
    aggr_rt
  )
  n_horizons <- sum(is.na(rowSums(aggr_rt)))
  if (length(uncertainty_params) < n_horizons) {
    cli_abort(
      message = c(
        "Vector of uncertainty parameters is less than the number of",
        "horizons in the `reporting_triangle`."
      )
    )
  }

  max_t <- nrow(aggr_nowcast)
  mean_pred_agg <- as.matrix(delay_aggregator(aggr_nowcast_pred_matrix))

  if (ncol(mean_pred_agg) != 1) {
    cli_abort(c(
      i = paste("Got", ncol(mean_pred_agg), "columns from `delay_aggregator`."),
      "x" = "Wrap your `delay_aggregator` to return a vector." # nolint
    ))
  }

  mean_pred <- NULL
  uncertainty_params_use <- NULL
  if (n_horizons > 0) {
    # Get only the predictions for the partial reference times; ordered by
    # reference time with horizon = 1 being the last entry.
    mean_pred <- mean_pred_agg[(max_t - n_horizons + 1):max_t, , drop = FALSE]
    uncertainty_params_use <- rev(tail(uncertainty_params, n = n_horizons))
  }

  obs_counts_agg <- NULL
  if (isTRUE(combine_obs)) {
    obs_counts_agg <- delay_aggregator(aggr_rt)
  }

  return(list(
    max_t = max_t,
    n_horizons = n_horizons,
    n_cols = ncol(mean_pred_agg),
    mean_pred = mean_pred,
    uncertainty_params_use = uncertainty_params_use,
    obs_counts_agg = obs_counts_agg
  ))
}

#' Generate a single draw of the predictions from prepared components
#'
#' @param prep List returned by `.prepare_sampling()`.
#' @inheritParams sample_prediction
#' @returns A one-column matrix with one row per (aggregated) reference time
#'   (`prep$max_t` rows). Rows for fully observed reference times are 0 and
#'   the final `prep$n_horizons` rows contain the sampled predicted counts.
#'   It has a single column because `.prepare_sampling()` errors if
#'   `delay_aggregator` returns more than one column.
#' @keywords internal
.draw_prediction <- function(prep, uncertainty_sampler = sample_nb) {
  # If there are no partial reference times, return a zero matrix of the
  # appropriate size (nothing to predict).
  if (prep$n_horizons == 0) {
    return(matrix(0, nrow = prep$max_t, ncol = prep$n_cols))
  }
  draw_pred <- as.matrix(uncertainty_sampler(
    pred = prep$mean_pred,
    uncertainty_params = prep$uncertainty_params_use
  ))

  # Pad with 0s for the fully observed rows, which are before
  # the max_t - n_horizons
  top_matrix <- matrix(0,
    nrow = prep$max_t - prep$n_horizons,
    ncol = prep$n_cols
  )
  draw_pred_agg <- rbind(
    top_matrix,
    draw_pred
  )

  return(draw_pred_agg)
}

#' Resolve the sampling arguments passed via `...` with their defaults
#'
#' Mirrors the arguments of [sample_prediction()] and [sample_nowcast()] so
#'   that unknown arguments still error as they did when `...` was forwarded
#'   to those functions.
#'
#' @inheritParams sample_prediction
#' @returns A list with `uncertainty_sampler`, `ref_time_aggregator` and
#'   `delay_aggregator`.
#' @keywords internal
.sampling_args <- function(uncertainty_sampler = sample_nb,
                           ref_time_aggregator = identity,
                           delay_aggregator = function(x) {
                             return(rowSums(x, na.rm = TRUE))
                           }) {
  return(list(
    uncertainty_sampler = uncertainty_sampler,
    ref_time_aggregator = ref_time_aggregator,
    delay_aggregator = delay_aggregator
  ))
}

#' Generate many draws and bind them into a long data.frame
#'
#' @param draw_fn Function with no arguments returning a single draw.
#' @inheritParams sample_predictions
#' @param reference_dates Vector of reference dates of the reporting triangle.
#' @returns Data.frame with columns `pred_count`, `reference_date` and `draw`.
#' @keywords internal
.draws_to_df <- function(draw_fn, draws, reference_dates) {
  n_dates <- length(reference_dates)
  pred_count_list <- lapply(seq_len(draws), function(i) {
    pred_counts <- draw_fn()
    # If aggregating, we need to pad with NAs
    return(c(rep(NA, n_dates - length(pred_counts)), pred_counts))
  })
  draws_df <- data.frame(
    pred_count = unlist(pred_count_list, use.names = FALSE),
    reference_date = rep(reference_dates, times = draws),
    draw = rep(seq_len(draws), each = n_dates)
  )
  return(draws_df)
}

#' Extract from one matrix only elements that are missing in another
#'
#' @inheritParams sample_predictions
#' @returns Matrix containing the elements from `point_nowcast_matrix` for
#'    only the elements that are missing in `reporting_triangle`
#' @keywords internal
.extract_predictions <- function(point_nowcast_matrix,
                                 reporting_triangle) {
  assert_matrix(point_nowcast_matrix, all.missing = FALSE)
  assert_matrix(reporting_triangle, all.missing = FALSE)
  # Check that the observations are the same
  all_equal <- all(point_nowcast_matrix[!is.na(reporting_triangle)] == reporting_triangle[!is.na(reporting_triangle)]) # nolint
  if (isFALSE(all_equal)) {
    cli_abort(
      message =
        "`reporting_triangle` is not a subset of `point_nowcast_matrix`. Check
        to make sure that the matrix combining predictions and observations
        aligns with the matrix containing only the observed values in the
        reporting triangle. "
    )
  }

  # Convert to plain matrix to avoid validation when setting observed to NA
  pred_mat <- as.matrix(point_nowcast_matrix)
  pred_mat[!is.na(as.matrix(reporting_triangle))] <- NA
  return(pred_mat)
}

#' Combine observed data with a single prediction draw
#'
#' Internally it sums observed counts from the reporting triangle by reference
#' time and adds them to the predicted counts to form a single draw of the
#' nowcast for the final counts by reference time.
#'
#' @param predicted_counts Vector of predicted counts at each reference date.
#'    Note that if using a reference time or delay aggregator function, this
#'    is assumed to have already been aggregated.
#' @inheritParams sample_prediction
#'
#' @returns A vector of predicted counts at each reference date, for all
#'    reference dates in the input `reporting_triangle` (or fewer if using
#'    `ref_time_aggregator`)
#' @family generate_probabilistic_nowcasts
#' @export
#' @examples
#' # Use example data
#' reporting_triangle <- apply_reporting_structure(example_reporting_triangle)
#' pred_counts <- c(10, 20, 30, 40)
#' combine_obs_with_pred(pred_counts, reporting_triangle)
#'
#' # Example with rolling sum
#' if (requireNamespace("zoo", quietly = TRUE)) {
#'   combine_obs_with_pred(pred_counts,
#'     reporting_triangle,
#'     ref_time_aggregator = function(x) zoo::rollsum(x, k = 2, align = "right")
#'   )
#' }
combine_obs_with_pred <- function(
  predicted_counts,
  reporting_triangle,
  ref_time_aggregator = identity,
  delay_aggregator = function(x) rowSums(x, na.rm = TRUE)
) {
  aggr_reporting_triangle <- ref_time_aggregator(reporting_triangle)
  obs_counts_agg <- delay_aggregator(aggr_reporting_triangle)
  return(obs_counts_agg + predicted_counts)
}


#' Get a dataframe of multiple draws of only the predicted elements of the
#'    nowcast vector
#'
#' @param draws Integer indicating the number of draws of the predicted
#'    nowcast vector to generate. Default is `1000`.
#' @param ... Additional arguments passed to `sample_prediction`.
#' @inheritParams sample_prediction
#' @returns Dataframe containing the predicted point nowcast vectors indexed by
#'    predicted count (`pred_count`), reference date (`reference_date`), and
#'    the draw index (`draw`). Returns predictions for all reference dates
#'    in the input `reporting_triangle` (or fewer if using
#'    `ref_time_aggregator`).
#' @family generate_probabilistic_nowcasts
#' @export
#' @examples
#' # Generate point nowcast and uncertainty params from example data
#' data_as_of <- syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
#' rep_tri <- as_reporting_triangle(data_as_of) |>
#'   truncate_to_delay(max_delay = 5) |>
#'   tail(n = 10)
#' point_nowcast_matrix <- estimate_and_apply_delay(rep_tri, n = 10)
#' reporting_triangle <- apply_reporting_structure(rep_tri)
#' uncertainty_params <- estimate_uncertainty_retro(
#'   rep_tri,
#'   n_history_delay = 8,
#'   n_retrospective_nowcasts = 2
#' )
#' nowcast_pred_draws <- sample_predictions(
#'   point_nowcast_matrix,
#'   reporting_triangle,
#'   uncertainty_params,
#'   draws = 5
#' )
#' nowcast_pred_draws
#'
#' # Get nowcast pred draws over rolling sum
#' if (requireNamespace("zoo", quietly = TRUE)) {
#'   nowcast_pred_draws_rolling_df <- sample_predictions(
#'     point_nowcast_matrix,
#'     reporting_triangle,
#'     uncertainty_params,
#'     draws = 5,
#'     ref_time_aggregator = function(x) zoo::rollsum(x, k = 2, align = "right")
#'   )
#'   nowcast_pred_draws_rolling_df
#' }
sample_predictions <- function(
  point_nowcast_matrix,
  reporting_triangle,
  uncertainty_params,
  draws = 1000,
  ...
) {
  assert_integerish(draws, lower = 1)
  reference_dates <- get_reference_dates(reporting_triangle)

  sampling_args <- .sampling_args(...)
  prep <- .prepare_sampling(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    sampling_args$ref_time_aggregator,
    sampling_args$delay_aggregator,
    combine_obs = FALSE
  )
  draws_df <- .draws_to_df(
    function() .draw_prediction(prep, sampling_args$uncertainty_sampler),
    draws = draws,
    reference_dates = reference_dates
  )

  return(draws_df)
}

#' Generate a single draw of a nowcast combining observed and predicted values
#'
#' @inheritParams sample_prediction
#' @returns Vector of predicted counts at each reference date based on combining
#'    the observed counts and the predicted counts for the unobserved elements.
#'    Returns values for all reference dates in the input `reporting_triangle`
#'    (or fewer if using `ref_time_aggregator`).
#' @family generate_probabilistic_nowcasts
#' @export
#' @examples
#' # Generate point nowcast and uncertainty params from example data
#' data_as_of <- syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
#' rep_tri <- as_reporting_triangle(data_as_of) |>
#'   truncate_to_delay(max_delay = 5) |>
#'   tail(n = 10)
#' point_nowcast_matrix <- estimate_and_apply_delay(rep_tri, n = 10)
#' reporting_triangle <- apply_reporting_structure(rep_tri)
#' uncertainty_params <- estimate_uncertainty_retro(
#'   rep_tri,
#'   n_history_delay = 8,
#'   n_retrospective_nowcasts = 2
#' )
#' nowcast_draw <- sample_nowcast(
#'   point_nowcast_matrix,
#'   reporting_triangle,
#'   uncertainty_params
#' )
#' nowcast_draw
sample_nowcast <- function(
  point_nowcast_matrix,
  reporting_triangle,
  uncertainty_params,
  uncertainty_sampler = sample_nb,
  ref_time_aggregator = identity,
  delay_aggregator = function(x) rowSums(x, na.rm = TRUE)
) {
  prep <- .prepare_sampling(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    ref_time_aggregator,
    delay_aggregator,
    combine_obs = TRUE
  )
  # `.draw_prediction()` returns a one-column matrix with one row per
  # (aggregated) reference time: 0 for the fully observed reference times and
  # a sampled predicted count for each partially observed reference time.
  draw_pred_agg <- .draw_prediction(prep, uncertainty_sampler)
  # Add the observed counts (`prep$obs_counts_agg`, a vector with one entry
  # per (aggregated) reference time) to get the nowcast: observed plus
  # predicted. Adding a vector to a one-column matrix returns a one-column
  # matrix.
  draw <- prep$obs_counts_agg + draw_pred_agg
  return(draw)
}

#' Generate multiple draws of a nowcast combining observed and predicted values
#'
#' @inheritParams sample_predictions
#' @param ... Additional arguments passed to `sample_nowcast`.
#' @returns Dataframe containing information for multiple draws with columns
#'  for the reference date (`reference_date`), the predicted counts
#'  (`pred_count`), and the draw number (`draw`). Returns predictions for all
#'  reference dates in the input `reporting_triangle` (or fewer if using
#'  `ref_time_aggregator`).
#' @family generate_probabilistic_nowcasts
#' @export
#' @examples
#' # Generate point nowcast and uncertainty params from example data
#' data_as_of <- syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
#' rep_tri <- as_reporting_triangle(data_as_of) |>
#'   truncate_to_delay(max_delay = 5) |>
#'   tail(n = 10)
#' point_nowcast_matrix <- estimate_and_apply_delay(rep_tri, n = 10)
#' reporting_triangle <- apply_reporting_structure(rep_tri)
#' uncertainty_params <- estimate_uncertainty_retro(
#'   rep_tri,
#'   n_history_delay = 8,
#'   n_retrospective_nowcasts = 2
#' )
#' nowcast_draws <- sample_nowcasts(
#'   point_nowcast_matrix,
#'   reporting_triangle,
#'   uncertainty_params,
#'   draws = 5
#' )
#' nowcast_draws
sample_nowcasts <- function(
  point_nowcast_matrix,
  reporting_triangle,
  uncertainty_params,
  draws = 1000,
  ...
) {
  reference_dates <- get_reference_dates(reporting_triangle)

  sampling_args <- .sampling_args(...)
  prep <- .prepare_sampling(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    sampling_args$ref_time_aggregator,
    sampling_args$delay_aggregator,
    combine_obs = TRUE
  )
  draws_df <- .draws_to_df(
    # Each draw is the observed counts plus a predicted draw
    function() {
      return(
        prep$obs_counts_agg +
          .draw_prediction(prep, sampling_args$uncertainty_sampler)
      )
    },
    draws = draws,
    reference_dates = reference_dates
  )
  return(draws_df)
}
