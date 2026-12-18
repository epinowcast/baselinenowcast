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


  # If there are no partial reference times, return a zero matrix of the
  # appropriate size (nothing to predict).
  if (n_horizons == 0) {
    return(matrix(0, nrow = max_t, ncol = ncol(mean_pred_agg)))
  }
  # Get only the predictions for the partial reference times; ordered by
  # reference time with horizon = 1 being the last entry.

  # Get only the predictions, these are ordered by reference time,
  # so horizon = 0 is last.
  mean_pred <- mean_pred_agg[(max_t - n_horizons + 1):max_t, , drop = FALSE]
  uncertainty_params_use <- tail(uncertainty_params, n = n_horizons)
  draw_pred <- as.matrix(uncertainty_sampler(
    pred = mean_pred,
    uncertainty_params = rev(uncertainty_params_use)
  ))

  # Pad with 0s for the fully observed rows, which are before
  # the max_t - n_horizons. Use the number of columns of the draws, which is
  # one for a single draw but `draws` when called from `sample_predictions()`
  # or `sample_nowcasts()`.
  top_matrix <- matrix(0,
    nrow = max_t - n_horizons,
    ncol = ncol(draw_pred)
  )
  draw_pred_agg <- rbind(
    top_matrix,
    draw_pred
  )

  return(draw_pred_agg)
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
  # A vector, so it is added to every draw (column) of `predicted_counts`
  return(drop(obs_counts_agg) + predicted_counts)
}


#' Get a dataframe of multiple draws of only the predicted elements of the
#'    nowcast vector
#'
#' @param draws Integer indicating the number of draws of the predicted
#'    nowcast vector to generate. Default is `1000`.
#' @param ... Additional arguments passed to [sample_prediction()]: the
#'    `ref_time_aggregator` and `delay_aggregator`.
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
  uncertainty_sampler = sample_nb,
  ...
) {
  assert_integerish(draws, lower = 1)
  reference_dates <- get_reference_dates(reporting_triangle)

  # The deterministic steps in `sample_prediction()` run once; only the
  # sampler is called `draws` times. Returns a matrix with one column per draw.
  pred_draws <- sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    uncertainty_sampler = .repeat_sampler(uncertainty_sampler, draws),
    ...
  )
  draws_df <- .draws_matrix_to_df(pred_draws, reference_dates, draws)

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
  # Generate a single draw of the predictions
  pred_counts <- sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    uncertainty_sampler,
    ref_time_aggregator,
    delay_aggregator
  )

  # Combine with observations
  draw <- combine_obs_with_pred(
    pred_counts,
    reporting_triangle,
    ref_time_aggregator,
    delay_aggregator
  )

  return(draw)
}

#' Generate multiple draws of a nowcast combining observed and predicted values
#'
#' @inheritParams sample_predictions
#' @param ... Additional arguments passed to [sample_prediction()] and
#'    [combine_obs_with_pred()]: the `ref_time_aggregator` and
#'    `delay_aggregator`.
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
  uncertainty_sampler = sample_nb,
  ...
) {
  reference_dates <- get_reference_dates(reporting_triangle)

  # The deterministic steps in `sample_prediction()` run once; only the
  # sampler is called `draws` times. Returns a matrix with one column per draw.
  pred_draws <- sample_prediction(
    point_nowcast_matrix,
    reporting_triangle,
    uncertainty_params,
    uncertainty_sampler = .repeat_sampler(uncertainty_sampler, draws),
    ...
  )
  # Add the observed counts once; they are added to every draw (column)
  nowcast_draws <- combine_obs_with_pred(pred_draws, reporting_triangle, ...)
  draws_df <- .draws_matrix_to_df(nowcast_draws, reference_dates, draws)

  return(draws_df)
}

#' Repeat an uncertainty sampler for multiple draws
#'
#' Creates a sampler that calls the single-draw `uncertainty_sampler`
#'   `draws` times and returns the draws as the columns of a matrix. The
#'   sampler is called once per draw, in order, so the draws are the same as
#'   calling it `draws` times. This lets [sample_prediction()] do its
#'   deterministic steps once while sampling all the draws.
#'
#' @inheritParams sample_predictions
#' @returns A function with arguments `pred` and `uncertainty_params` (the
#'   same arguments as `uncertainty_sampler`) that returns a matrix with one
#'   row per element of `pred` and one column per draw.
#' @keywords internal
.repeat_sampler <- function(uncertainty_sampler, draws) {
  sample_all_draws <- function(pred, uncertainty_params) {
    # A list with one element per draw, each a vector of length `pred`
    draw_list <- lapply(seq_len(draws), function(i) {
      single_draw <- uncertainty_sampler(
        pred = pred,
        uncertainty_params = uncertainty_params
      )
      return(as.vector(single_draw))
    })
    # Rows are the elements of `pred`, columns are the draws
    draws_matrix <- matrix(
      unlist(draw_list),
      nrow = length(pred),
      ncol = draws
    )
    return(draws_matrix)
  }
  return(sample_all_draws)
}

#' Convert a matrix of draws into a long data.frame
#'
#' @param draws_matrix Matrix of draws with one row per (aggregated) reference
#'   time and one column per draw. A one-column matrix is repeated across
#'   `draws` (when there is nothing to predict, no draws are sampled).
#' @param reference_dates Vector of reference dates of the reporting triangle.
#' @inheritParams sample_predictions
#' @returns Data.frame with columns `pred_count`, `reference_date` and `draw`,
#'   ordered by draw and then reference date. If using a `ref_time_aggregator`
#'   that returns fewer reference times, the earliest reference dates are `NA`.
#' @keywords internal
.draws_matrix_to_df <- function(draws_matrix, reference_dates, draws) {
  draws_matrix <- as.matrix(draws_matrix)
  if (ncol(draws_matrix) == 1 && draws > 1) {
    draws_matrix <- draws_matrix[, rep(1, draws), drop = FALSE]
  }
  n_dates <- length(reference_dates)
  # If aggregating, we need to pad with NAs
  padded <- rbind(
    matrix(NA, nrow = n_dates - nrow(draws_matrix), ncol = draws),
    draws_matrix
  )
  draws_df <- data.frame(
    pred_count = as.vector(padded),
    reference_date = rep(reference_dates, times = draws),
    draw = rep(seq_len(draws), each = n_dates)
  )
  return(draws_df)
}
