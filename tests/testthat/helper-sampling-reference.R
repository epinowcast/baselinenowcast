# Reference implementations of the per-draw sampling loop as it was before
# the deterministic work was hoisted out of the loop (#489). Used only to
# check that the refactored functions give identical draws for a fixed seed.

# nolint start: object_usage_linter, cyclocomp_linter
ref_sample_prediction <- function(point_nowcast_matrix,
                                  reporting_triangle,
                                  uncertainty_params,
                                  uncertainty_sampler = sample_nb,
                                  ref_time_aggregator = identity,
                                  delay_aggregator = function(x) {
                                    rowSums(x, na.rm = TRUE)
                                  }) {
  aggr_nowcast <- ref_time_aggregator(point_nowcast_matrix)
  aggr_rt <- ref_time_aggregator(reporting_triangle)
  pred_mat <- as.matrix(aggr_nowcast)
  pred_mat[!is.na(as.matrix(aggr_rt))] <- NA
  n_horizons <- sum(is.na(rowSums(aggr_rt)))
  max_t <- nrow(aggr_nowcast)
  mean_pred_agg <- as.matrix(delay_aggregator(pred_mat))
  if (n_horizons == 0) {
    return(matrix(0, nrow = max_t, ncol = ncol(mean_pred_agg)))
  }
  mean_pred <- mean_pred_agg[(max_t - n_horizons + 1):max_t, , drop = FALSE]
  uncertainty_params_use <- utils::tail(uncertainty_params, n = n_horizons)
  draw_pred <- as.matrix(uncertainty_sampler(
    pred = mean_pred,
    uncertainty_params = rev(uncertainty_params_use)
  ))
  top_matrix <- matrix(0, nrow = max_t - n_horizons, ncol = ncol(mean_pred_agg))
  return(rbind(top_matrix, draw_pred))
}

ref_sample_nowcast <- function(point_nowcast_matrix,
                               reporting_triangle,
                               uncertainty_params,
                               uncertainty_sampler = sample_nb,
                               ref_time_aggregator = identity,
                               delay_aggregator = function(x) {
                                 rowSums(x, na.rm = TRUE)
                               }) {
  pred_counts <- ref_sample_prediction(
    point_nowcast_matrix, reporting_triangle, uncertainty_params,
    uncertainty_sampler, ref_time_aggregator, delay_aggregator
  )
  obs <- delay_aggregator(ref_time_aggregator(reporting_triangle))
  return(obs + pred_counts)
}

ref_sample_draws <- function(draw_fn,
                             point_nowcast_matrix,
                             reporting_triangle,
                             uncertainty_params,
                             draws = 1000,
                             ...) {
  reference_dates <- get_reference_dates(reporting_triangle)
  draws_df_list <- lapply(seq_len(draws), function(i) {
    pred_counts <- draw_fn(
      point_nowcast_matrix, reporting_triangle, uncertainty_params, ...
    )
    pred_counts_padded <- c(
      rep(NA, length(reference_dates) - length(pred_counts)),
      pred_counts
    )
    return(data.frame(
      pred_count = pred_counts_padded,
      reference_date = reference_dates,
      draw = i
    ))
  })
  return(Reduce(rbind, draws_df_list))
}
# nolint end
