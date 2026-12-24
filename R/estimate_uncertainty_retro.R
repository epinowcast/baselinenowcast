#' Estimate uncertainty parameters using retrospective nowcasts
#'
#' @description
#' Estimates uncertainty parameters for nowcasting by creating a series of
#'   retrospective datasets from the input reporting triangle, generating point
#'   nowcasts for those datasets, and calibrating uncertainty parameters based
#'   on retrospective nowcast performance.
#'
#' This function chains the retrospective nowcasting workflow:
#' \enumerate{
#'   \item [truncate_to_rows()] - Create retrospective snapshots
#'   \item [apply_reporting_structures()] - Generate retrospective reporting
#'     triangles
#'   \item [estimate_and_apply_delays()] - Generate point nowcasts
#'   \item [estimate_uncertainty()] - Estimate uncertainty parameters
#' }
#'
#' For full probabilistic nowcasts (uncertainty estimation + sampling), use
#'   [estimate_and_apply_uncertainty()].
#'
#' For more control over individual steps (e.g., custom matrix preparation,
#'   alternative aggregation), use the low-level functions directly.
#'
#' @inheritParams estimate_delay
#' @inheritParams apply_reporting_structures
#' @inheritParams estimate_and_apply_uncertainty
#' @inheritParams estimate_and_apply_delays
#' @inheritParams allocate_reference_times
#' @param ... Additional arguments passed to [estimate_uncertainty()].
#'
#' @returns A numeric vector of uncertainty parameters with length equal to
#'   one less than the number of columns in the reporting triangle, with each
#'   element representing the estimate of the uncertainty parameter for each
#'   horizon. Returns NULL if insufficient data is available for estimation.
#'
#' @family workflow_wrappers
#' @export
#' @importFrom cli cli_abort cli_warn
#'
#' @examples
#' # Create a reporting triangle from syn_nssp_df
#' data_as_of <- syn_nssp_df[syn_nssp_df$report_date <= "2026-04-01", ]
#' rep_tri <- as_reporting_triangle(data_as_of) |>
#'   truncate_to_delay(max_delay = 25)
#'
#' uncertainty_params <- estimate_uncertainty_retro(
#'   rep_tri,
#'   n_history_delay = 30,
#'   n_retrospective_nowcasts = 10
#' )
#' uncertainty_params
estimate_uncertainty_retro <- function(
  reporting_triangle,
  n_history_delay,
  n_retrospective_nowcasts,
  structure = get_reporting_structure(reporting_triangle),
  delay_pmf = NULL,
  validate = TRUE,
  ...,
  n_min_retro_nowcasts = 2
) {
  assert_reporting_triangle(reporting_triangle, validate)

  n_ref_times <- nrow(reporting_triangle)
  min_ref_times_delay <- sum(is.na(rowSums(reporting_triangle))) + 1
  .validate_inputs_uncertainty(
    n_min_delay = min_ref_times_delay,
    n_ref_times = n_ref_times,
    n_history_delay = n_history_delay,
    n_retrospective_nowcasts = n_retrospective_nowcasts,
    n_min_retro_nowcasts = n_min_retro_nowcasts
  )

  trunc_rep_tri_list <- truncate_to_rows(
    reporting_triangle = reporting_triangle,
    n = n_retrospective_nowcasts,
    validate = FALSE
  )

  reporting_triangle_list <- apply_reporting_structures(
    truncated_reporting_triangles = trunc_rep_tri_list,
    structure = structure,
    validate = FALSE
  )

  pt_nowcast_mat_list <- estimate_and_apply_delays(
    retro_reporting_triangles = reporting_triangle_list,
    n = n_history_delay,
    delay_pmf = delay_pmf,
    validate = FALSE
  )

  n_valid_nowcasts <- sum(!vapply(pt_nowcast_mat_list, is.null, logical(1)))
  if (n_valid_nowcasts < n_min_retro_nowcasts) {
    cli_abort(
      message = c(
        "Insufficient successful retrospective nowcasts for uncertainty estimation.", # nolint
        "i" = "At least {n_min_retro_nowcasts} successful retrospective nowcasts are needed to reliably estimate uncertainty.", # nolint
        "x" = "Only {n_valid_nowcasts} out of {n_retrospective_nowcasts} retrospective nowcasts succeeded." # nolint
      )
    )
  }

  if (is.null(pt_nowcast_mat_list) ||
    all(vapply(pt_nowcast_mat_list, is.null, logical(1)))) {
    cli_warn(
      message = c(
        "Insufficient data to generate point nowcasts",
        i = "Returning NULL for uncertainty parameter"
      )
    )
    return(NULL)
  }

  uncertainty_params <- estimate_uncertainty(
    point_nowcast_matrices = pt_nowcast_mat_list,
    truncated_reporting_triangles = trunc_rep_tri_list,
    retro_reporting_triangles = reporting_triangle_list,
    n = n_retrospective_nowcasts,
    validate = FALSE,
    ...
  )

  return(uncertainty_params)
}

#' Validate the specified number of reference times meets the minimum
#'    requirements
#'
#' @param n_ref_times Integer indicating the number of reference times
#'    available.
#' @param n_min_delay Integer indicating minimum number of
#'    reference times needed for delay estimation.
#' @inheritParams estimate_and_apply_uncertainty
#' @inheritParams allocate_reference_times
#' @returns NULL, invisibly
#' @keywords internal
.validate_inputs_uncertainty <- function(n_ref_times,
                                         n_min_delay,
                                         n_history_delay,
                                         n_retrospective_nowcasts,
                                         n_min_retro_nowcasts = 2) {
  assert_integerish(n_ref_times, lower = 0)
  assert_integerish(n_min_delay, lower = 0)
  assert_integerish(n_history_delay, lower = 0)
  assert_integerish(n_retrospective_nowcasts, lower = 0)
  assert_integerish(n_min_retro_nowcasts, lower = 0)

  if (n_ref_times < n_history_delay + n_retrospective_nowcasts) {
    cli_abort(message = c(
      "Insufficient reference times in reporting triangle for specified `n_history_delay` and `n_retrospective_nowcasts`.", # nolint
      "i" = "{n_history_delay + n_retrospective_nowcasts} reference times are specified for delay and uncertainty estimation.", # nolint
      "x" = "Only {n_ref_times} reference times are available in the reporting triangle." # nolint
    ))
  }

  if (n_history_delay < n_min_delay) {
    cli_abort(message = c(
      "Insufficient `n_history_delay`.", # nolint
      "i" = "{n_min_delay} reference times needed for delay estimation.", # nolint
      "x" = "{n_history_delay} reference times were specified." # nolint
    ))
  }

  if (n_retrospective_nowcasts < n_min_retro_nowcasts) {
    cli_abort(message = c(
      "Insufficient `n_retrospective_nowcasts`.", # nolint
      "i" = "{n_min_retro_nowcasts} reference times needed for uncertainty estimation.", # nolint
      "x" = "{n_retrospective_nowcasts} reference times were specified." # nolint
    ))
  }

  return(NULL)
}
