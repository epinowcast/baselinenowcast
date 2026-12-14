#' Create a `reporting_triangle` object
#'
#' @param data Data to be nowcasted.
#' @param delays_unit Character string specifying the temporal granularity of
#'    the delays. Options are `"days"`, `"weeks"`, `"months"`, `"years"`.
#'    Default is `"days"`.
#' @param ... Additional arguments passed to methods.
#
#' @return  A [reporting_triangle] object
#'
#' @family reporting_triangle
#' @examples
#' # Create a reporting triangle from a data.frame
#' data_as_of_df <- syn_nssp_df[
#'   syn_nssp_df$report_date <= "2026-04-01" &
#'     (syn_nssp_df$report_date - syn_nssp_df$reference_date) <= 25,
#' ]
#' rt <- as_reporting_triangle(data = data_as_of_df)
#' rt
#' @export
as_reporting_triangle <- function(data,
                                  delays_unit = "days",
                                  ...) {
  UseMethod("as_reporting_triangle")
}

#' Create a `reporting_triangle` object from a data.frame
#'
#' This method takes a data.frame containing case counts indexed by reference
#' date and report date and creates a [reporting_triangle] object.
#' See [as_reporting_triangle.matrix()] for other data
#' input options.
#'
#' @param data Data.frame in a long tidy format with counts by reference date
#'    and report date. Must contain the following columns:
#' .    - Column of type `date` or character with the dates of
#'     the primary event occurrence (reference date).
#'    - Column of type `date` or character with the dates of
#'     report of the primary event (report_date).
#'    - Column of numeric or integer indicating the new confirmed counts
#'     pertaining to that reference and report date (count).
#'  Additional columns can be included but will not be used. The input
#'  dataframe for this function must contain only a single strata, there can
#'  be no repeated reference dates and report dates.
#' @inheritParams as_reporting_triangle
#' @param reference_date Character string indicating the name of the
#'    column which represents the reference date, or the date of the primary
#'    event occurrence.
#' @param report_date Character string indicating the name of the
#'    column which represents the date the primary event was reported.
#' @param count Character string indicating the name of the column
#'    containing the number of incident cases on each reference and report date.
#' @param ... Additional arguments not used.
#'
#'
#'
#' @export
#' @return A \code{\link{reporting_triangle}} object
#' @method as_reporting_triangle data.frame
#' @family reporting_triangle
#' @importFrom checkmate check_integerish assert_date
#' @importFrom stats reshape
#' @examples
#' # Filter to reasonable max_delay for faster example
#' data_as_of_df <- syn_nssp_df[
#'   syn_nssp_df$report_date <= "2026-04-01" &
#'     (syn_nssp_df$report_date - syn_nssp_df$reference_date) <= 25,
#' ]
#' as_reporting_triangle(data = data_as_of_df)
as_reporting_triangle.data.frame <- function(
  data,
  delays_unit = "days",
  reference_date = "reference_date",
  report_date = "report_date",
  count = "count",
  ...
) {
  assert_character(reference_date)
  assert_character(report_date)
  assert_character(count)
  assert_delays_unit(delays_unit)
  data <- .rename_cols(data, old_names = c(reference_date, report_date, count))

  .validate_rep_tri_df(data, delays_unit)
  assert_date(data$reference_date)
  assert_date(data$report_date)

  # Compute delay using unit-aware function
  data$delay <- get_delays_from_dates(
    data$report_date,
    data$reference_date,
    delays_unit
  )

  if (!isTRUE(check_integerish(data$delay))) {
    cli_abort(
      message = c(
        "Delays must be integers, detected non-integer time difference between `reference_date` and `report_date` .", # nolint
        "i" = "Check that `delays_unit` is specified correctly." # nolint
      )
    )
  }

  # Compute max_delay from data
  max_delay <- max(data$delay)
  cli_alert_info("Using max_delay = {max_delay} from data")
  reference_dates <- sort(unique(data$reference_date))
  select_data <- data[, c("reference_date", "count", "delay")]
  all_combos <- expand.grid(
    reference_date = reference_dates,
    delay = 0:max_delay
  ) |>
    merge(select_data,
      by = c("reference_date", "delay"),
      all.x = TRUE
    )

  ix <- is.na(all_combos$count)
  max_observable_delay <- get_delays_from_dates(
    rep(max(data$report_date), sum(ix)),
    all_combos$reference_date[ix],
    delays_unit
  )
  all_combos$count[ix] <- ifelse(
    max_observable_delay >= all_combos$delay[ix],
    0, all_combos$count[ix]
  )

  wide_data <- reshape(
    all_combos,
    idvar = "reference_date",
    timevar = "delay",
    v.names = "count",
    direction = "wide"
  )

  # Get only the reporting triangle (remove reference date column)
  rep_tri_mat <- as.matrix(wide_data[, -1])
  dimnames(rep_tri_mat) <- NULL

  rep_tri <- as_reporting_triangle.matrix(
    data = rep_tri_mat,
    reference_dates = reference_dates,
    delays_unit = delays_unit
  )
  return(rep_tri)
}


#' Create a `reporting_triangle` from a matrix
#'
#' This method takes a matrix in the format of a reporting triangle, with rows
#' as reference dates and columns as delays and elements as incident case
#' counts and creates a [reporting_triangle] object.
#' See [as_reporting_triangle.data.frame()] for creating from data frames.
#'
#' @param data Matrix of a reporting triangle where rows are reference times,
#'    columns are delays, and entries are the incident counts.
#'    The number of columns determines the maximum delay.
#' @inheritParams as_reporting_triangle
#' @param reference_dates Vector of Date objects or character strings indicating
#'   the reference dates corresponding to each row of the reporting triangle
#'   matrix (`data`). If NULL (default), dummy dates starting from 1900-01-01
#'   are generated with spacing determined by `delays_unit`.
#' @param ... Additional arguments not used.
#' @export
#' @return A \code{\link{reporting_triangle}} object
#' @method as_reporting_triangle matrix
#' @family reporting_triangle
#' @examples
#' rep_tri_mat <- matrix(
#'   c(
#'     1, 3, 5, 7, 9,
#'     4, 7, 8, 0, NA,
#'     9, 10, 0, NA, NA,
#'     3, 0, NA, NA, NA,
#'     6, NA, NA, NA, NA
#'   ),
#'   nrow = 5,
#'   byrow = TRUE
#' )
#'
#' reference_dates <- seq(
#'   from = as.Date("2025-01-01"),
#'   to = as.Date("2025-01-05"),
#'   by = "day"
#' )
#'
#' # max_delay is inferred from matrix dimensions (4 in this case)
#' rep_tri <- as_reporting_triangle(
#'   data = rep_tri_mat,
#'   reference_dates = reference_dates
#' )
#' rep_tri
as_reporting_triangle.matrix <- function(data,
                                         delays_unit = "days",
                                         reference_dates = NULL,
                                         ...) {
  # Use dummy dates starting from 1900 if no reference_dates provided
  if (is.null(reference_dates)) {
    cli_alert_info(
      "No reference dates provided. Using dummy dates starting from 1900-01-01."
    )
    reference_dates <- seq(
      from = as.Date("1900-01-01"),
      by = delays_unit,
      length.out = nrow(data)
    )
  }

  if (length(reference_dates) != nrow(data)) {
    cli_abort(
      message =
        "Length of `reference_dates` must equal number of rows in `reporting_triangle`" # nolint
    )
  }

  reporting_triangle_obj <- new_reporting_triangle(
    reporting_triangle_matrix = data,
    reference_dates = reference_dates,
    delays_unit = delays_unit
  )

  # Validate the constructed object
  assert_reporting_triangle(reporting_triangle_obj)

  return(reporting_triangle_obj)
}

#' Rename required columns
#'
#' @param data Data.frame with the original column names
#' @param old_names The names of the columns for, in order, reference date,
#'    report date, and count
#' @keywords internal
#' @returns Data.frame with columns renamed
.rename_cols <- function(data,
                         old_names) {
  new_names <- c("reference_date", "report_date", "count")
  col_names <- names(data)
  idx <- match(col_names, old_names)
  col_names[!is.na(idx)] <- new_names[idx[!is.na(idx)]]
  # Check the resulting names rather than the targets, so that swaps (e.g.
  # reference and report date columns named the other way round) are allowed.
  clashing <- unique(col_names[duplicated(col_names)])
  if (length(clashing) > 0) {
    cli_abort(c(
      "Renaming columns would create duplicate column names.",
      i = "`data` already has a column named {.val {clashing}}, which is not the column specified for it. Remove or rename the existing column first." # nolint
    ))
  }
  names(data) <- col_names
  return(data)
}

#' Validate the reporting triangle data.frame
#'
#' @description Checks for duplicate reference date report dates, missing
#'    columns, report dates beyond the final reference date, and missing
#'    combinations of delays and reports.
#'
#' @param data Data.frame in long tidy form with reference dates, report dates,
#'   and case counts, used to create a `reporting_triangle` object.
#' @inheritParams as_reporting_triangle.data.frame
#'
#' @importFrom checkmate assert_data_frame
#' @returns NULL, invisibly
#' @keywords internal
.validate_rep_tri_df <- function(data, delays_unit) {
  assert_data_frame(data)
  required_cols <- c(
    "reference_date",
    "report_date",
    "count"
  )
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    cli_abort(
      message = c(
        "Required columns missing from data",
        "x" = "Missing: {.val {missing_cols}}" # nolint
      )
    )
  }

  dup_pairs <- duplicated(data[, c("reference_date", "report_date")])

  if (any(dup_pairs)) {
    cli_abort(
      message = c(
        "Data contains duplicate `reference_date` and `report_date` combinations", # nolint
        "x" = "Found {sum(dup_pairs)} duplicate pair{?s}", # nolint
        "i" = "Each reference_date and report_date combination should appear only once" # nolint
      )
    )
  }

  if (max(data$report_date) > max(data$reference_date)) {
    cli_alert_info(
      text = "The dataframe contains report dates beyond the final reference date." # nolint
    )
  }

  all_dates_length <- length(seq(
    from = min(data$reference_date),
    to = max(data$reference_date),
    by = {{ delays_unit }}
  ))
  if (all_dates_length != length(unique(data$reference_date))) {
    cli_alert_info(
      text =
        "Data does not contain case counts for all possible reference dates."
    )
  }
  return(NULL)
}
