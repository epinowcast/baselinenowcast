# Package index

## High-level interface

Functions most users will interact with for typical nowcasting
workflows.

### Reporting triangle data structures

Functions for creating, converting, and validating reporting triangle
objects from matrices or data frames.

- [`as.data.frame(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as.data.frame.reporting_triangle.md)
  : Convert reporting_triangle to data.frame

- [`as.matrix(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as.matrix.reporting_triangle.md)
  : Convert reporting_triangle to plain matrix

- [`as_ChainLadder_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/as_ChainLadder_triangle.md)
  : Convert reporting_triangle to ChainLadder triangle format

- [`as_reporting_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/as_reporting_triangle.md)
  :

  Create a `reporting_triangle` object

- [`as_reporting_triangle(`*`<data.frame>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as_reporting_triangle.data.frame.md)
  :

  Create a `reporting_triangle` object from a data.frame

- [`as_reporting_triangle(`*`<matrix>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as_reporting_triangle.matrix.md)
  :

  Create a `reporting_triangle` from a matrix

- [`as_reporting_triangle(`*`<tbl_pubdate>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as_reporting_triangle.tbl_pubdate.md)
  : Convert reviser vintages to reporting_triangle format

- [`as_reporting_triangle(`*`<triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as_reporting_triangle.triangle.md)
  : Convert ChainLadder triangle to reporting_triangle format

- [`as_reviser_vintages()`](https://baselinenowcast.epinowcast.org/dev/reference/as_reviser_vintages.md)
  : Convert reporting_triangle to reviser vintages format

- [`assert_reporting_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/assert_reporting_triangle.md)
  :

  Assert validity of `reporting_triangle` objects

- [`get_delays_from_dates()`](https://baselinenowcast.epinowcast.org/dev/reference/get_delays_from_dates.md)
  : Compute delays between report dates and reference dates

- [`get_delays_unit()`](https://baselinenowcast.epinowcast.org/dev/reference/get_delays_unit.md)
  : Get delays unit from a reporting triangle

- [`get_max_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/get_max_delay.md)
  : Get maximum delay from reporting_triangle

- [`get_mean_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/get_mean_delay.md)
  : Get mean delay for each row of reporting_triangle

- [`get_quantile_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/get_quantile_delay.md)
  : Get quantile delay for each row of reporting_triangle

- [`get_reference_dates()`](https://baselinenowcast.epinowcast.org/dev/reference/get_reference_dates.md)
  : Get reference dates from reporting_triangle

- [`get_report_dates()`](https://baselinenowcast.epinowcast.org/dev/reference/get_report_dates.md)
  : Compute report dates from reference dates and delays

- [`get_reporting_structure()`](https://baselinenowcast.epinowcast.org/dev/reference/get_reporting_structure.md)
  : Get reporting structure from a reporting triangle

- [`head(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/head.reporting_triangle.md)
  : Get first rows of a reporting_triangle

- [`is_reporting_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/is_reporting_triangle.md)
  : Check if an object is a reporting_triangle

- [`new_reporting_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/new_reporting_triangle.md)
  :

  Class constructor for `reporting_triangle` objects

- [`print(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/print.reporting_triangle.md)
  : Print a reporting_triangle object

- [`reporting_triangle-class`](https://baselinenowcast.epinowcast.org/dev/reference/reporting_triangle-class.md)
  [`reporting_triangle`](https://baselinenowcast.epinowcast.org/dev/reference/reporting_triangle-class.md)
  : Reporting Triangle Object

- [`` `[`( ``*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/sub-.reporting_triangle.md)
  : Subset reporting_triangle objects

- [`` `[<-`( ``*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/subset-.reporting_triangle.md)
  : Subset assignment for reporting_triangle objects

- [`summary(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/summary.reporting_triangle.md)
  : Summarize a reporting_triangle object

- [`tail(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/tail.reporting_triangle.md)
  : Get last rows of a reporting_triangle

- [`truncate_to_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/truncate_to_delay.md)
  : Truncate reporting triangle to a specific maximum delay

- [`truncate_to_quantile()`](https://baselinenowcast.epinowcast.org/dev/reference/truncate_to_quantile.md)
  : Truncate reporting_triangle to quantile-based maximum delay

- [`validate_reporting_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/validate_reporting_triangle.md)
  : Validate a reporting_triangle object

### Nowcast data frames

The main nowcasting interface. Functions for creating and validating
nowcast data frame objects containing point or probabilistic nowcast
results.

- [`as_forecast_point(`*`<baselinenowcast_df>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as_forecast_point.baselinenowcast_df.md)
  :

  Convert a `baselinenowcast_df` object to a `forecast_point` object

- [`as_forecast_sample(`*`<baselinenowcast_df>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/as_forecast_sample.baselinenowcast_df.md)
  :

  Convert a `baselinenowcast_df` object to a `forecast_sample` object

- [`assert_baselinenowcast_df()`](https://baselinenowcast.epinowcast.org/dev/reference/assert_baselinenowcast_df.md)
  :

  Assert validity of `baselinenowcast_df` objects

- [`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md)
  : Generate a nowcast

- [`baselinenowcast(`*`<data.frame>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.data.frame.md)
  : Create a dataframe of nowcast results from a dataframe of cases
  indexed by reference date and report date

- [`baselinenowcast(`*`<reporting_triangle>`*`)`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.reporting_triangle.md)
  : Create a dataframe of nowcast results from a single reporting
  triangle

- [`baselinenowcast_df-class`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast_df-class.md)
  [`baselinenowcast_df`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast_df-class.md)
  : Nowcast Data.frame Object

- [`new_baselinenowcast_df()`](https://baselinenowcast.epinowcast.org/dev/reference/new_baselinenowcast_df.md)
  : Combine data from a nowcast dataframe, strata, and reference dates

### Workflow wrappers

High-level wrapper functions that combine multiple steps for end-to-end
nowcasting workflows.

- [`allocate_reference_times()`](https://baselinenowcast.epinowcast.org/dev/reference/allocate_reference_times.md)
  : Allocate training volume based on combination of defaults and
  user-specified values for training volume for delay and uncertainty
  estimation.
- [`estimate_and_apply_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_and_apply_delay.md)
  : Estimate and apply delay from a reporting triangle
- [`estimate_and_apply_delays()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_and_apply_delays.md)
  : Estimate and apply delays to generate retrospective nowcasts
- [`estimate_and_apply_uncertainty()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_and_apply_uncertainty.md)
  : Estimate and apply uncertainty to a point nowcast matrix
- [`estimate_uncertainty_retro()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_uncertainty_retro.md)
  : Estimate uncertainty parameters using retrospective nowcasts

## Lower-level components

Modular functions for building custom nowcasting workflows and advanced
use cases.

### Estimate delay distributions

Functions for estimating empirical delay distributions from reporting
triangles.

- [`estimate_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_delay.md)
  : Estimate a delay distribution from a reporting triangle
- [`preprocess_negative_values()`](https://baselinenowcast.epinowcast.org/dev/reference/preprocess_negative_values.md)
  : Preprocess negative values in the reporting triangle

### Generate retrospective data

Functions for creating retrospective reporting triangles by truncating
and generating incomplete data structures for validation and uncertainty
estimation.

- [`apply_reporting_structure()`](https://baselinenowcast.epinowcast.org/dev/reference/apply_reporting_structure.md)
  : Apply reporting structure to generate a single retrospective
  reporting triangle
- [`apply_reporting_structures()`](https://baselinenowcast.epinowcast.org/dev/reference/apply_reporting_structures.md)
  : Apply reporting structures to generate retrospective reporting
  triangles
- [`truncate_to_date()`](https://baselinenowcast.epinowcast.org/dev/reference/truncate_to_date.md)
  : Truncate reporting triangle to a reference date
- [`truncate_to_row()`](https://baselinenowcast.epinowcast.org/dev/reference/truncate_to_row.md)
  : Truncate reporting triangle by removing a specified number of the
  last rows
- [`truncate_to_rows()`](https://baselinenowcast.epinowcast.org/dev/reference/truncate_to_rows.md)
  : Truncate reporting triangle by removing bottom rows

### Generate point nowcasts

Functions for applying delay distributions to incomplete reporting data
to generate point nowcast estimates.

- [`apply_delay()`](https://baselinenowcast.epinowcast.org/dev/reference/apply_delay.md)
  : Apply the delay to generate a point nowcast

### Estimate observation error

Functions for estimating observation error parameters from retrospective
nowcast performance to quantify uncertainty.

- [`estimate_uncertainty()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_uncertainty.md)
  : Estimate uncertainty parameters
- [`fit_by_horizon()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_by_horizon.md)
  : Helper function that fits its each column of the matrix (horizon) to
  an observation model.
- [`fit_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_nb.md)
  : Fit a negative binomial to a vector of observations and expectations
- [`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md)
  : Fit a normal observation model to a vector of observations and
  expectations
- [`fit_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_skellam.md)
  : Fit a Skellam observation model to a vector of observations and
  expectations

### Generate probabilistic nowcasts

Functions for generating probabilistic nowcasts by combining point
estimates with uncertainty quantification from observation error models.

- [`combine_obs_with_pred()`](https://baselinenowcast.epinowcast.org/dev/reference/combine_obs_with_pred.md)
  : Combine observed data with a single prediction draw
- [`sample_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nb.md)
  : Sample from negative binomial model given a set of predictions
- [`sample_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_normal.md)
  : Sample from a normal model given a set of predictions
- [`sample_nowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcast.md)
  : Generate a single draw of a nowcast combining observed and predicted
  values
- [`sample_nowcasts()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcasts.md)
  : Generate multiple draws of a nowcast combining observed and
  predicted values
- [`sample_prediction()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_prediction.md)
  : Get a draw of only the predicted elements of the nowcast vector
- [`sample_predictions()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_predictions.md)
  : Get a dataframe of multiple draws of only the predicted elements of
  the nowcast vector
- [`sample_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_skellam.md)
  : Sample from a Skellam model given a set of predictions

## Data

Example datasets included with the package.

- [`example_downward_corr_rt`](https://baselinenowcast.epinowcast.org/dev/reference/example_downward_corr_rt.md)
  : Example reporting triangle with downward corrections
- [`example_reporting_triangle`](https://baselinenowcast.epinowcast.org/dev/reference/example_reporting_triangle.md)
  : Simple example reporting triangle for demonstrations
- [`germany_covid19_hosp`](https://baselinenowcast.epinowcast.org/dev/reference/germany_covid19_hosp.md)
  **\[deprecated\]** : Incident COVID-19 hospitalisations indexed by the
  date of positive test (reference date) and report date from Germany in
  2021 and 2022.
- [`nhsn_mt_flu_df`](https://baselinenowcast.epinowcast.org/dev/reference/nhsn_mt_flu_df.md)
  : Weekly influenza hospital admissions in Montana with downward
  revisions
- [`nssp_mt_flu_pct_df`](https://baselinenowcast.epinowcast.org/dev/reference/nssp_mt_flu_pct_df.md)
  : Weekly revisions to influenza ED-visit percentages in Montana
- [`syn_nssp_df`](https://baselinenowcast.epinowcast.org/dev/reference/syn_nssp_df.md)
  : Synthetic data containing daily case counts by reference and report
  date
- [`syn_nssp_line_list`](https://baselinenowcast.epinowcast.org/dev/reference/syn_nssp_line_list.md)
  : A synthetic dataset resembling line-list (each row is a patient)
  data from the United States' National Syndromic Surveillance System
  (NSSP) accessed via the Essence platform. All entries are synthetic,
  formatted to look as close to the real raw data as possible.
