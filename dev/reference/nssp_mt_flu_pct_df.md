# Weekly revisions to influenza ED-visit percentages in Montana

Percentages of emergency department (ED) visits with an influenza
discharge diagnosis in Montana, reported by the National Syndromic
Surveillance Program (NSSP) during the 2024-2025 season. Successive
published percentages are differenced into percentage-point increments.
Negative increments represent downward revisions, which can arise from
changes to the number of influenza visits or total ED visits.

## Usage

``` r
nssp_mt_flu_pct_df
```

## Format

A data.frame with 1,283 rows and 3 columns.

- reference_date:

  Saturday ending the week of ED visits.

- report_date:

  Saturday ending the week of publication. This is a weekly index
  derived from the archive issue week, not the exact publication date.

- pct:

  Numeric change in the published percentage, in percentage points,
  including the initial report. Summing successive increments for a
  reference week reconstructs its published percentage.

## Source

NSSP ED-visit percentages, accessed via the Delphi Epidata API
(<https://cmu-delphi.github.io/delphi-epidata/api/covidcast-signals/nssp.html>).
\# nolint

## Details

The unsmoothed `pct_ed_visits_influenza` signal is extracted for
reference weeks 202444-202535 and issue weeks 202445-202545. The first
reference week ends on 2024-11-02 and the last on 2025-08-30. The
dataset retains fractional increments and downward revisions. Use a
continuous observation model such as
[`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md)
with
[`sample_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_normal.md)
when nowcasting these data. The default
[`preprocess_negative_values()`](https://baselinenowcast.epinowcast.org/dev/reference/preprocess_negative_values.md)
redistributes downward revisions to earlier delays while keeping
fractional values; use `preprocess = NULL` in
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md)
to retain them instead. The `pct` column contains percentage-point
increments, not percentages to be averaged across report dates. Pass
`count = "pct"` to
[`as_reporting_triangle()`](https://baselinenowcast.epinowcast.org/dev/reference/as_reporting_triangle.md)
to use it as the observed values. See `data-raw/nssp_mt_flu_pct.R` for
extraction and reconstruction checks.

## See also

Example datasets
[`covid19_data`](https://baselinenowcast.epinowcast.org/dev/reference/covid19_data.md),
[`example_downward_corr_rt`](https://baselinenowcast.epinowcast.org/dev/reference/example_downward_corr_rt.md),
[`example_reporting_triangle`](https://baselinenowcast.epinowcast.org/dev/reference/example_reporting_triangle.md),
[`germany_covid19_hosp`](https://baselinenowcast.epinowcast.org/dev/reference/germany_covid19_hosp.md),
[`nhsn_mt_flu_df`](https://baselinenowcast.epinowcast.org/dev/reference/nhsn_mt_flu_df.md),
[`syn_nssp_df`](https://baselinenowcast.epinowcast.org/dev/reference/syn_nssp_df.md),
[`syn_nssp_line_list`](https://baselinenowcast.epinowcast.org/dev/reference/syn_nssp_line_list.md)

## Examples

``` r
# Downward revisions in percentage points
nssp_mt_flu_pct_df[nssp_mt_flu_pct_df$pct < 0, ]
#>      reference_date report_date   pct
#> 101      2024-11-16  2024-12-07 -0.01
#> 247      2024-12-07  2025-02-15 -0.01
#> 285      2024-12-14  2024-12-28 -0.01
#> 582      2025-02-01  2025-04-26 -0.02
#> 584      2025-02-01  2025-05-10 -0.01
#> 595      2025-02-01  2025-07-26 -0.01
#> 613      2025-02-08  2025-03-15 -0.01
#> 615      2025-02-08  2025-03-29 -0.01
#> 619      2025-02-08  2025-04-26 -0.01
#> 620      2025-02-08  2025-05-03 -0.01
#> 631      2025-02-08  2025-07-19 -0.01
#> 655      2025-02-15  2025-04-26 -0.01
#> 691      2025-02-22  2025-05-03 -0.01
#> 699      2025-02-22  2025-06-28 -0.02
#> 723      2025-03-01  2025-04-19 -0.01
#> 728      2025-03-01  2025-05-24 -0.01
#> 756      2025-03-08  2025-04-19 -0.01
#> 841      2025-03-22  2025-09-20 -0.01
#> 948      2025-04-19  2025-08-02 -0.01
#> 1161     2025-06-28  2025-07-19 -0.01

# Create a reporting triangle from the percentage-point increments
as_reporting_triangle(
  nssp_mt_flu_pct_df,
  delays_unit = "weeks",
  count = "pct"
)
#> ℹ The dataframe contains report dates beyond the final reference date.
#> ℹ Using max_delay = 53 from data
#> Reporting Triangle
#> Delays unit: weeks
#> Reference dates: 2024-11-02 to 2025-08-30
#> Max delay: 53
#> Structure: 11, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
#> 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1
#> 
#> Showing last 10 of 44 rows
#> Showing first 10 of 54 columns
#> 
#>            0    1 2     3    4 5 6 7 8 9
#> 2025-06-28 0 0.05 0 -0.01 0.02 0 0 0 0 0
#> 2025-07-05 0 0.09 0  0.00 0.00 0 0 0 0 0
#> 2025-07-12 0 0.02 0  0.00 0.00 0 0 0 0 0
#> 2025-07-19 0 0.01 0  0.00 0.00 0 0 0 0 0
#> 2025-07-26 0 0.09 0  0.00 0.00 0 0 0 0 0
#> 2025-08-02 0 0.07 0  0.00 0.00 0 0 0 0 0
#> 2025-08-09 0 0.00 0  0.01 0.00 0 0 0 0 0
#> 2025-08-16 0 0.05 0  0.00 0.00 0 0 0 0 0
#> 2025-08-23 0 0.04 0  0.00 0.00 0 0 0 0 0
#> 2025-08-30 0 0.07 0  0.01 0.00 0 0 0 0 0
#> 
#> Use print(x, n_rows = NULL, n_cols = NULL) to see all data
```
