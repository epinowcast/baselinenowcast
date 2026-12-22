# Weekly influenza hospital admissions in Montana with downward revisions

Weekly confirmed influenza hospital admissions in Montana, United
States, reported to the National Healthcare Safety Network (NHSN) during
the 2024-2025 season, indexed by reference week and report week. Montana
has a small population, so counts are low and previously reported counts
are sometimes revised downwards. These downward revisions appear as
negative values in `count`.

For an example of how to nowcast this data while retaining the downward
revisions, see the [downward revisions
article](https://baselinenowcast.epinowcast.org/articles/nhsn_downward_revisions.html).
\# nolint

## Usage

``` r
nhsn_mt_flu_df
```

## Format

A data.frame with 952 rows and 3 columns.

- reference_date:

  Date of the Saturday ending the week of hospital admission, formatted
  as YYYY-MM-DD. Ranges from 2024-11-16 to 2025-08-30.

- report_date:

  Date of the Saturday ending the week of the NHSN release in which the
  counts were reported, formatted as YYYY-MM-DD. Counts are first
  reported in the week after the reference week.

- count:

  Change in the number of admissions for the reference week between the
  release on `report_date` and the previous release. Negative values are
  downward revisions.

## Source

NHSN Hospital Respiratory Data, accessed via the Delphi Epidata API
(<https://cmu-delphi.github.io/delphi-epidata/api/covidcast-signals/nhsn.html>).
\# nolint

## Details

Counts were derived from the cumulative counts in each weekly release of
the preliminary NHSN Hospital Respiratory Data (the
`confirmed_admissions_flu_ew_prelim` signal), as archived by the Delphi
Epidata API, by taking the difference between successive releases for
each reference week. The archive starts with the release in the week
ending 2024-11-23, so only reference weeks with complete release
histories are included. See `data-raw/nhsn_mt_flu.R` in the package
source for the code used to create the dataset.

## See also

Example datasets
[`covid19_data`](https://baselinenowcast.epinowcast.org/dev/reference/covid19_data.md),
[`example_downward_corr_rt`](https://baselinenowcast.epinowcast.org/dev/reference/example_downward_corr_rt.md),
[`example_reporting_triangle`](https://baselinenowcast.epinowcast.org/dev/reference/example_reporting_triangle.md),
[`germany_covid19_hosp`](https://baselinenowcast.epinowcast.org/dev/reference/germany_covid19_hosp.md),
[`nssp_mt_flu_pct_df`](https://baselinenowcast.epinowcast.org/dev/reference/nssp_mt_flu_pct_df.md),
[`syn_nssp_df`](https://baselinenowcast.epinowcast.org/dev/reference/syn_nssp_df.md),
[`syn_nssp_line_list`](https://baselinenowcast.epinowcast.org/dev/reference/syn_nssp_line_list.md)

## Examples

``` r
# Downward revisions
nhsn_mt_flu_df[nhsn_mt_flu_df$count < 0, ]
#>     reference_date report_date count
#> 109     2024-11-30  2025-05-17    -1
#> 226     2024-12-21  2025-05-17    -4
#> 263     2024-12-28  2025-05-17    -8
#> 299     2025-01-04  2025-05-17    -9
#> 327     2025-01-11  2025-03-29    -2
#> 334     2025-01-11  2025-05-17    -5
#> 367     2025-01-18  2025-05-17    -2
#> 400     2025-01-25  2025-05-17    -1
#> 432     2025-02-01  2025-05-17    -6
#> 463     2025-02-08  2025-05-17   -13
#> 493     2025-02-15  2025-05-17   -10
#> 515     2025-02-22  2025-03-29    -5
#> 522     2025-02-22  2025-05-17   -13
#> 543     2025-03-01  2025-03-29    -4
#> 550     2025-03-01  2025-05-17    -5
#> 570     2025-03-08  2025-03-29   -15
#> 577     2025-03-08  2025-05-17    -8
#> 602     2025-03-15  2025-05-17    -7
#> 627     2025-03-22  2025-05-17    -4
#> 651     2025-03-29  2025-05-17    -7
#> 674     2025-04-05  2025-05-17    -1
#> 696     2025-04-12  2025-05-17    -1
#> 717     2025-04-19  2025-05-17    -1
#> 737     2025-04-26  2025-05-17    -3
#> 756     2025-05-03  2025-05-17    -2

# Reporting triangle retaining the downward revisions
rep_tri <- as_reporting_triangle(
  nhsn_mt_flu_df[nhsn_mt_flu_df$report_date <= "2025-04-05", ],
  delays_unit = "weeks"
) |>
  truncate_to_delay(max_delay = 8)
#> ℹ The dataframe contains report dates beyond the final reference date.
#> ℹ Using max_delay = 20 from data
#> ℹ Truncating from max_delay = 20 to 8.
rep_tri
#> Reporting Triangle
#> Delays unit: weeks
#> Reference dates: 2024-11-16 to 2025-03-29
#> Max delay: 8
#> Structure: 2, 1, 1, 1, 1, 1, 1
#> 
#> Showing last 10 of 20 rows
#> 
#>            0   1   2   3  4  5  6  7  8
#> 2025-01-25 0  41  23   3  0  0  0  0  0
#> 2025-02-01 0  83  23   3  0  0  0  0  0
#> 2025-02-08 0 153   4   3  0  0  0  1  0
#> 2025-02-15 0 121  24   8  0  0  6  0 NA
#> 2025-02-22 0 196  12   0  0 -5  0 NA NA
#> 2025-03-01 0 160  20   0 -4  0 NA NA NA
#> 2025-03-08 0 160   0 -15  0 NA NA NA NA
#> 2025-03-15 0   0 113   0 NA NA NA NA NA
#> 2025-03-22 0  81  10  NA NA NA NA NA NA
#> 2025-03-29 0  55  NA  NA NA NA NA NA NA
#> 
#> Use print(x, n_rows = NULL, n_cols = NULL) to see all data
```
