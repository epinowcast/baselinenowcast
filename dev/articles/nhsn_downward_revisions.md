# Nowcasting with downward revisions: counts and percentages

Surveillance data are not only revised upwards as delayed reports
arrive. Reports can also be revised downwards, for example when
duplicate records are removed or when a facility corrects a previously
submitted count. When the data are stored as incident counts indexed by
reference and report date, a downward revision appears as a negative
count in the reporting triangle.

By default,
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md)
first applies
[`preprocess_negative_values()`](https://baselinenowcast.epinowcast.org/dev/reference/preprocess_negative_values.md),
which redistributes negative increments to earlier delays to obtain
non-negative values. It then quantifies uncertainty using retrospective
nowcast errors and a negative binomial observation model
([`fit_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_nb.md)
and
[`sample_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nb.md)).
The default model supports non-negative integer additions, so the
sampled final count cannot fall below the count already observed after
preprocessing.

If corrections are occasional and small, and the target is an integer
count, redistributing them and using the default negative binomial model
is appropriate. If corrections occur systematically or their timing
matters, retaining them allows the estimated delay pattern and
uncertainty to reflect the frequency and magnitude of downward
revisions.

To retain downward revisions, set `preprocess = NULL` and choose an
observation model that supports negative values:

- **Normal:**
  [`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md)
  with
  [`sample_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_normal.md)
  supports continuous measurements such as rates or percentages. For
  counts, `sample_normal(..., rounded = TRUE)` provides an
  integer-valued approximation; this can be useful when the continuous
  approximation is reasonable, for example at larger counts.
- **Skellam:**
  [`fit_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_skellam.md)
  with
  [`sample_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_skellam.md)
  models integer increments as the difference of two independent Poisson
  random variables. It supports both additions and removals, with a
  constraint linking its mean and variance.

These observation models were adapted from the
[nowcastNHSN](https://github.com/CDCgov/nowcastNHSN) package, which uses
`baselinenowcast` to nowcast hospital admissions reported to the United
States National Healthcare Safety Network (NHSN). See the [mathematical
model
vignette](https://baselinenowcast.epinowcast.org/dev/articles/model_definition.html#alternative-observation-models)
for their definitions.

We use two examples of downward revisions in surveillance data: NHSN
influenza admission counts in Montana and NSSP influenza ED-visit
percentages. In the first example, we compare the default model, a
rounded normal, and a Skellam model for NHSN influenza admission counts
in Montana. In the second example, we use a continuous normal for [NSSP
influenza ED-visit percentages](#percentage-data), where rounding would
discard fractional changes.

## 1 Packages

We use the `baselinenowcast` package, `dplyr` for data-wrangling,
`ggplot2` for plotting, and `scoringutils` to evaluate the nowcasts.

``` r

knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

library(baselinenowcast)
library(dplyr)
library(ggplot2)
library(scoringutils)

# Set a seed so that the probabilistic nowcasts are reproducible
set.seed(123)
```

## 2 Data

### 2.1 Hospital admission counts: NHSN

We use the `nhsn_mt_flu_df` dataset, which contains weekly confirmed
influenza hospital admissions in Montana reported to NHSN during the
2024-2025 season. NHSN publishes the counts every week, and previously
published counts can be revised in later releases. The dataset was
created from the archive of preliminary NHSN releases maintained by the
[Delphi Epidata API](https://cmu-delphi.github.io/delphi-epidata/), by
taking the difference between the counts for each reference week in
successive releases. Both the `reference_date` and `report_date` are the
Saturday ending the week.

``` r

head(nhsn_mt_flu_df)
#>   reference_date report_date count
#> 1     2024-11-16  2024-11-23     4
#> 2     2024-11-16  2024-11-30     0
#> 3     2024-11-16  2024-12-07     0
#> 4     2024-11-16  2024-12-14     0
#> 5     2024-11-16  2024-12-21     0
#> 6     2024-11-16  2024-12-28     0
```

Montana is a state with a small population, so counts are low and
revisions of a few admissions are relatively large. We can see the
downward revisions as the negative values in the `count` column.

``` r

nhsn_mt_flu_df |>
  mutate(delay = as.integer(report_date - reference_date) / 7) |>
  filter(count < 0)
#>    reference_date report_date count delay
#> 1      2024-11-30  2025-05-17    -1    24
#> 2      2024-12-21  2025-05-17    -4    21
#> 3      2024-12-28  2025-05-17    -8    20
#> 4      2025-01-04  2025-05-17    -9    19
#> 5      2025-01-11  2025-03-29    -2    11
#> 6      2025-01-11  2025-05-17    -5    18
#> 7      2025-01-18  2025-05-17    -2    17
#> 8      2025-01-25  2025-05-17    -1    16
#> 9      2025-02-01  2025-05-17    -6    15
#> 10     2025-02-08  2025-05-17   -13    14
#> 11     2025-02-15  2025-05-17   -10    13
#> 12     2025-02-22  2025-03-29    -5     5
#> 13     2025-02-22  2025-05-17   -13    12
#> 14     2025-03-01  2025-03-29    -4     4
#> 15     2025-03-01  2025-05-17    -5    11
#> 16     2025-03-08  2025-03-29   -15     3
#> 17     2025-03-08  2025-05-17    -8    10
#> 18     2025-03-15  2025-05-17    -7     9
#> 19     2025-03-22  2025-05-17    -4     8
#> 20     2025-03-29  2025-05-17    -7     7
#> 21     2025-04-05  2025-05-17    -1     6
#> 22     2025-04-12  2025-05-17    -1     5
#> 23     2025-04-19  2025-05-17    -1     4
#> 24     2025-04-26  2025-05-17    -3     3
#> 25     2025-05-03  2025-05-17    -2     2
```

Most downward revisions are from two releases: one in March 2025, during
the peak of the season, and one in May 2025, which revised the counts
for almost every reference week downwards. NHSN data for a week are
first published in the following week, so all counts are reported with a
delay of at least one week.

``` r

nhsn_mt_flu_df |>
  mutate(delay = as.integer(report_date - reference_date) / 7) |>
  filter(delay <= 8) |>
  ggplot() +
  geom_col(aes(x = reference_date, y = count, fill = factor(delay))) +
  scale_fill_viridis_d(name = "Delay (weeks)") +
  xlab("Reference week") +
  ylab("Admissions") +
  theme_bw()
```

![Weekly influenza admissions in Montana by reference week and delay (in
weeks) between the reference week and the release in which they were
reported. Bars below zero are downward
revisions.](nhsn_downward_revisions_files/figure-html/data-overview-1.png)

Figure 1: Weekly influenza admissions in Montana by reference week and
delay (in weeks) between the reference week and the release in which
they were reported. Bars below zero are downward revisions.

### 2.2 ED-visit percentages: NSSP

The `nssp_mt_flu_pct_df` dataset contains changes to the percentage of
Montana ED visits with an influenza diagnosis during the same season,
using the unsmoothed NSSP signal archived by
[Delphi](https://cmu-delphi.github.io/delphi-epidata/api/covidcast-signals/nssp.html).
For each reference week, the first increment is the initially published
percentage and subsequent increments are differences between successive
releases, measured in **percentage points**. Their sum reconstructs the
published percentage. These increments are stored in the `pct` column,
so we pass `count = "pct"` when creating a reporting triangle. Both
dates are Saturdays ending their respective reference and publication
weeks, rather than exact publication dates.

``` r

head(nssp_mt_flu_pct_df)
#>   reference_date report_date  pct
#> 1     2024-11-02  2024-11-09 0.04
#> 2     2024-11-02  2024-11-16 0.00
#> 3     2024-11-02  2024-11-23 0.00
#> 4     2024-11-02  2024-11-30 0.00
#> 5     2024-11-02  2024-12-07 0.00
#> 6     2024-11-02  2024-12-14 0.00

nssp_mt_flu_pct_df |>
  mutate(delay = as.integer(report_date - reference_date) / 7) |>
  filter(pct < 0) |>
  head()
#>   reference_date report_date   pct delay
#> 1     2024-11-16  2024-12-07 -0.01     3
#> 2     2024-12-07  2025-02-15 -0.01    10
#> 3     2024-12-14  2024-12-28 -0.01     2
#> 4     2025-02-01  2025-04-26 -0.02    12
#> 5     2025-02-01  2025-05-10 -0.01    14
#> 6     2025-02-01  2025-07-26 -0.01    25
```

Percentages can be revised downwards when either the number of influenza
visits or the total number of ED visits changes. Unlike the admissions
data, these increments include fractional changes that need to be
retained during preprocessing and uncertainty estimation. We will use a
continuous normal model for this example, because rounding would discard
small changes and neither the negative binomial nor Skellam supports
non-integer increments.

## 3 Nowcasting from a single nowcast date

For hospital admissions, we’ll nowcast as of the release on April 5th,
2025, a week after the March release with downward revisions. For
ED-visit percentages, we use April 12th, 2025, when two of the weeks
still being nowcast were subsequently revised downwards. We use a
maximum delay of 8 weeks for both datasets. Because there are only 21
weeks of admissions data before its nowcast date, we use 2.5 times the
maximum delay (20 reference weeks) for training via the `scale_factor`
argument, rather than the default of 3. We use the same training
settings for the percentage example.

``` r

nowcast_date <- as.Date("2025-04-05")
pct_nowcast_date <- as.Date("2025-04-12")
max_delay <- 8
scale_factor <- 2.5

rep_tri <- nhsn_mt_flu_df |>
  filter(report_date <= nowcast_date) |>
  as_reporting_triangle(delays_unit = "weeks") |>
  truncate_to_delay(max_delay = max_delay)
#> ℹ The dataframe contains report dates beyond the final reference date.
#> ℹ Using max_delay = 20 from data
#> ℹ Truncating from max_delay = 20 to 8.
summary(rep_tri)
#> Reporting Triangle Summary
#> Dimensions: 20 x 9
#> Reference period: 2024-11-16 to 2025-03-29
#> Max delay: 8 weeks
#> Structure: 2, 1, 1, 1, 1, 1, 1
#> Most recent complete date: 2025-02-08 (161 cases)
#> Dates requiring nowcast: 7 (complete: 13)
#> Rows with negatives: 3
#> Zeros: 111 (73% of non-NA values)
#> Zeros per row summary:
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    1.00    3.75    6.50    5.55    7.25    8.00
#> 
#> Mean delay summary (complete rows):
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   1.000   1.000   1.067   1.173   1.246   2.038
#> 
#> 99% quantile delay (complete rows):
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   1.000   1.000   2.000   2.231   3.000   5.000

pct_rep_tri <- nssp_mt_flu_pct_df |>
  filter(report_date <= pct_nowcast_date) |>
  as_reporting_triangle(delays_unit = "weeks", count = "pct") |>
  truncate_to_delay(max_delay = max_delay)
#> ℹ The dataframe contains report dates beyond the final reference date.
#> ℹ Using max_delay = 23 from data
#> ℹ Truncating from max_delay = 23 to 8.
summary(pct_rep_tri)
#> Reporting Triangle Summary
#> Dimensions: 23 x 9
#> Reference period: 2024-11-02 to 2025-04-05
#> Max delay: 8 weeks
#> Structure: 2, 1, 1, 1, 1, 1, 1
#> Most recent complete date: 2025-02-15 (7.53 cases)
#> Dates requiring nowcast: 7 (complete: 16)
#> Rows with negatives: 3
#> Zeros: 98 (54.7% of non-NA values)
#> Zeros per row summary:
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   1.000   2.000   4.000   4.261   6.000   8.000
#> 
#> Mean delay summary (complete rows):
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   1.000   1.137   1.166   1.314   1.274   2.050
#> 
#> 99% quantile delay (complete rows):
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   1.000   2.000   3.000   2.812   3.250   6.000
```

We can print the most recent rows of each reporting triangle. The
missing values in the bottom right are the yet-to-be-reported increments
that we nowcast, and the negative values are downward revisions.

``` r

tail(rep_tri)
#> Reporting Triangle
#> Delays unit: weeks
#> Reference dates: 2025-02-22 to 2025-03-29
#> Max delay: 8
#> Structure: 2, 1, 1, 1, 1, 1
#> 
#>            0   1   2   3  4  5  6  7  8
#> 2025-02-22 0 196  12   0  0 -5  0 NA NA
#> 2025-03-01 0 160  20   0 -4  0 NA NA NA
#> 2025-03-08 0 160   0 -15  0 NA NA NA NA
#> 2025-03-15 0   0 113   0 NA NA NA NA NA
#> 2025-03-22 0  81  10  NA NA NA NA NA NA
#> 2025-03-29 0  55  NA  NA NA NA NA NA NA
tail(pct_rep_tri)
#> Reporting Triangle
#> Delays unit: weeks
#> Reference dates: 2025-03-01 to 2025-04-05
#> Max delay: 8
#> Structure: 2, 1, 1, 1, 1, 1
#> 
#>            0    1    2    3    4    5    6  7  8
#> 2025-03-01 0 5.60 0.37 0.06 0.04 0.01 0.02 NA NA
#> 2025-03-08 0 4.03 0.32 0.08 0.03 0.03   NA NA NA
#> 2025-03-15 0 2.84 0.10 0.01 0.02   NA   NA NA NA
#> 2025-03-22 0 1.78 0.01 0.02   NA   NA   NA NA NA
#> 2025-03-29 0 1.41 0.11   NA   NA   NA   NA NA NA
#> 2025-04-05 0 0.68   NA   NA   NA   NA   NA NA NA
```

### 3.1 Default settings for admission counts

First we generate an admissions nowcast with the default settings, which
redistribute the negative values to earlier delays before estimating the
delay and uncertainty. We do not use this workflow for the ED-visit
percentages, because the negative binomial model requires integer
observations.

``` r

nowcast_nb <- baselinenowcast(
  rep_tri,
  scale_factor = scale_factor,
  draws = 1000
)
#> ℹ Negative values detected in reporting triangle and will be corrected
```

### 3.2 Retaining downward revisions in admission counts

If we skip the preprocessing step with `preprocess = NULL`, the
estimated delay distribution can include negative entries, and the past
nowcast errors used to estimate uncertainty can be negative. The
negative binomial model does not support negative values, so
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md)
errors.

``` r

baselinenowcast(
  rep_tri,
  scale_factor = scale_factor,
  preprocess = NULL,
  draws = 1000
)
#> Error in `fit_model()`:
#> ! Negative values detected in observations for uncertainty estimation
#> ✖ fit_nb() requires non-negative integer observations
#> ℹ Consider using preprocess_negative_values() on the reporting triangle if
#>   appropriate
#> ℹ Alternatively, to model downward corrections, use an observation model that
#>   supports negative values, such as fit_normal() or fit_skellam()
```

Because we want to account for potential downward revisions in the
nowcast, we pass an observation model that supports negative values. We
first use a normal model as a simple approximation for these counts,
rounding the sampled increments to retain integer values. We then
compare a Skellam model, which models integer additions and removals
directly.

The `uncertainty_model` argument takes a function of the matrices of
past observations (`obs`) and predictions (`pred`). We create this
function by passing the desired fitting function to the `fit_model`
argument of
[`fit_by_horizon()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_by_horizon.md).
Instead of the default `uncertainty_sampler = sample_nb`, we pass a
function of predictions (`pred`) and estimated uncertainty parameters
(`uncertainty_params`) that calls
[`sample_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_normal.md)
with `rounded = TRUE`. The default `rounded = FALSE` is intended for
continuous measurements.

``` r

sample_normal_rounded <- function(pred, uncertainty_params) {
  return(sample_normal(pred, uncertainty_params, rounded = TRUE))
}

nowcast_normal <- baselinenowcast(
  rep_tri,
  scale_factor = scale_factor,
  preprocess = NULL,
  draws = 1000,
  uncertainty_model = function(obs, pred) {
    return(fit_by_horizon(obs, pred, fit_model = fit_normal))
  },
  uncertainty_sampler = sample_normal_rounded
)
```

The Skellam distribution requires the variance to be greater than the
absolute value of the mean, so that both of the underlying Poisson rates
are positive. The variance is estimated from past nowcast errors and can
be too small relative to the absolute value of a current prediction. For
example, during a sharp rise after a quiet period, the predicted number
still to be reported can exceed the variance estimated from the earlier,
smaller nowcast errors. By default
[`sample_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_skellam.md)
errors in this case, and setting `robust = TRUE` instead widens the
variance to the smallest valid value.

``` r

nowcast_skellam <- baselinenowcast(
  rep_tri,
  scale_factor = scale_factor,
  preprocess = NULL,
  draws = 1000,
  uncertainty_model = function(obs, pred) {
    return(fit_by_horizon(obs, pred, fit_model = fit_skellam))
  },
  uncertainty_sampler = function(pred, uncertainty_params) {
    return(sample_skellam(pred, uncertainty_params, robust = TRUE))
  }
)
```

### 3.3 Retaining fractional changes in ED-visit percentages

We also set `preprocess = NULL` for the percentage reporting triangle to
retain downward revisions. The default preprocessing would also keep the
fractional increments, but would redistribute the downward revisions to
earlier delays. We use the same
[`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md)
variance estimator as for admission counts, but pass `sample_normal`
directly to retain its default `rounded = FALSE`. This changes the
sampling step, while keeping the same horizon-specific fitting
interface.

``` r

set.seed(123)

nowcast_pct <- baselinenowcast(
  pct_rep_tri,
  scale_factor = scale_factor,
  preprocess = NULL,
  draws = 1000,
  uncertainty_model = function(obs, pred) {
    return(fit_by_horizon(obs, pred, fit_model = fit_normal))
  },
  uncertainty_sampler = sample_normal
)
```

### 3.4 Bounding final totals

The normal and Skellam models can generate negative yet-to-be-reported
increments, so a draw can result in a final total outside the target’s
plausible range. For admissions we impose a lower bound of zero; for
ED-visit percentages we impose bounds of \\\[0, 100\]\\. We apply these
bounds as a post-processing step on the draws returned by
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md),
after the sampled increments have been combined with the observations,
so downward revisions are retained. They are not arguments to
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md),
which does not impose any bounds; they are application-specific choices.

``` r

summary(nowcast_skellam$pred_count)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  -95.00    6.00   69.00   80.46  142.00  214.00
summary(nowcast_pct$pred_count)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>  -4.046   0.340   2.580   2.850   4.498   7.570

nowcast_normal <- mutate(nowcast_normal, pred_count = pmax(pred_count, 0))
nowcast_skellam <- mutate(nowcast_skellam, pred_count = pmax(pred_count, 0))
nowcast_pct <- mutate(nowcast_pct, pred_count = pmin(pmax(pred_count, 0), 100))

summary(nowcast_skellam$pred_count)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>     0.0     6.0    69.0    80.6   142.0   214.0
summary(nowcast_pct$pred_count)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>   0.000   0.340   2.580   2.864   4.498   7.570
```

Bounding the draws introduces probability mass at a boundary and can
change the mean and interval endpoints of the predictive distribution.
Setting negative admission totals to zero generally increases the mean
relative to the unbounded draws; for percentages the effect also depends
on the upper bound. It does not make the fitted observation model a
bounded distribution, so we recommend evaluating its effect for each
surveillance target.

### 3.5 Comparing with available and eventual reports

For each dataset, we compare the nowcasts to the values eventually
reported within the maximum delay of 8 weeks and to the values available
as of its nowcast date. Black points show the eventual values and
dark-red crosses show the values available when nowcasting.

#### 3.5.1 Hospital admission counts

As the central estimate, we show the point nowcast. It supplies the mean
parameter of the underlying observation model and is not affected by
rounding or bounding the draws, so it can differ from the mean of the
rounded or bounded draws. The normal and Skellam nowcasts share the same
point nowcast, because both use the reporting triangle without
preprocessing. The point nowcast for the negative binomial model differs
slightly, because preprocessing changes the estimated delay
distribution.

``` r

eval_data <- nhsn_mt_flu_df |>
  filter(report_date - reference_date <= 7 * max_delay) |>
  group_by(reference_date) |>
  summarise(final_count = sum(count))

initial_data <- nhsn_mt_flu_df |>
  filter(report_date <= nowcast_date) |>
  group_by(reference_date) |>
  summarise(initial_count = sum(count))

point_preprocessed <- baselinenowcast(
  rep_tri,
  scale_factor = scale_factor,
  output_type = "point"
)
#> ℹ Negative values detected in reporting triangle and will be corrected
point_not_preprocessed <- baselinenowcast(
  rep_tri,
  scale_factor = scale_factor,
  preprocess = NULL,
  output_type = "point"
)

point_nowcasts <- bind_rows(
  mutate(point_preprocessed, model = "Negative binomial (preprocessed)"),
  mutate(point_not_preprocessed, model = "Normal"),
  mutate(point_not_preprocessed, model = "Skellam")
) |>
  select(model, reference_date, point_nowcast = pred_count)

nowcasts <- bind_rows(
  mutate(nowcast_nb, model = "Negative binomial (preprocessed)"),
  mutate(nowcast_normal, model = "Normal"),
  mutate(nowcast_skellam, model = "Skellam")
)

nowcast_summary <- nowcasts |>
  filter(nowcast) |>
  group_by(model, reference_date) |>
  summarise(
    q5 = quantile(pred_count, 0.05),
    q25 = quantile(pred_count, 0.25),
    q75 = quantile(pred_count, 0.75),
    q95 = quantile(pred_count, 0.95),
    .groups = "drop"
  ) |>
  left_join(point_nowcasts, by = c("model", "reference_date")) |>
  left_join(eval_data, by = "reference_date") |>
  left_join(initial_data, by = "reference_date")
```

``` r

ggplot(nowcast_summary, aes(x = reference_date)) +
  geom_ribbon(aes(ymin = q5, ymax = q95, fill = "90% PI"), alpha = 0.3) +
  geom_ribbon(aes(ymin = q25, ymax = q75, fill = "50% PI"), alpha = 0.3) +
  geom_line(aes(y = point_nowcast, colour = "Point nowcast")) +
  geom_point(aes(y = final_count, colour = "Eventually reported")) +
  geom_point(
    aes(y = initial_count, colour = "Available at nowcast date"),
    shape = 4, size = 3
  ) +
  scale_fill_manual(
    name = "Prediction intervals",
    values = c("90% PI" = "steelblue", "50% PI" = "steelblue4")
  ) +
  scale_colour_manual(
    name = NULL,
    values = c(
      "Point nowcast" = "steelblue",
      "Eventually reported" = "black",
      "Available at nowcast date" = "darkred"
    ),
    breaks = c(
      "Point nowcast",
      "Eventually reported",
      "Available at nowcast date"
    )
  ) +
  guides(colour = guide_legend(override.aes = list(
    linetype = c("solid", "blank", "blank"),
    shape = c(NA, 16, 4),
    size = c(0.5, 1.5, 3)
  ))) +
  scale_y_continuous(
    transform = "log1p",
    breaks = c(0, 5, 25, 50, 100, 200)
  ) +
  facet_wrap(~model, ncol = 1) +
  xlab("Reference week") +
  ylab("Admissions") +
  theme_bw()
```

![Nowcasts of weekly influenza admissions in Montana as of April 5th,
2025, for the reference weeks that were still being reported. Lines show
the point nowcast, and ribbons show the 50% and 90% prediction intervals
of the bounded draws. Points show counts eventually reported within 8
weeks and crosses show counts available as of the nowcast date. All
panels share the same log(y + 1)
axis.](nhsn_downward_revisions_files/figure-html/single-nowcast-1.png)

Figure 2: Nowcasts of weekly influenza admissions in Montana as of April
5th, 2025, for the reference weeks that were still being reported. Lines
show the point nowcast, and ribbons show the 50% and 90% prediction
intervals of the bounded draws. Points show counts eventually reported
within 8 weeks and crosses show counts available as of the nowcast date.
All panels share the same log(y + 1) axis.

The prediction intervals from the normal and Skellam models are wider
than those from the negative binomial model, and extend below the counts
already reported, reflecting the possibility of downward revisions. For
the most recent week, the intervals reach zero. This reflects large
retrospective errors at a horizon of one week, including upward and
downward revisions. The normal distribution is symmetric before
bounding, whereas the Skellam need not be: its skewness depends on the
two Poisson rates. In contrast, the negative binomial model cannot
produce final counts below those already observed after preprocessing;
its right skew can also place much of its probability below its mean.

#### 3.5.2 ED-visit percentages

For the percentage nowcast, we show the median and the 50% and 90%
prediction intervals of the bounded continuous draws alongside the
available and eventual percentages. As with admission counts, the
observed values are obtained by summing increments across report dates
for each reference week.

``` r

pct_final <- nssp_mt_flu_pct_df |>
  filter(report_date - reference_date <= 7 * max_delay) |>
  group_by(reference_date) |>
  summarise(final_pct = sum(pct))

pct_initial <- nssp_mt_flu_pct_df |>
  filter(report_date <= pct_nowcast_date) |>
  group_by(reference_date) |>
  summarise(initial_pct = sum(pct))

pct_summary <- nowcast_pct |>
  filter(nowcast) |>
  group_by(reference_date) |>
  summarise(
    median = median(pred_count),
    q5 = quantile(pred_count, 0.05),
    q25 = quantile(pred_count, 0.25),
    q75 = quantile(pred_count, 0.75),
    q95 = quantile(pred_count, 0.95),
    .groups = "drop"
  ) |>
  left_join(pct_final, by = "reference_date") |>
  left_join(pct_initial, by = "reference_date")
```

``` r

ggplot(pct_summary, aes(x = reference_date)) +
  geom_ribbon(aes(ymin = q5, ymax = q95, fill = "90% PI"), alpha = 0.3) +
  geom_ribbon(aes(ymin = q25, ymax = q75, fill = "50% PI"), alpha = 0.3) +
  geom_line(aes(y = median, colour = "Median")) +
  geom_point(aes(y = final_pct, colour = "Eventually reported")) +
  geom_point(
    aes(y = initial_pct, colour = "Available at nowcast date"),
    shape = 4, size = 3
  ) +
  scale_fill_manual(
    name = "Prediction intervals",
    values = c("90% PI" = "steelblue", "50% PI" = "steelblue4")
  ) +
  scale_colour_manual(
    name = NULL,
    values = c(
      Median = "steelblue",
      "Eventually reported" = "black",
      "Available at nowcast date" = "darkred"
    ),
    breaks = c("Median", "Eventually reported", "Available at nowcast date")
  ) +
  guides(colour = guide_legend(override.aes = list(
    linetype = c("solid", "blank", "blank"),
    shape = c(NA, 16, 4),
    size = c(0.5, 1.5, 3)
  ))) +
  xlab("Reference week") +
  ylab("ED visits with influenza (%)") +
  theme_bw()
```

![Nowcast of Montana influenza ED-visit percentages as of April 12th,
2025. The line is the median and the ribbons show the 50% and 90%
prediction intervals after bounding final percentages to \[0, 100\].
Black points show the percentages eventually reported within 8 weeks;
dark-red crosses show the percentages available as of the nowcast
date.](nhsn_downward_revisions_files/figure-html/percentage-nowcast-1.png)

Figure 3: Nowcast of Montana influenza ED-visit percentages as of April
12th, 2025. The line is the median and the ribbons show the 50% and 90%
prediction intervals after bounding final percentages to \[0, 100\].
Black points show the percentages eventually reported within 8 weeks;
dark-red crosses show the percentages available as of the nowcast date.

The weeks ending March 1st and March 8th were each revised down by 0.01
percentage points; these changes are small relative to the scale of the
figure. The continuous draws retain fractional percentages while
allowing totals to fall below the percentage already reported.

## 4 Evaluating across nowcast dates

A single nowcast date does not tell us how well an observation model
performs. We evaluate both examples retrospectively, comparing the three
workflows for admission counts and checking the accuracy and interval
coverage of the continuous normal workflow for percentages. The scores
have different units across the two surveillance targets and should not
be compared directly.

### 4.1 Hospital admission counts

We repeat the nowcasts each week from April 5th to June 14th, 2025,
which includes the May release with downward revisions, and score them
against the counts eventually reported within the maximum delay using
the continuous ranked probability score (CRPS) and the coverage of the
50% and 90% prediction intervals. Over this period the weekly counts
fall from around 100 admissions to close to zero, so we compute the CRPS
and bias on the log scale, \\\log(y + 1)\\, rather than on the natural
scale. This stops the scores being dominated by the weeks with the
highest counts, and approximately evaluates the predicted relative
change rather than the absolute counts. For more information on the
implications of scoring epidemiological forecasts on transformed scales,
see [Bosse et
al.](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1011393),
and see the [evaluation
article](https://baselinenowcast.epinowcast.org/dev/articles/evaluation_example.md)
for more details on evaluating nowcasts.

``` r

set.seed(123)

uncertainty_models <- list(
  "Negative binomial (preprocessed)" = list(
    preprocess = preprocess_negative_values,
    uncertainty_model = fit_by_horizon,
    uncertainty_sampler = sample_nb
  ),
  Normal = list(
    preprocess = NULL,
    uncertainty_model = function(obs, pred) {
      return(fit_by_horizon(obs, pred, fit_model = fit_normal))
    },
    uncertainty_sampler = sample_normal_rounded
  ),
  Skellam = list(
    preprocess = NULL,
    uncertainty_model = function(obs, pred) {
      return(fit_by_horizon(obs, pred, fit_model = fit_skellam))
    },
    uncertainty_sampler = function(pred, uncertainty_params) {
      return(sample_skellam(pred, uncertainty_params, robust = TRUE))
    }
  )
)

run_nowcast <- function(nowcast_date, model_name) {
  model <- uncertainty_models[[model_name]]
  rep_tri <- nhsn_mt_flu_df |>
    filter(report_date <= nowcast_date) |>
    as_reporting_triangle(delays_unit = "weeks") |>
    truncate_to_delay(max_delay = max_delay)
  nowcast <- baselinenowcast(
    rep_tri,
    scale_factor = scale_factor,
    draws = 1000,
    preprocess = model$preprocess,
    uncertainty_model = model$uncertainty_model,
    uncertainty_sampler = model$uncertainty_sampler
  )
  forecast <- as_forecast_sample(
    nowcast,
    latest_obs = eval_data,
    observed = "final_count",
    model = model_name
  )
  forecast$nowcast_date <- nowcast_date
  return(forecast)
}

nowcast_dates <- seq(
  from = as.Date("2025-04-05"),
  to = as.Date("2025-06-14"),
  by = "week"
)
settings <- expand.grid(
  nowcast_date = nowcast_dates,
  model_name = names(uncertainty_models),
  stringsAsFactors = FALSE
)
forecasts <- suppressMessages(
  lapply(seq_len(nrow(settings)), function(i) {
    return(run_nowcast(settings$nowcast_date[i], settings$model_name[i]))
  })
) |>
  lapply(as.data.frame) |>
  bind_rows() |>
  as_forecast_sample(
    forecast_unit = c("model", "nowcast_date", "reference_date"),
    observed = "observed",
    predicted = "predicted",
    sample_id = "sample_id"
  )
```

Before scoring, we set negative final draws to zero, as we did for the
single nowcast date (see [Bounding final
totals](#negative-total-counts)). This also puts all values in the
domain of \\\log(y + 1)\\. This does not change the negative binomial
nowcasts, which are never negative. We use the same bounded predictions
for all scores and coverage estimates.

``` r

forecasts_bounded <- forecasts |>
  as.data.frame() |>
  mutate(predicted = pmax(predicted, 0)) |>
  as_forecast_sample(
    forecast_unit = c("model", "nowcast_date", "reference_date")
  )

forecasts_log <- transform_forecasts(
  forecasts_bounded,
  fun = log_shift, offset = 1, append = FALSE
)

scores <- forecasts_log |>
  score(metrics = get_metrics(forecasts_log, select = c("crps", "bias"))) |>
  summarise_scores(by = "model")

coverage <- forecasts_bounded |>
  as_forecast_quantile(probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) |>
  get_coverage(by = "model") |>
  filter(interval_range %in% c(50, 90)) |>
  distinct(model, interval_range, interval_coverage) |>
  tidyr::pivot_wider(
    names_from = interval_range,
    values_from = interval_coverage,
    names_prefix = "coverage_"
  )

left_join(scores, coverage, by = "model")
#>                               model       crps      bias coverage_50
#>                              <char>      <num>     <num>       <num>
#> 1: Negative binomial (preprocessed) 0.08078626 0.2216234   0.5714286
#> 2:                           Normal 0.17344496 0.1231299   0.7792208
#> 3:                          Skellam 0.17148517 0.1206623   0.7792208
#>    coverage_90
#>          <num>
#> 1:   0.6363636
#> 2:   0.8441558
#> 3:   0.8441558
```

After bounding, interval coverage is unaffected by the strictly
increasing log transform, so we calculate coverage on the bounded counts
directly.

Over these nowcast dates, the negative binomial workflow has the lowest
log-scale CRPS and its 50% prediction intervals cover approximately 57%
of observations. However, its 90% intervals cover only about 64%, so it
underestimates the chance of large revisions. The normal and Skellam
workflows each have 90% interval coverage of approximately 84%, closer
to the intended level. Their 50% intervals both cover about 78%,
indicating that these central intervals are too wide. They also show
less tendency to overpredict (bias closer to zero) in this comparison,
in which downward revisions have been retained. Neither observation
model is best on all measures here. Which trade-off is preferable
depends on how the nowcasts are used, and we recommend evaluating the
observation models on your own data before choosing one.

### 4.2 ED-visit percentages

We repeat the continuous normal workflow for the same weekly nowcast
dates, April 5th to June 14th, 2025, and evaluate it against
`pct_final`. Each nowcast uses only the percentage releases available on
that date, with the same training settings and explicit bounds of \\\[0,
100\]\\. Here we calculate CRPS on the original percentage scale, so it
measures error in percentage points, and also report bias and interval
coverage.

``` r

set.seed(123)

pct_forecasts <- suppressMessages(
  lapply(seq_along(nowcast_dates), function(i) {
    evaluation_date <- nowcast_dates[i]
    triangle <- nssp_mt_flu_pct_df |>
      filter(report_date <= evaluation_date) |>
      as_reporting_triangle(delays_unit = "weeks", count = "pct") |>
      truncate_to_delay(max_delay = max_delay)
    nowcast <- baselinenowcast(
      triangle,
      scale_factor = scale_factor,
      preprocess = NULL,
      draws = 1000,
      uncertainty_model = function(obs, pred) {
        return(fit_by_horizon(obs, pred, fit_model = fit_normal))
      },
      uncertainty_sampler = sample_normal
    ) |>
      mutate(pred_count = pmin(pmax(pred_count, 0), 100))
    forecast <- as_forecast_sample(
      nowcast,
      latest_obs = pct_final,
      observed = "final_pct",
      model = "Normal (ED-visit percentages)"
    )
    forecast$nowcast_date <- evaluation_date
    return(as.data.frame(forecast))
  })
) |>
  bind_rows() |>
  as_forecast_sample(
    forecast_unit = c("model", "nowcast_date", "reference_date"),
    observed = "observed",
    predicted = "predicted",
    sample_id = "sample_id"
  )

pct_scores <- pct_forecasts |>
  score(metrics = get_metrics(pct_forecasts, select = c("crps", "bias"))) |>
  summarise_scores(by = "model")

pct_coverage <- pct_forecasts |>
  as_forecast_quantile(probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) |>
  get_coverage(by = "model") |>
  filter(interval_range %in% c(50, 90)) |>
  distinct(model, interval_range, interval_coverage) |>
  tidyr::pivot_wider(
    names_from = interval_range,
    values_from = interval_coverage,
    names_prefix = "coverage_"
  )

left_join(pct_scores, pct_coverage, by = "model")
#>                            model       crps       bias coverage_50 coverage_90
#>                           <char>      <num>      <num>       <num>       <num>
#> 1: Normal (ED-visit percentages) 0.02531879 0.06776623   0.8961039    0.987013
```

Over this period, the continuous normal workflow has a CRPS of about
0.025 percentage points. Its 50% and 90% intervals cover approximately
90% and 99% of observations, respectively, indicating that the
predictive intervals are too wide. Supporting fractional changes and
downward revisions is therefore only part of choosing a useful
observation model; its uncertainty also needs to be appropriate for the
target and reporting process. Lower CRPS indicates smaller predictive
error in percentage points, while interval coverage can be compared to
the nominal 50% and 90% levels. Use these measures to assess calibration
and compare other observation models suitable for continuous
surveillance data.

## 5 Practical considerations

### 5.1 Choosing between the observation models

The normal and Skellam models use the point prediction for the mean of
the yet-to-be-reported component and estimate a variance from past
nowcast errors at each horizon. Choose a continuous normal for
non-integer measurements, or consider a rounded normal as an
approximation for counts. The Skellam provides integer-valued additions
and removals directly but requires its variance to exceed the absolute
mean with the implementation used here. These differences matter
especially at low counts, where rounding, skewness, and the variance
constraint can have a substantial effect. The preprocessing choice and
the treatment of final totals also affect performance: the
admission-count comparison evaluates complete workflows, rather than
isolating only the observation distributions. For ED-visit percentages,
preserving fractional increments rules out the count models used here;
its retrospective evaluation instead checks whether the continuous
normal workflow gives useful uncertainty intervals on that target. Both
examples show why the measurement scale, revision pattern, and
predictive performance should guide the choice of model and bounds.

### 5.2 Robust sampling from the Skellam model

As shown above,
[`sample_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_skellam.md)
errors if the variance is not greater than the absolute value of the
prediction. This can be a useful signal that the variance estimated from
past nowcasts is not appropriate for the current prediction, so
`robust = FALSE` is the default. Setting `robust = TRUE` widens the
variance only where needed and preserves the mean.
