# Fit a Skellam observation model to a vector of observations and expectations

Takes in a vector of observations and a vector of expectations and
estimates the variance of a Skellam distribution with mean fixed at the
expectations. A Skellam random variable is the difference of two
independent Poisson random variables, \\X = Y_1 - Y_2\\, \\Y_k \sim
\mathrm{Poisson}(\lambda_k)\\, so it takes integer values that can be
negative.

With the mean fixed at \\\mu = \lambda_1 - \lambda_2\\, the variance
\\\sigma^2 = \lambda_1 + \lambda_2\\ is shared across observations,
giving \\\lambda_1 = (\mu + \sigma^2)/2\\ and \\\lambda_2 = (\sigma^2 -
\mu)/2\\. Both rates must be positive, so the estimate satisfies
\\\sigma^2 \> \max_i \|\mu_i\|\\.

Unlike
[`fit_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_nb.md),
this supports negative observations and expectations, so it can be used
to quantify uncertainty when the reporting triangle contains downward
revisions (i.e. negative values) that have not been removed with
[`preprocess_negative_values()`](https://baselinenowcast.epinowcast.org/dev/reference/preprocess_negative_values.md).
Pair it with
[`sample_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_skellam.md)
when generating probabilistic nowcasts. The Skellam is most suitable for
low counts where downward revisions are common.

Adapted from code written (under an Apache 2.0 license) in the
CDCgov/nowcastNHSN package. Modified from:
<https://github.com/CDCgov/nowcastNHSN/blob/3eba887604fab1194343ae6ebaf29e6590d1248b/R/fit_methods.R>
\#nolint

## Usage

``` r
fit_skellam(x, mu, method = c("mle", "mom"))
```

## Arguments

- x:

  Vector of observed values.

- mu:

  Vector of expected values.

- method:

  Character string indicating the estimation method. Either `"mle"`
  (default) for maximum likelihood estimation or `"mom"` for the method
  of moments estimate (the mean squared error, equivalent to
  [`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md)).

## Value

The estimate of the variance, or `NA` if there are no pairs of
non-missing observations and expectations.

## See also

Observation error estimation functions
[`estimate_uncertainty()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_uncertainty.md),
[`fit_by_horizon()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_by_horizon.md),
[`fit_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_nb.md),
[`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md)

## Examples

``` r
obs <- c(4, -2, 10, 3)
pred <- c(3.1, -0.5, 11, 2.4)
var_est <- fit_skellam(obs, pred)
var_est
#> [1] 11.01004

# Method of moments estimate
fit_skellam(obs, pred, method = "mom")
#> [1] 1.105

# Use as the observation model for each horizon
skellam_model <- function(obs, pred) {
  fit_by_horizon(obs, pred, fit_model = fit_skellam)
}
skellam_model(
  obs = matrix(c(5, -1, 8, 4, 2, 0), nrow = 3),
  pred = matrix(c(4.2, 0.7, 7.3, 5.2, 3.5, 0.4), nrow = 3)
)
#> [1] 7.310051 5.210065
```
