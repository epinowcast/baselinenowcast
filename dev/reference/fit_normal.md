# Fit a normal observation model to a vector of observations and expectations

Takes in a vector of observations and a vector of expectations and
returns the maximum likelihood estimate of the variance of a normal
distribution with mean fixed at the expectations, i.e. the mean squared
error \\\hat{\sigma}^2 = \frac{1}{n}\sum_i (x_i - \mu_i)^2\\.

Unlike
[`fit_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_nb.md),
this supports non-integer and negative observations and expectations, so
it can be used to quantify uncertainty when the reporting triangle
contains downward revisions (i.e. negative values) that have not been
removed with
[`preprocess_negative_values()`](https://baselinenowcast.epinowcast.org/dev/reference/preprocess_negative_values.md).
Pair it with
[`sample_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_normal.md)
when generating probabilistic nowcasts. The sampler returns continuous
draws by default; set `rounded = TRUE` for an integer-valued
approximation for count data. The variance estimate is always based on
the continuous normal likelihood, not a rounded-normal likelihood.
Rounding and any subsequent clamping can change the mean and variance of
the generated draws.

Adapted from code written (under an Apache 2.0 license) in the
CDCgov/nowcastNHSN package. Modified from:
<https://github.com/CDCgov/nowcastNHSN/blob/3eba887604fab1194343ae6ebaf29e6590d1248b/R/fit_methods.R>
\#nolint

## Usage

``` r
fit_normal(x, mu)
```

## Arguments

- x:

  Vector of observed values.

- mu:

  Vector of expected values.

## Value

The maximum likelihood estimate of the variance, or `NA` if there are no
pairs of non-missing observations and expectations.

## See also

Observation error estimation functions
[`estimate_uncertainty()`](https://baselinenowcast.epinowcast.org/dev/reference/estimate_uncertainty.md),
[`fit_by_horizon()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_by_horizon.md),
[`fit_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_nb.md),
[`fit_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_skellam.md)

## Examples

``` r
obs <- c(4.2, -2, 10.4)
pred <- c(3.1, -0.5, 11)
var_est <- fit_normal(obs, pred)
var_est
#> [1] 1.273333

# Use as the observation model for each horizon
normal_model <- function(obs, pred) {
  fit_by_horizon(obs, pred, fit_model = fit_normal)
}
normal_model(
  obs = matrix(c(5.2, -1, 8.4, 4, 2, 0), nrow = 3),
  pred = matrix(c(4.2, 0.7, 7.3, 5.2, 3.5, 0.4), nrow = 3)
)
#> [1] 1.700000 1.283333
```
