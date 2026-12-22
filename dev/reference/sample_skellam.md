# Sample from a Skellam model given a set of predictions

Draws from a Skellam distribution with mean `pred` and variance
`uncertainty_params`, as the difference of two Poisson draws, \\X =
Y_1 - Y_2\\, with rates \\\lambda_1 = (\mu + \sigma^2)/2\\ and
\\\lambda_2 = (\sigma^2 - \mu)/2\\. Draws are integers that can be
negative, so this sampler can represent downward corrections. Use with
uncertainty parameters estimated with
[`fit_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_skellam.md).

Both rates must be positive, which requires the variance to be greater
than the absolute value of the prediction. This can be violated when the
variance is estimated from past nowcasts with smaller predictions. By
default this raises an error. Setting `robust = TRUE` instead widens the
variance of the affected predictions to the smallest valid value, which
preserves the mean.

To use `robust = TRUE` as the `uncertainty_sampler` in
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md)
or
[`sample_nowcasts()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcasts.md),
pass it in a function, e.g.
`function(pred, uncertainty_params) sample_skellam(pred, uncertainty_params, robust = TRUE)`.

Adapted from code written (under an Apache 2.0 license) in the
CDCgov/nowcastNHSN package. Modified from:
<https://github.com/CDCgov/nowcastNHSN/blob/3eba887604fab1194343ae6ebaf29e6590d1248b/R/sample_methods.R>
\#nolint

## Usage

``` r
sample_skellam(pred, uncertainty_params, robust = FALSE)
```

## Arguments

- pred:

  Vector of predictions.

- uncertainty_params:

  Vector of uncertainty parameters, here the variances of the Skellam
  distribution.

- robust:

  Logical indicating whether to widen variances that are not greater
  than the absolute value of the prediction so that sampling succeeds.
  Default is `FALSE`, which raises an error instead.

## Value

`sampled_pred` Object of the same dimensions as `pred` representing a
single draw from the Skellam distribution with the specified
`uncertainty params`.

## See also

Probabilistic nowcast generation functions
[`combine_obs_with_pred()`](https://baselinenowcast.epinowcast.org/dev/reference/combine_obs_with_pred.md),
[`sample_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nb.md),
[`sample_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_normal.md),
[`sample_nowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcast.md),
[`sample_nowcasts()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcasts.md),
[`sample_prediction()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_prediction.md),
[`sample_predictions()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_predictions.md)

## Examples

``` r
pred <- c(3.2, -1.4)
sampled_preds <- sample_skellam(pred,
  uncertainty_params = c(5, 9)
)
sampled_preds
#> [1]  7 -7

# Widen invalid variances rather than error
sample_skellam(pred, uncertainty_params = 2, robust = TRUE)
#> [1] 4 0
```
