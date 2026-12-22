# Sample from a normal model given a set of predictions

Draws from a normal distribution with mean `pred` and variance
`uncertainty_params`. By default, draws are continuous, suitable for
non-integer measurements such as percentages. Set `rounded = TRUE` to
round draws to the nearest integer for count data. Unlike
[`sample_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nb.md),
draws can be negative, so this sampler can represent downward
corrections. Use with uncertainty parameters estimated with
[`fit_normal()`](https://baselinenowcast.epinowcast.org/dev/reference/fit_normal.md).

To use rounding as the `uncertainty_sampler` in
[`baselinenowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/baselinenowcast.md)
or
[`sample_nowcasts()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcasts.md),
pass a two-argument function, e.g.
`function(pred, uncertainty_params) sample_normal(pred, uncertainty_params, rounded = TRUE)`.

Adapted from code written (under an Apache 2.0 license) in the
CDCgov/nowcastNHSN package. Modified from:
<https://github.com/CDCgov/nowcastNHSN/blob/3eba887604fab1194343ae6ebaf29e6590d1248b/R/sample_methods.R>
\#nolint

## Usage

``` r
sample_normal(pred, uncertainty_params, rounded = FALSE)
```

## Arguments

- pred:

  Vector of predictions.

- uncertainty_params:

  Vector of uncertainty parameters, here the variances of the normal
  distribution.

- rounded:

  Logical indicating whether to round draws to the nearest integer.
  Default is `FALSE`, which returns continuous draws.

## Value

`sampled_pred` Object of the same dimensions as `pred` representing a
single draw from the normal distribution, optionally rounded, with the
specified `uncertainty params`.

## See also

Probabilistic nowcast generation functions
[`combine_obs_with_pred()`](https://baselinenowcast.epinowcast.org/dev/reference/combine_obs_with_pred.md),
[`sample_nb()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nb.md),
[`sample_nowcast()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcast.md),
[`sample_nowcasts()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_nowcasts.md),
[`sample_prediction()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_prediction.md),
[`sample_predictions()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_predictions.md),
[`sample_skellam()`](https://baselinenowcast.epinowcast.org/dev/reference/sample_skellam.md)

## Examples

``` r
pred <- c(3.2, -1.4)
sampled_preds <- sample_normal(pred,
  uncertainty_params = c(4, 9)
)
sampled_preds
#> [1]  5.284211 -4.131777

# Rounded draws for count data
sample_normal(pred, uncertainty_params = c(4, 9), rounded = TRUE)
#> [1]  3 -4
```
