# Give sampled values the same dimensions as the predictions

Give sampled values the same dimensions as the predictions

## Usage

``` r
.match_pred_dims(sampled_pred, pred)
```

## Arguments

- sampled_pred:

  Vector of sampled values.

- pred:

  Vector of predictions.

## Value

`sampled_pred` with the `dim` and `dimnames` of `pred` if `pred` is a
matrix, otherwise unchanged.
