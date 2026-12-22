# Log probability mass function of the Skellam distribution

Computes \\\log p(x) = -(\lambda_1 + \lambda_2) +
\frac{x}{2}\log(\lambda_1/\lambda_2) + \log I\_{\|x\|}(2\sqrt{\lambda_1
\lambda_2})\\, where \\I\_\nu\\ is the modified Bessel function of the
first kind, computed on the log scale with
[`.log_bessel_i()`](https://baselinenowcast.epinowcast.org/dev/reference/dot-log_bessel_i.md).

## Usage

``` r
.dskellam_log(x, lambda1, lambda2)
```

## Arguments

- x:

  Vector of integer values.

- lambda1:

  Vector of rates of the positive Poisson component.

- lambda2:

  Vector of rates of the negative Poisson component.

## Value

Vector of log probabilities.
