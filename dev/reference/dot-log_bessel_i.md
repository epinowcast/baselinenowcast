# Log of the modified Bessel function of the first kind

Computes \\\log I\_\nu(z)\\ using the exponentially scaled
[`besselI()`](https://rdrr.io/r/base/Bessel.html). Where this underflows
to zero, which happens when \\\nu\\ is large relative to \\z\\ (e.g. a
large count with a small expected value) or when \\z \> 10^5\\, the
uniform asymptotic expansion is used instead, \$\$\log I\_\nu(z) \approx
r + \nu \log\frac{z}{\nu + r} - \frac{1}{2}\log(2\pi r) + \log\left(1 +
\frac{3 - 5\nu^2/r^2}{24 r} \right),\$\$ with \\r = \sqrt{\nu^2 +
z^2}\\.

## Usage

``` r
.log_bessel_i(z, nu)
```

## Arguments

- z:

  Vector of non-negative arguments.

- nu:

  Vector of non-negative orders.

## Value

Vector of \\\log I\_\nu(z)\\.
