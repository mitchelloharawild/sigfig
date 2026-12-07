
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sigfig <a href="https://pkg.mitchelloharawild.com/sigfig/"><img src="man/figures/logo.svg" align="right" height="139" alt="sigfig website" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/mitchelloharawild/sigfig/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mitchelloharawild/sigfig/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

sigfig provides numbers that know how precisely they are known. Each
element of a `sigfig` vector pairs a value with its precision, given as
significant figures or decimal places, which is used in three ways:

- Values are displayed exactly as their precision describes.
- Arithmetic follows the rules for significant figures: adding keeps the
  fewest decimal places, so `3.2 + 4.12` is `7.3`, and multiplying keeps
  the fewest significant figures, so `1.5 * 0.25` is `0.38`.
- The full value is kept in calculations, so rounding error does not
  accumulate.

A `sigfig` vector is an ordinary double vector with the decimal places
in an attribute, so it can be used as plain numbers, even without the
package installed. The decimal places are stored with run-length
encoding using ALTREP, so repeating the same precision across millions
of numbers uses almost no extra memory, and calculations work on the
runs rather than on every element.

## Installation

You can install the released version of sigfig from CRAN with:

``` r
install.packages("sigfig")
```

And the development version from
[GitHub](https://github.com/mitchelloharawild/sigfig) with:

``` r
# install.packages("pak")
pak::pak("mitchelloharawild/sigfig")
```

## Usage

The second argument of `sigfig()` is the significant figures, like
`signif()`.

``` r
library(sigfig)

sigfig(c(3.14159, 1234.567, 0.0012345), 3)
#> <sigfig[3]>
#> [1]    3.14    1230 0.00123
```

Precision can also be given as decimal places, like `round()`, so
negative values count powers of ten. It can differ throughout a vector.

``` r
sigfig(1234.567, dp = c(2, 0, -2, NA))
#> <sigfig[4]>
#> [1]  1234.57     1235     1200 1234.567
```

Addition and subtraction keep the fewest decimal places of their inputs,
but the full value is kept.

``` r
x <- sigfig(3.2, dp = 1)
y <- sigfig(4.12, dp = 2)

x + y
#> <sigfig[1]>
#> [1] 7.3
as.double(x + y)
#> [1] 7.32
```

Multiplication and division keep the fewest significant figures. Plain
numbers are exact, so they scale the precision without limiting it.

``` r
sigfig(1.5, 2) * sigfig(0.25, 2)
#> <sigfig[1]>
#> [1] 0.38
x * 1000
#> <sigfig[1]>
#> [1] 3200
sigfig(0.01, dp = 2) * 100
#> <sigfig[1]>
#> [1] 1
```

Functions follow the textbook rules too, such as logarithms having as
many decimal places as their argument has significant figures, and
reductions such as `sum()` keep the fewest decimal places of all of
their elements.

``` r
log10(sigfig(1234, 4))
#> <sigfig[1]>
#> [1] 3.0913
sum(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#> <sigfig[1]>
#> [1] 6.8
```

The precision of a vector is given by `get_sf()` and `get_dp()`, and the
decimal places are stored in runs, which are shown by `dp_runs()`.

``` r
get_sf(x + y)
#> [1] 2
dp_runs(sigfig(rep(1.5, 1e6), dp = 1))
#>   dp  length
#> 1  1 1000000
```

See `vignette("sigfig")` for the details of display, comparison, and how
the precision is stored.

## Caveats

- The rules for significant figures approximate how uncertainty
  propagates, rather than tracking it. For full error propagation see
  the errors and quantities packages.
- `sigfig` vectors can’t have names or dimensions, and functions which
  dispatch on their first argument, such as `c(1, x)`, give plain
  numbers. So do `var()`, `sd()`, `IQR()`, `cor()` and `ifelse()`, which
  aren’t generic: use `sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))`
  to give the result a precision.
