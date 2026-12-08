# sigfig

sigfig provides numbers that know how precisely they are known. Each
element of a `sigfig` vector pairs a value with its precision, given as
significant figures or decimal places, which is used in three ways:

- Values are displayed exactly as their precision describes.
- Arithmetic follows the rules for significant figures: adding keeps the
  fewest decimal places, so `3.2 + 4.12` is `7.3`, and multiplying keeps
  the fewest significant figures, so `1.5 * 0.25` is `0.38`.
- Digits hidden beyond the precision never change what a result means,
  while the full value is kept where it can’t (such as in
  multiplication), so rounding error does not accumulate.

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

The second argument of
[`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
is the significant figures, like
[`signif()`](https://rdrr.io/r/base/Round.html).

``` r

library(sigfig)

sigfig(c(3.14159, 1234.567, 0.0012345), 3)
#> <sigfig[3]>
#> [1]    3.14    1230 0.00123
```

Precision can also be given as decimal places, like
[`round()`](https://rdrr.io/r/base/Round.html), so negative values count
powers of ten. It can differ throughout a vector.

``` r

sigfig(1234.567, dp = c(2, 0, -2, NA))
#> <sigfig[4]>
#> [1]  1234.57     1235     1200 1234.567
```

Addition and subtraction keep the fewest decimal places of their inputs,
rounding both to it first. So values which display equally are equal,
and their difference is zero, whatever digits they hide.

``` r

x <- sigfig(3.2, dp = 1)
y <- sigfig(4.12, dp = 2)

x + y
#> <sigfig[1]>
#> [1] 7.3
sigfig(3.14, dp = 2) - sigfig(3.06, dp = 1)
#> <sigfig[1]>
#> [1] 0.0
```

Multiplication and division keep the fewest significant figures, using
the full values. Plain numbers are exact, so they scale the precision
without limiting it.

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
reductions such as [`sum()`](https://rdrr.io/r/base/sum.html) keep the
fewest decimal places of all of their elements, while
[`min()`](https://rdrr.io/r/base/Extremes.html) and
[`max()`](https://rdrr.io/r/base/Extremes.html) give the extreme element
with its own precision. Functions which jump, such as
[`floor()`](https://rdrr.io/r/base/Round.html), use the displayed
values, as do functions where they are undefined, so
[`log()`](https://rdrr.io/r/base/Log.html) of `0.0` is `-Inf` whatever
it hides.

``` r

log10(sigfig(1234, 4))
#> <sigfig[1]>
#> [1] 3.0913
sum(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#> <sigfig[1]>
#> [1] 6.8
floor(sigfig(2.96, dp = 1))
#> <sigfig[1]>
#> [1] 3
```

The precision of a vector is given by
[`get_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
and
[`get_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
and the decimal places are stored in runs, which are shown by
[`dp_runs()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md).

``` r

get_sf(x + y)
#> [1] 2
dp_runs(sigfig(rep(1.5, 1e6), dp = 1))
#>   dp  length
#> 1  1 1000000
```

See
[`vignette("sigfig")`](https://pkg.mitchelloharawild.com/sigfig/articles/sigfig.md)
for the details of display, comparison, and how the precision is stored.

## Caveats

- The rules for significant figures approximate how uncertainty
  propagates, rather than tracking it. For full error propagation see
  the errors and quantities packages.
- `sigfig` vectors can’t have names or dimensions, and functions which
  dispatch on their first argument, such as `c(1, x)`, give plain
  numbers. So do [`var()`](https://rdrr.io/r/stats/cor.html),
  [`sd()`](https://rdrr.io/r/stats/sd.html),
  [`IQR()`](https://rdrr.io/r/stats/IQR.html),
  [`cor()`](https://rdrr.io/r/stats/cor.html) and
  [`ifelse()`](https://rdrr.io/r/base/ifelse.html), which aren’t
  generic: use `sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))` to
  give the result a precision. sigfig masks
  [`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  and
  [`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md),
  as base R’s give every element the first argument’s precision.
- Adding and comparing round values to their precision first, so cost
  several times as much as for doubles.
