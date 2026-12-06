# sigfig

sigfig provides numbers that know how precisely they are known. Each
element of a `sigfig` vector pairs a value with its precision, given as
significant figures or decimal places, which is used in three ways:

- Values are displayed exactly as their precision describes.
- Arithmetic gives a result with the coarsest known precision of its
  inputs, so `3.2 + 4.12` is `7.3`.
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

Arithmetic uses the coarsest decimal places of its inputs, but the full
value is kept.

``` r

x <- sigfig(3.2, dp = 1)
y <- sigfig(4.12, dp = 2)

x + y
#> <sigfig[1]>
#> [1] 7.3
as.double(x + y)
#> [1] 7.32
```

Plain numbers are exact, so don’t affect the precision of a result, and
reductions use the coarsest precision of all of their elements.

``` r

x * 2
#> <sigfig[1]>
#> [1] 6.4

sum(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#> <sigfig[1]>
#> [1] 6.8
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

- Multiplication and division also use the coarsest decimal places,
  which is a placeholder for a rule that accounts for relative error.
- `sigfig` vectors can’t have names or dimensions, and functions which
  dispatch on their first argument, such as `c(1, x)`, give plain
  numbers.
