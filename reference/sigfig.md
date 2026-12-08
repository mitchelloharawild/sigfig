# Numbers with known significant figures

A `sigfig` vector pairs each number with the precision to which it is
known. Numbers are displayed, compared, added and subtracted as
described by their precision. Multiplication, division and other
functions use the full value, so that rounding error does not
accumulate.

`new_sigfig()` is a low-level constructor for developers. It requires a
double `x` without attributes, and an integer `dp` of the same size.

## Usage

``` r
sigfig(x = double(), sf = NULL, dp = NULL)

new_sigfig(x = double(), dp = integer())

is_sigfig(x)
```

## Arguments

- x:

  For `sigfig()` and `new_sigfig()`, a vector of numbers. Otherwise, an
  object to test.

- sf:

  The significant figures known, as whole numbers of at least 1.

- dp:

  The decimal places known, as whole numbers between -1100 and 1100. As
  with [`round()`](https://rdrr.io/r/base/Round.html), negative values
  describe powers of ten: `-2` is known to the nearest hundred.

  Give at most one of `sf` and `dp`, each of size 1 or the size of `x`.
  Missing values (and giving neither) are used if the precision is not
  known, or if the number is exact.

## Value

`sigfig()` and `new_sigfig()` return a `sigfig` vector. `is_sigfig()`
returns `TRUE` or `FALSE`.

## Details

The precision is given either as significant figures (`sf`, like
[`signif()`](https://rdrr.io/r/base/Round.html)) or as decimal places
(`dp`, like [`round()`](https://rdrr.io/r/base/Round.html)). Either way
it is stored as decimal places, as these are what addition and
subtraction preserve. Significant figures are converted using the
magnitude of the value once rounded, so `0.996` to 2 significant figures
is `1.0` (1 decimal place). Zero to `sf` significant figures has
`sf - 1` decimal places, so `0` to 2 significant figures is `0.0`.

A `sigfig` vector is an ordinary double vector of the full values, with
the decimal places in its `"dp"` attribute. It is numeric
([`is.numeric()`](https://rdrr.io/r/base/numeric.html) is `TRUE`),
[`as.double()`](https://rdrr.io/r/base/double.html) gives the full
values, and saved vectors can be read as plain numbers without the
sigfig package. The decimal places are stored compactly using run length
encoding, so repeating the same precision throughout a vector uses very
little memory.

Its class is only `"sigfig"`, with methods for base R's generics, so
other packages (such as vctrs, if sigfig isn't installed) don't take it
over. Names and dimensions are not supported: the names of `x` are
dropped, and dimensions are an error.

## See also

[sigfig-arithmetic](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig-arithmetic.md),
[sigfig-comparison](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig-comparison.md),
[`as_sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/as_sigfig.md),
[`get_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)

## Examples

``` r
sigfig(3.14159, 3)
#> <sigfig[1]>
#> [1] 3.14
sigfig(c(0.996, 1234.5, 0), 2)
#> <sigfig[3]>
#> [1]  1.0 1200  0.0

# Decimal places, which can differ throughout the vector
sigfig(1234.567, dp = c(2, 0, -2, NA))
#> <sigfig[4]>
#> [1]  1234.57     1235     1200 1234.567

# The full value is kept
x <- sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
x
#> <sigfig[1]>
#> [1] 7.3
as.double(x)
#> [1] 7.3
```
