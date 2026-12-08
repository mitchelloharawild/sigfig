# Decimal places and significant figures of sigfig vectors

The precision of a
[`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
vector is stored as decimal places, and the significant figures are
found from the displayed value. The full values are given by
[`as.double()`](https://rdrr.io/r/base/double.html).

## Usage

``` r
get_dp(x)

set_dp(x, dp)

get_sf(x)

set_sf(x, sf)

dp_runs(x)
```

## Arguments

- x:

  A
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
  vector.

- dp:

  The decimal places known, see
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md).
  Size 1 or the size of `x`.

- sf:

  The significant figures known, see
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md).
  Size 1 or the size of `x`.

## Value

- `get_dp()`: an integer vector of the decimal places known.

- `get_sf()`: an integer vector of the significant figures of the
  displayed value, and `NA` if the decimal places are missing or the
  value isn't finite. A value displayed as zero has `dp + 1` significant
  figures (at least 1), matching
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md),
  where zero to `sf` significant figures has `sf - 1` decimal places, so
  `set_sf()` accepts the result. (In arithmetic, zeros have no
  significant figures, see
  [sigfig-arithmetic](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig-arithmetic.md).)

- `dp_runs()`: a data frame with a row for each run of equal `get_dp()`,
  with columns `dp` and `length`.

- `set_dp()`, `set_sf()`: `x` with the precision replaced, leaving
  values unchanged.

## Examples

``` r
x <- sigfig(c(3.14159, 2.71828, 1234), dp = c(2, 2, -2))
x
#> <sigfig[3]>
#> [1] 3.14 2.72 1200
as.double(x)
#> [1]    3.14159    2.71828 1234.00000
get_dp(x)
#> [1]  2  2 -2
get_sf(x)
#> [1] 3 3 2
dp_runs(x)
#>   dp length
#> 1  2      2
#> 2 -2      1
set_dp(x, 3)
#> <sigfig[3]>
#> [1]    3.142    2.718 1234.000
set_sf(x, 2)
#> <sigfig[3]>
#> [1]  3.1  2.7 1200
```
