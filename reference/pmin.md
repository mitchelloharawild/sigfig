# Parallel minima and maxima of numbers with significant figures

Like [`base::pmin()`](https://rdrr.io/r/base/Extremes.html) and
[`base::pmax()`](https://rdrr.io/r/base/Extremes.html), but when any
argument is a
[`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
vector, each element of the result is the smallest (or largest) element
with its own precision. Elements are compared as `<` and `>` compare
them, keeping the earlier argument's element when they display equally.
[`min()`](https://rdrr.io/r/base/Extremes.html) and
[`max()`](https://rdrr.io/r/base/Extremes.html) give the same for all
elements of a vector, so `min(x)` is identical to `Reduce(pmin, x)`.

## Usage

``` r
pmin(..., na.rm = FALSE)

pmax(..., na.rm = FALSE)
```

## Arguments

- ...:

  Numeric or
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
  vectors, of size 1 or a common size.

- na.rm:

  Whether to remove missing values, as in
  [`base::pmin()`](https://rdrr.io/r/base/Extremes.html).

## Value

A
[`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
vector, or as [`base::pmin()`](https://rdrr.io/r/base/Extremes.html) if
no argument is one.

## Details

Base R's versions give the result the attributes of the first argument,
so the precision of the first argument is used for every element.
Without `sigfig` vectors, these call base R's.

## Examples

``` r
x <- sigfig(c(1.234, 2.5), dp = c(3, 1))
y <- sigfig(c(100, 1.25), dp = c(-1, 2))
pmin(x, y)
#> <sigfig[2]>
#> [1] 1.234  1.25
pmax(x, y)
#> <sigfig[2]>
#> [1] 100 2.5
min(c(x, y))
#> <sigfig[1]>
#> [1] 1.234
```
