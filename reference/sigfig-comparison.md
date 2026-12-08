# Comparing numbers with significant figures

Comparisons (`==`, `!=`, `<`, `<=`, `>`, `>=`) round both sides to their
coarsest known decimal places, and give a logical vector. Values which
display equally at the same precision are therefore always equal.
Ordinary numbers are exact, so use the precision of the number they are
compared with. Numbers are compared exactly when neither has known
precision.

## Details

Equality is not transitive when precision differs: `3.12` and `3.14`
both equal `3.1`, but not each other. So
[`unique()`](https://rdrr.io/r/base/unique.html),
[`duplicated()`](https://rdrr.io/r/base/duplicated.html),
[`match()`](https://rdrr.io/r/base/match.html),
[`sort()`](https://rdrr.io/r/base/sort.html),
[`order()`](https://rdrr.io/r/base/order.html) and grouping instead use
each element's own rounded value *and* its decimal places: `3.1` and
`3.10` are distinct, with the coarser sorted first. All missing values
are the same, regardless of their precision.

[`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html),
[`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
and
[`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
compare as `<` and `>` do, and give the extreme element with its own
precision.

## Examples

``` r
sigfig(3.14159, 3) == 3.14
#> [1] TRUE
sigfig(3.12, dp = 2) == sigfig(3.1, dp = 1)
#> [1] TRUE
unique(sigfig(c(3.1, 3.1, 3.12), dp = c(1, 2, 1)))
#> <sigfig[2]>
#> [1]  3.1 3.10
```
