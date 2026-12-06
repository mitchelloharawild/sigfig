# Numbers with known precision

``` r

library(sigfig)
```

## The problem

A number alone doesn’t say how well it is known. Is `3.2` known to the
nearest tenth, or is it `3.20` with the zero dropped? Does `1200` mean
“about twelve hundred”, or exactly twelve hundred? Base R forgets this
the moment a number is created, so the result of `3.2 + 4.12` is `7.32`,
as though both inputs were known to the hundredth.

The sigfig package keeps track. A `sigfig` vector pairs every number
with its precision, given as significant figures or decimal places:

- values are displayed exactly as their precision describes,
- arithmetic gives a result with the coarsest precision of its inputs,
  and
- the full value is kept, so rounding error doesn’t accumulate.

A `sigfig` vector is an ordinary double vector of the full values, so it
can be used as plain numbers. The precision is stored as decimal places
in an attribute, with run length encoding, so a million numbers with the
same precision cost almost nothing extra.

## Constructing

[`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
takes the values and their precision, as either significant figures
(`sf`, the second argument) or decimal places (`dp`). These follow
[`signif()`](https://rdrr.io/r/base/Round.html) and
[`round()`](https://rdrr.io/r/base/Round.html): a negative `dp` counts
powers of ten, so `dp = -2` is known to the nearest hundred. The
precision is recycled, and missing values (or giving neither) mean the
precision is not known, or the number is exact.

``` r

sigfig(c(3.14159, 1234.567, 0.0012345), 3)
#> <sigfig[3]>
#> [1]    3.14    1230 0.00123

sigfig(c(3.2, 4.12), dp = c(1, 2))
#> <sigfig[2]>
#> [1]  3.2 4.12

sigfig(1234.567, dp = c(2, 0, -2, NA))
#> <sigfig[4]>
#> [1]  1234.57     1235     1200 1234.567
```

Significant figures are converted to decimal places using the magnitude
of the value once rounded, so `0.996` to 2 significant figures is `1.0`.
Zero to 2 significant figures is `0.0`.

``` r

sigfig(c(0.996, 0), 2)
#> <sigfig[2]>
#> [1] 1.0 0.0
```

[`as_sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/as_sigfig.md)
also reads the precision from text, counting the decimal places written,
less any exponent.

``` r

as_sigfig(c("3.20", "4.1", "1.20e3"))
#> <sigfig[3]>
#> [1] 3.20  4.1 1200
```

Plain numbers become exact (`dp = NA`). The precision of an existing
vector can be found with
[`get_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
and
[`get_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
and replaced with
[`set_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
and
[`set_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md).

``` r

x <- sigfig(c(3.14159, 1234.567), dp = c(2, -2))
get_dp(x)
#> [1]  2 -2
get_sf(x)
#> [1] 3 2
set_sf(x, 2)
#> <sigfig[2]>
#> [1]  3.1 1200
```

## Display

The display rule is to round to `dp` and show exactly that many decimal
places.

- **Positive `dp`** shows `dp` decimal places, including trailing zeros:
  `sigfig(3.2, dp = 2)` is `3.20`.
- **Zero or negative `dp`** shows a whole number. With negative `dp` the
  unknown digits are zeros, so `1234.567` known to the nearest hundred
  is `1200`.
- **Missing `dp`** shows an ordinary R number, with up to 15 significant
  digits.
- A missing value is `NA`, whatever its `dp`.

``` r

x <- sigfig(c(3.2, 9.996, -0.04, 1234.567, NA, 2.5), dp = c(2, 2, 1, -2, 1, NA))
x
#> <sigfig[6]>
#> [1]  3.20 10.00   0.0  1200    NA   2.5
format(x)
#> [1] "3.20"  "10.00" "0.0"   "1200"  "NA"    "2.5"
```

Note that `-0.04` shown to a tenth is `0.0`, never `-0.0`. Printing
never changes the stored value, which
[`as.double()`](https://rdrr.io/r/base/double.html) returns in full.

``` r

as.double(x)
#> [1]    3.200    9.996   -0.040 1234.567       NA    2.500
```

## Arithmetic

The result of arithmetic has the coarsest known precision of its inputs,
meaning the fewest decimal places. The full value is calculated and
kept, and rounded only when displayed.

``` r

a <- sigfig(3.2, dp = 1)
b <- sigfig(4.12, dp = 2)
a + b
#> <sigfig[1]>
#> [1] 7.3
as.double(a + b)
#> [1] 7.32
```

The sum is displayed as `7.3`, because `a` is only known to the tenth,
but the value is still `7.32`. The figure below shows why: the
hundredths digit is unknown for `a`, so it can’t be known for the sum.

![A place-value grid with columns from tens to thousandths. 3.2 is known
to the tenths, and 4.12 to the hundredths. A vertical line after the
tenths column marks the coarsest known precision, dp = 1. The sum 7.32
is stored in full, but printed as 7.3.](figures/grid.svg)

Keeping the full value matters when many steps are chained. Rounding
after every step loses what is below the display precision, and the loss
compounds. Ten additions of `0.04`, known to the tenth, show the
difference.

``` r

y <- sigfig(rep(0.04, 10), dp = 1)

# Rounding every step: each 0.04 becomes 0.0
Reduce(`+`, round(as.double(y), 1))
#> [1] 0

# Keeping the full value, and rounding once to display
sum(y)
#> <sigfig[1]>
#> [1] 0.4
Reduce(`+`, as.list(y))
#> <sigfig[1]>
#> [1] 0.4
```

Plain numbers are exact, so don’t make the result any coarser, and `NA`
precision never wins over a known precision.

``` r

a * 2
#> <sigfig[1]>
#> [1] 6.4
a + 5
#> <sigfig[1]>
#> [1] 8.2
a + sigfig(5)
#> <sigfig[1]>
#> [1] 8.2
```

### Reductions

Reductions ([`sum()`](https://rdrr.io/r/base/sum.html),
[`prod()`](https://rdrr.io/r/base/prod.html),
[`mean()`](https://rdrr.io/r/base/mean.html),
[`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html),
[`range()`](https://rdrr.io/r/base/range.html),
[`median()`](https://rdrr.io/r/stats/median.html) and
[`quantile()`](https://rdrr.io/r/stats/quantile.html)) use the coarsest
precision of all elements. Cumulative functions use the coarsest
precision of the elements so far. Missing values are ignored for the
precision only when `na.rm = TRUE`.

``` r

z <- sigfig(c(1.234, 5.6, 7.89), dp = c(3, 1, 2))
sum(z)
#> <sigfig[1]>
#> [1] 14.7
mean(z)
#> <sigfig[1]>
#> [1] 4.9
cumsum(z)
#> <sigfig[3]>
#> [1] 1.234   6.8  14.7
```

Rounding functions only ever make the precision coarser: `round(z, 2)`
is known to at most 2 decimal places, and
[`floor()`](https://rdrr.io/r/base/Round.html) to at most 0. Functions
such as [`exp()`](https://rdrr.io/r/base/Log.html),
[`sqrt()`](https://rdrr.io/r/base/MathFun.html) and
[`abs()`](https://rdrr.io/r/base/MathFun.html) keep the precision of
their input.

## Comparison and grouping

Comparison rounds both sides to their common coarsest precision. Plain
numbers are exact, so take the precision of the other side.

``` r

sigfig(3.14159, dp = 2) == 3.14
#> [1] TRUE
sigfig(3.12, dp = 2) == sigfig(3.1, dp = 1)
#> [1] TRUE
```

Equality like this is not transitive. With `3.12` and `3.14` both known
to the hundredth, and `3.1` known to the tenth:

``` r

u <- sigfig(3.12, dp = 2)
v <- sigfig(3.1, dp = 1)
w <- sigfig(3.14, dp = 2)
c(`u == v` = u == v, `v == w` = v == w, `u == w` = u == w)
#> u == v v == w u == w 
#>   TRUE   TRUE  FALSE
```

If `==` were used to find duplicates, which values are grouped together
would depend on the order they were seen. So
[`unique()`](https://rdrr.io/r/base/unique.html),
[`duplicated()`](https://rdrr.io/r/base/duplicated.html),
[`match()`](https://rdrr.io/r/base/match.html),
[`sort()`](https://rdrr.io/r/base/sort.html),
[`order()`](https://rdrr.io/r/base/order.html) and grouping don’t use
it. They use each element’s own rounded value *and* its precision, so
`3.1` (to the tenth) and `3.10` (to the hundredth) are different values,
with the coarser sorted first. All missing values are the same.

``` r

unique(sigfig(c(3.1, 3.1, 3.12), dp = c(1, 2, 1)))
#> <sigfig[2]>
#> [1]  3.1 3.10
vctrs::vec_equal(u, v)
#> [1] FALSE
```

[`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html) and
[`range()`](https://rdrr.io/r/base/range.html) compare the full value.

## The data structure

A `sigfig` vector is an ordinary double vector of the full values, with
the decimal places in its `"dp"` attribute. It is built with
[`vctrs::new_vctr()`](https://vctrs.r-lib.org/reference/new_vctr.html),
so it is numeric, and base functions which work on numbers work on it.

![A double vector holding 3.2, 4.12, 7.32 and 1234.567, beside its dp
attribute, an integer vector holding 1, 2, 1 and -2. Arrows lead to the
printed values 3.2, 4.12, 7.3 and 1200.](figures/structure.svg)

``` r

is.numeric(z)
#> [1] TRUE
unclass(z)
#> [1] 1.234 5.600 7.890
#> attr(,"dp")
#> [1] 3 1 2
get_dp(z)
#> [1] 3 1 2
```

As the values are stored in full,
[`as.double()`](https://rdrr.io/r/base/double.html) returns them, and so
does reading a saved vector without the sigfig package: R sees a double
vector with some attributes. Names aren’t supported, because vctrs
doesn’t keep them when slicing vectors whose proxy is a data frame (see
below).

`dp` looks like an ordinary integer vector, but it is stored with run
length encoding using ALTREP. Each run is a value and the position where
it ends.

![A vector of ten integers, 1 1 1 1 1 2 2 0 0 0, stored as a run table
with values 1, 2, 0 and cumulative ends 5, 7, 10. A panel shows how
looking up element 6 binary searches the ends for the first one at least
6, finding run 2 and a value of 2.](figures/runs.svg)

[`dp_runs()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
shows the runs without expanding anything.

``` r

big <- sigfig(rep(1.5, 1e6), dp = 1)
dp_runs(big)
#>   dp  length
#> 1  1 1000000
length(big)
#> [1] 1000000
```

Everything that works on `dp` is written to use the runs. Adding two
vectors merges their run tables, taking the minimum of each piece, so
the work depends on the number of runs and not the length of the
vectors. The values are added as usual.

![Two vectors of six elements with runs of decimal places. Vector a has
runs 1 and 2 ending at 4 and 6. Vector b has runs 2, 0 and 3 ending at
2, 5 and 6. Splitting at every end and taking the minimum gives 1, 0, 0,
2, and joining equal neighbours gives the result runs 1, 0 and 2 ending
at 2, 5 and 6. Below, the values are added elementwise to give 7.32,
2.38, 10.2, 2.3, 7.25 and 9.433, printed as 7.3, 2.4, 10, 2, 7 and
9.43.](figures/add.svg)

The same example, with live code.

``` r

a6 <- sigfig(c(3.2, 1.5, 2.7, 0.9, 5.25, 6.1), dp = c(1, 1, 1, 1, 2, 2))
b6 <- sigfig(c(4.12, 0.88, 7.5, 1.4, 2, 3.333), dp = c(2, 2, 0, 0, 0, 3))
ab <- a6 + b6
ab
#> <sigfig[6]>
#> [1]  7.3  2.4   10    2    7 9.43
dp_runs(ab)
#>   dp length
#> 1  1      2
#> 2  0      3
#> 3  2      1
```

### Lifecycle

Compact `dp` is kept compact where it matters. Subsetting with `[` uses
base R, where the ALTREP class subsets the runs directly. vctrs slices
and combines vectors through their proxy, which for `sigfig` is a data
frame of the values and `dp`, so that each element keeps its precision.
vctrs needs the `dp` column as ordinary integers, so `vec_proxy()` gives
it a new object sharing the same run table, which vctrs expands as
needed, and `vec_restore()` recompresses the result. Writing to `dp`
through a data pointer, as base R sometimes does, makes the run table
stale, so it is discarded and results are recompressed instead.

![Two flows. First, vec_proxy passes vctrs a new object sharing the
compact dp, which vctrs expands and slices, and recompressed by
vec_restore. Second, a writable data pointer makes a compact dp stale,
and the run table is then discarded, so it is treated as an ordinary
integer.](figures/lifecycle.svg)

A slice of a compact vector is compact, and writing to a copy of `dp`
doesn’t disturb the original. The state check below uses an internal
function, only to show what happens.

``` r

state <- function(x) sigfig:::rle_state(attr(x, "dp"))

state(big)
#> [1] "compact"
state(big[2:(1e6 - 1)])
#> [1] "compact"

dp <- get_dp(big)
dp[1] <- 5L
c(written = sigfig:::rle_state(dp), original = state(big))
#>   written  original 
#>   "stale" "compact"
```

Short vectors (fewer than 64 elements), and vectors with too many runs
to be worth it (more than one per four elements), are stored as ordinary
integers. This is invisible apart from the memory used, so the run table
is only an optimisation, and `dp` can always be used as an integer.

### Saving

Saved vectors don’t need the sigfig package to be read: `dp` is saved as
an ordinary integer vector of 4 bytes per element, though the
compression used by [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
and [`save()`](https://rdrr.io/r/base/save.html) shrinks its runs to
almost nothing. With sigfig loaded, a vector read from a file has an
ordinary `dp`, and the results of operations on it are compressed again.

``` r

read <- unserialize(serialize(big, NULL))
state(read)
#> [1] "ordinary"
state(read + 1)
#> [1] "compact"
```

Base R reads the whole `dp` through a writable data pointer while
saving, so the run table of the saved vector itself becomes stale. It
still works, using more memory, and the results of operations on it are
compressed.

## Performance

The run table makes the cost of `dp` small. These timings were measured
once on one machine (R 4.6.2, gcc 13.3 with `-O2`, an Intel Core Ultra 7
258V, with other load running), for vectors of 10 million doubles with
`bench::mark()`. They are indicative only, and aren’t run when the
vignette is built.

| Operation | Time |
|:---|---:|
| `a + b` for doubles | 52 ms |
| `x + y`, compact `dp` (1 to 1000 runs) | 47 ms |
| `x + y`, incompressible `dp` | 107 ms |
| `x + y` with `dp` as ordinary integers and [`pmin()`](https://rdrr.io/r/base/Extremes.html) | 81 ms |
| `sum(a)` for a double | 12.8 ms |
| `sum(x)` | 51 ms |
| `x[2:(n - 1)]` | 105 ms |
| `a[2:(n - 1)]` for a double | 73 ms |
| `x == y` | 511 ms |
| `a == b` for doubles | 26 ms |

Adding is dominated by allocating the double result, so a compact `dp`
costs a small constant, mostly S3 and vctrs dispatch. Some operations,
such as [`sum()`](https://rdrr.io/r/base/sum.html) and anything using
vctrs, copy the values to remove the attributes, which costs about as
much as the operation itself. Comparison is slower than for doubles
because both sides are rounded, at around 20 nanoseconds per element.

## Limitations

- **Multiplication and division use the coarsest `dp` too.** This is a
  placeholder, and is natural for addition and subtraction where
  absolute errors add. For `*` and `/` it misstates relative error.
  `sigfig(0.01, dp = 2) * 100` is `1.00` though only one figure is
  known, and small products can vanish.

  ``` r

  sigfig(0.01, dp = 2) * 100
  #> <sigfig[1]>
  #> [1] 1.00
  sigfig(0.1, dp = 1) * sigfig(0.1, dp = 1)
  #> <sigfig[1]>
  #> [1] 0.0
  ```

  The rule is provisional. The precision of a result is decided in one
  place, so a rule based on significant figures (as taught in school
  science), or on propagating the uncertainty, could replace it. Either
  would depend on the values, so would split the runs of `dp` wherever
  results change magnitude.

- **No names or dimensions.** vctrs doesn’t keep names when slicing
  vectors with a data frame proxy, so assigning names is an error.

- **Dispatch follows the first argument.** `c(1, x)` and `sum(1, x)` use
  base R, giving plain numbers. Use `vctrs::vec_c(1, x)` and
  `sum(x, 1)`. Functions which simplify their results, such as
  [`sapply()`](https://rdrr.io/r/base/lapply.html) and
  [`tapply()`](https://rdrr.io/r/base/tapply.html), also give plain
  numbers.

- **Precision doesn’t always survive text.** Negative `dp` is lost,
  since `"1200"` is read with `dp = 0`.

- **Arithmetic with logical vectors is an error,** unless they are all
  `NA`.
