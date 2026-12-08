# Numbers with known precision

``` r

library(sigfig)
#> 
#> Attaching package: 'sigfig'
#> The following objects are masked from 'package:base':
#> 
#>     pmax, pmin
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
- arithmetic follows the rules for significant figures taught in science
  classes, and
- digits hidden beyond the precision never change what a result means,
  while the full value is kept where it can’t, so rounding error doesn’t
  accumulate.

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

Arithmetic follows the conventional rules for significant figures.
Addition and subtraction keep the fewest decimal places of their inputs,
and multiplication and division keep the fewest significant figures.

The value stored may have more digits than its precision, such as
`3.14159` known to 2 decimal places. These hidden digits never change
what a result means: addition, subtraction, comparison and functions
which jump (like [`floor()`](https://rdrr.io/r/base/Round.html)) use the
displayed values. Multiplication, division and other functions change
smoothly with their inputs, so they use the full value, which keeps
rounding error from accumulating.

### Addition and subtraction

``` r

a <- sigfig(3.2, dp = 1)
b <- sigfig(4.12, dp = 2)
a + b
#> <sigfig[1]>
#> [1] 7.3
as.double(a + b)
#> [1] 7.3
```

The sum is `7.3`, because `a` is only known to the tenth. The figure
below shows why: the hundredths digit is unknown for `a`, so it can’t be
known for the sum. When adding, the *absolute* uncertainties add, and
the largest of them, given by the fewest decimal places, dominates. Both
inputs are rounded to that precision before adding, so `4.12` becomes
`4.1`.

![A place-value grid with columns from tens to thousandths. 3.2 is known
to the tenths, and 4.12 to the hundredths. A vertical line after the
tenths column marks the coarsest known precision, dp = 1. 4.12 is
rounded to 4.1 at that precision, and the sum of 3.2 and 4.1 is
7.3.](figures/grid.svg)

Rounding first means that values which display equally are equal, and
their difference is zero, whatever digits they hide. Here `b` hides
`3.06`.

``` r

a <- sigfig(3.14, dp = 2)
b <- sigfig(3.06, dp = 1)
b
#> <sigfig[1]>
#> [1] 3.1
a == b
#> [1] TRUE
a - b
#> <sigfig[1]>
#> [1] 0.0
```

So ten values of `0.04` known to the tenth sum to `0.0`, as each
displays as `0.0`. [`sum()`](https://rdrr.io/r/base/sum.html),
[`mean()`](https://rdrr.io/r/base/mean.html) and
[`cumsum()`](https://rdrr.io/r/base/cumsum.html) add each element’s
displayed value, then keep the coarsest precision. (Adding them one at a
time to a total known more coarsely rounds each to the total’s precision
first, so use [`sum()`](https://rdrr.io/r/base/sum.html).)

``` r

sum(sigfig(rep(0.04, 10), dp = 1))
#> <sigfig[1]>
#> [1] 0.0
sum(sigfig(c(1.04, 2.5, 0.333), dp = c(1, 1, 3)))
#> <sigfig[1]>
#> [1] 3.8
```

### Multiplication and division

When multiplying, the *relative* uncertainties add, so the result is
known to the fewest significant figures of its inputs, wherever its
decimal point falls.

``` r

sigfig(1.5, 2) * sigfig(0.25, 2)
#> <sigfig[1]>
#> [1] 0.38
sigfig(1200, dp = -2) * 1.5
#> <sigfig[1]>
#> [1] 1800
sigfig(10, 3) / 3
#> <sigfig[1]>
#> [1] 3.33
```

Plain numbers are exact, with unlimited significant figures, so they
don’t limit the precision of a result. They do scale it: a hundredth
known to the hundredth is one figure, and so is a hundred times it.

``` r

a * 2
#> <sigfig[1]>
#> [1] 6.28
a * 1000
#> <sigfig[1]>
#> [1] 3140
sigfig(0.01, dp = 2) * 100
#> <sigfig[1]>
#> [1] 1
a + 5
#> <sigfig[1]>
#> [1] 8.14
```

Multiplying keeps the full value, so long chains don’t accumulate
rounding error. Rounding to three significant figures after every step
drifts from the product of the full values.

``` r

y <- sigfig(rep(1.23, 10), 3)
prod(y)
#> <sigfig[1]>
#> [1] 7.93
Reduce(function(u, v) signif(u * v, 3), rep(1.23, 10))
#> [1] 7.95
```

Keeping the fewest decimal places for multiplication would instead claim
`sigfig(0.01, dp = 2) * 100` was `1.00`, though only one figure is
known, and lose `0.1 * 0.1` entirely as `0.0`. Using significant
figures, it is `0.01`.

Significant figures are counted on the displayed value, so `0.996` known
to 2 decimal places is `1.00`, with 3 figures. Similarly, the result’s
decimal places come from its rounded magnitude, so `9.96` to 2 figures
is `10`, not `10.0`.

``` r

sigfig(4.98, 2) * 2
#> <sigfig[1]>
#> [1] 10
```

A value displayed as zero has no significant figures, but its
uncertainty is still known: `0.0` is within half a tenth of zero.
Multiplying it scales that uncertainty, so a thousand times it is only
known to the nearest hundred.

``` r

z0 <- sigfig(0.04, dp = 1)
z0 * 1000
#> <sigfig[1]>
#> [1] 0
get_dp(z0 * 1000)
#> [1] -2
z0 / 15
#> <sigfig[1]>
#> [1] 0.00
```

### Jumps and singularities

Functions which jump, such as
[`floor()`](https://rdrr.io/r/base/Round.html),
[`round()`](https://rdrr.io/r/base/Round.html), `%%` and
[`as.integer()`](https://rdrr.io/r/base/integer.html), use the displayed
values, as comparisons do. Here `x` displays as `3.0`, though it hides
`2.96`.

``` r

x <- sigfig(2.96, dp = 1)
x
#> <sigfig[1]>
#> [1] 3.0
floor(x)
#> <sigfig[1]>
#> [1] 3
x %% 3
#> <sigfig[1]>
#> [1] 0.0
```

Other functions are calculated from the full values, except where the
function is undefined or infinite. Where the full or displayed values
give a result which isn’t finite, or an argument displays as such a
point (zero for `/` and [`log()`](https://rdrr.io/r/base/Log.html), one
for [`atanh()`](https://rdrr.io/r/base/Hyperbolic.html)), the displayed
values decide. So dividing by `0.0` gives `Inf`, whatever it hides.
Results which aren’t finite keep the coarsest decimal places of the
inputs.

``` r

sigfig(2, dp = 1) / z0
#> <sigfig[1]>
#> [1] Inf
log(z0)
#> <sigfig[1]>
#> [1] -Inf
sqrt(sigfig(-0.04, dp = 1))
#> <sigfig[1]>
#> [1] 0.0
```

### Functions

Functions follow the textbook rules too. A logarithm has as many decimal
places as its argument has significant figures, since the digits before
the decimal point only give the power of ten. The exponential reverses
this, with as many significant figures as its argument has decimal
places.

``` r

log10(sigfig(1234, 4))
#> <sigfig[1]>
#> [1] 3.0913
exp(sigfig(2.303, dp = 3))
#> <sigfig[1]>
#> [1] 10.0
10^sigfig(2.5, dp = 1)
#> <sigfig[1]>
#> [1] 300
sqrt(sigfig(2, 3))
#> <sigfig[1]>
#> [1] 1.41
```

Other functions, such as
[`sqrt()`](https://rdrr.io/r/base/MathFun.html), trigonometric functions
and powers with exact exponents, keep the significant figures of their
argument. A non-zero result always shows at least its leading digit.
[`?"sigfig-arithmetic"`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig-arithmetic.md)
lists the rules in full.

### Reductions

Sums and averages ([`sum()`](https://rdrr.io/r/base/sum.html),
[`mean()`](https://rdrr.io/r/base/mean.html),
[`median()`](https://rdrr.io/r/stats/median.html) and
[`quantile()`](https://rdrr.io/r/stats/quantile.html)) keep the fewest
decimal places of all elements. A mean is reported to the decimal places
of its data, as is conventional.
[`prod()`](https://rdrr.io/r/base/prod.html) keeps the fewest
significant figures. [`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html) and
[`range()`](https://rdrr.io/r/base/range.html) give the smallest or
largest element with its own precision, the same as
[`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
and
[`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md).
Cumulative functions apply the same rules to the elements so far.
Missing values are ignored for the precision only when `na.rm = TRUE`.

``` r

z <- sigfig(c(1.234, 5.6, 7.89), dp = c(3, 1, 2))
sum(z)
#> <sigfig[1]>
#> [1] 14.7
mean(z)
#> <sigfig[1]>
#> [1] 4.9
prod(z)
#> <sigfig[1]>
#> [1] 55
cumsum(z)
#> <sigfig[3]>
#> [1] 1.234   6.8  14.7
min(z)
#> <sigfig[1]>
#> [1] 1.234
```

Rounding functions round the displayed value, and only ever make the
precision coarser: `round(z, 2)` is known to at most 2 decimal places,
and [`floor()`](https://rdrr.io/r/base/Round.html) to at most 0.
Multiplying by an exact zero, and `x^0`, give exact results.

### Why these rules

The rules for significant figures are an approximation. Propagating the
uncertainty itself would be more accurate: for example, adding many
values known to the tenth gives a sum less precise than a tenth. That is
a different kind of number, with an uncertainty stored alongside each
value, which the errors and quantities packages provide. sigfig keeps to
the conventions used to write numbers with known precision, so its
results match those worked by hand.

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
duplicated(c(u, v))
#> [1] FALSE FALSE
```

[`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html),
[`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
and
[`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
compare as `<` and `>` do, keeping the first of elements which display
equally, and give the extreme element with its own precision. sigfig has
its own
[`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
and
[`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md),
since base R’s give every element the precision of the first argument.

## The data structure

A `sigfig` vector is an ordinary double vector of the full values, with
the decimal places in its `"dp"` attribute. Its class is just
`"sigfig"`, with methods for base R’s generics, so it is numeric, and
base functions which work on numbers work on it. vctrs isn’t needed, but
when it is loaded (as it is by tibble and dplyr) sigfig provides its
methods too.

![A double vector holding 3.2, 4.12, 7.328 and 1234.567, beside its dp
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
vector with some attributes, which works with arithmetic even when vctrs
is loaded. Names aren’t supported.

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

Everything that works on `dp` alone is written to use the runs. Adding
two vectors merges their run tables, taking the minimum of each piece,
so the work depends on the number of runs and not the length of the
vectors. The values are rounded to that precision and added in one pass
in C.

Rules using significant figures, such as for multiplication, depend on
the values, so are applied to every element in C, rounding as for
display. Their results still go through the same run builder, so results
of a similar magnitude stay compact: a new run starts only where results
cross a power of ten.

![Two vectors of six elements with runs of decimal places. Vector a has
runs 1 and 2 ending at 4 and 6. Vector b has runs 2, 0 and 3 ending at
2, 5 and 6. Splitting at every end and taking the minimum gives 1, 0, 0,
2, and joining equal neighbours gives the result runs 1, 0 and 2 ending
at 2, 5 and 6. Below, each pair of values is rounded to its decimal
places and added, giving 7.3, 2.4, 11, 2, 7 and 9.43.](figures/add.svg)

The same example, with live code.

``` r

a6 <- sigfig(c(3.2, 1.5, 2.7, 0.9, 5.25, 6.1), dp = c(1, 1, 1, 1, 2, 2))
b6 <- sigfig(c(4.12, 0.88, 7.5, 1.4, 2, 3.333), dp = c(2, 2, 0, 0, 0, 3))
ab <- a6 + b6
ab
#> <sigfig[6]>
#> [1]  7.3  2.4   11    2    7 9.43
dp_runs(ab)
#>   dp length
#> 1  1      2
#> 2  0      3
#> 3  2      1
```

### Lifecycle

Compact `dp` is kept compact where it matters. Subsetting with `[` uses
base R, where the ALTREP class subsets the runs directly.
[`c()`](https://rdrr.io/r/base/c.html) joins the runs of each vector.
vctrs, used by tibble and dplyr, slices and combines vectors through
their proxy, which for `sigfig` is a data frame of the values and `dp`,
so that each element keeps its precision. vctrs needs the `dp` column as
ordinary integers, so `vec_proxy()` gives it a new object sharing the
same run table, which vctrs expands as needed, and `vec_restore()`
recompresses the result. Writing to `dp` through a data pointer, as base
R sometimes does, makes the run table stale, so it is discarded and
results are recompressed instead.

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

| Operation                                            |   Time |
|:-----------------------------------------------------|-------:|
| `a + b` for doubles                                  |  31 ms |
| `x + y`, compact `dp`                                | 188 ms |
| `x + y`, incompressible `dp`                         | 273 ms |
| `a * b` for doubles                                  |  30 ms |
| `x * y`, values of similar magnitude (compact `dp`)  | 278 ms |
| `x * y`, values from 1 to 1000 (incompressible `dp`) | 333 ms |
| `sum(a)` for a double                                | 8.5 ms |
| `sum(x)`                                             | 113 ms |
| `x[2:(n - 1)]`                                       |  64 ms |
| `x == y`                                             | 210 ms |

Adding rounds both inputs to their common precision first, at around 10
nanoseconds per element, so it costs several times as much as adding
doubles; the decimal places themselves cost a small constant with
compact `dp`. [`sum()`](https://rdrr.io/r/base/sum.html) rounds each
element to its own precision. Comparison is slower than for doubles
because both sides are rounded. Multiplication, division and most
functions find the significant figures of every element, at around 15 to
30 nanoseconds per element, and check for values displayed at
singularities, such as zero divisors.

## Limitations

- **Significant figures fragment runs.** The decimal places from
  multiplication, division and most functions depend on the values, so
  they are computed for each element, and start a new run wherever
  results cross a power of ten. Vectors of similar magnitude still
  compress well.
- **No names or dimensions.** Assigning names is an error.
- **Dispatch follows the first argument.** `c(1, x)` and `sum(1, x)` use
  base R, giving plain numbers. Use `c(sigfig(1), x)` and `sum(x, 1)`.
  Functions which simplify their results, such as
  [`sapply()`](https://rdrr.io/r/base/lapply.html) and
  [`tapply()`](https://rdrr.io/r/base/tapply.html), also give plain
  numbers.
- **Functions which aren’t generic give plain numbers.**
  [`var()`](https://rdrr.io/r/stats/cor.html),
  [`sd()`](https://rdrr.io/r/stats/sd.html),
  [`IQR()`](https://rdrr.io/r/stats/IQR.html),
  [`cor()`](https://rdrr.io/r/stats/cor.html),
  [`ifelse()`](https://rdrr.io/r/base/ifelse.html) and
  [`scale()`](https://rdrr.io/r/base/scale.html) use the full values and
  drop the precision, as they can’t have methods without masking the
  stats and base functions. Give the result the precision you intend,
  such as `sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))`.
  [`mad()`](https://rdrr.io/r/stats/mad.html) keeps a precision from
  [`median()`](https://rdrr.io/r/stats/median.html). sigfig does mask
  [`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  and
  [`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md),
  which call base R’s unless an argument is a `sigfig` vector.
- **Rounding has a cost.** Adding, comparing and summing round the
  values first, at around 10 nanoseconds per element.
- **Precision doesn’t always survive text.** Negative `dp` is lost,
  since `"1200"` is read with `dp = 0`.
- **Arithmetic with logical vectors is an error,** unless they are all
  `NA`.
