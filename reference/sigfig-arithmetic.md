# Arithmetic with significant figures

The precision of results follows the conventional rules for significant
figures: addition and subtraction keep the fewest decimal places, while
multiplication and division keep the fewest significant figures. So
`3.2 + 4.12` is `7.3`, and `1.5 * 0.25` is `0.38`.

## Details

Addition and subtraction first round both operands to that common
precision, so `3.14 - 3.1` is `0.0` whatever the hidden digits of `3.1`,
and `x == y` exactly when `x - y == 0`. Multiplication, division and
other functions are continuous, so use the full values: digits hidden
beyond the precision can't change their result by more than its
precision, and keeping them avoids accumulating rounding error. Ordinary
numbers are exact, so they don't limit the precision of the result, and
scale it correctly: `sigfig(0.01, dp = 2) * 100` is `1`.

Significant figures are counted on the displayed value, so `0.996` known
to 2 decimal places (`1.00`) has 3. The result's decimal places are
found from its magnitude once rounded, so `9.96` to 2 significant
figures is `10`. The precision of a result is missing only if all inputs
are exact.

- Addition and subtraction:

  `+`, `-` and `%%` keep the coarsest known decimal places of each pair
  of elements, as absolute uncertainties add, and round both elements to
  it first (exact numbers too, as in comparisons). So adding many small
  values to a coarse running total one at a time loses them: use
  [`sum()`](https://rdrr.io/r/base/sum.html). Unary `-` and `+` and
  [`abs()`](https://rdrr.io/r/base/MathFun.html) keep the decimal
  places.

- Multiplication and division:

  `*` and `/` keep the fewest significant figures of each pair, as
  relative uncertainties add. `%/%` is `floor(x / y)`, so is the same
  with at most 0 decimal places.

- Jumps and singularities:

  Digits hidden beyond the precision never change what a result means.
  Functions which jump use the displayed values, as comparisons do:
  [`floor()`](https://rdrr.io/r/base/Round.html),
  [`ceiling()`](https://rdrr.io/r/base/Round.html),
  [`trunc()`](https://rdrr.io/r/base/Round.html),
  [`round()`](https://rdrr.io/r/base/Round.html),
  [`signif()`](https://rdrr.io/r/base/Round.html),
  [`sign()`](https://rdrr.io/r/base/sign.html), `%/%`, `%%`,
  [`as.integer()`](https://rdrr.io/r/base/integer.html) and
  [`cut()`](https://rdrr.io/r/base/cut.html). So `floor(x)` is `3` when
  `x` displays as `3.0`, even if it hides 2.96, and
  [`round()`](https://rdrr.io/r/base/Round.html) of `2.5` hiding 2.54 is
  `2` (to even). Other functions use the full values, except where the
  full or displayed values give a result which isn't finite, or an
  argument displays as a point where the function is undefined or
  infinite (such as zero for `/` and
  [`log()`](https://rdrr.io/r/base/Log.html)): there the displayed
  values decide. So `sigfig(2, dp = 1) / sigfig(0.04, dp = 1)` is `Inf`,
  like `2 / 0`, `0.0 / 0.0` is `NaN`, `log(0.0)` is `-Inf`,
  [`sqrt()`](https://rdrr.io/r/base/MathFun.html) of `0.0` hiding
  `-0.04` is `0`, and [`asin()`](https://rdrr.io/r/base/Trig.html) of
  `1.0` hiding `1.04` is `1.6`.

- Zero:

  A value displayed as zero has no significant figures: its uncertainty
  is half a unit in its last decimal place. Multiplying it scales that
  uncertainty, so `0.0` (from `0.04`) times `1000` is known to the
  nearest hundred, displayed as `0`; divided by `15` it is `0.00`. Two
  zeros multiplied, or results which aren't finite (such as division by
  zero), keep the coarsest decimal places. As a function's argument
  (below), zero keeps its decimal places.

- Powers:

  `x^y` with exact `y` keeps the significant figures of `x`. With an
  exact base, `y` is treated as for
  [`exp()`](https://rdrr.io/r/base/Log.html), so `10^y` has as many
  significant figures as `y` has decimal places. Otherwise it is
  calculated as `exp(y * log(x))`, applying the rules for each step.

- Logarithms:

  [`log()`](https://rdrr.io/r/base/Log.html),
  [`log10()`](https://rdrr.io/r/base/Log.html) and
  [`log2()`](https://rdrr.io/r/base/Log.html) have as many decimal
  places as their argument has significant figures (the digits after the
  decimal point of a logarithm reflect the argument's significant
  figures). `log1p(x)` uses the significant figures of `1 + x`.

- Exponentials:

  [`exp()`](https://rdrr.io/r/base/Log.html) has as many significant
  figures as its argument has decimal places, the reverse of
  [`log()`](https://rdrr.io/r/base/Log.html). `expm1(x)` has the decimal
  places of `exp(x)`.

- Other functions:

  [`sqrt()`](https://rdrr.io/r/base/MathFun.html), trigonometric and
  hyperbolic functions and their inverses,
  [`gamma()`](https://rdrr.io/r/base/Special.html),
  [`lgamma()`](https://rdrr.io/r/base/Special.html) and so on keep the
  significant figures of their argument.

- At least one figure:

  A non-zero result shows at least its leading digit, so
  `exp(sigfig(23, dp = -1))` is `1e10` to 1 significant figure.

- Summaries:

  [`sum()`](https://rdrr.io/r/base/sum.html),
  [`mean()`](https://rdrr.io/r/base/mean.html),
  [`median()`](https://rdrr.io/r/stats/median.html) and
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) keep the
  coarsest decimal places of all elements (excluding missing values if
  `na.rm = TRUE`). They use the displayed value of each element:
  rounding every element to the coarsest decimal places first would lose
  the sum of many fine values.
  [`weighted.mean()`](https://rdrr.io/r/stats/weighted.mean.html) does
  the same for the elements with non-zero weights, which are exact
  numbers. [`prod()`](https://rdrr.io/r/base/prod.html) keeps the fewest
  significant figures, multiplying one element at a time.
  [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`range()`](https://rdrr.io/r/base/range.html) give the smallest or
  largest element with its own precision, the same as
  [`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  and
  [`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  (comparing as `<` and `>` do, and keeping the first of elements which
  display equally), so `min(x)` is identical to `Reduce(pmin, x)`.
  [`summary()`](https://rdrr.io/r/base/summary.html) shows the minimum,
  quartiles, mean and maximum at their coarsest decimal places, so each
  statistic has the same.

- Differences and sequences:

  [`diff()`](https://rdrr.io/r/base/diff.html) subtracts elements, so
  each difference keeps the coarsest decimal places of its pair,
  including with `lag` and `differences`.
  [`seq()`](https://rdrr.io/r/base/seq.html) of a `sigfig` `from` has
  the coarsest decimal places of the arguments which determine it
  (`from`, and `by` or `to`), so
  `seq(sigfig(1, dp = 1), by = 0.5, length.out = 3)` is `1.0`, `1.5` and
  `2.0`.

- Functions which don't change precision:

  [`rev()`](https://rdrr.io/r/base/rev.html),
  [`sort()`](https://rdrr.io/r/base/sort.html),
  [`rep()`](https://rdrr.io/r/base/rep.html),
  [`head()`](https://rdrr.io/r/utils/head.html),
  [`tail()`](https://rdrr.io/r/utils/head.html),
  [`unique()`](https://rdrr.io/r/base/unique.html),
  [`split()`](https://rdrr.io/r/base/split.html),
  [`as.list()`](https://rdrr.io/r/base/list.html), and `[` keep the
  precision of each element they keep or reorder, and
  [`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  and
  [`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  give an element of one of their arguments, with its precision (sigfig
  has its own, as base R's use the first argument's).
  [`order()`](https://rdrr.io/r/base/order.html),
  [`rank()`](https://rdrr.io/r/base/rank.html),
  [`duplicated()`](https://rdrr.io/r/base/duplicated.html),
  [`xtfrm()`](https://rdrr.io/r/base/xtfrm.html) and
  [`cut()`](https://rdrr.io/r/base/cut.html) work on the displayed
  values and give plain vectors, factors or integers.

- Plain numbers:

  [`var()`](https://rdrr.io/r/stats/cor.html),
  [`sd()`](https://rdrr.io/r/stats/sd.html),
  [`IQR()`](https://rdrr.io/r/stats/IQR.html),
  [`cor()`](https://rdrr.io/r/stats/cor.html),
  [`scale()`](https://rdrr.io/r/base/scale.html) and
  [`ifelse()`](https://rdrr.io/r/base/ifelse.html) aren't generic, or
  only have methods for plain numbers, so give plain numbers from the
  full values, without precision
  ([`mad()`](https://rdrr.io/r/stats/mad.html) is built from
  [`median()`](https://rdrr.io/r/stats/median.html) so keeps a
  precision, from the rule for multiplication). Give the result the
  precision you intend, such as
  `sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))` for a standard
  deviation, which has the units of `x`, or
  `sf = min(get_sf(x), na.rm = TRUE)` for a variance.

- Cumulative:

  [`cumsum()`](https://rdrr.io/r/base/cumsum.html) keeps the coarsest
  decimal places of the elements so far, adding displayed values as
  [`sum()`](https://rdrr.io/r/base/sum.html) does,
  [`cummin()`](https://rdrr.io/r/base/cumsum.html) and
  [`cummax()`](https://rdrr.io/r/base/cumsum.html) give the extreme so
  far as [`min()`](https://rdrr.io/r/base/Extremes.html) and
  [`max()`](https://rdrr.io/r/base/Extremes.html) do, and
  [`cumprod()`](https://rdrr.io/r/base/cumsum.html) applies the rule for
  `*` to each product.

- Rounding:

  [`round()`](https://rdrr.io/r/base/Round.html) and
  [`signif()`](https://rdrr.io/r/base/Round.html) round the displayed
  value, and the precision becomes no finer than the digits rounded to,
  so exact numbers become known to those digits.
  [`floor()`](https://rdrr.io/r/base/Round.html),
  [`ceiling()`](https://rdrr.io/r/base/Round.html) and
  [`trunc()`](https://rdrr.io/r/base/Round.html) similarly reduce the
  known decimal places to no more than 0.
  [`sign()`](https://rdrr.io/r/base/sign.html) is exact.

- Exact results:

  Multiplying by an exact zero gives an exact zero, and `x^0`, `1^y` and
  `0^y` (positive `y`) are exact, whatever the precision of the other
  operand.

- Values that aren't finite:

  If an operand or the result is missing, infinite or `NaN`, the result
  keeps the coarsest decimal places of the inputs.

These rules approximate how uncertainty propagates, without tracking it:
for that, see the errors and quantities packages. Decimal places are
limited to between -1100 and 1100.

Logical operators (`&`, `|`, `!`,
[`any()`](https://rdrr.io/r/base/any.html),
[`all()`](https://rdrr.io/r/base/all.html)) are not supported, and
[`is.na()`](https://rdrr.io/r/base/NA.html),
[`is.nan()`](https://rdrr.io/r/base/is.finite.html),
[`is.finite()`](https://rdrr.io/r/base/is.finite.html) and
[`is.infinite()`](https://rdrr.io/r/base/is.finite.html) give logical
vectors based only on the value.

Base R finds methods for functions like
[`sum()`](https://rdrr.io/r/base/sum.html) with their first argument, so
use `sum(x, 1)` instead of `sum(1, x)`.

## Examples

``` r
# Addition: decimal places
sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
#> <sigfig[1]>
#> [1] 7.3

# Multiplication: significant figures
sigfig(1.5, 2) * sigfig(0.25, 2)
#> <sigfig[1]>
#> [1] 0.38
sigfig(4.98, 3) / 7
#> <sigfig[1]>
#> [1] 0.711

# Exact numbers scale the precision
sigfig(0.01, dp = 2) * 100
#> <sigfig[1]>
#> [1] 1
sigfig(3.2, dp = 1) * 1000
#> <sigfig[1]>
#> [1] 3200

# Zeros have an absolute uncertainty
sigfig(0.04, dp = 1) * 1000
#> <sigfig[1]>
#> [1] 0

# Logarithms and exponentials
log10(sigfig(1234, 4))
#> <sigfig[1]>
#> [1] 3.0913
exp(sigfig(2.303, dp = 3))
#> <sigfig[1]>
#> [1] 10.0
10^sigfig(2.5, dp = 1)
#> <sigfig[1]>
#> [1] 300

# Summaries
sum(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#> <sigfig[1]>
#> [1] 6.8
prod(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#> <sigfig[1]>
#> [1] 6.9
cumsum(sigfig(c(1.234, 5.6, 7.89), dp = c(3, 1, 2)))
#> <sigfig[3]>
#> [1] 1.234   6.8  14.7
round(sigfig(3.14159, 6), 2)
#> <sigfig[1]>
#> [1] 3.14
weighted.mean(sigfig(c(1.25, 2.5), dp = c(2, 1)), c(3, 1))
#> <sigfig[1]>
#> [1] 1.6
diff(sigfig(c(1.25, 2.5, 4), dp = c(2, 1, 0)))
#> <sigfig[2]>
#> [1] 1.3   2
seq(sigfig(1, dp = 1), by = 0.5, length.out = 3)
#> <sigfig[3]>
#> [1] 1.0 1.5 2.0

# Functions which aren't generic give plain numbers
x <- sigfig(c(1.25, 2.5, 4.125), dp = c(2, 1, 3))
sd(x)
#> [1] 1.44157
sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))
#> <sigfig[1]>
#> [1] 1.4
```
