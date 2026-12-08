# Changelog

## sigfig 0.1.0

- Initial CRAN release.
  [`sigfig()`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig.md)
  creates numbers with known precision, given as significant figures
  (`sf`) or decimal places (`dp`). Digits hidden beyond the precision
  never change what a result means, and full values are kept where they
  can’t, so rounding error doesn’t accumulate.
- Arithmetic follows the conventional rules for significant figures (see
  [`?"sigfig-arithmetic"`](https://pkg.mitchelloharawild.com/sigfig/reference/sigfig-arithmetic.md)).
  Addition and subtraction keep the fewest decimal places, rounding both
  operands to it first (so `3.14 - 3.1` is `0.0`), and multiplication
  and division the fewest significant figures, using full values. Plain
  numbers are exact, so scale the precision without limiting it:
  `sigfig(0.01, dp = 2) * 100` is `1`. A value displayed as zero has an
  absolute uncertainty, which multiplication scales, and multiplying by
  an exact zero gives an exact zero. Functions which jump
  ([`floor()`](https://rdrr.io/r/base/Round.html),
  [`round()`](https://rdrr.io/r/base/Round.html), `%%`,
  [`as.integer()`](https://rdrr.io/r/base/integer.html), …) use the
  displayed values, as comparisons do, and so do functions at points
  where they are undefined or infinite:
  `sigfig(2, dp = 1) / sigfig(0.04, dp = 1)` is `Inf`, and
  [`log()`](https://rdrr.io/r/base/Log.html) of it is `-Inf`.
- Logarithms have as many decimal places as their argument has
  significant figures, and [`exp()`](https://rdrr.io/r/base/Log.html) as
  many significant figures as its argument has decimal places. Powers,
  [`sqrt()`](https://rdrr.io/r/base/MathFun.html) and other functions
  keep their argument’s significant figures.
  [`sum()`](https://rdrr.io/r/base/sum.html),
  [`mean()`](https://rdrr.io/r/base/mean.html) and other summaries keep
  the fewest decimal places, and
  [`prod()`](https://rdrr.io/r/base/prod.html) the fewest significant
  figures. [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`range()`](https://rdrr.io/r/base/range.html) give the extreme
  element with its own precision, as do
  [`pmin()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md)
  and
  [`pmax()`](https://pkg.mitchelloharawild.com/sigfig/reference/pmin.md),
  which sigfig provides as base R’s give every element the first
  argument’s precision.
- [`get_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
  [`get_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
  [`set_dp()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md),
  [`set_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
  and
  [`dp_runs()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
  give and replace the precision, and
  [`as.double()`](https://rdrr.io/r/base/double.html) gives the full
  values.
  [`get_sf()`](https://pkg.mitchelloharawild.com/sigfig/reference/get_dp.md)
  of zero is `dp + 1`, as `sigfig(0, sf)` has `sf - 1` decimal places.
- `sigfig` vectors are ordinary double vectors with the decimal places
  in a `"dp"` attribute, so they are numeric, and saved vectors can be
  used as plain numbers without the package (even with vctrs loaded:
  vctrs is only suggested, for tibble and dplyr).
- The decimal places are stored with run length encoding using ALTREP,
  so repeated precision uses little memory.
- Common functions keep the precision of the elements they keep, reorder
  or compare ([`rev()`](https://rdrr.io/r/base/rev.html),
  [`sort()`](https://rdrr.io/r/base/sort.html),
  [`unique()`](https://rdrr.io/r/base/unique.html),
  [`head()`](https://rdrr.io/r/utils/head.html),
  [`split()`](https://rdrr.io/r/base/split.html),
  [`as.list()`](https://rdrr.io/r/base/list.html) and so on).
  [`diff()`](https://rdrr.io/r/base/diff.html) uses the subtraction
  rule, [`weighted.mean()`](https://rdrr.io/r/stats/weighted.mean.html)
  the coarsest decimal places of the elements with weight, and
  [`seq()`](https://rdrr.io/r/base/seq.html) of a `sigfig` the coarsest
  of the arguments determining it.
  [`all.equal()`](https://rdrr.io/r/base/all.equal.html) compares values
  and decimal places, and
  [`summary()`](https://rdrr.io/r/base/summary.html) shows each
  statistic at the coarsest decimal places. Functions which aren’t
  generic, such as [`var()`](https://rdrr.io/r/stats/cor.html),
  [`sd()`](https://rdrr.io/r/stats/sd.html) and
  [`ifelse()`](https://rdrr.io/r/base/ifelse.html), give plain numbers.
