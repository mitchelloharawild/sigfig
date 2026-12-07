#' Arithmetic with significant figures
#'
#' The precision of results follows the conventional rules for significant
#' figures: addition and subtraction keep the fewest decimal places, while
#' multiplication and division keep the fewest significant figures. So
#' `3.2 + 4.12` is `7.3`, and `1.5 * 0.25` is `0.38`.
#'
#' Addition and subtraction first round both operands to that common
#' precision, so `3.14 - 3.1` is `0.0` whatever the hidden digits of `3.1`,
#' and `x == y` exactly when `x - y == 0`. Multiplication, division and other
#' functions are continuous, so use the full values: digits hidden beyond the
#' precision can't change their result by more than its precision, and keeping
#' them avoids accumulating rounding error. Ordinary numbers are exact, so they don't limit the precision of the
#' result, and scale it correctly: `sigfig(0.01, dp = 2) * 100` is `1`.
#'
#' @details
#' Significant figures are counted on the displayed value, so `0.996` known to
#' 2 decimal places (`1.00`) has 3. The result's decimal places are found from
#' its magnitude once rounded, so `9.96` to 2 significant figures is `10`.
#' The precision of a result is missing only if all inputs are exact.
#'
#' \describe{
#'   \item{Addition and subtraction}{`+`, `-` and `%%` keep the coarsest known
#'     decimal places of each pair of elements, as absolute uncertainties add,
#'     and round both elements to it first (exact numbers too, as in
#'     comparisons). So adding many small values to a coarse running total
#'     one at a time loses them: use `sum()`.
#'     Unary `-` and `+` and `abs()` keep the decimal places.}
#'   \item{Multiplication and division}{`*` and `/` keep the fewest
#'     significant figures of each pair, as relative uncertainties add.
#'     `%/%` is `floor(x / y)`, so is the same with at most 0 decimal places.}
#'   \item{Jumps and singularities}{Digits hidden beyond the precision never
#'     change what a result means. Functions which jump use the displayed
#'     values, as comparisons do: `floor()`, `ceiling()`, `trunc()`,
#'     `round()`, `signif()`, `sign()`, `%/%`, `%%`, `as.integer()` and
#'     `cut()`. So `floor(x)` is `3` when `x` displays as `3.0`, even if it
#'     hides 2.96, and `round()` of `2.5` hiding 2.54 is `2` (to even).
#'     Other functions use the full values, except where the full or displayed
#'     values give a result which isn't finite, or an argument displays as a
#'     point where the function is undefined or infinite (such as zero for
#'     `/` and `log()`): there the displayed values decide. So
#'     `sigfig(2, dp = 1) / sigfig(0.04, dp = 1)` is `Inf`, like `2 / 0`,
#'     `0.0 / 0.0` is `NaN`, `log(0.0)` is `-Inf`, `sqrt()` of `0.0` hiding
#'     `-0.04` is `0`, and `asin()` of `1.0` hiding `1.04` is `1.6`.}
#'   \item{Zero}{A value displayed as zero has no significant figures: its
#'     uncertainty is half a unit in its last decimal place. Multiplying it
#'     scales that uncertainty, so `0.0` (from `0.04`) times `1000` is known
#'     to the nearest hundred, displayed as `0`; divided by `15` it is `0.00`.
#'     Two zeros multiplied, or results which aren't finite (such as division by
#'     zero), keep the coarsest decimal places. As a function's argument (below), zero keeps its decimal places.}
#'   \item{Powers}{`x^y` with exact `y` keeps the significant figures of `x`.
#'     With an exact base, `y` is treated as for `exp()`, so `10^y` has as
#'     many significant figures as `y` has decimal places. Otherwise it is
#'     calculated as `exp(y * log(x))`, applying the rules for each step.}
#'   \item{Logarithms}{`log()`, `log10()` and `log2()` have as many decimal
#'     places as their argument has significant figures (the digits after the
#'     decimal point of a logarithm reflect the argument's significant
#'     figures). `log1p(x)` uses the significant figures of `1 + x`.}
#'   \item{Exponentials}{`exp()` has as many significant figures as its
#'     argument has decimal places, the reverse of `log()`. `expm1(x)` has the
#'     decimal places of `exp(x)`.}
#'   \item{Other functions}{`sqrt()`, trigonometric and hyperbolic functions
#'     and their inverses, `gamma()`, `lgamma()` and so on keep the significant
#'     figures of their argument.}
#'   \item{At least one figure}{A non-zero result shows at least its leading
#'     digit, so `exp(sigfig(23, dp = -1))` is `1e10` to 1 significant figure.}
#'   \item{Summaries}{`sum()`, `mean()`, `median()` and `quantile()` keep the
#'     coarsest decimal places of all elements (excluding missing values if
#'     `na.rm = TRUE`). They use the displayed
#'     value of each element: rounding every element to the coarsest decimal
#'     places first would lose the sum of many fine values. `weighted.mean()` does the
#'     same for the elements with non-zero weights, which are exact numbers.
#'     `prod()` keeps the fewest significant figures, multiplying one element
#'     at a time. `min()`, `max()` and `range()` give the smallest or largest
#'     element with its own precision, the same as [pmin()] and [pmax()]
#'     (comparing as `<` and `>` do, and keeping the first of elements which
#'     display equally), so `min(x)` is identical to `Reduce(pmin, x)`. `summary()` shows the minimum, quartiles, mean and maximum
#'     at their coarsest decimal places, so each statistic has the same.}
#'   \item{Differences and sequences}{`diff()` subtracts elements, so each
#'     difference keeps the coarsest decimal places of its pair, including
#'     with `lag` and `differences`. `seq()` of a `sigfig` `from` has the
#'     coarsest decimal places of the arguments which determine it (`from`,
#'     and `by` or `to`), so `seq(sigfig(1, dp = 1), by = 0.5,
#'     length.out = 3)` is `1.0`, `1.5` and `2.0`.}
#'   \item{Functions which don't change precision}{`rev()`, `sort()`, `rep()`,
#'     `head()`, `tail()`, `unique()`, `split()`, `as.list()`, and `[`
#'     keep the precision of each element they keep or reorder, and [pmin()]
#'     and [pmax()] give an element of one of their arguments, with its
#'     precision (sigfig has its own, as base R's use the first argument's). `order()`, `rank()`, `duplicated()`,
#'     `xtfrm()` and `cut()` work on the displayed values and give plain
#'     vectors, factors or integers.}
#'   \item{Plain numbers}{`var()`, `sd()`, `IQR()`, `cor()`, `scale()` and
#'     `ifelse()` aren't generic, or only have methods for plain numbers, so
#'     give plain numbers from the full values, without precision (`mad()`
#'     is built from `median()` so keeps a precision, from the rule for
#'     multiplication). Give the result the precision you intend, such as
#'     `sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))` for a standard
#'     deviation, which has the units of `x`, or `sf = min(get_sf(x), na.rm =
#'     TRUE)` for a variance.}
#'   \item{Cumulative}{`cumsum()` keeps the coarsest decimal places of the
#'     elements so far, adding displayed values as `sum()` does, `cummin()` and
#'     `cummax()` give the extreme so far as `min()` and `max()` do, and
#'     `cumprod()` applies the rule for `*` to each product.}
#'   \item{Rounding}{`round()` and `signif()` round the displayed value, and the
#'     precision becomes no finer than the digits rounded to, so exact numbers
#'     become known to those digits. `floor()`, `ceiling()` and `trunc()`
#'     similarly reduce the known decimal places to no more than 0. `sign()`
#'     is exact.}
#'   \item{Exact results}{Multiplying by an exact zero gives an exact zero,
#'     and `x^0`, `1^y` and `0^y` (positive `y`) are exact, whatever the
#'     precision of the other operand.}
#'   \item{Values that aren't finite}{If an operand or the result is missing,
#'     infinite or `NaN`, the result keeps the coarsest decimal places of the
#'     inputs.}
#' }
#'
#' These rules approximate how uncertainty propagates, without tracking it:
#' for that, see the errors and quantities packages. Decimal places are
#' limited to between -1100 and 1100.
#'
#' Logical operators (`&`, `|`, `!`, `any()`, `all()`) are not supported, and
#' `is.na()`, `is.nan()`, `is.finite()` and `is.infinite()` give logical vectors
#' based only on the value.
#'
#' Base R finds methods for functions like `sum()` with their first argument, so
#' use `sum(x, 1)` instead of `sum(1, x)`.
#'
#' @name sigfig-arithmetic
#' @examples
#' # Addition: decimal places
#' sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
#'
#' # Multiplication: significant figures
#' sigfig(1.5, 2) * sigfig(0.25, 2)
#' sigfig(4.98, 3) / 7
#'
#' # Exact numbers scale the precision
#' sigfig(0.01, dp = 2) * 100
#' sigfig(3.2, dp = 1) * 1000
#'
#' # Zeros have an absolute uncertainty
#' sigfig(0.04, dp = 1) * 1000
#'
#' # Logarithms and exponentials
#' log10(sigfig(1234, 4))
#' exp(sigfig(2.303, dp = 3))
#' 10^sigfig(2.5, dp = 1)
#'
#' # Summaries
#' sum(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#' prod(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#' cumsum(sigfig(c(1.234, 5.6, 7.89), dp = c(3, 1, 2)))
#' round(sigfig(3.14159, 6), 2)
#' weighted.mean(sigfig(c(1.25, 2.5), dp = c(2, 1)), c(3, 1))
#' diff(sigfig(c(1.25, 2.5, 4), dp = c(2, 1, 0)))
#' seq(sigfig(1, dp = 1), by = 0.5, length.out = 3)
#'
#' # Functions which aren't generic give plain numbers
#' x <- sigfig(c(1.25, 2.5, 4.125), dp = c(2, 1, 3))
#' sd(x)
#' sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE))
NULL

#' The decimal places of a result
#'
#' All operations obtain the precision of their result from here, so that the
#' rules are in one place (see ?sigfig-arithmetic and
#' _dev/arithmetic-precision.md). Rules using decimal places only work on runs
#' (src/rle.c); those using significant figures depend on the values, so are
#' elementwise (src/precision.c).
#'
#' @param op The name of the operation.
#' @param e1,e2 Operands: sigfig vectors, or plain numbers (which are exact).
#'   For `round()` and `signif()`, `e2` is the digits, and for `quantile()` the
#'   probabilities.
#' @param n The size of elementwise results.
#' @param value The result's values, for rules using significant figures.
#' @return An integer vector of decimal places, the size of the result.
#' @noRd
op_dp <- function(op, e1, e2 = NULL, n = length(e1), value = NULL) {
  dp1 <- if (is_sigfig(e1)) dp_of(e1) else NA_integer_
  switch(
    op,
    # Decimal places: absolute uncertainty. Comparison uses the same.
    "+" = , "-" = , "%%" = ,
    "==" = , "!=" = , "<" = , "<=" = , ">" = , ">=" = {
      dp2 <- if (is_sigfig(e2)) dp_of(e2) else NA_integer_
      rle_coarsest2(dp1, dp2, n)
    },
    abs = dp1,
    sum = , mean = , median = , weighted.mean = rle_coarsest(dp1),
    seq = rle_rep(rle_coarsest(dp1), n),
    quantile = rle_rep(rle_coarsest(dp1), length(e2)),
    cumsum = rle_cumcoarsest(dp1),
    # Significant figures: relative uncertainty
    "*" = , "/" = , "%/%" = , "^" = {
      dp2 <- if (is_sigfig(e2)) dp_of(e2) else NA_integer_
      code <- match(op, c("*", "/", "%/%", "^"))
      .Call(
        C_sigfig_dp_binary, code,
        operand_value(e1, "e1"), dp1, operand_value(e2, "e2"), dp2, value
      )
    },
    cumprod = .Call(C_sigfig_dp_cumprod, e1, dp1, value),
    prod = {
      dp <- .Call(C_sigfig_dp_cumprod, e1, dp1, cumprod(bare_value(e1)))
      n <- length(dp)
      if (n) dp[n] else NA_integer_
    },
    log = , log2 = , log10 = math_dp(2L, e1, dp1, value),
    log1p = math_dp(3L, e1, dp1, value),
    exp = math_dp(4L, e1, dp1, value),
    expm1 = math_dp(5L, e1, dp1, value),
    # Rounding
    # Known to no finer than the units, exact numbers included (as round())
    floor = , ceiling = , trunc = rle_coarsest2(dp1, 0L, n),
    round = rle_coarsest2(dp1, as_rounding(e2), n),
    signif = rle_coarsest2(dp1, signif_digits(bare_value(e1), e2), n),
    sign = rle_rep(NA_integer_, n),
    # Other functions keep the significant figures of their argument
    math_dp(1L, e1, dp1, value)
  )
}

# Elementwise functions, see sigfig_dp_math() in src/precision.c
math_dp <- function(code, x, dp, value) {
  .Call(C_sigfig_dp_math, code, x, dp, as.double(value))
}

# Digits for round(), which need not be whole numbers
as_rounding <- function(digits) {
  digits <- floor(digits + 0.5)
  as.integer(pmax(pmin(digits, max_digits), -max_digits))
}

# Decimal places retained by signif(), from the rounded value as 9.96 becomes 10
signif_digits <- function(x, digits) {
  digits <- pmax(1, floor(digits + 0.5))
  mag <- floor(log10(abs(signif(x, digits))))
  mag[!is.finite(mag)] <- NA
  as_rounding(digits - 1 - mag)
}

# Ops ------------------------------------------------------------------------

#' @export
Ops.sigfig <- function(e1, e2) {
  if (nargs() == 1L) {
    return(switch(
      .Generic,
      "+" = e1,
      "-" = new_sigfig(-bare_value(e1), op_dp("-", e1)),
      stop_op(.Generic, e1, call = NULL)
    ))
  }
  for (e in list(e1, e2)) {
    if (!is_sigfig(e) && !is_plain_number(e)) stop_op(.Generic, e1, e2, call = NULL)
  }
  if (.Generic %in% c("==", "!=", "<", "<=", ">", ">=")) {
    return(compare_sigfig(.Generic, e1, e2))
  }
  arith_sigfig(.Generic, e1, e2)
}

# sigfig vectors are used as they are, as copying them to remove attributes
# costs as much as the operation. C routines ignore their attributes.
operand_value <- function(x, arg) {
  if (is_sigfig(x)) x else as_bare_double(x, arg, call = NULL)
}

# Common size of vectors which are size 1 or n, without vec_size() (which
# would copy sigfig values for their proxy)
size_common2 <- function(x, y) {
  nx <- length(x)
  ny <- length(y)
  if (nx == ny || ny == 1L) return(nx)
  if (nx == 1L) return(ny)
  common_size(e1 = x, e2 = y, .call = NULL)
}

# A sigfig vector with its displayed values (plain numbers are unchanged)
as_displayed <- function(x) {
  if (!is_sigfig(x)) return(x)
  dp <- dp_of(x)
  new_sigfig(sigfig_round(x, dp), dp)
}

# Results are calculated from full values, except at a singularity or the edge
# of a function's domain, where the displayed values decide: if either gives a
# result which isn't finite, the displayed values' result is used. So 2.0 / 0.0
# is Inf, though 0.0 may hide 0.04. `cand` are the elements to check, and
# `f(i)` gives the result of the displayed values of elements `i`.
use_displayed <- function(value, cand, f) {
  if (!length(cand)) return(value)
  wd <- suppressWarnings(f(cand))
  use <- !is.finite(value[cand]) | !is.finite(wd)
  value[cand[use]] <- wd[use]
  value
}

# Elements of x (size 1 or n) displaying as a point of `kind` (see
# sigfig_displayed_at() in src/round.c): 1 zero, 2 one or minus one, 3 minus
# one, 4 one, 5 a non-positive whole number, 6 an odd multiple of a half. With
# `value` (size n), also where it isn't finite though x isn't missing.
displayed_at <- function(x, kind, n = length(x), value = NULL) {
  if (!is_sigfig(x)) return(integer())
  if (length(x) == 1L && n != 1L) {
    i <- .Call(C_sigfig_displayed_at, x, dp_of(x), kind, NULL)
    if (length(i)) return(seq_len(n))
    return(if (is.null(value)) integer() else which(!is.finite(value)))
  }
  .Call(C_sigfig_displayed_at, x, dp_of(x), kind, value)
}

# The displayed values of elements i of x (size 1 or n)
displayed_index <- function(x, i) {
  if (length(x) == 1L) i <- rep_len(1L, length(i))
  if (!is_sigfig(x)) return(.subset(x, i))
  sigfig_round(.subset(x, i), .subset(dp_of(x), i))
}

# For *, / and ^: singular where an operand displays as zero, or the result
# isn't finite
singular_binary <- function(fn, x, y, n, value) {
  if (!is_sigfig(x) && !is_sigfig(y)) return(value)
  # Non-finite results are found with a sigfig operand's zeros (or alone)
  cand <- if (is_sigfig(x)) {
    c(displayed_at(x, 1L, n, value), displayed_at(y, 1L, n))
  } else {
    displayed_at(y, 1L, n, value)
  }
  if (!length(cand)) return(value)
  cand <- sort(unique(cand))
  use_displayed(value, cand, function(i) {
    fn(displayed_index(x, i), displayed_index(y, i))
  })
}

arith_sigfig <- function(op, x, y) {
  # Logical operators have no meaningful precision
  fn <- switch(
    op,
    "+" = `+`, "-" = `-`, "*" = `*`, "/" = `/`, "^" = `^`,
    "%%" = `%%`, "%/%" = `%/%`,
    stop_op(op, x, y, call = NULL)
  )
  vx <- operand_value(x, "x")
  vy <- operand_value(y, "y")
  n <- size_common2(vx, vy)
  # Both operands are first rounded to their common (coarsest) precision, so
  # the result is that of the displayed values: 3.14 - 3.1 is 0.0, and x == y
  # exactly when x - y == 0.
  if (op %in% c("+", "-")) {
    dp <- op_dp(op, x, y, n)
    value <- .Call(C_sigfig_add_round, match(op, c("+", "-")), vx, vy, dp, n)
    return(new_sigfig(value, dp))
  }
  # Remainders and integer division jump, so use the displayed values
  if (op %in% c("%%", "%/%")) {
    x <- as_displayed(x)
    y <- as_displayed(y)
    value <- fn(bare_value(operand_value(x, "x")), bare_value(operand_value(y, "y")))
    return(new_sigfig(value, op_dp(op, x, y, n, value)))
  }
  code <- match(op, c("*", "/"))
  value <- if (is.na(code)) {
    fn(bare_value(vx), bare_value(vy))
  } else {
    .Call(C_sigfig_arith, code + 2L, vx, vy, n)
  }
  value <- singular_binary(fn, x, y, n, value)
  new_sigfig(value, op_dp(op, x, y, n, value))
}
