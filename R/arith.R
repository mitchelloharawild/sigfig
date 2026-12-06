#' Arithmetic with significant figures
#'
#' Results are calculated using the full values. The precision of the result is
#' the coarsest known decimal places of the inputs, so `3.2 + 4.12` is `7.3`.
#' Ordinary numbers are exact, and don't affect the precision of the result.
#'
#' @details
#' \describe{
#'   \item{Arithmetic}{`+`, `-`, `*`, `/`, `^`, `%%` and `%/%` use the coarsest
#'     known decimal places of each pair of elements. Inputs must be the same size, or
#'     size 1.}
#'   \item{Summaries}{`sum()`, `prod()`, `mean()`, `min()`, `max()`, `range()`,
#'     `median()` and `quantile()` use the coarsest known decimal places of all
#'     elements (excluding missing values if `na.rm = TRUE`).}
#'   \item{Cumulative}{`cumsum()`, `cumprod()`, `cummin()` and `cummax()` use the
#'     coarsest known decimal places of the elements so far.}
#'   \item{Rounding}{`round()` and `signif()` round the value, and the precision
#'     becomes no finer than the digits rounded to. `floor()`, `ceiling()` and
#'     `trunc()` similarly reduce the known decimal places to no more than 0,
#'     while exact numbers remain exact. `sign()` is exact.}
#'   \item{Other functions}{`exp()`, `log()`, `sqrt()`, `abs()` and so on keep the
#'     precision of their input.}
#' }
#'
#' The result's precision is missing only if it is missing for all inputs.
#' Logical operators (`&`, `|`, `!`, `any()`, `all()`) are not supported, and
#' `is.na()`, `is.nan()`, `is.finite()` and `is.infinite()` give logical vectors
#' based only on the value.
#'
#' Base R finds methods for functions like `sum()` with their first argument, so
#' use `sum(x, 1)` instead of `sum(1, x)`.
#'
#' @name sigfig-arithmetic
#' @examples
#' sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
#' sigfig(3.2, dp = 1) * 2
#' sum(sigfig(c(1.234, 5.6), dp = c(3, 1)))
#' cumsum(sigfig(c(1.234, 5.6, 7.89), dp = c(3, 1, 2)))
#' round(sigfig(3.14159, 6), 2)
NULL

#' The decimal places of a result
#'
#' All operations obtain the precision of their result from here, so that the
#' rule can be changed. See _dev/arithmetic-precision.md for alternatives.
#'
#' @param op The name of the operation.
#' @param e1,e2 Operands: sigfig vectors, or plain numbers (which are exact).
#'   For `round()` and `signif()`, `e2` is the digits.
#' @param n The size of elementwise results.
#' @return An integer vector of decimal places, the size of the result.
#' @noRd
op_dp <- function(op, e1, e2 = NULL, n = length(e1)) {
  dp1 <- if (is_sigfig(e1)) dp_of(e1) else NA_integer_
  switch(
    op,
    # Reductions
    sum = , prod = , mean = , min = , max = , median = rle_coarsest(dp1),
    range = rle_rep(rle_coarsest(dp1), 2L),
    # `e2` is the probabilities
    quantile = rle_rep(rle_coarsest(dp1), length(e2)),
    # Cumulative
    cumsum = , cumprod = , cummin = , cummax = rle_cumcoarsest(dp1),
    # Rounding
    floor = , ceiling = , trunc = rle_cap(dp1, 0L),
    round = rle_coarsest2(dp1, as_rounding(e2), n),
    signif = rle_coarsest2(dp1, signif_digits(bare_value(e1), e2), n),
    sign = rle_rep(NA_integer_, n),
    # Elementwise
    {
      dp2 <- if (is_sigfig(e2)) dp_of(e2) else NA_integer_
      rle_coarsest2(dp1, dp2, n)
    }
  )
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

# vec_arith() ------------------------------------------------------------------

#' @export
#' @method vec_arith sigfig
vec_arith.sigfig <- function(op, x, y, ...) {
  UseMethod("vec_arith.sigfig", y)
}

#' @export
#' @method vec_arith.sigfig default
vec_arith.sigfig.default <- function(op, x, y, ...) {
  stop_incompatible_op(op, x, y)
}

#' @export
#' @method vec_arith.sigfig sigfig
vec_arith.sigfig.sigfig <- function(op, x, y, ...) {
  arith_sigfig(op, x, y)
}

#' @export
#' @method vec_arith.sigfig numeric
vec_arith.sigfig.numeric <- function(op, x, y, ...) {
  arith_sigfig(op, x, y)
}

#' @export
#' @method vec_arith.sigfig logical
vec_arith.sigfig.logical <- function(op, x, y, ...) {
  check_all_na(op, x, y, y)
  arith_sigfig(op, x, y)
}

#' @export
#' @method vec_arith.sigfig MISSING
vec_arith.sigfig.MISSING <- function(op, x, y, ...) {
  switch(
    op,
    "+" = x,
    "-" = new_sigfig(-bare_value(x), op_dp(op, x)),
    stop_incompatible_op(op, x, y)
  )
}

#' @export
#' @method vec_arith.numeric sigfig
vec_arith.numeric.sigfig <- function(op, x, y, ...) {
  arith_sigfig(op, x, y)
}

#' @export
#' @method vec_arith.logical sigfig
vec_arith.logical.sigfig <- function(op, x, y, ...) {
  check_all_na(op, x, y, x)
  arith_sigfig(op, x, y)
}

check_all_na <- function(op, x, y, lgl) {
  if (!all(is.na(lgl))) stop_incompatible_op(op, x, y)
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
  vec_size_common(x = bare_value(x), y = bare_value(y), .call = NULL)
}

arith_sigfig <- function(op, x, y) {
  # Logical operators have no meaningful precision
  fn <- switch(
    op,
    "+" = `+`, "-" = `-`, "*" = `*`, "/" = `/`, "^" = `^`,
    "%%" = `%%`, "%/%" = `%/%`,
    stop_incompatible_op(op, x, y)
  )
  vx <- operand_value(x, "x")
  vy <- operand_value(y, "y")
  n <- size_common2(vx, vy)
  code <- match(op, c("+", "-", "*", "/"))
  value <- if (is.na(code)) {
    fn(bare_value(vx), bare_value(vy))
  } else {
    .Call(C_sigfig_arith, code, vx, vy, n)
  }
  new_sigfig(value, op_dp(op, x, y, n))
}
