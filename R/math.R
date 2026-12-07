#' @export
Math.sigfig <- function(x, ...) {
  math_sigfig(.Generic, x, ...)
}

#' @export
Summary.sigfig <- function(..., na.rm = FALSE) {
  dots <- list(...)
  x <- if (length(dots) == 1L) dots[[1L]] else combine_sigfig(dots)
  math_sigfig(.Generic, x, na.rm = na.rm)
}

math_sigfig <- function(.fn, .x, ...) {
  switch(
    .fn,
    sum = , prod = , mean = math_summary(.fn, .x, ...),
    min = , max = , range = , cummin = , cummax = math_extreme(.fn, .x, ...),
    is.nan = , is.finite = , is.infinite = {
      getExportedValue("base", .fn)(bare_value(.x))
    },
    cumsum = new_sigfig(cumsum(displayed(.x)), op_dp("cumsum", .x)),
    cumprod = {
      value <- getExportedValue("base", .fn)(bare_value(.x))
      new_sigfig(value, op_dp(.fn, .x, value = value))
    },
    # Functions which jump use the displayed values, so floor(3.0) is 3 even
    # if 3.0 hides 2.96
    floor = , ceiling = , trunc = , sign = {
      value <- getExportedValue("base", .fn)(displayed(.x))
      new_sigfig(value, op_dp(.fn, .x, value = value))
    },
    round = math_round(.x, ...),
    signif = math_signif(.x, ...),
    any = , all = {
      cli_abort("{.fn {(.fn)}} is not supported for {.cls sigfig} vectors.", call = NULL)
    },
    {
      fn <- getExportedValue("base", .fn)
      value <- math_value(fn, .x, ..., .fn = .fn)
      new_sigfig(value, op_dp(.fn, .x, value = value))
    }
  )
}

# Continuous functions use the full values, except at a singularity or the edge
# of their domain, where the displayed values decide (see use_displayed()):
# where the full values give a result which isn't finite (such as sqrt(-0.0)
# or asin(1.0) of 1.04), or the displayed value is where the function is
# undefined or infinite (such as log(0.0) of 0.04).
math_value <- function(fn, x, ..., .fn) {
  v <- bare_value(x)
  value <- suppressWarnings(fn(v, ...))
  kind <- switch(
    .fn,
    log = , log10 = , log2 = , sqrt = 1L,
    asin = , acos = , atanh = 2L,
    log1p = 3L,
    acosh = 4L,
    gamma = , lgamma = , digamma = , trigamma = 5L,
    tanpi = 6L,
    NA_integer_
  )
  cand <- displayed_at(x, if (is.na(kind)) 0L else kind, value = as.double(value))
  if (length(cand)) {
    value <- use_displayed(value, cand, function(i) fn(displayed_index(x, i), ...))
    # New NaNs can only be among the candidates
    if (any(is.nan(value[cand]) & !is.nan(v[cand]))) {
      warning("NaNs produced", call. = FALSE)
    }
  }
  value
}

# min() and max() give the smallest or largest element, with its precision, as
# pmin() and pmax() do: each element is compared with the extreme so far as `<`
# and `>` compare them, keeping the first of those displaying equally. So
# min(x) is identical to Reduce(pmin, x).
math_extreme <- function(.fn, .x, na.rm = FALSE) {
  .x <- drop_missing(.x, na.rm)
  if (.fn == "range") {
    return(c(math_extreme("min", .x), math_extreme("max", .x)))
  }
  is_max <- .fn %in% c("max", "cummax")
  if (!length(.x) && .fn %in% c("min", "max")) {
    inf <- if (is_max) -Inf else Inf
    warning(
      "no non-missing arguments to ", .fn, "; returning ", inf,
      call. = FALSE
    )
    return(sigfig(inf))
  }
  i <- .Call(C_sigfig_extreme, .x, dp_of(.x), is_max, .fn %in% c("cummin", "cummax"))
  .x[i]
}

drop_missing <- function(x, na.rm) {
  if (na.rm && anyNA(x)) x[!is.na(x)] else x
}

math_summary <- function(.fn, .x, ..., na.rm = FALSE) {
  fn <- getExportedValue("base", .fn)
  .x <- drop_missing(.x, na.rm)
  # Sums add the displayed values (products are continuous, so use full values)
  v <- if (.fn %in% c("sum", "mean")) displayed(.x) else bare_value(.x)
  value <- as.double(fn(v, ...))
  new_sigfig(value, op_dp(.fn, .x, value = value))
}

# The values as displayed, each rounded to its own decimal places
displayed <- function(x) {
  sigfig_round(x, dp_of(x))
}

# Digits must be the size of x or 1, like arithmetic.
check_rounding <- function(x, digits, call = caller_env()) {
  digits <- as_bare_double(digits, "digits", call = call)
  if (anyNA(digits)) cli_abort("{.arg digits} can't be missing.", call = call)
  common_size(x = x, digits = digits, .call = call)
  digits
}

# Rounding jumps, so rounds the displayed value: round(2.5) is 2 (to even),
# even if 2.5 hides 2.54
math_round <- function(x, digits = 0, ...) {
  digits <- check_rounding(x, digits)
  x <- as_displayed(x)
  new_sigfig(round(bare_value(x), digits), op_dp("round", x, digits))
}

math_signif <- function(x, digits = 6, ...) {
  digits <- check_rounding(x, digits)
  x <- as_displayed(x)
  new_sigfig(signif(bare_value(x), digits), op_dp("signif", x, digits))
}

#' @export
cut.sigfig <- function(x, ...) {
  cut(displayed(x), ...)
}

#' @export
mean.sigfig <- function(x, ..., na.rm = FALSE) {
  math_sigfig("mean", x, ..., na.rm = na.rm)
}

#' @export
median.sigfig <- function(x, na.rm = FALSE, ...) {
  x <- drop_missing(x, na.rm)
  new_sigfig(as.double(median(displayed(x))), op_dp("median", x))
}

#' @export
quantile.sigfig <- function(x, probs = seq(0, 1, 0.25), na.rm = FALSE, ...) {
  x <- drop_missing(x, na.rm)
  args <- list(...)
  # sigfig vectors can't have names
  args$names <- NULL
  out <- do.call(quantile, c(list(displayed(x), probs, names = FALSE), args))
  new_sigfig(as.double(out), op_dp("quantile", x, probs))
}

# Weights are exact (plain numbers), and elements with no weight aren't used.
#' @export
weighted.mean.sigfig <- function(x, w, ..., na.rm = FALSE) {
  value <- displayed(x)
  if (missing(w)) return(mean(x, na.rm = na.rm))
  w <- as_bare_double(w, "w")
  if (length(w) != length(x)) {
    cli_abort("{.arg x} and {.arg w} must be the same size.")
  }
  if (na.rm) {
    keep <- !is.na(x)
    x <- x[keep]
    value <- value[keep]
    w <- w[keep]
  }
  out <- as.double(stats::weighted.mean(value, w, na.rm = FALSE))
  used <- x[is.na(w) | w != 0]
  if (!length(used)) used <- x
  new_sigfig(out, op_dp("weighted.mean", used))
}

# seq() of a sigfig `from`: the values of each term are from + k * by, so have
# the coarsest decimal places of the arguments determining them.
#' @export
seq.sigfig <- function(from, to, by, length.out = NULL, along.with = NULL, ...) {
  args <- list(from = bare_value(from))
  used <- list(from)
  sized <- !is.null(length.out) || !is.null(along.with)
  if (!missing(to)) {
    args$to <- as_bare_double(to, "to")
    # With `by`, or without a size, `to` is only a bound
    if (missing(by) && sized) used <- c(used, list(to))
  }
  if (!missing(by)) {
    args$by <- as_bare_double(by, "by")
    used <- c(used, list(by))
  }
  args$length.out <- length.out
  args$along.with <- along.with
  value <- as.double(do.call(seq, c(args, list(...))))
  used <- combine_sigfig(used)
  new_sigfig(value, op_dp("seq", used, n = length(value)))
}

#' @export
all.equal.sigfig <- function(target, current, ..., check.dp = TRUE) {
  msg <- NULL
  if (!is_sigfig(current)) {
    if (!is.numeric(current) || is.object(current)) {
      return(paste0("target is sigfig, current is ", paste(class(current), collapse = ", ")))
    }
    if (check.dp) msg <- "target is sigfig, current is numeric (exact)"
    current <- sigfig(as_bare_double(current))
  }
  if (length(target) != length(current)) {
    return(paste0("Lengths (", length(target), ", ", length(current), ") differ"))
  }
  values <- all.equal(bare_value(target), bare_value(current), ...)
  if (!isTRUE(values)) msg <- c(msg, values)
  if (check.dp && is.null(msg)) {
    dp1 <- rle_expand(dp_of(target))
    dp2 <- rle_expand(dp_of(current))
    differ <- which(dp1 != dp2 | is.na(dp1) != is.na(dp2))
    if (length(differ)) {
      msg <- paste0("Decimal places differ in ", length(differ), " element",
        if (length(differ) > 1L) "s", " (first is element ", differ[1L], ")")
    }
  }
  if (is.null(msg)) TRUE else msg
}

#' Parallel minima and maxima of numbers with significant figures
#'
#' Like [base::pmin()] and [base::pmax()], but when any argument is a
#' [sigfig()] vector, each element of the result is the smallest (or largest)
#' element with its own precision. Elements are compared as `<` and `>` compare
#' them, keeping the earlier argument's element when they display equally.
#' [min()] and [max()] give the same for all elements of a vector, so
#' `min(x)` is identical to `Reduce(pmin, x)`.
#'
#' Base R's versions give the result the attributes of the first argument, so
#' the precision of the first argument is used for every element. Without
#' `sigfig` vectors, these call base R's.
#'
#' @param ... Numeric or [sigfig()] vectors, of size 1 or a common size.
#' @param na.rm Whether to remove missing values, as in [base::pmin()].
#' @return A [sigfig()] vector, or as [base::pmin()] if no argument is one.
#' @examples
#' x <- sigfig(c(1.234, 2.5), dp = c(3, 1))
#' y <- sigfig(c(100, 1.25), dp = c(-1, 2))
#' pmin(x, y)
#' pmax(x, y)
#' min(c(x, y))
#' @export
pmin <- function(..., na.rm = FALSE) {
  args <- list(...)
  if (!any(vapply(args, is_sigfig, logical(1)))) {
    return(base::pmin(..., na.rm = na.rm))
  }
  parallel_extreme(args, is_max = FALSE, na.rm = na.rm)
}

#' @rdname pmin
#' @export
pmax <- function(..., na.rm = FALSE) {
  args <- list(...)
  if (!any(vapply(args, is_sigfig, logical(1)))) {
    return(base::pmax(..., na.rm = na.rm))
  }
  parallel_extreme(args, is_max = TRUE, na.rm = na.rm)
}

# As base::pmin(), without restoring the first argument's attributes
parallel_extreme <- function(args, is_max, na.rm, call = caller_env()) {
  args <- lapply(seq_along(args), function(i) {
    as_operand(args[[i]], paste0("..", i), call = call)
  })
  names(args) <- paste0("..", seq_along(args))
  n <- do.call(common_size, c(args, list(.call = call)))
  args <- lapply(args, function(a) if (length(a) == n) a else a[rep_len(1L, n)])
  out <- args[[1L]]
  for (each in args[-1L]) {
    na_out <- is.na(out)
    na_each <- is.na(each)
    if (na.rm) {
      out[na_out] <- each[na_out]
      each[na_each] <- out[na_each]
    }
    change <- if (is_max) out < each else out > each
    change[is.na(change)] <- FALSE
    out[change] <- each[change]
    if (!na.rm) out[na_out | na_each] <- NA
  }
  out
}
