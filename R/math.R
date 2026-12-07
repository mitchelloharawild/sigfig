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
    sum = , prod = , mean = , min = , max = , range = {
      math_summary(.fn, .x, ...)
    },
    is.nan = , is.finite = , is.infinite = {
      getExportedValue("base", .fn)(bare_value(.x))
    },
    cumsum = new_sigfig(cumsum(displayed(.x)), op_dp("cumsum", .x)),
    cummin = , cummax = , cumprod = {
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
