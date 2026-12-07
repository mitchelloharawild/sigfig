# Limits of dp, beyond which all doubles are unchanged or rounded to 0
max_digits <- 1100L

#' Numbers with known significant figures
#'
#' A `sigfig` vector pairs each number with the precision to which it is known.
#' Numbers are displayed and compared as described by their precision, while
#' calculations use the full value so that rounding error does not accumulate.
#'
#' The precision is given either as significant figures (`sf`, like
#' [signif()]) or as decimal places (`dp`, like [round()]). Either way it is
#' stored as decimal places, as these are what addition and subtraction
#' preserve. Significant figures are converted using the magnitude of the value
#' once rounded, so `0.996` to 2 significant figures is `1.0` (1 decimal place).
#' Zero to `sf` significant figures has `sf - 1` decimal places, so `0` to 2
#' significant figures is `0.0`.
#'
#' A `sigfig` vector is an ordinary double vector of the full values, with the
#' decimal places in its `"dp"` attribute. It is numeric (`is.numeric()` is
#' `TRUE`), [as.double()] gives the full values, and saved vectors can be read
#' as plain numbers without the sigfig package. The decimal places are stored
#' compactly using run length encoding, so repeating the same precision
#' throughout a vector uses very little memory.
#'
#' Names and dimensions are not supported (as vctrs doesn't keep names when
#' slicing vectors stored like this). The names of `x` are dropped, and
#' dimensions are an error.
#'
#' @param x For `sigfig()` and `new_sigfig()`, a vector of numbers.
#'   Otherwise, an object to test.
#' @param sf The significant figures known, as whole numbers of at least 1.
#' @param dp The decimal places known, as whole numbers between -1100 and 1100.
#'   As with [round()], negative values describe powers of ten: `-2` is known to
#'   the nearest hundred.
#'
#'   Give at most one of `sf` and `dp`, each of size 1 or the size of `x`.
#'   Missing values (and giving neither) are used if the precision is not
#'   known, or if the number is exact.
#'
#' @return `sigfig()` and `new_sigfig()` return a `sigfig` vector.
#'   `is_sigfig()` returns `TRUE` or `FALSE`.
#'
#' @seealso [sigfig-arithmetic], [sigfig-comparison], [as_sigfig()],
#'   [get_dp()]
#' @examples
#' sigfig(3.14159, 3)
#' sigfig(c(0.996, 1234.5, 0), 2)
#'
#' # Decimal places, which can differ throughout the vector
#' sigfig(1234.567, dp = c(2, 0, -2, NA))
#'
#' # The full value is kept
#' x <- sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
#' x
#' as.double(x)
#' @export
sigfig <- function(x = double(), sf = NULL, dp = NULL) {
  x <- as_bare_double(x)
  if (!is.null(sf) && !is.null(dp)) {
    cli_abort("Give at most one of {.arg sf} and {.arg dp}.")
  }
  if (!is.null(sf)) {
    sf <- as_sf(sf)
    vec_size_common(x = x, sf = sf)
    dp <- sf_to_dp(x, sf)
  } else if (!is.null(dp)) {
    dp <- as_dp(dp)
  } else {
    dp <- NA_integer_
  }
  n <- vec_size_common(x = x, dp = dp)
  if (length(x) != n) x <- rep_len(x, n)
  if (length(dp) != n) dp <- rle_rep(dp, n)
  new_sigfig(x, dp)
}

#' @description `new_sigfig()` is a low-level constructor for developers. It
#'   requires a double `x` without attributes, and an integer `dp` of the same
#'   size.
#' @rdname sigfig
#' @export
new_sigfig <- function(x = double(), dp = integer()) {
  if (!is.double(x) || !is.null(attributes(x))) {
    cli_abort("{.arg x} must be a double vector without attributes.")
  }
  if (!is.integer(dp) || is.object(dp)) {
    cli_abort("{.arg dp} must be an integer vector.")
  }
  if (length(x) != length(dp)) {
    cli_abort("{.arg x} and {.arg dp} must be the same size.")
  }
  if (!is.null(attributes(dp))) attributes(dp) <- NULL
  # Modifies x in place when it is a new value (such as a result). Setting
  # attributes one at a time copies x in byte-compiled code.
  attributes(x) <- list(
    dp = rle_compress(dp),
    class = c("sigfig", "vctrs_vctr", "double")
  )
  x
}

#' @rdname sigfig
#' @export
is_sigfig <- function(x) {
  inherits(x, "sigfig")
}

# Remove all attributes, rejecting dimensions (since size would be ambiguous)
as_bare_double <- function(x, arg = "x", call = caller_env()) {
  if (!is.null(dim(x))) {
    cli_abort("{.arg {arg}} must not have dimensions.", call = call)
  }
  if (!is_sigfig(x)) x <- vec_cast(x, double(), x_arg = arg, call = call)
  bare_value(x)
}

as_dp <- function(dp, arg = "dp", call = caller_env()) {
  dp <- vec_cast(dp, integer(), x_arg = arg, call = call)
  if (!is.null(attributes(dp))) attributes(dp) <- NULL
  # Base functions would materialise compact dp
  values <- if (rle_state(dp) == "compact") rle_runs(dp)$values else dp
  if (max(values, 0L, na.rm = TRUE) > max_digits ||
      min(values, 0L, na.rm = TRUE) < -max_digits) {
    cli_abort(
      "{.arg {arg}} must be between {-max_digits} and {max_digits}.",
      call = call
    )
  }
  dp
}

as_sf <- function(sf, arg = "sf", call = caller_env()) {
  sf <- vec_cast(sf, integer(), x_arg = arg, call = call)
  if (!is.null(attributes(sf))) attributes(sf) <- NULL
  if (any(sf < 1L, na.rm = TRUE)) {
    cli_abort("{.arg {arg}} must be at least 1.", call = call)
  }
  sf
}

# Decimal places of x to sf significant figures, from the magnitude of the
# rounded value (0.996 to 2 sf is 1.0). Zero has sf - 1 decimal places.
sf_to_dp <- function(x, sf, arg = "sf", call = caller_env()) {
  n <- vec_size_common(x = x, sf = sf, .call = call)
  x <- rep_len(as.vector(x), n)
  sf <- rep_len(sf, n)
  dp <- rep_len(NA_integer_, n)
  ok <- is.finite(x) & !is.na(sf)
  value <- x[ok]
  mag <- floor(log10(abs(signif(value, sf[ok]))))
  # Rounding the largest doubles up overflows
  over <- !is.finite(mag) & value != 0
  mag[over] <- floor(log10(abs(value[over])))
  mag[value == 0] <- 0
  out <- sf[ok] - 1 - mag
  if (any(abs(out) > max_digits)) {
    cli_abort(
      "{.arg {arg}} must give between {-max_digits} and {max_digits} decimal places.",
      call = call
    )
  }
  dp[ok] <- as.integer(out)
  rle_compress(dp)
}

check_sigfig <- function(x, arg = "x", call = caller_env()) {
  if (!is_sigfig(x)) {
    cli_abort(
      "{.arg {arg}} must be a {.cls sigfig} vector, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
}

# The full values without any attributes (a copy, if there are any)
bare_value <- function(x) {
  if (!is.null(attributes(x))) attributes(x) <- NULL
  x
}

# The decimal places, validated. Vectors from files or base functions may have
# an ordinary integer `dp`, which kernels accept and results recompress. A
# missing `dp` attribute is exact.
dp_of <- function(x, call = caller_env()) {
  dp <- attr(x, "dp", exact = TRUE)
  n <- length(x)
  if (is.null(dp)) return(rle_rep(NA_integer_, n))
  if (!is.integer(dp) || !is.null(attributes(dp))) {
    dp <- vec_cast(unclass(dp), integer(), x_arg = "attr(x, \"dp\")", call = call)
    attributes(dp) <- NULL
  }
  if (length(dp) != n) {
    cli_abort(
      c(
        "The {.field dp} attribute of a {.cls sigfig} vector must be the same size as its values.",
        x = "It has size {length(dp)}, not {n}.",
        i = "The attributes may have been modified without the sigfig package."
      ),
      call = call
    )
  }
  dp
}

#' Decimal places and significant figures of sigfig vectors
#'
#' The precision of a [sigfig()] vector is stored as decimal places, and the
#' significant figures are found from the displayed value. The full values are
#' given by [as.double()].
#'
#' @param x A [sigfig()] vector.
#' @param dp The decimal places known, see [sigfig()]. Size 1 or the size of
#'   `x`.
#' @param sf The significant figures known, see [sigfig()]. Size 1 or the size
#'   of `x`.
#'
#' @return
#' * `get_dp()`: an integer vector of the decimal places known.
#' * `get_sf()`: an integer vector of the significant figures of the displayed
#'   value, and `NA` if the decimal places are missing or the value isn't
#'   finite. A value displayed as zero has `dp + 1` significant figures (at
#'   least 1), matching [sigfig()], where zero to `sf` significant figures has
#'   `sf - 1` decimal places, so `set_sf()` accepts the result. (In
#'   arithmetic, zeros have no significant figures, see [sigfig-arithmetic].)
#' * `dp_runs()`: a data frame with a row for each run of equal `get_dp()`,
#'   with columns `dp` and `length`.
#' * `set_dp()`, `set_sf()`: `x` with the precision replaced, leaving values
#'   unchanged.
#'
#' @examples
#' x <- sigfig(c(3.14159, 2.71828, 1234), dp = c(2, 2, -2))
#' x
#' as.double(x)
#' get_dp(x)
#' get_sf(x)
#' dp_runs(x)
#' set_dp(x, 3)
#' set_sf(x, 2)
#' @export
get_dp <- function(x) {
  check_sigfig(x)
  # Base operators can make run tables stale, this spares x's
  rle_fresh(dp_of(x))
}

#' @rdname get_dp
#' @export
set_dp <- function(x, dp) {
  check_sigfig(x)
  dp <- as_dp(dp)
  n <- length(x)
  if (length(dp) != n) {
    if (length(dp) != 1L) {
      cli_abort("{.arg dp} must be size 1 or {n}, not {length(dp)}.")
    }
    dp <- rle_rep(dp, n)
  }
  new_sigfig(bare_value(x), dp)
}

#' @rdname get_dp
#' @export
get_sf <- function(x) {
  check_sigfig(x)
  dp <- rle_expand(dp_of(x))
  rounded <- sigfig_round(x, dp)
  out <- dp + floor(log10(abs(rounded))) + 1
  # Zero to sf significant figures has sf - 1 decimal places, as in sigfig()
  zero <- which(rounded == 0)
  out[zero] <- pmax(dp[zero] + 1, 1)
  out[is.na(dp) | !is.finite(rounded)] <- NA
  as.integer(out)
}

#' @rdname get_dp
#' @export
set_sf <- function(x, sf) {
  check_sigfig(x)
  sf <- as_sf(sf)
  n <- length(x)
  if (length(sf) != n && length(sf) != 1L) {
    cli_abort("{.arg sf} must be size 1 or {n}, not {length(sf)}.")
  }
  new_sigfig(bare_value(x), sf_to_dp(x, sf))
}

#' @rdname get_dp
#' @export
dp_runs <- function(x) {
  check_sigfig(x)
  runs <- rle_runs(dp_of(x))
  new_data_frame(list(dp = runs$values, length = runs$lengths))
}

# Round to displayed values, for any x and dp of size 1 or n
sigfig_round <- function(x, dp, n = length(x)) {
  .Call(C_sigfig_round, x, dp, n)
}

# vctrs proxies ----------------------------------------------------------------

# vctrs accesses columns with INTEGER(), which would materialise dp and make its
# run table stale. Proxies are given their own ALTREP object to spare x's.
#' @export
vec_proxy.sigfig <- function(x, ...) {
  new_data_frame(
    list(value = bare_value(x), dp = rle_fresh(dp_of(x))),
    n = length(x)
  )
}

# Doubles which have lost their `dp` (from fallbacks) keep it if it is still the
# right size, otherwise are exact.
#' @export
vec_restore.sigfig <- function(x, to, ...) {
  if (is.data.frame(x)) {
    return(new_sigfig(.subset2(x, "value"), .subset2(x, "dp")))
  }
  dp <- attr(x, "dp", exact = TRUE)
  x <- as_bare_double(x)
  if (!is.integer(dp) || length(dp) != length(x)) {
    dp <- rle_rep(NA_integer_, length(x))
  }
  new_sigfig(x, dp)
}

# Precise values are distinct from those displaying equally with other dp, and
# finest (last) in order. All missing values are the same regardless of dp.
#' @export
vec_proxy_equal.sigfig <- function(x, ...) {
  dp <- dp_of(x)
  # vctrs considers rows to be incomplete if any column is missing, so missing
  # dp needs to be a value. Expanding first avoids materialising x's dp.
  digits <- rle_expand(dp)
  digits[is.na(digits)] <- .Machine$integer.max
  digits[.Call(C_sigfig_is_na, x)] <- NA_integer_
  new_data_frame(
    list(value = sigfig_round(x, dp), dp = digits),
    n = length(x)
  )
}

#' @export
vec_proxy_compare.sigfig <- function(x, ...) {
  vec_proxy_equal.sigfig(x)
}

#' @export
vec_proxy_order.sigfig <- function(x, ...) {
  vec_proxy_equal.sigfig(x)
}

# Consistent with vec_proxy_equal(), but matching plain numbers when dp is NA.
#' @exportS3Method NULL
mtfrm.sigfig <- function(x) {
  dp <- dp_of(x)
  x_round <- sigfig_round(x, dp)
  dp <- rle_expand(dp)
  out <- as.character(x_round)
  known <- !is.na(dp) & !is.na(x_round)
  out[known] <- sprintf("%.17g@%d", x_round[known], dp[known])
  out
}

# Base methods -----------------------------------------------------------------

#' @export
is.na.sigfig <- function(x) {
  .Call(C_sigfig_is_na, x)
}

#' @export
anyNA.sigfig <- function(x, recursive = FALSE) {
  .Call(C_sigfig_any_na, x)
}

# Base subsetting of the values and dp is faster than vctrs, which copies the
# values for its proxy. Out of bounds elements are missing, as in base R.
#' @export
`[.sigfig` <- function(x, i, ...) {
  dots <- list(...)
  if (length(dots) && !identical(names(dots), "drop")) {
    cli_abort("{.cls sigfig} vectors can't have dimensions.")
  }
  if (missing(i)) return(x)
  if (is.character(i)) i <- rep_len(NA_integer_, length(i))
  new_sigfig(.subset(x, i), .subset(dp_of(x), i))
}

# Like base vectors, assigning past the end extends with missing values. Needed
# by rbind() for data frames.
#' @export
`[<-.sigfig` <- function(x, i, value) {
  if (missing(i)) i <- TRUE
  if (is.numeric(i) && !is.object(i) && length(i)) {
    size <- max(i, 0, na.rm = TRUE)
    if (size > length(x)) length(x) <- size
  }
  value <- vec_cast(value, x)
  vec_assign(x, i, value)
}

# vctrs' methods for these use base's, which drop or ignore `dp`
#' @export
`[[.sigfig` <- function(x, i, ...) {
  vec_slice(x, vec_as_location2(i, length(x)))
}

#' @export
`[[<-.sigfig` <- function(x, i, value) {
  if (vec_size(value) != 1L) {
    cli_abort("{.arg value} must be size 1, not {vec_size(value)}.")
  }
  i <- vec_as_location2(i, length(x), missing = "error")
  x[i] <- value
  x
}

#' @export
rep.sigfig <- function(x, ...) {
  vec_slice(x, rep(seq_len(length(x)), ...))
}

#' @export
`length<-.sigfig` <- function(x, value) {
  n <- length(x)
  value <- vec_cast(value, double(), x_arg = "value")
  if (length(value) != 1L || is.na(value) || value < 0) {
    cli_abort("{.arg value} must be a single non-negative number.")
  }
  if (value <= n) {
    return(vec_slice(x, seq_len(value)))
  }
  vec_c(x, vec_init(x, value - n))
}

#' @export
`names<-.sigfig` <- function(x, value) {
  if (is.null(value)) return(x)
  cli_abort("{.cls sigfig} vectors can't have names.")
}
