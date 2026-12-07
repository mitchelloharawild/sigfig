# Base replacements for the vctrs helpers sigfig used to import. vctrs is only
# suggested, for its generics (see R/vctrs.R).

# The common size of vectors of size 1 or n, as used for recycling
common_size <- function(..., .call = caller_env()) {
  args <- list(...)
  sizes <- lengths(args)
  other <- unique(sizes[sizes != 1L])
  if (length(other) > 1L) {
    nm <- names(args)
    i <- match(other[1:2], sizes)
    cli_abort(
      c(
        "Can't recycle {.arg {nm[i[1]]}} (size {other[1]}) to match {.arg {nm[i[2]]}} (size {other[2]}).",
        i = "Only values of size one are recycled."
      ),
      class = "sigfig_error_size",
      call = .call
    )
  }
  if (length(other)) other else 1L
}

# Numbers which are whole, as integers. Integer input is returned as is (so
# compact dp isn't materialised), without attributes. Missing logicals are NA.
as_integerish <- function(x, arg, call = caller_env()) {
  if (is.integer(x) && !is.object(x)) {
    if (!is.null(attributes(x))) attributes(x) <- NULL
    return(x)
  }
  if (is.logical(x) && !is.object(x) && all(is.na(x))) {
    return(rep_len(NA_integer_, length(x)))
  }
  if (!is.double(x) || is.object(x)) {
    stop_type(x, arg, "whole numbers", call)
  }
  bad <- !is.na(x) & (x != trunc(x) | abs(x) > .Machine$integer.max)
  if (any(bad)) {
    cli_abort(
      "{.arg {arg}} must be whole numbers, not {x[bad][1]}.",
      class = "sigfig_error_lossy",
      call = call
    )
  }
  out <- as.integer(x)
  if (!is.null(attributes(out))) attributes(out) <- NULL
  out
}

# Whether x is a plain number (or missing) that can be used with sigfig vectors
is_plain_number <- function(x) {
  !is.object(x) && (is.numeric(x) || (is.logical(x) && all(is.na(x))))
}

stop_type <- function(x, arg, what, call = caller_env()) {
  cli_abort(
    "{.arg {arg}} must be {what}, not {.obj_type_friendly {x}}.",
    class = "sigfig_error_type",
    call = call
  )
}

stop_op <- function(op, x, y, call = caller_env()) {
  name <- function(v) if (is_sigfig(v)) "sigfig" else class(v)[1L]
  msg <- if (missing(y)) {
    "{.code {op}} is not permitted for {.cls sigfig} vectors."
  } else {
    "{.cls {name(x)}} {op} {.cls {name(y)}} is not permitted."
  }
  cli_abort(msg, class = "sigfig_error_op", call = call)
}

# A data frame of n rows from a list of columns
new_df <- function(cols, n) {
  structure(cols, class = "data.frame", row.names = .set_row_names(n))
}
