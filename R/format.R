#' Format numbers with significant figures
#'
#' Values are rounded to their decimal places, and displayed in fixed notation
#' with exactly that many decimal places. With negative decimal places, the
#' unknown digits are zeros. Numbers without known precision are displayed as ordinary numbers,
#' using up to 15 significant digits.
#'
#' @param x A [sigfig()] vector.
#' @param ... Not used.
#'
#' @return An unnamed character vector the size of `x`. Missing values are
#'   `"NA"`, or `NA` with `as.character()`.
#' @examples
#' format(sigfig(1234.567, c(1, 2, 4, 7, NA)))
#' format(sigfig(1234.567, dp = c(4, 1, 0, -2, NA)))
#' @export
format.sigfig <- function(x, ...) {
  out <- sigfig_format(x)
  out[is.na(out)] <- "NA"
  out
}

# Missing values are NA
sigfig_format <- function(x) {
  .Call(C_sigfig_format, x, dp_of(x))
}

#' @export
print.sigfig <- function(x, ..., max = getOption("max.print")) {
  n <- length(x)
  cat("<sigfig[", n, "]>\n", sep = "")
  if (n == 0L) return(invisible(x))
  shown <- if (n > max) x[seq_len(max)] else x
  print(format(shown), quote = FALSE, right = TRUE, max = max)
  if (n > max) {
    cat(" [ omitted ", n - max, " entries ]\n", sep = "")
  }
  invisible(x)
}

#' @export
str.sigfig <- function(object, ..., vec.len = getOption("str")$vec.len %||% 4) {
  n <- length(object)
  shown <- object[seq_len(min(n, ceiling(2 * vec.len)))]
  cat(
    " sigfig [1:", n, "] ", paste(format(shown), collapse = ", "),
    if (n > length(shown)) " ...", "\n",
    sep = ""
  )
  invisible()
}

# Like summary.default(), with each statistic displayed to its precision
#' @export
summary.sigfig <- function(object, ...) {
  nas <- is.na(object)
  x <- object[!nas]
  stats <- c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.")
  if (length(x)) {
    qq <- quantile(x)
    out <- format(c(qq[1:3], mean(x), qq[4:5]))
  } else {
    out <- rep_len("NA", 6L)
  }
  names(out) <- stats
  if (any(nas)) out <- c(out, "NA's" = as.character(sum(nas)))
  class(out) <- "table"
  out
}
