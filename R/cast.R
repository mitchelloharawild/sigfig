#' Convert to numbers with known significant figures
#'
#' Plain numbers are exact, so have missing precision. The precision of text is
#' the number of decimal places written, less any exponent: `"3.20"` is known to
#' 2 decimal places (3 significant figures), and `"1.20e3"` to the nearest ten
#' (`dp = -1`).
#'
#' Text of numbers with non-negative decimal places is restored by
#' `as_sigfig()`. The digits of `"1200"` are assumed to be known (`dp = 0`), as
#' text doesn't describe if trailing zeros of whole numbers are known.
#'
#' @param x A numeric, character or [sigfig()] vector.
#' @param ... Not used.
#'
#' @return A [sigfig()] vector. Text which isn't a number is an error, except
#'   `NA` and empty strings which are missing.
#' @examples
#' as_sigfig(3.2)
#' as_sigfig(c("3.20", "4.1", "1.20e3"))
#'
#' # The full value and displayed text
#' x <- sigfig(3.14159, 3)
#' as.double(x)
#' as.character(x)
#' @export
as_sigfig <- function(x, ...) {
  UseMethod("as_sigfig")
}

#' @export
as_sigfig.default <- function(x, ...) {
  sigfig(as_bare_double(x))
}

#' @export
as_sigfig.sigfig <- function(x, ...) {
  # Validates the `dp` attribute
  dp_of(x)
  x
}

#' @export
as_sigfig.numeric <- function(x, ...) {
  sigfig(x)
}

#' @export
as_sigfig.character <- function(x, ...) {
  parse_sigfig(as.vector(x))
}

number_pattern <-
  "^[+-]?([0-9]+[.]?([0-9]*)|[.]([0-9]+))([eE]([+-]?[0-9]+))?$"
special_pattern <- "^([+-]?(inf|infinity)|nan)$"

parse_sigfig <- function(x, x_arg = "x", call = caller_env()) {
  text <- trimws(x)
  text[!is.na(text) & text %in% c("", "NA")] <- NA_character_
  number <- grepl(number_pattern, text)
  special <- grepl(special_pattern, text, ignore.case = TRUE)

  bad <- !is.na(text) & !number & !special
  if (any(bad)) {
    cli_abort(
      c(
        "Can't convert {.arg {x_arg}} to {.cls sigfig}.",
        x = paste0(
          "Not a number: ", paste0('"', utils::head(x[bad], 3L), '"', collapse = ", "),
          if (sum(bad) > 3L) ", ..."
        )
      ),
      class = "sigfig_error_type",
      call = call
    )
  }

  value <- rep_len(NA_real_, length(x))
  ok <- number | special
  value[ok] <- as.double(text[ok])

  dp <- rep_len(NA_integer_, length(x))
  if (any(number)) {
    num <- text[number]
    decimals <- nchar(gsub("[eE].*$|^[^.]*[.]?", "", num))
    exponent <- rep_len(0, length(num))
    has_exp <- grepl("[eE]", num)
    exponent[has_exp] <- as.double(sub("^.*[eE]", "", num[has_exp]))
    # as_dp() checks the range of text like "1e-9999999999"
    dp[number] <- as_dp(
      pmax(pmin(decimals - exponent, 1e9), -1e9), x_arg, call = call
    )
  }
  sigfig(value, dp = dp)
}

#' @export
as.double.sigfig <- function(x, ...) bare_value(x)

# Truncates the displayed value, like base, so 3.0 is 3 even if it hides 2.96
#' @export
as.integer.sigfig <- function(x, ...) as.integer(displayed(x))

#' @export
as.character.sigfig <- function(x, ...) sigfig_format(x)
