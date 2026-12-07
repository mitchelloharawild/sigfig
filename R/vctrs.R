# vctrs methods, so sigfig vectors work in tibbles and with dplyr and tidyr.
# vctrs is only suggested: these are registered when it is loaded.

# vctrs accesses columns with INTEGER(), which would materialise dp and make its
# run table stale. Proxies are given their own ALTREP object to spare x's.
#' @exportS3Method vctrs::vec_proxy
vec_proxy.sigfig <- function(x, ...) {
  new_df(list(value = bare_value(x), dp = rle_fresh(dp_of(x))), length(x))
}

# Doubles which have lost their `dp` (from fallbacks) keep it if it is still the
# right size, otherwise are exact.
#' @exportS3Method vctrs::vec_restore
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

#' @exportS3Method vctrs::vec_proxy_equal
vec_proxy_equal.sigfig <- function(x, ...) equal_proxy(x)

#' @exportS3Method vctrs::vec_proxy_compare
vec_proxy_compare.sigfig <- function(x, ...) equal_proxy(x)

#' @exportS3Method vctrs::vec_proxy_order
vec_proxy_order.sigfig <- function(x, ...) equal_proxy(x)

#' @exportS3Method vctrs::vec_ptype_abbr
vec_ptype_abbr.sigfig <- function(x, ...) "sigfig"

#' @exportS3Method vctrs::vec_ptype_full
vec_ptype_full.sigfig <- function(x, ...) "sigfig"

#' @exportS3Method vctrs::vec_ptype2 sigfig.sigfig
vec_ptype2.sigfig.sigfig <- function(x, y, ...) new_sigfig()
#' @exportS3Method vctrs::vec_ptype2 sigfig.double
vec_ptype2.sigfig.double <- function(x, y, ...) new_sigfig()
#' @exportS3Method vctrs::vec_ptype2 double.sigfig
vec_ptype2.double.sigfig <- function(x, y, ...) new_sigfig()
#' @exportS3Method vctrs::vec_ptype2 sigfig.integer
vec_ptype2.sigfig.integer <- function(x, y, ...) new_sigfig()
#' @exportS3Method vctrs::vec_ptype2 integer.sigfig
vec_ptype2.integer.sigfig <- function(x, y, ...) new_sigfig()

#' @exportS3Method vctrs::vec_cast sigfig.sigfig
vec_cast.sigfig.sigfig <- function(x, to, ...) x
#' @exportS3Method vctrs::vec_cast sigfig.double
vec_cast.sigfig.double <- function(x, to, ...) sigfig(x)
#' @exportS3Method vctrs::vec_cast sigfig.integer
vec_cast.sigfig.integer <- function(x, to, ...) sigfig(x)
#' @exportS3Method vctrs::vec_cast sigfig.character
vec_cast.sigfig.character <- function(x, to, ..., x_arg = "x", call = caller_env()) {
  parse_sigfig(x, x_arg = x_arg, call = call)
}
#' @exportS3Method vctrs::vec_cast double.sigfig
vec_cast.double.sigfig <- function(x, to, ...) bare_value(x)
#' @exportS3Method vctrs::vec_cast integer.sigfig
vec_cast.integer.sigfig <- function(x, to, ..., x_arg = "", to_arg = "",
                                    call = caller_env()) {
  vctrs::vec_cast(bare_value(x), integer(), x_arg = x_arg, to_arg = to_arg, call = call)
}
#' @exportS3Method vctrs::vec_cast character.sigfig
vec_cast.character.sigfig <- function(x, to, ...) sigfig_format(x)
