#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom cli cli_abort
#' @importFrom rlang caller_env %||%
#' @importFrom utils str
#' @importFrom stats median quantile weighted.mean
#' @useDynLib sigfig, .registration = TRUE, .fixes = "C_"
## usethis namespace: end

## mockable bindings: start
## mockable bindings: end
NULL

.onLoad <- function(...) {
  # match() and %in% (mtfrm() was added in R 4.2.0)
  if (exists("mtfrm", baseenv(), inherits = FALSE)) {
    registerS3method("mtfrm", "sigfig", mtfrm.sigfig, envir = baseenv())
  }
}
