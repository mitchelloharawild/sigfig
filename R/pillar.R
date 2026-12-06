# Registered in .onLoad()
#' @exportS3Method NULL
pillar_shaft.sigfig <- function(x, ...) {
  pillar::new_pillar_shaft_simple(sigfig_format(x), align = "right")
}
