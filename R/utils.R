#' Internal infix helper: x %||% y
#' @keywords internal
`%||%` <- function(x, y) if (is.null(x)) y else x


#' Wrap longitude to [-180, 180]
#' @keywords internal
wrap180 <- function(lon) {
  w <- ((lon + 180) %% 360) - 180
  if (isTRUE(all.equal(w, -180)) && lon > 0) return(180)
  w
}