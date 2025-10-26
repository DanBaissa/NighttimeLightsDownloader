#' Download a LAADS HDF5 granule with Bearer token
#' @param url https URL
#' @param dest local path
#' @param token Earthdata token; defaults to Sys.getenv("NASA_TOKEN")
#' @keywords internal
laads_download_h5 <- function(url, dest, token = Sys.getenv("NASA_TOKEN")) {
  if (is.na(token) || token == "") stop("NASA_TOKEN not set; cannot download LAADS granules.")
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  req <- httr2::request(url) |>
    httr2::req_headers(Authorization = paste("Bearer", token)) |>
    httr2::req_timeout(120)
  httr2::req_perform(req, path = dest)
  invisible(dest)
}