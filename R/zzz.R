# nocov start
.onAttach <- function(libname, pkgname) {
  packageStartupMessage("NighttimeLightsDownloader: set NASA_TOKEN via Sys.setenv() or ~/.Renviron")
}
# nocov end