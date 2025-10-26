#' Build a geodesic bbox from center lon/lat and width/height in km
#'
#' @param center_lon Longitude in degrees (EPSG:4326)
#' @param center_lat Latitude in degrees (EPSG:4326)
#' @param width_km Horizontal box size (km, east-west)
#' @param height_km Vertical box size (km, north-south)
#' @return Numeric vector c(min_lon, min_lat, max_lon, max_lat)
#' @keywords internal
bbox_from_center_km <- function(center_lon, center_lat, width_km, height_km) {
  stopifnot(is.finite(center_lon), is.finite(center_lat),
            is.finite(width_km), is.finite(height_km),
            width_km > 0, height_km > 0)
  north <- geosphere::destPoint(c(center_lon, center_lat), b = 0, d = (height_km/2)*1000)
  south <- geosphere::destPoint(c(center_lon, center_lat), b = 180, d = (height_km/2)*1000)
  east <- geosphere::destPoint(c(center_lon, center_lat), b = 90, d = (width_km/2)*1000)
  west <- geosphere::destPoint(c(center_lon, center_lat), b = 270, d = (width_km/2)*1000)
  min_lat <- min(north[2], south[2]); max_lat <- max(north[2], south[2])
  min_lon <- min(east[1], west[1]); max_lon <- max(east[1], west[1])
  min_lon <- wrap180(min_lon); max_lon <- wrap180(max_lon)
  c(min_lon, min_lat, max_lon, max_lat)
}


#' Normalize/split bbox if it crosses the anti-meridian
#' @param bbox c(min_lon, min_lat, max_lon, max_lat)
#' @return list of one or two bbox vectors
#' @keywords internal
normalize_bbox <- function(bbox) {
  stopifnot(length(bbox) == 4)
  min_lon <- bbox[1]; min_lat <- bbox[2]; max_lon <- bbox[3]; max_lat <- bbox[4]
  min_lat <- max(-90, min_lat); max_lat <- min(90, max_lat)
  if (min_lon <= max_lon) {
    list(c(min_lon, min_lat, max_lon, max_lat))
  } else {
    list(c(min_lon, min_lat, 180, max_lat),
         c(-180, min_lat, max_lon, max_lat))
  }
}