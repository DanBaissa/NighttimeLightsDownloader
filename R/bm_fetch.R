#' Fetch and save a Black Marble patch by center/size/date
#'
#' @param center_lon numeric, longitude in degrees (EPSG:4326)
#' @param center_lat numeric, latitude in degrees (EPSG:4326)
#' @param width_km numeric, box width in kilometers (east-west)
#' @param height_km numeric, box height in kilometers (north-south)
#' @param date Date or coercible to Date (UTC day)
#' @param tile_index_shp path to BM tile index shapefile with a TileID column
#' @param out_tif output GeoTIFF path; if NULL, returns a SpatRaster without writing
#' @param token Earthdata LAADS token; defaults to Sys.getenv("NASA_TOKEN")
#' @param collection_id CMR collection id; default LAADS BM collection
#' @param temp_dir directory to cache HDF5 downloads
#' @return A list with elements: bbox, urls, h5_paths, raster (SpatRaster), written (path or NULL)
#' @export
bm_fetch_centered <- function(center_lon, center_lat, width_km, height_km, date,
                              tile_index_shp,
                              out_tif = NULL,
                              token = Sys.getenv("NASA_TOKEN"),
                              collection_id = "C3365931269-LAADS",
                              temp_dir = tempfile("bm_dl_")) {
  date <- as.Date(date)
  bbox <- bbox_from_center_km(center_lon, center_lat, width_km, height_km)
  gran <- cmr_search_bm(date, bbox, collection_id)
  if (nrow(gran) == 0) stop("No Black Marble granules found for the requested bbox & date.")
  dir.create(temp_dir, showWarnings = FALSE, recursive = TRUE)
  h5_paths <- character()
  for (u in gran$url) {
    dest <- file.path(temp_dir, basename(u))
    if (!file.exists(dest)) laads_download_h5(u, dest, token = token)
    h5_paths <- c(h5_paths, dest)
  }
  mos <- build_bm_mosaic_for_bbox(h5_paths, tile_index_shp, bbox)
  r <- mos$cropped
  written <- NULL
  if (!is.null(out_tif)) {
    dir.create(dirname(out_tif), showWarnings = FALSE, recursive = TRUE)
    terra::writeRaster(r, out_tif, overwrite = TRUE,
                       wopt = list(datatype = "FLT4S", NAflag = -3.402823e+38))
    written <- out_tif
  }
  list(bbox = bbox, urls = gran$url, h5_paths = h5_paths, raster = r, written = written)
}