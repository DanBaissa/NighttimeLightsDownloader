#' Mosaic multiple BM rasters and crop to bbox
#' @param h5_paths character vector of HDF5 paths
#' @param tile_index_shp shapefile path
#' @param bbox numeric c(min_lon, min_lat, max_lon, max_lat)
#' @return list(mosaic = SpatRaster, cropped = SpatRaster)
#' @keywords internal
build_bm_mosaic_for_bbox <- function(h5_paths, tile_index_shp, bbox) {
  rs <- lapply(h5_paths, function(p) h5_to_rast(p, tile_index_shp))
  if (!length(rs)) stop("No valid BM rasters to mosaic")
  mos <- do.call(terra::mosaic, c(rs, list(fun = "mean")))
  e <- terra::ext(bbox[1], bbox[3], bbox[2], bbox[4])
  out <- terra::crop(mos, e, snap = "out")
  list(mosaic = mos, cropped = out)
}