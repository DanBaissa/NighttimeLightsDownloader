#' Convert a Black Marble HDF5 granule to a georeferenced SpatRaster
#'
#' @param h5_path path to HDF5 file
#' @param tile_index_shp path to shapefile with TileID polygons
#' @param tile_id_col column name containing tile ids like hXXvYY
#' @return SpatRaster
#' @keywords internal
h5_to_rast <- function(h5_path, tile_index_shp, tile_id_col = "TileID") {
  stopifnot(file.exists(h5_path), file.exists(tile_index_shp))
  if (!rhdf5::H5Fis_hdf5(h5_path)) stop("Not an HDF5 file: ", h5_path)
  h5 <- rhdf5::H5Fopen(h5_path)
  on.exit(rhdf5::H5Fclose(h5), add = TRUE)
  ds_path <- "/HDFEOS/GRIDS/VIIRS_Grid_DNB_2d/Data Fields/Gap_Filled_DNB_BRDF-Corrected_NTL"
  if (!rhdf5::H5Lexists(h5, ds_path)) stop("Dataset not found in HDF5: ", ds_path)
  arr <- rhdf5::h5read(h5, ds_path)
  storage.mode(arr) <- "double"
  # map missing/fill values to NA
  ds <- rhdf5::H5Dopen(h5, ds_path); on.exit(rhdf5::H5Dclose(ds), add = TRUE)
  x <- function(name) tryCatch({a <- rhdf5::H5Aopen(ds, name); on.exit(rhdf5::H5Aclose(a), add = TRUE); rhdf5::H5Aread(a)}, error = function(e) NULL)
  vals <- unique(na.omit(as.numeric(c(x("_FillValue"), x("missing_value"), x("MissingValue")))))
  if (length(vals)) arr[arr %in% vals] <- NA_real_
  arr[arr < 0] <- NA_real_
  # tile extent from shapefile
  fname <- basename(h5_path)
  tile_id <- stringr::str_extract(fname, "h\\d{2}v\\d{2}")
  if (is.na(tile_id)) stop("Could not infer TileID from filename: ", fname)
  tiles <- sf::st_read(tile_index_shp, quiet = TRUE)
  if (!tile_id_col %in% names(tiles)) stop("Column ", tile_id_col, " not found in tile index")
  row <- tiles[tiles[[tile_id_col]] == tile_id, ]
  if (nrow(row) == 0) stop("TileID ", tile_id, " not found in tile index.")
  bb <- sf::st_bbox(row)
  r <- terra::rast(nrows = nrow(arr), ncols = ncol(arr), crs = "EPSG:4326",
                   xmin = bb["xmin"], xmax = bb["xmax"], ymin = bb["ymin"], ymax = bb["ymax"])
  terra::values(r) <- as.vector(t(arr))
  r
}