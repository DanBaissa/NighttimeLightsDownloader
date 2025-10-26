#' Search NASA CMR for Black Marble granules intersecting a bbox on a date
#'
#' @param date Date (or coercible) in UTC day
#' @param bbox numeric c(min_lon, min_lat, max_lon, max_lat) in EPSG:4326
#' @param collection_id CMR collection concept id (default LAADS BM)
#' @return tibble with columns url, granule
#' @keywords internal
cmr_search_bm <- function(date, bbox, collection_id = "C3365931269-LAADS") {
  date <- as.Date(date)
  bboxes <- normalize_bbox(bbox)
  urls <- character()
  for (bb in bboxes) {
    params <- list(
      collection_concept_id = collection_id,
      temporal = sprintf("%sT00:00:00Z,%sT23:59:59Z", date, date),
      bounding_box = paste(sprintf("%.6f", bb), collapse = ","),
      page_size = 200
    )
    resp <- httr2::request("https://cmr.earthdata.nasa.gov/search/granules.json") |>
      httr2::req_url_query(!!!params) |>
      httr2::req_timeout(30) |>
      httr2::req_perform()
    httr2::resp_check_status(resp)
    j <- jsonlite::fromJSON(httr2::resp_body_string(resp))
    entries <- j$feed$entry
    if (length(entries)) {
      links <- unlist(lapply(entries$links, function(L) {
        hx <- vapply(L, function(x) x$href %||% NA_character_, character(1))
        hx[grepl("^https", hx) & grepl("\\.h5$", hx)]
      }))
      urls <- unique(c(urls, links))
    }
  }
  tibble::tibble(url = urls, granule = basename(urls))
}