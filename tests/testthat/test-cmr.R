skip("network test - requires internet and NASA services")


test_that("cmr_search_bm returns tibble", {
  bb <- c(-122.6, 37.6, -122.2, 37.9)
  out <- NighttimeLightsDownloader:::cmr_search_bm(as.Date("2013-01-25"), bb)
  expect_true(is.data.frame(out))
})