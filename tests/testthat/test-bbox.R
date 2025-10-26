test_that("normalize_bbox splits anti-meridian", {
  bb <- c(179.8, -10, -179.8, 10) # crosses 180
  parts <- NighttimeLightsDownloader:::normalize_bbox(bb)
  expect_length(parts, 2)
})