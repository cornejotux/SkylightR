test_that("bounding boxes become regions", {
  reg <- SkylightR:::resolve_region(c(-76, -40, -72, -36))
  expect_s3_class(reg$sf, "sfc")
  expect_gt(reg$area_km2, 100000)
  parts <- SkylightR:::sf_query_parts(reg$sf)
  expect_length(parts, 1)
  ring <- parts[[1]]$geojson$coordinates[[1]]
  expect_equal(ring[[1]], ring[[length(ring)]])
})

test_that("invalid bounding boxes are rejected", {
  expect_error(SkylightR:::bbox_to_sf(c(1, 2, 3)), "bounding box")
  expect_error(SkylightR:::bbox_to_sf(c(-72, -40, -76, -36)), "xmin")
  expect_error(SkylightR:::bbox_to_sf(c(500000, 6000000, 600000, 6100000)), "WGS84")
})

test_that("multipolygons are split into simple polygons", {
  a <- SkylightR:::bbox_to_sf(c(-74, -42, -73, -41))
  b <- SkylightR:::bbox_to_sf(c(-72, -34, -71, -33))
  reg <- SkylightR:::resolve_region(sf::st_sf(geometry = c(a, b)))
  parts <- SkylightR:::sf_query_parts(reg$sf)
  expect_length(parts, 2)
  expect_true(all(vapply(parts, function(p) p$geojson$type == "Polygon", logical(1))))
})

test_that("projected sf objects are transformed to WGS84", {
  bb <- sf::st_bbox(c(xmin = 600000, ymin = 5400000, xmax = 650000, ymax = 5450000),
                    crs = sf::st_crs(32718))
  reg <- SkylightR:::resolve_region(sf::st_as_sfc(bb))
  b <- sf::st_bbox(reg$sf)
  expect_true(b[["xmin"]] > -80 && b[["xmax"]] < -70)
})

test_that("region sources are guessed or validated", {
  expect_equal(SkylightR:::resolve_region("69c0c782-3a50-5261-b6c0-0ea24c4286ae")$area_id,
               "69c0c782-3a50-5261-b6c0-0ea24c4286ae")
  expect_error(SkylightR:::resolve_region("Chile"), "region_source")
  expect_error(SkylightR:::resolve_region("x", "OCEAN"), "region_source")
  expect_error(SkylightR:::resolve_region(NULL, "EEZ"), "required")
  expect_null(SkylightR:::resolve_region(NULL))
})

test_that("points are tested against the region", {
  reg <- SkylightR:::resolve_region(c(-74, -42, -73, -41))
  expect_equal(SkylightR:::points_in_region(c(-73.5, -60), c(-41.5, -41.5), reg$sf),
               c(TRUE, FALSE))
})
