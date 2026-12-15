test_that("a bounding box becomes a closed GeoJSON polygon", {
  g <- sky_area(c(-76, -40, -72, -36))
  expect_equal(g$type, "Polygon")
  ring <- g$coordinates[[1]]
  expect_length(ring, 5)
  expect_equal(ring[[1]], ring[[5]])
  expect_equal(ring[[1]], c(-76, -40))
  expect_equal(ring[[3]], c(-72, -36))
})

test_that("invalid areas are rejected", {
  expect_error(sky_area(c(1, 2, 3)), "bounding box")
  expect_error(sky_area(c(-72, -40, -76, -36)), "xmin")
  expect_error(sky_area(c(500000, 6000000, 600000, 6100000)), "WGS84")
  expect_error(sky_area("Chile"), "area")
})

test_that("GeoJSON polygons pass through and NULL stays NULL", {
  g <- list(type = "Polygon", coordinates = list(list(c(0, 0), c(1, 0), c(1, 1), c(0, 0))))
  expect_identical(sky_area(g), g)
  expect_null(sky_area(NULL))
})

test_that("sf polygons are converted to WGS84 GeoJSON", {
  skip_if_not_installed("sf")
  bb <- sf::st_bbox(c(xmin = -76, ymin = -40, xmax = -72, ymax = -36), crs = 4326)
  g <- sky_area(sf::st_as_sfc(bb))
  expect_equal(g$type, "Polygon")
  coords <- do.call(rbind, g$coordinates[[1]])
  expect_equal(range(coords[, 1]), c(-76, -72))
  expect_equal(range(coords[, 2]), c(-40, -36))
})
