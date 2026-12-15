# These tests call the real Skylight API. They run only when a
# SKYLIGHT_API_KEY is available and are skipped on CRAN.

skip_live <- function() {
  skip_on_cran()
  skip_if_not(SkylightR:::sky_has_key(), "SKYLIGHT_API_KEY not set")
}

test_that("regions are found by MRGID and name", {
  skip_live()
  eez <- sky_region_id(8465, "EEZ")
  expect_equal(eez$label, "Chile")
  mpa <- sky_region_id("Francisco Coloane", "MPA")
  expect_true("Francisco Coloane" %in% mpa$label)
})

test_that("sky_event returns recent events in gfwr format", {
  skip_live()
  ev <- sky_event("FISHING", period = "12h", max_records = 50, quiet = TRUE)
  skip_if(is.null(ev), "No fishing events in the last 12 hours")
  expect_true(all(ev$eventType == "fishing"))
  expect_true(all(ev$start >= Sys.time() - 12 * 3600 - 60))
})

test_that("presence and tracks work for an MPA", {
  skip_live()
  pr <- sky_ais_presence(period = "1d", region = "Francisco Coloane", region_source = "MPA")
  skip_if(is.null(pr), "No vessels in the MPA")
  expect_named(pr, c("Lat", "Lon", "Time Range", "Vessel IDs", "Vessel Presence Hours"))
  tr <- sky_tracks(region = "Francisco Coloane", region_source = "MPA", period = "1d")
  expect_true(is.list(tr$path))
})

test_that("GFW region outlines can be used", {
  skip_live()
  skip_if(!nzchar(Sys.getenv("GFW_TOKEN")), "GFW_TOKEN not set")
  g <- sky_gfw_region_geometry(555790086, "MPA")
  expect_s3_class(g, "sfc")
})
