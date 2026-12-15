# These tests call the real Skylight API. They only run when a
# SKYLIGHT_API_KEY is available and are skipped on CRAN.

skip_live <- function() {
  skip_on_cran()
  skip_if_not(sky_has_key(), "SKYLIGHT_API_KEY not set")
}

chile <- c(-76, -45, -70, -30)

test_that("sky_events returns recent events", {
  skip_live()
  ev <- sky_events("12h", "fishing_activity_history", max_records = 50)
  expect_s3_class(ev, "data.frame")
  expect_true(all(ev$event_type == "fishing_activity_history"))
  expect_true(all(ev$start_time >= Sys.time() - 12 * 3600 - 60))
})

test_that("sky_presence and sky_last_positions return vessels in an area", {
  skip_live()
  pr <- sky_presence("6h", area = chile, max_vessels = 20)
  expect_named(pr, c("mmsi", "n_segments", "n_positions"))
  lp <- sky_last_positions("2h", area = chile, max_records = 20)
  expect_true(all(lp$lat >= -45 & lp$lat <= -30))
})

test_that("sky_tracks returns segments with geometry", {
  skip_live()
  lp <- sky_last_positions("2h", area = chile, max_records = 1)
  skip_if(nrow(lp) == 0, "No vessels found")
  tr <- sky_tracks("1d", mmsi = lp$mmsi[1])
  expect_true(all(tr$mmsi == lp$mmsi[1]))
  expect_true(is.list(tr$path))
})
