test_that("named periods produce windows of the right length", {
  end <- as.POSIXct("2026-12-14 12:00:00", tz = "UTC")
  expected <- c("2h" = 2, "6h" = 6, "12h" = 12, "1d" = 24, "3d" = 72)
  for (p in names(expected)) {
    w <- sky_window(p, end = end)
    expect_equal(as.numeric(difftime(w$end, w$start, units = "hours")), expected[[p]])
  }
})

test_that("windows are formatted as ISO 8601 in UTC", {
  end <- as.POSIXct("2026-12-14 09:00:00", tz = "America/Santiago")
  w <- sky_window("2h", end = end)
  expect_equal(w$end_iso, "2026-12-14T12:00:00Z")
  expect_equal(w$start_iso, "2026-12-14T10:00:00Z")
})

test_that("numeric periods are accepted as hours", {
  end <- as.POSIXct("2026-12-14 12:00:00", tz = "UTC")
  expect_equal(sky_window(4, end = end)$start_iso, "2026-12-14T08:00:00Z")
})

test_that("invalid periods are rejected", {
  expect_error(sky_window("5d"), "period")
  expect_error(sky_window(-1), "period")
  expect_error(sky_window("1d", end = "yesterday"), "end")
})
