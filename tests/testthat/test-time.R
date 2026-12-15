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

test_that("start_date and end_date work like gfwr, with optional times", {
  w <- SkylightR:::resolve_time("2026-12-13", "2026-12-15")
  expect_equal(w$start_iso, "2026-12-13T00:00:00Z")
  expect_equal(w$end_iso, "2026-12-15T00:00:00Z")
  w <- SkylightR:::resolve_time("2026-12-14 06:30", "2026-12-14 08:00")
  expect_equal(w$start_iso, "2026-12-14T06:30:00Z")
  w <- SkylightR:::resolve_time(as.Date("2026-12-14"), as.Date("2026-12-15"))
  expect_equal(w$end_iso, "2026-12-15T00:00:00Z")
})

test_that("end_date without start_date uses the period", {
  w <- SkylightR:::resolve_time(end_date = "2026-12-14 12:00", period = "6h")
  expect_equal(w$start_iso, "2026-12-14T06:00:00Z")
})

test_that("invalid times are rejected", {
  expect_error(sky_window("5d"), "period")
  expect_error(sky_window(-1), "period")
  expect_error(SkylightR:::resolve_time("yesterday"), "start_date")
  expect_error(SkylightR:::resolve_time("2026-12-15", "2026-12-14"), "before")
})
