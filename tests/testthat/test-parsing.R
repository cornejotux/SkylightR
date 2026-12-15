fishing_event <- list(
  eventId = "e1",
  eventType = "fishing_activity_history",
  createdAt = "2026-12-14T16:00:00.123000Z",
  start = list(time = "2026-12-14T05:45:00Z", point = list(lat = -37.1, lon = -73.7)),
  end = list(time = "2026-12-14T15:41:39Z", point = list(lat = -38.1, lon = -73.8)),
  vessels = list(
    vessel0 = list(mmsi = 725000433L, name = "VESSEL A", countryCode = list("CHL"),
                   category = "fishing", trackId = "B:1"),
    vessel1 = NULL
  ),
  eventDetails = list(`__typename` = "FishingEventDetails", fishingScore = 0.9)
)

dark_detection <- list(
  eventId = "d1",
  eventType = "sar_sentinel1",
  start = list(time = "2026-12-14T10:00:00Z", point = list(lat = -36, lon = -74)),
  end = NULL,
  vessels = list(vessel0 = NULL, vessel1 = NULL),
  eventDetails = list(`__typename` = "ImageryMetadataEventDetails",
                      estimatedLength = 42.5, score = 0.8)
)

test_that("events are flattened into a data frame", {
  df <- SkylighR:::events_to_df(list(fishing_event, dark_detection))
  expect_equal(nrow(df), 2)
  expect_equal(df$vessel_mmsi, c("725000433", NA))
  expect_equal(df$vessel_flag, c("CHL", NA))
  expect_equal(df$fishing_score, c(0.9, NA))
  expect_equal(df$detection_length_m, c(NA, 42.5))
  expect_s3_class(df$start_time, "POSIXct")
  expect_equal(format(df$start_time[1], "%H:%M:%S", tz = "UTC"), "05:45:00")
  expect_true(is.na(df$end_time[2]))
})

test_that("empty event results return an empty data frame", {
  df <- SkylighR:::events_to_df(list())
  expect_equal(nrow(df), 0)
  expect_true("event_id" %in% names(df))
})

test_that("track geometry is extracted from the GeometryCollection", {
  rec <- list(pathGeometry = list(type = "GeometryCollection", geometries = list(
    list(type = "Point", coordinates = list(1, 2)),
    list(type = "LineString", coordinates = list(list(1, 2), list(3, 4), list(5, 6)))
  )))
  m <- SkylighR:::subpath_coords(rec)
  expect_equal(dim(m), c(3, 2))
  expect_equal(colnames(m), c("lon", "lat"))
  expect_equal(m[3, ], c(lon = 5, lat = 6))
})

test_that("track geometry falls back to start and end locations", {
  rec <- list(
    pathGeometry = list(type = "GeometryCollection", geometries = list()),
    startLocation = list(lat = 2, lon = 1),
    endLocation = list(lat = 4, lon = 3)
  )
  m <- SkylighR:::subpath_coords(rec)
  expect_equal(unname(m), matrix(c(1, 3, 2, 4), ncol = 2))
})

test_that("data functions validate required arguments", {
  expect_error(sky_tracks("1d"), "mmsi")
  expect_error(sky_presence("1d"), "region")
  expect_error(sky_last_positions("1d"), "area")
  expect_error(sky_vessels(), "mmsi")
})
