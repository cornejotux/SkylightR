fishing_event <- list(
  eventId = "e1",
  eventType = "fishing_activity_history",
  start = list(time = "2026-12-14T05:45:00Z", point = list(lat = -37.1, lon = -73.7)),
  end = list(time = "2026-12-14T15:45:00Z", point = list(lat = -38.1, lon = -73.8)),
  vessels = list(
    vessel0 = list(mmsi = 725000433L, name = "VESSEL A", countryCode = list("CHL"),
                   category = "fishing", vesselId = "725000433"),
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

test_that("events use gfwr-style column names and are flat", {
  df <- SkylightR:::events_to_df(list(fishing_event, dark_detection))
  expect_true(all(c("start", "end", "eventId", "eventType", "lat", "lon",
                    "vessel_name", "vessel_ssvid", "vessel_flag") %in% names(df)))
  expect_false(any(vapply(df, is.list, logical(1))))
  expect_equal(df$eventType, c("fishing", "sar"))
  expect_equal(df$vessel_ssvid, c("725000433", NA))
  expect_equal(df$fishing_score, c(0.9, NA))
  expect_equal(df$detection_length_m, c(NA, 42.5))
  expect_equal(df$duration_hours, c(10, NA))
  expect_s3_class(df$start, "POSIXct")
})

test_that("event types are validated", {
  expect_error(sky_event(), "event_type")
  expect_error(sky_event("GAP"), "Unknown event_type")
})

test_that("track geometry is extracted from the GeometryCollection", {
  rec <- list(pathGeometry = list(type = "GeometryCollection", geometries = list(
    list(type = "Point", coordinates = list(1, 2)),
    list(type = "LineString", coordinates = list(list(1, 2), list(3, 4), list(5, 6)))
  )))
  m <- SkylightR:::subpath_coords(rec)
  expect_equal(dim(m), c(3, 2))
  expect_equal(m[3, ], c(lon = 5, lat = 6))
})

test_that("segments are spread over their points and gridded", {
  w <- SkylightR:::make_window(as.POSIXct("2026-12-14 00:00", tz = "UTC"),
                              as.POSIXct("2026-12-15 00:00", tz = "UTC"))
  seg <- data.frame(ssvid = c("1", "2"),
                    start = as.POSIXct(c("2026-12-14 10:00", "2026-12-14 10:00"), tz = "UTC"),
                    end = as.POSIXct(c("2026-12-14 12:00", "2026-12-14 11:00"), tz = "UTC"))
  seg$path <- list(matrix(c(-73.55, -73.45, -41.55, -41.55), ncol = 2),
                   matrix(c(-73.55, -41.55), ncol = 2))
  pts <- SkylightR:::segments_to_points(seg, w)
  expect_equal(sum(pts$value), 3)
  g <- SkylightR:::aggregate_grid(pts, 0.1, "DAILY", w, NULL, "Vessel Presence Hours")
  expect_named(g, c("Lat", "Lon", "Time Range", "Vessel IDs", "Vessel Presence Hours"))
  expect_equal(sum(g$`Vessel Presence Hours`), 3)
  cell <- g[g$Lon == -73.6, ]
  expect_equal(cell$`Vessel IDs`, 2)
  expect_equal(cell$`Vessel Presence Hours`, 2)
})

test_that("grid arguments are validated", {
  expect_error(SkylightR:::grid_resolution("MEDIUM"), "spatial_resolution")
  expect_error(SkylightR:::check_temporal("WEEKLY"), "temporal_resolution")
  expect_error(SkylightR:::check_group_by("COLOR", "FLAG"), "group_by")
  expect_error(sky_ais_presence(), "region")
  expect_error(sky_tracks(), "vessels")
  expect_error(sky_last_positions(), "region")
  expect_error(sky_vessel_info(), "query")
})
