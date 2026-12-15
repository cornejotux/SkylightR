#' Skylight event types
#'
#' `sky_event_types` lists the AIS-based behaviour events and
#' `sky_detection_types` the satellite vessel detections.
#'
#' * `fishing_activity_history`: fishing detected by Skylight's model.
#' * `standard_rendezvous`: two vessels meeting, both broadcasting AIS.
#' * `dark_rendezvous`: a vessel meeting a vessel without AIS.
#' * `speed_range`: vessel moving within a speed range inside an area of
#'   interest.
#' * `aoi_visit`: vessel entering an area of interest.
#' * `sar_sentinel1`, `eo_sentinel2`, `eo_landsat_8_9`, `viirs`: satellite
#'   detections (radar, optical and night lights).
#' @export
sky_event_types <- c(
  "fishing_activity_history", "standard_rendezvous", "dark_rendezvous",
  "speed_range", "aoi_visit"
)

#' @rdname sky_event_types
#' @export
sky_detection_types <- c("sar_sentinel1", "eo_sentinel2", "eo_landsat_8_9", "viirs")

events_query <- "
query searchEventsV2($input: SearchEventsV2Input!) {
  searchEventsV2(input: $input) {
    meta { total }
    records {
      eventId eventType createdAt updatedAt
      start { time point { lat lon } }
      end { time point { lat lon } }
      vessels {
        vessel0 { ...vesselDetails }
        vessel1 { ...vesselDetails }
      }
      eventDetails {
        __typename
        ... on ImageryMetadataEventDetails {
          dataSource detectionType frameIds imageUrl score distanceToCoastM
          estimatedLength heading estimatedSpeedKts estimatedVesselCategory
        }
        ... on ViirsEventDetails { dataSource detectionType imageUrl }
        ... on FishingEventDetails { fishingScore }
        ... on DarkRendezvousEventDetails { osrScore }
        ... on SpeedRangeEventDetails { averageSpeed distance durationSec }
        ... on PortVisitEventDetails { countryName countryCode portName }
      }
      aoiFeatureConfiguration { aoiId aoiName }
    }
  }
}
fragment vesselDetails on EventV2Vessel {
  vesselId trackId name mmsi imo length category vesselType countryCode
}"

#' Get recent Skylight events
#'
#' Searches Skylight events (fishing, rendezvous, speed range, area entries
#' and satellite detections) that started in a recent time window.
#'
#' @param period Time window: `"2h"`, `"6h"`, `"12h"`, `"1d"`, `"3d"`, or a
#'   number of hours. See [sky_window()].
#' @param event_types Event types to include. Defaults to all AIS-based
#'   behaviour events ([sky_event_types]). Use [sky_detection_types] or
#'   [sky_detections()] for satellite detections.
#' @param area Optional area of interest. See [sky_area()].
#' @param region Optional Skylight region instead of `area`: a region ID,
#'   an EEZ MRGID, or a row from [sky_regions()]. See [sky_region()].
#' @param mmsi Optional vector of MMSI numbers for the main vessel.
#' @param end End of the window. Defaults to now.
#' @param max_records Maximum number of events to return (at most 10,000).
#' @param key Skylight API key. Defaults to [sky_key()].
#' @return A data frame with one row per event. Columns for the main vessel
#'   start with `vessel_` and for the partner vessel (rendezvous) with
#'   `partner_`. Event-specific details (fishing score, detection length,
#'   speed, etc.) are included when available.
#' @examples
#' \dontrun{
#' # Fishing events in the last 12 hours off central Chile
#' sky_events("12h", "fishing_activity_history", area = c(-76, -40, -72, -33))
#'
#' # All behaviour events for one vessel in the last 3 days
#' sky_events("3d", mmsi = 503081880)
#'
#' # Events inside the Chilean EEZ (MRGID 8465)
#' sky_events("1d", region = 8465)
#' }
#' @export
sky_events <- function(period = "1d", event_types = sky_event_types, area = NULL,
                       region = NULL, mmsi = NULL, end = Sys.time(), max_records = 10000,
                       key = NULL) {
  w <- sky_window(period, end)
  input <- list(
    eventType = as_filter_values(event_types),
    startTime = list(gte = w$start_iso, lte = w$end_iso),
    sortBy = "startTime",
    sortDirection = "desc"
  )
  if (!is.null(area)) input$intersectsGeometry <- sky_area(area)
  if (!is.null(region)) input$intersectsAreaId <- list(eq = resolve_region(region, key))
  if (!is.null(mmsi)) input$vesselMain <- list(mmsi = as_filter_values(mmsi))

  records <- fetch_pages(events_query, input, "searchEventsV2",
                         max_records = max_records, key = key)
  events_to_df(records)
}

#' Get recent satellite vessel detections
#'
#' Convenience wrapper around [sky_events()] for satellite detections
#' (Sentinel-1 radar, Sentinel-2 and Landsat optical, and VIIRS night lights).
#' Detections without a matching AIS track ("dark" vessels) have no vessel
#' information.
#'
#' @inheritParams sky_events
#' @param detection_types Satellite sources to include. Defaults to all
#'   ([sky_detection_types]).
#' @return A data frame with one row per detection.
#' @examples
#' \dontrun{
#' sky_detections("1d", area = c(-76, -40, -72, -33))
#' }
#' @export
sky_detections <- function(period = "1d", detection_types = sky_detection_types,
                           area = NULL, region = NULL, end = Sys.time(),
                           max_records = 10000, key = NULL) {
  sky_events(period, event_types = detection_types, area = area, region = region, end = end,
             max_records = max_records, key = key)
}

events_to_df <- function(records) {
  v <- function(which, field) function(r) scalar(pluck(r, "vessels", which, field))
  d <- function(field) function(r) scalar(pluck(r, "eventDetails", field))
  df <- records_to_df(records, list(
    event_id = function(r) scalar(r$eventId, NA_character_),
    event_type = function(r) scalar(r$eventType, NA_character_),
    start_time = function(r) scalar(pluck(r, "start", "time"), NA_character_),
    end_time = function(r) scalar(pluck(r, "end", "time"), NA_character_),
    start_lat = function(r) scalar(pluck(r, "start", "point", "lat"), NA_real_),
    start_lon = function(r) scalar(pluck(r, "start", "point", "lon"), NA_real_),
    end_lat = function(r) scalar(pluck(r, "end", "point", "lat"), NA_real_),
    end_lon = function(r) scalar(pluck(r, "end", "point", "lon"), NA_real_),
    vessel_mmsi = v("vessel0", "mmsi"),
    vessel_name = v("vessel0", "name"),
    vessel_imo = v("vessel0", "imo"),
    vessel_flag = v("vessel0", "countryCode"),
    vessel_category = v("vessel0", "category"),
    vessel_type = v("vessel0", "vesselType"),
    vessel_length = v("vessel0", "length"),
    vessel_track_id = v("vessel0", "trackId"),
    partner_mmsi = v("vessel1", "mmsi"),
    partner_name = v("vessel1", "name"),
    partner_flag = v("vessel1", "countryCode"),
    partner_category = v("vessel1", "category"),
    partner_track_id = v("vessel1", "trackId"),
    fishing_score = d("fishingScore"),
    osr_score = d("osrScore"),
    average_speed = d("averageSpeed"),
    distance = d("distance"),
    duration_sec = d("durationSec"),
    detection_source = d("dataSource"),
    detection_type = d("detectionType"),
    detection_score = d("score"),
    detection_length_m = d("estimatedLength"),
    detection_heading = d("heading"),
    detection_speed_kts = d("estimatedSpeedKts"),
    detection_vessel_category = d("estimatedVesselCategory"),
    distance_to_coast_m = d("distanceToCoastM"),
    image_url = d("imageUrl"),
    aoi_name = function(r) scalar(pluck(r, "aoiFeatureConfiguration", "aoiName"), NA_character_),
    created_at = function(r) scalar(r$createdAt, NA_character_)
  ))
  for (col in c("start_time", "end_time", "created_at")) {
    df[[col]] <- parse_time(df[[col]])
  }
  df$vessel_mmsi <- as.character(df$vessel_mmsi)
  df$partner_mmsi <- as.character(df$partner_mmsi)
  # Drop detail columns that are empty for every row (they depend on the
  # event types requested).
  keep <- vapply(df, function(x) !all(is.na(x)), logical(1))
  keep[c("event_id", "event_type", "start_time", "end_time", "start_lat",
         "start_lon", "vessel_mmsi", "vessel_name")] <- TRUE
  df[, keep, drop = FALSE]
}
