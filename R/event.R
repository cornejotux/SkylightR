#' Event types available in Skylight
#'
#' Names used by [sky_event()], following `gfwr` where an equivalent exists:
#'
#' | `event_type` | Skylight event | `gfwr` equivalent |
#' |---|---|---|
#' | `FISHING` | `fishing_activity_history` | `FISHING` |
#' | `ENCOUNTER` | `standard_rendezvous` (both vessels with AIS) | `ENCOUNTER` |
#' | `DARK_ENCOUNTER` | `dark_rendezvous` (one vessel without AIS) | none |
#' | `PORT_VISIT` | `port_visit` | `PORT_VISIT` |
#' | `SPEED_RANGE` | `speed_range` | none |
#' | `AOI_VISIT` | `aoi_visit` (entries into your Skylight areas) | none |
#' | `SAR` | `sar_sentinel1` detections | `gfw_sar_vessel_detections()` |
#' | `OPTICAL` | `eo_sentinel2` and `eo_landsat_8_9` detections | none |
#' | `VIIRS` | `viirs` night-light detections | none |
#'
#' `GAP` and `LOITERING` from `gfwr` have no equivalent in Skylight.
#' @export
sky_event_types <- list(
  FISHING = "fishing_activity_history",
  ENCOUNTER = "standard_rendezvous",
  DARK_ENCOUNTER = "dark_rendezvous",
  PORT_VISIT = "port_visit",
  SPEED_RANGE = "speed_range",
  AOI_VISIT = "aoi_visit",
  SAR = "sar_sentinel1",
  OPTICAL = c("eo_sentinel2", "eo_landsat_8_9"),
  VIIRS = "viirs"
)

events_query <- "
query searchEventsV2($input: SearchEventsV2Input!) {
  searchEventsV2(input: $input) {
    meta { total }
    records {
      eventId eventType
      start { time point { lat lon } }
      end { time point { lat lon } }
      vessels {
        vessel0 { ...vesselDetails }
        vessel1 { ...vesselDetails }
      }
      eventDetails {
        __typename
        ... on ImageryMetadataEventDetails {
          dataSource score distanceToCoastM estimatedLength heading
          estimatedSpeedKts estimatedVesselCategory imageUrl
        }
        ... on ViirsEventDetails { dataSource imageUrl }
        ... on FishingEventDetails { fishingScore }
        ... on DarkRendezvousEventDetails { osrScore }
        ... on SpeedRangeEventDetails { averageSpeed distance durationSec }
        ... on PortVisitEventDetails { countryCode portName }
      }
      aoiFeatureConfiguration { aoiName }
    }
  }
}
fragment vesselDetails on EventV2Vessel {
  vesselId name mmsi imo length category countryCode
}"

#' Get events from Skylight
#'
#' Equivalent to `gfwr::gfw_event()`, for recent events. Accepts the same
#' main arguments and returns a data frame with the same core columns
#' (`start`, `end`, `eventId`, `eventType`, `lat`, `lon`, `vessel_*`), but
#' flat: event details are columns instead of a list column.
#'
#' @param event_type One or more of `"FISHING"`, `"ENCOUNTER"`,
#'   `"DARK_ENCOUNTER"`, `"PORT_VISIT"`, `"SPEED_RANGE"`, `"AOI_VISIT"`,
#'   `"SAR"`, `"OPTICAL"`, `"VIIRS"`. See [sky_event_types].
#' @param start_date,end_date Start and end of the search, as `"YYYY-MM-DD"`,
#'   `"YYYY-MM-DD HH:MM"` (UTC), `Date` or `POSIXct`. If `start_date` is not
#'   given, the window is the last `period` before `end_date` (default now).
#' @param period Shortcut for recent windows: `"2h"`, `"6h"`, `"12h"`,
#'   `"1d"`, `"3d"` or a number of hours. Ignored when `start_date` is given.
#' @param sort `"+start"` (oldest first, default) or `"-start"`.
#' @param vessels Optional vector of MMSI numbers.
#' @param flags Optional vector of ISO3 flag codes, e.g. `c("CHN", "ESP")`.
#' @param vessel_types Optional vector of Skylight vessel categories, e.g.
#'   `"fishing"`, `"cargo"`, `"tanker"`, `"passenger"`, `"other"`.
#' @param region Area of interest. One of: an EEZ MRGID or name, an MPA
#'   name, a row from [sky_region_id()], an `sf` polygon or a bounding box
#'   `c(xmin, ymin, xmax, ymax)`.
#' @param region_source `"EEZ"`, `"MPA"`, `"TW"` or `"USER_SHAPEFILE"`.
#'   Optional: guessed from `region` when possible (numbers are EEZ MRGIDs,
#'   `sf` objects and bounding boxes are user shapes).
#' @param duration Optional minimum event duration, in minutes.
#' @param max_records Maximum number of events to return (at most 10,000
#'   per region part).
#' @param key Skylight API key. Defaults to [sky_auth()].
#' @param quiet If `FALSE` (default), print the number of events returned.
#' @return A data frame with one row per event, or `NULL` if there are
#'   none. Columns that are empty for every event (for example detection
#'   columns when only fishing events are requested) are dropped.
#' @examples
#' \dontrun{
#' # Fishing events in the last 12 hours in the Chilean EEZ
#' sky_event("FISHING", period = "12h", region = 8465, region_source = "EEZ")
#'
#' # Encounters of Chinese-flagged vessels between two dates
#' sky_event("ENCOUNTER", start_date = "2026-12-13", end_date = "2026-12-15",
#'           flags = "CHN")
#'
#' # Dark vessels detected by radar in an MPA
#' sar <- sky_event("SAR", period = "3d", region = "Francisco Coloane",
#'                  region_source = "MPA")
#' sar[is.na(sar$vessel_ssvid), ]
#' }
#' @export
sky_event <- function(event_type, start_date = NULL, end_date = NULL, period = "1d",
                      sort = "+start", vessels = NULL, flags = NULL, vessel_types = NULL,
                      region = NULL, region_source = NULL, duration = NULL,
                      max_records = 10000, key = sky_auth(), quiet = FALSE) {
  if (missing(event_type)) {
    stop("`event_type` is required. Use one of: ",
         paste(names(sky_event_types), collapse = ", "), ".", call. = FALSE)
  }
  event_type <- toupper(event_type)
  bad <- setdiff(event_type, names(sky_event_types))
  if (length(bad) > 0) {
    stop("Unknown event_type: ", paste(bad, collapse = ", "), ". Use one of: ",
         paste(names(sky_event_types), collapse = ", "), ".", call. = FALSE)
  }
  sort <- match.arg(sort, c("+start", "-start"))
  w <- resolve_time(start_date, end_date, period)
  reg <- resolve_region(region, region_source, key)

  input <- list(
    eventType = as_filter_values(unlist(sky_event_types[event_type])),
    startTime = list(gte = w$start_iso, lte = w$end_iso),
    sortBy = "startTime",
    sortDirection = if (sort == "+start") "asc" else "desc"
  )
  vessel_filter <- list()
  if (!is.null(vessels)) vessel_filter$mmsi <- as_filter_values(vessels)
  if (!is.null(flags)) vessel_filter$country <- as_filter_values(toupper(flags))
  if (!is.null(vessel_types)) vessel_filter$category <- as_filter_values(tolower(vessel_types))
  if (length(vessel_filter) > 0) input$vesselMain <- vessel_filter

  records <- fetch_by_region(events_query, input, "searchEventsV2", reg,
                             id_field = "eventId", max_records = max_records, key = key)
  df <- events_to_df(records)
  if (!is.null(duration) && nrow(df) > 0) {
    mins <- as.numeric(difftime(df$end, df$start, units = "mins"))
    df <- df[is.na(mins) | mins >= duration, , drop = FALSE]
  }
  if (!is.null(reg$sf) && nrow(df) > 0) {
    df <- df[points_in_region(df$lon, df$lat, reg$sf), , drop = FALSE]
  }
  df <- df[order(df$start, decreasing = sort == "-start"), , drop = FALSE]
  rownames(df) <- NULL
  if (!quiet) message("Downloaded ", nrow(df), " events from Skylight")
  if (nrow(df) == 0) return(NULL)
  df
}

event_type_names <- function(x) {
  lookup <- unlist(lapply(names(sky_event_types), function(n) {
    stats::setNames(rep(tolower(n), length(sky_event_types[[n]])), sky_event_types[[n]])
  }))
  out <- unname(lookup[x])
  ifelse(is.na(out), x, out)
}

events_to_df <- function(records) {
  v <- function(which, field) function(r) scalar(pluck(r, "vessels", which, field))
  d <- function(field) function(r) scalar(pluck(r, "eventDetails", field))
  df <- records_to_df(records, list(
    start = function(r) scalar(pluck(r, "start", "time"), NA_character_),
    end = function(r) scalar(pluck(r, "end", "time"), NA_character_),
    eventId = function(r) scalar(r$eventId, NA_character_),
    eventType = function(r) scalar(r$eventType, NA_character_),
    lat = function(r) scalar(pluck(r, "start", "point", "lat"), NA_real_),
    lon = function(r) scalar(pluck(r, "start", "point", "lon"), NA_real_),
    end_lat = function(r) scalar(pluck(r, "end", "point", "lat"), NA_real_),
    end_lon = function(r) scalar(pluck(r, "end", "point", "lon"), NA_real_),
    vesselId = v("vessel0", "vesselId"),
    vessel_name = v("vessel0", "name"),
    vessel_ssvid = v("vessel0", "mmsi"),
    vessel_imo = v("vessel0", "imo"),
    vessel_flag = v("vessel0", "countryCode"),
    vessel_type = v("vessel0", "category"),
    vessel_length_m = v("vessel0", "length"),
    encounter_vessel_ssvid = v("vessel1", "mmsi"),
    encounter_vessel_name = v("vessel1", "name"),
    encounter_vessel_flag = v("vessel1", "countryCode"),
    encounter_vessel_type = v("vessel1", "category"),
    fishing_score = d("fishingScore"),
    dark_encounter_score = d("osrScore"),
    average_speed_kts = d("averageSpeed"),
    distance = d("distance"),
    port_name = d("portName"),
    port_flag = d("countryCode"),
    detection_source = d("dataSource"),
    detection_score = d("score"),
    detection_length_m = d("estimatedLength"),
    detection_heading = d("heading"),
    detection_speed_kts = d("estimatedSpeedKts"),
    detection_vessel_type = d("estimatedVesselCategory"),
    distance_to_coast_m = d("distanceToCoastM"),
    image_url = d("imageUrl"),
    aoi_name = function(r) scalar(pluck(r, "aoiFeatureConfiguration", "aoiName"), NA_character_)
  ))
  df$start <- parse_time(df$start)
  df$end <- parse_time(df$end)
  df$eventType <- event_type_names(df$eventType)
  for (col in c("vesselId", "vessel_ssvid", "vessel_imo", "encounter_vessel_ssvid")) {
    df[[col]] <- as.character(df[[col]])
  }
  df$duration_hours <- as.numeric(difftime(df$end, df$start, units = "hours"))
  core <- c("start", "end", "eventId", "eventType", "lat", "lon", "vessel_name",
            "vessel_ssvid", "vessel_flag", "vessel_type")
  keep <- vapply(df, function(x) !all(is.na(x)), logical(1)) | names(df) %in% core
  df[, keep, drop = FALSE]
}
