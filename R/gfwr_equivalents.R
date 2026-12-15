#' Equivalence between gfwr and SkylightR
#'
#' SkylightR mirrors the interface of `gfwr`, the Global Fishing Watch R
#' package, so that code written for `gfwr` can be adapted with few
#' changes. GFW data covers the historical record; Skylight covers the most
#' recent days (last 2 hours to 3 days), which GFW does not have yet.
#'
#' @section Functions:
#'
#' | gfwr | SkylightR | Notes |
#' |---|---|---|
#' | `gfw_auth()` | [sky_auth()] | Reads `SKYLIGHT_API_KEY` from `.Renviron`. |
#' | `gfw_regions()` | [sky_regions()] | EEZ, MPA and territorial seas (`"TW"`). No RFMOs in Skylight. |
#' | `gfw_region_id()` | [sky_region_id()] | EEZ codes are MRGIDs, as in `gfwr`. MPAs by name only. |
#' | `gfw_event()` | [sky_event()] | Same main arguments and core columns. |
#' | `gfw_vessel_info()` | [sky_vessel_info()] | One flat table instead of a list of tables. |
#' | `gfw_ais_presence()` | [sky_ais_presence()] | Same columns; computed from track segments (approximate). |
#' | `gfw_ais_fishing_hours()` | [sky_ais_fishing_hours()] | Same columns; uses Skylight's fishing classification. |
#' | `gfw_sar_vessel_detections()` | [sky_sar_vessel_detections()] | Same columns; `matched` replaces `filter_by`. |
#' | `gfw_event_stats()` | none | Summarise [sky_event()] results instead. |
#' | `gfw_last_report()` | none | Not needed: results are returned directly. |
#' | none | [sky_tracks()] | AIS track segments with activity and path. |
#' | none | [sky_last_positions()] | Latest AIS position of each vessel. |
#' | none | [sky_region_geometry()], [sky_gfw_region_geometry()] | Region outlines as `sf`. |
#'
#' @section Arguments:
#'
#' * `start_date`, `end_date`: as in `gfwr` (`"YYYY-MM-DD"`), but also
#'   accept times (`"YYYY-MM-DD HH:MM"`, UTC), `Date` and `POSIXct`.
#' * `period`: new. Shortcut for recent windows (`"2h"`, `"6h"`, `"12h"`,
#'   `"1d"`, `"3d"`), used when `start_date` is not given.
#' * `region`, `region_source`: as in `gfwr`. `region_source` can be
#'   `"EEZ"` (MRGID or name), `"MPA"` (name, or WDPA ID), `"RFMO"`
#'   (acronym), `"TW"` or `"USER_SHAPEFILE"` (`sf` object or bounding box).
#'   It is optional when it can be guessed from `region`. RFMOs and MPAs
#'   given by WDPA ID are not in Skylight: their outline is downloaded from
#'   the GFW API (needs `GFW_TOKEN`) and sent to Skylight.
#' * `vessels`: MMSI numbers instead of GFW vessel IDs.
#' * `flags`, `vessel_types`, `duration`, `sort`, `quiet`, `key`: as in
#'   `gfwr`. Vessel types use Skylight categories (`"fishing"`, `"cargo"`,
#'   `"tanker"`, `"passenger"`, `"other"`...).
#' * `spatial_resolution`, `temporal_resolution`, `group_by`: as in `gfwr`.
#'   `group_by` accepts `"MMSI"`, `"FLAG"`, `"GEARTYPE"` and
#'   `"FLAGANDGEARTYPE"` (`"VESSEL_ID"` is not available).
#' * `filter_by` is not supported; use `flags`/`vessel_types` in
#'   [sky_event()] or `matched` in [sky_sar_vessel_detections()].
#'
#' @section Event types:
#'
#' | gfwr `event_type` | SkylightR `event_type` |
#' |---|---|
#' | `FISHING` | `FISHING` |
#' | `ENCOUNTER` | `ENCOUNTER` (both vessels with AIS) |
#' | `PORT_VISIT` | `PORT_VISIT` |
#' | `LOITERING` | none |
#' | `GAP` | none |
#' | none | `DARK_ENCOUNTER`, `SPEED_RANGE`, `AOI_VISIT`, `SAR`, `OPTICAL`, `VIIRS` |
#'
#' @section Output columns:
#'
#' * Events: `start`, `end`, `eventId`, `eventType`, `lat`, `lon` and
#'   `vessel_*` columns as in `gfwr`, with `vessel_ssvid` holding the MMSI.
#'   Event details (fishing score, encounter partner, port, detection
#'   length...) are regular columns instead of the `event_info` list column.
#' * Grids: `Lat`, `Lon`, `Time Range`, optional grouping column,
#'   `Vessel IDs` and `Vessel Presence Hours`, `Apparent Fishing Hours` or
#'   `SAR Detections`, as in `gfwr`. `Vessel IDs` is the number of distinct
#'   vessels (MMSI) in the cell.
#' * Vessel information: `ssvid`, `shipname`, `flag`, `callsign`, `imo`,
#'   as in `gfwr`'s `selfReportedInfo`, plus type, gear, size and owner.
#'
#' @section Limits of the Skylight API:
#'
#' * Searches return at most 10,000 records.
#' * Track searches by area only work for areas up to 10,000 km² (1,000 km²
#'   for windows longer than 1 day). For larger regions, SkylightR finds the
#'   vessels present first and then downloads their tracks, which is slower
#'   and limited to the 1,000 most active vessels per part of the region.
#' * Only simple polygons are accepted: multipolygons are split and queried
#'   part by part, and very detailed outlines are simplified for the query.
#'   Results are clipped to the real outline.
#' * Regions that cross the antimeridian (180°) may not be handled
#'   correctly.
#'
#' @name gfwr_equivalents
#' @aliases gfwr
NULL
