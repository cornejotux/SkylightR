tracks_query <- "
query SearchTrackSubpaths($input: SearchTrackSubpathsInput!) {
  searchTrackSubpaths(input: $input) {
    meta { total }
    records {
      subpathId trackId mmsi meanSog cog numPositions activityClassification
      startTime endTime
      startLocation { lat lon }
      endLocation { lat lon }
      pathGeometry { type geometries { type coordinates } }
    }
  }
}"

#' Get recent AIS tracks
#'
#' Skylight stores AIS tracks as *segments* (subpaths): pieces of track with
#' a start and end time, mean speed, number of AIS positions, a path
#' geometry and an activity classification (`transiting`, `fishing`,
#' `anchored`, `moored`, `time_gap`, ...). This function returns the
#' segments that overlap a recent time window.
#'
#' @inheritParams sky_events
#' @param mmsi Vector of MMSI numbers. One of `mmsi`, `track_id`, `area` or
#'   `region` must be given.
#' @param track_id Vector of Skylight track IDs (as returned in the
#'   `vessel_track_id` column of [sky_events()]).
#' @param area Optional area of interest. See [sky_area()].
#' @param region Optional Skylight region instead of `area` (regions up to
#'   10,000 km2). See [sky_region()].
#' @param include_gaps If `FALSE` (default), segments classified as
#'   `time_gap` (AIS gaps) are dropped.
#' @param as_sf If `TRUE`, return an `sf` object with LINESTRING geometries
#'   (requires the `sf` package). Otherwise, the geometry is returned as a
#'   list column `path` of coordinate matrices (lon, lat).
#' @param max_records Maximum number of segments to return (at most 10,000).
#' @return A data frame (or `sf` object) with one row per track segment,
#'   ordered by vessel and start time.
#' @examples
#' \dontrun{
#' tr <- sky_tracks("3d", mmsi = 503081880)
#' tr_sf <- sky_tracks("12h", mmsi = 503081880, as_sf = TRUE)
#' }
#' @export
sky_tracks <- function(period = "1d", mmsi = NULL, track_id = NULL, area = NULL,
                       region = NULL, end = Sys.time(), include_gaps = FALSE, as_sf = FALSE,
                       max_records = 10000, key = NULL) {
  if (is.null(mmsi) && is.null(track_id) && is.null(area) && is.null(region)) {
    stop("Provide at least one of `mmsi`, `track_id`, `area` or `region`.", call. = FALSE)
  }
  w <- sky_window(period, end)
  # Segments that overlap the window (the API requires `timeRange`).
  input <- list(
    timeRange = list(gte = w$start_iso, lte = w$end_iso),
    sortBy = "start_time",
    sortDirection = "asc"
  )
  if (!is.null(mmsi)) input$mmsi <- as_filter_values(mmsi)
  if (!is.null(track_id)) input$trackId <- as_filter_values(track_id)
  if (!is.null(area)) input$intersectsGeometry <- sky_area(area)
  if (!is.null(region)) input$intersectsAreaId <- list(eq = resolve_region(region, key))
  if (!include_gaps) input$activityClassification <- list(neq = "time_gap")

  records <- tryCatch(
    fetch_pages(tracks_query, input, "searchTrackSubpaths",
                max_records = max_records, key = key),
    error = region_area_error
  )
  df <- records_to_df(records, list(
    mmsi = function(r) scalar(r$mmsi, NA_character_),
    track_id = function(r) scalar(r$trackId, NA_character_),
    subpath_id = function(r) scalar(r$subpathId, NA_character_),
    start_time = function(r) scalar(r$startTime, NA_character_),
    end_time = function(r) scalar(r$endTime, NA_character_),
    activity = function(r) scalar(r$activityClassification, NA_character_),
    mean_sog = function(r) scalar(r$meanSog, NA_real_),
    cog = function(r) scalar(r$cog, NA_real_),
    n_positions = function(r) scalar(r$numPositions, NA_integer_),
    start_lat = function(r) scalar(pluck(r, "startLocation", "lat"), NA_real_),
    start_lon = function(r) scalar(pluck(r, "startLocation", "lon"), NA_real_),
    end_lat = function(r) scalar(pluck(r, "endLocation", "lat"), NA_real_),
    end_lon = function(r) scalar(pluck(r, "endLocation", "lon"), NA_real_)
  ))
  df$mmsi <- as.character(df$mmsi)
  df$start_time <- parse_time(df$start_time)
  df$end_time <- parse_time(df$end_time)
  df$path <- lapply(records, subpath_coords)

  # Drop stale segments that are still open (no end time) and started
  # before the window: they carry no positions inside it.
  stale <- is.na(df$end_time) & df$start_time < w$start
  df <- df[!stale, , drop = FALSE]

  ord <- order(df$mmsi, df$start_time)
  df <- df[ord, , drop = FALSE]
  rownames(df) <- NULL

  if (as_sf) {
    return(tracks_as_sf(df))
  }
  df
}

# Extract a (lon, lat) matrix from a subpath geometry. The API returns a
# GeometryCollection with a LineString (the path) and/or Points.
subpath_coords <- function(rec) {
  geoms <- pluck(rec, "pathGeometry", "geometries") %||% list()
  line <- Filter(function(g) identical(g$type, "LineString"), geoms)
  pts <- if (length(line) > 0) {
    line[[1]]$coordinates
  } else {
    lapply(Filter(function(g) identical(g$type, "Point"), geoms), function(g) g$coordinates)
  }
  if (length(pts) == 0) {
    s <- rec$startLocation
    e <- rec$endLocation
    pts <- Filter(Negate(is.null), list(
      if (!is.null(s)) list(s$lon, s$lat),
      if (!is.null(e)) list(e$lon, e$lat)
    ))
  }
  if (length(pts) == 0) {
    return(matrix(numeric(0), ncol = 2, dimnames = list(NULL, c("lon", "lat"))))
  }
  m <- do.call(rbind, lapply(pts, function(p) as.numeric(unlist(p))[1:2]))
  colnames(m) <- c("lon", "lat")
  m
}

tracks_as_sf <- function(df) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The 'sf' package is required for `as_sf = TRUE`.", call. = FALSE)
  }
  geoms <- lapply(df$path, function(m) {
    if (nrow(m) >= 2) sf::st_linestring(m) else sf::st_linestring()
  })
  df$path <- NULL
  sf::st_sf(df, geometry = sf::st_sfc(geoms, crs = 4326))
}
