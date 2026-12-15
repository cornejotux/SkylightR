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

presence_query <- "
query AggregateTrackSubpaths($input: AggregateTrackSubpathsInput!) {
  aggregateTrackSubpaths(input: $input) {
    meta { total }
    records { key value }
  }
}"

#' Get AIS tracks
#'
#' Returns AIS track segments overlapping a time window, for a set of
#' vessels or for a region. Skylight stores tracks as segments: pieces of
#' track with a start and end time, mean speed, number of AIS positions, a
#' simplified path and an activity classification (`fishing`,
#' `transiting`, `anchored`, `moored`, `time_gap`, ...). `gfwr` has no
#' equivalent function.
#'
#' Skylight only allows track searches by area for regions up to
#' 10,000 km² (1,000 km² for windows longer than 1 day). For larger
#' regions, SkylightR first finds the vessels present in the region and then
#' downloads their tracks, keeping the segments that touch the region. This
#' takes longer and is limited to the 1,000 vessels with most activity in
#' each part of the region.
#'
#' @inheritParams sky_event
#' @param vessels Optional vector of MMSI numbers. Either `vessels` or
#'   `region` must be given.
#' @param include_gaps If `FALSE` (default), segments classified as
#'   `time_gap` (AIS gaps) are dropped.
#' @param as_sf If `TRUE`, return an `sf` object with LINESTRING geometries.
#'   Otherwise the path is a list column `path` of (lon, lat) matrices.
#' @param max_records Maximum number of segments per request (at most
#'   10,000).
#' @return A data frame (or `sf` object) with one row per segment: `ssvid`
#'   (MMSI), `track_id`, `subpath_id`, `start`, `end`, `activity`,
#'   `mean_speed_kts`, `course`, `n_positions`, start and end coordinates
#'   and `path`. `NULL` if there are no segments.
#' @examples
#' \dontrun{
#' tr <- sky_tracks(vessels = 503081880, period = "3d")
#' tr_sf <- sky_tracks(region = "Francisco Coloane", region_source = "MPA",
#'                     period = "1d", as_sf = TRUE)
#' }
#' @export
sky_tracks <- function(vessels = NULL, start_date = NULL, end_date = NULL, period = "1d",
                       region = NULL, region_source = NULL, include_gaps = FALSE,
                       as_sf = FALSE, max_records = 10000, key = sky_auth()) {
  if (is.null(vessels) && is.null(region)) {
    stop("Provide `vessels` or `region`.", call. = FALSE)
  }
  w <- resolve_time(start_date, end_date, period)
  reg <- resolve_region(region, region_source, key)
  activity <- if (include_gaps) NULL else list(neq = "time_gap")
  df <- get_segments(w, reg, vessels, activity, max_records, key)
  if (is.null(df) || nrow(df) == 0) return(NULL)
  if (as_sf) return(tracks_as_sf(df))
  df
}

# Download track segments for a window, region and/or vessels, as a data
# frame. `activity` is a Skylight filter, e.g. list(neq = "time_gap").
get_segments <- function(w, reg, vessels, activity, max_records = 10000, key = sky_auth()) {
  base <- list(timeRange = list(gte = w$start_iso, lte = w$end_iso),
               sortBy = "start_time", sortDirection = "asc")
  if (!is.null(activity)) base$activityClassification <- activity

  if (is.null(reg)) {
    records <- segments_for_vessels(base, vessels, max_records, key)
    return(segments_to_df(records, w))
  }

  max_area <- max_track_area_km2(w)
  # Small Skylight regions: ask the API directly by region ID.
  if (!is.null(reg$area_id) && !is.na(reg$area_km2) && reg$area_km2 <= max_area) {
    input <- utils::modifyList(base, list(intersectsAreaId = list(eq = reg$area_id)))
    if (!is.null(vessels)) input$mmsi <- as_filter_values(vessels)
    records <- fetch_pages(tracks_query, input, "searchTrackSubpaths",
                           max_records = max_records, key = key)
    return(segments_to_df(records, w))
  }

  # Otherwise work with the outline, part by part.
  outline <- region_sf(reg, key)
  records <- list()
  for (part in sf_query_parts(outline)) {
    geom <- list(intersectsGeometry = part$geojson)
    if (part$area_km2 <= max_area) {
      input <- utils::modifyList(base, geom)
      if (!is.null(vessels)) input$mmsi <- as_filter_values(vessels)
      records <- c(records, fetch_pages(tracks_query, input, "searchTrackSubpaths",
                                        max_records = max_records, key = key))
    } else {
      # Large part: find the vessels present, then get their tracks.
      present <- vessels_present(w, geom, activity, key)
      if (!is.null(vessels)) present <- intersect(present, as.character(vessels))
      records <- c(records, segments_for_vessels(base, present, max_records, key))
    }
  }
  ids <- vapply(records, function(r) as.character(r$subpathId %||% NA), character(1))
  records <- records[!duplicated(ids) | is.na(ids)]
  df <- segments_to_df(records, w)
  if (nrow(df) == 0) return(df)
  # Keep segments with at least one point inside the region.
  inside <- vapply(df$path, function(m) {
    nrow(m) > 0 && any(points_in_region(m[, 1], m[, 2], outline))
  }, logical(1))
  df <- df[inside, , drop = FALSE]
  rownames(df) <- NULL
  df
}

segments_for_vessels <- function(base, vessels, max_records, key) {
  vessels <- unique(as.character(vessels[!is.na(vessels)]))
  records <- list()
  for (batch in split(vessels, ceiling(seq_along(vessels) / 100))) {
    input <- utils::modifyList(base, list(mmsi = as_filter_values(batch)))
    records <- c(records, fetch_pages(tracks_query, input, "searchTrackSubpaths",
                                      max_records = max_records, key = key))
  }
  records
}

# MMSIs of vessels with track segments in an area (no size limit).
vessels_present <- function(w, geom_filter, activity, key, max_vessels = 1000) {
  input <- c(
    list(timeRange = list(gte = w$start_iso, lte = w$end_iso),
         metric = list(type = "count"),
         groupBy = list(list(field = "mmsi", numBuckets = max_vessels))),
    geom_filter
  )
  if (!is.null(activity)) input$activityClassification <- activity
  res <- sky_graphql(presence_query, list(input = input), key = key)$aggregateTrackSubpaths
  mmsi <- vapply(res$records %||% list(), function(r) as.character(r$key$mmsi), character(1))
  if (length(mmsi) >= max_vessels) {
    warning("More than ", max_vessels, " vessels in part of the region; only the ",
            max_vessels, " with most track segments are included. Use a shorter ",
            "period or a smaller region.", call. = FALSE)
  }
  mmsi
}

segments_to_df <- function(records, w) {
  df <- records_to_df(records, list(
    ssvid = function(r) as.character(scalar(r$mmsi, NA_character_)),
    track_id = function(r) scalar(r$trackId, NA_character_),
    subpath_id = function(r) scalar(r$subpathId, NA_character_),
    start = function(r) scalar(r$startTime, NA_character_),
    end = function(r) scalar(r$endTime, NA_character_),
    activity = function(r) scalar(r$activityClassification, NA_character_),
    mean_speed_kts = function(r) scalar(r$meanSog, NA_real_),
    course = function(r) scalar(r$cog, NA_real_),
    n_positions = function(r) scalar(r$numPositions, NA_integer_),
    start_lat = function(r) scalar(pluck(r, "startLocation", "lat"), NA_real_),
    start_lon = function(r) scalar(pluck(r, "startLocation", "lon"), NA_real_),
    end_lat = function(r) scalar(pluck(r, "endLocation", "lat"), NA_real_),
    end_lon = function(r) scalar(pluck(r, "endLocation", "lon"), NA_real_)
  ))
  df$ssvid <- as.character(df$ssvid)
  df$start <- parse_time(df$start)
  df$end <- parse_time(df$end)
  df$path <- lapply(records, subpath_coords)
  # Drop old segments that are still open (no end time) and started before
  # the window: they have no positions inside it.
  df <- df[!(is.na(df$end) & df$start < w$start), , drop = FALSE]
  df <- df[order(df$ssvid, df$start), , drop = FALSE]
  rownames(df) <- NULL
  df
}

# (lon, lat) matrix from a segment geometry: a GeometryCollection with a
# LineString (the path) and/or Points.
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
  geoms <- lapply(df$path, function(m) {
    if (nrow(m) >= 2) sf::st_linestring(m) else sf::st_linestring()
  })
  df$path <- NULL
  sf::st_sf(df, geometry = sf::st_sfc(geoms, crs = 4326))
}
