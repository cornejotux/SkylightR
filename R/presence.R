presence_query <- "
query AggregateTrackSubpaths($input: AggregateTrackSubpathsInput!) {
  aggregateTrackSubpaths(input: $input) {
    meta { total }
    records { key value }
  }
}"

#' Get vessel presence in an area
#'
#' Summarises which vessels were present in an area during a recent time
#' window, based on their AIS track segments. For each vessel (MMSI) it
#' returns the number of track segments and AIS positions recorded inside
#' the area.
#'
#' @inheritParams sky_events
#' @param area Area of interest (required). See [sky_area()].
#' @param activity Optional activity classification to keep, for example
#'   `"fishing"` to measure fishing presence. By default all activities
#'   except AIS gaps (`time_gap`) are counted.
#' @param max_vessels Maximum number of vessels to return.
#' @return A data frame with one row per vessel: `mmsi`, `n_segments` and
#'   `n_positions`, ordered by `n_positions`. Use [sky_vessels()] to add
#'   vessel details.
#' @examples
#' \dontrun{
#' # Vessels present in the last 6 hours
#' sky_presence("6h", area = c(-76, -40, -72, -33))
#'
#' # Vessels fishing in the last 3 days
#' sky_presence("3d", area = c(-76, -40, -72, -33), activity = "fishing")
#' }
#' @export
sky_presence <- function(period = "1d", area, activity = NULL, end = Sys.time(),
                         max_vessels = 1000, key = NULL) {
  if (missing(area) || is.null(area)) {
    stop("`area` is required.", call. = FALSE)
  }
  w <- sky_window(period, end)
  base <- list(
    intersectsGeometry = sky_area(area),
    timeRange = list(gte = w$start_iso, lte = w$end_iso),
    activityClassification = if (is.null(activity)) {
      list(neq = "time_gap")
    } else {
      as_filter_values(activity)
    },
    groupBy = list(list(field = "mmsi", numBuckets = max_vessels))
  )

  run <- function(metric) {
    res <- sky_graphql(presence_query, list(input = c(base, list(metric = metric))),
                       key = key)$aggregateTrackSubpaths
    recs <- res$records %||% list()
    data.frame(
      mmsi = vapply(recs, function(r) as.character(r$key$mmsi), character(1)),
      value = vapply(recs, function(r) as.numeric(r$value %||% NA), numeric(1)),
      stringsAsFactors = FALSE
    )
  }
  segs <- run(list(type = "count"))
  pos <- run(list(type = "sum", field = "num_positions"))
  names(segs)[2] <- "n_segments"
  names(pos)[2] <- "n_positions"
  out <- merge(segs, pos, by = "mmsi", all = TRUE)
  out$n_segments <- as.integer(out$n_segments)
  out$n_positions <- as.integer(out$n_positions)
  out <- out[order(-out$n_positions, -out$n_segments), , drop = FALSE]
  rownames(out) <- NULL
  out
}

last_positions_query <- "
query SearchLastKnownPositionsQuery($input: SearchLastKnownPositionsInput) {
  searchLastKnownPositions(input: $input) {
    meta { total }
    records { trackId mmsi sentAt heading location { lat lon } }
  }
}"

#' Get the last known position of vessels
#'
#' Returns the latest AIS position of each vessel, keeping only vessels
#' whose last position was sent within the time window. Useful as a
#' snapshot of which vessels are in an area right now.
#'
#' @inheritParams sky_events
#' @param area Optional area of interest. See [sky_area()]. Either `area`
#'   or `mmsi` must be given.
#' @param mmsi Optional vector of MMSI numbers.
#' @param max_records Maximum number of vessels to return (at most 10,000).
#' @return A data frame with one row per vessel: `mmsi`, `track_id`,
#'   `sent_at`, `lat`, `lon` and `heading`.
#' @examples
#' \dontrun{
#' sky_last_positions("2h", area = c(-76, -40, -72, -33))
#' }
#' @export
sky_last_positions <- function(period = "1d", area = NULL, mmsi = NULL,
                               end = Sys.time(), max_records = 10000, key = NULL) {
  if (is.null(area) && is.null(mmsi)) {
    stop("Provide `area` or `mmsi`.", call. = FALSE)
  }
  w <- sky_window(period, end)
  input <- list(
    sentAt = list(gte = w$start_iso, lte = w$end_iso),
    sortBy = "sentAt",
    sortDirection = "desc"
  )
  if (!is.null(area)) input$intersectsGeometry <- sky_area(area)
  if (!is.null(mmsi)) input$mmsi <- as_filter_values(mmsi)

  records <- fetch_pages(last_positions_query, input, "searchLastKnownPositions",
                         max_records = max_records, key = key)
  df <- records_to_df(records, list(
    mmsi = function(r) as.character(scalar(r$mmsi, NA_character_)),
    track_id = function(r) scalar(r$trackId, NA_character_),
    sent_at = function(r) scalar(r$sentAt, NA_character_),
    lat = function(r) scalar(pluck(r, "location", "lat"), NA_real_),
    lon = function(r) scalar(pluck(r, "location", "lon"), NA_real_),
    heading = function(r) scalar(r$heading, NA_real_)
  ))
  df$sent_at <- parse_time(df$sent_at)
  df
}
