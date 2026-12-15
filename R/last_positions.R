last_positions_query <- "
query SearchLastKnownPositionsQuery($input: SearchLastKnownPositionsInput) {
  searchLastKnownPositions(input: $input) {
    meta { total }
    records { trackId mmsi sentAt heading location { lat lon } }
  }
}"

#' Get the last known position of vessels
#'
#' Returns the latest AIS position of each vessel whose last position was
#' sent within the time window: a snapshot of which vessels are in a region
#' right now. Comparable to `gfwr::gfw_vessel_info()` combined with GFW's
#' latest positions, which `gfwr` does not expose for recent days.
#'
#' @inheritParams sky_event
#' @param vessels Optional vector of MMSI numbers. Either `vessels` or
#'   `region` must be given.
#' @param max_records Maximum number of vessels to return.
#' @return A data frame with `ssvid` (MMSI), `track_id`, `timestamp`,
#'   `lat`, `lon` and `heading`, or `NULL` if there are none.
#' @examples
#' \dontrun{
#' sky_last_positions(period = "2h", region = 8465, region_source = "EEZ")
#' }
#' @export
sky_last_positions <- function(start_date = NULL, end_date = NULL, period = "1d",
                               region = NULL, region_source = NULL, vessels = NULL,
                               max_records = 10000, key = sky_auth()) {
  if (is.null(region) && is.null(vessels)) {
    stop("Provide `region` or `vessels`.", call. = FALSE)
  }
  w <- resolve_time(start_date, end_date, period)
  reg <- resolve_region(region, region_source, key)
  input <- list(sentAt = list(gte = w$start_iso, lte = w$end_iso),
                sortBy = "sentAt", sortDirection = "desc")
  if (!is.null(vessels)) input$mmsi <- as_filter_values(vessels)

  records <- fetch_by_region(last_positions_query, input, "searchLastKnownPositions", reg,
                             id_field = "trackId", max_records = max_records, key = key)
  df <- records_to_df(records, list(
    ssvid = function(r) as.character(scalar(r$mmsi, NA_character_)),
    track_id = function(r) scalar(r$trackId, NA_character_),
    timestamp = function(r) scalar(r$sentAt, NA_character_),
    lat = function(r) scalar(pluck(r, "location", "lat"), NA_real_),
    lon = function(r) scalar(pluck(r, "location", "lon"), NA_real_),
    heading = function(r) scalar(r$heading, NA_real_)
  ))
  df$ssvid <- as.character(df$ssvid)
  df$timestamp <- parse_time(df$timestamp)
  if (!is.null(reg$sf) && nrow(df) > 0) {
    df <- df[points_in_region(df$lon, df$lat, reg$sf), , drop = FALSE]
  }
  if (nrow(df) == 0) return(NULL)
  rownames(df) <- NULL
  df
}
