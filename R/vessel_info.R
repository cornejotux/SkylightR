vessels_query <- "
query SearchVessels($input: SearchVesselsInput!) {
  searchVessels(input: $input) {
    meta { total }
    records {
      mmsi
      imo { value source }
      callSign { value source }
      vesselName { value source }
      flag { value source }
      vesselType { value source }
      gearTypes { value source }
      lengthMeters { value source }
      tonnageGt { value source }
      owners { value { ownerName } source }
    }
  }
}"

#' Get vessel information
#'
#' Equivalent to `gfwr::gfw_vessel_info()`. Skylight combines AIS and
#' Global Fishing Watch identity data. Unlike `gfwr`, which returns a list
#' of tables, this returns a single flat data frame with one row per
#' vessel. When a field has values from several sources, the AIS value is
#' preferred.
#'
#' @param query Free-text search: MMSI, IMO, call sign or name, as in
#'   `gfwr`.
#' @param mmsi Optional vector of MMSI numbers, for example
#'   `unique(events$vessel_ssvid)`.
#' @param max_records Maximum number of vessels to return.
#' @param key Skylight API key. Defaults to [sky_auth()].
#' @return A data frame with `ssvid` (MMSI), `shipname`, `flag`,
#'   `callsign`, `imo`, `vessel_type`, `geartypes`, `length_m`,
#'   `tonnage_gt`, `owner` and `sources`, or `NULL` if nothing matches.
#' @examples
#' \dontrun{
#' sky_vessel_info("STRIKER")
#' sky_vessel_info(mmsi = c(503081880, 725000822))
#' }
#' @export
sky_vessel_info <- function(query = NULL, mmsi = NULL, max_records = 1000,
                            key = sky_auth()) {
  if (is.null(query) && is.null(mmsi)) {
    stop("Provide `query` or `mmsi`.", call. = FALSE)
  }
  input <- list()
  if (!is.null(query)) input$searchQuery <- as.character(query)
  records <- list()
  if (is.null(mmsi)) {
    records <- fetch_pages(vessels_query, input, "searchVessels",
                           max_records = max_records, page_size = 500, key = key)
  } else {
    mmsi <- unique(as.character(mmsi[!is.na(mmsi)]))
    for (batch in split(mmsi, ceiling(seq_along(mmsi) / 500))) {
      input$mmsi <- as_filter_values(batch)
      records <- c(records, fetch_pages(vessels_query, input, "searchVessels",
                                        max_records = max_records, page_size = 500,
                                        key = key))
    }
  }
  if (length(records) == 0) return(NULL)

  first <- function(field, sub = NULL) function(r) {
    vals <- r[[field]] %||% list()
    if (length(vals) == 0) return(NA)
    srcs <- vapply(vals, function(v) v$source %||% "", character(1))
    v <- vals[[if ("AIS" %in% srcs) which(srcs == "AIS")[1] else 1]]$value
    if (!is.null(sub)) v <- v[[sub]]
    scalar(v)
  }
  df <- records_to_df(records, list(
    ssvid = function(r) as.character(scalar(r$mmsi, NA_character_)),
    shipname = first("vesselName"),
    flag = first("flag"),
    callsign = first("callSign"),
    imo = first("imo"),
    vessel_type = first("vesselType"),
    geartypes = first("gearTypes"),
    length_m = first("lengthMeters"),
    tonnage_gt = first("tonnageGt"),
    owner = first("owners", "ownerName"),
    sources = function(r) {
      s <- unique(unlist(lapply(r[c("vesselName", "flag", "vesselType")], function(x) {
        vapply(x %||% list(), function(v) v$source %||% NA_character_, character(1))
      })))
      paste(s[!is.na(s)], collapse = ", ")
    }
  ))
  df[!duplicated(df$ssvid), , drop = FALSE]
}
