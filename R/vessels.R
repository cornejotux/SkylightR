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

#' Search vessels
#'
#' Looks up vessel identity information (name, flag, type, gear, size and
#' owner) from Skylight, which combines AIS and Global Fishing Watch data.
#' Each field can have values from several sources; this function keeps
#' the first value, preferring AIS, and lists the sources used.
#'
#' @param mmsi Optional vector of MMSI numbers, for example the `mmsi`
#'   column returned by [sky_presence()].
#' @param query Optional free-text search (name, MMSI, IMO or call sign).
#' @param max_records Maximum number of vessels to return.
#' @param key Skylight API key. Defaults to [sky_key()].
#' @return A data frame with one row per vessel.
#' @examples
#' \dontrun{
#' sky_vessels(mmsi = c(503081880, 725000123))
#' sky_vessels(query = "STRIKER")
#' }
#' @export
sky_vessels <- function(mmsi = NULL, query = NULL, max_records = 1000, key = NULL) {
  if (is.null(mmsi) && is.null(query)) {
    stop("Provide `mmsi` or `query`.", call. = FALSE)
  }
  input <- list()
  if (!is.null(mmsi)) input$mmsi <- as_filter_values(mmsi)
  if (!is.null(query)) input$searchQuery <- query

  records <- fetch_pages(vessels_query, input, "searchVessels",
                         max_records = max_records, page_size = 500, key = key)
  first <- function(field, sub = NULL) function(r) {
    vals <- r[[field]] %||% list()
    if (length(vals) == 0) return(NA)
    srcs <- vapply(vals, function(v) v$source %||% "", character(1))
    v <- vals[[if ("AIS" %in% srcs) which(srcs == "AIS")[1] else 1]]$value
    if (!is.null(sub)) v <- v[[sub]]
    scalar(v)
  }
  df <- records_to_df(records, list(
    mmsi = function(r) as.character(scalar(r$mmsi, NA_character_)),
    name = first("vesselName"),
    imo = first("imo"),
    call_sign = first("callSign"),
    flag = first("flag"),
    vessel_type = first("vesselType"),
    gear_types = first("gearTypes"),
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
  df
}
