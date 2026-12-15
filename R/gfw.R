gfw_region_datasets <- c(
  EEZ = "public-eez-areas",
  MPA = "public-mpa-all",
  RFMO = "public-rfmo"
)

#' Get a region polygon from Global Fishing Watch
#'
#' Downloads the outline of a Global Fishing Watch region (EEZ, MPA or
#' RFMO) from the GFW API, using the same codes as
#' `gfwr::gfw_region_id()`. The result can be passed as `region` to any
#' SkylightR function, which is how regions that Skylight does not have (for
#' example RFMOs, or MPAs identified by WDPA ID) can be queried.
#'
#' You don't usually need to call this directly: data functions call it
#' when `region_source = "RFMO"`, or when `region_source = "MPA"` and
#' `region` is a number (a WDPA ID).
#'
#' Requires a Global Fishing Watch API token in the `GFW_TOKEN`
#' environment variable, the same one `gfwr` uses.
#'
#' @param region Region code: MRGID for `"EEZ"`, WDPA ID for `"MPA"`, or
#'   RFMO acronym (e.g. `"SPRFMO"`, `"ICCAT"`) for `"RFMO"`.
#' @param region_source `"EEZ"`, `"MPA"` or `"RFMO"`.
#' @param gfw_token Global Fishing Watch API token. Defaults to the
#'   `GFW_TOKEN` environment variable.
#' @return An `sfc` polygon or multipolygon in WGS84.
#' @examples
#' \dontrun{
#' sprfmo <- sky_gfw_region_geometry("SPRFMO", "RFMO")
#' nasca <- sky_gfw_region_geometry(555745302, "MPA")
#' }
#' @export
sky_gfw_region_geometry <- function(region, region_source,
                                    gfw_token = Sys.getenv("GFW_TOKEN")) {
  region_source <- check_region_source(region_source, names(gfw_region_datasets))
  if (!nzchar(gfw_token)) {
    stop("A Global Fishing Watch token is needed to download ", region_source,
         " outlines. Add GFW_TOKEN=your-token to ~/.Renviron (the same token gfwr ",
         "uses) and restart R.", call. = FALSE)
  }
  if (length(region) != 1 || is.na(region)) {
    stop("`region` must be a single GFW region code.", call. = FALSE)
  }
  cache_key <- paste0("gfw_", region_source, "_", region)
  if (!is.null(.sky_cache[[cache_key]])) return(.sky_cache[[cache_key]])

  req <- httr2::request("https://gateway.api.globalfishingwatch.org/v3/datasets")
  req <- httr2::req_url_path_append(req, gfw_region_datasets[[region_source]],
                                    "context-layers", as.character(region))
  req <- httr2::req_auth_bearer_token(req, gfw_token)
  req <- httr2::req_user_agent(req, "SkylightR (https://github.com/cornejotux/SkylightR)")
  req <- httr2::req_retry(req, max_tries = 3)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  status <- httr2::resp_status(resp)
  if (status == 404 || status == 422) {
    stop("GFW has no ", region_source, " region with code '", region, "'. ",
         "Check the code with gfwr::gfw_region_id().", call. = FALSE)
  }
  if (status >= 400) {
    stop("The GFW API request failed with HTTP status ", status, ".", call. = FALSE)
  }
  txt <- httr2::resp_body_string(resp)
  sfc <- as_wgs84_sfc(read_geojson_text(txt))
  .sky_cache[[cache_key]] <- sfc
  sfc
}
