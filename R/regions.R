regions_query <- "
query SearchRegions($input: SearchRegionsInput!) {
  searchRegions(input: $input) {
    meta { total }
    records {
      id
      properties {
        ... on EEZProperties { __typename name eezId layerType shapeAreaSqKm }
        ... on MPAProperties {
          __typename name mpaId mpaType noTake sovereign status layerType shapeAreaSqKm
        }
        ... on TWProperties { __typename name twId sovereign territory layerType shapeAreaSqKm }
        ... on ProtectedAreaProperties {
          __typename name wdpaId designation protectedAreaCategory sovereign
          layerType shapeAreaSqKm
        }
      }
    }
  }
}"

#' Skylight region types
#'
#' * `EEZ`: exclusive economic zones (Marine Regions, identified by MRGID).
#' * `MPA`: large marine protected areas curated by Skylight.
#' * `PROTECTED_AREA`: marine protected areas from ProtectedSeas, with their
#'   WDPA identifier when available.
#' * `TW`: territorial seas (12 nautical miles).
#' @export
sky_region_types <- c("EEZ", "MPA", "PROTECTED_AREA", "TW")

#' Search Skylight regions
#'
#' Skylight includes a catalogue of predefined regions: exclusive economic
#' zones, territorial seas and marine protected areas. Their `region_id` can
#' be passed as `region` to the data functions, so you don't need to supply
#' a polygon.
#'
#' @param name Optional text to match in the region name (case-insensitive,
#'   partial match).
#' @param type Optional region type(s); see [sky_region_types].
#' @param max_records Maximum number of regions to return.
#' @param key Skylight API key. Defaults to [sky_key()].
#' @return A data frame with `region_id`, `name`, `type`, `mrgid` (EEZ),
#'   `wdpa_id` (protected areas), `sovereign`, `designation`, `no_take`,
#'   `status` and `area_km2`.
#' @examples
#' \dontrun{
#' sky_regions("Juan Fern")
#' sky_regions("Chile", type = "EEZ")
#' }
#' @export
sky_regions <- function(name = NULL, type = NULL, max_records = 100, key = NULL) {
  if (!is.null(type)) {
    type <- toupper(type)
    bad <- setdiff(type, sky_region_types)
    if (length(bad) > 0) {
      stop("Unknown region type: ", paste(bad, collapse = ", "),
           ". Use one of ", paste(sky_region_types, collapse = ", "), ".", call. = FALSE)
    }
  }
  input <- list()
  if (!is.null(name)) input$name <- list(like = name)
  if (!is.null(type)) input$layerType <- as_filter_values(type)
  records <- fetch_pages(regions_query, input, "searchRegions",
                         max_records = max_records, key = key)
  regions_to_df(records)
}

regions_to_df <- function(records) {
  p <- function(field, na = NA) function(r) scalar(pluck(r, "properties", field), na)
  df <- records_to_df(records, list(
    region_id = function(r) scalar(r$id, NA_character_),
    name = p("name", NA_character_),
    type = p("layerType", NA_character_),
    mrgid = p("eezId", NA_integer_),
    wdpa_id = p("wdpaId", NA_character_),
    sovereign = p("sovereign", NA_character_),
    designation = function(r) {
      scalar(pluck(r, "properties", "designation") %||% pluck(r, "properties", "mpaType"),
             NA_character_)
    },
    no_take = p("noTake", NA_character_),
    status = p("status", NA_character_),
    area_km2 = p("shapeAreaSqKm", NA_real_)
  ))
  df$name <- trimws(df$name)
  df$wdpa_id <- as.character(df$wdpa_id)
  df
}

# Cached table of EEZ regions, used to translate MRGIDs.
.sky_cache <- new.env(parent = emptyenv())

eez_table <- function(key = NULL) {
  if (is.null(.sky_cache$eez)) {
    .sky_cache$eez <- sky_regions(type = "EEZ", max_records = 1000, key = key)
  }
  .sky_cache$eez
}

#' Find the Skylight region for an MRGID, WDPA ID or name
#'
#' Translates identifiers used elsewhere into Skylight region IDs:
#'
#' * `mrgid`: Marine Regions Gazetteer ID of an exclusive economic zone. The
#'   EEZ IDs returned by `gfwr::get_region_id(region_source = "EEZ")` are
#'   MRGIDs, so they work here directly.
#' * `wdpa_id`: World Database on Protected Areas ID (the MPA IDs used by
#'   `gfwr`). Skylight cannot search by WDPA ID directly, so `name` is also
#'   required to find the candidates.
#' * `name`: region name, optionally restricted by `type`.
#'
#' @param mrgid,wdpa_id,name,type See Details. Give `mrgid`, `wdpa_id` +
#'   `name`, or `name`.
#' @param key Skylight API key. Defaults to [sky_key()].
#' @return A one-row data frame as returned by [sky_regions()]. An error is
#'   thrown if nothing, or more than one region, matches.
#' @examples
#' \dontrun{
#' sky_region(mrgid = 8465)                       # Chilean EEZ
#' sky_region(name = "Juan Fern", type = "PROTECTED_AREA")
#' sky_region(wdpa_id = 97, name = "Juan Fern")
#' }
#' @export
sky_region <- function(mrgid = NULL, wdpa_id = NULL, name = NULL, type = NULL,
                       key = NULL) {
  if (!is.null(mrgid)) {
    eez <- eez_table(key)
    hit <- eez[!is.na(eez$mrgid) & eez$mrgid %in% as.integer(mrgid), , drop = FALSE]
    if (nrow(hit) == 0) {
      stop("No Skylight EEZ found for MRGID ", paste(mrgid, collapse = ", "),
           ". Only EEZ MRGIDs are supported.", call. = FALSE)
    }
    return(single_region(hit, paste("MRGID", mrgid)))
  }
  if (!is.null(wdpa_id)) {
    if (is.null(name)) {
      stop("Skylight cannot search by WDPA ID alone; also give part of the `name`.",
           call. = FALSE)
    }
    cand <- sky_regions(name = name, type = type, max_records = 1000, key = key)
    ids <- strsplit(cand$wdpa_id, ",\\s*")
    hit <- cand[vapply(ids, function(x) as.character(wdpa_id) %in% x, logical(1)), , drop = FALSE]
    if (nrow(hit) == 0) {
      stop("No Skylight region with WDPA ID ", wdpa_id, " and a name matching '",
           name, "'.", call. = FALSE)
    }
    return(single_region(hit, paste("WDPA ID", wdpa_id)))
  }
  if (!is.null(name)) {
    hit <- sky_regions(name = name, type = type, max_records = 50, key = key)
    exact <- hit[tolower(hit$name) == tolower(name), , drop = FALSE]
    if (nrow(exact) == 1) return(exact)
    return(single_region(hit, paste0("'", name, "'")))
  }
  stop("Give `mrgid`, `wdpa_id` and `name`, or `name`.", call. = FALSE)
}

single_region <- function(hit, label) {
  if (nrow(hit) == 0) {
    stop("No Skylight region matches ", label, ".", call. = FALSE)
  }
  if (nrow(hit) > 1) {
    shown <- utils::head(paste0("  - ", hit$name, " (", hit$type, ", ", hit$region_id, ")"), 10)
    stop(nrow(hit), " regions match ", label, ". Be more specific, or pass one ",
         "of these region_id values:\n", paste(shown, collapse = "\n"), call. = FALSE)
  }
  rownames(hit) <- NULL
  hit
}

# Turn the `region` argument of data functions into a Skylight region ID.
# Accepts a region ID string, a numeric MRGID, or a data frame from
# sky_regions() / sky_region() with one row.
resolve_region <- function(region, key = NULL) {
  if (is.null(region)) return(NULL)
  if (is.data.frame(region)) {
    if (nrow(region) != 1 || is.null(region$region_id) || is.na(region$region_id)) {
      stop("A data frame `region` must have one row and a `region_id` column.", call. = FALSE)
    }
    return(region$region_id)
  }
  if (is.numeric(region) && length(region) == 1) {
    return(sky_region(mrgid = region, key = key)$region_id)
  }
  if (is.character(region) && length(region) == 1 && !is.na(region) && nzchar(region)) {
    if (grepl("^[0-9]+$", region)) {
      return(sky_region(mrgid = as.integer(region), key = key)$region_id)
    }
    return(region)
  }
  stop("`region` must be a Skylight region ID, an EEZ MRGID, or a row from sky_regions().",
       call. = FALSE)
}

# Track and presence queries only accept regions up to 10,000 km2.
region_area_error <- function(e) {
  msg <- conditionMessage(e)
  if (grepl("exceeds maximum", msg)) {
    stop(msg, ". Track and presence queries by `region` only work for regions ",
         "up to 10,000 km2; for larger regions pass an `area` polygon or ",
         "bounding box instead.", call. = FALSE)
  }
  stop(e)
}
