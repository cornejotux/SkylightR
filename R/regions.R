regions_query <- "
query SearchRegions($input: SearchRegionsInput!) {
  searchRegions(input: $input) {
    meta { total }
    records {
      id
      %s
      properties {
        ... on EEZProperties { name eezId layerType shapeAreaSqKm }
        ... on MPAProperties { name mpaType noTake sovereign status layerType shapeAreaSqKm }
        ... on TWProperties { name sovereign layerType shapeAreaSqKm }
        ... on ProtectedAreaProperties {
          name wdpaId designation sovereign layerType shapeAreaSqKm
        }
      }
    }
  }
}"

region_layers <- list(
  EEZ = "EEZ",
  MPA = c("MPA", "PROTECTED_AREA"),
  TW = "TW"
)

#' List the regions available in Skylight
#'
#' Equivalent to `gfwr::gfw_regions()`. Skylight includes exclusive
#' economic zones, marine protected areas and territorial seas. RFMO areas
#' are not in Skylight, but data functions accept `region_source = "RFMO"`
#' and download the outline from Global Fishing Watch (see
#' [sky_gfw_region_geometry()]).
#'
#' @param region_source `"EEZ"`, `"MPA"` or `"TW"` (territorial seas).
#' @param name Optional text to match in the region name (case-insensitive,
#'   partial match). Skylight has more than 22,000 protected areas, so for
#'   `"MPA"` without a `name` only the large MPAs curated by Skylight are
#'   returned.
#' @param key Skylight API key. Defaults to [sky_auth()].
#' @return A data frame with `id` (the MRGID for EEZs, the WDPA ID for
#'   protected areas, as in `gfwr`), `label` (name), `region_id` (Skylight
#'   ID), `type`, `sovereign`, `designation` and `area_km2`.
#' @examples
#' \dontrun{
#' sky_regions("EEZ")
#' sky_regions("MPA", name = "Juan Fern")
#' }
#' @export
sky_regions <- function(region_source = "EEZ", name = NULL, key = sky_auth()) {
  region_source <- check_region_source(region_source, c("EEZ", "MPA", "TW"))
  if (region_source == "EEZ") {
    out <- eez_table(key)
    if (!is.null(name)) out <- out[grepl(name, out$label, ignore.case = TRUE), , drop = FALSE]
    rownames(out) <- NULL
    return(out)
  }
  layers <- region_layers[[region_source]]
  if (region_source == "MPA" && is.null(name)) {
    message("Returning the large MPAs curated by Skylight. Use `name` to search ",
            "the more than 22,000 protected areas.")
    layers <- "MPA"
  }
  search_regions(name = name, layers = layers, key = key)
}

#' Find the ID of a region
#'
#' Equivalent to `gfwr::gfw_region_id()`: converts a region name to its
#' code, or a code to its name.
#'
#' @param region Region name (partial match) or code. For `"EEZ"` the code
#'   is the Marine Regions MRGID, the same code used by `gfwr`. For `"MPA"`
#'   use the name: Skylight cannot search protected areas by WDPA ID (data
#'   functions can still use a WDPA ID; see [sky_gfw_region_geometry()]).
#' @inheritParams sky_regions
#' @return A data frame like [sky_regions()], with the matching regions.
#' @examples
#' \dontrun{
#' sky_region_id("Chile", "EEZ")
#' sky_region_id(8465, "EEZ")
#' sky_region_id("Francisco Coloane", "MPA")
#' }
#' @export
sky_region_id <- function(region, region_source = "EEZ", key = sky_auth()) {
  region_source <- check_region_source(region_source, c("EEZ", "MPA", "TW"))
  if (length(region) != 1 || is.na(region)) {
    stop("`region` must be a single name or code.", call. = FALSE)
  }
  if (region_source == "EEZ") {
    eez <- eez_table(key)
    if (is.numeric(region) || grepl("^[0-9]+$", region)) {
      return(eez[!is.na(eez$id) & eez$id == as.integer(region), , drop = FALSE])
    }
    hit <- eez[grepl(region, eez$label, ignore.case = TRUE), , drop = FALSE]
    if (nrow(hit) == 0) {
      hit <- eez[agrepl(region, eez$label, ignore.case = TRUE), , drop = FALSE]
    }
    rownames(hit) <- NULL
    return(hit)
  }
  if (is.numeric(region)) {
    stop("Skylight cannot search ", region_source, " regions by code; use the name.",
         call. = FALSE)
  }
  search_regions(name = region, layers = region_layers[[region_source]], key = key)
}

#' Get the outline of a region
#'
#' Returns the polygon of a region as an `sf` object, for mapping or to
#' clip results.
#'
#' @inheritParams sky_event
#' @return An `sfc` polygon or multipolygon in WGS84.
#' @examples
#' \dontrun{
#' plot(sky_region_geometry(8465, "EEZ"))
#' }
#' @export
sky_region_geometry <- function(region, region_source = NULL, key = sky_auth()) {
  reg <- resolve_region(region, region_source, key)
  region_sf(reg, key)
}

check_region_source <- function(region_source, allowed) {
  region_source <- toupper(region_source)
  if (length(region_source) != 1 || !region_source %in% allowed) {
    stop("`region_source` must be one of ", paste0("\"", allowed, "\"", collapse = ", "),
         ".", call. = FALSE)
  }
  region_source
}

search_regions <- function(name = NULL, layers = NULL, id = NULL, geometry = FALSE,
                           max_records = 1000, key = sky_auth()) {
  input <- list()
  if (!is.null(name)) input$name <- list(like = name)
  if (!is.null(layers)) input$layerType <- as_filter_values(layers)
  q <- sprintf(regions_query, if (geometry) "geometry { type coordinates }" else "")
  records <- fetch_pages(q, input, "searchRegions", max_records = max_records,
                         page_size = if (geometry) 50 else 1000, key = key)
  if (!is.null(id)) {
    records <- Filter(function(r) identical(r$id, id), records)
  }
  if (geometry) return(records)
  regions_to_df(records)
}

regions_to_df <- function(records) {
  p <- function(field, na = NA) function(r) scalar(pluck(r, "properties", field), na)
  df <- records_to_df(records, list(
    id = function(r) {
      scalar(pluck(r, "properties", "eezId") %||% pluck(r, "properties", "wdpaId"),
             NA_character_)
    },
    label = p("name", NA_character_),
    region_id = function(r) scalar(r$id, NA_character_),
    type = p("layerType", NA_character_),
    sovereign = p("sovereign", NA_character_),
    designation = function(r) {
      scalar(pluck(r, "properties", "designation") %||% pluck(r, "properties", "mpaType"),
             NA_character_)
    },
    area_km2 = p("shapeAreaSqKm", NA_real_)
  ))
  df$id <- as.character(df$id)
  df$label <- trimws(df$label)
  df
}

.sky_cache <- new.env(parent = emptyenv())

eez_table <- function(key = sky_auth()) {
  if (is.null(.sky_cache$eez)) {
    eez <- search_regions(layers = "EEZ", key = key)
    eez$id <- as.integer(eez$id)
    .sky_cache$eez <- eez[, c("id", "label", "region_id", "type", "area_km2")]
  }
  .sky_cache$eez
}

# Turn `region` / `region_source` into a list describing the region:
# `area_id` (Skylight ID) and/or `sf` (outline), plus label, type and area.
resolve_region <- function(region, region_source = NULL, key = sky_auth()) {
  if (is.null(region)) {
    if (!is.null(region_source)) {
      stop("`region` is required when `region_source` is given.", call. = FALSE)
    }
    return(NULL)
  }
  label <- if (is.atomic(region)) paste(region, collapse = ", ") else "region"
  from_row <- function(row) {
    if (nrow(row) == 0) {
      stop("No region matches '", label, "'.", call. = FALSE)
    }
    if (nrow(row) > 1 && is.character(region)) {
      exact <- row[tolower(row$label) == tolower(region), , drop = FALSE]
      if (nrow(exact) == 1) row <- exact
    }
    if (nrow(row) > 1) {
      shown <- utils::head(paste0("  - ", row$label, " (", row$type, ", region_id ",
                                  row$region_id, ")"), 10)
      stop(nrow(row), " regions match '", label, "'. Be more specific or pass ",
           "a region_id:\n", paste(shown, collapse = "\n"), call. = FALSE)
    }
    if (is.na(row$region_id)) stop("The region has no region_id.", call. = FALSE)
    list(area_id = row$region_id, label = row$label, type = row$type,
         area_km2 = row$area_km2 %||% NA_real_)
  }

  if (is.data.frame(region) && !inherits(region, "sf")) {
    if (is.null(region$region_id)) {
      stop("A data frame `region` must come from sky_regions() or sky_region_id().",
           call. = FALSE)
    }
    return(from_row(region))
  }
  if (is.null(region_source)) {
    region_source <- if (inherits(region, c("sf", "sfc", "sfg")) ||
                         (is.numeric(region) && length(region) == 4)) {
      "USER_SHAPEFILE"
    } else if (is.numeric(region) && length(region) == 1) {
      "EEZ"
    } else if (is.character(region) && length(region) == 1 &&
               grepl("^[0-9a-f]{8}-[0-9a-f]{4}-", region)) {
      "SKYLIGHT"
    } else {
      stop("Set `region_source` (\"EEZ\", \"MPA\", \"RFMO\", \"TW\" or \"USER_SHAPEFILE\").",
           call. = FALSE)
    }
  }
  region_source <- check_region_source(
    region_source, c("EEZ", "MPA", "RFMO", "TW", "USER_SHAPEFILE", "SKYLIGHT")
  )
  # Regions Skylight doesn't have: RFMOs, and MPAs given by WDPA ID. Their
  # outline is downloaded from Global Fishing Watch.
  if (region_source == "RFMO" || (region_source == "MPA" && is.numeric(region))) {
    sfc <- sky_gfw_region_geometry(region, region_source)
    return(list(sf = sfc, label = paste(region_source, region),
                area_km2 = as.numeric(sum(sf::st_area(sfc))) / 1e6))
  }
  if (region_source == "USER_SHAPEFILE") {
    if (!inherits(region, c("sf", "sfc", "sfg")) && !is.numeric(region)) {
      stop("With region_source = \"USER_SHAPEFILE\", `region` must be an sf object ",
           "or a bounding box c(xmin, ymin, xmax, ymax).", call. = FALSE)
    }
    sfc <- if (is.numeric(region)) bbox_to_sf(region) else as_wgs84_sfc(region)
    return(list(sf = sfc, label = "user region",
                area_km2 = as.numeric(sum(sf::st_area(sfc))) / 1e6))
  }
  if (region_source == "SKYLIGHT") {
    return(list(area_id = region, area_km2 = NA_real_))
  }
  from_row(sky_region_id(region, region_source, key))
}

# Outline of a resolved region as sfc (downloaded once for Skylight regions).
region_sf <- function(reg, key = sky_auth()) {
  if (!is.null(reg$sf)) return(reg$sf)
  if (is.null(reg$label) || is.null(reg$type)) {
    stop("Cannot download the outline of a region given only by its region_id; ",
         "select it with sky_region_id() instead.", call. = FALSE)
  }
  cache_key <- paste0("geom_", reg$area_id)
  if (is.null(.sky_cache[[cache_key]])) {
    rec <- search_regions(name = reg$label, layers = reg$type, id = reg$area_id,
                          geometry = TRUE, key = key)
    if (length(rec) == 0) stop("Could not download the region outline.", call. = FALSE)
    .sky_cache[[cache_key]] <- geojson_to_sfc(rec[[1]]$geometry)
  }
  .sky_cache[[cache_key]]
}

# Filters to send to the API for each piece of the region. Skylight regions
# are sent by ID; sf regions are split into simple polygons.
region_filters <- function(reg) {
  if (is.null(reg)) return(list(list()))
  if (!is.null(reg$area_id)) return(list(list(intersectsAreaId = list(eq = reg$area_id))))
  lapply(sf_query_parts(reg$sf), function(p) list(intersectsGeometry = p$geojson))
}
