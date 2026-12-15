#' Define an area of interest
#'
#' Converts an area into the GeoJSON polygon the Skylight API expects. All
#' functions that take an `area` argument call this internally, so you can
#' pass any of the accepted forms directly.
#'
#' @param area One of:
#'   * a numeric bounding box `c(xmin, ymin, xmax, ymax)` in longitude and
#'     latitude (WGS84);
#'   * an `sf`, `sfc` or `sfg` object with a single polygon (requires the
#'     `sf` package); it is transformed to WGS84 if needed;
#'   * a GeoJSON-like list with `type = "Polygon"` and `coordinates`.
#' @return A list with `type` and `coordinates`.
#' @examples
#' sky_area(c(-76, -40, -72, -36))
#' @export
sky_area <- function(area) {
  if (is.null(area)) {
    return(NULL)
  }
  if (is.numeric(area)) {
    if (length(area) != 4 || anyNA(area)) {
      stop("A numeric `area` must be a bounding box c(xmin, ymin, xmax, ymax).", call. = FALSE)
    }
    xmin <- area[[1]]; ymin <- area[[2]]; xmax <- area[[3]]; ymax <- area[[4]]
    if (xmin >= xmax || ymin >= ymax) {
      stop("Invalid bounding box: xmin must be < xmax and ymin < ymax.", call. = FALSE)
    }
    if (ymin < -90 || ymax > 90 || xmin < -180 || xmax > 180) {
      stop("Bounding box must be in longitude/latitude (WGS84).", call. = FALSE)
    }
    ring <- list(c(xmin, ymin), c(xmax, ymin), c(xmax, ymax), c(xmin, ymax), c(xmin, ymin))
    return(list(type = "Polygon", coordinates = list(ring)))
  }
  if (inherits(area, c("sf", "sfc", "sfg"))) {
    return(sf_to_geojson(area))
  }
  if (is.list(area) && identical(area$type, "Polygon") && !is.null(area$coordinates)) {
    return(area)
  }
  stop(
    "`area` must be a bounding box c(xmin, ymin, xmax, ymax), an sf polygon ",
    "or a GeoJSON polygon list.",
    call. = FALSE
  )
}

sf_to_geojson <- function(x) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The 'sf' package is required to use sf objects as `area`.", call. = FALSE)
  }
  if (inherits(x, "sfg")) {
    x <- sf::st_sfc(x, crs = 4326)
  }
  x <- sf::st_geometry(x)
  if (is.na(sf::st_crs(x))) {
    stop("The sf `area` has no coordinate reference system.", call. = FALSE)
  }
  x <- sf::st_transform(x, 4326)
  if (length(x) > 1) {
    x <- sf::st_union(x)
  }
  type <- as.character(sf::st_geometry_type(x))
  if (type == "MULTIPOLYGON") {
    parts <- sf::st_cast(x, "POLYGON")
    if (length(parts) > 1) {
      stop("`area` must be a single polygon; got a multipolygon with several parts.", call. = FALSE)
    }
    x <- parts
  }
  if (as.character(sf::st_geometry_type(x)) != "POLYGON") {
    stop("`area` must be a polygon.", call. = FALSE)
  }
  rings <- unclass(x[[1]])
  list(
    type = "Polygon",
    coordinates = lapply(rings, function(r) lapply(seq_len(nrow(r)), function(i) unname(r[i, 1:2])))
  )
}
