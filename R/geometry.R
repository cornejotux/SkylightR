# Geometry helpers. Skylight only accepts simple GeoJSON polygons, so
# multipolygons are split into parts and each part is queried separately.

# Largest area (km2) Skylight accepts for track queries by area: 10,000 km2
# for windows up to 1 day, 1,000 km2 for longer windows.
max_track_area_km2 <- function(w) {
  if (as.numeric(difftime(w$end, w$start, units = "hours")) > 24) 1000 else 10000
}

bbox_to_sf <- function(b) {
  if (length(b) != 4 || anyNA(b)) {
    stop("A numeric `region` must be a bounding box c(xmin, ymin, xmax, ymax).", call. = FALSE)
  }
  if (b[[1]] >= b[[3]] || b[[2]] >= b[[4]]) {
    stop("Invalid bounding box: xmin must be < xmax and ymin < ymax.", call. = FALSE)
  }
  if (b[[2]] < -90 || b[[4]] > 90 || b[[1]] < -180 || b[[3]] > 180) {
    stop("Bounding box must be in longitude/latitude (WGS84).", call. = FALSE)
  }
  bb <- sf::st_bbox(c(xmin = b[[1]], ymin = b[[2]], xmax = b[[3]], ymax = b[[4]]),
                    crs = sf::st_crs(4326))
  sf::st_as_sfc(bb)
}

# Normalise any sf input to a valid, unioned sfc in WGS84.
as_wgs84_sfc <- function(x) {
  if (inherits(x, "sfg")) x <- sf::st_sfc(x, crs = 4326)
  x <- sf::st_geometry(x)
  if (is.na(sf::st_crs(x))) {
    stop("The sf `region` has no coordinate reference system.", call. = FALSE)
  }
  x <- sf::st_transform(x, 4326)
  x <- sf::st_make_valid(x)
  if (length(x) > 1) x <- sf::st_union(x)
  x
}

# Split a region into simple polygons to send to the API. Very detailed
# outlines are simplified (only for the query; results are clipped to the
# original outline) and many small parts are merged.
sf_query_parts <- function(x, max_parts = 20, max_points = 2000) {
  x <- simplify_region(x, max_points)
  parts <- to_polygons(x)
  # Drop slivers left by simplification.
  areas <- as.numeric(sf::st_area(parts)) / 1e6
  parts <- parts[areas >= 1 | areas == max(areas)]
  if (length(parts) > max_parts) {
    # Keep the largest parts and cover the many small ones (islands) with
    # their convex hull. That only widens the query; results are clipped to
    # the real outline afterwards.
    areas <- as.numeric(sf::st_area(parts))
    ord <- order(areas, decreasing = TRUE)
    big <- parts[ord[seq_len(max_parts - 1)]]
    rest <- sf::st_convex_hull(sf::st_union(parts[ord[-seq_len(max_parts - 1)]]))
    parts <- c(big, to_polygons(rest))
  }
  lapply(seq_along(parts), function(i) {
    p <- parts[i]
    if (nrow(sf::st_coordinates(p)) > max_points) p <- sf::st_convex_hull(p)
    list(
      geojson = polygon_to_geojson(p),
      area_km2 = as.numeric(sf::st_area(p)) / 1e6
    )
  })
}

# Simplify a region until it has at most `max_points` vertices while
# keeping its area within 5%. Falls back to the convex hull, which only
# makes the query wider (results are clipped to the real outline later).
simplify_region <- function(x, max_points) {
  if (nrow(sf::st_coordinates(x)) <= max_points) return(x)
  area <- as.numeric(sum(sf::st_area(x)))
  for (tol in c(200, 500, 1000, 2000, 5000, 10000, 20000)) {
    s <- tryCatch({
      s <- sf::st_make_valid(sf::st_simplify(x, preserveTopology = TRUE, dTolerance = tol))
      s <- to_polygons(s)
      ratio <- as.numeric(sum(sf::st_area(s))) / area
      if (nrow(sf::st_coordinates(s)) <= max_points && abs(ratio - 1) < 0.05) s else NULL
    }, error = function(e) NULL)
    if (!is.null(s)) return(s)
  }
  sf::st_convex_hull(x)
}

to_polygons <- function(x) {
  types <- unique(as.character(sf::st_geometry_type(x)))
  if (!all(types %in% c("POLYGON", "MULTIPOLYGON"))) {
    x <- sf::st_collection_extract(x, "POLYGON")
  }
  sf::st_cast(x, "POLYGON")
}

# GeoJSON polygon (list) from a single-polygon sfc. Only the first polygon
# is used if simplification produced several.
polygon_to_geojson <- function(p) {
  xy <- sf::st_coordinates(p)
  # POLYGON: L1 = ring, L2 = feature. MULTIPOLYGON: L1 = ring, L2 = polygon,
  # L3 = feature. Keep the first polygon only.
  if ("L3" %in% colnames(xy)) {
    xy <- xy[xy[, "L3"] == xy[1, "L3"] & xy[, "L2"] == xy[1, "L2"], , drop = FALSE]
  } else if ("L2" %in% colnames(xy)) {
    xy <- xy[xy[, "L2"] == xy[1, "L2"], , drop = FALSE]
  }
  rings <- split(seq_len(nrow(xy)), xy[, "L1"])
  list(
    type = "Polygon",
    coordinates = unname(lapply(rings, function(idx) {
      ring <- round(xy[idx, c("X", "Y"), drop = FALSE], 6)
      if (any(ring[1, ] != ring[nrow(ring), ])) ring <- rbind(ring, ring[1, ])
      lapply(seq_len(nrow(ring)), function(i) unname(ring[i, ]))
    }))
  )
}

geojson_to_sfc <- function(geometry) {
  feature <- list(
    type = "Feature",
    properties = structure(list(), names = character(0)),
    geometry = geometry
  )
  txt <- jsonlite::toJSON(feature, auto_unbox = TRUE, digits = NA)
  read_geojson_text(txt)
}

# Logical vector: which points (lon, lat) fall inside the region.
points_in_region <- function(lon, lat, region_sfc) {
  if (length(lon) == 0) return(logical(0))
  pts <- sf::st_as_sf(data.frame(lon = lon, lat = lat), coords = c("lon", "lat"), crs = 4326)
  lengths(sf::st_intersects(pts, region_sfc)) > 0
}

# Read GeoJSON text via a temporary file (avoids encoding issues when the
# text is passed directly as a data source name).
read_geojson_text <- function(txt) {
  path <- tempfile(fileext = ".geojson")
  on.exit(unlink(path))
  writeLines(enc2utf8(as.character(txt)), path, useBytes = TRUE)
  sf::st_make_valid(sf::st_geometry(sf::st_read(path, quiet = TRUE)))
}
