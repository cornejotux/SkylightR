#' Get AIS vessel presence on a grid
#'
#' Equivalent to `gfwr::gfw_ais_presence()`. Returns vessel presence hours
#' per grid cell and time step, with the same columns as `gfwr`: `Lat`,
#' `Lon`, `Time Range`, optional grouping column, `Vessel IDs` (number of
#' vessels) and `Vessel Presence Hours`.
#'
#' Skylight does not provide gridded presence, so it is computed from AIS
#' track segments: the duration of each segment is spread evenly over the
#' points of its simplified path, and each point is assigned to a cell and
#' time step. AIS gaps are excluded. Results are an approximation and will
#' differ from GFW's, which uses every AIS position.
#'
#' @param spatial_resolution `"LOW"` (0.1 degree, default) or `"HIGH"`
#'   (0.01 degree).
#' @param temporal_resolution `"HOURLY"`, `"DAILY"` (default), `"MONTHLY"`,
#'   `"YEARLY"` or `"ENTIRE"`.
#' @inheritParams sky_event
#' @param region Area of interest (required). See [sky_event()].
#' @param group_by Optional: `"MMSI"`, `"FLAG"`, `"GEARTYPE"` or
#'   `"FLAGANDGEARTYPE"`. Flag and gear come from [sky_vessel_info()].
#' @return A data frame, or `NULL` if there is no activity.
#' @examples
#' \dontrun{
#' sky_ais_presence(period = "1d", region = "Francisco Coloane",
#'                  region_source = "MPA")
#' sky_ais_presence(temporal_resolution = "HOURLY", period = "6h",
#'                  region = c(-74, -42, -73, -41), group_by = "FLAG")
#' }
#' @export
sky_ais_presence <- function(spatial_resolution = "LOW", temporal_resolution = "DAILY",
                             start_date = NULL, end_date = NULL, period = "1d",
                             region = NULL, region_source = NULL, group_by = NULL,
                             key = sky_auth()) {
  ais_grid(spatial_resolution, temporal_resolution, start_date, end_date, period,
           region, region_source, group_by, key,
           activity = list(neq = "time_gap"), value_name = "Vessel Presence Hours")
}

#' Get apparent fishing hours on a grid
#'
#' Equivalent to `gfwr::gfw_ais_fishing_hours()`. Same as
#' [sky_ais_presence()] but only counts track segments that Skylight
#' classifies as fishing, and returns `Apparent Fishing Hours`.
#'
#' Skylight's fishing classification is not the same model as GFW's
#' apparent fishing, so results will differ.
#'
#' @inheritParams sky_ais_presence
#' @return A data frame, or `NULL` if there is no fishing activity.
#' @examples
#' \dontrun{
#' sky_ais_fishing_hours(period = "3d", region = 8465, region_source = "EEZ")
#' }
#' @export
sky_ais_fishing_hours <- function(spatial_resolution = "LOW", temporal_resolution = "DAILY",
                                  start_date = NULL, end_date = NULL, period = "1d",
                                  region = NULL, region_source = NULL, group_by = NULL,
                                  key = sky_auth()) {
  ais_grid(spatial_resolution, temporal_resolution, start_date, end_date, period,
           region, region_source, group_by, key,
           activity = list(eq = "fishing"), value_name = "Apparent Fishing Hours")
}

#' Get SAR vessel detections on a grid
#'
#' Equivalent to `gfwr::gfw_sar_vessel_detections()`. Counts Sentinel-1
#' radar detections per grid cell and time step. Detections matched to an
#' AIS vessel have an MMSI; unmatched detections are vessels not
#' broadcasting AIS ("dark" vessels). Use [sky_event()] with
#' `event_type = "SAR"` to get the individual detections.
#'
#' @inheritParams sky_ais_presence
#' @param group_by Optional: `"MATCHED"`, `"MMSI"` or `"FLAG"`.
#' @param matched Optional: `TRUE` for AIS-matched detections only, `FALSE`
#'   for unmatched (dark) detections only. Replaces the `matched` condition
#'   of `gfwr`'s `filter_by`.
#' @return A data frame with `Lat`, `Lon`, `Time Range`, optional grouping
#'   column, `Vessel IDs` (matched vessels) and `SAR Detections`, or `NULL`.
#' @examples
#' \dontrun{
#' sky_sar_vessel_detections(period = "3d", region = 8465, region_source = "EEZ",
#'                           matched = FALSE)
#' }
#' @export
sky_sar_vessel_detections <- function(spatial_resolution = "LOW",
                                      temporal_resolution = "DAILY",
                                      start_date = NULL, end_date = NULL, period = "1d",
                                      region = NULL, region_source = NULL, group_by = NULL,
                                      matched = NULL, key = sky_auth()) {
  res <- grid_resolution(spatial_resolution)
  temporal_resolution <- check_temporal(temporal_resolution)
  group_by <- check_group_by(group_by, c("MATCHED", "MMSI", "FLAG"))
  if (is.null(region)) stop("`region` is required.", call. = FALSE)

  det <- sky_event("SAR", start_date = start_date, end_date = end_date, period = period,
                   region = region, region_source = region_source, key = key, quiet = TRUE)
  if (is.null(det)) return(NULL)
  det$matched <- !is.na(det$vessel_ssvid)
  if (!is.null(matched)) det <- det[det$matched == matched, , drop = FALSE]
  if (nrow(det) == 0) return(NULL)

  pts <- data.frame(lon = det$lon, lat = det$lat, time = det$start,
                    ssvid = det$vessel_ssvid, value = 1, stringsAsFactors = FALSE)
  group_col <- NULL
  if (!is.null(group_by)) {
    if (group_by == "MATCHED") {
      pts$matched <- det$matched
      group_col <- "matched"
    } else if (group_by == "MMSI") {
      pts$mmsi <- det$vessel_ssvid
      group_col <- "mmsi"
    } else {
      pts$flag <- det$vessel_flag
      group_col <- "flag"
    }
  }
  w <- resolve_time(start_date, end_date, period)
  aggregate_grid(pts, res, temporal_resolution, w, group_col, "SAR Detections")
}

ais_grid <- function(spatial_resolution, temporal_resolution, start_date, end_date, period,
                     region, region_source, group_by, key, activity, value_name) {
  res <- grid_resolution(spatial_resolution)
  temporal_resolution <- check_temporal(temporal_resolution)
  group_by <- check_group_by(group_by, c("MMSI", "FLAG", "GEARTYPE", "FLAGANDGEARTYPE"))
  if (is.null(region)) stop("`region` is required.", call. = FALSE)

  w <- resolve_time(start_date, end_date, period)
  reg <- resolve_region(region, region_source, key)
  seg <- get_segments(w, reg, NULL, activity, key = key)
  if (is.null(seg) || nrow(seg) == 0) return(NULL)

  pts <- segments_to_points(seg, w)
  # Clip points to the region outline when it is available.
  outline <- tryCatch(region_sf(reg, key), error = function(e) NULL)
  if (!is.null(outline) && nrow(pts) > 0) {
    pts <- pts[points_in_region(pts$lon, pts$lat, outline), , drop = FALSE]
  }
  if (nrow(pts) == 0) return(NULL)

  group_col <- NULL
  if (!is.null(group_by)) {
    if (group_by == "MMSI") {
      pts$mmsi <- pts$ssvid
      group_col <- "mmsi"
    } else {
      info <- sky_vessel_info(mmsi = unique(pts$ssvid), key = key)
      flag <- if (is.null(info)) character(0) else stats::setNames(info$flag, info$ssvid)
      gear <- if (is.null(info)) character(0) else stats::setNames(info$geartypes, info$ssvid)
      if (group_by %in% c("FLAG", "FLAGANDGEARTYPE")) {
        pts$flag <- unname(flag[pts$ssvid])
        group_col <- c(group_col, "flag")
      }
      if (group_by %in% c("GEARTYPE", "FLAGANDGEARTYPE")) {
        pts$geartype <- unname(gear[pts$ssvid])
        group_col <- c(group_col, "geartype")
      }
    }
  }
  aggregate_grid(pts, res, temporal_resolution, w, group_col, value_name)
}

# Spread each segment's duration (hours) evenly over its path points, with
# times interpolated between the segment start and end. Only points inside
# the time window are kept.
segments_to_points <- function(seg, w) {
  out <- lapply(seq_len(nrow(seg)), function(i) {
    m <- seg$path[[i]]
    k <- nrow(m)
    if (k == 0) return(NULL)
    s <- seg$start[i]
    e <- if (is.na(seg$end[i])) w$end else seg$end[i]
    if (is.na(s) || e <= s) return(NULL)
    times <- if (k == 1) s + (e - s) / 2 else seq(s, e, length.out = k)
    hours <- as.numeric(difftime(e, s, units = "hours")) / k
    keep <- times >= w$start & times <= w$end
    if (!any(keep)) return(NULL)
    data.frame(lon = m[keep, 1], lat = m[keep, 2], time = times[keep],
               ssvid = seg$ssvid[i], value = hours, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) {
    out <- data.frame(lon = numeric(0), lat = numeric(0), time = as.POSIXct(character(0)),
                      ssvid = character(0), value = numeric(0))
  }
  out
}

aggregate_grid <- function(pts, res, temporal_resolution, w, group_col, value_name) {
  digits <- if (res >= 0.1) 1 else 2
  pts$Lat <- round(floor(pts$lat / res + 1e-9) * res, digits)
  pts$Lon <- round(floor(pts$lon / res + 1e-9) * res, digits)
  pts$`Time Range` <- time_bucket(pts$time, temporal_resolution, w)
  keys <- c("Lat", "Lon", "Time Range", group_col)
  id <- do.call(paste, c(lapply(keys, function(k) as.character(pts[[k]])), sep = "\r"))
  first <- !duplicated(id)
  out <- pts[first, keys, drop = FALSE]
  sums <- tapply(pts$value, id, sum)
  vessels <- tapply(pts$ssvid, id, function(x) length(unique(x[!is.na(x)])))
  out$`Vessel IDs` <- as.integer(vessels[id[first]])
  out[[value_name]] <- as.numeric(sums[id[first]])
  out <- out[order(out$`Time Range`, -out[[value_name]]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

time_bucket <- function(time, temporal_resolution, w) {
  switch(
    temporal_resolution,
    HOURLY = format(time, "%Y-%m-%d %H:00", tz = "UTC"),
    DAILY = format(time, "%Y-%m-%d", tz = "UTC"),
    MONTHLY = format(time, "%Y-%m", tz = "UTC"),
    YEARLY = format(time, "%Y", tz = "UTC"),
    ENTIRE = rep(paste(format(w$start, "%Y-%m-%d %H:%M", tz = "UTC"),
                       format(w$end, "%Y-%m-%d %H:%M", tz = "UTC"), sep = " / "),
                 length(time))
  )
}

grid_resolution <- function(spatial_resolution) {
  spatial_resolution <- toupper(spatial_resolution)
  if (identical(spatial_resolution, "LOW")) return(0.1)
  if (identical(spatial_resolution, "HIGH")) return(0.01)
  stop("`spatial_resolution` must be \"LOW\" (0.1 degree) or \"HIGH\" (0.01 degree).",
       call. = FALSE)
}

check_temporal <- function(temporal_resolution) {
  temporal_resolution <- toupper(temporal_resolution)
  allowed <- c("HOURLY", "DAILY", "MONTHLY", "YEARLY", "ENTIRE")
  if (length(temporal_resolution) != 1 || !temporal_resolution %in% allowed) {
    stop("`temporal_resolution` must be one of ", paste0("\"", allowed, "\"", collapse = ", "),
         ".", call. = FALSE)
  }
  temporal_resolution
}

check_group_by <- function(group_by, allowed) {
  if (is.null(group_by)) return(NULL)
  group_by <- toupper(group_by)
  if (length(group_by) != 1 || !group_by %in% allowed) {
    stop("`group_by` must be one of ", paste0("\"", allowed, "\"", collapse = ", "), ".",
         call. = FALSE)
  }
  group_by
}
