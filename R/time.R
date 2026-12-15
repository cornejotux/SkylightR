#' Recent periods supported by SkylightR
#'
#' Shortcuts for the time windows the package is designed for.
#' @export
sky_periods <- c("2h" = 2, "6h" = 6, "12h" = 12, "1d" = 24, "3d" = 72)

#' Build a recent time window
#'
#' Returns the start and end of a window that ends at `end` (by default,
#' now) and goes back the length of `period`. All data functions call this
#' when `start_date` is not given.
#'
#' @param period One of `"2h"`, `"6h"`, `"12h"`, `"1d"` or `"3d"`, or a
#'   number of hours.
#' @param end End of the window, as a `POSIXct`. Defaults to now.
#' @return A list with `start` and `end` (`POSIXct`, UTC) and their ISO 8601
#'   strings `start_iso` and `end_iso`.
#' @examples
#' sky_window("6h")
#' sky_window("3d", end = as.POSIXct("2026-12-14 12:00", tz = "UTC"))
#' @export
sky_window <- function(period = "1d", end = Sys.time()) {
  hours <- period_hours(period)
  end <- as_utc(end, "end")
  make_window(end - hours * 3600, end)
}

make_window <- function(start, end) {
  if (start >= end) {
    stop("`start_date` must be before `end_date`.", call. = FALSE)
  }
  list(start = start, end = end, start_iso = format_iso(start), end_iso = format_iso(end))
}

period_hours <- function(period) {
  if (is.numeric(period) && length(period) == 1 && !is.na(period) && period > 0) {
    return(period)
  }
  if (is.character(period) && length(period) == 1 && period %in% names(sky_periods)) {
    return(unname(sky_periods[[period]]))
  }
  stop(
    "`period` must be one of ",
    paste0("\"", names(sky_periods), "\"", collapse = ", "),
    ", or a positive number of hours.",
    call. = FALSE
  )
}

# Accepts POSIXct, Date, "YYYY-MM-DD" or "YYYY-MM-DD HH:MM[:SS]" (UTC).
as_utc <- function(x, arg) {
  bad <- function() {
    stop("`", arg, "` must be a date (\"YYYY-MM-DD\"), a date-time ",
         "(\"YYYY-MM-DD HH:MM\", UTC) or a POSIXct.", call. = FALSE)
  }
  if (length(x) != 1 || is.na(x)) bad()
  if (inherits(x, "POSIXct")) {
    return(as.POSIXct(format(x, tz = "UTC", usetz = TRUE), tz = "UTC"))
  }
  if (inherits(x, "Date")) {
    return(as.POSIXct(format(x), tz = "UTC"))
  }
  if (is.character(x)) {
    x <- sub("T", " ", sub("Z$", "", x))
    for (fmt in c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d")) {
      out <- as.POSIXct(x, format = fmt, tz = "UTC")
      if (!is.na(out) && nchar(x) == nchar(format(out, fmt))) return(out)
    }
  }
  bad()
}

# Resolve the time arguments shared by all data functions.
resolve_time <- function(start_date = NULL, end_date = NULL, period = "1d") {
  end <- if (is.null(end_date)) Sys.time() else as_utc(end_date, "end_date")
  if (is.null(start_date)) {
    return(sky_window(period, end))
  }
  make_window(as_utc(start_date, "start_date"), as_utc(end, "end_date"))
}

format_iso <- function(x) {
  format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
