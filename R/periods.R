#' Recent time windows supported by SkylighR
#'
#' The package is designed around short, recent windows: the last 3 days,
#' 1 day, 12 hours, 6 hours and 2 hours.
#'
#' @export
sky_periods <- c("2h" = 2, "6h" = 6, "12h" = 12, "1d" = 24, "3d" = 72)

#' Build a recent time window
#'
#' Returns the start and end of a time window that ends at `end` (by default,
#' now) and goes back the length of `period`.
#'
#' @param period One of `"2h"`, `"6h"`, `"12h"`, `"1d"` or `"3d"`, or a
#'   number of hours.
#' @param end End of the window, as a `POSIXct`. Defaults to the current
#'   time.
#' @return A list with `start` and `end` (`POSIXct`, UTC) and their ISO 8601
#'   strings `start_iso` and `end_iso`, ready to be sent to the API.
#' @examples
#' sky_window("6h")
#' sky_window("3d", end = as.POSIXct("2026-12-14 12:00", tz = "UTC"))
#' @export
sky_window <- function(period = "1d", end = Sys.time()) {
  hours <- period_hours(period)
  if (!inherits(end, "POSIXct") || length(end) != 1 || is.na(end)) {
    stop("`end` must be a single POSIXct date-time.", call. = FALSE)
  }
  end <- as.POSIXct(format(end, tz = "UTC", usetz = TRUE), tz = "UTC")
  start <- end - hours * 3600
  list(
    start = start,
    end = end,
    start_iso = format_iso(start),
    end_iso = format_iso(end)
  )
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

format_iso <- function(x) {
  format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
