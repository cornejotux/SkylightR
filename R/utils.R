`%||%` <- function(x, y) if (is.null(x)) y else x

# Return a scalar from a possibly NULL / list value, with a typed NA fallback.
scalar <- function(x, na = NA) {
  if (is.null(x) || length(x) == 0) {
    return(na)
  }
  if (is.list(x)) {
    x <- unlist(x, use.names = FALSE)
    if (length(x) == 0) return(na)
    if (length(x) > 1) return(paste(x, collapse = ", "))
  }
  x
}

# Pull a nested element, e.g. pluck(rec, "start", "point", "lat").
pluck <- function(x, ...) {
  for (k in list(...)) {
    if (is.null(x)) return(NULL)
    x <- x[[k]]
  }
  x
}

# Build a data frame from a list of records and a named list of extractor
# functions (one per column).
records_to_df <- function(records, columns) {
  if (length(records) == 0) {
    out <- lapply(columns, function(f) f(list())[0])
    return(as.data.frame(out, stringsAsFactors = FALSE))
  }
  out <- lapply(columns, function(f) {
    vals <- lapply(records, f)
    unlist(lapply(vals, function(v) if (is.null(v) || length(v) == 0) NA else v))
  })
  as.data.frame(out, stringsAsFactors = FALSE)
}

parse_time <- function(x) {
  x <- sub("\\.\\d+", "", x)
  x <- sub("Z$|\\+00:00$", "", x)
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

as_filter_values <- function(x) {
  if (is.null(x)) return(NULL)
  list(inc = as.list(as.character(x)))
}

# Run a paginated search query using limit/offset. `field` is the top-level
# query name in the response. Stops at `max_records` or at the API's 10,000
# limit + offset ceiling.
fetch_pages <- function(query, input, field, max_records = 10000,
                        page_size = 1000, key = NULL) {
  max_records <- min(max_records, 10000)
  page_size <- min(page_size, max_records)
  records <- list()
  offset <- 0
  total <- NA_integer_
  repeat {
    input$limit <- min(page_size, max_records - offset)
    input$offset <- offset
    res <- sky_graphql(query, list(input = input), key = key)[[field]]
    total <- res$meta$total %||% NA_integer_
    page <- res$records %||% list()
    records <- c(records, page)
    offset <- offset + length(page)
    if (length(page) < input$limit || offset >= max_records ||
        (!is.na(total) && offset >= total)) {
      break
    }
  }
  # Warn only when results were cut by the API ceiling, not when the user
  # asked for fewer records on purpose.
  if (!is.na(total) && total > length(records) && length(records) >= 10000) {
    warning(
      "Returned ", length(records), " of ", total, " records. ",
      "The API returns at most 10,000 records per search; use a shorter ",
      "period, a smaller area or more filters to get all of them.",
      call. = FALSE
    )
  }
  attr(records, "total") <- total
  records
}

# Run a paginated search once per region part (Skylight only accepts simple
# polygons) and combine the results without duplicates.
fetch_by_region <- function(query, input, field, reg, id_field, max_records = 10000,
                            page_size = 1000, key = NULL) {
  out <- list()
  seen <- character(0)
  for (f in region_filters(reg)) {
    recs <- fetch_pages(query, utils::modifyList(input, f), field,
                        max_records = max_records, page_size = page_size, key = key)
    ids <- vapply(recs, function(r) as.character(r[[id_field]] %||% NA), character(1))
    new <- is.na(ids) | !ids %in% seen
    out <- c(out, recs[new])
    seen <- c(seen, ids[new])
  }
  out
}
