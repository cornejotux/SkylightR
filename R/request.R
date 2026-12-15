sky_base_url <- function() {
  getOption("skylighr.base_url", "https://api.skylight.earth/graphql")
}

#' Send a GraphQL query to the Skylight API
#'
#' Low-level function used by the rest of the package. It sends a query to
#' the Skylight GraphQL endpoint, retries on transient errors and turns
#' GraphQL errors into R errors.
#'
#' @param query A GraphQL query string.
#' @param variables A named list of query variables, or `NULL`.
#' @param key A Skylight API key. Defaults to [sky_key()].
#' @return The `data` element of the response, as a list.
#' @examples
#' \dontrun{
#' sky_graphql("{ __typename }")
#' }
#' @export
sky_graphql <- function(query, variables = NULL, key = NULL) {
  body <- list(query = query)
  if (!is.null(variables)) {
    body$variables <- variables
  }

  req <- httr2::request(sky_base_url())
  req <- httr2::req_auth_bearer_token(req, sky_key(key))
  req <- httr2::req_user_agent(req, "SkylighR (https://github.com/cornejotux/SkylighR)")
  req <- httr2::req_body_json(req, body, auto_unbox = TRUE, null = "null")
  req <- httr2::req_retry(req, max_tries = 3)
  # Let us read the GraphQL error message instead of a bare HTTP error.
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  resp <- httr2::req_perform(req)
  status <- httr2::resp_status(resp)
  parsed <- tryCatch(
    httr2::resp_body_json(resp, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (!is.null(parsed$errors) && length(parsed$errors) > 0) {
    msgs <- vapply(parsed$errors, function(e) e$message %||% "Unknown error", character(1))
    stop("Skylight API error: ", paste(unique(msgs), collapse = "; "), call. = FALSE)
  }
  if (status >= 400) {
    stop("Skylight API request failed with HTTP status ", status, ".", call. = FALSE)
  }
  parsed$data
}

`%||%` <- function(x, y) if (is.null(x)) y else x
