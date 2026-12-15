sky_base_url <- function() {
  getOption("skylightr.base_url", "https://api.skylight.earth/graphql")
}

#' Send a GraphQL query to the Skylight API
#'
#' Low-level function used by the rest of the package. Useful to run
#' queries that the package does not wrap yet.
#'
#' @param query A GraphQL query string.
#' @param variables A named list of query variables, or `NULL`.
#' @param key Skylight API key. Defaults to [sky_auth()].
#' @return The `data` element of the response, as a list.
#' @examples
#' \dontrun{
#' sky_graphql("{ __typename }")
#' }
#' @export
sky_graphql <- function(query, variables = NULL, key = sky_auth()) {
  body <- list(query = query)
  if (!is.null(variables)) {
    body$variables <- variables
  }

  req <- httr2::request(sky_base_url())
  req <- httr2::req_auth_bearer_token(req, key)
  req <- httr2::req_user_agent(req, "SkylightR (https://github.com/cornejotux/SkylightR)")
  req <- httr2::req_body_json(req, body, auto_unbox = TRUE, null = "null", digits = NA)
  req <- httr2::req_retry(req, max_tries = 3)
  # Read the GraphQL error message instead of a bare HTTP error.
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
