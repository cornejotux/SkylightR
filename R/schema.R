#' List the queries available in the Skylight API
#'
#' Uses GraphQL introspection to list the top-level queries the API exposes
#' for your account, with their arguments. Useful to discover endpoints that
#' are not covered by the public documentation.
#'
#' @param key A Skylight API key. Defaults to [sky_key()].
#' @return A data frame with one row per query: `name`, `arguments` and
#'   `description`.
#' @examples
#' \dontrun{
#' sky_queries()
#' }
#' @export
sky_queries <- function(key = NULL) {
  q <- "
  {
    __schema {
      queryType {
        fields {
          name
          description
          args { name }
        }
      }
    }
  }"
  fields <- sky_graphql(q, key = key)$`__schema`$queryType$fields
  data.frame(
    name = vapply(fields, function(f) f$name, character(1)),
    arguments = vapply(fields, function(f) {
      paste(vapply(f$args, function(a) a$name, character(1)), collapse = ", ")
    }, character(1)),
    description = vapply(fields, function(f) f$description %||% NA_character_, character(1)),
    stringsAsFactors = FALSE
  )
}
