#' Set or get the Skylight API key
#'
#' The Skylight API authenticates with a personal API key, created in the
#' Skylight web app under *Profile > API Keys*. The key is read from the
#' `SKYLIGHT_API_KEY` environment variable. The recommended way to store it
#' is in your `~/.Renviron` file (for example with
#' `usethis::edit_r_environ()`), so it never ends up in your scripts or in
#' version control.
#'
#' @param key A Skylight API key. If `NULL`, the key is read from the
#'   `SKYLIGHT_API_KEY` environment variable.
#' @return `sky_set_key()` invisibly returns `TRUE`. `sky_key()` returns the
#'   key as a string, or throws an error if none is set.
#' @examples
#' \dontrun{
#' sky_set_key("my-api-key") # current session only
#' sky_key()
#' }
#' @export
sky_set_key <- function(key) {
  if (!is.character(key) || length(key) != 1 || !nzchar(key)) {
    stop("`key` must be a single non-empty string.", call. = FALSE)
  }
  Sys.setenv(SKYLIGHT_API_KEY = key)
  invisible(TRUE)
}

#' @rdname sky_set_key
#' @export
sky_key <- function(key = NULL) {
  if (!is.null(key)) {
    return(key)
  }
  key <- Sys.getenv("SKYLIGHT_API_KEY")
  if (!nzchar(key)) {
    stop(
      "No Skylight API key found. Set the SKYLIGHT_API_KEY environment ",
      "variable (for example in ~/.Renviron) or call sky_set_key().",
      call. = FALSE
    )
  }
  key
}

#' Check whether a Skylight API key is available
#'
#' @return `TRUE` if `SKYLIGHT_API_KEY` is set, `FALSE` otherwise.
#' @export
sky_has_key <- function() {
  nzchar(Sys.getenv("SKYLIGHT_API_KEY"))
}
