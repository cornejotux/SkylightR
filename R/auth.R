#' Get your Skylight API key
#'
#' Reads the Skylight API key from the `SKYLIGHT_API_KEY` environment
#' variable, the same way `gfwr::gfw_auth()` reads `GFW_TOKEN`. Create a key
#' in the Skylight web app (*User Profile > API Keys*) and add it to your
#' `~/.Renviron` file (for example with `usethis::edit_r_environ()`):
#'
#' ```
#' SKYLIGHT_API_KEY=your-key-here
#' ```
#'
#' Then restart R. Never commit your key to a repository.
#'
#' @return The API key, as a string. Throws an error if it is not set.
#' @examples
#' \dontrun{
#' key <- sky_auth()
#' }
#' @export
sky_auth <- function() {
  key <- Sys.getenv("SKYLIGHT_API_KEY")
  if (!nzchar(key)) {
    stop(
      "No Skylight API key found. Add SKYLIGHT_API_KEY=your-key to your ",
      "~/.Renviron file (usethis::edit_r_environ()) and restart R.",
      call. = FALSE
    )
  }
  key
}

sky_has_key <- function() {
  nzchar(Sys.getenv("SKYLIGHT_API_KEY"))
}
