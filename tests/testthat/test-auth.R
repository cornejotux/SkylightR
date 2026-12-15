test_that("sky_key reads the environment variable", {
  withr_env <- Sys.getenv("SKYLIGHT_API_KEY")
  on.exit(Sys.setenv(SKYLIGHT_API_KEY = withr_env))

  Sys.setenv(SKYLIGHT_API_KEY = "abc")
  expect_equal(sky_key(), "abc")
  expect_true(sky_has_key())

  Sys.unsetenv("SKYLIGHT_API_KEY")
  expect_false(sky_has_key())
  expect_error(sky_key(), "SKYLIGHT_API_KEY")
})

test_that("an explicit key takes precedence", {
  expect_equal(sky_key("explicit"), "explicit")
})

test_that("sky_set_key validates its input", {
  expect_error(sky_set_key(""), "non-empty")
  expect_error(sky_set_key(c("a", "b")), "single")
})
