test_that("regions are flattened into a data frame", {
  recs <- list(
    list(id = "a", properties = list(`__typename` = "EEZProperties", name = "Chile",
                                     eezId = 8465L, layerType = "EEZ", shapeAreaSqKm = 2488052)),
    list(id = "b", properties = list(`__typename` = "ProtectedAreaProperties",
                                     name = " Some Park ", wdpaId = list("1", "2"),
                                     designation = "Marine Park", sovereign = "Chile",
                                     layerType = "PROTECTED_AREA", shapeAreaSqKm = 500))
  )
  df <- SkylighR:::regions_to_df(recs)
  expect_equal(df$region_id, c("a", "b"))
  expect_equal(df$mrgid, c(8465L, NA))
  expect_equal(df$wdpa_id, c(NA, "1, 2"))
  expect_equal(df$name, c("Chile", "Some Park"))
  expect_equal(df$designation, c(NA, "Marine Park"))
})

test_that("region arguments are validated", {
  expect_equal(SkylighR:::resolve_region("abc-123"), "abc-123")
  expect_equal(SkylighR:::resolve_region(data.frame(region_id = "x")), "x")
  expect_null(SkylighR:::resolve_region(NULL))
  expect_error(SkylighR:::resolve_region(data.frame(region_id = NA_character_)), "one row")
  expect_error(SkylighR:::resolve_region(data.frame(region_id = c("x", "y"))), "one row")
  expect_error(SkylighR:::resolve_region(NA_character_), "region")
  expect_error(sky_regions(type = "ocean"), "Unknown region type")
  expect_error(sky_region(wdpa_id = 97), "name")
  expect_error(sky_region(), "mrgid")
})

test_that("ambiguous region matches list the candidates", {
  hit <- data.frame(region_id = c("a", "b"), name = c("X", "Y"), type = "EEZ")
  expect_error(SkylighR:::single_region(hit, "'test'"), "2 regions match")
})

test_that("regions can be looked up live by MRGID", {
  skip_on_cran()
  skip_if_not(sky_has_key(), "SKYLIGHT_API_KEY not set")
  r <- sky_region(mrgid = 8465)
  expect_equal(r$name, "Chile")
  expect_equal(r$type, "EEZ")
})
