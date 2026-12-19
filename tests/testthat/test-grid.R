test_that("grid_to_latlon returns center coordinates for known grids", {
  res <- expect_no_warning(grid_to_latlon(c("EM10", "JO65", "em10")))
  expect_s3_class(res, "data.frame")
  expect_named(res, c("lat", "lon"))

  expect_equal(res$lat[1], 30.5)
  expect_equal(res$lon[1], -97.0)
  expect_equal(res$lat[2], 55.5)
  expect_equal(res$lon[2], 13.0)
  expect_equal(res[3, ], res[1, ], ignore_attr = TRUE)
})

test_that("grid_to_latlon supports 2-, 6-, and 8-character grids", {
  res2 <- grid_to_latlon("JJ")
  expect_equal(res2$lat, 5.0)
  expect_equal(res2$lon, 10.0)

  res6 <- grid_to_latlon("FN31pr")
  expect_equal(res6$lon, -74 + 15 * (2 / 24) + (1 / 24), tolerance = 1e-6)
  expect_equal(res6$lat, 41 + 17 * (1 / 24) + (1 / 48), tolerance = 1e-6)

  res8 <- grid_to_latlon("JJ00aa00")
  expect_equal(res8$lon, 1 / 240, tolerance = 1e-9)
  expect_equal(res8$lat, 1 / 480, tolerance = 1e-9)
})

test_that("grid_to_latlon handles NA and empty grids silently and warns on invalid grids", {
  res_na <- expect_no_warning(grid_to_latlon(c("EM10", NA, "")))
  expect_true(is.na(res_na$lat[2]))
  expect_true(is.na(res_na$lon[2]))
  expect_true(is.na(res_na$lat[3]))

  expect_warning(
    res_bad <- grid_to_latlon(c("EM10", "ZZ99", "E1", "EM10zz")),
    "Invalid Maidenhead"
  )
  expect_equal(res_bad$lat[1], 30.5)
  expect_true(all(is.na(res_bad$lat[2:4])))
  expect_true(all(is.na(res_bad$lon[2:4])))

  expect_equal(nrow(grid_to_latlon(character(0))), 0L)
  expect_s3_class(grid_to_latlon("EM10"), "tbl_df")
})

test_that("qso_distance computes accurate distance and bearing", {
  # EM10 (30.5, -97) to JO65 (55.5, 13): ~8289 km, bearing ~35 deg
  d <- qso_distance("EM10", "JO65")
  expect_s3_class(d, "data.frame")
  expect_named(d, c("distance_km", "bearing_deg"))
  expect_equal(d$distance_km, 8289, tolerance = 10)
  expect_true(d$bearing_deg > 30 && d$bearing_deg < 40)

  # Identical grid: 0 distance, NA bearing
  same <- qso_distance("EM10", "EM10")
  expect_equal(same$distance_km, 0)
  expect_true(is.na(same$bearing_deg))

  # Recycling length-1 origin across multiple destinations
  vec <- qso_distance("EM10", c("JO65", "FN31pr", NA))
  expect_equal(nrow(vec), 3L)
  expect_true(is.na(vec$distance_km[3]))
  expect_true(is.na(vec$bearing_deg[3]))

  # Incompatible lengths error
  expect_error(qso_distance(c("EM10", "JO65"), c("FN31", "PM95", "QF56")))
})
