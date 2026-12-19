test_that("sample space weather joins onto the sample log", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)
  sw <- sample_space_weather()

  expect_s3_class(sw, "tbl_df")
  expect_true(all(c("datetime", "date", "kp", "sfi") %in% names(sw)))
  expect_true(nrow(sw) >= 8L)

  joined <- join_space_weather(log, space_weather = sw)
  expect_s3_class(joined, "tbl_df")
  expect_equal(nrow(joined), 25L)
  expect_true(all(c("kp", "sfi") %in% names(joined)))
  expect_false(any(is.na(joined$kp)))
  expect_false(any(is.na(joined$sfi)))
  expect_equal(attr(joined, "adif_header")$programid, "WSJT-X")
})

test_that("enrich_log adds solar and gray-line columns", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- enrich_log(read_adif(path), my_grid = "EM10")

  expect_true(all(c("sun_elev_home", "sun_elev_dx", "sun_elev_mid", "grayline") %in% names(log)))
  expect_true(any(is.finite(log$sun_elev_home)))
  expect_true(is.na(log$sun_elev_dx[16]))
})

test_that("condition plots and propagation model work offline", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- enrich_log(read_adif(path), my_grid = "EM10")
  log <- join_space_weather(log, sample_space_weather())

  expect_true(ggplot2::is_ggplot(plot_conditions_timeline(log)))
  expect_true(ggplot2::is_ggplot(plot_snr_by_kp(log)))
  expect_true(ggplot2::is_ggplot(plot_snr_by_solar(log)))
  expect_true(ggplot2::is_ggplot(plot_snr_by_path(log)))
  expect_true(ggplot2::is_ggplot(plot_conditions_timeline(log, sample_space_weather())))

  fit <- fit_propagation_model(log)
  expect_s3_class(fit, "seventy3_model")
  expect_true("sfi" %in% fit$term)
  expect_true("kp" %in% fit$term)
  expect_true(is.finite(attr(fit, "r_squared")))
  expect_output(print(fit), "seventy3 propagation model")

  analysis <- analyze_log(log, my_grid = "EM10")
  expect_false(is.null(analysis$conditions))
  expect_output(print(analysis), "Space-weather conditions")
})

test_that("space weather download failure warns and does not error", {
  local_mocked_bindings(
    .download_cached = function(...) NULL
  )

  expect_warning(
    sw <- read_space_weather("2026-04-10", "2026-04-13", cache = FALSE),
    "empty table"
  )
  expect_s3_class(sw, "tbl_df")
  expect_equal(nrow(sw), 0L)
  expect_named(sw, c("datetime", "date", "kp", "sfi"))

  log <- sample_log()
  expect_warning(
    joined <- join_space_weather(log, cache = FALSE),
    "set to NA"
  )
  expect_equal(nrow(joined), nrow(log))
  expect_true(all(is.na(joined$kp)))
  expect_true(all(is.na(joined$sfi)))
})
