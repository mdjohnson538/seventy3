test_that("plot_qsos_by_band returns a ggplot with frequency-ordered bands", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)

  p <- plot_qsos_by_band(log)
  expect_true(ggplot2::is_ggplot(p))
  expect_equal(levels(p$data$band), c("40M", "20M", "15M", "10M", "6M"))
})

test_that("plot_qsos_by_hour returns a ggplot covering hours 0 to 23", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)

  p <- plot_qsos_by_hour(log)
  expect_true(ggplot2::is_ggplot(p))
  expect_equal(p$data$hour, 0:23)
  expect_equal(sum(p$data$n), 25L)
})

test_that("plot_qso_map returns a ggplot and reports skipped rows", {
  skip_if_not_installed("maps")

  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)

  expect_message(
    p <- plot_qso_map(log, my_grid = "EM10"),
    "Skipped 1 row"
  )
  expect_true(ggplot2::is_ggplot(p))

  expect_no_message(
    p2 <- plot_qso_map(log[!is.na(log$gridsquare), ])
  )
  expect_true(ggplot2::is_ggplot(p2))
})

test_that("plot_distance_snr returns a ggplot with optional regression line", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)
  ft <- log[log$mode %in% c("FT8", "FT4"), ]

  p_trend <- expect_no_warning(plot_distance_snr(log))
  expect_true(ggplot2::is_ggplot(p_trend))
  expect_true(any(vapply(p_trend$layers, function(layer) inherits(layer$geom, "GeomSmooth"), logical(1))))

  p_plain <- plot_distance_snr(log, my_grid = "EM10", trend = FALSE)
  expect_true(ggplot2::is_ggplot(p_plain))
  expect_equal(length(p_plain$layers), 1L)

  p_band <- plot_distance_snr(log, my_grid = "EM10", by_band = TRUE, se = FALSE)
  expect_true(ggplot2::is_ggplot(p_band))

  # Empty gridsquare strings are skipped silently
  log$gridsquare[1] <- ""
  expect_no_warning(plot_distance_snr(log))

  # Missing my_grid and my_gridsquare errors clearly
  log_no_home <- log[, setdiff(names(log), "my_gridsquare")]
  expect_error(plot_distance_snr(log_no_home), "my_grid")
})

test_that("analytical plots return ggplot objects", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)

  expect_true(ggplot2::is_ggplot(plot_snr_by_band(log)))
  expect_true(ggplot2::is_ggplot(plot_band_hour_heatmap(log)))
  expect_true(ggplot2::is_ggplot(plot_cumulative_discoveries(log, my_grid = "EM10")))
  expect_true(ggplot2::is_ggplot(plot_bearing_distance(log, my_grid = "EM10")))
  expect_true(ggplot2::is_ggplot(plot_snr_by_path(log, my_grid = "EM10")))
})
