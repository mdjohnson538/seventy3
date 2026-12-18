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
