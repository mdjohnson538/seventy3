test_that("RST reports are not parsed as SNR", {
  expect_true(is.na(seventy3:::.parse_snr("49")))
  expect_true(is.na(seventy3:::.parse_snr("59")))
  expect_true(is.na(seventy3:::.parse_snr("599")))
  expect_equal(seventy3:::.parse_snr("-11"), -11)
  expect_equal(seventy3:::.parse_snr("+04"), 4)
  expect_equal(seventy3:::.parse_rst_strength("59"), 9)
  expect_equal(seventy3:::.parse_rst_strength("579"), 7)
})

test_that("write_dashboard creates a self-contained HTML file", {
  out <- tempfile(fileext = ".html")
  path <- write_dashboard(
    sample_log(),
    file = out,
    my_grid = "EM10",
    space_weather = sample_space_weather(),
    open = FALSE
  )

  expect_true(file.exists(path))
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(html, "Logbook dashboard")
  expect_match(html, "Shack insights")
  expect_match(html, "Band capabilities")
  expect_match(html, "data:image/png;base64,")
  expect_match(html, "25")
})

test_that("write_dashboard accepts an ADIF path and works for RST logs", {
  src <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(src)
  log$mode <- "SSB"
  log$rst_rcvd <- "57"
  log$rst_sent <- "58"

  out <- tempfile(fileext = ".html")
  write_dashboard(
    log,
    file = out,
    my_grid = "EM10",
    space_weather = sample_space_weather(),
    open = FALSE
  )
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "RST strength")
  expect_false(grepl("Received SNR changes", html, fixed = TRUE))
})

test_that("single-band dashboards omit the activity-by-band chart", {
  log <- sample_log()
  log <- log[toupper(log$band) == "20M", ]
  out <- tempfile(fileext = ".html")
  write_dashboard(
    log,
    file = out,
    my_grid = "EM10",
    space_weather = sample_space_weather(),
    open = FALSE
  )
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Activity by band", html, fixed = TRUE))
  expect_match(html, "Band openings by UTC hour")
})
