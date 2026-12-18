test_that("read_adif parses the bundled sample file cleanly", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  expect_true(file.exists(path))

  log <- expect_no_warning(read_adif(path))
  expect_s3_class(log, "data.frame")
  expect_equal(nrow(log), 25L)

  # All column names lowercase
  expect_equal(names(log), tolower(names(log)))

  # Header attribute
  hdr <- attr(log, "adif_header")
  expect_type(hdr, "list")
  expect_equal(hdr$adif_ver, "3.1.4")
  expect_equal(hdr$programid, "WSJT-X")
  expect_equal(hdr$programversion, "2.6.1")

  # Lowercase tags & uppercased call, band, mode
  expect_equal(log$call[1], "K1TST")
  expect_equal(log$band[1], "20M")
  expect_equal(log$mode[1], "FT8")

  # APP_WSJTX_* fields retained, NA where absent
  expect_true("app_wsjtx_snr" %in% names(log))
  expect_equal(log$app_wsjtx_snr[1], "-11")
  expect_true(is.na(log$app_wsjtx_snr[2]))
  expect_true("app_wsjtx_de_call" %in% names(log))
  expect_equal(log$app_wsjtx_de_call[2], "W0XMP")

  # Numeric freq in MHz
  expect_type(log$freq, "double")
  expect_equal(log$freq[1], 14.07512)

  # qso_datetime parsing (HHMMSS and HHMM, UTC)
  expect_s3_class(log$qso_datetime, "POSIXct")
  expect_equal(attr(log$qso_datetime, "tzone"), "UTC")
  expect_equal(
    log$qso_datetime[1],
    as.POSIXct("2026-04-10 01:15:30", tz = "UTC")
  )
  expect_equal(
    log$qso_datetime[3],
    as.POSIXct("2026-04-10 04:12:00", tz = "UTC")
  )

  # UTF-8 text and typed tag (<NAME:4:S>)
  expect_equal(log$qth[9], "M\u00fcnchen")
  expect_equal(log$name[11], "Jos\u00e9")

  # Comment containing '<' and a line break
  expect_equal(log$comment[11], "Great sigs! SWR < 1.3\nRunning 100W to dipole")
  expect_equal(log$my_gridsquare[11], "EM10")

  # Missing gridsquare
  expect_true(is.na(log$gridsquare[16]))
  expect_equal(log$call[16], "W5QQQ")
})

test_that("read_adif parses files with no header", {
  tf <- tempfile(fileext = ".adi")
  on.exit(unlink(tf), add = TRUE)
  writeLines(
    "<CALL:5>W0TST <BAND:3>20M <MODE:3>FT8 <QSO_DATE:8>20260101 <TIME_ON:4>1200 <EOR>",
    tf
  )

  log <- expect_no_warning(read_adif(tf))
  expect_equal(nrow(log), 1L)
  expect_equal(log$call, "W0TST")
  expect_equal(attr(log, "adif_header"), list())
})

test_that("read_adif reads values strictly by length when containing '<' or fake tags", {
  tf <- tempfile(fileext = ".adi")
  on.exit(unlink(tf), add = TRUE)
  comment_val <- "a < b and <EOR> is not end <CALL:4>FAKE"
  content <- sprintf(
    "<CALL:5>K1TST <COMMENT:%d>%s <BAND:3>40M <EOR>\n",
    nchar(comment_val), comment_val
  )
  writeBin(charToRaw(content), tf)

  log <- expect_no_warning(read_adif(tf))
  expect_equal(nrow(log), 1L)
  expect_equal(log$call, "K1TST")
  expect_equal(log$comment, comment_val)
  expect_equal(log$band, "40M")
})

test_that("read_adif handles CRLF and CR line endings", {
  for (eol in c("\r\n", "\r")) {
    tf <- tempfile(fileext = ".adi")
    on.exit(unlink(tf), add = TRUE)
    comment_val <- paste0("line1", eol, "line2")
    content <- paste0(
      "Header", eol, "<EOH>", eol,
      sprintf("<CALL:5>K1TST <COMMENT:%d>%s <EOR>", nchar(comment_val), comment_val),
      eol
    )
    writeBin(charToRaw(content), tf)

    log <- expect_no_warning(read_adif(tf))
    expect_equal(nrow(log), 1L)
    expect_equal(log$comment, "line1\nline2")
  }
})

test_that("read_adif errors on missing file and warns on malformed tags", {
  expect_error(read_adif(tempfile(fileext = ".adi")), "File not found")
  expect_error(read_adif(NA_character_), "single non-NA")

  tf <- tempfile(fileext = ".adi")
  on.exit(unlink(tf), add = TRUE)
  writeLines(
    "<BADTAG> <<CALL:5>K1TST <BAND:3>20M <EOR>",
    tf
  )
  warnings <- testthat::capture_warnings(log <- read_adif(tf))
  expect_length(warnings, 2L)
  expect_match(warnings[1], "Malformed ADIF tag")
  expect_match(warnings[2], "Malformed ADIF tag")
  expect_equal(nrow(log), 1L)
  expect_equal(log$call, "K1TST")
  expect_equal(log$band, "20M")
})

test_that("summarize_log returns expected counts and dates", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)
  s <- summarize_log(log)

  expect_equal(s$total_qsos, 25L)
  expect_equal(s$unique_calls, 24L)
  expect_equal(s$first_qso_date, as.Date("2026-04-10"))
  expect_equal(s$last_qso_date, as.Date("2026-04-13"))
  expect_equal(sum(s$by_band$n), 25L)
  expect_equal(sum(s$by_mode$n), 25L)
  expect_equal(s$by_band$band, c("40M", "20M", "15M", "10M", "6M"))
})
