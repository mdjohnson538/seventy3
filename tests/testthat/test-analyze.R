test_that("read_adif returns a tidy tibble that works in a pipeline", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)

  expect_s3_class(log, "tbl_df")
  expect_equal(nrow(log), 25L)
  expect_false(is.null(attr(log, "adif_header")))

  skip_if_not_installed("dplyr")
  band_counts <- dplyr::count(log, band, name = "n")
  expect_s3_class(band_counts, "tbl_df")
  expect_equal(sum(band_counts$n), 25L)
})

test_that("enrich_log adds analysis columns and preserves header", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)
  enriched <- enrich_log(log, my_grid = "EM10")

  expect_s3_class(enriched, "tbl_df")
  expect_equal(nrow(enriched), 25L)
  expect_true(all(c(
    "lat", "lon", "distance_km", "bearing_deg", "hour_utc", "qso_date",
    "grid4", "snr_rcvd", "snr_sent", "new_call", "new_grid",
    "sun_elev_home", "sun_elev_mid", "grayline", "path_class", "range_class"
  ) %in% names(enriched)))
  expect_true(is.na(enriched$path_class[16]))
  expect_true(is.na(enriched$range_class[16]))
  expect_true(all(as.character(enriched$range_class[!is.na(enriched$range_class)]) %in%
                    c("local", "regional", "dx")))
  expect_equal(attr(enriched, "adif_header")$programid, "WSJT-X")

  # Sample record 16 is missing a grid
  expect_true(is.na(enriched$distance_km[16]))
  expect_true(is.na(enriched$grid4[16]))

  # Phone/CW RST values are not treated as SNR
  expect_true(is.na(enriched$snr_rcvd[3]))
  expect_equal(enriched$snr_rcvd[1], -11)

  # First QSO is a new call; the later K1TST QSO is a repeat
  expect_true(enriched$new_call[1])
  expect_false(enriched$new_call[25])
})

test_that("fit_path_model and analyze_log return tidy summaries", {
  path <- system.file("extdata", "sample.adi", package = "seventy3")
  log <- read_adif(path)

  fit <- fit_path_model(log, my_grid = "EM10")
  expect_s3_class(fit, "tbl_df")
  expect_equal(fit$band[1], "ALL")
  expect_true(fit$n[1] >= 3L)
  expect_true(is.finite(fit$slope_db_per_1000km[1]))

  analysis <- analyze_log(log, my_grid = "EM10")
  expect_s3_class(analysis, "seventy3_analysis")
  expect_equal(analysis$overview$total_qsos, 25L)
  expect_s3_class(analysis$coverage, "tbl_df")
  expect_s3_class(analysis$path_model, "tbl_df")
  expect_s3_class(analysis$log, "tbl_df")
  expect_s3_class(analysis$bands, "tbl_df")
  expect_s3_class(analysis$farthest, "tbl_df")
  expect_output(print(analysis), "seventy3 log analysis")
  expect_output(print(analysis), "Takeaways")
  expect_true(length(analysis$takeaways) >= 3L)
  expect_output(print(analysis), "Farthest QSOs")
})

test_that("sample_log, summarize_bands, and farthest_qsos return tidy tables", {
  log <- sample_log()
  expect_equal(nrow(log), 25L)

  bands <- summarize_bands(log, my_grid = "EM10")
  expect_s3_class(bands, "tbl_df")
  expect_equal(sum(bands$n), 25L)
  expect_equal(bands$band, c("40M", "20M", "15M", "10M", "6M"))

  dx <- farthest_qsos(log, n = 5, my_grid = "EM10")
  expect_s3_class(dx, "tbl_df")
  expect_equal(nrow(dx), 5L)
  expect_true(all(diff(dx$distance_km) <= 0))
  expect_error(farthest_qsos(log, n = 0), "positive integer")
})

test_that("summarize_log prints a readable summary", {
  s <- summarize_log(sample_log())
  expect_s3_class(s, "seventy3_summary")
  expect_output(print(s), "seventy3 log summary")
})
