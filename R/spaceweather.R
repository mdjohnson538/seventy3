.sw_cache_dir <- function() {
  path <- file.path(tempdir(), "seventy3-spaceweather")
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE)
  }
  path
}

.empty_space_weather <- function() {
  .as_tidy(data.frame(
    datetime = as.POSIXct(character(0L), tz = "UTC"),
    date = as.Date(character(0L)),
    kp = numeric(0L),
    sfi = numeric(0L)
  ))
}

.download_cached <- function(url, dest_name, cache = TRUE) {
  dest <- file.path(.sw_cache_dir(), dest_name)
  if (isTRUE(cache) && file.exists(dest) && file.info(dest)$size > 0) {
    return(dest)
  }
  tmp <- tempfile(tmpdir = .sw_cache_dir())
  old_timeout <- getOption("timeout")
  if (is.null(old_timeout) || old_timeout < 30) {
    options(timeout = 30)
    on.exit(options(timeout = old_timeout), add = TRUE)
  }
  status <- tryCatch(
    utils::download.file(url, tmp, quiet = TRUE, mode = "wb"),
    error = function(e) e
  )
  if (inherits(status, "error") || !file.exists(tmp) || isTRUE(file.info(tmp)$size == 0)) {
    warning(
      sprintf("Could not download space-weather data from %s", url),
      call. = FALSE
    )
    if (file.exists(tmp)) {
      unlink(tmp)
    }
    return(NULL)
  }
  file.rename(tmp, dest)
  dest
}

.read_sfi_table <- function(cache = TRUE) {
  path <- .download_cached(
    "https://www.spaceweather.gc.ca/solar_flux_data/daily_flux_values/fluxtable.txt",
    "fluxtable.txt",
    cache = cache
  )
  if (is.null(path)) {
    return(NULL)
  }
  raw <- tryCatch(
    utils::read.table(path, skip = 2, header = FALSE, stringsAsFactors = FALSE),
    error = function(e) e
  )
  if (inherits(raw, "error") || ncol(raw) < 7L) {
    warning("Could not parse solar-flux data from Natural Resources Canada.", call. = FALSE)
    return(NULL)
  }
  names(raw) <- c(
    "fluxdate", "fluxtime", "fluxjulian", "fluxcarrington",
    "fluxobsflux", "fluxadjflux", "fluxursi"
  )
  raw$date <- as.Date(as.character(raw$fluxdate), format = "%Y%m%d")
  raw$sfi <- as.numeric(raw$fluxobsflux)
  raw <- raw[!is.na(raw$date) & is.finite(raw$sfi), ]

  # Prefer the standard 20:00 UTC Penticton observation, otherwise last of day.
  noon <- raw[raw$fluxtime == 200000, c("date", "sfi")]
  missing_dates <- setdiff(unique(raw$date), noon$date)
  if (length(missing_dates) > 0L) {
    fallback <- do.call(rbind, lapply(missing_dates, function(d) {
      day <- raw[raw$date == d, ]
      day <- day[order(day$fluxtime), ]
      data.frame(date = d, sfi = day$sfi[nrow(day)])
    }))
    noon <- rbind(noon, fallback)
  }
  noon <- noon[order(noon$date), ]
  rownames(noon) <- NULL
  noon
}

.read_kp_table <- function(start, end, cache = TRUE) {
  start_txt <- format(as.POSIXct(start, tz = "UTC"), "%Y-%m-%dT00:00:00Z")
  end_txt <- format(as.POSIXct(end, tz = "UTC") + 86400, "%Y-%m-%dT00:00:00Z")
  url <- sprintf(
    "https://kp.gfz.de/app/json/?start=%s&end=%s&index=Kp",
    start_txt, end_txt
  )
  dest_name <- sprintf("kp_%s_%s.json", format(as.Date(start), "%Y%m%d"), format(as.Date(end), "%Y%m%d"))
  path <- .download_cached(url, dest_name, cache = cache)
  if (is.null(path)) {
    return(NULL)
  }
  parsed <- tryCatch(jsonlite::fromJSON(path), error = function(e) e)
  if (inherits(parsed, "error") || is.null(parsed$datetime) || is.null(parsed$Kp)) {
    warning("Could not parse planetary K-index data from GFZ Potsdam.", call. = FALSE)
    return(NULL)
  }
  data.frame(
    datetime = as.POSIXct(parsed$datetime, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    kp = as.numeric(parsed$Kp),
    stringsAsFactors = FALSE
  )
}

#' Read public space-weather indices for a date range
#'
#' Downloads daily 10.7 cm solar flux from Natural Resources Canada
#' (<https://www.spaceweather.gc.ca/>) and 3-hour planetary K-index (Kp) from
#' GFZ Potsdam (<https://kp.gfz.de/>), then returns a tidy 3-hour tibble. No
#' API key is required. Results are cached in the session temporary directory.
#' If a download or parse fails, the function warns and returns an empty tibble.
#'
#' @param start,end Start and end dates. `Date`, `POSIXt`, or `YYYY-MM-DD`
#'   character values are accepted.
#' @param cache Logical; if `TRUE` (default), reuse downloads from the current
#'   R session.
#'
#' @return A tibble with columns `datetime` (UTC), `date`, `kp`, and `sfi`.
#'   If the public sources cannot be reached, an empty tibble with those
#'   columns is returned.
#'
#' @export
#'
#' @examples
#' # Live downloads are skipped in examples; use the bundled sample instead.
#' sample_space_weather()
#' \donttest{
#' if (interactive()) {
#'   read_space_weather("2026-04-10", "2026-04-13")
#' }
#' }
read_space_weather <- function(start, end, cache = TRUE) {
  start <- as.Date(start)
  end <- as.Date(end)
  if (is.na(start) || is.na(end) || end < start) {
    stop("`start` and `end` must be valid dates with `end` >= `start`.", call. = FALSE)
  }

  sfi <- .read_sfi_table(cache = cache)
  kp <- .read_kp_table(start, end, cache = cache)
  if (is.null(sfi) || is.null(kp) || nrow(kp) == 0L) {
    warning(
      "Space-weather download failed; returning an empty table.",
      call. = FALSE
    )
    return(.empty_space_weather())
  }
  kp$date <- as.Date(kp$datetime, tz = "UTC")
  kp <- kp[kp$date >= start & kp$date <= end, ]
  out <- merge(kp, sfi, by = "date", all.x = TRUE)
  out <- out[order(out$datetime), c("datetime", "date", "kp", "sfi")]
  rownames(out) <- NULL
  .as_tidy(out)
}

#' Load the bundled sample space-weather table
#'
#' Returns the offline 3-hour Kp and daily solar-flux table that covers the
#' bundled `sample.adi` log. Useful for examples, tests, and vignette-style
#' workflows without a network connection.
#'
#' @return A tibble with columns `datetime`, `date`, `kp`, and `sfi`.
#'
#' @export
#'
#' @examples
#' sample_space_weather()
sample_space_weather <- function() {
  path <- system.file("extdata", "space_weather_sample.csv", package = "seventy3")
  if (!nzchar(path) || !file.exists(path)) {
    stop("Bundled sample space-weather file is missing.", call. = FALSE)
  }
  sw <- utils::read.csv(path, stringsAsFactors = FALSE)
  sw$datetime <- .parse_sw_datetime(sw$datetime)
  sw$date <- as.Date(sw$date)
  .as_tidy(sw)
}

.parse_sw_datetime <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(x, tz = "UTC"))
  }
  x <- as.character(x)
  out <- as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  miss <- is.na(out)
  if (any(miss)) {
    out[miss] <- as.POSIXct(x[miss], format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  }
  out
}

.as_space_weather <- function(space_weather) {
  if (!is.data.frame(space_weather)) {
    stop("`space_weather` must be a data.frame.", call. = FALSE)
  }
  needed <- c("datetime", "kp", "sfi")
  if (!all(needed %in% names(space_weather))) {
    stop("`space_weather` must contain columns datetime, kp, and sfi.", call. = FALSE)
  }
  sw <- space_weather
  sw$datetime <- .parse_sw_datetime(sw$datetime)
  sw <- sw[order(sw$datetime), ]
  sw
}

.kp_bin <- function(datetime) {
  dt <- as.POSIXct(datetime, tz = "UTC")
  hour <- as.integer(format(dt, "%H", tz = "UTC"))
  bin_hour <- (hour %/% 3L) * 3L
  as.POSIXct(
    paste(format(dt, "%Y-%m-%d", tz = "UTC"), sprintf("%02d:00:00", bin_hour)),
    tz = "UTC"
  )
}

#' Join space-weather indices onto a QSO log
#'
#' Adds daily solar flux (`sfi`) and the matching 3-hour planetary K index
#' (`kp`) to each QSO. If `space_weather` is `NULL`, [read_space_weather()] is
#' called for the log's date range.
#'
#' @param log A QSO log with `qso_datetime`.
#' @param space_weather Optional space-weather tibble such as one returned by
#'   [read_space_weather()] or [sample_space_weather()].
#' @param cache Passed to [read_space_weather()] when `space_weather` is `NULL`.
#'
#' @return The input log as a tibble with `sfi` and `kp` columns added. If a
#'   live download fails, those columns are filled with `NA` and a warning is
#'   issued.
#'
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- read_adif(path)
#' join_space_weather(log, space_weather = sample_space_weather())
join_space_weather <- function(log, space_weather = NULL, cache = TRUE) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"qso_datetime" %in% names(log) || !inherits(log$qso_datetime, "POSIXt")) {
    stop("`log` must contain a POSIXt `qso_datetime` column.", call. = FALSE)
  }

  if (is.null(space_weather)) {
    dates <- as.Date(log$qso_datetime, tz = "UTC")
    dates <- dates[!is.na(dates)]
    if (length(dates) == 0L) {
      stop("`log` has no usable `qso_datetime` values.", call. = FALSE)
    }
    space_weather <- suppressWarnings(
      read_space_weather(min(dates), max(dates), cache = cache)
    )
    if (nrow(space_weather) == 0L) {
      warning(
        "Space-weather download failed; `sfi` and `kp` were set to NA.",
        call. = FALSE
      )
      log$kp <- NA_real_
      log$sfi <- NA_real_
      hdr <- attr(log, "adif_header")
      log <- .as_tidy(log)
      if (!is.null(hdr)) {
        attr(log, "adif_header") <- hdr
      }
      return(log)
    }
  }

  sw <- .as_space_weather(space_weather)
  bins <- .kp_bin(log$qso_datetime)
  idx <- match(bins, sw$datetime)
  log$kp <- sw$kp[idx]
  log$sfi <- sw$sfi[idx]

  hdr <- attr(log, "adif_header")
  log <- .as_tidy(log)
  if (!is.null(hdr)) {
    attr(log, "adif_header") <- hdr
  }
  log
}
