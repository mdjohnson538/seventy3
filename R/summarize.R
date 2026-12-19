#' Summarize an amateur radio QSO log
#'
#' Computes basic summary statistics for a log data frame returned by
#' [read_adif()].
#'
#' @param log A `data.frame` of QSOs, such as one returned by [read_adif()].
#'
#' @return An object of class `seventy3_summary`: a named list containing:
#' \describe{
#'   \item{`total_qsos`}{Integer count of rows in `log`.}
#'   \item{`unique_calls`}{Integer count of unique non-missing callsigns (`NA` if
#'     `call` is absent).}
#'   \item{`first_qso_date`}{Earliest QSO date as a `Date` (`NA` if unavailable).}
#'   \item{`last_qso_date`}{Latest QSO date as a `Date` (`NA` if unavailable).}
#'   \item{`by_band`}{A tibble with columns `band` and `n`, ordered by
#'     band frequency.}
#'   \item{`by_mode`}{A tibble with columns `mode` and `n`, ordered by
#'     descending count.}
#' }
#'
#' @export
#'
#' @examples
#' summarize_log(sample_log())
summarize_log <- function(log) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }

  total_qsos <- nrow(log)

  unique_calls <- NA_integer_
  if ("call" %in% names(log)) {
    calls <- toupper(trimws(as.character(log$call)))
    calls <- calls[!is.na(calls) & nzchar(calls)]
    unique_calls <- length(unique(calls))
  }

  dates <- as.Date(character(0L))
  if ("qso_datetime" %in% names(log) && inherits(log$qso_datetime, "POSIXt")) {
    dt <- log$qso_datetime[!is.na(log$qso_datetime)]
    if (length(dt) > 0L) {
      dates <- as.Date(dt, tz = "UTC")
    }
  } else if ("qso_date" %in% names(log)) {
    d <- trimws(as.character(log$qso_date))
    ok <- !is.na(d) & grepl("^[0-9]{8}$", d)
    if (any(ok)) {
      dates <- as.Date(d[ok], format = "%Y%m%d")
      dates <- dates[!is.na(dates)]
    }
  }

  first_qso_date <- if (length(dates) > 0L) min(dates) else as.Date(NA)
  last_qso_date <- if (length(dates) > 0L) max(dates) else as.Date(NA)

  by_band <- .as_tidy(data.frame(band = character(0L), n = integer(0L)))
  if ("band" %in% names(log)) {
    bands <- toupper(trimws(as.character(log$band)))
    bands <- bands[!is.na(bands) & nzchar(bands)]
    if (length(bands) > 0L) {
      levels <- .order_bands(bands)
      counts <- as.integer(tabulate(match(bands, levels), nbins = length(levels)))
      by_band <- .as_tidy(data.frame(band = levels, n = counts, stringsAsFactors = FALSE))
    }
  }

  by_mode <- .as_tidy(data.frame(mode = character(0L), n = integer(0L)))
  if ("mode" %in% names(log)) {
    modes <- toupper(trimws(as.character(log$mode)))
    modes <- modes[!is.na(modes) & nzchar(modes)]
    if (length(modes) > 0L) {
      tab <- table(modes)
      ord <- order(-as.integer(tab), names(tab))
      by_mode <- .as_tidy(data.frame(
        mode = names(tab)[ord],
        n = as.integer(tab)[ord],
        stringsAsFactors = FALSE
      ))
    }
  }

  structure(
    list(
      total_qsos = total_qsos,
      unique_calls = unique_calls,
      first_qso_date = first_qso_date,
      last_qso_date = last_qso_date,
      by_band = by_band,
      by_mode = by_mode
    ),
    class = "seventy3_summary"
  )
}

#' @export
print.seventy3_summary <- function(x, ...) {
  cat("seventy3 log summary\n")
  cat(sprintf("QSOs: %s", x$total_qsos))
  if (!is.na(x$unique_calls)) {
    cat(sprintf("   Unique calls: %s", x$unique_calls))
  }
  cat("\n")
  if (!is.na(x$first_qso_date)) {
    cat(sprintf("Dates: %s to %s\n", x$first_qso_date, x$last_qso_date))
  }
  if (nrow(x$by_band) > 0L) {
    cat("\nBands\n")
    print(x$by_band, row.names = FALSE)
  }
  if (nrow(x$by_mode) > 0L) {
    cat("\nModes\n")
    print(x$by_mode, row.names = FALSE)
  }
  invisible(x)
}
