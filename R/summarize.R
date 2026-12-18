#' Summarize an amateur radio QSO log
#'
#' Computes basic summary statistics for a log data frame returned by
#' [read_adif()].
#'
#' @param log A `data.frame` of QSOs, such as one returned by [read_adif()].
#'
#' @return A named `list` containing:
#' \describe{
#'   \item{`total_qsos`}{Integer count of rows in `log`.}
#'   \item{`unique_calls`}{Integer count of unique non-missing callsigns (`NA` if
#'     `call` is absent).}
#'   \item{`first_qso_date`}{Earliest QSO date as a `Date` (`NA` if unavailable).}
#'   \item{`last_qso_date`}{Latest QSO date as a `Date` (`NA` if unavailable).}
#'   \item{`by_band`}{A `data.frame` with columns `band` and `n`, ordered by
#'     band frequency.}
#'   \item{`by_mode`}{A `data.frame` with columns `mode` and `n`, ordered by
#'     descending count.}
#' }
#'
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- read_adif(path)
#' summarize_log(log)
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

  by_band <- data.frame(band = character(0L), n = integer(0L))
  if ("band" %in% names(log)) {
    bands <- toupper(trimws(as.character(log$band)))
    bands <- bands[!is.na(bands) & nzchar(bands)]
    if (length(bands) > 0L) {
      levels <- .order_bands(bands)
      counts <- as.integer(tabulate(match(bands, levels), nbins = length(levels)))
      by_band <- data.frame(band = levels, n = counts, stringsAsFactors = FALSE)
    }
  }

  by_mode <- data.frame(mode = character(0L), n = integer(0L))
  if ("mode" %in% names(log)) {
    modes <- toupper(trimws(as.character(log$mode)))
    modes <- modes[!is.na(modes) & nzchar(modes)]
    if (length(modes) > 0L) {
      tab <- table(modes)
      ord <- order(-as.integer(tab), names(tab))
      by_mode <- data.frame(
        mode = names(tab)[ord],
        n = as.integer(tab)[ord],
        stringsAsFactors = FALSE
      )
    }
  }

  list(
    total_qsos = total_qsos,
    unique_calls = unique_calls,
    first_qso_date = first_qso_date,
    last_qso_date = last_qso_date,
    by_band = by_band,
    by_mode = by_mode
  )
}
