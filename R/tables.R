#' Summarize path, signal, and timing by band
#'
#' Returns one tidy row per band with QSO counts, unique calls, distance, SNR,
#' and the UTC hour window in which the band was worked.
#'
#' @param log A QSO log. If path columns are missing, [enrich_log()] is used.
#' @param my_grid Optional home Maidenhead locator passed to [enrich_log()].
#'
#' @return A tibble with columns `band`, `n`, `unique_calls`,
#'   `median_distance_km`, `median_snr`, `first_hour_utc`, and `last_hour_utc`.
#'
#' @export
#'
#' @examples
#' summarize_bands(sample_log(), my_grid = "EM10")
summarize_bands <- function(log, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"band" %in% names(log)) {
    stop("`log` must contain a `band` column.", call. = FALSE)
  }

  log <- .ensure_enriched(log, my_grid = my_grid)
  if (!"snr_rcvd" %in% names(log) && "rst_rcvd" %in% names(log)) {
    log$snr_rcvd <- .parse_snr(log$rst_rcvd)
  }
  if (!"hour_utc" %in% names(log) && "qso_datetime" %in% names(log) &&
        inherits(log$qso_datetime, "POSIXt")) {
    log$hour_utc <- as.integer(format(log$qso_datetime, "%H", tz = "UTC"))
  }

  bands <- .as_band_factor(log$band)
  rows <- lapply(levels(bands), function(b) {
    idx <- which(bands == b)
    calls <- if ("call" %in% names(log)) {
      unique(toupper(trimws(as.character(log$call[idx]))))
    } else {
      character(0L)
    }
    calls <- calls[!is.na(calls) & nzchar(calls)]
    dist <- log$distance_km[idx]
    dist <- dist[is.finite(dist)]
    snr <- if ("snr_rcvd" %in% names(log)) log$snr_rcvd[idx] else NA_real_
    snr <- snr[is.finite(snr)]
    hours <- if ("hour_utc" %in% names(log)) log$hour_utc[idx] else NA_integer_
    hours <- hours[is.finite(hours)]
    data.frame(
      band = b,
      n = length(idx),
      unique_calls = length(calls),
      median_distance_km = if (length(dist)) stats::median(dist) else NA_real_,
      median_snr = if (length(snr)) stats::median(snr) else NA_real_,
      first_hour_utc = if (length(hours)) min(hours) else NA_integer_,
      last_hour_utc = if (length(hours)) max(hours) else NA_integer_,
      stringsAsFactors = FALSE
    )
  })

  if (length(rows) == 0L) {
    return(.as_tidy(data.frame(
      band = character(0L), n = integer(0L), unique_calls = integer(0L),
      median_distance_km = numeric(0L), median_snr = numeric(0L),
      first_hour_utc = integer(0L), last_hour_utc = integer(0L)
    )))
  }
  .as_tidy(do.call(rbind, rows))
}

#' Return the farthest contacts in a log
#'
#' Ranks QSOs by great-circle distance from the home grid. Useful as a compact
#' DX table after [enrich_log()].
#'
#' @param log A QSO log. If path columns are missing, [enrich_log()] is used.
#' @param n Number of rows to return.
#' @param my_grid Optional home Maidenhead locator passed to [enrich_log()].
#'
#' @return A tibble with the farthest QSOs, including `call`, `band`, `mode`,
#'   `gridsquare`, `distance_km`, `bearing_deg`, and `snr_rcvd` when available.
#'
#' @export
#'
#' @examples
#' farthest_qsos(sample_log(), n = 5, my_grid = "EM10")
farthest_qsos <- function(log, n = 10L, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  n <- as.integer(n[1L])
  if (is.na(n) || n < 1L) {
    stop("`n` must be a positive integer.", call. = FALSE)
  }

  log <- .ensure_enriched(log, my_grid = my_grid)
  if (!"snr_rcvd" %in% names(log) && "rst_rcvd" %in% names(log)) {
    log$snr_rcvd <- .parse_snr(log$rst_rcvd)
  }

  keep <- is.finite(log$distance_km)
  log <- log[keep, , drop = FALSE]
  if (nrow(log) == 0L) {
    return(.as_tidy(log[0, , drop = FALSE]))
  }

  ord <- order(log$distance_km, decreasing = TRUE, na.last = TRUE)
  log <- log[ord, , drop = FALSE]
  log <- log[seq_len(min(n, nrow(log))), , drop = FALSE]

  wanted <- c(
    "qso_datetime", "call", "band", "mode", "gridsquare", "grid4",
    "distance_km", "bearing_deg", "snr_rcvd", "path_class", "range_class"
  )
  .as_tidy(log[, intersect(wanted, names(log)), drop = FALSE])
}
