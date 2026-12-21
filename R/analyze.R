#' Enrich a QSO log with analysis-ready features
#'
#' Adds geographic, temporal, signal, and novelty columns so a parsed log can be
#' used directly in exploratory analysis and modeling.
#'
#' @param log A `data.frame` containing `gridsquare`, such as one returned by
#'   [read_adif()].
#' @param my_grid Optional home Maidenhead locator. When `NULL`, uses
#'   `log$my_gridsquare`.
#'
#' @return The input log as a tibble with these columns added when they can be
#'   derived:
#' \describe{
#'   \item{`lat`, `lon`}{Contact grid-square center.}
#'   \item{`distance_km`, `bearing_deg`}{Great-circle path from the home grid.}
#'   \item{`hour_utc`}{UTC hour of `qso_datetime`.}
#'   \item{`grid4`}{4-character Maidenhead square.}
#'   \item{`snr_rcvd`, `snr_sent`}{Numeric SNR in dB parsed from `rst_rcvd` /
#'     `rst_sent`. Phone/CW RST codes such as `59` become `NA`.}
#'   \item{`new_call`, `new_grid`}{`TRUE` on the first chronological QSO with
#'     that callsign or 4-character grid.}
#'   \item{`sun_elev_home`, `sun_elev_dx`, `sun_elev_mid`}{Solar elevation in
#'     degrees at the home grid, contact grid, and path midpoint.}
#'   \item{`grayline`}{`TRUE` when the path-midpoint sun elevation is between
#'     -6 and 6 degrees.}
#'   \item{`path_class`}{`"grayline"`, `"daylight"`, `"darkness"`, or `"mixed"`.
#'     Gray-line takes priority; mixed means one end of the path is sunlit and
#'     the other is dark.}
#'   \item{`range_class`}{`"local"` (< 500 km), `"regional"` (500-2000 km), or
#'     `"dx"` (>= 2000 km).}
#'   \item{`qso_date`}{UTC calendar date of the QSO.}
#' }
#' Empty grid squares are treated as missing and do not warn.
#'
#' @export
#'
#' @examples
#' log <- enrich_log(sample_log(), my_grid = "EM10")
#' head(log[, c("call", "band", "distance_km", "path_class", "snr_rcvd", "new_call")])
enrich_log <- function(log, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"gridsquare" %in% names(log)) {
    stop("`log` must contain a `gridsquare` column.", call. = FALSE)
  }

  origin <- .home_grids(log, my_grid)
  dest <- as.character(log$gridsquare)
  origin[.is_missing_text(origin)] <- NA_character_
  dest[.is_missing_text(dest)] <- NA_character_

  coords <- grid_to_latlon(dest)
  path <- qso_distance(origin, dest)

  log$lat <- coords$lat
  log$lon <- coords$lon
  log$distance_km <- path$distance_km
  log$bearing_deg <- path$bearing_deg

  g <- toupper(trimws(dest))
  log$grid4 <- ifelse(!is.na(g) & nchar(g) >= 4L, substr(g, 1L, 4L), NA_character_)

  if ("qso_datetime" %in% names(log) && inherits(log$qso_datetime, "POSIXt")) {
    log$hour_utc <- as.integer(format(log$qso_datetime, "%H", tz = "UTC"))
    log$qso_date <- as.Date(log$qso_datetime, tz = "UTC")
  }

  if ("rst_rcvd" %in% names(log) && !"snr_rcvd" %in% names(log)) {
    log$snr_rcvd <- .parse_snr(log$rst_rcvd)
  }
  if ("rst_sent" %in% names(log) && !"snr_sent" %in% names(log)) {
    log$snr_sent <- .parse_snr(log$rst_sent)
  }

  home <- grid_to_latlon(origin)
  mid <- .gc_midpoint(home$lat, home$lon, coords$lat, coords$lon)
  if ("qso_datetime" %in% names(log) && inherits(log$qso_datetime, "POSIXt")) {
    log$sun_elev_home <- .solar_elevation(home$lat, home$lon, log$qso_datetime)
    log$sun_elev_dx <- .solar_elevation(coords$lat, coords$lon, log$qso_datetime)
    log$sun_elev_mid <- .solar_elevation(mid$lat, mid$lon, log$qso_datetime)
    log$grayline <- ifelse(
      is.finite(log$sun_elev_mid),
      log$sun_elev_mid >= -6 & log$sun_elev_mid <= 6,
      NA
    )
    log$path_class <- .classify_path(
      log$sun_elev_home, log$sun_elev_dx, log$sun_elev_mid
    )
  }

  log$range_class <- .classify_range(log$distance_km)

  n <- nrow(log)
  log$new_call <- rep(NA, n)
  log$new_grid <- rep(NA, n)

  if (n > 0L) {
    if ("qso_datetime" %in% names(log) && inherits(log$qso_datetime, "POSIXt")) {
      ord <- order(log$qso_datetime, seq_len(n), na.last = TRUE)
    } else {
      ord <- seq_len(n)
    }

    if ("call" %in% names(log)) {
      calls <- toupper(trimws(as.character(log$call)))
      calls[.is_missing_text(calls)] <- NA_character_
      seen <- character(0L)
      for (i in ord) {
        if (!is.na(calls[i])) {
          log$new_call[i] <- !(calls[i] %in% seen)
          seen <- c(seen, calls[i])
        }
      }
    }

    seen_grid <- character(0L)
    for (i in ord) {
      if (!is.na(log$grid4[i])) {
        log$new_grid[i] <- !(log$grid4[i] %in% seen_grid)
        seen_grid <- c(seen_grid, log$grid4[i])
      }
    }
  }

  hdr <- attr(log, "adif_header")
  log <- .as_tidy(log)
  if (!is.null(hdr)) {
    attr(log, "adif_header") <- hdr
  }
  log
}

#' Fit a path-loss style model of SNR versus distance
#'
#' Fits ordinary least-squares models of received SNR on great-circle distance.
#' This is a descriptive association for a single station log, not a calibrated
#' propagation prediction.
#'
#' @param log A QSO `data.frame`. If distance columns are absent, [enrich_log()]
#'   is called first.
#' @param my_grid Optional home Maidenhead locator passed to [enrich_log()].
#' @param snr_col SNR column to model. Defaults to `"snr_rcvd"`, falling back to
#'   parsing `rst_rcvd`.
#' @param by_band Logical; if `TRUE` (default) and `band` is present, also fit
#'   one model per band.
#'
#' @return A tibble with columns `band`, `n`, `intercept_db`,
#'   `slope_db_per_1000km`, `r_squared`, `adj_r_squared`, `p_value`, and
#'   `correlation`. The first row is the overall fit (`band = "ALL"`). Bands
#'   with fewer than 3 complete observations return `NA` coefficients.
#'
#' @export
#'
#' @examples
#' fit_path_model(sample_log(), my_grid = "EM10")
fit_path_model <- function(log, my_grid = NULL, snr_col = "snr_rcvd",
                           by_band = TRUE) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }

  log <- .ensure_enriched(log, my_grid = my_grid)
  snr <- .snr_values(log, snr_col)
  dist <- log$distance_km

  fit_one <- function(band_label, idx) {
    d <- dist[idx]
    y <- snr[idx]
    ok <- is.finite(d) & is.finite(y)
    n <- sum(ok)
    empty <- data.frame(
      band = band_label,
      n = n,
      intercept_db = NA_real_,
      slope_db_per_1000km = NA_real_,
      r_squared = NA_real_,
      adj_r_squared = NA_real_,
      p_value = NA_real_,
      correlation = NA_real_,
      stringsAsFactors = FALSE
    )
    if (n < 3L) {
      return(empty)
    }
    fit <- stats::lm(y[ok] ~ d[ok])
    sm <- summary(fit)
    data.frame(
      band = band_label,
      n = n,
      intercept_db = unname(stats::coef(fit)[1]),
      slope_db_per_1000km = unname(stats::coef(fit)[2]) * 1000,
      r_squared = sm$r.squared,
      adj_r_squared = sm$adj.r.squared,
      p_value = sm$coefficients[2, 4],
      correlation = unname(stats::cor(d[ok], y[ok])),
      stringsAsFactors = FALSE
    )
  }

  rows <- list(fit_one("ALL", seq_len(nrow(log))))

  if (isTRUE(by_band) && "band" %in% names(log)) {
    bands <- .as_band_factor(log$band)
    for (b in levels(bands)) {
      rows[[length(rows) + 1L]] <- fit_one(b, which(bands == b))
    }
  }

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  .as_tidy(out)
}

#' Analyze an amateur radio log from a data-science perspective
#'
#' Builds an analysis-ready view of a log: coverage, novelty, path-length
#' distribution, SNR summaries, and an SNR-versus-distance model.
#'
#' @param log A `data.frame` of QSOs, such as one returned by [read_adif()].
#' @param my_grid Optional home Maidenhead locator. When `NULL`, uses
#'   `log$my_gridsquare`.
#'
#' @return An object of class `seventy3_analysis`: a named list with
#'   `overview` (from [summarize_log()]), `coverage`, `distance_km`,
#'   `takeaways`, `bands`, `farthest`, `path_class`, `snr_by_band`,
#'   `path_model`, optional condition summaries, and the enriched `log`.
#'
#' @export
#'
#' @examples
#' analyze_log(sample_log(), my_grid = "EM10")
analyze_log <- function(log, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }

  enriched <- enrich_log(log, my_grid = my_grid)
  overview <- summarize_log(log)

  n_grid <- sum(!is.na(enriched$grid4))
  unique_grids <- length(unique(enriched$grid4[!is.na(enriched$grid4)]))
  n_new_calls <- sum(enriched$new_call %in% TRUE)
  n_repeat <- sum(enriched$new_call %in% FALSE)
  n_new_grids <- sum(enriched$new_grid %in% TRUE)

  coverage <- .as_tidy(data.frame(
    metric = c(
      "qsos_with_grid",
      "unique_grids",
      "new_calls",
      "repeat_qsos",
      "new_grids"
    ),
    value = c(n_grid, unique_grids, n_new_calls, n_repeat, n_new_grids),
    stringsAsFactors = FALSE
  ))

  dist <- enriched$distance_km[is.finite(enriched$distance_km)]
  if (length(dist) > 0L) {
    qs <- stats::quantile(dist, probs = c(0, 0.25, 0.5, 0.75, 0.9, 1), names = FALSE)
    distance_km <- .as_tidy(data.frame(
      min = qs[1],
      q25 = qs[2],
      median = qs[3],
      mean = mean(dist),
      q75 = qs[4],
      p90 = qs[5],
      max = qs[6],
      n = length(dist),
      stringsAsFactors = FALSE
    ))
  } else {
    distance_km <- .as_tidy(data.frame(
      min = NA_real_, q25 = NA_real_, median = NA_real_, mean = NA_real_,
      q75 = NA_real_, p90 = NA_real_, max = NA_real_, n = 0L
    ))
  }

  snr_by_band <- .as_tidy(data.frame(
    band = character(0L), n = integer(0L), median = numeric(0L),
    mean = numeric(0L), sd = numeric(0L), min = numeric(0L), max = numeric(0L)
  ))
  if ("snr_rcvd" %in% names(enriched) && "band" %in% names(enriched)) {
    bands <- .as_band_factor(enriched$band)
    rows <- lapply(levels(bands), function(b) {
      y <- enriched$snr_rcvd[bands == b & is.finite(enriched$snr_rcvd)]
      data.frame(
        band = b,
        n = length(y),
        median = if (length(y)) stats::median(y) else NA_real_,
        mean = if (length(y)) mean(y) else NA_real_,
        sd = if (length(y) > 1L) stats::sd(y) else NA_real_,
        min = if (length(y)) min(y) else NA_real_,
        max = if (length(y)) max(y) else NA_real_,
        stringsAsFactors = FALSE
      )
    })
    if (length(rows) > 0L) {
      snr_by_band <- .as_tidy(do.call(rbind, rows))
    }
  }

  path_class <- .as_tidy(data.frame(
    path_class = character(0L), n = integer(0L), stringsAsFactors = FALSE
  ))
  if ("path_class" %in% names(enriched)) {
    tab <- table(enriched$path_class, useNA = "no")
    tab <- tab[tab > 0L]
    if (length(tab) > 0L) {
      path_class <- .as_tidy(data.frame(
        path_class = names(tab),
        n = as.integer(tab),
        stringsAsFactors = FALSE
      ))
    }
  }

  conditions <- NULL
  propagation_model <- NULL
  if (all(c("sfi", "kp") %in% names(log))) {
    enriched$sfi <- log$sfi
    enriched$kp <- log$kp
    conditions <- .condition_summary(enriched)
    propagation_model <- tryCatch(
      fit_propagation_model(enriched),
      error = function(e) NULL
    )
  }

  out <- list(
    overview = overview,
    coverage = coverage,
    distance_km = distance_km,
    bands = summarize_bands(enriched),
    farthest = farthest_qsos(enriched, n = 5L),
    path_class = path_class,
    snr_by_band = snr_by_band,
    path_model = fit_path_model(enriched, by_band = TRUE),
    conditions = conditions,
    propagation_model = propagation_model,
    log = enriched
  )
  out$takeaways <- .analysis_takeaways(out)
  structure(out, class = "seventy3_analysis")
}

.analysis_takeaways <- function(x) {
  lines <- character(0L)
  ov <- x$overview
  lines <- c(
    lines,
    sprintf(
      "%s QSOs, %s unique calls%s.",
      .fmt_int(ov$total_qsos),
      if (is.na(ov$unique_calls)) "unknown" else .fmt_int(ov$unique_calls),
      if (!is.na(ov$first_qso_date)) {
        sprintf(" from %s to %s", ov$first_qso_date, ov$last_qso_date)
      } else {
        ""
      }
    )
  )

  if (!is.null(x$bands) && nrow(x$bands) > 0L) {
    top <- x$bands[which.max(x$bands$n), ]
    lines <- c(
      lines,
      sprintf(
        "Most worked band: %s with %s QSOs.",
        top$band,
        .fmt_int(top$n)
      )
    )
  }

  if (is.finite(x$distance_km$median[1])) {
    far <- if (!is.null(x$farthest) && nrow(x$farthest) > 0L) x$farthest[1, ] else NULL
    far_txt <- if (!is.null(far)) {
      sprintf(
        "; farthest %s km%s",
        .fmt_int(far$distance_km),
        if ("call" %in% names(far) && !is.na(far$call)) sprintf(" (%s)", far$call) else ""
      )
    } else {
      ""
    }
    lines <- c(
      lines,
      sprintf(
        "Median path: %s km%s.",
        .fmt_int(x$distance_km$median[1]),
        far_txt
      )
    )
  }

  missing_grid <- x$overview$total_qsos - x$coverage$value[x$coverage$metric == "qsos_with_grid"]
  if (length(missing_grid) == 1L && missing_grid > 0L) {
    lines <- c(
      lines,
      sprintf(
        "%s QSO%s %s no grid square.",
        .fmt_int(missing_grid),
        if (missing_grid == 1L) "" else "s",
        if (missing_grid == 1L) "has" else "have"
      )
    )
  }

  fit <- x$path_model
  if (!is.null(fit) && nrow(fit) > 0L && is.finite(fit$slope_db_per_1000km[1])) {
    lines <- c(
      lines,
      sprintf(
        "Received SNR changes %.2f dB per 1,000 km (R\u00b2 = %.3f, n = %s).",
        fit$slope_db_per_1000km[1],
        fit$r_squared[1],
        .fmt_int(fit$n[1])
      )
    )
  }

  if (!is.null(x$path_class) && nrow(x$path_class) > 0L) {
    gray <- x$path_class$n[x$path_class$path_class == "grayline"]
    if (length(gray) == 1L) {
      lines <- c(
        lines,
        sprintf("%s gray-line QSO%s.", .fmt_int(gray), if (gray == 1L) "" else "s")
      )
    }
  }

  if (!is.null(x$conditions)) {
    cond <- x$conditions
    if (is.finite(cond$min_sfi[1]) && is.finite(cond$max_sfi[1])) {
      lines <- c(
        lines,
        sprintf(
          "Solar flux ranged from %.0f to %.0f; Kp ranged from %.1f to %.1f.",
          cond$min_sfi[1],
          cond$max_sfi[1],
          cond$min_kp[1],
          cond$max_kp[1]
        )
      )
    }
  }

  lines
}

.safe_cor <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3L) {
    return(NA_real_)
  }
  unname(stats::cor(x[ok], y[ok]))
}

.condition_summary <- function(log) {
  snr <- if ("snr_rcvd" %in% names(log)) log$snr_rcvd else .parse_snr(log$rst_rcvd)
  .as_tidy(data.frame(
    n = nrow(log),
    median_sfi = stats::median(log$sfi, na.rm = TRUE),
    min_sfi = if (any(is.finite(log$sfi))) min(log$sfi, na.rm = TRUE) else NA_real_,
    max_sfi = if (any(is.finite(log$sfi))) max(log$sfi, na.rm = TRUE) else NA_real_,
    median_kp = stats::median(log$kp, na.rm = TRUE),
    min_kp = if (any(is.finite(log$kp))) min(log$kp, na.rm = TRUE) else NA_real_,
    max_kp = if (any(is.finite(log$kp))) max(log$kp, na.rm = TRUE) else NA_real_,
    quiet_qsos = sum(log$kp < 4, na.rm = TRUE),
    unsettled_qsos = sum(log$kp >= 4, na.rm = TRUE),
    cor_snr_sfi = .safe_cor(snr, log$sfi),
    cor_snr_kp = .safe_cor(snr, log$kp),
    grayline_qsos = if ("grayline" %in% names(log)) sum(log$grayline %in% TRUE) else NA_integer_
  ))
}

#' Fit an HF propagation model of SNR
#'
#' Fits `snr ~ distance_km + band + hour_utc + sfi + kp`. This is a descriptive
#' model for one station log, not an operational propagation forecast.
#'
#' @param log A QSO log. If needed, [enrich_log()] is called first. `sfi` and
#'   `kp` must already be present; use [join_space_weather()] first.
#' @param my_grid Optional home Maidenhead locator passed to [enrich_log()].
#'
#' @return A tibble of model coefficients with columns `term`, `estimate`,
#'   `std_error`, `statistic`, and `p_value`, plus attributes `r_squared`,
#'   `adj_r_squared`, and `n`.
#'
#' @export
#'
#' @examples
#' log <- enrich_log(sample_log(), my_grid = "EM10")
#' log <- join_space_weather(log, space_weather = sample_space_weather())
#' fit_propagation_model(log)
fit_propagation_model <- function(log, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!all(c("sfi", "kp") %in% names(log))) {
    stop("Join space weather first with join_space_weather().", call. = FALSE)
  }

  log <- .ensure_enriched(log, my_grid = my_grid)
  snr <- if ("snr_rcvd" %in% names(log) && is.numeric(log$snr_rcvd)) {
    log$snr_rcvd
  } else {
    .snr_values(log, "rst_rcvd")
  }

  df <- data.frame(
    snr = snr,
    distance_km = log$distance_km,
    hour_utc = if ("hour_utc" %in% names(log)) log$hour_utc else NA_real_,
    sfi = log$sfi,
    kp = log$kp,
    stringsAsFactors = FALSE
  )
  if ("band" %in% names(log)) {
    df$band <- .as_band_factor(log$band)
  }

  keep <- is.finite(df$snr) & is.finite(df$distance_km) &
    is.finite(df$sfi) & is.finite(df$kp)
  if ("band" %in% names(df)) {
    keep <- keep & !is.na(df$band)
  }
  df <- df[keep, , drop = FALSE]
  if (nrow(df) < 8L) {
    stop("Need at least 8 complete QSOs to fit the propagation model.", call. = FALSE)
  }

  if ("band" %in% names(df) && nlevels(droplevels(df$band)) > 1L) {
    fit <- stats::lm(snr ~ distance_km + band + hour_utc + sfi + kp, data = df)
  } else {
    fit <- stats::lm(snr ~ distance_km + hour_utc + sfi + kp, data = df)
  }
  sm <- summary(fit)
  coefs <- as.data.frame(sm$coefficients)
  out <- data.frame(
    term = rownames(coefs),
    estimate = coefs[[1]],
    std_error = coefs[[2]],
    statistic = coefs[[3]],
    p_value = coefs[[4]],
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out <- .as_tidy(out)
  attr(out, "r_squared") <- sm$r.squared
  attr(out, "adj_r_squared") <- sm$adj.r.squared
  attr(out, "n") <- nrow(df)
  class(out) <- c("seventy3_model", class(out))
  out
}

#' @export
print.seventy3_model <- function(x, ...) {
  cat("seventy3 propagation model\n")
  cat(sprintf(
    "n = %s   R^2 = %.3f   adj. R^2 = %.3f\n",
    attr(x, "n"),
    attr(x, "r_squared"),
    attr(x, "adj_r_squared")
  ))
  cat("Descriptive fit for one station log, not a propagation forecast.\n\n")
  NextMethod("print")
  invisible(x)
}

#' @export
print.seventy3_analysis <- function(x, ...) {
  ov <- x$overview
  cat("seventy3 log analysis\n")
  cat(sprintf("QSOs: %s   Unique calls: %s\n", ov$total_qsos, ov$unique_calls))
  if (!is.na(ov$first_qso_date)) {
    cat(sprintf("Dates: %s to %s\n", ov$first_qso_date, ov$last_qso_date))
  }
  if (!is.null(x$takeaways) && length(x$takeaways) > 0L) {
    cat("\nTakeaways\n")
    for (line in x$takeaways) {
      cat("- ", line, "\n", sep = "")
    }
  }
  cat("\nCoverage\n")
  print(x$coverage, row.names = FALSE)
  cat("\nDistance (km)\n")
  print(x$distance_km, row.names = FALSE)
  if (!is.null(x$bands) && nrow(x$bands) > 0L) {
    cat("\nBands\n")
    print(x$bands, row.names = FALSE)
  }
  if (!is.null(x$path_class) && nrow(x$path_class) > 0L) {
    cat("\nPath class\n")
    print(x$path_class, row.names = FALSE)
  }
  if (nrow(x$snr_by_band) > 0L) {
    cat("\nReceived SNR by band (dB)\n")
    print(x$snr_by_band, row.names = FALSE)
  }
  if (!is.null(x$farthest) && nrow(x$farthest) > 0L) {
    cat("\nFarthest QSOs\n")
    print(x$farthest, row.names = FALSE)
  }
  cat("\nSNR ~ distance model\n")
  print(x$path_model, row.names = FALSE)
  if (!is.null(x$conditions)) {
    cat("\nSpace-weather conditions\n")
    print(x$conditions, row.names = FALSE)
  }
  if (!is.null(x$propagation_model)) {
    cat("\nPropagation model\n")
    print(x$propagation_model, row.names = FALSE)
  }
  invisible(x)
}
