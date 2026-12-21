#' Plot QSO counts by amateur radio band
#'
#' Creates a bar chart of QSO counts per band, ordered by frequency (160M
#' through 70CM) rather than alphabetically. Any bands outside that standard
#' list are appended alphabetically.
#'
#' @param log A `data.frame` containing a `band` column, such as one returned by
#'   [read_adif()].
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- read_adif(path)
#' plot_qsos_by_band(log)
plot_qsos_by_band <- function(log) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"band" %in% names(log)) {
    stop("`log` must contain a `band` column.", call. = FALSE)
  }

  bands <- toupper(trimws(as.character(log$band)))
  bands <- bands[!is.na(bands) & nzchar(bands)]
  levels <- .order_bands(bands)
  counts <- if (length(levels) > 0L) {
    as.integer(tabulate(match(bands, levels), nbins = length(levels)))
  } else {
    integer(0L)
  }

  df <- data.frame(
    band = factor(levels, levels = levels),
    n = counts
  )

  subtitle <- if (nrow(df) > 0L) {
    top <- df[which.max(df$n), ]
    sprintf(
      "%s accounts for %s of %s QSOs",
      as.character(top$band),
      .fmt_int(top$n),
      .fmt_int(sum(df$n))
    )
  } else {
    NULL
  }

  ggplot2::ggplot(df, ggplot2::aes(x = .data$band, y = .data$n, fill = .data$band)) +
    ggplot2::geom_col(width = 0.72, show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$n),
      vjust = -0.35,
      color = .seventy3_ink,
      size = 3.3
    ) +
    ggplot2::scale_fill_manual(values = .band_palette, drop = TRUE) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(
      title = "QSOs by Band",
      subtitle = subtitle,
      x = "Band",
      y = "QSO count"
    ) +
    theme_seventy3()
}

#' Plot QSO counts by hour of day (UTC)
#'
#' Creates a bar chart of QSO counts across the 24 hours of the UTC day (`0` to
#' `23`).
#'
#' @param log A `data.frame` containing a `qso_datetime` column (`POSIXct`),
#'   such as one returned by [read_adif()].
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- read_adif(path)
#' plot_qsos_by_hour(log)
plot_qsos_by_hour <- function(log) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"qso_datetime" %in% names(log)) {
    stop("`log` must contain a `qso_datetime` column.", call. = FALSE)
  }

  dt <- log$qso_datetime
  if (!inherits(dt, "POSIXt")) {
    stop("`log$qso_datetime` must be a POSIXt datetime.", call. = FALSE)
  }

  dt <- dt[!is.na(dt)]
  hours <- if (length(dt) > 0L) {
    as.integer(format(dt, "%H", tz = "UTC"))
  } else {
    integer(0L)
  }

  df <- data.frame(
    hour = 0:23,
    n = as.integer(tabulate(hours + 1L, nbins = 24L))
  )

  peak <- df$hour[which.max(df$n)]
  subtitle <- if (sum(df$n) > 0L) {
    sprintf(
      "Busiest hour: %02d UTC with %s QSOs",
      peak,
      .fmt_int(max(df$n))
    )
  } else {
    NULL
  }

  ggplot2::ggplot(df, ggplot2::aes(x = .data$hour, y = .data$n)) +
    ggplot2::geom_col(fill = .seventy3_blue, width = 0.78) +
    ggplot2::scale_x_continuous(
      breaks = seq(0L, 23L, by = 3L),
      limits = c(-0.5, 23.5)
    ) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::labs(
      title = "QSOs by Hour (UTC)",
      subtitle = subtitle,
      x = "Hour (UTC)",
      y = "QSO count"
    ) +
    theme_seventy3()
}

#' Plot QSO contacts on a world map
#'
#' Maps each contact's Maidenhead `gridsquare` center onto a world map using
#' [ggplot2::map_data()] (requires the suggested `maps` package). Rows without
#' a grid square are skipped with a message.
#'
#' @param log A `data.frame` containing a `gridsquare` column, such as one
#'   returned by [read_adif()].
#' @param my_grid Optional Maidenhead grid locator string for the home station,
#'   drawn as a highlighted triangle marker when supplied and valid.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' if (requireNamespace("maps", quietly = TRUE)) {
#'   path <- system.file("extdata", "sample.adi", package = "seventy3")
#'   log <- read_adif(path)
#'   plot_qso_map(log, my_grid = "EM10")
#' }
plot_qso_map <- function(log, my_grid = NULL) {
  if (!requireNamespace("maps", quietly = TRUE)) {
    stop(
      "Package 'maps' is required for plot_qso_map(). Install it with install.packages('maps').",
      call. = FALSE
    )
  }
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"gridsquare" %in% names(log)) {
    stop("`log` must contain a `gridsquare` column.", call. = FALSE)
  }

  grids <- as.character(log$gridsquare)
  missing_grid <- is.na(grids) | !nzchar(trimws(grids))
  n_skipped <- sum(missing_grid)
  if (n_skipped > 0L) {
    message(sprintf("Skipped %d row(s) with no gridsquare.", n_skipped))
  }

  keep <- !missing_grid
  pts <- grid_to_latlon(grids[keep])
  if ("band" %in% names(log)) {
    pts$band <- .as_band_factor(log$band[keep])
  }
  pts <- pts[!is.na(pts$lat) & !is.na(pts$lon), , drop = FALSE]

  world <- ggplot2::map_data("world")
  subtitle <- sprintf("%s mapped contact%s", .fmt_int(nrow(pts)), if (nrow(pts) == 1L) "" else "s")

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = world,
      ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
      fill = "#f1f5f9",
      color = "#cbd5e1",
      linewidth = 0.2
    )
  if ("band" %in% names(pts) && nrow(pts) > 0L) {
    p <- p +
      ggplot2::geom_point(
        data = pts,
        ggplot2::aes(x = .data$lon, y = .data$lat, color = .data$band),
        size = 2.1,
        alpha = 0.85
      ) +
      .scale_color_band()
  } else {
    p <- p + ggplot2::geom_point(
      data = pts,
      ggplot2::aes(x = .data$lon, y = .data$lat),
      color = .seventy3_accent,
      size = 2.1,
      alpha = 0.85
    )
  }

  p <- p +
    ggplot2::coord_quickmap(xlim = c(-180, 180), ylim = c(-60, 85)) +
    ggplot2::labs(
      title = "QSO Map",
      subtitle = subtitle,
      x = "Longitude",
      y = "Latitude",
      color = "Band"
    ) +
    theme_seventy3()

  if (!is.null(my_grid)) {
    home <- grid_to_latlon(my_grid[1L])
    if (!is.na(home$lat) && !is.na(home$lon)) {
      p <- p + ggplot2::geom_point(
        data = home,
        ggplot2::aes(x = .data$lon, y = .data$lat),
        color = "#1b9e77",
        shape = 17,
        size = 3.5
      )
    }
  }

  p
}

.model_subtitle <- function(log, snr_col = "snr_rcvd") {
  fit <- fit_path_model(log, snr_col = snr_col, by_band = FALSE)
  if (!is.finite(fit$slope_db_per_1000km[1])) {
    return(sprintf("n = %s complete paths", fit$n[1]))
  }
  sprintf(
    "Received SNR changes %.2f dB per 1,000 km",
    fit$slope_db_per_1000km[1]
  )
}

.model_caption <- function(log, snr_col = "snr_rcvd") {
  fit <- fit_path_model(log, snr_col = snr_col, by_band = FALSE)
  if (!is.finite(fit$slope_db_per_1000km[1])) {
    return(NULL)
  }
  sprintf(
    "OLS fit: R\u00b2 = %.3f, p = %.2g, n = %s. Descriptive association for this log.",
    fit$r_squared[1],
    fit$p_value[1],
    fit$n[1]
  )
}

#' Plot great-circle distance versus received SNR
#'
#' Creates a scatter plot of great-circle distance (km) against SNR in dB, with
#' an optional regression line and a model summary in the subtitle.
#'
#' Phone/CW RST codes such as `59` or `599` are treated as missing SNR, so mixed
#' logs can be plotted without a manual digital-mode filter.
#'
#' @param log A QSO log, such as one returned by [read_adif()] or [enrich_log()].
#' @param my_grid Optional home Maidenhead locator. When `NULL`, uses
#'   `log$my_gridsquare`.
#' @param snr_col SNR column. Defaults to `"rst_rcvd"`. Numeric `snr_rcvd` from
#'   [enrich_log()] is also accepted.
#' @param trend Logical; if `TRUE` (default), adds a regression/trend line.
#' @param method Method passed to [ggplot2::geom_smooth()] (default `"lm"`).
#' @param se Logical; if `TRUE` (default), show the confidence band.
#' @param by_band Logical; if `TRUE`, facet and fit by band.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- read_adif(path)
#' plot_distance_snr(log, my_grid = "EM10")
#' plot_distance_snr(log, my_grid = "EM10", by_band = TRUE, se = FALSE)
plot_distance_snr <- function(log, my_grid = NULL, snr_col = "rst_rcvd",
                              trend = TRUE, method = "lm", se = TRUE,
                              by_band = FALSE) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }

  log <- .ensure_enriched(log, my_grid = my_grid)
  snr <- .snr_values(log, snr_col)
  keep <- is.finite(log$distance_km) & is.finite(snr)
  df <- data.frame(
    distance_km = log$distance_km[keep],
    snr = snr[keep]
  )

  has_band <- "band" %in% names(log)
  if (has_band) {
    df$band <- .as_band_factor(log$band[keep])
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$distance_km, y = .data$snr))
  if (has_band && !isTRUE(by_band)) {
    p <- p + ggplot2::geom_point(ggplot2::aes(color = .data$band), alpha = 0.82, size = 2.1)
  } else {
    p <- p + ggplot2::geom_point(color = .seventy3_blue, alpha = 0.82, size = 2.1)
  }

  if (isTRUE(trend) && nrow(df) >= 3L) {
    if (isTRUE(by_band) && has_band) {
      counts <- table(df$band)
      smooth_df <- df[df$band %in% names(counts)[counts >= 3L], , drop = FALSE]
      if (nrow(smooth_df) >= 3L) {
        p <- p + ggplot2::geom_smooth(
          data = smooth_df,
          method = method,
          formula = y ~ x,
          se = isTRUE(se),
          color = .seventy3_accent,
          fill = .seventy3_accent,
          alpha = 0.14,
          linewidth = 0.9
        )
      }
    } else {
      p <- p + ggplot2::geom_smooth(
        method = method,
        formula = y ~ x,
        se = isTRUE(se),
        color = .seventy3_accent,
        fill = .seventy3_accent,
        alpha = 0.14,
        linewidth = 0.9
      )
    }
  }

  if (isTRUE(by_band) && has_band) {
    p <- p + ggplot2::facet_wrap(~band, scales = "free_x")
  }

  subtitle <- NULL
  caption <- NULL
  if (isTRUE(trend)) {
    model_log <- log
    model_log$snr_plot <- snr
    subtitle <- .model_subtitle(model_log, snr_col = "snr_plot")
    caption <- .model_caption(model_log, snr_col = "snr_plot")
  }

  p <- p +
    ggplot2::labs(
      title = "Distance vs. Received SNR",
      subtitle = subtitle,
      caption = caption,
      x = "Great-circle distance (km)",
      y = "SNR (dB)"
    ) +
    theme_seventy3()

  if (has_band && !isTRUE(by_band)) {
    p <- p + .scale_color_band() + ggplot2::labs(color = "Band")
  }
  p
}

#' Plot received SNR by band
#'
#' Boxplots of received SNR by band, ordered by frequency, with jittered QSOs.
#'
#' @param log A QSO log containing `band` and either `snr_rcvd` or `rst_rcvd`.
#' @param snr_col SNR column. Defaults to `"rst_rcvd"`.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' plot_snr_by_band(read_adif(path))
plot_snr_by_band <- function(log, snr_col = "rst_rcvd") {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"band" %in% names(log)) {
    stop("`log` must contain a `band` column.", call. = FALSE)
  }

  snr <- .snr_values(log, snr_col)
  band <- .as_band_factor(log$band)
  keep <- !is.na(band) & is.finite(snr)
  df <- data.frame(band = band[keep], snr = snr[keep])

  subtitle <- NULL
  if (nrow(df) > 0L) {
    counts <- table(df$band)
    eligible <- names(counts)[counts >= 5L]
    if (length(eligible) > 0L) {
      meds <- tapply(df$snr[df$band %in% eligible], df$band[df$band %in% eligible], stats::median)
      best <- names(meds)[which.max(meds)]
      subtitle <- sprintf(
        "Highest median SNR among bands with at least 5 reports: %s at %.0f dB",
        best,
        max(meds, na.rm = TRUE)
      )
    } else {
      subtitle <- sprintf("Median received SNR: %.0f dB", stats::median(df$snr))
    }
  }

  ggplot2::ggplot(df, ggplot2::aes(x = .data$band, y = .data$snr)) +
    ggplot2::geom_hline(yintercept = 0, color = "#cbd5e1", linewidth = 0.4) +
    ggplot2::geom_boxplot(
      outlier.shape = NA,
      fill = "#dbeafe",
      color = .seventy3_blue,
      width = 0.62
    ) +
    ggplot2::geom_jitter(
      ggplot2::aes(color = .data$band),
      width = 0.12,
      alpha = 0.5,
      size = 1.6,
      show.legend = FALSE
    ) +
    .scale_color_band() +
    ggplot2::labs(
      title = "Received SNR by Band",
      subtitle = subtitle,
      x = "Band",
      y = "SNR (dB)"
    ) +
    theme_seventy3()
}

#' Plot a band-by-hour activity heatmap
#'
#' Shows QSO counts for each UTC hour and band. This is a compact view of when
#' each band was actually workable.
#'
#' @param log A QSO log with `band` and `qso_datetime`, or `hour_utc` from
#'   [enrich_log()].
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' plot_band_hour_heatmap(read_adif(path))
plot_band_hour_heatmap <- function(log) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"band" %in% names(log)) {
    stop("`log` must contain a `band` column.", call. = FALSE)
  }

  if ("hour_utc" %in% names(log)) {
    hour <- as.integer(log$hour_utc)
  } else if ("qso_datetime" %in% names(log) && inherits(log$qso_datetime, "POSIXt")) {
    hour <- as.integer(format(log$qso_datetime, "%H", tz = "UTC"))
  } else {
    stop("`log` must contain `hour_utc` or `qso_datetime`.", call. = FALSE)
  }

  band <- .as_band_factor(log$band)
  keep <- !is.na(band) & !is.na(hour)
  band <- band[keep]
  hour <- hour[keep]
  levels <- levels(band)
  if (length(levels) == 0L) {
    levels <- character(0L)
  }

  grid <- expand.grid(
    hour = 0:23,
    band = factor(levels, levels = rev(levels)),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  counts <- as.data.frame(table(hour = hour, band = band), stringsAsFactors = FALSE)
  counts$hour <- as.integer(as.character(counts$hour))
  counts$n <- as.integer(counts$Freq)
  df <- merge(grid, counts[, c("hour", "band", "n")], by = c("hour", "band"), all.x = TRUE)
  df$n[is.na(df$n)] <- 0L
  df$band <- factor(df$band, levels = rev(levels))
  peak <- df[which.max(df$n), ]
  subtitle <- if (nrow(peak) > 0L && peak$n[1] > 0L) {
    sprintf("Peak: %s at %02d UTC with %s QSOs", peak$band[1], peak$hour[1], .fmt_int(peak$n[1]))
  } else {
    NULL
  }
  label_df <- df[df$n > 0L, , drop = FALSE]
  label_df$label_color <- ifelse(label_df$n >= max(df$n) * 0.75, "white", .seventy3_ink)

  ggplot2::ggplot(df, ggplot2::aes(x = .data$hour, y = .data$band, fill = .data$n)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.35) +
    ggplot2::geom_text(
      data = label_df,
      ggplot2::aes(label = .data$n, color = .data$label_color),
      size = 3,
      show.legend = FALSE
    ) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(breaks = seq(0L, 23L, by = 3L)) +
    ggplot2::scale_fill_gradient(low = "#f8fafc", high = .seventy3_blue, name = "QSOs") +
    ggplot2::labs(
      title = "Band Activity by UTC Hour",
      subtitle = subtitle,
      x = "Hour (UTC)",
      y = "Band"
    ) +
    theme_seventy3() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
}

#' Plot cumulative unique calls and grids
#'
#' Tracks discovery over time: the running count of first-time callsigns and
#' first-time 4-character grid squares.
#'
#' @param log A QSO log. If novelty columns are missing, [enrich_log()] is used.
#' @param my_grid Optional home Maidenhead locator passed to [enrich_log()].
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' plot_cumulative_discoveries(read_adif(path), my_grid = "EM10")
plot_cumulative_discoveries <- function(log, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!all(c("new_call", "new_grid") %in% names(log))) {
    log <- enrich_log(log, my_grid = my_grid)
  }
  if (!"qso_datetime" %in% names(log) || !inherits(log$qso_datetime, "POSIXt")) {
    stop("`log` must contain a POSIXt `qso_datetime` column.", call. = FALSE)
  }

  ord <- order(log$qso_datetime, seq_len(nrow(log)), na.last = NA)
  dt <- log$qso_datetime[ord]
  new_call <- log$new_call[ord] %in% TRUE
  new_grid <- log$new_grid[ord] %in% TRUE

  df <- rbind(
    data.frame(
      qso_datetime = dt,
      series = "Unique calls",
      n = cumsum(new_call)
    ),
    data.frame(
      qso_datetime = dt,
      series = "Unique grids",
      n = cumsum(new_grid)
    )
  )

  subtitle <- sprintf(
    "%s unique calls and %s unique grids",
    .fmt_int(sum(new_call)),
    .fmt_int(sum(new_grid))
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$qso_datetime, y = .data$n, color = .data$series)) +
    ggplot2::geom_step(linewidth = 0.95) +
    ggplot2::scale_color_manual(values = c("Unique calls" = .seventy3_blue, "Unique grids" = .seventy3_gold)) +
    ggplot2::labs(
      title = "Cumulative Unique Calls and Grids",
      subtitle = subtitle,
      x = "QSO time (UTC)",
      y = "Cumulative count",
      color = NULL
    ) +
    theme_seventy3()

  n_calls <- sum(new_call)
  n_grids <- sum(new_grid)
  if (n_calls > 0L && n_grids > 0L && n_calls / n_grids >= 3) {
    p <- p +
      ggplot2::facet_wrap(~series, ncol = 1, scales = "free_y") +
      ggplot2::theme(legend.position = "none")
  }
  p
}

#' Plot contact bearing and distance
#'
#' Polar scatter of forward bearing versus great-circle distance from the home
#' grid. North is at the top; distance increases outward.
#'
#' @param log A QSO log. If path columns are missing, [enrich_log()] is used.
#' @param my_grid Optional home Maidenhead locator passed to [enrich_log()].
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' plot_bearing_distance(read_adif(path), my_grid = "EM10")
plot_bearing_distance <- function(log, my_grid = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }

  log <- .ensure_enriched(log, my_grid = my_grid)
  keep <- is.finite(log$bearing_deg) & is.finite(log$distance_km)
  df <- data.frame(
    bearing_deg = log$bearing_deg[keep],
    distance_km = log$distance_km[keep]
  )
  if ("band" %in% names(log)) {
    df$band <- .as_band_factor(log$band[keep])
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$bearing_deg, y = .data$distance_km))
  if ("band" %in% names(df)) {
    p <- p +
      ggplot2::geom_point(ggplot2::aes(color = .data$band), alpha = 0.82, size = 2.1) +
      .scale_color_band()
  } else {
    p <- p + ggplot2::geom_point(color = .seventy3_blue, alpha = 0.82, size = 2.1)
  }

  subtitle <- if (nrow(df) > 0L) {
    far <- df[which.max(df$distance_km), ]
    sprintf("Farthest contact: %s km", .fmt_int(far$distance_km))
  } else {
    NULL
  }

  p +
    ggplot2::coord_polar(start = 0) +
    ggplot2::scale_x_continuous(
      limits = c(0, 360),
      breaks = seq(0, 315, by = 45),
      labels = c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
    ) +
    ggplot2::labs(
      title = "Contact Bearing and Distance",
      subtitle = subtitle,
      x = NULL,
      y = "Distance (km)",
      color = "Band"
    ) +
    theme_seventy3()
}

.ensure_conditions <- function(log, space_weather = NULL) {
  if (!all(c("sfi", "kp") %in% names(log))) {
    log <- join_space_weather(log, space_weather = space_weather)
  }
  log
}

.daily_conditions <- function(log, space_weather = NULL) {
  day <- as.Date(log$qso_datetime, tz = "UTC")
  days <- if (length(day[!is.na(day)]) > 0L) {
    seq(min(day, na.rm = TRUE), max(day, na.rm = TRUE), by = "day")
  } else {
    as.Date(character(0L))
  }

  sw_daily <- NULL
  if (!is.null(space_weather)) {
    sw <- .as_space_weather(space_weather)
    sw$date <- as.Date(sw$datetime, tz = "UTC")
    sw_daily <- do.call(rbind, lapply(days, function(d) {
      idx <- which(sw$date == d)
      data.frame(
        date = d,
        sfi = if (length(idx)) stats::median(sw$sfi[idx], na.rm = TRUE) else NA_real_,
        kp = if (length(idx)) stats::median(sw$kp[idx], na.rm = TRUE) else NA_real_
      )
    }))
  }

  daily <- do.call(rbind, lapply(seq_along(days), function(i) {
    d <- days[i]
    idx <- which(day == d)
    sfi <- if (!is.null(sw_daily)) {
      sw_daily$sfi[i]
    } else if (length(idx)) {
      stats::median(log$sfi[idx], na.rm = TRUE)
    } else {
      NA_real_
    }
    kp <- if (!is.null(sw_daily)) {
      sw_daily$kp[i]
    } else if (length(idx)) {
      stats::median(log$kp[idx], na.rm = TRUE)
    } else {
      NA_real_
    }
    data.frame(date = d, n = length(idx), sfi = sfi, kp = kp)
  }))
  daily
}

#' Plot log activity alongside space-weather conditions
#'
#' Shows daily QSO counts, solar flux, and Kp in separate panels so each
#' series keeps its own units.
#'
#' @param log A QSO log. If `sfi` and `kp` are missing, [join_space_weather()]
#'   is called.
#' @param space_weather Optional space-weather table passed to
#'   [join_space_weather()]. When supplied, daily SFI and Kp are taken from
#'   this table so quiet days still show the background conditions.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' log <- join_space_weather(sample_log(), sample_space_weather())
#' plot_conditions_timeline(log, sample_space_weather())
plot_conditions_timeline <- function(log, space_weather = NULL) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  log <- .ensure_conditions(log, space_weather)
  if (!"qso_datetime" %in% names(log)) {
    stop("`log` must contain `qso_datetime`.", call. = FALSE)
  }

  daily <- .daily_conditions(log, space_weather = space_weather)
  if (nrow(daily) == 0L) {
    stop("`log` has no usable `qso_datetime` values.", call. = FALSE)
  }

  qso_df <- data.frame(date = daily$date, value = daily$n, panel = "QSOs")
  sfi_df <- data.frame(date = daily$date, value = daily$sfi, panel = "Solar flux (SFI)")
  kp_df <- data.frame(date = daily$date, value = daily$kp, panel = "Kp")
  qso_df$panel <- factor(qso_df$panel, levels = c("QSOs", "Solar flux (SFI)", "Kp"))
  sfi_df$panel <- factor(sfi_df$panel, levels = levels(qso_df$panel))
  kp_df$panel <- factor(kp_df$panel, levels = levels(qso_df$panel))

  peak <- daily[which.max(daily$n), ]
  sfi_ok <- daily$sfi[is.finite(daily$sfi)]
  subtitle <- if (nrow(peak) > 0L) {
    msg <- sprintf(
      "Busiest day: %s with %s QSOs",
      format(peak$date[1], "%b %d"),
      .fmt_int(peak$n[1])
    )
    if (length(sfi_ok) >= 2L) {
      msg <- paste0(
        msg,
        sprintf("; solar flux moved from %.0f to %.0f", sfi_ok[1], sfi_ok[length(sfi_ok)])
      )
    }
    msg
  } else {
    NULL
  }

  ggplot2::ggplot() +
    ggplot2::geom_col(
      data = qso_df,
      ggplot2::aes(x = .data$date, y = .data$value),
      fill = .seventy3_sky,
      width = 0.72
    ) +
    ggplot2::geom_line(
      data = sfi_df,
      ggplot2::aes(x = .data$date, y = .data$value),
      color = .seventy3_gold,
      linewidth = 0.95,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = sfi_df,
      ggplot2::aes(x = .data$date, y = .data$value),
      color = .seventy3_gold,
      size = 1.9,
      na.rm = TRUE
    ) +
    ggplot2::geom_line(
      data = kp_df,
      ggplot2::aes(x = .data$date, y = .data$value),
      color = .seventy3_violet,
      linewidth = 0.95,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = kp_df,
      ggplot2::aes(x = .data$date, y = .data$value),
      color = .seventy3_violet,
      size = 1.9,
      na.rm = TRUE
    ) +
    ggplot2::facet_grid(panel ~ ., scales = "free_y", switch = "y") +
    ggplot2::labs(
      title = "Log Activity and Space Weather",
      subtitle = subtitle,
      x = "Date (UTC)",
      y = NULL,
      caption = "Each panel uses its own units. Solar flux: Natural Resources Canada. Kp: GFZ Potsdam."
    ) +
    theme_seventy3() +
    ggplot2::theme(
      strip.placement = "outside",
      panel.spacing.y = ggplot2::unit(8, "pt")
    )
}

#' Plot received SNR against planetary Kp
#'
#' @param log A QSO log. If `kp` is missing, [join_space_weather()] is called.
#' @param space_weather Optional space-weather table.
#' @param snr_col SNR column. Defaults to `"rst_rcvd"`.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- join_space_weather(read_adif(path), sample_space_weather())
#' plot_snr_by_kp(log)
plot_snr_by_kp <- function(log, space_weather = NULL, snr_col = "rst_rcvd") {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  log <- .ensure_conditions(log, space_weather)
  snr <- .snr_values(log, snr_col)
  keep <- is.finite(snr) & is.finite(log$kp)
  df <- data.frame(kp = log$kp[keep], snr = snr[keep])
  if ("band" %in% names(log)) {
    df$band <- .as_band_factor(log$band[keep])
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$kp, y = .data$snr))
  if ("band" %in% names(df)) {
    p <- p +
      ggplot2::geom_point(ggplot2::aes(color = .data$band), alpha = 0.78, size = 2.1) +
      .scale_color_band()
  } else {
    p <- p + ggplot2::geom_point(color = .seventy3_blue, alpha = 0.78, size = 2.1)
  }
  if (nrow(df) >= 3L) {
    p <- p + ggplot2::geom_smooth(
      method = "lm", formula = y ~ x, se = TRUE,
      color = .seventy3_accent, fill = .seventy3_accent, alpha = 0.14
    )
  }

  subtitle <- if (nrow(df) > 0L) {
    sprintf(
      "Kp ranged from %.1f to %.1f across %s QSOs",
      min(df$kp),
      max(df$kp),
      .fmt_int(nrow(df))
    )
  } else {
    NULL
  }

  p +
    ggplot2::labs(
      title = "Received SNR vs. Planetary Kp",
      subtitle = subtitle,
      caption = "The line is an OLS fit for this log, not a general Kp rule.",
      x = "Kp",
      y = "SNR (dB)",
      color = "Band"
    ) +
    theme_seventy3()
}

#' Plot received SNR against solar elevation
#'
#' Uses path-midpoint solar elevation from [enrich_log()] to show day, night,
#' and gray-line contacts.
#'
#' @param log A QSO log. If solar columns are missing, [enrich_log()] is used.
#' @param my_grid Optional home Maidenhead locator.
#' @param snr_col SNR column. Defaults to `"rst_rcvd"`.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' plot_snr_by_solar(read_adif(path), my_grid = "EM10")
plot_snr_by_solar <- function(log, my_grid = NULL, snr_col = "rst_rcvd") {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"sun_elev_mid" %in% names(log)) {
    log <- enrich_log(log, my_grid = my_grid)
  }
  snr <- .snr_values(log, snr_col)
  keep <- is.finite(snr) & is.finite(log$sun_elev_mid)
  df <- data.frame(
    sun_elev_mid = log$sun_elev_mid[keep],
    snr = snr[keep]
  )
  if ("band" %in% names(log)) {
    df$band <- .as_band_factor(log$band[keep])
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$sun_elev_mid, y = .data$snr)) +
    ggplot2::annotate(
      "rect", xmin = -6, xmax = 6, ymin = -Inf, ymax = Inf,
      fill = "#fde68a", alpha = 0.32
    )
  if ("band" %in% names(df)) {
    p <- p +
      ggplot2::geom_point(ggplot2::aes(color = .data$band), alpha = 0.82, size = 2.1) +
      .scale_color_band()
  } else {
    p <- p + ggplot2::geom_point(color = .seventy3_blue, alpha = 0.82, size = 2.1)
  }

  n_gray <- sum(df$sun_elev_mid >= -6 & df$sun_elev_mid <= 6)
  subtitle <- sprintf(
    "%s QSO%s fall in the shaded gray-line band",
    .fmt_int(n_gray),
    if (n_gray == 1L) "" else "s"
  )

  p +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#64748b") +
    ggplot2::labs(
      title = "Received SNR vs. Path Solar Elevation",
      subtitle = subtitle,
      caption = "The dashed line is sunrise or sunset at the path midpoint.",
      x = "Midpoint solar elevation (degrees)",
      y = "SNR (dB)",
      color = "Band"
    ) +
    theme_seventy3()
}

#' Plot received SNR by path class
#'
#' Compares digital-mode SNR for daylight, gray-line, mixed, and darkness
#' paths. Path class comes from [enrich_log()].
#'
#' @param log A QSO log. If `path_class` is missing, [enrich_log()] is used.
#' @param my_grid Optional home Maidenhead locator.
#' @param snr_col SNR column. Defaults to `"rst_rcvd"`.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' plot_snr_by_path(sample_log(), my_grid = "EM10")
plot_snr_by_path <- function(log, my_grid = NULL, snr_col = "rst_rcvd") {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"path_class" %in% names(log)) {
    log <- enrich_log(log, my_grid = my_grid)
  }

  snr <- .snr_values(log, snr_col)
  path <- log$path_class
  if (!is.factor(path)) {
    path <- factor(path, levels = c("daylight", "grayline", "mixed", "darkness"))
  }
  keep <- !is.na(path) & is.finite(snr)
  df <- data.frame(path_class = path[keep], snr = snr[keep])
  if ("band" %in% names(log)) {
    df$band <- .as_band_factor(log$band[keep])
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$path_class, y = .data$snr)) +
    ggplot2::geom_hline(yintercept = 0, color = "#cbd5e1", linewidth = 0.4) +
    ggplot2::geom_boxplot(
      outlier.shape = NA,
      fill = "#dbeafe",
      color = .seventy3_blue,
      width = 0.62
    )
  if ("band" %in% names(df)) {
    p <- p +
      ggplot2::geom_jitter(
        ggplot2::aes(color = .data$band),
        width = 0.12,
        alpha = 0.55,
        size = 1.7
      ) +
      .scale_color_band()
  } else {
    p <- p + ggplot2::geom_jitter(
      width = 0.12,
      alpha = 0.55,
      color = "#1e3a8a",
      size = 1.7
    )
  }

  subtitle <- NULL
  if (nrow(df) > 0L) {
    counts <- table(df$path_class)
    eligible <- names(counts)[counts >= 5L]
    if (length(eligible) > 0L) {
      meds <- tapply(
        df$snr[df$path_class %in% eligible],
        df$path_class[df$path_class %in% eligible],
        stats::median
      )
      meds <- meds[is.finite(meds)]
      if (length(meds) > 0L) {
        best <- names(meds)[which.max(meds)]
        subtitle <- sprintf(
          "Highest median SNR: %s at %.0f dB",
          best,
          max(meds)
        )
      }
    }
  }

  p +
    ggplot2::labs(
      title = "Received SNR by Path Class",
      subtitle = subtitle,
      caption = "Gray-line uses midpoint sun elevation between -6 and 6 degrees.",
      x = "Path class",
      y = "SNR (dB)",
      color = "Band"
    ) +
    theme_seventy3()
}
