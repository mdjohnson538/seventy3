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

  ggplot2::ggplot(df, ggplot2::aes(x = .data$band, y = .data$n)) +
    ggplot2::geom_col(fill = "#2c7fb8") +
    ggplot2::labs(
      title = "QSOs by Band",
      x = "Band",
      y = "QSO Count"
    ) +
    ggplot2::theme_minimal()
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

  ggplot2::ggplot(df, ggplot2::aes(x = .data$hour, y = .data$n)) +
    ggplot2::geom_col(fill = "#2c7fb8") +
    ggplot2::scale_x_continuous(
      breaks = seq(0L, 23L, by = 3L),
      limits = c(-0.5, 23.5)
    ) +
    ggplot2::labs(
      title = "QSOs by Hour (UTC)",
      x = "Hour (UTC)",
      y = "QSO Count"
    ) +
    ggplot2::theme_minimal()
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

  pts <- grid_to_latlon(grids[!missing_grid])
  pts <- pts[!is.na(pts$lat) & !is.na(pts$lon), , drop = FALSE]

  world <- ggplot2::map_data("world")

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = world,
      ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
      fill = "grey90",
      color = "grey70",
      linewidth = 0.2
    ) +
    ggplot2::geom_point(
      data = pts,
      ggplot2::aes(x = .data$lon, y = .data$lat),
      color = "#d95f02",
      size = 2,
      alpha = 0.8
    ) +
    ggplot2::coord_quickmap(xlim = c(-180, 180), ylim = c(-60, 85)) +
    ggplot2::labs(
      title = "QSO Map",
      x = "Longitude",
      y = "Latitude"
    ) +
    ggplot2::theme_minimal()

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

#' Plot great-circle distance versus received SNR
#'
#' Creates a scatter plot of great-circle distance (km) against signal-to-noise
#' ratio (in dB, typically `rst_rcvd` from WSJT-X FT8/FT4 logs), optionally
#' overlaid with a regression/trend line.
#'
#' For logs that mix digital modes (dB reports) with phone/CW (RST codes such as
#' `59` or `599`), filter to digital modes first (e.g.,
#' `log[log$mode %in% c("FT8", "FT4"), ]`).
#'
#' @param log A `data.frame` containing `gridsquare` and the column specified by
#'   `snr_col`, such as one returned by [read_adif()]. If a `band` column is
#'   present, points are colored by band (ordered by frequency).
#' @param my_grid Optional Maidenhead grid locator for the home station. When
#'   `NULL` (default), uses `log$my_gridsquare` if present.
#' @param snr_col Name of the column containing SNR values (default
#'   `"rst_rcvd"`).
#' @param trend Logical; if `TRUE` (default), adds a fitted regression/trend
#'   line via [ggplot2::geom_smooth()] when at least 2 complete observations are
#'   available.
#' @param method Smoothing/regression method passed to [ggplot2::geom_smooth()]
#'   (default `"lm"` for linear regression; e.g., `"loess"` for a smooth curve).
#' @param se Logical; if `TRUE` (default), displays the confidence interval band
#'   around the trend line.
#'
#' @return A `ggplot` object.
#'
#' @importFrom ggplot2 .data
#' @export
#'
#' @examples
#' path <- system.file("extdata", "sample.adi", package = "seventy3")
#' log <- read_adif(path)
#' ft <- log[log$mode %in% c("FT8", "FT4"), ]
#' plot_distance_snr(ft, my_grid = "EM10")
#' plot_distance_snr(ft, my_grid = "EM10", trend = FALSE)
plot_distance_snr <- function(log, my_grid = NULL, snr_col = "rst_rcvd",
                              trend = TRUE, method = "lm", se = TRUE) {
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame.", call. = FALSE)
  }
  if (!"gridsquare" %in% names(log)) {
    stop("`log` must contain a `gridsquare` column.", call. = FALSE)
  }
  if (!is.character(snr_col) || length(snr_col) != 1L || !snr_col %in% names(log)) {
    stop(sprintf("`log` must contain column `%s`.", snr_col), call. = FALSE)
  }

  n_rows <- nrow(log)
  if (is.null(my_grid)) {
    if (!"my_gridsquare" %in% names(log)) {
      stop(
        "Supply `my_grid` or include a `my_gridsquare` column in `log`.",
        call. = FALSE
      )
    }
    origin <- as.character(log$my_gridsquare)
  } else {
    origin <- rep(as.character(my_grid[1L]), n_rows)
  }

  dest <- as.character(log$gridsquare)
  snr <- suppressWarnings(as.numeric(trimws(as.character(log[[snr_col]]))))

  has_both <- !is.na(origin) & nzchar(trimws(origin)) &
    !is.na(dest) & nzchar(trimws(dest)) &
    !is.na(snr)

  dist_km <- rep(NA_real_, n_rows)
  if (any(has_both)) {
    dist_km[has_both] <- qso_distance(origin[has_both], dest[has_both])$distance_km
  }

  keep <- !is.na(dist_km) & !is.na(snr)
  df <- data.frame(
    distance_km = dist_km[keep],
    snr = snr[keep]
  )

  has_band <- "band" %in% names(log)
  if (has_band) {
    bands <- toupper(trimws(as.character(log$band[keep])))
    bands[!nzchar(bands)] <- NA_character_
    levels <- .order_bands(bands[!is.na(bands)])
    df$band <- factor(bands, levels = levels)
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$distance_km, y = .data$snr))
  if (has_band) {
    p <- p + ggplot2::geom_point(ggplot2::aes(color = .data$band), alpha = 0.8, size = 2)
  } else {
    p <- p + ggplot2::geom_point(color = "#2c7fb8", alpha = 0.8, size = 2)
  }

  if (isTRUE(trend) && nrow(df) >= 2L) {
    p <- p + ggplot2::geom_smooth(
      method = method,
      formula = y ~ x,
      se = isTRUE(se),
      color = "#e34a33",
      fill = "#e34a33",
      alpha = 0.18,
      linewidth = 0.9
    )
  }

  p +
    ggplot2::labs(
      title = "Distance vs. Received SNR",
      x = "Great-Circle Distance (km)",
      y = "SNR (dB)",
      color = "Band"
    ) +
    ggplot2::theme_minimal()
}
