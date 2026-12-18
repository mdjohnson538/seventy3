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
