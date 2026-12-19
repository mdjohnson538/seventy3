#' Convert Maidenhead grid locators to latitude and longitude
#'
#' Vectorized conversion of 2-, 4-, 6-, or 8-character Maidenhead grid square
#' locators (case-insensitive) to the geographic center of each square.
#'
#' @param grid Character vector of Maidenhead grid locators.
#'
#' @return A tibble with numeric columns `lat` and `lon` (in decimal
#'   degrees). Invalid, empty, or `NA` entries return `NA`; invalid non-empty
#'   entries trigger a warning.
#'
#' @export
#'
#' @examples
#' grid_to_latlon(c("EM10", "JO65", "FN31pr"))
grid_to_latlon <- function(grid) {
  n <- length(grid)
  if (n == 0L) {
    return(.as_tidy(data.frame(lat = numeric(0L), lon = numeric(0L))))
  }

  raw_char <- as.character(grid)
  g <- toupper(trimws(raw_char))
  is_missing <- is.na(raw_char) | !nzchar(g)

  pattern <- "^[A-R]{2}([0-9]{2}([A-X]{2}([0-9]{2})?)?)?$"
  valid <- !is_missing & grepl(pattern, g)
  invalid <- !is_missing & !valid

  if (any(invalid)) {
    bad <- unique(raw_char[invalid])
    warning(
      sprintf(
        "Invalid Maidenhead grid locator(s): %s",
        paste(sprintf("'%s'", bad), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  lat <- rep(NA_real_, n)
  lon <- rep(NA_real_, n)

  if (any(valid)) {
    gv <- g[valid]
    len <- nchar(gv)

    lon_v <- -180 + (match(substr(gv, 1L, 1L), LETTERS) - 1L) * 20
    lat_v <- -90 + (match(substr(gv, 2L, 2L), LETTERS) - 1L) * 10
    dlon <- rep(20, length(gv))
    dlat <- rep(10, length(gv))

    has4 <- len >= 4L
    if (any(has4)) {
      lon_v[has4] <- lon_v[has4] + as.integer(substr(gv[has4], 3L, 3L)) * 2
      lat_v[has4] <- lat_v[has4] + as.integer(substr(gv[has4], 4L, 4L)) * 1
      dlon[has4] <- 2
      dlat[has4] <- 1
    }

    has6 <- len >= 6L
    if (any(has6)) {
      lon_v[has6] <- lon_v[has6] +
        (match(substr(gv[has6], 5L, 5L), LETTERS) - 1L) * (2 / 24)
      lat_v[has6] <- lat_v[has6] +
        (match(substr(gv[has6], 6L, 6L), LETTERS) - 1L) * (1 / 24)
      dlon[has6] <- 2 / 24
      dlat[has6] <- 1 / 24
    }

    has8 <- len >= 8L
    if (any(has8)) {
      lon_v[has8] <- lon_v[has8] +
        as.integer(substr(gv[has8], 7L, 7L)) * (2 / 240)
      lat_v[has8] <- lat_v[has8] +
        as.integer(substr(gv[has8], 8L, 8L)) * (1 / 240)
      dlon[has8] <- 2 / 240
      dlat[has8] <- 1 / 240
    }

    lon[valid] <- lon_v + dlon / 2
    lat[valid] <- lat_v + dlat / 2
  }

  .as_tidy(data.frame(lat = lat, lon = lon))
}

#' Compute great-circle distance and bearing between grid squares
#'
#' Vectorized calculation of the great-circle (haversine) distance in kilometers
#' and initial forward bearing in degrees (`[0, 360)`) between Maidenhead grid
#' locators. Length-1 inputs are recycled to match the longer vector.
#'
#' @param from_grid Character vector of origin Maidenhead grid locators.
#' @param to_grid Character vector of destination Maidenhead grid locators.
#'
#' @return A tibble with numeric columns `distance_km` and `bearing_deg`.
#'   When either grid is `NA` or invalid, both values are `NA`. When origin and
#'   destination coordinates are identical, `distance_km` is `0` and
#'   `bearing_deg` is `NA`.
#'
#' @export
#'
#' @examples
#' qso_distance("EM10", c("JO65", "FN31pr"))
qso_distance <- function(from_grid, to_grid) {
  n1 <- length(from_grid)
  n2 <- length(to_grid)

  if (n1 == 0L || n2 == 0L) {
    return(.as_tidy(data.frame(distance_km = numeric(0L), bearing_deg = numeric(0L))))
  }
  if (n1 != n2 && n1 != 1L && n2 != 1L) {
    stop(
      sprintf(
        "`from_grid` (length %d) and `to_grid` (length %d) must have the same length or length 1.",
        n1, n2
      ),
      call. = FALSE
    )
  }

  n <- max(n1, n2)
  if (n1 == 1L) from_grid <- rep(from_grid, n)
  if (n2 == 1L) to_grid <- rep(to_grid, n)

  p1 <- grid_to_latlon(from_grid)
  p2 <- grid_to_latlon(to_grid)

  earth_radius_km <- 6371.0
  deg2rad <- pi / 180

  phi1 <- p1$lat * deg2rad
  phi2 <- p2$lat * deg2rad
  dphi <- (p2$lat - p1$lat) * deg2rad
  dlam <- (p2$lon - p1$lon) * deg2rad

  a <- sin(dphi / 2)^2 + cos(phi1) * cos(phi2) * sin(dlam / 2)^2
  distance_km <- 2 * earth_radius_km * asin(pmin(1, sqrt(a)))

  y <- sin(dlam) * cos(phi2)
  x <- cos(phi1) * sin(phi2) - sin(phi1) * cos(phi2) * cos(dlam)
  bearing_deg <- (atan2(y, x) / deg2rad + 360) %% 360

  same <- !is.na(distance_km) & distance_km == 0
  bearing_deg[same] <- NA_real_

  .as_tidy(data.frame(distance_km = distance_km, bearing_deg = bearing_deg))
}
