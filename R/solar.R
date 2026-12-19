.solar_elevation <- function(lat, lon, datetime) {
  n <- length(lat)
  out <- rep(NA_real_, n)
  ok <- is.finite(lat) & is.finite(lon) & !is.na(datetime)
  if (!any(ok)) {
    return(out)
  }

  dt <- as.POSIXct(datetime[ok], tz = "UTC")
  doy <- as.integer(format(dt, "%j", tz = "UTC"))
  hour <- as.numeric(format(dt, "%H", tz = "UTC")) +
    as.numeric(format(dt, "%M", tz = "UTC")) / 60 +
    as.numeric(format(dt, "%S", tz = "UTC")) / 3600

  gamma <- 2 * pi / 365 * (doy - 1 + (hour - 12) / 24)
  eqtime <- 229.18 * (
    0.000075 + 0.001868 * cos(gamma) - 0.032077 * sin(gamma) -
      0.014615 * cos(2 * gamma) - 0.040849 * sin(2 * gamma)
  )
  decl <- 0.006918 - 0.399912 * cos(gamma) + 0.070257 * sin(gamma) -
    0.006758 * cos(2 * gamma) + 0.000907 * sin(2 * gamma) -
    0.002697 * cos(3 * gamma) + 0.00148 * sin(3 * gamma)

  tst <- hour * 60 + eqtime + 4 * lon[ok]
  ha <- (tst / 4) - 180
  latr <- lat[ok] * pi / 180
  har <- ha * pi / 180
  elev <- asin(pmin(1, pmax(-1,
    sin(latr) * sin(decl) + cos(latr) * cos(decl) * cos(har)
  ))) * 180 / pi
  out[ok] <- elev
  out
}

.gc_midpoint <- function(lat1, lon1, lat2, lon2) {
  n <- length(lat1)
  lat <- rep(NA_real_, n)
  lon <- rep(NA_real_, n)
  ok <- is.finite(lat1) & is.finite(lon1) & is.finite(lat2) & is.finite(lon2)
  if (!any(ok)) {
    return(data.frame(lat = lat, lon = lon))
  }

  phi1 <- lat1[ok] * pi / 180
  lam1 <- lon1[ok] * pi / 180
  phi2 <- lat2[ok] * pi / 180
  dlam <- (lon2[ok] - lon1[ok]) * pi / 180
  bx <- cos(phi2) * cos(dlam)
  by <- cos(phi2) * sin(dlam)
  phi_m <- atan2(sin(phi1) + sin(phi2), sqrt((cos(phi1) + bx)^2 + by^2))
  lam_m <- lam1 + atan2(by, cos(phi1) + bx)
  lat[ok] <- phi_m * 180 / pi
  lon[ok] <- ((lam_m * 180 / pi + 540) %% 360) - 180
  data.frame(lat = lat, lon = lon)
}
