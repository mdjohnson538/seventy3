.band_order <- c(
  "160M", "80M", "60M", "40M", "30M", "20M",
  "17M", "15M", "12M", "10M", "6M", "2M", "70CM"
)

.order_bands <- function(bands) {
  present <- unique(bands)
  c(
    intersect(.band_order, present),
    setdiff(sort(present), .band_order)
  )
}

.is_missing_text <- function(x) {
  is.na(x) | !nzchar(trimws(as.character(x)))
}

.home_grids <- function(log, my_grid = NULL) {
  n <- nrow(log)
  if (!is.null(my_grid)) {
    if (!is.character(my_grid) || length(my_grid) < 1L || is.na(my_grid[1L])) {
      stop("`my_grid` must be a single non-NA Maidenhead locator.", call. = FALSE)
    }
    return(rep(as.character(my_grid[1L]), n))
  }
  if (!"my_gridsquare" %in% names(log)) {
    stop(
      "Supply `my_grid` or include a `my_gridsquare` column in `log`.",
      call. = FALSE
    )
  }
  as.character(log$my_gridsquare)
}

# Parse WSJT-style SNR reports (dB). Phone/CW RST codes such as 49/59/599
# are treated as missing SNR.
.parse_snr <- function(x) {
  s <- trimws(as.character(x))
  out <- rep(NA_real_, length(s))
  rst <- !is.na(s) & (grepl("^[1-5][1-9]$", s) | grepl("^[1-5][1-9][1-9]$", s))
  ok <- !is.na(s) & !rst & grepl("^[+-]?[0-9]{1,2}$", s)
  if (any(ok)) {
    val <- suppressWarnings(as.numeric(s[ok]))
    keep <- !is.na(val) & val >= -50 & val <= 50
    idx <- which(ok)[keep]
    out[idx] <- val[keep]
  }
  out
}

.parse_rst_strength <- function(x) {
  s <- trimws(as.character(x))
  out <- rep(NA_real_, length(s))
  two <- !is.na(s) & grepl("^[1-5][1-9]$", s)
  three <- !is.na(s) & grepl("^[1-5][1-9][1-9]$", s)
  out[two] <- as.numeric(substr(s[two], 2L, 2L))
  out[three] <- as.numeric(substr(s[three], 2L, 2L))
  out
}

.snr_values <- function(log, snr_col) {
  if (snr_col %in% names(log) && is.numeric(log[[snr_col]])) {
    return(as.numeric(log[[snr_col]]))
  }
  if (snr_col %in% names(log)) {
    return(.parse_snr(log[[snr_col]]))
  }
  if (identical(snr_col, "snr_rcvd") && "rst_rcvd" %in% names(log)) {
    return(.parse_snr(log$rst_rcvd))
  }
  stop(sprintf("`log` must contain column `%s`.", snr_col), call. = FALSE)
}

.as_band_factor <- function(bands) {
  bands <- toupper(trimws(as.character(bands)))
  bands[.is_missing_text(bands)] <- NA_character_
  factor(bands, levels = .order_bands(bands[!is.na(bands)]))
}

.ensure_enriched <- function(log, my_grid = NULL) {
  needed <- c("distance_km", "bearing_deg", "lat", "lon")
  if (all(needed %in% names(log))) {
    return(log)
  }
  enrich_log(log, my_grid = my_grid)
}

.classify_path <- function(home, dx, mid) {
  n <- length(mid)
  out <- rep(NA_character_, n)
  ok <- is.finite(home) & is.finite(dx) & is.finite(mid)
  gray <- ok & mid >= -6 & mid <= 6
  day <- ok & !gray & home > 0 & dx > 0
  dark <- ok & !gray & home <= 0 & dx <= 0
  mixed <- ok & !gray & !day & !dark
  out[gray] <- "grayline"
  out[day] <- "daylight"
  out[dark] <- "darkness"
  out[mixed] <- "mixed"
  factor(out, levels = c("daylight", "grayline", "mixed", "darkness"))
}

.classify_range <- function(distance_km) {
  out <- rep(NA_character_, length(distance_km))
  ok <- is.finite(distance_km)
  out[ok & distance_km < 500] <- "local"
  out[ok & distance_km >= 500 & distance_km < 2000] <- "regional"
  out[ok & distance_km >= 2000] <- "dx"
  factor(out, levels = c("local", "regional", "dx"))
}

# Tibble output keeps dplyr/tidyr/ggplot2 pipelines happy while preserving
# package attributes such as adif_header.
.as_tidy <- function(x) {
  extra <- attributes(x)
  out <- tibble::as_tibble(x)
  keep <- setdiff(names(extra), c("names", "class", "row.names"))
  for (nm in keep) {
    attr(out, nm) <- extra[[nm]]
  }
  out
}
