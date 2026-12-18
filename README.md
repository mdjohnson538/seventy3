# seventy3

Read, analyze, and visualize amateur radio logs in R. Import ADIF and WSJT-X
files, map your contacts by grid square, and explore your QSOs by band, mode,
and time.

## Installation

Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("mdjohnson538/seventy3")
```

For world maps (`plot_qso_map()`), also install the optional `maps` package:

```r
install.packages("maps")
```

## Example

```r
library(seventy3)

path <- system.file("extdata", "sample.adi", package = "seventy3")
log <- read_adif(path)

summarize_log(log)

# Coordinates and great-circle distance / bearing from a home grid
grid_to_latlon(c("EM10", "JO65", "FN31pr"))
qso_distance("EM10", c("JO65", "FN31pr"))

# Visualizations
plot_qsos_by_band(log)
plot_qsos_by_hour(log)
plot_qso_map(log, my_grid = "EM10")
```

## Functions

- `read_adif(path)`: Parse an ADIF (`.adi`) file into a data frame using
  length-based field reading, preserving all fields (including `APP_WSJTX_*`)
  and attaching header fields as the `"adif_header"` attribute.
- `grid_to_latlon(grid)`: Convert 2-, 4-, 6-, or 8-character Maidenhead grid
  locators to the center latitude and longitude.
- `qso_distance(from_grid, to_grid)`: Calculate great-circle (haversine)
  distance in km and initial bearing in degrees between grid squares.
- `summarize_log(log)`: Summarize total QSOs, unique callsigns, first and last
  QSO dates, and counts by band and mode.
- `plot_qsos_by_band(log)`: Bar chart of QSO counts ordered by band frequency.
- `plot_qsos_by_hour(log)`: Bar chart of QSO counts by UTC hour (`0`–`23`).
- `plot_qso_map(log, my_grid = NULL)`: Plot contact grid squares on a world map,
  optionally highlighting your home station (requires `maps`).
- `plot_distance_snr(log, my_grid = NULL, snr_col = "rst_rcvd", trend = TRUE, method = "lm", se = TRUE)`:
  Scatter plot of great-circle distance (km) versus SNR (dB), colored by band,
  with an optional regression/trend line and confidence band.
