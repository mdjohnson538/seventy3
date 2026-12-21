# seventy3

A tidyverse-opinionated R package for HF radio logs. Import ADIF / WSJT-X
files as tibbles, enrich each QSO with path, solar, and signal features, join
public space-weather indices, then analyze and plot the log with ordinary
`dplyr` and `ggplot2` workflows.

## Installation

```r
# install.packages("remotes")
remotes::install_github("mdjohnson538/seventy3")
```

World maps (`plot_qso_map()`) need the optional `maps` package:

```r
install.packages("maps")
```

## Start here

The main output is a self-contained HTML logbook dashboard. Open the file in
a browser to review shack capabilities: operating hours, reach, call quality,
and space-weather context.

```r
library(seventy3)

write_dashboard(
  "wsjtx_log.adi",
  file = "seventy3_dashboard.html",
  open = TRUE
)
```

The sample log can build the same dashboard offline:

```r
write_dashboard(
  sample_log(),
  file = "seventy3_dashboard.html",
  my_grid = "EM10",
  space_weather = sample_space_weather(),
  open = TRUE
)
```

Functions take the log first, return tibbles or `ggplot` objects, and keep
one row per QSO. The bundled sample log is enough to try the full workflow
offline.

```r
library(seventy3)

log <- sample_log() |>
  enrich_log(my_grid = "EM10") |>
  join_space_weather(sample_space_weather())

analyze_log(log)
summarize_bands(log)
farthest_qsos(log, n = 5)

fit_path_model(log)
fit_propagation_model(log)

plot_band_hour_heatmap(log)
plot_distance_snr(log)
plot_snr_by_path(log)
plot_conditions_timeline(log, sample_space_weather())
plot_qso_map(log, my_grid = "EM10")
```

For a live log, omit the sample tables and let `join_space_weather()` download
daily solar flux from Natural Resources Canada and 3-hour Kp from GFZ Potsdam:

```r
log <- read_adif("wsjtx_log.adi") |>
  enrich_log() |>
  join_space_weather()
```

## What enrichment adds

After `enrich_log()`, each QSO can carry:

| Column | Meaning |
| --- | --- |
| `distance_km`, `bearing_deg` | Great-circle path from the home grid |
| `snr_rcvd`, `snr_sent` | WSJT-style SNR in dB; phone/CW RST codes become `NA` |
| `path_class` | `daylight`, `grayline`, `mixed`, or `darkness` |
| `range_class` | `local` (< 500 km), `regional` (500-2000 km), or `dx` |
| `sun_elev_home`, `sun_elev_dx`, `sun_elev_mid` | Solar elevation in degrees |
| `new_call`, `new_grid` | First-time callsign or 4-character grid |
| `sfi`, `kp` | Added by `join_space_weather()` |

These columns are ordinary tibble fields, so filters and group summaries stay
in `dplyr`.

## Design

- Tibble outputs with lowercase, snake_case columns
- UTC `qso_datetime` and derived `hour_utc` / `qso_date`
- Empty Maidenhead grids treated as missing
- Pipe-friendly APIs: the log is always the first argument
- Space-weather joins use public, no-key sources and session caching
- Examples use bundled offline sample files
- Models are descriptive fits for one station log, not forecasts

## Functions

- `read_adif(path)` / `sample_log()`: Parse an ADIF file, or load the bundled
  sample log. Header fields are attached as the `"adif_header"` attribute.
- `enrich_log(log, my_grid = NULL)`: Add coordinates, distance, bearing, SNR,
  UTC time fields, solar elevation, path class, range class, and first-time
  call/grid flags.
- `read_space_weather(start, end)` / `sample_space_weather()` /
  `join_space_weather(log)`: Fetch or load SFI and Kp, then join them to QSOs.
- `write_dashboard(log, file)`: Write a self-contained HTML logbook dashboard
  with automated shack insights and plots.
- `summarize_log(log)` / `summarize_bands(log)` / `farthest_qsos(log)`:
  Coverage counts, band-level path and signal summaries, and a DX table.
- `analyze_log(log, my_grid = NULL)`: A printed overview of coverage, bands,
  path class, farthest QSOs, and models.
- `fit_path_model()` / `fit_propagation_model()`: SNR versus distance, then a
  fuller model with band, hour, SFI, and Kp.
- `grid_to_latlon(grid)` / `qso_distance(from_grid, to_grid)`: Maidenhead
  conversion and great-circle distance/bearing.
- Activity plots: `plot_qsos_by_band()`, `plot_qsos_by_hour()`,
  `plot_band_hour_heatmap()`, `plot_cumulative_discoveries()`.
- Signal and path plots: `plot_distance_snr()`, `plot_snr_by_band()`,
  `plot_snr_by_path()`, `plot_bearing_distance()`, `plot_qso_map()`.
- Condition plots: `plot_conditions_timeline()`, `plot_snr_by_kp()`,
  `plot_snr_by_solar()`.
- `theme_seventy3()`: Shared ggplot2 theme used by package plots.
