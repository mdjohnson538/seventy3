# seventy3 0.4.0

* Added `write_dashboard()` to write a self-contained HTML logbook dashboard
  with automated shack insights, scorecards, plots, and DX tables.
* Phone and CW RST reports such as `49` and `59` are no longer parsed as SNR.

# seventy3 0.3.0

* Added public space-weather joins: daily 10.7 cm solar flux from Natural
  Resources Canada and 3-hour planetary Kp from GFZ Potsdam.
* Added `read_space_weather()`, `sample_space_weather()`, and
  `join_space_weather()`.
* `enrich_log()` now adds solar elevation, gray-line flags, `path_class`,
  `range_class`, and `qso_date`.
* Added `fit_propagation_model()`, `summarize_bands()`, `farthest_qsos()`,
  and `sample_log()`.
* Added condition plots `plot_conditions_timeline()`, `plot_snr_by_kp()`,
  `plot_snr_by_solar()`, and `plot_snr_by_path()`.
* `plot_conditions_timeline()` now uses separate panels so QSO counts, SFI,
  and Kp keep their own units.
* `summarize_log()`, `analyze_log()`, and `fit_propagation_model()` print
  readable summaries. Package plots share `theme_seventy3()`.
* README now includes a column glossary and a complete offline sample workflow.
* Plots share a band color palette, data-driven takeaway subtitles, and a
  cleaner `theme_seventy3()`. `analyze_log()` now prints a short takeaway list.
* Space-weather downloads warn and return empty or `NA` results if a public
  source is unavailable.

# seventy3 0.2.0

* Recast the package as a tidyverse-friendly HF log toolkit: tibble outputs,
  pipe-friendly log-first APIs, and tidy analysis columns.
* Added `enrich_log()`, `analyze_log()`, and `fit_path_model()` for path,
  signal, novelty, and SNR-versus-distance modeling.
* Added `plot_distance_snr()`, `plot_snr_by_band()`,
  `plot_band_hour_heatmap()`, `plot_cumulative_discoveries()`, and
  `plot_bearing_distance()`.
* Empty Maidenhead grids are treated as missing; phone/CW RST codes are no
  longer treated as SNR.

# seventy3 0.1.0

* Initial release.
* Added `read_adif()` for length-based parsing of `.adi` logs (including
  WSJT-X headers, `APP_*` fields, embedded `"<"` and line breaks, UTF-8 text,
  and `qso_datetime` parsing in UTC).
* Added `grid_to_latlon()` and `qso_distance()` for vectorized Maidenhead grid
  locator conversion, haversine distance (km), and forward bearing (degrees).
* Added `summarize_log()` for basic log counts, date range, and band/mode
  breakdowns.
* Added `plot_qsos_by_band()`, `plot_qsos_by_hour()`, and `plot_qso_map()`
  (with optional `maps` dependency in `Suggests`).
* Added a fictitious 25-QSO sample log at `inst/extdata/sample.adi`.
