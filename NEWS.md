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
