.html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

.plot_uri <- function(plot, width = 8.6, height = 5.2) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path), add = TRUE)
  ggplot2::ggsave(
    filename = path,
    plot = plot,
    width = width,
    height = height,
    dpi = 140,
    bg = "white"
  )
  raw <- readBin(path, what = "raw", n = file.info(path)$size)
  paste0("data:image/png;base64,", jsonlite::base64_enc(raw))
}

.dashboard_quality <- function(log) {
  snr <- if ("snr_rcvd" %in% names(log)) log$snr_rcvd else .parse_snr(log$rst_rcvd)
  n_snr <- sum(is.finite(snr))
  if (n_snr >= 8L) {
    return(list(values = snr, kind = "snr", label = "SNR", unit = "dB"))
  }
  rst <- if ("rst_rcvd" %in% names(log)) .parse_rst_strength(log$rst_rcvd) else rep(NA_real_, nrow(log))
  n_rst <- sum(is.finite(rst))
  if (n_rst >= 8L) {
    return(list(values = rst, kind = "rst", label = "RST strength", unit = "S-units"))
  }
  list(values = snr, kind = "none", label = "Call quality", unit = "")
}

.quality_log <- function(log, quality) {
  out <- log
  out$snr_rcvd <- quality$values
  out
}

.rewrite_quality_text <- function(text, quality) {
  if (is.null(text) || !identical(quality$kind, "rst")) {
    return(text)
  }
  text <- gsub("Received SNR changes", "RST strength changes", text, fixed = TRUE)
  text <- gsub("Received SNR", "RST strength", text, fixed = TRUE)
  text <- gsub("median SNR", "median RST strength", text, fixed = TRUE)
  text <- gsub("Highest median SNR", "Highest median RST strength", text, fixed = TRUE)
  text <- gsub("SNR", "RST", text, fixed = TRUE)
  text <- gsub(" dB", " S-units", text, fixed = TRUE)
  text
}

.relabel_quality_plot <- function(plot, quality, title = NULL) {
  if (!identical(quality$kind, "rst")) {
    return(plot)
  }
  plot + ggplot2::labs(
    title = if (is.null(title)) .rewrite_quality_text(plot$labels$title, quality) else title,
    subtitle = .rewrite_quality_text(plot$labels$subtitle, quality),
    y = "RST strength (S-units)",
    caption = "Phone/CW quality uses the S-digit from the RST report."
  )
}

.safe_plot <- function(expr) {
  tryCatch(suppressWarnings(expr), error = function(e) NULL)
}

.quality_varies <- function(quality) {
  vals <- quality$values[is.finite(quality$values)]
  length(unique(vals)) > 1L
}

.station_label <- function(log, my_grid = NULL) {
  call <- NULL
  if ("station_callsign" %in% names(log)) {
    calls <- unique(toupper(trimws(as.character(log$station_callsign))))
    calls <- calls[!is.na(calls) & nzchar(calls)]
    if (length(calls) == 1L) call <- calls
  }
  grid <- my_grid
  if (is.null(grid) && "my_gridsquare" %in% names(log)) {
    grids <- unique(toupper(trimws(as.character(log$my_gridsquare))))
    grids <- grids[!is.na(grids) & nzchar(grids)]
    if (length(grids) >= 1L) grid <- grids[1L]
  }
  paste(c(call, grid), collapse = " | ")
}

.fmt_num <- function(x, digits = 0L) {
  if (length(x) < 1L || !is.finite(x[1])) {
    return("-")
  }
  format(round(as.numeric(x[1]), digits), big.mark = ",", scientific = FALSE, trim = TRUE)
}

.dashboard_band_table <- function(log, quality) {
  if (!"band" %in% names(log) || nrow(log) == 0L) {
    return(data.frame())
  }
  bands <- .as_band_factor(log$band)
  rows <- lapply(levels(bands), function(b) {
    idx <- which(bands == b)
    calls <- if ("call" %in% names(log)) {
      unique(toupper(trimws(as.character(log$call[idx]))))
    } else {
      character(0L)
    }
    calls <- calls[!is.na(calls) & nzchar(calls)]
    dist <- log$distance_km[idx]
    dist <- dist[is.finite(dist)]
    hours <- if ("hour_utc" %in% names(log)) {
      unique(log$hour_utc[idx][is.finite(log$hour_utc[idx])])
    } else {
      integer(0L)
    }
    q <- quality$values[idx]
    q <- q[is.finite(q)]
    quality_col <- if (identical(quality$kind, "rst")) "Median RST" else "Median SNR"
    out <- data.frame(
      Band = b,
      QSOs = length(idx),
      Calls = length(calls),
      `Median km` = if (length(dist)) round(stats::median(dist)) else NA_real_,
      `Farthest km` = if (length(dist)) round(max(dist)) else NA_real_,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    out[[quality_col]] <- if (length(q)) round(stats::median(q), 1) else NA_real_
    out[["UTC hours"]] <- length(hours)
    out
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

.dashboard_farthest_table <- function(analysis, quality) {
  far <- analysis$farthest
  if (is.null(far) || nrow(far) == 0L) {
    return(data.frame())
  }
  log <- analysis$log
  key_far <- paste(far$qso_datetime, far$call)
  key_log <- paste(log$qso_datetime, log$call)
  idx <- match(key_far, key_log)

  when <- if ("qso_datetime" %in% names(far) && inherits(far$qso_datetime, "POSIXt")) {
    format(far$qso_datetime, "%Y-%m-%d %H:%M", tz = "UTC")
  } else if ("qso_datetime" %in% names(far)) {
    as.character(far$qso_datetime)
  } else {
    rep("-", nrow(far))
  }

  out <- data.frame(
    `UTC` = when,
    Call = if ("call" %in% names(far)) as.character(far$call) else "-",
    Band = if ("band" %in% names(far)) as.character(far$band) else "-",
    Mode = if ("mode" %in% names(far)) as.character(far$mode) else "-",
    Grid = if ("gridsquare" %in% names(far)) as.character(far$gridsquare) else "-",
    `km` = if ("distance_km" %in% names(far)) round(far$distance_km) else NA_real_,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (identical(quality$kind, "rst") && "rst_rcvd" %in% names(log)) {
    out$RST <- as.character(log$rst_rcvd[idx])
  } else if ("snr_rcvd" %in% names(far)) {
    out$SNR <- ifelse(is.finite(far$snr_rcvd), sprintf("%.0f dB", far$snr_rcvd), NA_character_)
  }
  out
}

.dashboard_insights <- function(analysis, quality, qlog) {
  log <- analysis$log
  lines <- analysis$takeaways
  if (is.null(lines)) lines <- character(0L)

  if (!is.null(analysis$bands) && nrow(analysis$bands) > 0L) {
    band_names <- as.character(analysis$bands$band)
    lines <- c(
      lines,
      sprintf(
        "This shack worked %s band%s: %s.",
        length(band_names),
        if (length(band_names) == 1L) "" else "s",
        paste(band_names, collapse = ", ")
      )
    )
    reach <- analysis$bands
    if ("median_distance_km" %in% names(reach) && any(is.finite(reach$median_distance_km))) {
      far_band <- reach[which.max(replace(reach$median_distance_km, !is.finite(reach$median_distance_km), -Inf)), ]
      lines <- c(
        lines,
        sprintf(
          "Longest typical reach is on %s, with a median path of %s km.",
          far_band$band[1],
          .fmt_int(far_band$median_distance_km[1])
        )
      )
    }
  }

  if ("hour_utc" %in% names(log) && any(is.finite(log$hour_utc))) {
    hours <- log$hour_utc[is.finite(log$hour_utc)]
    peak <- as.integer(names(sort(table(hours), decreasing = TRUE)[1]))
    lines <- c(
      lines,
      sprintf(
        "The station was active in %s UTC hours. The busiest hour is %02d UTC.",
        length(unique(hours)),
        peak
      )
    )
  }

  if ("mode" %in% names(log)) {
    modes <- toupper(trimws(as.character(log$mode)))
    modes <- modes[!is.na(modes) & nzchar(modes)]
    if (length(modes) > 0L) {
      tab <- sort(table(modes), decreasing = TRUE)
      top_mode <- names(tab)[1]
      share <- round(100 * as.numeric(tab[1]) / sum(tab))
      lines <- c(lines, sprintf("%s is the main mode (%s%% of QSOs).", top_mode, share))
    }
  }

  if ("range_class" %in% names(log)) {
    dx_n <- sum(log$range_class %in% "dx")
    local_n <- sum(log$range_class %in% "local")
    regional_n <- sum(log$range_class %in% "regional")
    if (dx_n + local_n + regional_n > 0L) {
      lines <- c(
        lines,
        sprintf(
          "Path mix: %s local, %s regional, and %s DX contacts at 2,000 km or farther.",
          .fmt_int(local_n),
          .fmt_int(regional_n),
          .fmt_int(dx_n)
        )
      )
    }
  }

  q <- quality$values
  if (sum(is.finite(q)) >= 8L) {
    lines <- c(
      lines,
      sprintf(
        "Median received %s is %.1f %s.",
        quality$label,
        stats::median(q, na.rm = TRUE),
        quality$unit
      )
    )
  }

  if (identical(quality$kind, "rst")) {
    fit <- tryCatch(
      suppressWarnings(fit_path_model(qlog, snr_col = "snr_rcvd", by_band = FALSE)),
      error = function(e) NULL
    )
    if (!is.null(fit) && is.finite(fit$slope_db_per_1000km[1])) {
      lines <- c(
        lines,
        sprintf(
          "RST strength changes %.2f S-units per 1,000 km (n = %s).",
          fit$slope_db_per_1000km[1],
          .fmt_int(fit$n[1])
        )
      )
    }
    lines <- c(lines, "Call quality is summarized from RST reports, not digital SNR.")
  }

  if (!is.null(analysis$conditions)) {
    cond <- analysis$conditions
    if (is.finite(cond$median_sfi[1])) {
      lines <- c(
        lines,
        sprintf(
          "Median solar flux on QSO days was %.0f; median Kp was %.1f.",
          cond$median_sfi[1],
          cond$median_kp[1]
        )
      )
    }
    if (is.finite(cond$quiet_qsos[1]) && is.finite(cond$unsettled_qsos[1])) {
      lines <- c(
        lines,
        sprintf(
          "%s QSOs were made while Kp was quiet (< 4); %s while Kp was unsettled or stormy.",
          .fmt_int(cond$quiet_qsos[1]),
          .fmt_int(cond$unsettled_qsos[1])
        )
      )
    }
  }

  unique(lines)
}

.metric_card <- function(label, value) {
  sprintf(
    "<div class='card'><div class='k'>%s</div><div class='v'>%s</div></div>",
    .html_escape(label),
    .html_escape(value)
  )
}

.plot_block <- function(title, uri, note = NULL) {
  if (is.null(uri)) return("")
  note_html <- if (is.null(note) || !nzchar(note)) "" else sprintf("<p class='note'>%s</p>", .html_escape(note))
  sprintf(
    "<section class='panel'><h2>%s</h2>%s<img src='%s' alt='%s'></section>",
    .html_escape(title),
    note_html,
    uri,
    .html_escape(title)
  )
}

.table_html <- function(df, cols = names(df)) {
  if (is.null(df) || nrow(df) == 0L) {
    return("<p class='note'>No rows to show.</p>")
  }
  cols <- intersect(cols, names(df))
  df <- df[, cols, drop = FALSE]
  head <- paste0("<th>", .html_escape(cols), "</th>", collapse = "")
  rows <- vapply(seq_len(nrow(df)), function(i) {
    cells <- vapply(cols, function(col) {
      val <- df[[col]][i]
      txt <- if (length(val) < 1L || is.na(val) || !nzchar(as.character(val))) {
        "-"
      } else if (is.numeric(val)) {
        .fmt_num(val, digits = if (abs(val - round(val)) < 1e-8) 0L else 1L)
      } else {
        as.character(val)
      }
      paste0("<td>", .html_escape(txt), "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  sprintf("<table><thead><tr>%s</tr></thead><tbody>%s</tbody></table>", head, paste(rows, collapse = ""))
}

.dashboard_css <- function() {
  "
  :root { --ink:#0f172a; --slate:#475569; --line:#e2e8f0; --bg:#f8fafc; --card:#ffffff; --blue:#1d4ed8; }
  * { box-sizing: border-box; }
  body { margin:0; font-family: 'Avenir Next', 'Segoe UI', sans-serif; color:var(--ink); background:var(--bg); }
  header { background:#0f172a; color:white; padding:28px 32px 24px; }
  header p { margin:8px 0 0; color:#cbd5e1; }
  main { max-width: 1120px; margin: 0 auto; padding: 24px 20px 48px; }
  h1 { margin:0; font-size: 28px; }
  h2 { margin:0 0 12px; font-size: 18px; }
  .cards { display:grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap:12px; margin: 18px 0 22px; }
  @media (max-width: 800px) { .cards { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
  .card { background:var(--card); border:1px solid var(--line); border-radius:12px; padding:14px 16px; }
  .k { color:var(--slate); font-size:12px; text-transform:uppercase; letter-spacing:.04em; }
  .v { font-size:22px; font-weight:700; margin-top:4px; }
  .panel { background:var(--card); border:1px solid var(--line); border-radius:14px; padding:18px; margin: 0 0 16px; }
  .insights li { margin: 0 0 8px; }
  img { width:100%; height:auto; border-radius:8px; }
  table { width:100%; border-collapse: collapse; font-size: 14px; }
  th, td { text-align:left; padding:8px 6px; border-bottom:1px solid var(--line); }
  th { color:var(--slate); font-weight:600; }
  .note { color:var(--slate); font-size:13px; }
  footer { color:var(--slate); font-size:12px; margin-top: 8px; }
  @media print { body { background:white; } .panel, .card { break-inside: avoid; } }
  "
}

#' Write a logbook dashboard HTML file
#'
#' Builds a self-contained HTML dashboard from a QSO log. The file can be
#' opened in a browser and summarizes shack capabilities: operating pattern,
#' reach, call quality, and space-weather context.
#'
#' @param log A QSO log, or a path to an ADIF file.
#' @param file Output HTML path.
#' @param my_grid Optional home Maidenhead locator.
#' @param space_weather Optional space-weather table. If `NULL`, the dashboard
#'   tries [join_space_weather()]. A failed download leaves the condition
#'   section out.
#' @param open Logical; if `TRUE`, open the file in a browser.
#'
#' @return The output path, invisibly.
#'
#' @export
#'
#' @examples
#' out <- tempfile(fileext = ".html")
#' write_dashboard(
#'   sample_log(),
#'   file = out,
#'   my_grid = "EM10",
#'   space_weather = sample_space_weather(),
#'   open = FALSE
#' )
write_dashboard <- function(log, file = "seventy3_dashboard.html", my_grid = NULL,
                            space_weather = NULL, open = FALSE) {
  if (is.character(log) && length(log) == 1L && file.exists(log)) {
    log <- read_adif(log)
  }
  if (!is.data.frame(log)) {
    stop("`log` must be a data.frame or an ADIF file path.", call. = FALSE)
  }

  log <- enrich_log(log, my_grid = my_grid)
  if (!all(c("sfi", "kp") %in% names(log))) {
    log <- tryCatch(
      join_space_weather(log, space_weather = space_weather),
      error = function(e) log
    )
  }

  analysis <- analyze_log(log, my_grid = my_grid)
  quality <- .dashboard_quality(analysis$log)
  qlog <- .quality_log(analysis$log, quality)
  insights <- .dashboard_insights(analysis, quality, qlog)
  band_table <- .dashboard_band_table(analysis$log, quality)
  farthest_table <- .dashboard_farthest_table(analysis, quality)

  station <- .station_label(analysis$log, my_grid)
  ov <- analysis$overview
  date_txt <- if (!is.na(ov$first_qso_date)) {
    sprintf("%s to %s", ov$first_qso_date, ov$last_qso_date)
  } else {
    "dates unavailable"
  }

  dx_n <- if ("range_class" %in% names(analysis$log)) {
    sum(analysis$log$range_class %in% "dx")
  } else {
    NA_integer_
  }
  cond <- analysis$conditions

  cards <- paste(
    .metric_card("QSOs", .fmt_int(ov$total_qsos)),
    .metric_card("Unique calls", if (is.na(ov$unique_calls)) "-" else .fmt_int(ov$unique_calls)),
    .metric_card("Unique grids", .fmt_int(analysis$coverage$value[analysis$coverage$metric == "unique_grids"])),
    .metric_card("Bands", .fmt_int(nrow(band_table))),
    .metric_card("Median path", if (is.finite(analysis$distance_km$median[1])) paste(.fmt_int(analysis$distance_km$median[1]), "km") else "-"),
    .metric_card("Farthest", if (nrow(analysis$farthest) > 0L) paste(.fmt_int(analysis$farthest$distance_km[1]), "km") else "-"),
    .metric_card("DX QSOs", if (is.finite(dx_n)) .fmt_int(dx_n) else "-"),
    .metric_card(
      quality$label,
      if (sum(is.finite(quality$values)) > 0L) {
        sprintf("%.1f %s", stats::median(quality$values, na.rm = TRUE), quality$unit)
      } else {
        "-"
      }
    ),
    .metric_card(
      "Median SFI",
      if (!is.null(cond) && is.finite(cond$median_sfi[1])) sprintf("%.0f", cond$median_sfi[1]) else "-"
    ),
    .metric_card(
      "Median Kp",
      if (!is.null(cond) && is.finite(cond$median_kp[1])) sprintf("%.1f", cond$median_kp[1]) else "-"
    ),
    sep = "\n"
  )

  plots <- list()
  plots[["hour"]] <- .safe_plot(.plot_uri(plot_qsos_by_hour(analysis$log), 8.8, 4.8))
  plots[["band_hour"]] <- .safe_plot(.plot_uri(plot_band_hour_heatmap(analysis$log), 9.2, 4.4))
  if (nrow(band_table) > 1L) {
    plots[["band"]] <- .safe_plot(.plot_uri(plot_qsos_by_band(analysis$log), 8.4, 4.8))
  }
  plots[["discoveries"]] <- .safe_plot(.plot_uri(plot_cumulative_discoveries(analysis$log, my_grid = my_grid), 8.8, 5.0))
  plots[["bearing"]] <- .safe_plot(.plot_uri(plot_bearing_distance(analysis$log, my_grid = my_grid), 7.2, 6.4))
  if (requireNamespace("maps", quietly = TRUE)) {
    plots[["map"]] <- .safe_plot(.plot_uri(
      suppressMessages(plot_qso_map(analysis$log, my_grid = my_grid)),
      9.6, 5.4
    ))
  }

  if (!identical(quality$kind, "none")) {
    trend <- .quality_varies(quality)
    plots[["distance"]] <- .safe_plot({
      dist_plot <- plot_distance_snr(qlog, my_grid = my_grid, snr_col = "snr_rcvd", trend = trend)
      .plot_uri(.relabel_quality_plot(dist_plot, quality, "Distance vs. Call Quality"), 8.8, 5.4)
    })
    plots[["path"]] <- .safe_plot({
      path_plot <- plot_snr_by_path(qlog, my_grid = my_grid, snr_col = "snr_rcvd")
      .plot_uri(.relabel_quality_plot(path_plot, quality, "Call Quality by Path Class"), 8.6, 5.3)
    })
    plots[["solar"]] <- .safe_plot({
      solar_plot <- plot_snr_by_solar(qlog, my_grid = my_grid, snr_col = "snr_rcvd")
      .plot_uri(.relabel_quality_plot(solar_plot, quality, "Call Quality vs. Path Solar Elevation"), 8.8, 5.3)
    })
    if (nrow(band_table) > 1L) {
      plots[["band_quality"]] <- .safe_plot({
        band_q <- plot_snr_by_band(qlog, snr_col = "snr_rcvd")
        .plot_uri(.relabel_quality_plot(band_q, quality, "Call Quality by Band"), 8.4, 5.0)
      })
    }
  }

  timeline_note <- NULL
  if (all(c("sfi", "kp") %in% names(analysis$log)) && any(is.finite(analysis$log$sfi))) {
    timeline_log <- analysis$log
    timeline_sw <- space_weather
    if ("qso_date" %in% names(timeline_log) && any(!is.na(timeline_log$qso_date))) {
      span <- as.integer(diff(range(timeline_log$qso_date, na.rm = TRUE)))
      if (!is.na(span) && span > 120L) {
        cut <- max(timeline_log$qso_date, na.rm = TRUE) - 120
        timeline_log <- timeline_log[!is.na(timeline_log$qso_date) & timeline_log$qso_date >= cut, ]
        if (!is.null(timeline_sw) && "date" %in% names(timeline_sw)) {
          timeline_sw <- timeline_sw[as.Date(timeline_sw$date) >= cut, ]
        }
        timeline_note <- "Showing the most recent 120 days so daily solar flux and Kp stay readable."
      }
    }
    plots[["timeline"]] <- .safe_plot(.plot_uri(plot_conditions_timeline(timeline_log, timeline_sw), 9.2, 7.0))
    if (!identical(quality$kind, "none") && any(is.finite(qlog$kp))) {
      plots[["kp"]] <- .safe_plot({
        kp_plot <- plot_snr_by_kp(qlog, snr_col = "snr_rcvd")
        .plot_uri(.relabel_quality_plot(kp_plot, quality, "Call Quality vs. Planetary Kp"), 8.6, 5.3)
      })
    }
  }

  insight_html <- paste0("<li>", .html_escape(insights), "</li>", collapse = "\n")

  html <- paste0(
    "<!DOCTYPE html>\n<html lang='en'><head><meta charset='utf-8'>",
    "<meta name='viewport' content='width=device-width, initial-scale=1'>",
    "<title>seventy3 logbook dashboard</title><style>", .dashboard_css(), "</style></head><body>",
    "<header><h1>Logbook dashboard</h1><p>",
    .html_escape(if (nzchar(station)) station else "Amateur radio log"),
    " | ", .html_escape(date_txt),
    "</p></header><main>",
    "<div class='cards'>", cards, "</div>",
    "<section class='panel'><h2>Shack insights</h2><ul class='insights'>", insight_html, "</ul>",
    "<p class='note'>These notes describe this station log. They are not a propagation forecast.</p></section>",
    .plot_block("When the station is on the air", plots[["hour"]]),
    .plot_block("Band openings by UTC hour", plots[["band_hour"]]),
    .plot_block("Activity by band", plots[["band"]]),
    .plot_block("Where the contacts are", plots[["map"]]),
    .plot_block("Bearing and distance", plots[["bearing"]]),
    .plot_block("Discovery over time", plots[["discoveries"]]),
    .plot_block("Call quality versus distance", plots[["distance"]]),
    .plot_block("Call quality by path class", plots[["path"]]),
    .plot_block("Call quality versus solar elevation", plots[["solar"]]),
    .plot_block("Call quality by band", plots[["band_quality"]]),
    .plot_block("Activity and space weather", plots[["timeline"]], timeline_note),
    .plot_block("Call quality versus Kp", plots[["kp"]]),
    "<section class='panel'><h2>Band capabilities</h2>",
    .table_html(band_table),
    "</section>",
    "<section class='panel'><h2>Farthest contacts</h2>",
    .table_html(farthest_table),
    "</section>",
    "<footer>Generated by seventy3. Solar flux: Natural Resources Canada. Kp: GFZ Potsdam.</footer>",
    "</main></body></html>"
  )

  writeLines(html, file, useBytes = TRUE)
  if (isTRUE(open)) {
    utils::browseURL(normalizePath(file, mustWork = TRUE))
  }
  invisible(normalizePath(file, mustWork = TRUE))
}
