.seventy3_ink <- "#0f172a"
.seventy3_slate <- "#475569"
.seventy3_blue <- "#1d4ed8"
.seventy3_sky <- "#93c5fd"
.seventy3_accent <- "#c2410c"
.seventy3_gold <- "#d97706"
.seventy3_violet <- "#7c3aed"

.band_palette <- c(
  "160M" = "#7c2d12",
  "80M" = "#9a3412",
  "60M" = "#c2410c",
  "40M" = "#ea580c",
  "30M" = "#ca8a04",
  "20M" = "#2563eb",
  "17M" = "#0891b2",
  "15M" = "#0f766e",
  "12M" = "#4d7c0f",
  "10M" = "#65a30d",
  "6M" = "#7c3aed",
  "2M" = "#6d28d9",
  "70CM" = "#475569"
)

.band_colors <- function(bands) {
  bands <- unique(as.character(bands))
  bands <- bands[!is.na(bands) & nzchar(bands)]
  known <- intersect(names(.band_palette), bands)
  extra <- setdiff(bands, names(.band_palette))
  cols <- .band_palette[known]
  if (length(extra) > 0L) {
    cols <- c(cols, stats::setNames(rep("#64748b", length(extra)), extra))
  }
  cols
}

.scale_color_band <- function() {
  ggplot2::scale_color_manual(
    values = .band_palette,
    drop = TRUE,
    na.value = "#94a3b8"
  )
}

.fmt_int <- function(x) {
  format(as.integer(round(x)), big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' A clean ggplot2 theme for seventy3 figures
#'
#' @param base_size Base font size.
#'
#' @return A `ggplot2` theme object.
#'
#' @export
#'
#' @examples
#' ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
#'   ggplot2::geom_point() +
#'   theme_seventy3()
theme_seventy3 <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.title = ggplot2::element_text(
        face = "bold",
        color = .seventy3_ink,
        size = ggplot2::rel(1.12),
        margin = ggplot2::margin(b = 4)
      ),
      plot.subtitle = ggplot2::element_text(
        color = .seventy3_slate,
        size = ggplot2::rel(0.92),
        margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        color = "#64748b",
        hjust = 0,
        size = ggplot2::rel(0.78)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      axis.title = ggplot2::element_text(color = "#334155"),
      axis.text = ggplot2::element_text(color = "#475569"),
      legend.position = "top",
      legend.title = ggplot2::element_text(color = "#334155"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#e2e8f0", linewidth = 0.4),
      strip.text = ggplot2::element_text(
        face = "bold",
        color = .seventy3_ink,
        hjust = 0
      ),
      plot.margin = ggplot2::margin(10, 12, 8, 10)
    )
}
