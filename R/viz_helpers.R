# ==============================================================================
# viz_helpers.R -- shared chart pieces for the Dec 2026 redesign
# Used by Match Day, Speed Vaccine, Longitudinal, Wellness and Individual.
# ==============================================================================

# Plotly rectangle in data units on one axis, full span of the other.
# axis = "y": horizontal band from lo to hi (full width).
# axis = "x": vertical band from lo to hi (full height).
zone_rect <- function(lo, hi, fill, axis = "y") {
  if (axis == "y")
    list(type = "rect", xref = "paper", x0 = 0, x1 = 1, yref = "y",
         y0 = lo, y1 = hi, fillcolor = fill, line = list(width = 0),
         layer = "below")
  else
    list(type = "rect", yref = "paper", y0 = 0, y1 = 1, xref = "x",
         x0 = lo, x1 = hi, fillcolor = fill, line = list(width = 0),
         layer = "below")
}

zone_label <- function(text, x, y, colour, xref = "paper", yref = "y",
                       xanchor = "right") {
  list(text = text, x = x, y = y, xref = xref, yref = yref,
       xanchor = xanchor, yanchor = "middle", showarrow = FALSE,
       font = list(family = "Barlow Condensed", size = 11, color = colour))
}

# Colour scale for "% of benchmark" tiles: muted red well under, gold
# approaching, lime at/above. Every stop is light enough for black text.
# Domain 40-140%: 75% -> 0.35, 90% -> 0.5, 100% -> 0.6.
PCT_BENCH_SCALE <- list(
  c(0,    "#B8474B"),
  c(0.35, "#D4AF37"),
  c(0.5,  "#C9D94A"),
  c(0.6,  "#AAFF00"),
  c(1,    "#DDFF99")
)

# Readiness over time: area under the line, the athlete's own normal range
# (mean +/- 1 SD of the window) as a band, and red dots on z-flag days.
readiness_trend_plot <- function(d, title = NULL) {
  m <- mean(d$readiness, na.rm = TRUE)
  s <- sd(d$readiness, na.rm = TRUE)
  if (!is.finite(s)) s <- 0
  flagged <- d |> dplyr::filter(z_flag)

  p <- plot_ly(d, x = ~date) |>
    add_ribbons(ymin = max(0, m - s), ymax = min(100, m + s),
                name = "Normal range (mean +/- 1 SD)",
                fillcolor = "rgba(255,255,255,0.06)",
                line = list(width = 0), hoverinfo = "skip") |>
    add_lines(y = ~readiness, name = "Readiness %",
              line = list(color = AMS_COLORS$primary, width = 3,
                          shape = "spline", smoothing = 0.6),
              fill = "tozeroy", fillcolor = "rgba(170,255,0,0.10)",
              hovertemplate = "%{x|%b %d}: %{y:.0f}%<extra></extra>")
  if (nrow(flagged))
    p <- p |> add_markers(data = flagged, x = ~date, y = ~readiness,
                          name = "Z-flag (z < -1.5)",
                          marker = list(size = 12, color = AMS_COLORS$red,
                                        line = list(color = "#070707",
                                                    width = 2)),
                          hovertemplate = "%{x|%b %d}: %{y:.0f}% (flag)<extra></extra>")
  p |>
    layout(yaxis = list(title = "Readiness %", range = c(0, 100),
                        automargin = TRUE),
           xaxis = list(title = "", automargin = TRUE),
           shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                              y0 = m, y1 = m,
                              line = list(dash = "dot", color = "#6A6A6A",
                                          width = 1))),
           legend = list(orientation = "h", y = -0.14, yanchor = "top",
                         x = 0)) |>
    ams_plotly_layout(title, hovermode = "x unified", margin_b = 70,
                      margin_t = if (is.null(title)) 20 else 56)
}

# Progress ring (SVG) for a % value. Ring fills to 100%; above that the arc
# is full and the number carries the overshoot.
svg_ring <- function(pct, label, sub = NULL, size = 112) {
  v <- if (is.finite(pct)) pct else 0
  # Same thresholds as the benchmark table beside it: lime at 100%+,
  # white 80-99%, gold under 80%.
  col <- if (v >= 100) AMS_COLORS$primary
         else if (v >= 80) AMS_COLORS$ink else AMS_COLORS$gold
  r <- 50; circ <- 2 * pi * r
  frac <- max(0, min(1, v / 100))
  div(class = "ring-cell",
      HTML(sprintf(paste0(
        '<svg width="%1$d" height="%1$d" viewBox="0 0 120 120" role="img" ',
        'aria-label="%2$s %3$s"><circle cx="60" cy="60" r="%4$d" fill="none" ',
        'stroke="#232323" stroke-width="10"></circle><circle cx="60" cy="60" ',
        'r="%4$d" fill="none" stroke="%5$s" stroke-width="10" ',
        'stroke-linecap="round" stroke-dasharray="%6$.1f" ',
        'stroke-dashoffset="%7$.1f" transform="rotate(-90 60 60)"></circle>',
        '<text x="60" y="69" text-anchor="middle" fill="%5$s" ',
        'style="font-family:\'Bebas Neue\';font-size:30px">%3$s</text></svg>'),
        size, label, if (is.finite(pct)) sprintf("%.0f%%", pct) else "-",
        r, col, circ, circ * (1 - frac))),
      div(class = "ring-lbl", label),
      if (!is.null(sub)) div(class = "ring-sub", sub))
}

# ACWR over time on three zones: under-loaded (< 0.8), the 0.8-1.5 range,
# spike (> 1.5). Daily load sits faded behind on a second axis; days outside
# the range get a dot. `d` needs date, daily_load, acwr.
acwr_zone_plot <- function(d, title = NULL) {
  lo <- THRESHOLDS$acwr_low; hi <- THRESHOLDS$acwr_high
  out <- d |> dplyr::filter(!is.na(acwr), acwr < lo | acwr > hi) |>
    dplyr::mutate(col = dplyr::if_else(acwr > hi, "#FF6B6F", "#7F93B0"))
  ytop <- max(2.2, suppressWarnings(max(d$acwr, na.rm = TRUE)) + 0.1)

  p <- plot_ly(d, x = ~date) |>
    add_bars(y = ~daily_load, name = "Daily load", yaxis = "y2",
             marker = list(color = "rgba(237,237,237,0.10)"),
             hovertemplate = "%{x|%b %d}: %{y:,.0f}<extra></extra>") |>
    add_lines(y = ~acwr, name = "EWMA ACWR",
              line = list(color = AMS_COLORS$primary, width = 3,
                          shape = "spline", smoothing = 0.5),
              hovertemplate = "ACWR %{y:.2f}<extra></extra>")
  if (nrow(out))
    p <- p |> add_markers(data = out, x = ~date, y = ~acwr,
                          name = "Outside 0.8-1.5",
                          marker = list(size = 9, color = ~col,
                                        line = list(color = "#070707",
                                                    width = 1.5)),
                          hoverinfo = "skip")
  p |>
    layout(
      yaxis  = list(title = "ACWR", range = c(0, ytop), automargin = TRUE),
      yaxis2 = list(title = "Daily load", side = "right", overlaying = "y",
                    showgrid = FALSE, automargin = TRUE),
      legend = list(orientation = "h", y = -0.16, yanchor = "top", x = 0),
      xaxis  = list(title = "", automargin = TRUE),
      shapes = list(zone_rect(0, lo, "rgba(127,147,176,0.08)"),
                    zone_rect(lo, hi, "rgba(170,255,0,0.06)"),
                    zone_rect(hi, ytop, "rgba(229,72,77,0.08)")),
      annotations = list(
        zone_label("SPIKE", 0.995, (hi + ytop) / 2, "#FF6B6F"),
        zone_label("0.8 TO 1.5", 0.995, (lo + hi) / 2, AMS_COLORS$primary),
        zone_label("UNDER-LOADED", 0.995, lo / 2, "#7F93B0"))
    ) |>
    ams_plotly_layout(title, hovermode = "x unified", margin_b = 90,
                      margin_l = 64, margin_r = 110)
}
