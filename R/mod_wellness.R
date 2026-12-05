# ==============================================================================
# mod_wellness.R -- Tab 8: Full Wellness Dashboard
#
# Live Form metrics: Sleep Quantity (h), Sleep Quality (1-10), Energy (1-10),
# Soreness (1-10, higher = worse), Stress (1-10, higher = worse), plus
# ache/pain reports. Composite readiness inverts the negative items; z-scores
# are within-athlete over a rolling 21-day window.
# ==============================================================================

mod_wellness_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tab_header("Readiness", "Wellness",
               "Daily form responses and readiness, judged against each athlete's own normal."),
    toolbar(
      dateInput(ns("day"), "Squad snapshot date", value = Sys.Date(),
                width = "190px"),
      selectInput(ns("athlete"), "Athlete trend", choices = NULL,
                  width = "220px"),
      note = "Z-scores compare each athlete with their own previous 21 days, not with the squad. Soreness and stress are 'higher = worse'; cell colours account for direction."
    ),
    card(
      card_header("Squad snapshot: daily wellness and readiness"),
      reactableOutput(ns("squad_table"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Individual readiness trend (21 days)"),
        plotlyOutput(ns("trend_plot"), height = "340px")
      ),
      card(
        card_header("Yesterday's PlayerLoad vs today's readiness"),
        plotlyOutput(ns("load_response_plot"), height = "340px")
      )
    )
  )
}
mod_wellness_server <- function(id, data, wellness_scored) {
  moduleServer(id, function(input, output, session) {

    observeEvent(data(), {
      updateSelectInput(session, "athlete",
                        choices = sort(unique(data()$wellness$athlete_name)))
      updateDateInput(session, "day", value = max(data()$wellness$date),
                      min = min(data()$wellness$date),
                      max = max(data()$wellness$date))
    })

    output$squad_table <- renderReactable({
      req(input$day)
      snap <- wellness_scored() |>
        filter(date == input$day) |>
        transmute(Athlete = athlete_name,
                  `Sleep (h)` = sleep_quantity,
                  Quality = sleep_quality, Energy = energy,
                  Soreness = soreness, Stress = stress,
                  Reported = if_else(injury_flag, aches, "—"),
                  `Readiness %` = round(readiness),
                  `Z (21d)` = round(readiness_z, 2)) |>
        arrange(`Z (21d)`)

      validate(need(nrow(snap) > 0, "No submissions for this date."))

      # Direction-aware dark-mode washes: lime = good, gold = middling,
      # red = concern.
      wash <- list(good = "rgba(170,255,0,0.18)",
                   mid  = "rgba(212,175,55,0.25)",
                   bad  = "rgba(229,72,77,0.30)")
      pos_col <- colDef(style = function(value) {   # higher = better
        col <- if (is.na(value)) NULL
               else if (value >= 7) wash$good
               else if (value >= 4) wash$mid else wash$bad
        list(background = col)
      }, width = 84)
      neg_col <- colDef(style = function(value) {   # higher = worse
        col <- if (is.na(value)) NULL
               else if (value <= 3) wash$good
               else if (value <= 6) wash$mid else wash$bad
        list(background = col)
      }, width = 84)
      hrs_col <- colDef(style = function(value) {
        col <- if (is.na(value)) NULL
               else if (value >= 8) wash$good
               else if (value >= 6.5) wash$mid else wash$bad
        list(background = col)
      }, width = 90)

      reactable(
        snap, compact = TRUE, defaultPageSize = 30,
        columns = list(
          `Sleep (h)` = hrs_col,
          Quality = pos_col, Energy = pos_col,
          Soreness = neg_col, Stress = neg_col,
          Reported = colDef(style = function(value) {
            if (!is.null(value) && value != "—")
              list(color = AMS_COLORS$red, fontWeight = 700)
          }, minWidth = 120),
          `Z (21d)` = colDef(style = function(value) {
            list(fontWeight = 700,
                 color = if (!is.na(value) && value < THRESHOLDS$wellness_z_flag)
                   AMS_COLORS$red else NULL)
          })
        ),
        theme = ams_react_theme
      )
    })

    output$trend_plot <- renderPlotly({
      req(input$athlete)
      d <- wellness_scored() |>
        filter(athlete_name == input$athlete,
               date > max(date) - 21)
      validate(need(nrow(d) > 0, "No data for this athlete."))
      readiness_trend_plot(d, paste("Readiness:", input$athlete))
    })

    # Dose-response: high load yesterday + low readiness today (bottom-right
    # quadrant) = poor tolerance -> candidates for modification. Note: only
    # athletes present in BOTH the GPS roster and the Form appear with a
    # non-zero x value.
    output$load_response_plot <- renderPlotly({
      req(input$day)
      # PlayerLoad when the source provides it, distance otherwise.
      load_col <- if (isTRUE(data()$has_load)) "player_load" else "distance"
      load_lbl <- if (load_col == "player_load")
        "Yesterday's PlayerLoad (AU)" else "Yesterday's Distance (m)"
      yesterday_load <- data()$gps |>
        filter(date == input$day - 1) |>
        group_by(athlete_id) |>
        summarise(pl_yday = sum(.data[[load_col]], na.rm = TRUE),
                  .groups = "drop")

      d <- wellness_scored() |>
        filter(date == input$day) |>
        left_join(yesterday_load, by = "athlete_id") |>
        mutate(pl_yday = coalesce(pl_yday, 0))

      validate(need(nrow(d) > 0, "No submissions for this date."))

      # Quadrants split at readiness 70% and the squad's median load
      # yesterday (among athletes who trained). Bottom-right = high load,
      # low readiness: the athletes to modify today.
      loaded <- d$pl_yday[d$pl_yday > 0]
      x_mid  <- if (length(loaded)) median(loaded) else 0
      x_max  <- max(d$pl_yday) * 1.08 + 1
      watch  <- d |> filter(pl_yday >= x_mid, readiness < 70 | z_flag)

      p <- plot_ly(d, x = ~pl_yday, y = ~readiness, type = "scatter",
                   mode = "markers", text = ~athlete_name,
                   hovertemplate = "%{text}<br>Load %{x:,.0f}, readiness %{y:.0f}%<extra></extra>",
                   marker = list(size = 12,
                                 color = ~if_else(z_flag, AMS_COLORS$red,
                                                  AMS_COLORS$primary),
                                 opacity = 0.9,
                                 line = list(color = "#070707", width = 1.5)))
      if (nrow(watch))
        p <- p |> add_text(data = watch, x = ~pl_yday, y = ~readiness,
                           text = ~athlete_name, textposition = "bottom center",
                           textfont = list(color = "#FF8A8D", size = 11),
                           hoverinfo = "skip", inherit = FALSE,
                           showlegend = FALSE)
      p |>
        layout(
          xaxis = list(title = load_lbl, range = c(0, x_max),
                       automargin = TRUE),
          yaxis = list(title = "Today's readiness %", range = c(0, 100),
                       automargin = TRUE),
          showlegend = FALSE,
          shapes = list(
            list(type = "rect", xref = "x", yref = "y", x0 = x_mid, x1 = x_max,
                 y0 = 0, y1 = 70, fillcolor = "rgba(229,72,77,0.09)",
                 line = list(width = 0), layer = "below"),
            list(type = "rect", xref = "x", yref = "y", x0 = x_mid, x1 = x_max,
                 y0 = 70, y1 = 100, fillcolor = "rgba(170,255,0,0.05)",
                 line = list(width = 0), layer = "below"),
            list(type = "line", x0 = 0, x1 = x_max, y0 = 70, y1 = 70,
                 line = list(dash = "dot", color = "#4A4A4A")),
            list(type = "line", x0 = x_mid, x1 = x_mid, y0 = 0, y1 = 100,
                 line = list(dash = "dot", color = "#4A4A4A"))),
          annotations = list(
            zone_label("WATCH: HIGH LOAD, LOW READINESS", 0.99, 6, "#FF6B6F"),
            zone_label("COPING WELL", 0.99, 96, AMS_COLORS$primary))
        ) |>
        ams_plotly_layout("Load tolerance map")
    })
  })
}
