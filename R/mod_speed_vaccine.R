# ==============================================================================
# mod_speed_vaccine.R -- Tab 4: Speed Vaccine
#
# Logic: sprinting >=90% of individual Vmax is the hamstring's tetanus shot.
# Regular near-max exposure conditions the tissue for the eccentric demands
# of late-swing; long gaps between doses are when hamstrings get "caught out"
# in matches. Cadence target: at least one exposure every 5-7 days.
# ==============================================================================

mod_speed_vaccine_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tab_header("Readiness", "Speed Vaccine",
               "Days since each athlete last hit 90% of their top speed. Top speed is their best logged, so a new PB raises the target automatically."),
    div(class = "kpi-grid",
        stat_card("Green: 5 days or less", textOutput(ns("n_green"), inline = TRUE),
                  "Exposed recently", tone = "lime", icon = icon("circle-check")),
        stat_card("Yellow: 6 to 7 days", textOutput(ns("n_yellow"), inline = TRUE),
                  "Due this session or next", tone = "gold",
                  icon = icon("triangle-exclamation")),
        stat_card("Red: more than 7 days", textOutput(ns("n_red"), inline = TRUE),
                  "Needs exposure today", tone = "red",
                  icon = icon("circle-exclamation"))),
    card(
      card_header("Days since last 90% Vmax exposure"),
      p(class = "tab-note mb-2",
        "Dots use the same traffic light as the table: green 5 days or
         less, gold 6 to 7, red more than 7 or never."),
      uiOutput(ns("no_speed_note")),
      uiOutput(ns("vaccine_plot_ui"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Exposure status"),
        reactableOutput(ns("vaccine_table"))
      ),
      card(
        card_header("Needs speed exposure today"),
        p(class = "tab-note",
          "Extended warm-up or post-session: 2-3 x 30-40 m build-to-fly
           sprints, full recovery (1 min per 10 m). Never chase Vmax under
           fatigue: that recreates the injury mechanism the vaccine is meant
           to prevent."),
        uiOutput(ns("needs_list"))
      )
    )
  )
}
mod_speed_vaccine_server <- function(id, vaccine, data = NULL) {
  moduleServer(id, function(input, output, session) {

    # Athletes with no usable speed reading are excluded from the traffic
    # light rather than shown as a misleading colour -- say so explicitly.
    output$no_speed_note <- renderUI({
      if (is.null(data)) return(NULL)
      g <- data()$gps
      no_speed <- g |>
        distinct(athlete_id, athlete_name, vmax) |>
        filter(is.na(vmax) | vmax <= 0)
      if (nrow(no_speed) == 0) return(NULL)
      p(class = "small mb-1", style = paste0("color:", AMS_COLORS$gold),
        sprintf("%d athlete%s excluded — no valid speed recorded yet: %s",
                nrow(no_speed), if (nrow(no_speed) == 1) "" else "s",
                paste(no_speed$athlete_name, collapse = ", ")))
    })

    output$n_green  <- renderText(as.character(sum(vaccine()$status == "Green")))
    output$n_yellow <- renderText(as.character(sum(vaccine()$status == "Yellow")))
    output$n_red    <- renderText(as.character(sum(vaccine()$status == "Red")))

    # --- Colour-coded bars, same categorisation as the table ----------------
    output$vaccine_plot_ui <- renderUI({
      n <- tryCatch(nrow(vaccine()), error = function(e) 0)
      div(style = "max-height:620px;overflow-y:auto",
          plotlyOutput(session$ns("vaccine_plot"),
                       height = bar_chart_height(n, px_per_row = 20)))
    })

    # Lollipop on the traffic-light zones: the zone each athlete sits in is
    # visible without reading a number, and the stem shows how far past it.
    output$vaccine_plot <- renderPlotly({
      v <- vaccine()
      validate(need(nrow(v) > 0, "No GPS data loaded."))

      # "Never exposed" has no numeric days-since; plot it just past the
      # worst real value so it reads as the most overdue, not as a gap.
      max_days <- suppressWarnings(max(v$days_since, na.rm = TRUE))
      if (!is.finite(max_days)) max_days <- THRESHOLDS$vaccine_yellow + 1
      never_at <- max_days + 2
      xmax <- max(never_at, THRESHOLDS$vaccine_yellow + 3) * 1.12
      g <- THRESHOLDS$vaccine_green + 0.5
      y <- THRESHOLDS$vaccine_yellow + 0.5

      d <- v |>
        mutate(
          plot_days = if_else(is.na(days_since), never_at,
                              as.numeric(days_since)),
          dot_col = case_when(
            status == "Green"  ~ AMS_COLORS$primary,
            status == "Yellow" ~ AMS_COLORS$gold,
            TRUE               ~ "#FF6B6F"),
          lbl = if_else(is.na(days_since), "never",
                        paste0(days_since, "d"))
        ) |>
        arrange(plot_days)   # most recently exposed at the bottom
      d$athlete_f <- factor(d$athlete_name, levels = d$athlete_name)

      plot_ly(d, y = ~athlete_f) |>
        add_segments(x = 0, xend = ~plot_days, yend = ~athlete_f,
                     line = list(color = "#2E2E2E", width = 3),
                     showlegend = FALSE, hoverinfo = "skip") |>
        add_trace(x = ~plot_days, type = "scatter", mode = "markers+text",
                  marker = list(size = 13, color = ~dot_col,
                                line = list(color = "#070707", width = 2)),
                  text = ~lbl, textposition = "middle right",
                  textfont = list(color = "#C9C9C9", size = 11),
                  cliponaxis = FALSE, showlegend = FALSE,
                  hovertemplate = paste0("%{y}<br>%{text} since last dose",
                                         "<extra></extra>")) |>
        layout(
          xaxis = list(title = "Days since exposure", range = c(-0.8, xmax),
                       automargin = TRUE, zeroline = FALSE),
          yaxis = list(title = "", tickfont = list(size = 11),
                       automargin = TRUE, showgrid = FALSE),
          shapes = list(
            zone_rect(0, g, "rgba(170,255,0,0.06)", axis = "x"),
            zone_rect(g, y, "rgba(212,175,55,0.10)", axis = "x"),
            zone_rect(y, xmax, "rgba(229,72,77,0.09)", axis = "x")),
          annotations = list(
            zone_label("GREEN", g / 2, 1.02, AMS_COLORS$primary,
                       xref = "x", yref = "paper", xanchor = "center"),
            zone_label("GOLD", (g + y) / 2, 1.02, AMS_COLORS$gold,
                       xref = "x", yref = "paper", xanchor = "center"),
            zone_label("RED", (y + xmax) / 2, 1.02, "#FF6B6F",
                       xref = "x", yref = "paper", xanchor = "center"))
        ) |>
        ams_plotly_layout(NULL, margin_l = 150, margin_t = 36)
    })

    output$vaccine_table <- renderReactable({
      tbl <- vaccine() |>
        transmute(
          Athlete = athlete_name, Group = position_group,
          `Vmax (m/s)` = vmax,
          `Last ≥90% exposure` = format(last_exposure, "%b %d"),
          `Days since` = days_since,
          `Best % (window)` = round(best_recent_pct, 1),
          `Doses (28d)` = exposures_28d,
          Status = as.character(status)
        )

      reactable(
        tbl, compact = TRUE, striped = TRUE, defaultPageSize = 20,
        columns = list(
          Status = colDef(cell = function(value) {
            col <- switch(value, Green = AMS_COLORS$green,
                          Yellow = AMS_COLORS$yellow, AMS_COLORS$red)
            status_badge(col, value)
          }),
          `Days since` = colDef(cell = function(value) {
            if (is.na(value)) "never" else as.character(value)
          })
        ),
        theme = ams_react_theme
      )
    })

    output$needs_list <- renderUI({
      need <- vaccine() |> filter(status %in% c("Red", "Yellow"))
      if (nrow(need) == 0) return(p("Squad fully vaccinated — maintain cadence."))
      tags$ul(
        lapply(seq_len(nrow(need)), function(i) {
          r <- need[i, ]
          tags$li(
            strong(r$athlete_name), " — ",
            if (is.na(r$days_since)) "no exposure in window"
            else sprintf("%d days since last dose", r$days_since),
            sprintf(" (target: ≥%.1f m/s)",
                    r$vmax * THRESHOLDS$vmax_pct)
          )
        })
      )
    })
  })
}
