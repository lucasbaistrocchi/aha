# ==============================================================================
# mod_match_minutes.R -- match exposure (shown in the Match Analyzer tab)
# Exposure across the last N matches (compute_match_aggregate):
# 3 x 80 min = freshness problem,
# 3 x 30 min = match-fitness problem. Same table, opposite interventions.
# ==============================================================================

# UI: see mod_match_analyzer.R (Match Analyzer tab, namespace "minutes").
# Top-up prescriptions were removed in Dec 2026: the coach writes them.
mod_match_minutes_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    matches <- reactive({
      data()$gps |> filter(session_type == "match")
    })

    # ---- Longitudinal aggregate (last N matches) -----------------------------
    exposure <- reactive({
      compute_match_aggregate(data()$gps, n_matches = input$n_matches %||% 3)
    })

    # Stacked bars: minutes contributed by each match, one column per player.
    output$exposure_ui <- renderUI({
      n <- tryCatch(nrow(exposure()), error = function(e) 0)
      div(style = "overflow-x:auto",
          plotlyOutput(session$ns("exposure_plot"), height = "440px",
                       width = paste0(max(680, n * 34), "px")))
    })

    output$exposure_plot <- renderPlotly({
      n <- input$n_matches %||% 3
      match_dates <- matches() |>
        distinct(date) |> slice_max(date, n = n) |> pull(date) |> sort()

      d <- matches() |>
        filter(date %in% match_dates) |>
        mutate(match_lbl = format(date, "%b %d"))

      order_df <- exposure()

      p <- plot_ly()
      pal <- colorRampPalette(c(AMS_COLORS$primary, AMS_COLORS$gold))(length(match_dates))
      for (i in seq_along(match_dates)) {
        di <- d |> filter(date == match_dates[i])
        p <- p |> add_bars(
          data = di,
          x = ~factor(athlete_name, levels = order_df$athlete_name),
          y = ~match_minutes,
          name = format(match_dates[i], "%b %d"),
          marker = list(color = pal[i],
                        line = list(color = "#0A0A0A", width = 1)))
      }
      p |> layout(
        barmode = "stack",
        xaxis = list(title = "", tickangle = -45, automargin = TRUE,
                     tickfont = list(size = 10)),
        yaxis = list(title = "Cumulative minutes", automargin = TRUE),
        legend = list(orientation = "h", y = -0.42, yanchor = "top", x = 0),
        shapes = list(list(
          type = "line", x0 = -0.5, x1 = nrow(order_df) - 0.5,
          y0 = 0.75 * length(match_dates) * THRESHOLDS$match_full_min,
          y1 = 0.75 * length(match_dates) * THRESHOLDS$match_full_min,
          line = list(dash = "dot", color = AMS_COLORS$red)))
      ) |>
        ams_plotly_layout(
          sprintf("Minutes across last %d matches (dotted = 75%% high-exposure line)",
                  length(match_dates)),
          margin_b = 160)
    })

    # ---- PDF: chronic match exposure ----------------------------------------
    output$export_exposure <- downloadHandler(
      filename = function()
        paste0("match-exposure-last", input$n_matches %||% 3, "-",
               Sys.Date(), ".pdf"),
      content = function(file) {
        d <- exposure()
        validate(need(nrow(d) > 0, "No match data."))
        has_h <- isTRUE(data()$has_hmld)

        # Right-aligned numerics end at their x; the trailing left-aligned
        # TIER must start early enough that "Moderate" still fits on-page.
        cols <- list(
          list(label = "ATHLETE",  x = 0.00, align = "left"),
          list(label = "GROUP",    x = 0.21, align = "left"),
          list(label = "APPS",     x = 0.42, align = "right"),
          list(label = "TOT MIN",  x = 0.51, align = "right"),
          list(label = "MEAN",     x = 0.58, align = "right"),
          list(label = "EXP %",    x = 0.66, align = "right"),
          list(label = "DIST",     x = 0.76, align = "right"),
          list(label = "HSR",      x = 0.84, align = "right"),
          list(label = "TIER",     x = 0.86, align = "left"))

        n0 <- function(x) if (is.na(x)) "-" else
          format(round(x), big.mark = ",")
        rows <- lapply(seq_len(nrow(d)), function(i) c(
          d$athlete_name[i], as.character(d$position_group[i]),
          as.character(d$matches_played[i]), n0(d$total_minutes[i]),
          n0(d$mean_minutes[i]), paste0(round(d$exposure_pct[i]), "%"),
          n0(d$total_distance[i]), n0(d$total_hsr[i]),
          sub(" exposure", "", d$exposure_tier[i])))

        # Exposure % and tier carry the on-screen colour meaning: red = high
        # (manage freshness), gold = low (match-fitness deficit).
        colour_fn <- function(i, j) {
          if (!j %in% c(6, 9)) return("#222222")
          p <- d$exposure_pct[i]
          if (p >= 75) "#C0392B" else if (p >= 40) "#1E8449" else "#B7950B"
        }

        grDevices::pdf(file, width = 8.5, height = 11)
        on.exit(grDevices::dev.off(), add = TRUE)
        pdf_table(
          title = "Chronic Match Exposure",
          subtitle = sprintf(
            "Last %d matches  |  %d athletes  |  >=75%% = manage freshness, <40%% = match-fitness deficit%s",
            input$n_matches %||% 3, nrow(d),
            if (has_h) "" else "  |  HMLD unavailable"),
          cols = cols, rows = rows, colour_fn = colour_fn)
      })

    output$exposure_table <- renderReactable({
      tbl <- exposure() |>
        transmute(
          Athlete = athlete_name, Group = position_group,
          Apps = matches_played,
          `Total min` = round(total_minutes),
          `Mean min` = round(mean_minutes),
          `Exposure %` = round(exposure_pct),
          `Match dist (m)` = round(total_distance),
          `Match HSR (m)` = round(total_hsr),
          `Match HMLD (m)` = round(total_hmld),
          Contacts = round(total_contacts),
          Tier = exposure_tier
        )

      reactable(
        tbl, compact = TRUE, striped = TRUE, defaultPageSize = 25,
        defaultColDef = colDef(format = colFormat(separators = TRUE)),
        columns = list(
          `Exposure %` = colDef(
            cell = function(value) sprintf("%d%%", value),
            style = function(value) {
              col <- if (value >= 75) AMS_COLORS$red
                     else if (value >= 40) AMS_COLORS$primary
                     else AMS_COLORS$gold
              list(color = col, fontWeight = 700)
            }),
          Tier = colDef(cell = function(value) {
            col <- switch(value,
                          "High exposure" = AMS_COLORS$red,
                          "Moderate exposure" = AMS_COLORS$primary,
                          AMS_COLORS$gold)
            status_badge(col, value)
          }, width = 150)
        ),
        theme = ams_react_theme
      )
    })
  })
}
