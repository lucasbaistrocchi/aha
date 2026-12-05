# ==============================================================================
# mod_weekly_load.R -- Tab 2: Weekly Load vs Pre-Season Forecast
#
# No manual targets: forecasted weekly load per position group comes straight
# from the coaches' master database workbook --
#   forecast = Target Match Load x pre-season week multiplier.
# One gauge per position group (distance progress vs forecast), plus a full
# metric breakdown table and per-athlete detail.
# ==============================================================================

mod_weekly_load_ui <- function(id, compact = FALSE) {
  ns <- NS(id)
  # compact = TRUE: just the filters and the two tables, for the Load
  # Management Hub's Detail section.
  if (compact) return(tagList(
    toolbar(
      selectInput(ns("phase"), "Phase",
                  choices = c("Pre-season" = "pre", "In-season" = "in"),
                  width = "170px"),
      selectInput(ns("pre_week"), "Week", choices = NULL, width = "300px"),
      div(class = "toolbar-context", uiOutput(ns("week_context")))),
    card(
      card_header(head_row("Group breakdown", span(class = "hdr-note", "accumulated vs forecast"))),
      reactableOutput(ns("group_table"))),
    card(
      card_header(head_row("Athlete detail", span(class = "hdr-note", "% of group forecast"))),
      reactableOutput(ns("athlete_table")))
  ))
  tagList(
    tab_header("Load", "Weekly Load",
               "Each group's accumulated load against this week's forecast: Target Match Load x the week's multiplier, per metric."),
    toolbar(
      selectInput(ns("phase"), "Phase",
                  choices = c("Pre-season" = "pre", "In-season" = "in"),
                  width = "170px"),
      selectInput(ns("pre_week"), "Week", choices = NULL, width = "300px"),
      div(class = "toolbar-context", uiOutput(ns("week_context"))),
      note = "Weeks run Monday to Sunday: pre-season from 10 Aug 2026, in-season from 21 Sep 2026. In-season multipliers differ by metric (a normal week is x2.65 TD but x2.99 A+D), so each metric carries its own target."
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Progress vs forecast by group"),
        uiOutput(ns("gauge_ui"))
      ),
      card(
        card_header(head_row("Forecast per athlete", span(class = "hdr-note", "this week"))),
        reactableOutput(ns("forecast_table"))
      )
    ),
    card(
      card_header(head_row("Group breakdown", span(class = "hdr-note", "accumulated vs forecast"))),
      p(class = "tab-note mb-2",
        sprintf(paste("Group figures count only athletes who attended more",
                      "than %.0f%% of the week's sessions. Partial attendance",
                      "is an availability story, not a prescription one.",
                      "Everyone still appears in the athlete table below."),
                ATTENDANCE_MIN * 100)),
      reactableOutput(ns("group_table"))
    ),
    card(
      card_header(head_row("Athlete detail", span(class = "hdr-note", "% of group forecast"))),
      reactableOutput(ns("athlete_table"))
    )
  )
}
mod_weekly_load_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Week choices follow the selected phase, labelled with dates and focus
    # so the coaching intent ("PEAK - taper") is visible at the point of use.
    week_choices <- function(phase) {
      if (identical(phase, "in")) {
        setNames(seq_len(N_IN_WEEKS()),
                 sprintf("Week %d — %s (%s)", IN_SEASON_PLAN$week,
                         IN_SEASON_PLAN$dates, IN_SEASON_PLAN$focus))
      } else {
        setNames(seq_len(N_PRE_WEEKS()),
                 sprintf("Week %d — %s (x%.2f)", seq_len(N_PRE_WEEKS()),
                         format(PRESEASON_START +
                                  (seq_len(N_PRE_WEEKS()) - 1) * 7, "%b %d"),
                         WEEK_MULTIPLIERS))
      }
    }

    # Open on the phase and week containing today.
    observeEvent(TRUE, once = TRUE, {
      cur <- current_training_week()
      updateSelectInput(session, "phase", selected = cur$phase)
      updateSelectInput(session, "pre_week",
                        choices = week_choices(cur$phase),
                        selected = cur$week)
    })

    observeEvent(input$phase, {
      cur <- current_training_week()
      sel <- if (identical(input$phase, cur$phase)) cur$week else 1
      updateSelectInput(session, "pre_week",
                        choices = week_choices(input$phase), selected = sel)
    }, ignoreInit = TRUE)

    phase   <- reactive(input$phase %||% "pre")
    week_no <- reactive(as.integer(input$pre_week %||% 1))
    wk      <- reactive(training_week(phase(), week_no()))

    output$week_context <- renderUI({
      w <- wk()
      cur <- floor_date(Sys.Date(), "week", week_start = 1)
      tagList(
        p(class = "small mb-1",
          style = paste0("color:", AMS_COLORS$primary, ";font-weight:600"),
          sprintf("%s - %s%s", format(w$start, "%a %b %d"),
                  format(w$end, "%a %b %d"),
                  if (identical(as.Date(cur), as.Date(w$start)))
                    "  (current week)" else "")),
        if (identical(w$phase, "in"))
          p(class = "small mb-2", style = paste0("color:", AMS_COLORS$gold),
            sprintf("%s · %s · TOF %s", w$focus,
                    if (is.na(w$saturday)) "no fixture"
                    else paste("match", format(w$saturday, "%b %d")),
                    if (is.na(w$tof)) "n/a" else format(round(w$tof))))
      )
    })

    group_progress <- reactive(
      compute_group_progress(data()$gps, week_no(), phase = phase()))

    # Cohorts actually present in the current data.
    groups_in_data <- reactive({
      gp <- group_progress()
      as.character(gp$position_group)
    })

    output$forecast_table <- renderReactable({
      fc <- MATCH_BENCHMARKS |>
        filter(position_group %in% groups_in_data()) |>
        transmute(
          Cohort = position_group,
          `TD (m)` = round(bm_distance * wk()$m_td),
          `HMLD (m)` = round(bm_hmld * wk()$m_hmld),
          `HSR (m)` = round(bm_hsr * wk()$m_hsr),
          `A+D (n)` = round(bm_ad * wk()$m_ad)
        )
      if (!isTRUE(data()$has_hmld)) fc <- select(fc, -`HMLD (m)`)
      reactable(fc, compact = TRUE, defaultPageSize = 8,
                defaultColDef = colDef(format = colFormat(separators = TRUE)),
                theme = ams_react_theme)
    })

    # --- One gauge per position group (distance vs forecast) -----------------
    output$gauge_ui <- renderUI({
      n <- length(groups_in_data())
      rows <- ceiling(max(1, n) / 4)
      # Extra per-row height keeps gauge titles clear of the row above.
      plotlyOutput(ns("gauge_plot"), height = paste0(rows * 250 + 20, "px"))
    })

    output$gauge_plot <- renderPlotly({
      gp <- group_progress()
      n <- nrow(gp)
      validate(need(n > 0, "No GPS data loaded."))
      ncols <- min(n, 4)
      nrows <- ceiling(n / ncols)

      p <- plot_ly()
      for (i in seq_len(n)) {
        p <- p |> add_trace(
          type = "indicator", mode = "gauge+number",
          value = round(min(150, gp$pct_distance[i])),
          number = list(suffix = "%", font = list(color = AMS_COLORS$ink)),
          title = list(text = as.character(gp$position_group[i]),
                       font = list(size = 14, color = AMS_COLORS$ink)),
          domain = list(row = (i - 1) %/% ncols, column = (i - 1) %% ncols),
          gauge = list(
            axis = list(range = list(0, 150), tickcolor = AMS_COLORS$grey),
            bar = list(color = AMS_COLORS$primary),
            bgcolor = "#1A1A1A",
            borderwidth = 0,
            steps = list(
              list(range = c(0, 80),    color = "rgba(212,175,55,0.20)"),
              list(range = c(80, 110),  color = "rgba(170,255,0,0.15)"),
              list(range = c(110, 150), color = "rgba(229,72,77,0.25)")
            )
          )
        )
      }
      p |> layout(grid = list(rows = nrows, columns = ncols),
                  margin = list(t = 40, b = 10),
                  font = list(family = "Barlow", color = AMS_COLORS$ink),
                  paper_bgcolor = "rgba(0,0,0,0)") |>
        config(displaylogo = FALSE)
    })

    output$group_table <- renderReactable({
      gp <- group_progress() |>
        transmute(
          Cohort = as.character(position_group),
          Athletes = n_athletes,
          Excluded = n_excluded,
          `TD %` = pct_distance,   `TD rem (m)` = round(rem_distance),
          `HSR %` = pct_hsr,       `HSR rem (m)` = round(rem_hsr),
          `A+D %` = pct_ad,        `A+D rem (n)` = round(rem_ad),
          `HMLD %` = pct_hmld,     `HMLD rem (m)` = round(rem_hmld)
        )
      if (!isTRUE(data()$has_hmld)) gp <- select(gp, -starts_with("HMLD"))

      pct_col <- colDef(
        cell = function(value) sprintf("%.0f%%", value),
        style = function(value) {
          col <- if (is.na(value) || value < 70) AMS_COLORS$red
                 else if (value < 90) AMS_COLORS$gold
                 else AMS_COLORS$primary
          list(color = col, fontWeight = 700)
        }, width = 80)

      cols <- list(
        `TD %` = pct_col, `HSR %` = pct_col,
        `A+D %` = pct_col, `HMLD %` = pct_col,
        Excluded = colDef(width = 88, cell = function(value) {
          if (is.na(value) || value == 0) "—" else as.character(value)
        }, style = function(value) {
          if (!is.na(value) && value > 0)
            list(color = AMS_COLORS$gold, fontWeight = 700)
        }))
      reactable(
        gp, compact = TRUE, striped = TRUE, defaultPageSize = 8,
        defaultColDef = colDef(format = colFormat(separators = TRUE)),
        columns = cols[names(cols) %in% names(gp)],
        theme = ams_react_theme
      )
    })

    output$athlete_table <- renderReactable({
      w <- wk()
      win <- c(w$start, w$end)
      att <- compute_attendance(data()$gps, win)
      wd <- data()$gps |>
        filter(date >= win[1], date <= win[2]) |>
        group_by(athlete_id, athlete_name, position_group) |>
        summarise(distance = sum(distance, na.rm = TRUE),
                  hsr = sum(hsr_distance, na.rm = TRUE),
                  ad = sum(accels, na.rm = TRUE) + sum(decels, na.rm = TRUE),
                  hmld = sum(hmld, na.rm = TRUE),
                  .groups = "drop") |>
        left_join(MATCH_BENCHMARKS, by = "position_group") |>
        mutate(
          pct_td   = 100 * distance / (bm_distance * w$m_td),
          pct_hsr  = 100 * hsr / (bm_hsr * w$m_hsr),
          pct_ad   = 100 * ad / (bm_ad * w$m_ad),
          pct_hmld = 100 * hmld / (bm_hmld * w$m_hmld)
        ) |>
        left_join(att |> select(athlete_id, sessions_attended,
                                sessions_possible, attendance,
                                meets_attendance),
                  by = "athlete_id") |>
        arrange(pct_td) |>
        transmute(Athlete = athlete_name, Cohort = position_group,
                  Att = attendance * 100,
                  Sessions = paste0(sessions_attended, "/", sessions_possible),
                  `TD done (m)` = round(distance),
                  `TD %` = pct_td, `HSR %` = pct_hsr,
                  `A+D %` = pct_ad, `HMLD %` = pct_hmld,
                  .in_cohort = meets_attendance)
      if (!isTRUE(data()$has_hmld)) wd <- select(wd, -`HMLD %`)
      validate(need(nrow(wd) > 0,
                    "No sessions recorded in this pre-season week yet."))

      pct_col <- colDef(
        cell = function(value) sprintf("%.0f%%", value),
        style = function(value) {
          col <- if (is.na(value) || value < 70) AMS_COLORS$red
                 else if (value < 90) AMS_COLORS$gold
                 else AMS_COLORS$primary
          list(color = col, fontWeight = 700)
        }, width = 84)

      cols <- list(
        `TD %` = pct_col, `HSR %` = pct_col,
        `A+D %` = pct_col, `HMLD %` = pct_col,
        Att = colDef(
          name = "Att %", width = 84,
          cell = function(value) {
            if (is.na(value)) "—" else sprintf("%.0f%%", value)
          },
          style = function(value) {
            if (is.na(value)) return(NULL)
            list(color = if (value > ATTENDANCE_MIN * 100) AMS_COLORS$primary
                         else AMS_COLORS$gold, fontWeight = 700)
          }),
        Sessions = colDef(width = 84),
        .in_cohort = colDef(show = FALSE))
      reactable(
        wd, compact = TRUE, striped = TRUE, defaultPageSize = 25,
        defaultColDef = colDef(format = colFormat(separators = TRUE)),
        columns = cols[names(cols) %in% names(wd)],
        # Athletes below the attendance bar are dimmed: still visible and
        # fully broken down, just not part of the cohort aggregate above.
        rowStyle = function(index) {
          if (!isTRUE(wd$.in_cohort[index]))
            list(opacity = 0.62,
                 borderLeft = paste("3px solid", AMS_COLORS$gold))
        },
        theme = ams_react_theme
      )
    })

    # Home consumes the whole selection so its briefing and bar chart report
    # against exactly the week shown here.
    reactive(list(phase = phase(), week = week_no()))
  })
}
