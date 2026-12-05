# ==============================================================================
# mod_home.R -- Tab 1: Home Dashboard & Daily Readiness
#
# Dec 2026 redesign:
#   * photo header (www/img, credit @DoctorHawkPhoto) with this week's plan
#   * remaining load shown PER ATHLETE (group average), not group totals
#   * "done vs pace": progress is judged against the share of the week's
#     planned sessions already completed (data/season_plan.xlsx), not the
#     full-week target. Comparing a Wednesday total to a Sunday target flagged
#     half the squad every midweek just because of the calendar.
# ==============================================================================

HERO_PHOTOS <- list(
  list(f = "team.jpg",    pos = "50% 45%", alt = "Life University squad lined up for the anthem"),
  list(f = "lineout.jpg", pos = "50% 14%", alt = "Lineout catch in the rain"),
  list(f = "logan.jpg",   pos = "50% 16%", alt = "Ball carrier stepping a defender"),
  list(f = "jonty.jpg",   pos = "50% 30%", alt = "Place kick off the tee"),
  list(f = "ishy.jpg",    pos = "50% 21%", alt = "Scrum-half feeding the scrum"),
  list(f = "james.jpg",   pos = "50% 18%", alt = "Back running a line with the ball"),
  list(f = "garzza.jpg",  pos = "50% 33%", alt = "Forward carrying into contact")
)

# Colour for "done vs pace". `due` is the share of the week due by now (0-1);
# NA means no season plan for this week, so fall back to the old
# full-week thresholds (<70% red, <90% gold).
pace_colour <- function(pct, due) {
  if (is.na(pct)) return(AMS_COLORS$grey)
  if (is.na(due)) {
    if (pct < 70) return(AMS_COLORS$red)
    if (pct < 90) return(AMS_COLORS$gold)
    return(AMS_COLORS$primary)
  }
  gap <- 100 * due - pct
  if (gap > 20) AMS_COLORS$red else if (gap > 10) AMS_COLORS$gold
  else AMS_COLORS$primary
}

pace_bar <- function(pct, due, small = FALSE) {
  col <- pace_colour(pct, due)
  div(class = paste("pace-track", if (small) "sm"),
      div(class = "pace-fill",
          style = sprintf("width:%.0f%%;background:%s",
                          max(0, min(100, pct %||% 0)), col)),
      if (!is.na(due) && due > 0 && due < 1)
        div(class = "pace-tick", style = sprintf("left:%.0f%%", 100 * due)))
}

mod_home_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "ams-hero", `data-current` = "0",
        lapply(seq_along(HERO_PHOTOS), function(i) {
          ph <- HERO_PHOTOS[[i]]
          tags$img(class = paste("hero-slide", if (i == 1) "on"),
                   src = file.path("img", ph$f), alt = ph$alt,
                   style = paste0("object-position:", ph$pos),
                   loading = if (i == 1) "eager" else "lazy")
        }),
        div(class = "hero-shade"), div(class = "hero-shade-b"),
        div(class = "hero-dots",
            lapply(seq_along(HERO_PHOTOS), function(i)
              tags$button(type = "button",
                          class = paste("hero-dot", if (i == 1) "on"),
                          `data-slide` = i - 1,
                          `aria-label` = paste("Show photo", i), span()))),
        div(class = "hero-credit", "Photo: @DoctorHawkPhoto"),
        div(class = "hero-copy",
            uiOutput(ns("hero_kicker")),
            h1("Squad Briefing"),
            uiOutput(ns("hero_text")))),

    div(class = "kpi-grid",
        div(class = "kpi kpi-ring",
            uiOutput(ns("ring")),
            div(div(class = "kpi-lbl", "Squad readiness"),
                div(class = "kpi-sub", textOutput(ns("ring_sub"),
                                                  inline = TRUE)))),
        div(class = "kpi",
            div(class = "kpi-lbl", "Injured / restricted"),
            div(class = "kpi-num gold",
                textOutput(ns("vb_injured"), inline = TRUE)),
            div(class = "kpi-sub", "Ache or pain reported on today's form")),
        div(class = "kpi",
            div(class = "kpi-lbl", "Week distance vs forecast"),
            div(class = "kpi-num", textOutput(ns("vb_distance"), inline = TRUE)),
            uiOutput(ns("dist_bar"))),
        div(class = "kpi",
            div(class = "kpi-lbl", "Speed vaccine red flags"),
            div(class = "kpi-num red", textOutput(ns("vb_vaccine"), inline = TRUE)),
            div(class = "kpi-sub", "More than 7 days since 90% Vmax"))),

    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(div(class = "hdr-row", span("Quick alerts"),
                        span(class = "hdr-note",
                             "z < -1.5, soreness 7+, or pain"))),
        reactableOutput(ns("alert_table"))
      ),
      card(
        card_header(div(class = "hdr-row", span("Remaining load per athlete"),
                        span(class = "hdr-note", "group average"))),
        reactableOutput(ns("group_briefing")),
        uiOutput(ns("briefing_notes"))
      )
    ),
    card(
      card_header(
        div(class = paste("d-flex justify-content-between",
                          "align-items-center gap-2 flex-wrap"),
            textOutput(ns("bar_title"), inline = TRUE),
            div(class = "d-flex gap-2 flex-wrap",
                div(style = "width:190px;margin-bottom:0",
                    selectInput(ns("bar_cohort"), NULL, choices = NULL,
                                width = "180px")),
                div(style = "width:190px;margin-bottom:0",
                    selectInput(ns("bar_metric"), NULL,
                                choices = c("Distance (m)" = "distance",
                                            "HSR (m)" = "hsr_distance",
                                            "A+D efforts" = "ad",
                                            "HMLD (m)" = "hmld"),
                                width = "180px"))))
      ),
      uiOutput(ns("bar_caption")),
      uiOutput(ns("cohort_bar_ui"))
    )
  )
}

mod_home_server <- function(id, data, wellness_scored, vaccine, pre_week) {
  moduleServer(id, function(input, output, session) {

    today_wellness <- reactive({
      ws <- wellness_scored()
      ws |> filter(date == max(date))
    })

    # pre_week() is the Weekly Load tab's selection: list(phase, week).
    sel <- reactive({
      s <- pre_week()
      if (is.list(s)) s else list(phase = "pre", week = as.integer(s))
    })
    week <- reactive(training_week(sel()$phase, sel()$week))

    # Share of the selected week's load due by today. A finished week is all
    # due; a future week none; the current week follows the season plan
    # (NA if that week isn't in the plan -> old full-week comparison).
    due <- reactive({
      w <- week(); today <- Sys.Date()
      if (today > w$end) return(1)
      if (today < w$start) return(0)
      due_fraction(today)
    })

    group_progress <- reactive(
      compute_group_progress(data()$gps, sel()$week, phase = sel()$phase))

    # ---- header --------------------------------------------------------------
    output$hero_kicker <- renderUI({
      w <- week()
      div(class = "hero-kicker",
          span(style = paste0("color:", AMS_COLORS$primary),
               sub(" 0", " ", format(Sys.Date(), "%a %d %b"))),
          span(class = "sep", "/"), span(w$label),
          if (!is.null(w$focus) && !is.na(w$focus) && w$phase == "in")
            tagList(span(class = "sep", "/"),
                    span(style = paste0("color:", AMS_COLORS$gold), w$focus)))
    })

    output$hero_text <- renderUI({
      plan <- plan_week_for(week()$start)
      bits <- character(0)
      if (!is.null(plan)) {
        if (!is.na(plan$match_date))
          bits <- c(bits, sprintf("Match %s vs %s.",
                                  sub(" 0", " ", format(plan$match_date, "%A %d %b")),
                                  if (is.na(plan$opponent)) "opponent TBC"
                                  else plan$opponent))
        else bits <- c(bits, "No match this week.")
        d <- due()
        if (!is.na(d)) {
          left <- round(plan$sessions * (1 - d))
          bits <- c(bits, sprintf("%d session%s left this week.", left,
                                  if (left == 1) "" else "s"))
        }
      }
      bits <- c(bits, "Bank HSR early, chase A+D in small-sided games late.")
      p(class = "hero-text", paste(bits, collapse = " "))
    })

    # ---- headline cards ------------------------------------------------------
    readiness_now <- reactive(mean(today_wellness()$readiness, na.rm = TRUE))

    output$ring <- renderUI({
      r <- readiness_now()
      v <- if (is.finite(r)) r else 0
      circ <- 2 * pi * 52
      HTML(sprintf(paste0(
        '<svg width="104" height="104" viewBox="0 0 120 120" role="img" ',
        'aria-label="Squad readiness %1$s"><circle cx="60" cy="60" r="52" ',
        'fill="none" stroke="#232323" stroke-width="10"></circle>',
        '<circle cx="60" cy="60" r="52" fill="none" stroke="%2$s" ',
        'stroke-width="10" stroke-linecap="round" stroke-dasharray="%3$.1f" ',
        'stroke-dashoffset="%4$.1f" transform="rotate(-90 60 60)" ',
        'style="filter:drop-shadow(0 0 6px %2$s66)"></circle>',
        '<text x="60" y="70" text-anchor="middle" fill="#EDEDED" ',
        'style="font-family:\'Bebas Neue\';font-size:34px">%1$s</text></svg>'),
        if (is.finite(r)) sprintf("%.0f%%", r) else "-",
        AMS_COLORS$primary, circ, circ * (1 - v / 100)))
    })

    # Today's squad mean vs the mean of the previous 7 days' squad means.
    output$ring_sub <- renderText({
      ws <- wellness_scored()
      daily <- ws |> group_by(date) |>
        summarise(m = mean(readiness, na.rm = TRUE), .groups = "drop")
      last <- max(daily$date)
      prev <- daily |> filter(date < last, date >= last - 7)
      now <- readiness_now()
      if (nrow(prev) == 0 || !is.finite(now)) return("No 7-day baseline yet")
      d <- now - mean(prev$m, na.rm = TRUE)
      if (round(d) == 0) return("Level with 7-day mean")
      sprintf("%s %.0f pts vs 7-day mean", if (d < 0) "Down" else "Up", abs(d))
    })

    # Real medical signal from the Form: any athlete reporting an ache/pain
    # (non-"N/A") on today's submission counts as injured/restricted.
    output$vb_injured <- renderText({
      as.character(sum(today_wellness()$injury_flag, na.rm = TRUE))
    })

    dist_pct <- reactive({
      gp <- group_progress()
      tgt <- sum(gp$tg_distance, na.rm = TRUE)
      if (nrow(gp) == 0 || !is.finite(tgt) || tgt <= 0) return(NA_real_)
      100 * sum(gp$acc_distance, na.rm = TRUE) / tgt
    })

    output$vb_distance <- renderText({
      p <- dist_pct()
      if (is.na(p)) "-" else sprintf("%.0f%%", p)
    })

    output$dist_bar <- renderUI({
      p <- dist_pct(); d <- due()
      tagList(
        pace_bar(p, d),
        div(class = "kpi-sub",
            if (is.na(d)) "No season plan for this week: compared to full week"
            else if (d >= 1) "Week complete"
            else sprintf("On pace: %.0f%% due by today", 100 * d)))
    })

    output$vb_vaccine <- renderText({
      as.character(sum(vaccine()$status == "Red"))
    })

    # ---- alerts --------------------------------------------------------------
    output$alert_table <- renderReactable({
      alerts <- today_wellness() |>
        filter(z_flag | severe_sore | injury_flag) |>
        transmute(
          Athlete = athlete_name,
          `Readiness %` = round(readiness),
          `Z-Score` = round(readiness_z, 2),
          `Soreness (1-10)` = soreness,
          Reported = if_else(injury_flag, aches, "-"),
          Trigger = case_when(
            z_flag & severe_sore ~ "Z-flag + severe soreness",
            z_flag ~ "Z-score < -1.5",
            severe_sore ~ "Severe soreness (7+)",
            TRUE ~ "Ache/pain reported"
          )
        ) |>
        arrange(`Z-Score`)

      reactable(
        alerts, compact = TRUE, striped = TRUE,
        defaultPageSize = 8,
        columns = list(
          `Z-Score` = colDef(style = function(value) {
            list(color = if (!is.na(value) && value < -1.5)
              AMS_COLORS$red else NULL, fontWeight = 600)
          }),
          Trigger = colDef(minWidth = 160)
        ),
        theme = ams_react_theme
      )
    })

    # ---- remaining load per athlete -----------------------------------------
    # compute_group_progress() returns cohort totals with targets already
    # scaled to n_athletes, so dividing by n_athletes gives the average
    # athlete's remaining budget. % done is the same either way.
    per_athlete <- reactive({
      group_progress() |>
        mutate(across(starts_with("rem_"), ~ .x / pmax(n_athletes, 1)))
    })

    output$group_briefing <- renderReactable({
      gp <- per_athlete()
      validate(need(nrow(gp) > 0,
                    "No sessions logged for this week yet."))
      d <- due()
      tbl <- gp |>
        transmute(
          Cohort = as.character(position_group),
          n = n_athletes,
          `Dist (m)` = round(rem_distance),
          `HSR (m)` = round(rem_hsr),
          `A+D` = round(rem_ad),
          `HMLD (m)` = round(rem_hmld),
          `Done vs pace` = pct_distance
        )
      if (!isTRUE(data()$has_hmld)) tbl <- select(tbl, -`HMLD (m)`)

      reactable(
        tbl, compact = TRUE, defaultPageSize = 8,
        defaultColDef = colDef(format = colFormat(separators = TRUE)),
        columns = list(
          Cohort = colDef(minWidth = 120,
                          style = list(fontWeight = 700,
                                       color = AMS_COLORS$primary)),
          n = colDef(maxWidth = 50, style = list(color = AMS_COLORS$grey)),
          `Done vs pace` = colDef(
            minWidth = 140,
            cell = function(value) div(
              class = "pace-cell", pace_bar(value, d, small = TRUE),
              tags$b(style = paste0("color:", pace_colour(value, d)),
                     sprintf("%.0f%%", value))))
        ),
        theme = ams_react_theme
      )
    })

    # --- Athlete bars within a cohort ----------------------------------------
    observeEvent(data(), {
      groups <- intersect(POSITION_GROUPS,
                          unique(data()$gps$position_group))
      extra <- setdiff(unique(data()$gps$position_group), POSITION_GROUPS)
      updateSelectInput(session, "bar_cohort",
                        choices = c(groups, sort(extra)))
    })

    metric_label <- reactive(
      c(distance = "Distance (m)", hsr_distance = "HSR (m)",
        ad = "A+D efforts", hmld = "HMLD (m)")[[input$bar_metric %||% "distance"]])

    output$bar_title <- renderText({
      req(input$bar_cohort)
      sprintf("%s: %s this week", input$bar_cohort,
              sub(" \\(.*", "", tolower(metric_label())))
    })

    bar_data <- reactive({
      req(input$bar_cohort, input$bar_metric)
      w <- week()
      d <- data()$gps |>
        filter(position_group == input$bar_cohort,
               date >= w$start, date <= w$end)
      validate(need(nrow(d) > 0,
                    "No sessions for this group in the selected week."))

      d |>
        mutate(ad = accels + coalesce(decels, 0)) |>
        group_by(athlete_name) |>
        summarise(value = sum(.data[[input$bar_metric]], na.rm = TRUE),
                  .groups = "drop") |>
        arrange(value)
    })

    # Per-athlete forecast for the selected metric = cohort benchmark x the
    # week multiplier, i.e. exactly the target the Weekly Load tab uses.
    bar_target <- reactive({
      bm <- MATCH_BENCHMARKS |>
        filter(position_group == input$bar_cohort)
      if (nrow(bm) != 1) return(NA_real_)
      w <- week()
      switch(input$bar_metric,
             distance     = bm$bm_distance * w$m_td,
             hsr_distance = bm$bm_hsr      * w$m_hsr,
             ad           = bm$bm_ad       * w$m_ad,
             hmld         = bm$bm_hmld     * w$m_hmld,
             NA_real_)
    })

    # What's due by today for one athlete. No plan -> full-week target.
    bar_due <- reactive({
      tgt <- bar_target(); d <- due()
      if (is.na(tgt)) NA_real_ else if (is.na(d)) tgt else tgt * d
    })

    output$bar_caption <- renderUI({
      tgt <- bar_target(); bd <- bar_due(); d <- due()
      if (is.na(tgt)) return(NULL)
      fmt <- function(x) format(round(x), big.mark = ",")
      p(class = "text-muted small mb-2",
        sprintf("Dashed red line: full-week forecast %s. ", fmt(tgt)),
        if (!is.na(d) && d < 1)
          sprintf("White line: due by today, %s. ", fmt(bd)),
        if (!is.na(d) && d < 1)
          "Gold bars sit under 70% of what's due by today."
        else "Gold bars sit under 70% of the forecast.")
    })

    output$cohort_bar_ui <- renderUI({
      n <- tryCatch(nrow(bar_data()), error = function(e) 0)
      div(style = "max-height:560px;overflow-y:auto",
          plotlyOutput(session$ns("cohort_bar"),
                       height = bar_chart_height(n, px_per_row = 21,
                                                 min_px = 240)))
    })

    output$cohort_bar <- renderPlotly({
      d <- bar_data()
      tgt <- bar_target(); bd <- bar_due(); dd <- due()

      d <- d |>
        mutate(col = if (is.na(bd)) AMS_COLORS$primary
                     else if_else(value < 0.7 * bd, AMS_COLORS$gold,
                                  AMS_COLORS$primary))

      p <- plot_ly(d, x = ~value,
                   y = ~factor(athlete_name, levels = athlete_name),
                   type = "bar", orientation = "h",
                   marker = list(color = ~col),
                   hovertemplate = paste0("%{y}: %{x:,.0f}",
                                          "<extra></extra>")) |>
        layout(xaxis = list(title = metric_label(), automargin = TRUE),
               yaxis = list(title = "", tickfont = list(size = 11),
                            automargin = TRUE),
               bargap = 0.3, showlegend = FALSE)

      line <- function(x, colr, dash) list(
        type = "line", x0 = x, x1 = x, y0 = -0.5, y1 = nrow(d) - 0.5,
        line = list(dash = dash, color = colr, width = 2))
      shapes <- list()
      if (is.finite(tgt)) shapes <- c(shapes, list(line(tgt, AMS_COLORS$red, "dash")))
      if (!is.na(dd) && dd > 0 && dd < 1 && is.finite(bd))
        shapes <- c(shapes, list(line(bd, AMS_COLORS$ink, "solid")))
      if (length(shapes)) p <- p |> layout(shapes = shapes)

      p |> ams_plotly_layout(NULL, margin_l = 150, margin_t = 16)
    })

    output$briefing_notes <- renderUI({
      gp    <- group_progress()
      red_v <- vaccine() |> filter(status == "Red")
      d     <- due()
      behind <- if (is.na(d)) gp |> filter(pct_distance < 70)
                else gp |> filter(100 * d - pct_distance > 10)
      gap_txt <- if (nrow(behind) && !is.na(d))
        paste0(behind$position_group, " (",
               round(100 * d - behind$pct_distance), " pts under)")
        else as.character(behind$position_group)

      div(class = "mt-3 pt-2", style = "border-top:1px solid #1F1F1F;font-size:14px;line-height:1.5;color:#C9C9C9",
        if (nrow(behind) > 0) p(class = "mb-1",
          strong(if (is.na(d)) "Behind budget: " else "Behind pace: ",
                 style = paste0("color:", AMS_COLORS$gold)),
          paste(gap_txt, collapse = ", "),
          ". Bias today's session toward their remaining targets."),
        if (!is.na(d) && d > 0 && d < 1) p(class = "mb-1 text-muted small",
          sprintf("White tick = %.0f%% due by today, from the season plan.",
                  100 * d)),
        p(class = "mb-0",
          strong("Speed exposure today: ",
                 style = paste0("color:", AMS_COLORS$red)),
          if (nrow(red_v) == 0) "None, all athletes vaccinated."
          else paste(red_v$athlete_name, collapse = ", "))
      )
    })
  })
}
