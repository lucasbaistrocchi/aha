# ==============================================================================
# mod_load_hub.R -- Load Management Hub (Dec 2026)
#
# Replaces the Weekly Load, Longitudinal and Positional tabs with one page:
#   1. EWMA acute:chronic ratio for any metric -- player, position or squad
#   2. Forecast vs actual -- season (week by week) or one week (day by day)
#   3. Spider: player vs position average vs benchmark (match output per
#      minute or one training week) with the player's group listed beside it
#   Detail (collapsed): the old Weekly Load, Longitudinal and Positional
#   tables, each with its own filters (their modules still run underneath).
#
# Group and squad figures are PER-ATHLETE AVERAGES throughout, so they sit on
# the same scale as one player's numbers.
# ==============================================================================

HUB_METRICS <- c("Distance (m)" = "distance", "HSR (m)" = "hsr_distance",
                 "HMLD (m)" = "hmld", "A+D efforts" = "ad",
                 "PlayerLoad" = "player_load")

# metric -> benchmark column in MATCH_BENCHMARKS and week multiplier name.
HUB_BENCH <- list(
  distance     = c(bm = "bm_distance", mult = "m_td"),
  hsr_distance = c(bm = "bm_hsr",      mult = "m_hsr"),
  hmld         = c(bm = "bm_hmld",     mult = "m_hmld"),
  ad           = c(bm = "bm_ad",       mult = "m_ad")
)
SPIDER_AXES <- c(Distance = "distance", HSR = "hsr_distance",
                 HMLD = "hmld", `A+D` = "ad")

# Every training week the app knows about, pre-season then in-season.
hub_weeks <- function() {
  pre <- lapply(seq_len(N_PRE_WEEKS()), function(w) training_week("pre", w))
  ins <- lapply(seq_len(N_IN_WEEKS()), function(w) training_week("in", w))
  purrr::map_dfr(c(pre, ins), function(w) tibble(
    key = paste0(w$phase, "-", w$week), phase = w$phase, week = w$week,
    start = w$start, end = w$end,
    short = paste0(if (w$phase == "pre") "Pre " else "In ", w$week),
    label = sprintf("%s (%s)", w$label, sub(" 0", " ", format(w$start, "%b %d"))),
    m_td = w$m_td, m_hmld = w$m_hmld, m_hsr = w$m_hsr, m_ad = w$m_ad))
}

mod_load_hub_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tab_header("Load", "Load Management Hub",
               "Acute:chronic ratio, forecast vs actual and positional profile for a player, a position group or the whole squad."),
    toolbar(
      selectInput(ns("scope"), "View",
                  choices = c("Player" = "player", "Position group" = "group",
                              "Whole squad" = "squad"),
                  selected = "group", width = "170px"),
      uiOutput(ns("who_ui")),
      selectInput(ns("metric"), "Metric", choices = HUB_METRICS,
                  width = "180px"),
      selectInput(ns("week"), "Week", choices = NULL, width = "260px"),
      note = "Group and squad lines are per-athlete averages, so they compare directly with one player. Forecast = position Target Match Load x that week's multiplier for the metric (PlayerLoad has no forecast)."
    ),

    # 1. ACWR ---------------------------------------------------------------
    card(
      card_header(head_row("EWMA acute:chronic ratio",
                           span(class = "hdr-note",
                                "7-day acute vs 28-day chronic"))),
      plotlyOutput(ns("acwr_plot"), height = "380px")
    ),

    # 2. Forecast vs actual ---------------------------------------------------
    card(
      card_header(head_row(
        "Forecast vs actual",
        radioButtons(ns("fa_view"), NULL, inline = TRUE,
                     choices = c("Season" = "season", "Selected week" = "week"),
                     selected = "season"))),
      uiOutput(ns("fa_caption")),
      plotlyOutput(ns("fa_plot"), height = "360px")
    ),

    # 3. Spider + group table -----------------------------------------------
    card(
      card_header(head_row(
        "Positional profile",
        div(style = "width:220px;margin-bottom:0",
            selectInput(ns("spider_player"), NULL, choices = NULL,
                        width = "210px")),
        radioButtons(ns("spider_mode"), NULL, inline = TRUE,
                     choices = c("Match output" = "match",
                                 "Selected week" = "week"),
                     selected = "match"))),
      layout_columns(
        col_widths = c(6, 6),
        div(plotlyOutput(ns("spider_plot"), height = "400px"),
            uiOutput(ns("spider_note"))),
        div(reactableOutput(ns("group_list")),
            p(class = "tab-note",
              "Click a player to load them into the chart."))
      )
    ),

    # Detail: the previous tabs' tables, collapsed --------------------------
    accordion(
      id = ns("detail"), open = FALSE, class = "hub-detail",
      accordion_panel("Weekly load tables: group and athlete breakdown",
                      value = "weekly", icon = icon("table"),
                      mod_weekly_load_ui("weekly", compact = TRUE)),
      accordion_panel("Week-over-week progression and weekly breakdown",
                      value = "longitudinal", icon = icon("chart-line"),
                      mod_longitudinal_ui("longitudinal", compact = TRUE)),
      accordion_panel("Positional daily output vs match benchmark",
                      value = "positional", icon = icon("users"),
                      mod_positional_ui("positional", compact = TRUE))
    )
  )
}

mod_load_hub_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    weeks <- hub_weeks()

    gps <- reactive(data()$gps |>
                      mutate(ad = accels + coalesce(decels, 0)))

    # ---- controls ------------------------------------------------------------
    cur <- current_training_week()
    # Same pattern as Weekly Load: fill the selector once its UI exists.
    observeEvent(TRUE, once = TRUE, {
      updateSelectInput(session, "week",
                        choices = setNames(weeks$key, weeks$label),
                        selected = paste0(cur$phase, "-", cur$week))
    })

    output$who_ui <- renderUI({
      g <- gps()
      sc <- input$scope %||% "group"
      if (sc == "squad") return(NULL)
      ch <- if (sc == "player") sort(unique(g$athlete_name))
            else {
              grp <- unique(g$position_group)
              c(intersect(POSITION_GROUPS, grp), sort(setdiff(grp, POSITION_GROUPS)))
            }
      selectInput(session$ns("who"), if (sc == "player") "Player" else "Group",
                  choices = ch, width = "220px")
    })

    observeEvent(data(), {
      have <- HUB_METRICS[vapply(HUB_METRICS, function(m)
        m == "ad" || any(!is.na(data()$gps[[m]])), logical(1))]
      updateSelectInput(session, "metric", choices = have)
      updateSelectInput(session, "spider_player",
                        choices = sort(unique(data()$gps$athlete_name)))
    })

    # Keep the spider on someone relevant: picking a player or group above
    # moves the spider to that player / the group's first player.
    observeEvent(list(input$scope, input$who), {
      req(input$who)
      if (identical(input$scope, "player"))
        updateSelectInput(session, "spider_player", selected = input$who)
      else if (identical(input$scope, "group")) {
        p1 <- gps() |> filter(position_group == input$who) |>
          distinct(athlete_name) |> arrange(athlete_name) |> pull(athlete_name)
        if (length(p1)) updateSelectInput(session, "spider_player",
                                          selected = p1[1])
      }
    }, ignoreInit = TRUE)

    sel_week <- reactive({
      k <- input$week %||% paste0(cur$phase, "-", cur$week)
      weeks[weeks$key == k, ]
    })

    # Rows belonging to the current view.
    members <- reactive({
      g <- gps(); sc <- input$scope %||% "group"
      if (sc == "squad") return(g)
      req(input$who)
      if (sc == "player") g |> filter(athlete_name == input$who)
      else g |> filter(position_group == input$who)
    })

    view_label <- reactive({
      sc <- input$scope %||% "group"
      if (sc == "squad") "Whole squad"
      else paste0(input$who %||% "", if (sc == "group") " (per athlete)" else "")
    })
    metric_label <- reactive(names(HUB_METRICS)[HUB_METRICS == input$metric])

    # ---- 1. ACWR -------------------------------------------------------------
    output$acwr_plot <- renderPlotly({
      req(input$metric)
      g <- gps(); d <- members()
      validate(need(nrow(d) > 0, "No GPS data for this selection."),
               need(any(!is.na(d[[input$metric]])),
                    "This metric isn't in the GPS data."))
      n_ath <- n_distinct(d$athlete_id)
      all_days <- seq(min(g$date), max(g$date), by = "day")
      series <- d |>
        group_by(date) |>
        summarise(daily_load = sum(.data[[input$metric]], na.rm = TRUE) / n_ath,
                  .groups = "drop") |>
        complete(date = all_days, fill = list(daily_load = 0)) |>
        arrange(date) |>
        mutate(acute = ewma_vec(daily_load, 7),
               chronic = ewma_vec(daily_load, 28),
               acwr = if_else(chronic > 0, acute / chronic, NA_real_))
      acwr_zone_plot(series, paste0(view_label(), ": ", metric_label()))
    })

    # ---- 2. Forecast vs actual ----------------------------------------------
    # Per-athlete forecast for a set of athletes in one week: mean of their
    # positions' benchmarks x the week multiplier for the metric.
    forecast_for <- function(groups, wk, metric) {
      bm <- HUB_BENCH[[metric]]
      if (is.null(bm) || !length(groups)) return(NA_real_)
      b <- MATCH_BENCHMARKS[[bm[["bm"]]]][match(groups, MATCH_BENCHMARKS$position_group)]
      mean(b, na.rm = TRUE) * wk[[bm[["mult"]]]]
    }

    season_fa <- reactive({
      req(input$metric)
      d <- members(); m <- input$metric
      last_day <- max(gps()$date)
      first_day <- min(gps()$date)
      wk <- weeks |> filter(start <= last_day, end >= first_day)
      validate(need(nrow(wk) > 0, "No training weeks with data yet."))
      purrr::map_dfr(seq_len(nrow(wk)), function(i) {
        w <- wk[i, ]
        dd <- d |> filter(date >= w$start, date <= w$end)
        ath <- dd |> distinct(athlete_id, position_group)
        actual <- if (nrow(ath)) sum(dd[[m]], na.rm = TRUE) / nrow(ath) else 0
        grp <- if (nrow(ath)) ath$position_group
               else unique(d$position_group)
        tibble(short = w$short, label = w$label, start = w$start,
               actual = actual, forecast = forecast_for(grp, w, m),
               partial = last_day < w$end)
      }) |>
        mutate(pct = 100 * actual / forecast)
    })

    fa_colour <- function(pct) dplyr::case_when(
      is.na(pct) ~ AMS_COLORS$primary,
      pct > 115  ~ "#FF6B6F",
      pct >= 90  ~ AMS_COLORS$primary,
      pct >= 75  ~ AMS_COLORS$gold,
      TRUE       ~ "#FF6B6F")

    output$fa_caption <- renderUI({
      if (identical(input$metric, "player_load"))
        return(p(class = "tab-note mt-0 mb-2",
                 "PlayerLoad has no match-load target, so only the actual is shown."))
      p(class = "tab-note mt-0 mb-2",
        if (identical(input$fa_view, "week"))
          "Running total through the week. Grey steps = where the plan says you should be after each day (season plan sessions); red dashed line = full-week forecast."
        else
          "Outline = forecast, filled bar = actual. Lime 90-115% of forecast, gold 75-89%, red under 75% or over 115%. The current week is still in progress.")
    })

    output$fa_plot <- renderPlotly({
      req(input$metric)
      if (identical(input$fa_view, "week")) return(week_fa_plot())
      s <- season_fa()
      s$short <- factor(s$short, levels = s$short)
      s$col <- fa_colour(s$pct)
      s$txt <- ifelse(is.na(s$pct), "", sprintf("%.0f%%", s$pct))
      p <- plot_ly(s, x = ~short)
      if (any(!is.na(s$forecast)))
        p <- p |> add_bars(y = ~forecast, name = "Forecast", width = 0.78,
                           marker = list(color = "rgba(255,255,255,0.03)",
                                         line = list(color = "#6A6A6A",
                                                     width = 1.5)),
                           hovertemplate = "%{x}: forecast %{y:,.0f}<extra></extra>")
      p |>
        add_bars(y = ~actual, name = "Actual", width = 0.48,
                 marker = list(color = ~col),
                 text = ~txt, textposition = "outside", cliponaxis = FALSE,
                 textfont = list(color = "#C9C9C9", size = 11),
                 hovertemplate = "%{x}: actual %{y:,.0f}<extra></extra>") |>
        layout(barmode = "overlay", showlegend = FALSE,
               xaxis = list(title = "", automargin = TRUE),
               yaxis = list(title = paste(metric_label(), "per athlete"),
                            automargin = TRUE)) |>
        ams_plotly_layout(paste0(view_label(), ": ", metric_label(),
                                 ", week by week"), margin_t = 48)
    })

    week_fa_plot <- function() {
      w <- sel_week(); m <- input$metric
      d <- members() |> filter(date >= w$start, date <= w$end)
      ath <- d |> distinct(athlete_id, position_group)
      n <- max(1, nrow(ath))
      days <- tibble(date = w$start + 0:6,
                     dow = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))
      daily <- d |> group_by(date) |>
        summarise(v = sum(.data[[m]], na.rm = TRUE) / n, .groups = "drop")
      last_day <- max(gps()$date)
      days <- days |> left_join(daily, by = "date") |>
        mutate(v = coalesce(v, 0), actual = cumsum(v),
               actual = if_else(date <= last_day, actual, NA_real_))
      grp <- if (nrow(ath)) ath$position_group else unique(members()$position_group)
      fc <- forecast_for(grp, w, m)

      # Planned share by end of each day = sessions done / sessions planned.
      plan <- plan_week_for(w$start)
      share <- if (!is.null(plan) && plan$sessions > 0) {
        is_s <- vapply(PLAN_DAYS, function(dd) plan[[dd]] %in% SESSION_DAY_TYPES,
                       logical(1))
        cumsum(is_s) / plan$sessions
      } else NULL
      days$dow <- factor(days$dow, levels = days$dow)

      p <- plot_ly(days, x = ~dow)
      if (is.finite(fc) && !is.null(share))
        p <- p |> add_lines(y = fc * share, name = "Planned",
                            line = list(color = "#8A8A8A", dash = "dot",
                                        width = 2, shape = "hv"),
                            hovertemplate = "%{x}: planned %{y:,.0f}<extra></extra>")
      p <- p |> add_lines(y = ~actual, name = "Actual", connectgaps = FALSE,
                          line = list(color = AMS_COLORS$primary, width = 3),
                          fill = "tozeroy", fillcolor = "rgba(170,255,0,0.10)",
                          hovertemplate = "%{x}: %{y:,.0f}<extra></extra>") |>
        add_markers(y = ~actual, showlegend = FALSE, hoverinfo = "skip",
                    marker = list(size = 9, color = AMS_COLORS$primary,
                                  line = list(color = "#070707", width = 2)))
      lay <- list(xaxis = list(title = "", automargin = TRUE),
                  yaxis = list(title = paste(metric_label(), "per athlete, cumulative"),
                               automargin = TRUE,
                               range = c(0, max(c(fc, days$actual), na.rm = TRUE) * 1.12)),
                  legend = list(orientation = "h", y = -0.14, yanchor = "top", x = 0))
      if (is.finite(fc))
        lay$shapes <- list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                                y0 = fc, y1 = fc,
                                line = list(color = AMS_COLORS$red, dash = "dash",
                                            width = 2)))
      p <- do.call(layout, c(list(p), lay))
      p |> ams_plotly_layout(sprintf("%s: %s, %s", view_label(), metric_label(),
                                     w$label), margin_b = 70)
    }

    # ---- 3. Spider + group list ---------------------------------------------
    # % of benchmark per axis for every athlete in the spider player's group.
    # Match: per-minute output over all logged matches, scaled to 80 min, vs
    #        the position's 80-min benchmark.
    # Week:  the selected week's total vs that week's forecast.
    spider_group <- reactive({
      req(input$spider_player)
      g <- gps()
      me <- g |> filter(athlete_name == input$spider_player)
      validate(need(nrow(me) > 0, "No GPS data for this player."))
      grp <- me$position_group[1]
      bm <- MATCH_BENCHMARKS |> filter(position_group == grp)
      validate(need(nrow(bm) == 1, "No benchmark for this position group."))
      gg <- g |> filter(position_group == grp)

      if (identical(input$spider_mode, "week")) {
        w <- sel_week()
        out <- gg |> filter(date >= w$start, date <= w$end) |>
          group_by(athlete_name) |>
          summarise(exposure = n_distinct(date),
                    across(all_of(unname(SPIDER_AXES)), ~ sum(.x, na.rm = TRUE)),
                    .groups = "drop")
        for (k in names(SPIDER_AXES)) {
          m <- SPIDER_AXES[[k]]
          out[[k]] <- 100 * out[[m]] / (bm[[HUB_BENCH[[m]][["bm"]]]] *
                                          w[[HUB_BENCH[[m]][["mult"]]]])
        }
      } else {
        out <- gg |> filter(session_type == "match", match_minutes > 0) |>
          group_by(athlete_name) |>
          summarise(exposure = sum(match_minutes, na.rm = TRUE),
                    across(all_of(unname(SPIDER_AXES)), ~ sum(.x, na.rm = TRUE)),
                    .groups = "drop")
        for (k in names(SPIDER_AXES)) {
          m <- SPIDER_AXES[[k]]
          per80 <- out[[m]] / out$exposure * THRESHOLDS$match_full_min
          out[[k]] <- 100 * per80 / bm[[HUB_BENCH[[m]][["bm"]]]]
        }
      }
      if (!isTRUE(data()$has_hmld)) out$HMLD <- NA_real_
      attr(out, "group") <- grp
      out
    })

    axes_now <- reactive({
      a <- names(SPIDER_AXES)
      if (!isTRUE(data()$has_hmld)) a <- setdiff(a, "HMLD")
      a
    })

    output$spider_plot <- renderPlotly({
      s <- spider_group()
      ax <- axes_now()
      me <- s |> filter(athlete_name == input$spider_player)
      validate(need(nrow(me) == 1,
                    if (identical(input$spider_mode, "week"))
                      "This player has no sessions in the selected week."
                    else "This player has no match minutes yet."))
      grp_avg <- vapply(ax, function(k) mean(s[[k]], na.rm = TRUE), numeric(1))
      mine <- vapply(ax, function(k) me[[k]], numeric(1))
      close <- function(x) c(x, x[1]); th <- close(ax)
      rmax <- max(130, ceiling(max(c(mine, grp_avg), na.rm = TRUE) / 10) * 10 + 10)
      bench_name <- if (identical(input$spider_mode, "week")) "Week forecast"
                    else "80-min benchmark"

      plot_ly(type = "scatterpolar", mode = "lines") |>
        add_trace(r = close(rep(100, length(ax))), theta = th, name = bench_name,
                  line = list(color = AMS_COLORS$gold, dash = "dash", width = 2),
                  hoverinfo = "skip") |>
        add_trace(r = close(grp_avg), theta = th,
                  name = paste(attr(s, "group"), "average"),
                  fill = "toself", fillcolor = "rgba(237,237,237,0.08)",
                  line = list(color = "#9A9A9A", width = 2),
                  hovertemplate = "%{theta}: %{r:.0f}%<extra>group</extra>") |>
        add_trace(r = close(mine), theta = th, name = input$spider_player,
                  fill = "toself", fillcolor = "rgba(170,255,0,0.18)",
                  line = list(color = AMS_COLORS$primary, width = 3),
                  mode = "lines+markers",
                  marker = list(size = 8, color = AMS_COLORS$primary),
                  hovertemplate = "%{theta}: %{r:.0f}%<extra>player</extra>") |>
        layout(polar = list(
                 bgcolor = "rgba(0,0,0,0)",
                 radialaxis = list(range = c(0, rmax), ticksuffix = "%",
                                   angle = 45, tickangle = 45,
                                   dtick = 50,
                                   gridcolor = "#262626", linecolor = "#262626",
                                   tickfont = list(color = "#7A7A7A", size = 9)),
                 angularaxis = list(gridcolor = "#262626", linecolor = "#333333",
                                    tickfont = list(size = 13, color = "#EDEDED"))),
               legend = list(orientation = "h", y = -0.08, yanchor = "top",
                             x = 0.5, xanchor = "center")) |>
        ams_plotly_layout(NULL, margin_t = 30, margin_b = 50, margin_l = 40,
                          margin_r = 40)
    })

    output$spider_note <- renderUI({
      p(class = "tab-note",
        if (identical(input$spider_mode, "week"))
          "Each axis = % of this week's forecast for the position (gold dashed ring = 100%)."
        else
          "Each axis = per-minute match output scaled to 80 minutes, as % of the position's 80-min benchmark (gold dashed ring = 100%). All logged matches.")
    })

    output$group_list <- renderReactable({
      s <- spider_group(); ax <- axes_now()
      wk_mode <- identical(input$spider_mode, "week")
      tbl <- as.data.frame(s)[, c("athlete_name", "exposure", ax)]
      names(tbl)[1:2] <- c("Athlete", "Exp")
      tbl[-1] <- lapply(tbl[-1], round)
      tbl <- tbl[order(-tbl[[ax[1]]]), ]
      pct_col <- colDef(minWidth = 62, align = "right", cell = function(v) {
        if (is.na(v)) "-" else paste0(v, "%")
      }, style = function(v) {
        col <- if (is.na(v)) NULL else if (v >= 100) AMS_COLORS$primary
               else if (v >= 80) NULL else AMS_COLORS$gold
        list(color = col, fontWeight = 600)
      })
      cols <- c(list(
        Athlete = colDef(minWidth = 140, style = function(v) list(
          fontWeight = if (identical(v, input$spider_player)) 700 else 500,
          color = if (identical(v, input$spider_player)) AMS_COLORS$primary else NULL)),
        Exp = colDef(name = if (wk_mode) "Sess" else "Min", maxWidth = 64,
                     align = "right", style = list(color = AMS_COLORS$grey))),
        setNames(rep(list(pct_col), length(ax)), ax))
      reactable(
        tbl, compact = TRUE, pagination = FALSE, columns = cols,
        onClick = htmlwidgets::JS(sprintf(
          "function(rowInfo) { Shiny.setInputValue('%s', rowInfo.values['Athlete'], {priority: 'event'}); }",
          session$ns("pick_player"))),
        rowStyle = list(cursor = "pointer"),
        theme = ams_react_theme)
    })

    observeEvent(input$pick_player,
                 updateSelectInput(session, "spider_player",
                                   selected = input$pick_player))
  })
}
