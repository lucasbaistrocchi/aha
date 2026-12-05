# ==============================================================================
# mod_match_day.R -- Tab 7: Match Day Performance
#
# Two comparison frames, both minute-adjusted so a 25-min cameo is judged on
# intensity, not raw volume:
#   1. Athlete vs POSITION GROUP PEERS in the same match ("did he do his
#      positional job relative to the others doing the same job today?")
#   2. Athlete vs 80-min MATCH BENCHMARK ("was his per-minute output at
#      full-game standard?")
# Peer comparison catches team-wide context (slow game = everyone low);
# benchmark comparison catches standards drift (whole unit under-performing).
# ==============================================================================

# UI: see mod_match_analyzer.R (Match Analyzer tab, namespace "matchday").
mod_match_day_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    matches <- reactive(data()$gps |> filter(session_type == "match"))

    observeEvent(data(), {
      mm <- matches() |> distinct(date, opponent) |> arrange(desc(date))
      labs <- ifelse(is.na(mm$opponent), as.character(mm$date),
                     paste0(format(mm$date, "%b %d"), " · ", mm$opponent))
      updateSelectInput(session, "match_date",
                        choices = setNames(as.character(mm$date), labs))
      updateSelectInput(session, "athlete",
                        choices = sort(unique(matches()$athlete_name)))
    })

    match_day <- reactive({
      req(input$match_date)
      matches() |>
        filter(date == as_date(input$match_date), match_minutes > 0) |>
        mutate(ad = accels + coalesce(decels, 0))
    })

    # Benchmark-comparable metrics (benchmarks = Target Match Load workbook;
    # A+D = combined accel + decel efforts, matching the workbook's target).
    metric_defs <- reactive({
      defs <- tribble(
        ~key,           ~label,  ~bm_col,
        "distance",     "Dist",  "bm_distance",
        "hsr_distance", "HSR",   "bm_hsr",
        "hmld",         "HMLD",  "bm_hmld",
        "ad",           "A+D",   "bm_ad"
      )
      if (!isTRUE(data()$has_hmld)) defs <- filter(defs, key != "hmld")
      defs
    })

    # ---- Squad overview: everyone vs their minute-adjusted MDB --------------
    output$vs_bench_ui <- renderUI({
      n <- tryCatch(nrow(match_day()), error = function(e) 0)
      plotlyOutput(session$ns("vs_bench_plot"),
                   height = paste0(max(300, n * 30 + 110), "px"))
    })

    # Heat grid: one row per athlete, one column per metric, each tile the
    # % of that athlete's minute-adjusted positional benchmark. Reads in one
    # glance where grouped bars for 25+ athletes x 4 metrics did not.
    output$vs_bench_plot <- renderPlotly({
      d <- match_day() |>
        left_join(MATCH_BENCHMARKS, by = "position_group") |>
        mutate(
          min_frac = match_minutes / THRESHOLDS$match_full_min,
          pct_dist = 100 * distance / (bm_distance * min_frac),
          pct_hsr  = 100 * hsr_distance / (bm_hsr * min_frac),
          pct_hmld = 100 * hmld / (bm_hmld * min_frac),
          pct_ad   = 100 * ad / (bm_ad * min_frac)
        ) |>
        arrange(pct_dist)   # highest distance % at the top of the grid
      validate(need(nrow(d) > 0, "No athletes recorded in this match."))

      cols <- c(Distance = "pct_dist", HSR = "pct_hsr", HMLD = "pct_hmld",
                `A+D` = "pct_ad")
      if (!isTRUE(data()$has_hmld)) cols <- cols[names(cols) != "HMLD"]
      z   <- as.matrix(d[, unname(cols)])
      txt <- matrix(ifelse(is.finite(z), sprintf("%.0f%%", z), "-"),
                    nrow = nrow(z))
      ylab <- paste0(d$athlete_name, "  <span style='color:#7A7A7A'>",
                     round(d$match_minutes), "'</span>")

      plot_ly(x = names(cols), y = ylab,
              z = pmin(pmax(z, 40), 140), type = "heatmap",
              zmin = 40, zmax = 140, colorscale = PCT_BENCH_SCALE,
              showscale = FALSE, xgap = 4, ygap = 4,
              text = txt, texttemplate = "%{text}",
              textfont = list(family = "Barlow", size = 13,
                              color = "#0A0A0A"),
              hovertemplate = "%{y}<br>%{x}: %{text} of benchmark<extra></extra>") |>
        layout(xaxis = list(title = "", side = "top", automargin = TRUE,
                            tickfont = list(size = 13), showgrid = FALSE),
               yaxis = list(title = "", automargin = TRUE,
                            tickfont = list(size = 12), showgrid = FALSE)) |>
        ams_plotly_layout(paste("% of minute-adjusted 80-min benchmark.",
                                "Lime = at or above, gold = close, red = well under.",
                                "Minutes played in grey."),
                          margin_l = 170, margin_t = 80, margin_b = 20)
    })

    # ---- PDF: whole-squad match report --------------------------------------
    output$export_pdf <- downloadHandler(
      filename = function() paste0("matchday-", input$match_date, ".pdf"),
      content = function(file) {
        has_h <- isTRUE(data()$has_hmld)
        d <- match_day() |>
          left_join(MATCH_BENCHMARKS, by = "position_group") |>
          mutate(
            min_frac = match_minutes / THRESHOLDS$match_full_min,
            pct_dist = 100 * distance / (bm_distance * min_frac),
            pct_hsr  = 100 * hsr_distance / (bm_hsr * min_frac),
            pct_hmld = 100 * hmld / (bm_hmld * min_frac),
            pct_ad   = 100 * ad / (bm_ad * min_frac)
          ) |>
          arrange(position_group, desc(match_minutes))
        validate(need(nrow(d) > 0, "No athletes in this match."))

        opp <- unique(d$opponent[!is.na(d$opponent)])
        n0 <- function(x) if (is.na(x)) "-" else
          format(round(x), big.mark = ",")
        pc <- function(x) if (!is.finite(x)) "-" else sprintf("%.0f%%", x)

        cols <- list(
          list(label = "ATHLETE",  x = 0.00, align = "left"),
          list(label = "GROUP",    x = 0.22, align = "left"),
          list(label = "MIN",      x = 0.45, align = "right"),
          list(label = "m/min",    x = 0.54, align = "right"),
          list(label = "DIST %",   x = 0.65, align = "right"),
          list(label = "HSR %",    x = 0.75, align = "right"),
          list(label = "HMLD %",   x = 0.86, align = "right"),
          list(label = "A+D %",    x = 0.97, align = "right"))

        rows <- lapply(seq_len(nrow(d)), function(i) c(
          d$athlete_name[i], as.character(d$position_group[i]),
          n0(d$match_minutes[i]),
          sprintf("%.1f", d$distance[i] / d$match_minutes[i]),
          pc(d$pct_dist[i]), pc(d$pct_hsr[i]),
          if (has_h) pc(d$pct_hmld[i]) else "-", pc(d$pct_ad[i])))

        # Percentages are minute-adjusted vs the cohort's 80-min benchmark:
        # at-or-above reads green, well below reads gold.
        srcs <- list(`5` = "pct_dist", `6` = "pct_hsr",
                     `7` = "pct_hmld", `8` = "pct_ad")
        colour_fn <- function(i, j) {
          k <- as.character(j)
          if (is.null(srcs[[k]])) return("#222222")
          v <- d[[srcs[[k]]]][i]
          if (!is.finite(v)) return("#999999")
          if (v >= 100) "#1E8449" else if (v >= 80) "#222222" else "#B7950B"
        }

        grDevices::pdf(file, width = 8.5, height = 11)
        on.exit(grDevices::dev.off(), add = TRUE)
        pdf_table(
          title = "Match Day Report",
          subtitle = sprintf(
            "%s%s  |  %d athletes  |  %% = minute-adjusted vs cohort 80-min benchmark",
            format(as_date(input$match_date), "%a %b %d, %Y"),
            if (length(opp)) paste0(" vs ", opp[1]) else "",
            nrow(d)),
          cols = cols, rows = rows, colour_fn = colour_fn)
      })

    # ---- Individual: per-minute rates vs group mean and vs MDB --------------
    output$indiv_plot <- renderPlotly({
      req(input$athlete)
      d  <- match_day()
      me <- d |> filter(athlete_name == input$athlete)
      validate(need(nrow(me) == 1, "Athlete did not feature in this match."))

      grp <- d |> filter(position_group == me$position_group)
      bm  <- MATCH_BENCHMARKS |>
        filter(position_group == me$position_group)
      validate(need(nrow(bm) == 1,
                    "No benchmark defined for this position group."))

      comp <- purrr::pmap_dfr(metric_defs(), function(key, label, bm_col) {
        my_rate  <- me[[key]] / me$match_minutes
        grp_rate <- mean(grp[[key]] / grp$match_minutes, na.rm = TRUE)
        bm_rate  <- bm[[bm_col]] / THRESHOLDS$match_full_min
        tibble(metric = label,
               vs_group = 100 * my_rate / grp_rate,
               vs_mdb   = 100 * my_rate / bm_rate)
      })
      lv <- rev(metric_defs()$label)
      comp <- comp |> mutate(metric = factor(metric, levels = lv))
      xmax <- max(150, max(c(comp$vs_group, comp$vs_mdb), na.rm = TRUE) * 1.1)

      # Dumbbell: one row per metric, the two comparisons as markers joined
      # by a bar. The 90-110% band is "on target".
      plot_ly(comp, y = ~metric) |>
        add_segments(x = ~pmin(vs_group, vs_mdb), xend = ~pmax(vs_group, vs_mdb),
                     yend = ~metric, showlegend = FALSE, hoverinfo = "skip",
                     line = list(color = "#3A3A3A", width = 6)) |>
        add_markers(x = ~vs_group, name = "vs position group avg",
                    marker = list(size = 17, color = AMS_COLORS$primary,
                                  line = list(color = "#070707", width = 2)),
                    hovertemplate = "%{y}: %{x:.0f}% of group avg<extra></extra>") |>
        add_markers(x = ~vs_mdb, name = "vs 80-min benchmark",
                    marker = list(size = 17, color = AMS_COLORS$gold,
                                  symbol = "diamond",
                                  line = list(color = "#070707", width = 2)),
                    hovertemplate = "%{y}: %{x:.0f}% of benchmark<extra></extra>") |>
        layout(xaxis = list(title = "% (per-minute rate)", range = c(0, xmax),
                            ticksuffix = "%", automargin = TRUE),
               yaxis = list(title = "", automargin = TRUE,
                            tickfont = list(size = 13)),
               legend = list(orientation = "h", y = -0.3, yanchor = "top",
                             x = 0),
               shapes = list(
                 zone_rect(90, 110, "rgba(170,255,0,0.07)", axis = "x"),
                 list(type = "line", yref = "paper", y0 = 0, y1 = 1,
                      x0 = 100, x1 = 100,
                      line = list(dash = "dash", color = "#6A6A6A",
                                  width = 1)))) |>
        ams_plotly_layout(sprintf("%s: %d min, %s",
                                  input$athlete, round(me$match_minutes),
                                  me$position_group),
                          margin_b = 110)
    })

    # ---- Group detail table: per-minute rates, selected athlete highlighted -
    output$group_table <- renderReactable({
      req(input$athlete)
      d  <- match_day()
      me <- d |> filter(athlete_name == input$athlete)
      validate(need(nrow(me) == 1, "Athlete did not feature in this match."))

      tbl <- d |>
        filter(position_group == me$position_group) |>
        transmute(
          Athlete = athlete_name,
          Min = round(match_minutes),
          `m/min` = round(distance / match_minutes, 1),
          `HSR/min` = round(hsr_distance / match_minutes, 2),
          `HMLD/min` = round(hmld / match_minutes, 1),
          `A+D/min` = round(ad / match_minutes, 2),
          `PL/min` = round(player_load / match_minutes, 1),
          `Imp/min` = round(contacts / match_minutes, 2)
        ) |>
        arrange(desc(`m/min`))
      if (!isTRUE(data()$has_hmld)) tbl <- select(tbl, -`HMLD/min`)
      if (!isTRUE(data()$has_load)) tbl <- select(tbl, -`PL/min`)
      if (all(is.na(tbl$`Imp/min`))) tbl <- select(tbl, -`Imp/min`)

      reactable(
        tbl, compact = TRUE, defaultPageSize = 15,
        rowStyle = function(index) {
          if (tbl$Athlete[index] == input$athlete)
            list(background = "rgba(170,255,0,0.12)", fontWeight = 700,
                 borderLeft = paste("3px solid", AMS_COLORS$primary))
        },
        theme = ams_react_theme
      )
    })
  })
}
