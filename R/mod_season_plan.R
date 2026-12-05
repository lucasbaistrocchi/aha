# ==============================================================================
# mod_season_plan.R -- Season Plan tab: year strip + selected week microcycle
# Reads SEASON_PLAN (R/season_plan.R). Edit data/season_plan.xlsx and restart.
# ==============================================================================

# "Dec 5" rather than "Dec 05".
fmt_day <- function(d) sub(" 0", " ", format(d, "%b %d"))

# NA-safe fallback (global.R's null-default operator only catches NULL).
nz <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x[1]) ||
                         !nzchar(x[1])) y else x

SEASON_PLAN_CSS <- "
.sp-head{display:flex;flex-wrap:wrap;justify-content:space-between;
  align-items:flex-end;gap:16px;margin:8px 0 16px}
.sp-kicker{font-family:'Barlow Condensed';font-weight:600;font-size:13px;
  letter-spacing:.1em;text-transform:uppercase;color:#AAFF00}
.sp-title{font-family:'Bebas Neue';font-size:60px;line-height:.95;margin:4px 0 0}
.sp-lede{max-width:460px;color:#C9C9C9;font-size:14px;margin:0}
.sp-scroll{overflow-x:auto}
.sp-grid{min-width:1060px;display:flex;flex-direction:column;gap:6px}
.sp-row{display:grid;column-gap:2px;align-items:stretch;
  grid-template-columns:96px repeat(var(--weeks),minmax(0,1fr))}
.sp-lbl{font-family:'Barlow Condensed';font-weight:600;font-size:12px;
  letter-spacing:.08em;text-transform:uppercase;color:#9A9A9A;
  display:flex;align-items:center}
.sp-month{font-size:12px;color:#9A9A9A;border-left:1px solid #2A2A2A;padding-left:4px}
.sp-macro,.sp-meso{border-radius:6px;padding:0 8px;display:flex;align-items:center;
  font-size:12px;font-weight:700;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.sp-macro{background:#1E1E1E;border:1px solid #333}
.sp-meso{background:#171F08;color:#AAFF00}
.sp-empty{background:#191919 !important;color:#8A8A8A !important;border:1px dashed #333}
.sp-wk{position:relative;display:flex;align-items:flex-end;border:0;padding:0;
  background:transparent;border-radius:4px;cursor:pointer}
.sp-wk.on{background:#2A2A2A}
.sp-wk.today{outline:2px solid #EDEDED;outline-offset:-2px}
.sp-fill{display:block;width:100%;border-radius:3px}
.sp-dot{justify-self:center;align-self:center;width:8px;height:8px;border-radius:50%}
.sp-dot.on{background:#EDEDED}
.sp-legend{display:flex;flex-wrap:wrap;gap:16px;margin-top:16px;padding-top:12px;
  border-top:1px solid #1F1F1F;font-size:13px;color:#C9C9C9}
.sp-legend>span{display:flex;align-items:center;gap:6px}
.sp-sw{display:inline-block;width:12px;height:12px;border-radius:3px}
.sp-sw-dot{width:8px;height:8px;border-radius:50%;background:#EDEDED}
.sp-week-head{display:flex;flex-wrap:wrap;justify-content:space-between;gap:16px;
  margin-bottom:18px}
.sp-week-title{font-family:'Bebas Neue';font-size:38px;margin:4px 0 0}
.sp-facts{display:flex;flex-wrap:wrap;gap:10px 28px;font-size:14px}
.sp-val{font-weight:600;margin-top:2px}
.sp-days{display:grid;grid-template-columns:repeat(7,minmax(0,1fr));gap:10px}
.sp-day{min-height:104px;border-radius:12px;padding:12px;display:flex;
  flex-direction:column;gap:2px}
.sp-day.train{background:#1B2A06;border:1px solid #AAFF0055}
.sp-day.match{background:#D4AF37;color:#0A0A0A}
.sp-day.off{background:#161616;color:#8A8A8A;border:1px solid #222}
.sp-dow{font-family:'Barlow Condensed';font-weight:700;font-size:14px;
  letter-spacing:.06em;text-transform:uppercase}
.sp-date{font-size:12px;opacity:.75}
.sp-type{margin-top:auto;font-weight:700;font-size:14px}
@media (max-width:700px){.sp-days{grid-template-columns:repeat(2,minmax(0,1fr))}}
"

mod_season_plan_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$style(HTML(SEASON_PLAN_CSS)),
    div(class = "sp-head",
        div(div(class = "sp-kicker", "Aug 2026 to Jul 2027"),
            h1(class = "sp-title", "Season Plan")),
        p(class = "sp-lede",
          "Macrocycle, mesocycles and weekly focus. Click a week to see its",
          "microcycle. This week is outlined.")),
    card(card_body(uiOutput(ns("strip")))),
    card(card_body(uiOutput(ns("week"))))
  )
}

mod_season_plan_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    plan <- SEASON_PLAN
    this_week <- lubridate::floor_date(Sys.Date(), "week", week_start = 1)
    sel <- reactiveVal({
      i <- which(plan$week_start == this_week)
      if (length(i)) i else 1L
    })
    observeEvent(input$pick, sel(as.integer(input$pick)))

    # Consecutive weeks sharing a value become one block spanning their columns.
    spans <- function(x) {
      x[is.na(x)] <- "[Not planned]"
      r <- rle(x)
      ends <- cumsum(r$lengths)
      data.frame(label = r$values, start = ends - r$lengths + 1,
                 n = r$lengths, stringsAsFactors = FALSE)
    }
    grid_row <- function(label, cells, height) {
      div(class = "sp-row", style = paste0("height:", height, "px"),
          span(class = "sp-lbl", label), cells)
    }
    block <- function(s, cls) lapply(seq_len(nrow(s)), function(k)
      span(class = paste(cls, if (startsWith(s$label[k], "[")) "sp-empty"),
           style = sprintf("grid-column:%d / span %d", s$start[k] + 1, s$n[k]),
           title = s$label[k], s$label[k]))

    output$strip <- renderUI({
      validate(need(nrow(plan) > 0,
        "No season plan found. Add data/season_plan.xlsx and restart the app."))
      n <- nrow(plan)
      months <- spans(format(plan$week_start, "%b"))
      bars <- lapply(seq_len(n), function(i) {
        m <- plan$m_td[i]
        h <- if (is.na(m)) 8 else round(m / 2.7 * 60)
        tags$button(
          type = "button",
          class = paste("sp-wk", if (i == sel()) "on",
                        if (plan$week_start[i] == this_week) "today"),
          `aria-label` = paste0(fmt_day(plan$week_start[i]), ": ",
                                nz(plan$plan_week[i], "not planned")),
          onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})",
                            session$ns("pick"), i),
          span(class = "sp-fill",
               style = sprintf("height:%dpx;background:%s", h,
                               focus_colour(plan$focus[i]))))
      })
      dots <- lapply(seq_len(n), function(i)
        span(class = paste("sp-dot", if (!is.na(plan$match_date[i])) "on")))
      present <- intersect(names(FOCUS_COLOURS), plan$focus)
      present <- present[!duplicated(focus_colour(present))]

      tagList(
        div(class = "sp-scroll",
            div(class = "sp-grid", style = sprintf("--weeks:%d", n),
                grid_row("Month", block(months, "sp-month"), 20),
                grid_row("Macro", block(spans(plan$macro), "sp-macro"), 34),
                grid_row("Meso", block(spans(plan$meso), "sp-meso"), 30),
                grid_row("Week focus", bars, 72),
                grid_row("Match", dots, 18))),
        div(class = "sp-legend",
            lapply(present, function(f)
              span(span(class = "sp-sw",
                        style = paste0("background:", focus_colour(f))),
                   sub(" - .*", "", f))),
            span(span(class = "sp-sw sp-sw-dot"), "Match Saturday"),
            span(class = "text-muted",
                 "Bar height = weekly load as a multiple of match load"))
      )
    })

    output$week <- renderUI({
      req(nrow(plan) > 0)
      w <- plan[sel(), ]
      days <- lapply(seq_along(PLAN_DAYS), function(k) {
        d <- PLAN_DAYS[k]
        type <- w[[d]]
        kind <- if (is.na(type)) "off"
                else if (type == "Match") "match"
                else if (type %in% c("Off", "Recovery")) "off" else "train"
        md <- if (!is.na(w$match_date))
          as.integer(w$week_start + k - 1 - w$match_date) else NA
        md_lbl <- if (is.na(md)) "" else if (md == 0) "MD"
                  else sprintf("MD%+d", md)
        div(class = paste("sp-day", kind),
            div(class = "sp-dow", d),
            div(class = "sp-date", fmt_day(w$week_start + k - 1)),
            div(class = "sp-type", if (is.na(type)) "Not set" else type),
            div(class = "sp-date", md_lbl))
      })
      fact <- function(lbl, val) div(div(class = "sp-lbl", lbl),
                                     div(class = "sp-val", val))
      mult <- if (is.na(w$m_td)) "Not set" else
        sprintf("x%.2f TD | x%.2f HSR | x%.2f A+D", w$m_td, w$m_hsr, w$m_ad)
      match_txt <- if (is.na(w$match_date)) "No match" else
        paste(format(w$match_date, "%a"), fmt_day(w$match_date), "vs",
              nz(w$opponent, "opponent TBC"))

      tagList(
        div(class = "sp-week-head",
            div(div(class = "sp-kicker",
                    paste("Week of", fmt_day(w$week_start), "to",
                          fmt_day(w$week_start + 6))),
                h2(class = "sp-week-title",
                   nz(paste(c(w$plan_week, w$focus)[!is.na(c(w$plan_week, w$focus))],
                            collapse = ": "), "Not planned yet"))),
            div(class = "sp-facts",
                fact("Macro", nz(w$macro, "Not set")),
                fact("Meso", nz(w$meso, "Not set")),
                fact("Load", mult),
                fact("Match", match_txt),
                fact("Sessions", as.character(w$sessions)))),
        div(class = "sp-days", days)
      )
    })
  })
}
