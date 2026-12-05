# ==============================================================================
# app.R -- Rugby Union Athlete Management System
# Run locally: shiny::runApp("rugby-ams")
#
# Environment variables (see DEPLOYMENT.md):
#   APP_PASSWORD              shared password for the login gate
#   GS4_SERVICE_ACCOUNT_JSON  service-account key (path or JSON text)
#   AVAILABILITY_SHEET_ID     sheet the availability board writes to
#   GPS_SHEET_ID / WELLNESS_SHEET_ID / TESTING_SHEET_ID  (optional overrides)
#   CATAPULT_API_TOKEN        optional; switches GPS to the OpenField API
# ==============================================================================

# ------------------------------------------------------------------------------
# Locate the app directory before anything else.
# A hosted deploy can start the R process at the REPOSITORY ROOT rather than
# the folder holding app.R (e.g. when the repo keeps everything inside a
# rugby-ams/ subfolder). If that happens, "R/" and "data/" resolve to nothing:
# no packages load, no modules exist, and the first error you see is a
# baffling `could not find function "page_fluid"`. So: find R/global.R, move
# there, and fail loudly with a useful message if it genuinely isn't present.
# ------------------------------------------------------------------------------
if (!file.exists(file.path("R", "global.R"))) {
  subdirs <- list.dirs(".", recursive = FALSE)
  hit <- subdirs[file.exists(file.path(subdirs, "R", "global.R"))]
  if (length(hit) >= 1) {
    setwd(hit[1])   # also makes data/ paths (roster, workbook) resolve
    message("app.R: switched working directory to ", normalizePath(getwd()))
  } else {
    # List what IS here -- a missing R/ folder is almost always an upload
    # that dropped nested directories, and seeing the actual contents
    # settles it immediately instead of guessing from the logs.
    here <- sort(list.files(".", all.files = TRUE, no.. = TRUE))
    stop("Cannot find R/global.R from '", normalizePath(getwd()), "'.\n",
         "Contents of that directory: ",
         if (length(here)) paste(here, collapse = ", ") else "(empty)", "\n",
         "Expected app.R alongside an R/ folder (14 .R files) and a data/ ",
         "folder. If R/ is absent, the upload dropped nested directories -- ",
         "re-upload the R and data folders to the repository.")
  }
}

# Record where the app actually loaded its code from, and whether another
# copy of R/global.R exists elsewhere in the deployment. Two copies is the
# quiet failure mode behind "the file is on GitHub but the app is still
# running old code": uploads land in one copy, the app loads the other.
APP_DIR_INFO <- tryCatch({
  wd <- normalizePath(getwd(), winslash = "/")
  parent <- dirname(wd)
  cand <- c(parent, list.dirs(parent, recursive = FALSE),
            list.dirs(wd, recursive = FALSE))
  others <- character(0)
  for (d in unique(cand)) {
    p <- file.path(d, "R", "global.R")
    if (file.exists(p)) {
      dn <- normalizePath(d, winslash = "/")
      if (!identical(dn, wd)) others <- c(others, dn)
    }
  }
  list(wd = wd, others = unique(others))
}, error = function(e) list(wd = "unknown", others = character(0)))

# Source global.R FIRST -- it attaches every package. The rest of R/ runs
# top-level code (constant tables built with tribble(), etc.) that needs
# those packages already loaded. Sourcing the folder alphabetically would
# put data_sources.R ahead of global.R and fail on a clean machine.
source(file.path("R", "global.R"))
rest <- setdiff(list.files("R", full.names = TRUE, pattern = "\\.R$"),
                file.path("R", "global.R"))
for (f in rest) source(f)

app_password <- function() Sys.getenv("APP_PASSWORD", "")

# ------------------------------------------------------------------------------
# Main interface: side rail + hidden-tab content area (Dec 2026 redesign).
# The rail's buttons call amsNav() (www/ams.js), which sets input$nav_to; the
# server then switches the hidden navset. Rendered *after* login, keeping
# athlete medical data off the page until authenticated.
# ------------------------------------------------------------------------------
AMS_TABS <- list(
  list("home",         "Home",                 "house"),
  list("plan",         "Season Plan",          "calendar-days"),
  list("availability", "Availability",         "user-check"),
  list("hub",          "Load Management Hub",  "gauge-high"),
  list("analyzer",     "Match Analyzer",       "trophy"),
  list("vaccine",      "Speed Vaccine",        "bolt"),
  list("wellness",     "Wellness",             "bed"),
  list("testing",      "Testing",              "dumbbell"),
  list("individual",   "Individual Report",    "id-card")
)
app_body <- function() {
  rail <- tags$aside(
    class = "ams-rail",
    div(class = "ams-brand",
        tags$img(src = "img/eagle.png", alt = "Life University Eagles"),
        div(div(class = "ams-brand-name", "Life U Rugby"),
            div(class = "ams-brand-sub", "Performance AMS"))),
    tags$nav(class = "ams-nav", `aria-label` = "Sections",
             lapply(seq_along(AMS_TABS), function(i) {
               t <- AMS_TABS[[i]]
               tags$button(type = "button",
                           class = paste("ams-nav-btn", if (i == 1) "active"),
                           `data-nav` = t[[1]], onclick = "amsNav(this)",
                           icon(t[[3]]), t[[2]])
             })),
    div(class = "ams-feeds",
        div(class = "ams-feeds-lbl", "Data feeds"),
        uiOutput("data_status"))
  )

  main <- tags$main(
    class = "ams-main",
    navset_hidden(
      id = "main_nav",
      nav_panel_hidden("home",         mod_home_ui("home")),
      nav_panel_hidden("plan",         mod_season_plan_ui("plan")),
      nav_panel_hidden("availability", mod_availability_ui("availability")),
      # The Hub also hosts the Weekly Load, Longitudinal and Positional
      # tables (collapsed), so those modules' servers keep running below.
      nav_panel_hidden("hub",          mod_load_hub_ui("hub")),
      nav_panel_hidden("analyzer",     mod_match_analyzer_ui()),
      nav_panel_hidden("vaccine",      mod_speed_vaccine_ui("vaccine")),
      nav_panel_hidden("wellness",     mod_wellness_ui("wellness")),
      nav_panel_hidden("testing",      mod_testing_ui("testing")),
      nav_panel_hidden("individual",   mod_individual_ui("individual"))
    )
  )
  div(class = "ams-shell", rail, main)
}

login_screen <- function(msg = NULL) {
  div(
    style = "max-width:400px;margin:12vh auto;",
    card(
      card_header(div(class = "d-flex align-items-center gap-3",
                      tags$img(src = "img/eagle.png", alt = "", width = 48),
                      "Life University Rugby AMS")),
      p(class = "text-muted small",
        "This dashboard contains athlete medical and performance data.
         Enter the staff password to continue."),
      passwordInput("pw", NULL, placeholder = "Password"),
      actionButton("login", "Sign in", class = "btn-primary w-100"),
      if (!is.null(msg))
        p(class = "small mt-2 mb-0",
          style = paste0("color:", AMS_COLORS$red), msg)
    )
  )
}

# page_fluid (NOT page_fillable): content should flow down the page and
# scroll, not be squeezed to fit the window.
ui <- page_fluid(
  theme = ams_theme,
  tags$head(
    tags$title("Life University Rugby AMS"),
    tags$link(rel = "stylesheet", href = paste0(
      "https://fonts.googleapis.com/css2?family=Barlow+Condensed:",
      "wght@500;600;700&display=swap")),
    tags$link(rel = "stylesheet", href = "ams.css"),
    tags$script(src = "ams.js")
  ),
  uiOutput("shell")
)

server <- function(input, output, session) {

  # No password configured -> app is open. That's convenient locally and
  # dangerous when hosted, so an unmissable banner says so.
  authed <- reactiveVal(!nzchar(app_password()))
  login_msg <- reactiveVal(NULL)

  observeEvent(input$login, {
    if (identical(input$pw, app_password())) {
      authed(TRUE)
      login_msg(NULL)
    } else {
      login_msg("Incorrect password.")
    }
  })

  output$shell <- renderUI({
    if (!authed()) return(login_screen(login_msg()))
    stale <- tryCatch(
      if (exists("stale_source_files")) stale_source_files() else character(0),
      error = function(e) character(0))

    # If stale_source_files() doesn't exist, global.R itself is out of date
    # -- report that explicitly rather than showing nothing, which is
    # indistinguishable from "everything is fine".
    if (!exists("stale_source_files"))
      stale <- c(stale, "R/global.R (older than app.R)")

    tagList(
      if (!nzchar(app_password()))
        div(style = paste0("background:", AMS_COLORS$red,
                           ";color:white;padding:5px 12px;font-weight:600;",
                           "font-size:0.82rem;"),
            "No APP_PASSWORD set — this deployment is unprotected."),
      # Names files whose deployed copy is older than the code expects, so a
      # partial upload is visible immediately rather than looking like a
      # feature that silently failed.
      if (length(stale))
        div(style = paste0("background:", AMS_COLORS$gold,
                           ";color:#0A0A0A;padding:5px 12px;font-weight:600;",
                           "font-size:0.82rem;"),
            paste("Out-of-date file(s) on this deployment —",
                  "re-upload and republish:", paste(stale, collapse = ", "))),
      # Duplicate code trees: the app can only run one of them.
      if (length(APP_DIR_INFO$others))
        div(style = paste0("background:", AMS_COLORS$red,
                           ";color:white;padding:5px 12px;font-weight:600;",
                           "font-size:0.80rem;"),
            paste0("Two copies of the code are deployed. Running from: ",
                   APP_DIR_INFO$wd, " — another R/global.R also exists at: ",
                   paste(APP_DIR_INFO$others, collapse = ", "),
                   ". Delete the copy you are NOT editing.")),
      div(style = paste0("background:#151515;color:#8A8A8A;padding:3px 12px;",
                         "font-size:0.70rem;"),
          paste("Running from:", APP_DIR_INFO$wd)),
      app_body()
    )
  })

  # Everything below is initialised ONCE, after login: modules populate their
  # dropdowns on startup, so they must not run before their UI exists.
  #
  # NB: a plain observeEvent(authed(), ..., once = TRUE) is a trap here. It
  # fires on the initial value too -- FALSE whenever a password is set -- and
  # `once` then destroys the observer before login ever happens, leaving every
  # output blank. An explicit latch is unambiguous.
  modules_started <- reactiveVal(FALSE)

  observe({
    req(authed(), !modules_started())
    modules_started(TRUE)

    # Single load at startup; refreshes every 15 min for live deployments.
    # Wrapped so a bad sheet read surfaces as a notification rather than
    # taking the R process down -- module observers call this, and an error
    # inside an observer disconnects every user.
    load_failed <- reactiveVal(NULL)
    app_data <- reactive({
      invalidateLater(15 * 60 * 1000, session)
      tryCatch({
        d <- load_all_data(weeks = 10)
        load_failed(NULL)
        d
      }, error = function(e) {
        load_failed(conditionMessage(e))
        # Demo data keeps the app usable and obviously-not-live (the navbar
        # badges read DEMO) instead of a blank disconnected screen.
        roster <- generate_dummy_roster()
        list(roster = roster,
             gps = derive_vmax(generate_dummy_gps(roster, 10)),
             wellness = generate_dummy_wellness(roster, 10),
             testing = tibble(athlete_name = character(),
                              test_date = as_date(character()),
                              metric = character(), value = numeric()),
             testing_metrics = character(),
             has_hmld = TRUE, has_load = TRUE,
             live = c(gps = FALSE, wellness = FALSE, testing = FALSE))
      })
    })

    observeEvent(load_failed(), {
      req(load_failed())
      showNotification(
        paste("Could not load live data — showing demo data instead.",
              "Detail:", load_failed()),
        type = "error", duration = NULL)
    })

    # Shared derived reactives -- computed once, consumed by several modules.
    wellness_scored <- reactive(compute_wellness_scores(app_data()$wellness))
    vaccine_status  <- reactive(compute_speed_vaccine(app_data()$gps))

    # Weekly module returns the selected pre-season week; the Home briefing
    # uses it so both screens report against the same forecast.
    pre_week <- mod_weekly_load_server("weekly", app_data)

    mod_home_server("home", app_data, wellness_scored, vaccine_status,
                    pre_week)
    mod_availability_server("availability", app_data,
                            wellness_scored, vaccine_status)
    mod_longitudinal_server("longitudinal", app_data)
    mod_speed_vaccine_server("vaccine", vaccine_status, app_data)
    mod_positional_server("positional", app_data)
    mod_match_minutes_server("minutes", app_data)
    mod_match_day_server("matchday", app_data)
    mod_wellness_server("wellness", app_data, wellness_scored)
    mod_testing_server("testing", app_data)
    mod_individual_server("individual", app_data, wellness_scored,
                          vaccine_status)
    mod_season_plan_server("plan")
    mod_load_hub_server("hub", app_data)

    # Side rail -> hidden navset (see app_body / www/ams.js).
    observeEvent(input$nav_to, nav_select("main_nav", input$nav_to))

    output$data_status <- renderUI({
      live <- app_data()$live
      lbl <- function(ok, name) span(
        class = "badge me-1",
        style = paste0("background:",
                       if (isTRUE(ok)) AMS_COLORS$green else AMS_COLORS$grey),
        paste(name, if (isTRUE(ok)) "LIVE" else "DEMO"))
      # The stamp is a diagnostic, so it must never be able to break the
      # badges it sits next to. If R/global.R on the server is older than
      # app.R these objects won't exist -- say so plainly instead of
      # erroring, because that mismatch is exactly what the stamp is for.
      stamp <- tryCatch(
        if (exists("APP_VERSION")) APP_VERSION else "version: global.R stale",
        error = function(e) "version: unavailable")
      built <- tryCatch(
        if (exists("app_build_time")) app_build_time() else "",
        error = function(e) "")

      tagList(
        div(class = "d-flex flex-wrap gap-1",
            lbl(live["gps"], "GPS"), lbl(live["wellness"], "Wellness"),
            lbl(live["testing"], "Testing")),
        div(style = "font-size:0.7rem;color:#8A8A8A;margin-top:6px",
            title = paste("Build", built), stamp))
    })
  })
}

shinyApp(ui, server)

