# ==============================================================================
# season_plan.R -- Season Plan loader + "due by today" pace
#
# Source of truth: data/season_plan.xlsx, sheet 'Season Plan'. One row per
# week (Mon-Sun): macro, meso, focus, per-metric load multipliers, match date,
# opponent, and a day type for each weekday. The Season Plan tab draws it and
# the Home tab uses the day types to work out how much of the week's load is
# due by today (sessions completed / sessions planned).
#
# Sourced after global.R (app.R sources global.R first, then the rest).
# ==============================================================================

SEASON_PLAN_XLSX <- "data/season_plan.xlsx"
PLAN_DAYS <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
SESSION_DAY_TYPES <- c("Train", "Captain's run")   # count toward pace

load_season_plan <- function(path = SEASON_PLAN_XLSX) {
  empty <- tibble(week_start = as.Date(character()), plan_week = character(),
                  macro = character(), meso = character(), focus = character(),
                  m_td = numeric(), m_hmld = numeric(), m_hsr = numeric(),
                  m_ad = numeric(), match_date = as.Date(character()),
                  opponent = character(), sessions = integer())
  if (!file.exists(path)) return(empty)
  tryCatch({
    raw <- readxl::read_excel(path, sheet = "Season Plan")
    chr <- function(x) { x <- as.character(x); x[x %in% c("", "NA")] <- NA; x }
    out <- tibble(
      week_start = as.Date(raw$week_start),
      plan_week  = chr(raw$plan_week),
      macro      = chr(raw$macro),
      meso       = chr(raw$meso),
      focus      = chr(raw$focus),
      m_td       = suppressWarnings(as.numeric(raw$m_td)),
      m_hmld     = suppressWarnings(as.numeric(raw$m_hmld)),
      m_hsr      = suppressWarnings(as.numeric(raw$m_hsr)),
      m_ad       = suppressWarnings(as.numeric(raw$m_ad)),
      match_date = as.Date(raw$match_date),
      opponent   = chr(raw$opponent)
    )
    for (d in PLAN_DAYS) out[[d]] <- chr(raw[[d]])
    # Recount here rather than trust the sheet's formula column: a file saved
    # by a tool that doesn't recalculate would otherwise read as 0 sessions.
    out$sessions <- rowSums(sapply(PLAN_DAYS, function(d)
      out[[d]] %in% SESSION_DAY_TYPES))
    out |> filter(!is.na(week_start)) |> arrange(week_start)
  }, error = function(e) {
    message("season_plan.R: could not read ", path, ": ", conditionMessage(e))
    empty
  })
}

SEASON_PLAN <- load_season_plan()

# The plan row for the week containing `date` (Mon-Sun), or NULL.
plan_week_for <- function(date = Sys.Date(), plan = SEASON_PLAN) {
  ws <- lubridate::floor_date(as.Date(date), "week", week_start = 1)
  row <- plan |> filter(week_start == ws)
  if (nrow(row) == 1) row else NULL
}

# Share of the week's planned sessions completed before `date` (0-1).
# Sessions happen during the day and GPS lands after, so today's session is
# not counted as due until tomorrow. Returns NA when the week has no plan, so
# callers can fall back to the old full-week comparison rather than guessing.
due_fraction <- function(date = Sys.Date(), plan = SEASON_PLAN) {
  row <- plan_week_for(date, plan)
  if (is.null(row) || row$sessions == 0) return(NA_real_)
  idx <- lubridate::wday(as.Date(date), week_start = 1)   # Mon = 1
  done <- if (idx > 1)
    sum(vapply(PLAN_DAYS[seq_len(idx - 1)],
               function(d) row[[d]] %in% SESSION_DAY_TYPES, logical(1)))
  else 0
  done / row$sessions
}

# Colours for the week-focus strip. Lightness differs between neighbours so
# the strip still reads for colour-blind staff.
FOCUS_COLOURS <- c(
  "Pre-season build"      = "#3EE6D0",
  "Normal load"           = "#AAFF00",
  "Pre-taper"             = "#6FA81A",
  "PEAK - taper"          = "#D4AF37",
  "Reload"                = "#4F7A12",
  "DELOAD - recovery"     = "#5B6B80",
  "DELOAD - Thanksgiving" = "#5B6B80",
  "Off-season"            = "#3A3A3A",
  "Testing week"          = "#B784F5"
)
focus_colour <- function(f) {
  out <- unname(FOCUS_COLOURS[f])
  out[is.na(out)] <- "#262626"
  out
}
