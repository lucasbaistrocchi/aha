# ==============================================================================
# mod_match_analyzer.R -- Match Analyzer tab (Dec 2026)
#
# Merges the old Match Day and Match Minutes tabs into one page. There is no
# server of its own: the page lays out outputs from the Match Day module
# (namespace "matchday": heat grid, individual dot plot, group table, match
# PDF) and the Match Minutes module (namespace "minutes": chronic exposure).
# Top-up prescriptions were removed on purpose -- the coach writes those.
# ==============================================================================

mod_match_analyzer_ui <- function() {
  md <- NS("matchday")
  mm <- NS("minutes")
  tagList(
    tab_header("Match", "Match Analyzer",
               "One match against each position's 80-minute benchmark, then match exposure across recent games. Everything is per minute, so substitutes are judged on intensity, not totals."),
    toolbar(
      selectInput(md("match_date"), "Match", choices = NULL, width = "260px"),
      selectInput(md("athlete"), "Athlete", choices = NULL, width = "220px"),
      div(class = "toolbar-push"),
      downloadButton(md("export_pdf"), "Match report PDF", class = "btn-sm")
    ),
    card(
      card_header(head_row("Squad output vs benchmark",
                           span(class = "hdr-note", "selected match"))),
      uiOutput(md("vs_bench_ui"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Athlete vs group and benchmark"),
        plotlyOutput(md("indiv_plot"), height = "320px")
      ),
      card(
        card_header(head_row("Position group detail",
                             span(class = "hdr-note", "per-minute rates"))),
        reactableOutput(md("group_table"))
      )
    ),
    card(
      card_header(head_row(
        "Match exposure",
        div(class = "toolbar-slider hdr-slider",
            sliderInput(mm("n_matches"), "Last N matches",
                        min = 2, max = 6, value = 3, step = 1, width = "200px")),
        downloadButton(mm("export_exposure"), "PDF", class = "btn-sm"))),
      p(class = "tab-note mt-0 mb-2",
        "Minutes and load across the last N matches. High exposure (75%+ of available minutes): manage freshness. Low exposure (under 40%): selection isn't providing match load, so conditioning has to."),
      uiOutput(mm("exposure_ui")),
      reactableOutput(mm("exposure_table"))
    )
  )
}
