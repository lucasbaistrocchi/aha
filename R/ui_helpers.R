# ==============================================================================
# ui_helpers.R -- shared building blocks for the Dec 2026 redesign
#
# Every tab is laid out the same way:
#   tab_header()  kicker + big title + one-line description
#   toolbar()     the tab's filters in one horizontal strip (replaces the old
#                 left-hand "Controls" cards, so charts get the full width)
#   stat_card()   headline number (replaces bslib value_box, whose solid
#                 colour fills clashed with the black/lime/gold look)
# Styling lives in www/ams.css.
# ==============================================================================

tab_header <- function(kicker, title, lede = NULL) {
  div(class = "tab-head",
      div(div(class = "tab-kicker", kicker),
          h1(class = "tab-title", title)),
      if (!is.null(lede)) p(class = "tab-lede", lede))
}

# Inputs side by side; wraps on narrow screens. `note` sits under the strip
# for the guidance text that used to live in helpText() inside the cards.
toolbar <- function(..., note = NULL) {
  div(class = "ams-toolbar-wrap",
      div(class = "ams-toolbar", ...),
      if (!is.null(note)) p(class = "tab-note", note))
}

# tone: "ink" (white), "lime", "gold" or "red" -- colours the number only.
stat_card <- function(label, value, sub = NULL, tone = "ink", icon = NULL) {
  div(class = paste0("kpi tone-", tone),
      div(class = "kpi-top",
          div(class = "kpi-lbl", label),
          if (!is.null(icon)) span(class = "kpi-ico", icon)),
      div(class = "kpi-num", value),
      if (!is.null(sub)) div(class = "kpi-sub", sub))
}

# Card header with a title on the left and controls/buttons on the right.
head_row <- function(title, ...) {
  div(class = "hdr-row", span(title),
      div(class = "d-flex align-items-center gap-2 flex-wrap hdr-tools", ...))
}
