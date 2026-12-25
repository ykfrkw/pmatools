# step3_evidence_ui.R - the stat tiles and compact pictures of section 2
#
# Paints what R/step3_evidence.R and R/step3_evidence_answers.R model: a row
# of stat tiles and one small picture per domain - a weight bar with the
# dominance cut-off (Risk of bias), a stacked bar of study estimates by zone
# (Inconsistency), the pooled interval on a number line against the
# threshold band (Imprecision), the four PICO answers (Indirectness) and a
# funnel of the study estimates (Publication bias).
#
# What it reads: a model list(tiles =, visual =). What it produces: HTML and
# inline SVG. Colours are never written here: every mark carries a class that
# www/domain-page.css paints from the theme tokens, so a token change reaches
# the pictures with no edit here. Every picture is role="img" with an
# aria-label stating its numbers, and the same numbers are on screen in a
# legend line, so nothing is carried by colour or by the picture alone.
#
# THE RULE FOR A NEW HELPER: it belongs here when it draws a section 2 model.
# It may not compute anything a model did not hand it beyond pixel positions.
# step3_server() calls step3_evidence_ui() from the evidence_<key> outputs.

.ev_svg <- function(width, height, label, ...) {
  htmltools::tags$svg(
    xmlns = "http://www.w3.org/2000/svg", class = "pma-ev-svg",
    viewBox = sprintf("0 0 %d %d", width, height),
    preserveAspectRatio = "xMidYMid meet",
    role = "img", `aria-label` = label, ...)
}
.ev_r <- function(x) formatC(x, digits = 1, format = "f")
# One legend entry: the swatch and its words, kept together when they wrap.
.ev_key <- function(class, text) {
  htmltools::span(class = "pma-ev-legend-item",
                  htmltools::span(class = paste("pma-ev-key", class)), text)
}

step3_evidence_tiles_ui <- function(tiles, scope) {
  if (!length(tiles)) return(NULL)
  htmltools::div(
    class = "pma-ev-tiles",
    lapply(seq_along(tiles), function(i) {
      t <- tiles[[i]]
      label <- if (!is.null(t$term)) {
        pma_glossary_term(t$term, t$label, scope = paste0(scope, "-t", i))
      } else t$label
      htmltools::div(
        class = paste("pma-ev-tile", if (!isTRUE(t$available)) "pma-ev-na"),
        htmltools::div(class = "pma-ev-label", label),
        htmltools::div(class = "pma-ev-value", t$value),
        if (!is.null(t$note)) htmltools::div(class = "pma-ev-note", t$note))
    }))
}

.ev_weight_bar <- function(v) {
  share <- max(0, min(1, v$share))
  what <- if (identical(v$basis, "count")) "of the studies" else "of the weight"
  label <- sprintf("High risk of bias studies carry %.0f%% %s%s.",
                   100 * share, what,
                   if (is.finite(v$gate))
                     sprintf("; the dominance cut-off is %.0f%%", 100 * v$gate)
                   else "")
  htmltools::div(
    class = "pma-ev-visual",
    htmltools::div(
      class = "pma-ev-bar", role = "img", `aria-label` = label,
      htmltools::span(class = "pma-ev-seg pma-ev-seg-high",
                      style = sprintf("width: %.1f%%;", 100 * share)),
      htmltools::span(class = "pma-ev-seg pma-ev-seg-low",
                      style = sprintf("width: %.1f%%;", 100 * (1 - share))),
      if (is.finite(v$gate)) {
        htmltools::span(class = "pma-ev-gate",
                        style = sprintf("left: %.1f%%;", 100 * v$gate),
                        htmltools::span(class = "pma-ev-gate-label",
                                        sprintf("cut-off %.0f%%",
                                                100 * v$gate)))
      }),
    htmltools::p(class = "pma-ev-legend",
      .ev_key("pma-ev-seg-high", sprintf("High risk of bias %.0f%%", 100 * share)),
      .ev_key("pma-ev-seg-low",
              sprintf("Low risk of bias %.0f%%", 100 * (1 - share))),
      htmltools::span(class = "pma-ev-legend-verdict",
        # "computed": the bar shows the arithmetic; a reviewer's Fig 7-2
        # answer may still have decided the node differently.
        if (isTRUE(v$dominated)) "- computed: dominated"
        else "- computed: not dominated")))
}

.ev_zone_bar <- function(v) {
  n <- v$counts
  total <- sum(n)
  names_shown <- c(above = "Above the threshold band",
                   within = "Within the band", below = "Below the band")
  if (!isTRUE(v$has_band)) {
    names_shown <- c(above = "Above no effect", within = "",
                     below = "Below no effect")
  }
  keep <- n > 0
  label <- paste0(paste(sprintf("%d %s", n[keep],
                                tolower(names_shown[keep])),
                        collapse = ", "),
                  sprintf(" (k = %d).", total))
  htmltools::div(
    class = "pma-ev-visual",
    htmltools::div(
      class = "pma-ev-bar", role = "img", `aria-label` = label,
      lapply(names(n)[keep], function(z) {
        htmltools::span(class = paste0("pma-ev-seg pma-ev-zone-", z),
                        style = sprintf("width: %.1f%%;", 100 * n[[z]] / total),
                        n[[z]])
      })),
    htmltools::p(class = "pma-ev-legend",
      lapply(names(n)[keep], function(z) {
        .ev_key(paste0("pma-ev-zone-", z),
                sprintf("%s: %d", names_shown[[z]], n[[z]]))
      })))
}

# The number line's scale, pure so a test can read it: `domain` (display
# units) contains the CI, the threshold band, the null and the estimate with
# a margin; `x()` maps a display value to a pixel on one scale for every
# mark; `ticks` are the null, the CI ends and the band edges, dropping any
# label that would overlap one already placed (that order is the priority).
STEP3_NUMBER_LINE_PX <- c(left = 20, right = 580)
STEP3_NUMBER_LINE_MIN_TICK_GAP <- 40
step3_number_line_scale <- function(v) {
  is_log <- isTRUE(v$log)
  tf <- if (is_log) log else identity
  inv <- if (is_log) exp else identity
  pts <- c(v$lower, v$upper, v$null, v$band, v$estimate)
  pts <- pts[is.finite(pts) & (!is_log | pts > 0)]
  span <- diff(range(tf(pts)))
  if (!is.finite(span) || span == 0) span <- 1
  lim <- range(tf(pts)) + c(-0.12, 0.12) * span
  left <- STEP3_NUMBER_LINE_PX[["left"]]
  right <- STEP3_NUMBER_LINE_PX[["right"]]
  x <- function(val) left + (tf(val) - lim[1]) / diff(lim) * (right - left)
  candidates <- unique(c(v$null, v$lower, v$upper, v$band))
  candidates <- candidates[is.finite(candidates) & (!is_log | candidates > 0)]
  ticks <- numeric(0)
  for (t in candidates) {
    if (all(abs(x(t) - x(ticks)) >= STEP3_NUMBER_LINE_MIN_TICK_GAP)) {
      ticks <- c(ticks, t)
    }
  }
  list(domain = inv(lim), x = x, ticks = sort(ticks))
}

.ev_number_line <- function(v) {
  scale <- step3_number_line_scale(v)
  x <- scale$x
  w <- 600
  left <- STEP3_NUMBER_LINE_PX[["left"]]
  right <- STEP3_NUMBER_LINE_PX[["right"]]
  lab <- function(val) formatC(val, digits = 2, format = "f")
  band <- v$band
  # A band whose lower side is 0 on a log axis (no decrease can reach an
  # absolute threshold) runs off the left edge.
  band_from <- if (length(band)) max(min(band), scale$domain[1L])
  # The CI sits on the axis row, so it reads as a stretch of the same line.
  marks <- list(
    if (length(band) == 2L) htmltools::tags$rect(
      class = "pma-ev-band", x = .ev_r(x(band_from)), y = "14",
      width = .ev_r(x(max(band)) - x(band_from)), height = "30"),
    htmltools::tags$line(class = "pma-ev-axis", x1 = left, x2 = right,
                         y1 = "44", y2 = "44"),
    htmltools::tags$line(class = "pma-ev-null", x1 = .ev_r(x(v$null)),
                         x2 = .ev_r(x(v$null)), y1 = "8", y2 = "50"),
    lapply(scale$ticks, function(t) htmltools::tags$line(
      class = "pma-ev-axis", x1 = .ev_r(x(t)), x2 = .ev_r(x(t)),
      y1 = "44", y2 = "49")),
    htmltools::tags$line(class = "pma-ev-ci", x1 = .ev_r(x(v$lower)),
                         x2 = .ev_r(x(v$upper)), y1 = "29", y2 = "29"),
    lapply(c(v$lower, v$upper), function(b) htmltools::tags$line(
      class = "pma-ev-ci", x1 = .ev_r(x(b)), x2 = .ev_r(x(b)),
      y1 = "23", y2 = "44")),
    if (is.finite(v$estimate)) htmltools::tags$circle(
      class = "pma-ev-est", cx = .ev_r(x(v$estimate)), cy = "29", r = "5"),
    lapply(scale$ticks, function(t) htmltools::tags$text(
      class = "pma-ev-tick", x = .ev_r(x(t)), y = "64",
      `text-anchor` = "middle", lab(t))))
  label <- sprintf(paste0("Pooled %s %s, 95%% CI %s to %s; no effect at %s%s."),
                   v$sm, if (is.finite(v$estimate)) lab(v$estimate) else "",
                   lab(v$lower), lab(v$upper), lab(v$null),
                   if (length(band) == 2L)
                     sprintf("; threshold band %s to %s", lab(min(band)),
                             lab(max(band)))
                   else "")
  htmltools::div(
    class = "pma-ev-visual",
    .ev_svg(w, 70, label, marks),
    htmltools::p(class = "pma-ev-legend",
      .ev_key("pma-ev-key-ci",
              sprintf("95%% CI %s to %s", lab(v$lower), lab(v$upper))),
      if (length(band) == 2L) {
        .ev_key("pma-ev-band", "band of unimportant effects")
      },
      .ev_key("pma-ev-key-null",
              sprintf("no effect (%s)%s", lab(v$null),
                      if (isTRUE(v$log)) "; log scale" else ""))))
}

.ev_pico <- function(v) {
  htmltools::tags$ol(
    class = "pma-ev-pico",
    lapply(v$rows, function(r) {
      lvl <- if (is.na(r$level)) "none" else r$level
      htmltools::tags$li(
        class = "pma-ev-pico-row",
        htmltools::span(class = "pma-ev-pico-letter", `aria-hidden` = "true",
                        r$letter),
        htmltools::span(class = "pma-ev-pico-text",
          htmltools::strong(r$element), htmltools::br(), r$answer),
        htmltools::span(class = paste0("pma-ev-leaf pma-ev-leaf-", lvl),
                        r$leaf))
    }))
}

.ev_funnel <- function(v) {
  w <- 300; h <- 150; left <- 10; right <- 290; top <- 10; bottom <- 140
  xs <- c(v$te, v$pooled - 1.96 * v$se_max, v$pooled + 1.96 * v$se_max)
  lim <- range(xs); if (diff(lim) == 0) lim <- lim + c(-1, 1)
  x <- function(t) left + (t - lim[1]) / diff(lim) * (right - left)
  y <- function(s) top + s / v$se_max * (bottom - top)
  tri <- sprintf("%s,%s %s,%s %s,%s",
                 .ev_r(x(v$pooled - 1.96 * v$se_max)), .ev_r(y(v$se_max)),
                 .ev_r(x(v$pooled)), .ev_r(y(0)),
                 .ev_r(x(v$pooled + 1.96 * v$se_max)), .ev_r(y(v$se_max)))
  label <- sprintf(paste0("Funnel plot of %d study estimates against their ",
                          "standard errors, around the pooled estimate."),
                   length(v$te))
  htmltools::div(
    class = "pma-ev-visual pma-ev-funnel",
    .ev_svg(w, h, label,
      htmltools::tags$polygon(class = "pma-ev-band", points = tri),
      htmltools::tags$line(class = "pma-ev-null", x1 = .ev_r(x(v$pooled)),
                           x2 = .ev_r(x(v$pooled)), y1 = top, y2 = bottom),
      lapply(seq_along(v$te), function(i) htmltools::tags$circle(
        class = "pma-ev-est", cx = .ev_r(x(v$te[i])), cy = .ev_r(y(v$se[i])),
        r = "3.5"))),
    htmltools::p(class = "pma-ev-legend",
      "Each dot is a study; larger studies sit higher. A gap on one side of ",
      "the triangle is what the funnel question asks about."))
}

step3_evidence_visual_ui <- function(visual) {
  switch(visual$type %||% "none",
    weight_bar  = .ev_weight_bar(visual),
    zone_bar    = .ev_zone_bar(visual),
    number_line = .ev_number_line(visual),
    pico        = .ev_pico(visual),
    funnel      = .ev_funnel(visual),
    htmltools::p(class = "pma-ev-legend pma-ev-none",
                 visual$reason %||% "Nothing to draw for this rating."))
}

# The whole of section 2's computed part. `scope` keeps glossary ids unique.
step3_evidence_ui <- function(model, scope) {
  if (is.null(model)) {
    return(htmltools::p(class = "pma-ev-legend pma-ev-none",
      "Run the analysis and set a threshold to see this domain's numbers."))
  }
  htmltools::div(class = "pma-ev",
    step3_evidence_tiles_ui(model$tiles, scope),
    step3_evidence_visual_ui(model$visual))
}
