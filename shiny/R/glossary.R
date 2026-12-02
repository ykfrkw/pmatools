# glossary.R - inline definitions for the jargon on the Step 3 domain pages
#
# Words such as I-squared, tau-squared, OIS, threshold, zone, dominance,
# surrogate and prediction interval reach a reviewer undefined. This file owns
# the one way the app defines them in place: a button-like <dfn> that opens a
# small popover on click (or Enter / Space), closes on Escape or a click
# elsewhere, and never uses a native title tooltip, which a keyboard or touch
# user cannot open. www/glossary.js does the opening and closing; the styles
# are in www/domain-page.css.
#
# What it reads: copy strings that mark a term as `{{key}}` or
# `{{key|shown text}}`, and the definitions in EDU_COPY$glossary
# (R/educational_copy.R). What it produces: htmltools tags - a term button
# with its hidden popover, or a whole marked-up sentence as a tagList.
# R/step3_domain_page.R and R/step3_evidence_ui.R are the callers.
#
# THE RULE FOR A NEW HELPER: it belongs here when it turns copy into defined
# terms. The definitions themselves are copy and live in EDU_COPY; where a
# term is marked is the copy's decision, not this file's. Everything here is
# pure, so tests/testthat/test-domain-page.R calls it without Shiny.

# `{{key}}` or `{{key|shown text}}`. The key is a name in EDU_COPY$glossary.
PMA_GLOSSARY_TOKEN <- "\\{\\{([a-z0-9_]+)(\\|([^}]*))?\\}\\}"

# One defined term. `scope` keeps the popover id unique on a page where the
# same term is defined in two places (the question and a stat tile, say).
# An unknown key renders the shown text plainly rather than erroring: a copy
# typo must not take a domain tab down.
pma_glossary_term <- function(key, label = NULL, scope = "page",
                              glossary = EDU_COPY$glossary) {
  entry <- glossary[[key]]
  shown <- label %||% entry$term %||% key
  if (is.null(entry)) return(htmltools::tags$span(shown))
  pop_id <- paste("gloss", scope, key, sep = "-")
  # .noWS throughout: htmltools otherwise puts a newline between the
  # pieces, which renders as a stray space before the punctuation after it.
  no_ws <- c("outside", "after-begin", "before-end")
  htmltools::tags$span(
    class = "pma-gloss", .noWS = no_ws,
    htmltools::tags$button(
      type = "button", class = "pma-gloss-btn", .noWS = no_ws,
      `aria-expanded` = "false", `aria-controls` = pop_id,
      `data-gloss-term` = key,
      htmltools::tags$dfn(shown, .noWS = no_ws)),
    htmltools::tags$span(
      class = "pma-gloss-pop", id = pop_id, role = "note", hidden = NA,
      .noWS = no_ws,
      htmltools::tags$strong(entry$term), " ", entry$def)
  )
}

# The pieces of a marked-up string, in order: a list of
# list(type = "text", text =) and list(type = "term", key =, label =).
# Split out from the renderer so a test can read the parse without HTML.
pma_glossary_parse <- function(text) {
  text <- paste(as.character(text), collapse = "")
  hits <- gregexpr(PMA_GLOSSARY_TOKEN, text, perl = TRUE)[[1L]]
  if (hits[1L] == -1L) return(list(list(type = "text", text = text)))
  lens <- attr(hits, "match.length")
  out <- list()
  pos <- 1L
  for (i in seq_along(hits)) {
    if (hits[i] > pos) {
      out[[length(out) + 1L]] <- list(
        type = "text", text = substr(text, pos, hits[i] - 1L))
    }
    token <- substr(text, hits[i], hits[i] + lens[i] - 1L)
    parts <- regmatches(token, regexec(PMA_GLOSSARY_TOKEN, token,
                                       perl = TRUE))[[1L]]
    out[[length(out) + 1L]] <- list(
      type = "term", key = parts[2L],
      label = if (nzchar(parts[4L])) parts[4L] else NULL)
    pos <- hits[i] + lens[i]
  }
  if (pos <= nchar(text)) {
    out[[length(out) + 1L]] <- list(type = "text",
                                    text = substr(text, pos, nchar(text)))
  }
  out
}

# A marked-up string as tags. Each term gets its own popover id: the scope
# plus its position, so a term defined twice in one string stays unique.
pma_glossary_render <- function(text, scope = "page",
                                glossary = EDU_COPY$glossary) {
  pieces <- pma_glossary_parse(text)
  htmltools::tagList(lapply(seq_along(pieces), function(i) {
    p <- pieces[[i]]
    if (identical(p$type, "text")) return(p$text)
    pma_glossary_term(p$key, p$label, scope = paste0(scope, i),
                      glossary = glossary)
  }))
}

# The copy with its markers removed, for places that need plain text (an
# aria-label, a test that counts words).
pma_glossary_plain <- function(text, glossary = EDU_COPY$glossary) {
  pieces <- pma_glossary_parse(text)
  paste(vapply(pieces, function(p) {
    if (identical(p$type, "text")) return(p$text)
    p$label %||% glossary[[p$key]]$term %||% p$key
  }, character(1)), collapse = "")
}
