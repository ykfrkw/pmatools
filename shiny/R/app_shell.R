# app_shell.R - the page around the wizard: everything app.R's static UI puts
# on screen before, above and beside the four steps.
#
# This file owns the cold-start splash, the global busy indicator (a thin
# bar and a "Calculating..." pill), the skip link, the header with its tour
# button, the "Before you start" banner that opens Step 1, the footer's link to
# the public problem form, and the list of stops the guided tour walks
# through. Every function here is pure: it takes plain arguments (or none) and
# returns tags. None of them reads `state`, a meta object or a GRADE object.
#
# What reads it: app.R builds its UI from pma_shell_boot(),
# pma_shell_assets(), pma_skip_link(), pma_splash(), pma_disconnect_notice(),
# pma_busy_bar(), pma_app_header(), pma_report_link() and pma_tour_steps(), and
# puts pma_intro_banner() above step1_ui() in its step_body switch. The copy
# comes from EDU_COPY$intro_banner and EDU_COPY$tour (R/educational_copy.R).
# The behaviour is client-side and lives in www/: shell.js (light theme,
# splash, busy indicator, Run analysis spinner, banner dismissal, tab strip),
# tour.js (the tour) and the styles in theme.css (light-only colour scheme,
# accessibility), shell.css (the pieces built here) and busy.css (the spinners).
# The ids and classes these helpers emit are the contract with those files;
# tests/testthat/test-app-shell.R pins them.
#
# The app is light only (3.14.0): there is no theme toggle, the boot script
# always writes data-bs-theme="light", and theme.css declares
# `color-scheme: light`, so an OS in dark mode changes nothing. The one
# client-side record left is the banner dismissal (PMA_INTRO_DISMISSED_KEY,
# localStorage), read before first paint so a dismissed banner never
# flashes. The old theme choice (PMA_THEME_STORAGE_KEY) is deleted on boot,
# so a browser that once chose Dark keeps no stale record. Every storage
# access is in try/catch: with storage blocked the page shows the banner.
#
# THE RULE FOR A NEW HELPER: it belongs here when it is chrome that exists
# on every step, or a once-per-browser orientation aid. A wrapper used INSIDE
# a step (a card, a badge, the stepper) belongs in R/ui_helpers.R; anything
# that knows about a rating belongs in one of the files listed there.

PMA_THEME_STORAGE_KEY   <- "pma-theme"
PMA_INTRO_DISMISSED_KEY <- "pma-intro-dismissed"
PMA_MAIN_ID             <- "pma-main"
# How long the splash waits for the websocket before offering a reload. Read
# by shell.js from the splash's data attribute, so it is set in one place.
PMA_SPLASH_SLOW_MS      <- 45000L
# The public issue form (.github/ISSUE_TEMPLATE/problem.yml). `version` is the
# id of the form's Version field; GitHub fills it in from the query string.
PMA_REPORT_FORM_URL     <-
  "https://github.com/ykfrkw/pmatools/issues/new?template=problem.yml"

# Which element each tour stop points at, and on which wizard step it lives.
# Names must match EDU_COPY$tour. `target` is a CSS selector list; the tour
# takes the first visible match. `fallback`, when given, is tried next: the
# domain pages' section index (.pma-dp-toc) lives in the domain tabs, and the
# tour never opens a tab for it (opening one marks it visited), so on
# Configuration it points at the tab strip instead. The stop keeps its old
# key `why` so saved tour progress and the copy table stay aligned. With neither on screen, or when the stop is on another
# step, the tour points at that step's stepper link (www/tour.js: the tour
# never changes step, because leaving Step 3 drops its confirmations).
PMA_TOUR_TARGETS <- list(
  load_data     = list(step = 1L, target = "#load_data"),
  stepper       = list(step = 1L, target = ".pma-stepper"),
  run_analysis  = list(step = 2L, target = "#run_ma"),
  grade_tabs    = list(step = 3L, target = "#grade_tabs"),
  summary_panel = list(step = 3L, target = ".pma-cert-summary"),
  why           = list(step = 3L, target = ".pma-dp-toc",
                       fallback = "#grade_tabs"),
  export        = list(step = 4L, target = "#download_zip, #download_zip_ui")
)

# Runs in <head> before any stylesheet applies, so the light theme and the
# banner dismissal are on <html> before the first paint. Kept tiny and
# self-contained on purpose: shell.js does the rest once jQuery is up.
pma_shell_boot_js <- function() {
  sprintf(paste0(
    "(function(){var d=document.documentElement;",
    "d.setAttribute('data-bs-theme','light');",
    "try{localStorage.removeItem('%s');}catch(e){}",
    "try{if(localStorage.getItem('%s')==='1'){",
    "d.classList.add('pma-intro-dismissed');}}catch(e){}",
    "d.classList.add('pma-js');})();"),
    PMA_THEME_STORAGE_KEY, PMA_INTRO_DISMISSED_KEY)
}

# What the shell adds to <head>, in two halves so app.R can put shadcn.css
# between them: the boot script first of all, and the shell's stylesheets
# after shadcn.css so that their overrides win on source order.
pma_shell_boot <- function() {
  htmltools::tagList(
    htmltools::tags$meta(name = "color-scheme", content = "light"),
    htmltools::tags$script(htmltools::HTML(pma_shell_boot_js()))
  )
}

pma_shell_assets <- function() {
  htmltools::tagList(
    htmltools::tags$link(rel = "stylesheet", href = "theme.css"),
    htmltools::tags$link(rel = "stylesheet", href = "shell.css"),
    htmltools::tags$link(rel = "stylesheet", href = "busy.css"),
    htmltools::tags$script(src = "shell.js"),
    htmltools::tags$script(src = "tour.js")
  )
}

pma_skip_link <- function() {
  htmltools::tags$a(class = "pma-skip-link", href = paste0("#", PMA_MAIN_ID),
                    "Skip to content")
}

# Static, so it is in the very first HTML the server sends and is on screen
# while the websocket is still connecting. shell.js adds `pma-connected` to
# <html> on shiny:connected, and shell.css hides the splash on that class.
pma_splash <- function() {
  bar <- function(width) {
    htmltools::span(class = "pma-skel-bar", style = sprintf("width: %s;", width))
  }
  htmltools::div(
    id = "pma-splash", class = "pma-splash",
    role = "status", `aria-live` = "polite",
    `data-slow-ms` = PMA_SPLASH_SLOW_MS,
    htmltools::div(
      class = "pma-splash-inner",
      htmltools::div(class = "pma-splash-brand", "pmatools"),
      htmltools::p(class = "pma-splash-msg",
                   pma_spinner(),
                   htmltools::HTML(paste0(
                     "Starting the analysis server &mdash; this can take ",
                     "up to 30 seconds on first visit."))),
      htmltools::div(
        class = "pma-skel", `aria-hidden` = "true",
        htmltools::div(class = "pma-skel-steps",
                       lapply(1:4, function(i) htmltools::span(class = "pma-skel-pill"))),
        htmltools::div(class = "pma-skel-card",
                       bar("40%"), bar("90%"), bar("75%"), bar("60%"))
      ),
      # Shown by shell.js (`pma-splash-slow` on <html>) when the server has
      # not connected after PMA_SPLASH_SLOW_MS. Without it a server that never
      # wakes leaves the reviewer watching a skeleton indefinitely.
      htmltools::div(
        class = "pma-splash-slow-msg",
        htmltools::p(htmltools::HTML(paste0(
          "Still starting&hellip; This is taking longer than usual. ",
          "Reloading the page usually gets through."))),
        pma_reload_button()
      ),
      htmltools::tags$noscript(
        htmltools::p(class = "pma-splash-msg",
                     "pmatools needs JavaScript to run."))
    )
  )
}

pma_reload_button <- function() {
  htmltools::tags$button(type = "button", class = "btn btn-sm btn-primary",
                         `data-pma-reload` = "true", "Reload")
}

# Shown by shell.js when the websocket drops AFTER the app had connected
# (idle timeout, server restart, network loss). Static and `hidden` until
# then; role="alert" so the loss is announced when it appears.
pma_disconnect_notice <- function() {
  htmltools::div(
    id = "pma-disconnect", class = "pma-disconnect", role = "alert",
    hidden = NA,
    htmltools::p(paste0(
      "The connection to the analysis server was lost. Reload to reconnect; ",
      "anything not exported or saved in this session will be lost.")),
    pma_reload_button()
  )
}

# The link to the public problem form. It passes on the pmatools version and
# nothing else: no data, no settings and no error text leave the app.
pma_report_url <- function(version = "") {
  if (!nzchar(version)) return(PMA_REPORT_FORM_URL)
  paste0(PMA_REPORT_FORM_URL, "&version=",
         utils::URLencode(version, reserved = TRUE))
}

pma_report_link <- function(version = "") {
  htmltools::a(class = "pma-report-link", href = pma_report_url(version),
               target = "_blank", rel = "noopener",
               "Report a problem (public, on GitHub)")
}

# The rotating ring every spinner in the shell uses (splash, busy pill, Run
# analysis). Decorative; the words next to it carry the state. shell.css
# draws it, and shows a still ring under prefers-reduced-motion.
pma_spinner <- function() {
  htmltools::span(class = "pma-spinner", `aria-hidden` = "true")
}

# What the reviewer sees while the server works: an indeterminate line along
# the top edge (decorative, aria-hidden), and a small "Calculating..." pill.
# shell.js shows both once Shiny has been busy for 300ms (BUSY_DELAY_MS); the
# pill's text lives in a role="status" live region that is empty while idle.
# The pill is fixed at the top centre in a normal tab; inside the WordPress
# iframe, which is as tall as the page, "fixed" would mean the top of a
# very tall frame, so shell.js places it beside the control last used.
pma_busy_bar <- function() {
  htmltools::tagList(
    htmltools::div(id = "pma-busy", class = "pma-busy", `aria-hidden` = "true",
                   htmltools::span(class = "pma-busy-fill")),
    htmltools::div(
      id = "pma-busy-pill", class = "pma-busy-pill",
      pma_spinner(),
      htmltools::span(id = "pma-busy-text", class = "pma-busy-text",
                      role = "status", `aria-live` = "polite")))
}

pma_tour_button <- function(label = "Tour", class = "pma-shell-btn") {
  htmltools::tags$button(type = "button", class = class,
                         `data-pma-tour-start` = "true", label)
}

pma_app_header <- function() {
  htmltools::tags$header(
    class = "pma-header",
    htmltools::div(
      class = "pma-header-title",
      htmltools::h1("pmatools"),
      htmltools::span(class = "pma-header-tagline",
                      "pairwise meta-analysis with Core GRADE")
    ),
    htmltools::div(
      class = "pma-header-tools",
      pma_tour_button("Tour"),
      # The Session menu (save / load) is built by R/session_server.R, which
      # this file does not own; guarded so the header renders without it.
      # shell.css turns its <details> into a dropdown, shell.js closes it.
      if (exists("pma_session_menu_ui")) pma_session_menu_ui()
    )
  )
}

# The "Before you start" banner. Rendered with Step 1 on every visit; hidden
# by CSS once <html> carries `pma-intro-dismissed`. Hidden, not removed, so
# the server never has to know whether it was dismissed.
pma_intro_banner <- function(copy = EDU_COPY$intro_banner) {
  htmltools::tags$section(
    id = "pma-intro-banner", class = "pma-intro-banner",
    `aria-labelledby` = "pma-intro-title",
    htmltools::div(
      class = "pma-intro-text",
      htmltools::h2(id = "pma-intro-title", class = "pma-intro-title",
                    copy$title),
      copy$body,
      htmltools::div(
        class = "pma-intro-actions",
        pma_tour_button(copy$tour, class = "btn btn-sm btn-secondary")
      )
    ),
    htmltools::tags$button(
      type = "button", class = "pma-intro-dismiss",
      `data-pma-intro-dismiss` = "true",
      `aria-label` = paste0(copy$dismiss, ": ", copy$title),
      htmltools::span(`aria-hidden` = "true", htmltools::HTML("&times;")))
  )
}

# The tour's stops as a hidden ordered list that tour.js reads. HTML rather
# than JSON so the app needs no serialiser and the copy stays inspectable.
pma_tour_steps <- function(copy = EDU_COPY$tour, targets = PMA_TOUR_TARGETS) {
  stopifnot(identical(sort(names(copy)), sort(names(targets))))
  htmltools::tags$ol(
    id = "pma-tour-steps", hidden = NA,
    lapply(names(copy), function(key) {
      htmltools::tags$li(
        `data-key` = key,
        `data-step` = targets[[key]]$step,
        `data-target` = targets[[key]]$target,
        `data-fallback` = targets[[key]]$fallback,
        `data-title` = copy[[key]]$title,
        copy[[key]]$body)
    })
  )
}
