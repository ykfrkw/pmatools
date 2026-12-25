# test-app-shell.R - the page shell built by R/app_shell.R and wired in app.R.
#
# Pins the contract between the R helpers and the client files that act on
# their markup (www/shell.js, www/tour.js, www/shell.css, www/theme.css): the
# ids, classes and data- attributes those files select on. It also reads
# app.R as text to check the static UI carries the splash, skip link, header
# and tour stops, and that the "Before you start" modal is gone - app.R
# cannot be sourced here, because it ends in shinyApp(). Since 3.14.0 it also
# pins that the app is light only and that every busy state has a spinner.

library(testthat)

html_of <- function(tag) as.character(htmltools::renderTags(tag)$html)

app_source <- function() {
  paste(readLines(file.path(PMA_APP_ROOT, "app.R"), warn = FALSE),
        collapse = "\n")
}

read_www <- function(file) {
  paste(readLines(file.path(PMA_APP_ROOT, "www", file), warn = FALSE),
        collapse = "\n")
}

test_that("the splash is static HTML with the cold-start message", {
  html <- html_of(pma_splash())
  expect_match(html, 'id="pma-splash"', fixed = TRUE)
  expect_match(html, 'role="status"', fixed = TRUE)
  expect_match(html, "up to 30 seconds on first visit", fixed = TRUE)
  expect_match(html, 'class="pma-skel"', fixed = TRUE)
  expect_match(html, "<noscript>", fixed = TRUE)
})

test_that("the skip link targets the main landmark", {
  expect_match(html_of(pma_skip_link()),
               sprintf('href="#%s"', PMA_MAIN_ID), fixed = TRUE)
})

test_that("the header has a tour button and no theme toggle", {
  html <- html_of(pma_app_header())
  expect_false(grepl("pma-theme", html, fixed = TRUE))
  expect_false(grepl("Colour theme", html, fixed = TRUE))
  expect_false(grepl("Dark", html, fixed = TRUE))
  expect_match(html, "data-pma-tour-start", fixed = TRUE)
  expect_match(html, "<h1>pmatools</h1>", fixed = TRUE)
  expect_false(exists("pma_theme_toggle"))
})

test_that("the intro banner carries the caveat, a dismiss and a tour button", {
  html <- html_of(pma_intro_banner())
  expect_match(html, 'id="pma-intro-banner"', fixed = TRUE)
  expect_match(html, 'aria-labelledby="pma-intro-title"', fixed = TRUE)
  expect_match(html, "pre-registered protocol", fixed = TRUE)
  expect_match(html, "data-pma-intro-dismiss", fixed = TRUE)
  expect_match(html, "data-pma-tour-start", fixed = TRUE)
  # The dismiss button is an icon; its accessible name says what it closes.
  expect_match(html, 'aria-label="Dismiss: Before you start"', fixed = TRUE)
})

test_that("the boot script always sets light and never dark", {
  js <- pma_shell_boot_js()
  expect_match(js, "d.setAttribute('data-bs-theme','light')", fixed = TRUE)
  expect_false(grepl("dark", js, fixed = TRUE))
  expect_false(grepl("matchMedia", js, fixed = TRUE))
  # The old theme choice is deleted, never read; the banner key is read.
  # Both storage accesses are in try/catch.
  expect_match(js, sprintf("localStorage.removeItem('%s')",
                           PMA_THEME_STORAGE_KEY), fixed = TRUE)
  expect_false(grepl(sprintf("getItem('%s')", PMA_THEME_STORAGE_KEY), js,
                     fixed = TRUE))
  expect_match(js, PMA_INTRO_DISMISSED_KEY, fixed = TRUE)
  expect_equal(lengths(regmatches(js, gregexpr("try\\{", js))), 2L)

  meta <- html_of(pma_shell_boot())
  expect_match(meta, 'name="color-scheme" content="light"', fixed = TRUE)
  expect_false(grepl("light dark", meta, fixed = TRUE))

  shell <- read_www("shell.js")
  expect_false(grepl("prefers-color-scheme", shell, fixed = TRUE))
  expect_false(grepl("pma-theme-btn", shell, fixed = TRUE))
  expect_match(shell, "root.setAttribute('data-bs-theme', 'light')",
               fixed = TRUE)
  expect_false(grepl("'dark'", shell, fixed = TRUE))
})

test_that("every tour stop has copy and a target, and they line up", {
  expect_setequal(names(EDU_COPY$tour), names(PMA_TOUR_TARGETS))
  for (key in names(PMA_TOUR_TARGETS)) {
    expect_true(PMA_TOUR_TARGETS[[key]]$step %in% 1:4, info = key)
    expect_true(nzchar(PMA_TOUR_TARGETS[[key]]$target), info = key)
    expect_true(nzchar(EDU_COPY$tour[[key]]$title), info = key)
    expect_true(nzchar(EDU_COPY$tour[[key]]$body), info = key)
  }
  steps <- vapply(PMA_TOUR_TARGETS, `[[`, integer(1), "step")
  expect_false(is.unsorted(steps))
  expect_gte(length(steps), 5L)
  expect_lte(length(steps), 7L)

  html <- html_of(pma_tour_steps())
  expect_match(html, 'id="pma-tour-steps" hidden', fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<li ", html))),
               length(PMA_TOUR_TARGETS))
})

test_that("app.R's static UI carries the shell and no intro modal", {
  src <- app_source()
  for (call in c("pma_shell_boot()", "pma_shell_assets()", "pma_skip_link()",
                 "pma_splash()", "pma_busy_bar()", "pma_tour_steps()",
                 "pma_app_header()", "pma_intro_banner()")) {
    expect_match(src, call, fixed = TRUE, info = call)
  }
  expect_false(grepl("intro_modal", src, fixed = TRUE))
  # The boot script must precede the stylesheets.
  expect_lt(regexpr("pma_shell_boot()", src, fixed = TRUE),
            regexpr('includeCSS("www/shadcn.css")', src, fixed = TRUE))
  expect_match(src, "R/app_shell.R", fixed = TRUE)
})

test_that("the shell's client files exist and the app is light only", {
  for (f in c("theme.css", "shell.css", "busy.css", "shell.js", "tour.js")) {
    expect_true(file.exists(file.path(PMA_APP_ROOT, "www", f)), info = f)
  }
  css <- read_www("theme.css")
  expect_match(css, "color-scheme: light;", fixed = TRUE)
  expect_match(css, "prefers-reduced-motion", fixed = TRUE)
  expect_match(css, ":focus-visible", fixed = TRUE)
  # No dark palette in any of the app's stylesheets.
  for (f in list.files(file.path(PMA_APP_ROOT, "www"), pattern = "[.]css$")) {
    sheet <- read_www(f)
    expect_false(grepl("prefers-color-scheme: dark", sheet, fixed = TRUE),
                 info = f)
    expect_false(grepl('data-theme="dark"', sheet, fixed = TRUE), info = f)
    expect_false(grepl('data-bs-theme="dark"', sheet, fixed = TRUE),
                 info = f)
  }
})

test_that("the busy pill, the splash and Run analysis all have a spinner", {
  busy <- html_of(pma_busy_bar())
  expect_match(busy, 'id="pma-busy"', fixed = TRUE)
  expect_match(busy, 'id="pma-busy-pill"', fixed = TRUE)
  expect_match(busy, 'class="pma-spinner" aria-hidden="true"', fixed = TRUE)
  expect_match(busy, 'role="status" aria-live="polite"', fixed = TRUE)
  # The live region is empty while idle; shell.js writes the words.
  expect_match(busy, 'aria-live="polite"></span>', fixed = TRUE)
  expect_match(html_of(pma_splash()), 'class="pma-spinner"', fixed = TRUE)

  css <- read_www("busy.css")
  expect_match(css, "@keyframes pma-spin", fixed = TRUE)
  expect_match(css, ".pma-busy-on .pma-busy-pill", fixed = TRUE)
  expect_match(css, ".pma-btn-busy::before", fixed = TRUE)
  expect_match(css, ".recalculating", fixed = TRUE)
  # Under reduced motion every spinner is a still dotted ring.
  reduced <- regmatches(css, regexpr(
    "(?s)@media \\(prefers-reduced-motion: reduce\\) \\{.*", css,
    perl = TRUE))
  expect_length(reduced, 1L)
  expect_match(reduced, "animation: none", fixed = TRUE)
  expect_match(reduced, "border-style: dotted", fixed = TRUE)

  js <- read_www("shell.js")
  expect_match(js, "var BUSY_DELAY_MS = 300;", fixed = TRUE)
  expect_match(js, "var BUSY_TEXT = 'Calculating\\u2026';", fixed = TRUE)
  expect_match(js, "var RUN_BUTTON = '#run_ma';", fixed = TRUE)
  expect_match(js, "aria-busy", fixed = TRUE)
  expect_match(js, "pma-busy-pill-anchored", fixed = TRUE)
  # Shiny's own per-output spinner is off, so no output gets two.
  expect_match(app_source(),
               "useBusyIndicators(spinners = FALSE, pulse = FALSE)",
               fixed = TRUE)
})

test_that("the tour never navigates or clicks anything in the app", {
  # Leaving Step 3 rebuilds it and drops its domain confirmations, and
  # opening a Step 3 tab marks it visited. The tour must do neither, so it
  # may not call .click() at all; stops on another step point at the
  # stepper link instead (looked up, never clicked).
  js <- read_www("tour.js")
  expect_false(grepl(".click()", js, fixed = TRUE))
  expect_false(grepl("goToStep", js, fixed = TRUE))
  expect_match(js, "function stepperLink", fixed = TRUE)
  html <- html_of(pma_tour_steps())
  expect_match(html, 'data-fallback="#grade_tabs"', fixed = TRUE)
  expect_false(grepl("data-tab=", html, fixed = TRUE))
})

test_that("the header takes the Session menu when it is defined", {
  # helper-app.R sources R/session_server.R too, so the real menu may already
  # be defined; set it aside for the "absent" check and put it back after.
  real_menu <- if (exists("pma_session_menu_ui", envir = globalenv(),
                          inherits = FALSE)) {
    get("pma_session_menu_ui", envir = globalenv())
  }
  on.exit({
    if (exists("pma_session_menu_ui", envir = globalenv(), inherits = FALSE)) {
      rm("pma_session_menu_ui", envir = globalenv())
    }
    if (!is.null(real_menu)) {
      assign("pma_session_menu_ui", real_menu, envir = globalenv())
    }
  })
  if (!is.null(real_menu)) rm("pma_session_menu_ui", envir = globalenv())
  if (!exists("pma_session_menu_ui")) {
    expect_false(grepl("pma-session-menu", html_of(pma_app_header()),
                       fixed = TRUE))
  }
  assign("pma_session_menu_ui", envir = globalenv(), function() {
    htmltools::tags$details(class = "pma-session-menu",
                            htmltools::tags$summary("Session"),
                            htmltools::div("menu body"))
  })
  html <- html_of(pma_app_header())
  expect_match(html, "pma-session-menu", fixed = TRUE)
  # After the Tour button.
  expect_lt(regexpr("data-pma-tour-start", html, fixed = TRUE),
            regexpr("pma-session-menu", html, fixed = TRUE))
  css <- read_www("shell.css")
  expect_match(css, ".pma-header-tools .pma-session-menu > :not(summary)",
               fixed = TRUE)
  expect_match(read_www("shell.js"), "'.pma-header-tools details[open]'",
               fixed = TRUE)
})

test_that("the splash offers a reload, and a lost connection is announced", {
  html <- html_of(pma_splash())
  expect_match(html, sprintf('data-slow-ms="%d"', PMA_SPLASH_SLOW_MS),
               fixed = TRUE)
  expect_match(html, "pma-splash-slow-msg", fixed = TRUE)
  expect_match(html, "data-pma-reload", fixed = TRUE)

  notice <- html_of(pma_disconnect_notice())
  expect_match(notice, 'id="pma-disconnect"', fixed = TRUE)
  expect_match(notice, 'role="alert"', fixed = TRUE)
  expect_match(notice, "hidden", fixed = TRUE)
  expect_match(notice, "data-pma-reload", fixed = TRUE)
  expect_match(app_source(), "pma_disconnect_notice()", fixed = TRUE)

  js <- read_www("shell.js")
  expect_match(js, "shiny:disconnected', disconnected", fixed = TRUE)
  expect_match(js, "pma-splash-slow", fixed = TRUE)
})

test_that("the footer link opens the problem form and passes on the version only", {
  url <- pma_report_url("0.13.0")
  expect_identical(url, paste0(PMA_REPORT_FORM_URL, "&version=0.13.0"))
  expect_identical(pma_report_url(), PMA_REPORT_FORM_URL)
  # A stamp such as "0.13.0 (vendored)" must not break the query string.
  expect_false(grepl("[ ()]", pma_report_url("0.13.0 (vendored)")))

  html <- html_of(pma_report_link("0.13.0"))
  expect_match(html, 'target="_blank"', fixed = TRUE)
  expect_match(html, "public", fixed = TRUE)
  expect_match(app_source(), "pma_report_link(pma_pmatools_version())",
               fixed = TRUE)
})

test_that("the problem form exists and its fields match the link", {
  form_path <- file.path(dirname(PMA_APP_ROOT), ".github", "ISSUE_TEMPLATE",
                         "problem.yml")
  skip_if_not(file.exists(form_path), "repo root not next to the app")
  form <- paste(readLines(form_path, warn = FALSE), collapse = "\n")
  expect_match(form, "id: version", fixed = TRUE)
  expect_match(form, "This page is public", fixed = TRUE)
})
