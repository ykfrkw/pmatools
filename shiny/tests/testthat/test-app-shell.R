# test-app-shell.R - the page shell built by R/app_shell.R and wired in app.R.
#
# Pins the contract between the R helpers and the client files that act on
# their markup (www/shell.js, www/tour.js, www/shell.css, www/theme.css): the
# ids, classes and data- attributes those files select on. It also reads
# app.R as text to check the static UI carries the splash, skip link, header
# and tour stops, and that the "Before you start" modal is gone - app.R
# cannot be sourced here, because it ends in shinyApp().

library(testthat)

html_of <- function(tag) as.character(htmltools::renderTags(tag)$html)

app_source <- function() {
  paste(readLines(file.path(PMA_APP_ROOT, "app.R"), warn = FALSE),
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

test_that("the theme toggle offers Auto, Light and Dark, Auto pressed", {
  html <- html_of(pma_theme_toggle())
  for (value in c("auto", "light", "dark")) {
    expect_match(html, sprintf('data-pma-theme="%s"', value), fixed = TRUE)
  }
  expect_match(html, 'aria-label="Colour theme"', fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr('aria-pressed="true"', html))),
               1L)
})

test_that("the header carries the theme toggle and a tour button", {
  html <- html_of(pma_app_header())
  expect_match(html, "pma-theme-toggle", fixed = TRUE)
  expect_match(html, "data-pma-tour-start", fixed = TRUE)
  expect_match(html, "<h1>pmatools</h1>", fixed = TRUE)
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

test_that("the boot script reads both storage keys inside try/catch", {
  js <- pma_shell_boot_js()
  expect_match(js, PMA_THEME_STORAGE_KEY, fixed = TRUE)
  expect_match(js, PMA_INTRO_DISMISSED_KEY, fixed = TRUE)
  expect_equal(lengths(regmatches(js, gregexpr("try\\{", js))), 2L)
  expect_match(js, "data-bs-theme", fixed = TRUE)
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

test_that("the shell's client files exist and theme.css guards dark mode", {
  for (f in c("theme.css", "shell.css", "shell.js", "tour.js")) {
    expect_true(file.exists(file.path(PMA_APP_ROOT, "www", f)), info = f)
  }
  css <- paste(readLines(file.path(PMA_APP_ROOT, "www", "theme.css")),
               collapse = "\n")
  expect_match(css, "@media (prefers-color-scheme: dark)", fixed = TRUE)
  expect_match(css, ':root:not([data-theme="light"])', fixed = TRUE)
  expect_match(css, ':root[data-theme="dark"]', fixed = TRUE)
  expect_match(css, "prefers-reduced-motion", fixed = TRUE)
  expect_match(css, ":focus-visible", fixed = TRUE)
})

read_www <- function(file) {
  paste(readLines(file.path(PMA_APP_ROOT, "www", file), warn = FALSE),
        collapse = "\n")
}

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
  # Between the Tour button and the theme toggle.
  expect_lt(regexpr("data-pma-tour-start", html, fixed = TRUE),
            regexpr("pma-session-menu", html, fixed = TRUE))
  expect_lt(regexpr("pma-session-menu", html, fixed = TRUE),
            regexpr("pma-theme-toggle", html, fixed = TRUE))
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
