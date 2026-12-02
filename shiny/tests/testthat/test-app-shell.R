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
