# Screen captures of the pmatools Shiny wizard for the medRxiv manuscript
#
# Drives a running copy of the app (shiny/ in this repository, staged with
# shiny/stage_bundle.R) through headless Chrome via {chromote}: loads the
# bundled CBT-I sample, runs the meta-analysis for depression response, enters
# the per-study RoB 2 ratings of the sample data, and opens the Risk of bias
# page of Step 3. It writes two PNG files to paper/medrxiv/figures/ and
# nothing else.
#
# Inputs: the app URL as the first command-line argument (default
# http://127.0.0.1:7790). Start the app first, for example
#   Rscript -e "shiny::runApp('shiny', port = 7790)"
# Depends on {chromote} and a local Chrome. The element ids it clicks are the
# app's own (step_jump_*, load_data, run_ma, grade_next_*); if a capture comes
# out blank, an id has changed in shiny/R/.
#
# Admission rule: only browser automation that produces a manuscript figure
# belongs here; numeric results come from reproduce.R.

library(chromote)

APP_URL <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(APP_URL)) APP_URL <- "http://127.0.0.1:7790"
FIGURE_DIR <- "paper/medrxiv/figures"
VIEW_WIDTH <- 1440
VIEW_HEIGHT <- 1000
SCALE <- 2
ROB_FIGURE_HEIGHT <- 2440
ROB_BY_STUDY <- c(
  Manber2008 = "low", Watanabe2011 = "some", Wagley2013 = "some",
  NorellClarke2015 = "high", Manber2016 = "high", Carney2017 = "high",
  Pigeon2017 = "some", Sadler2018 = "low", Gebara2019 = "some",
  Glozier2019 = "low", Lopez2019 = "some", VanDerZweerde2019 = "some",
  Henry2020 = "some", Chan2021 = "high", Dyrberg2022 = "some",
  Pigeon2022 = "high", Chung2023 = "some", Rotger2024 = "high"
)

run_js <- function(session, code, wait_seconds = 0) {
  value <- session$Runtime$evaluate(code, returnByValue = TRUE,
                                    awaitPromise = TRUE)$result$value
  if (wait_seconds > 0) Sys.sleep(wait_seconds)
  value
}

click_id <- function(session, element_id, wait_seconds = 3) {
  run_js(session, sprintf("document.getElementById('%s').click()",
                          element_id), wait_seconds)
}

set_rob_ratings <- function(session) {
  mapping <- jsonlite::toJSON(as.list(ROB_BY_STUDY), auto_unbox = TRUE)
  run_js(session, sprintf(paste0(
    "(() => { const R = %s;",
    " const keys = Object.keys(R).sort((a, b) => b.length - a.length);",
    " for (const s of document.querySelectorAll('select')) {",
    "  if (!s.offsetParent) continue;",
    "  const t = s.closest('tr,.form-group,div').textContent.trim();",
    "  const k = keys.find(k => t.startsWith(k));",
    "  if (k) { s.value = R[k]; jQuery(s).trigger('change'); } } })()"),
    mapping), wait_seconds = 6)
}

capture <- function(session, file_name, selector) {
  session$screenshot(filename = file.path(FIGURE_DIR, file_name),
                     selector = selector, scale = SCALE,
                     show = FALSE)
}

main <- function() {
  dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
  session <- ChromoteSession$new(width = VIEW_WIDTH, height = VIEW_HEIGHT)
  on.exit(session$close())
  session$Page$navigate(APP_URL)
  Sys.sleep(8)

  click_id(session, "load_data", wait_seconds = 4)
  click_id(session, "btn_next", wait_seconds = 6)
  run_js(session, paste0("document.querySelector('input[name=small_values]",
                         "[value=undesirable]').click()"), wait_seconds = 1)
  click_id(session, "run_ma", wait_seconds = 10)
  capture(session, "fig1_app_step2.png", "main")

  click_id(session, "btn_next", wait_seconds = 8)
  run_js(session, "document.getElementById('threshold_confirm').click()",
         wait_seconds = 2)
  click_id(session, "grade_next_thresh", wait_seconds = 6)
  set_rob_ratings(session)
  run_js(session, "window.scrollTo(0, 0)", wait_seconds = 1)
  capture(session, "fig2_app_rob.png", "main")
  crop_to_flowchart(file.path(FIGURE_DIR, "fig2_app_rob.png"))
}

# The Risk of bias page continues below the flowchart with settings and the
# review checkbox; the figure stops at the flowchart's footnote.
crop_to_flowchart <- function(path, keep_height = ROB_FIGURE_HEIGHT) {
  image <- magick::image_read(path)
  width <- magick::image_info(image)$width
  magick::image_write(
    magick::image_crop(image, sprintf("%dx%d+0+0", width, keep_height)),
    path)
}

main()
