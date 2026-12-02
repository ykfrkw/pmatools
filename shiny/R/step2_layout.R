# step2_layout.R - the collapsible Model configuration panel of Step 2
#
# The two pieces of chrome around Step 2's configuration card that let it get
# out of the results' way: the card header's collapse button, and the icon
# rail that stands in for the card while it is collapsed on a wide screen.
# Below 992px there is no rail; the same button folds the card down to its
# header, accordion-style, above the results.
#
# Pure HTML builders, no reactives. step2_ui() in R/step2_ma.R places them;
# www/data-input.css lays the grid out (.pma-step2-layout) and
# www/data-input.js flips data-collapsed, keeps every toggle's aria-expanded
# in step, moves focus between the two buttons and remembers the choice per
# browser. Neither button is a Shiny input: collapsing is presentation and
# never reaches the server.
#
# THE RULE FOR A NEW FUNCTION: it belongs here when it is layout chrome of the
# Step 2 configuration panel. A control that changes the analysis belongs in
# step2_ui() itself.

PMA_STEP2_CONFIG_BODY_ID <- "pma_step2_config_body"

# Inline SVG rather than an icon font: no new dependency, and it inherits
# currentColor so it follows the theme.
.pma_svg_icon <- function(path_d) {
  htmltools::tags$svg(
    xmlns = "http://www.w3.org/2000/svg", viewBox = "0 0 24 24",
    width = "18", height = "18", fill = "none", stroke = "currentColor",
    `stroke-width` = "2", `stroke-linecap` = "round",
    `stroke-linejoin` = "round", `aria-hidden` = "true", focusable = "false",
    htmltools::tags$path(d = path_d))
}

PMA_ICON_PATHS <- c(
  sliders  = "M4 21v-7M4 10V3M12 21v-9M12 8V3M20 21v-5M20 12V3M1 14h6M9 8h6M17 16h6",
  collapse = "M15 18l-6-6 6-6",
  play     = "M6 4l14 8-14 8z"
)

# The header: title plus the button that collapses the card.
pma_step2_config_header <- function() {
  htmltools::div(
    class = "pma-step2-config-head",
    htmltools::span("Model configuration"),
    htmltools::tags$button(
      type = "button", class = "pma-config-toggle pma-config-collapse",
      `aria-controls` = PMA_STEP2_CONFIG_BODY_ID, `aria-expanded` = "true",
      title = "Hide model configuration",
      .pma_svg_icon(PMA_ICON_PATHS[["collapse"]]),
      htmltools::span(class = "visually-hidden", "Hide model configuration")))
}

# The rail shown in the card's place while collapsed (wide screens only): one
# button to bring the panel back, one that presses Run analysis.
pma_step2_config_rail <- function() {
  htmltools::div(
    class = "pma-step2-rail",
    htmltools::tags$button(
      type = "button", class = "pma-config-toggle pma-rail-button",
      `aria-controls` = PMA_STEP2_CONFIG_BODY_ID, `aria-expanded` = "true",
      title = "Show model configuration",
      .pma_svg_icon(PMA_ICON_PATHS[["sliders"]]),
      htmltools::span(class = "visually-hidden", "Show model configuration")),
    htmltools::tags$button(
      type = "button", class = "pma-rail-button pma-rail-run",
      `data-pma-click` = "run_ma", title = "Run analysis",
      .pma_svg_icon(PMA_ICON_PATHS[["play"]]),
      htmltools::span(class = "visually-hidden", "Run analysis")))
}
