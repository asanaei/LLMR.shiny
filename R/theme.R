#' Choose a theme for a Shiny app
#'
#' The themes share a Bootstrap palette. Each uses a different color
#' to underline the active tab.
#'
#' @param studio The studio whose colors to use. Choose `"content"`,
#'   `"panel"`, or `"focus"`.
#' @param ... Other arguments for [bslib::bs_theme()]. The theme fixes
#'   the Bootstrap version, the Bootswatch preset and the shared colors.
#' @return A Bootstrap 5 `bslib` theme.
#' @export
#' @examples
#' ui <- bslib::page_fluid("Survey results", theme = llmr_theme("panel"))
llmr_theme <- function(studio = c("content", "panel", "focus"), ...) {
  studio <- match.arg(studio)
  dots <- list(...)
  fixed <- c(
    "version", "preset", "bootswatch", "primary", "secondary", "success",
    "warning", "danger", "info"
  )
  conflict <- intersect(names(dots), fixed)
  if (length(conflict)) {
    stop(
      "The shared theme fixes: ", paste(conflict, collapse = ", "), ".",
      call. = FALSE
    )
  }

  accent <- switch(
    studio,
    content = "#009F8F",
    panel = "#559982",
    focus = "#D36D27"
  )
  args <- c(
    list(
      version = 5,
      bootswatch = "flatly",
      primary = "#2C3E50",
      secondary = "#6C757D",
      success = "#2E7D32",
      warning = "#A15C00",
      danger = "#B8322A",
      info = "#2C6E8F"
    ),
    dots
  )
  theme <- do.call(bslib::bs_theme, args)

  bslib::bs_add_rules(
    theme,
    paste0(
      ".navbar .nav-link, .nav-tabs .nav-link, .btn {",
      "text-transform: none; letter-spacing: normal;",
      "}",
      ".navbar-nav .nav-link.active, .nav-tabs .nav-link.active {",
      "box-shadow: inset 0 -3px 0 ", accent, ";",
      "}",
      "pre, .shiny-text-output {",
      "min-height: 8rem; max-height: 32rem; overflow: auto;",
      "flex: 0 0 auto;",
      "}",
      ".shiny-output-error-validation {",
      "position: static !important;",
      "display: block !important;",
      "height: auto !important;",
      "min-height: 1.5em;",
      "margin: .25rem 0 .9rem;",
      "overflow: visible;",
      "}"
    )
  )
}
