# LLMR.shiny <img src="man/figures/logo.png" align="right" width="120" alt="LLMR.shiny icon" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/asanaei/LLMR.shiny/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/asanaei/LLMR.shiny/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![Website](https://img.shields.io/badge/docs-pkgdown-blue.svg)](https://asanaei.github.io/LLMR.shiny/)
<!-- badges: end -->

LLMR.shiny provides the Shiny controls that the FocusGroup and LLMRpanel
studios share. You can use them in your own app to choose a model and track
how many calls a study makes. Demo mode lets you try the app offline.

## Install

```r
install.packages("LLMR.shiny")
```

To use a live provider in the sidebar, install
[LLMR](https://asanaei.github.io/LLMR/) and set the provider's API key.

## Try an offline survey app

Type an answer to see its code. A simple rule labels any answer that
contains "bus" as "Transit". The banner tells readers the codes are
demo results. The app makes no API calls.

```r
library(shiny)
library(LLMR.shiny)

code_answer <- demo_runner(function(text) {
  if (grepl("bus", text, ignore.case = TRUE)) "Transit" else "Other"
})

ui <- fluidPage(
  demo_banner_ui(),
  textInput("answer", "What should the city improve?", "Bus service"),
  tableOutput("codes")
)

server <- function(input, output, session) {
  output$codes <- renderTable({
    result <- code_answer(data.frame(text = req(input$answer)))
    result[c("text", "response_text")]
  })
}

shinyApp(ui, server)
```

## Build your own app

Pair `shell_sidebar()` with [`shell_context()`](https://asanaei.github.io/LLMR.shiny/reference/shell_context.html)
to give users a choice between demo and live runs. The sidebar starts in
demo mode. In live mode, users can edit the suggested model ID.

The [function reference](https://asanaei.github.io/LLMR.shiny/reference/)
includes examples of how to import survey data and display results.
