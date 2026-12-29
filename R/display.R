llmr_method_exists <- function(generic, x) {
  if (!pkg_available("LLMR")) return(FALSE)
  any(vapply(class(x), function(class) {
    !is.null(utils::getS3method(
      generic, class, optional = TRUE, envir = asNamespace("LLMR")
    ))
  }, logical(1)))
}

#' Show long text in a scrollable box
#'
#' @param id The output ID for [shiny::verbatimTextOutput()].
#' @param height The height of the box in CSS units.
#' @return A bordered, scrollable Shiny output container.
#' @export
#' @examples
#' text_block_output("report")
text_block_output <- function(id, height = "18rem") {
  output <- shiny::tagAppendAttributes(
    shiny::verbatimTextOutput(id),
    style = paste(
      "min-height: 100%; max-height: none; overflow: visible;",
      "margin: 0; flex: 0 0 auto;"
    )
  )
  shiny::tags$div(
    class = "llmr-text-block border rounded p-3 bg-body-tertiary",
    style = paste0(
      "height: ", shiny::validateCssUnit(height),
      "; overflow: auto; flex: 0 0 auto;"
    ),
    output
  )
}

#' Add a help icon beside a label
#'
#' @param text The help text for the tooltip and screen readers.
#' @param placement Where to show the tooltip relative to the icon.
#' @return A `bslib` tooltip with an icon that users can reach by keyboard.
#' @export
#' @examples
#' shiny::tags$label(
#'   "Speaking order",
#'   help_tip("Choose how the group picks the next speaker.")
#' )
help_tip <- function(text, placement = "right") {
  trigger <- shiny::icon(
    "circle-info",
    class = "small text-body-secondary llmr-help-tip"
  )
  trigger$attribs$role <- "img"
  trigger$attribs[["aria-label"]] <- text
  trigger$attribs$title <- text
  trigger$attribs$tabindex <- "0"

  bslib::tooltip(trigger, text, placement = placement)
}

#' Get report text for a Shiny output
#'
#' The function calls [LLMR::report()] if `x` has a report method.
#' Otherwise, it captures the printed value. For a data frame from
#' [LLMR::llm_mutate()], call `LLMR::report(x)` directly to get the
#' methods paragraph.
#'
#' @param x A result to display.
#' @param ... Arguments for the report method.
#' @return One string with line breaks between lines of output.
#' @seealso [text_block_output()]
#' @export
report_text <- function(x, ...) {
  if (!llmr_method_exists("report", x)) {
    return(paste(utils::capture.output(print(x)), collapse = "\n"))
  }
  out <- LLMR::report(x, ...)
  if (!is.character(out)) out <- paste(utils::capture.output(print(out)), collapse = "\n")
  paste(out, collapse = "\n")
}

#' Show diagnostics and request details
#'
#' The table adds run details to each row from [LLMR::diagnostics()].
#' `served_model` lists the model IDs the provider reported. `not_sent`
#' lists settings that LLMR dropped entirely and did not restore.
#'
#' `reused_calls` counts replies that LLMR read from the log. If some
#' replies lack reuse information, the table shows "at least" with the
#' known count, or `NA` if none confirms reuse. It omits the column if
#' all lack this information.
#'
#' @param x A result with a diagnostics method, an `llmr_response`, or a
#'   data frame with a `response` list-column from [LLMR::call_llm_par()].
#' @param ... Arguments for the diagnostics method.
#' @return A data frame. Without a diagnostics method, the table has one
#'   row of run details or is `NULL` if none are available.
#' @examples
#' answers <- data.frame(item = 1:2)
#' answers$response <- list(
#'   list(model_version = "version A", reused = TRUE,
#'        adjustments = data.frame(param = "seed", action = "dropped")),
#'   list(model_version = "version A", reused = FALSE)
#' )
#' diagnostics_table(answers)
#' @export
diagnostics_table <- function(x, ...) {
  out <- if (llmr_method_exists("diagnostics", x)) LLMR::diagnostics(x, ...)
  if (!is.null(out)) out <- as_display_table(out)
  if (!is.list(x)) return(out)

  if (inherits(x, "panel_responses")) {
    models <- x$meta$served_models %||% x$data[["model_version"]]
    changes <- x$meta$adjustments
    reused <- x$meta$reused
  } else {
    calls <- if (is.data.frame(x[["data"]])) x[["data"]] else x
    replies <- if (inherits(x, "llmr_response")) list(x) else calls[["response"]]
    replies <- if (is.list(replies)) Filter(is.list, replies) else list()
    models <- c(calls[["model_version"]], unlist(lapply(replies, "[[", "model_version")))
    changes <- lapply(replies, "[[", "adjustments")
    reused <- vapply(replies, function(r) r[["reused"]] %||% NA, logical(1))
  }
  models <- unique(models[!is.na(models) & nzchar(models)])
  # A drop can trim a list, and a later hook can restore a setting.
  dropped <- unique(unlist(lapply(changes, function(x) {
    if (!is.data.frame(x)) return(NULL)
    last <- !duplicated(x$param, fromLast = TRUE)
    whole <- x$action == "dropped" & is.na(x[["sent"]] %||% NA)
    setdiff(x$param[last & whole], names(attr(x, "settings", exact = TRUE)))
  })))
  details <- list()
  if (length(models)) details$served_model <- paste(models, collapse = ", ")
  if (length(dropped)) details$not_sent <- paste(dropped, collapse = ", ")
  if (any(!is.na(reused))) {
    details$reused_calls <- sum(reused)
    if (anyNA(reused) && any(reused, na.rm = TRUE)) {
      details$reused_calls <- paste("at least", sum(reused, na.rm = TRUE))
    }
  }
  if (!length(details)) return(out)
  if (is.null(out)) return(as.data.frame(details, stringsAsFactors = FALSE))
  for (name in setdiff(names(details), names(out))) {
    out[[name]] <- rep(details[[name]], nrow(out))
  }
  out
}

#' Show the studio sidebar
#'
#' The sidebar starts in demo mode. In live mode, users can edit the
#' model ID from [provider_registry()]. [build_llm_config()] leaves out
#' any generation setting the user leaves blank.
#'
#' @param id The module ID to pass to [shell_context()]. Use `NULL` for
#'   inputs in the current namespace.
#' @param default_provider The provider to select when the app opens.
#' @param max_tokens_help Help text beside the output token limit.
#' @param max_tokens_placeholder Text to show when the limit is blank.
#' @return A [bslib::sidebar()] for a Shiny page.
#' @seealso [shell_context()] for an example.
#' @export
shell_sidebar <- function(
    id = NULL, default_provider = "groq",
    max_tokens_help = "Leave blank to use the model default.",
    max_tokens_placeholder = "Model default") {
  ns <- shiny::NS(id)
  max_tokens_input <- shiny::numericInput(
    ns("max_tokens"),
    shiny::tagList(
      "Max output tokens ",
      help_tip(max_tokens_help)
    ),
    value = NULL,
    min = 1,
    step = 1
  )
  max_tokens_input <- shiny::tagAppendAttributes(
    max_tokens_input,
    placeholder = max_tokens_placeholder,
    .cssSelector = "input"
  )

  bslib::sidebar(
    width = 330,
    shiny::radioButtons(ns("run_mode"), "Mode",
                        choices = c("Demo" = "demo", "Live" = "live"),
                        selected = "demo", inline = TRUE),
    shiny::conditionalPanel(
      condition = "input.run_mode === 'demo'",
      shiny::tags$p(
        class = "text-body-secondary small",
        "Demo mode generates responses offline."
      ),
      ns = ns
    ),
    shiny::conditionalPanel(
      condition = "input.run_mode === 'live'",
      shiny::selectInput(
        ns("provider"), "Provider",
        choices = provider_choices(), selected = default_provider
      ),
      shiny::textInput(
        ns("model"),
        shiny::tagList(
          "Model ",
          help_tip("Enter a model ID from the selected provider.")
        ),
        value = provider_default_model(default_provider),
        placeholder = "Model ID from the selected provider"
      ),
      shiny::uiOutput(ns("key_state_tile")),
      bslib::accordion(
        bslib::accordion_panel(
          "Generation settings",
          shiny::numericInput(
            ns("temperature"),
            shiny::tagList(
              "Temperature ",
              help_tip(paste(
                "Higher values give more variable wording.",
                "Leave this field blank to omit temperature."
              ))
            ),
            value = NULL,
            min = 0,
            max = 2,
            step = 0.1
          ),
          max_tokens_input,
          shiny::selectInput(
            ns("reasoning_effort"),
            shiny::tagList(
              "Reasoning effort ",
              help_tip("Support depends on the provider and model.")
            ),
            choices = c(
              "Model default" = "",
              "None" = "none",
              "Minimal" = "minimal",
              "Low" = "low",
              "Medium" = "medium",
              "High" = "high",
              "Extra high" = "xhigh",
              "Maximum" = "max"
            ),
            selected = ""
          )
        ),
        open = FALSE
      ),
      ns = ns
    ),
    shiny::uiOutput(ns("usage_tile"))
  )
}

#' Connect a sidebar to the Shiny server
#'
#' Call `shell_context()` once per sidebar. Each sidebar tracks its own
#' usage. When the user switches providers, the model field shows the
#' selected provider's default.
#'
#' `can_run()` returns `TRUE` in demo mode or when [key_state()] finds a
#' key. The app must still check the input data. Only the provider can
#' tell whether it accepts the key.
#'
#' @param input,output,session The Shiny server arguments.
#' @param id The ID passed to [shell_sidebar()]. Leave it `NULL` if the
#'   server arguments already belong to the sidebar's namespace.
#' @return A list with reactive functions for `provider`, `model`, `mode`,
#'   `temperature`, `max_tokens`, `reasoning_effort`, `key`, and `can_run`.
#'   Call `set_plan(calls, label)` to show a pending run. Call
#'   `add_usage(extract_token_counts(result))` to record usage and clear
#'   the pending run.
#' @examples
#' ui <- bslib::page_sidebar(
#'   sidebar = shell_sidebar("survey"),
#'   shiny::textOutput("mode")
#' )
#' server <- function(input, output, session) {
#'   survey <- shell_context(input, output, session, id = "survey")
#'   output$mode <- shiny::renderText(survey$mode())
#' }
#' app <- shiny::shinyApp(ui, server)
#' @export
shell_context <- function(input, output, session, id = NULL) {
  if (!is.null(id)) {
    return(shiny::moduleServer(id, shell_context, session = session))
  }

  shiny::observeEvent(input$provider, {
    shiny::updateTextInput(session, "model",
                           value = provider_default_model(input$provider))
  }, ignoreInit = TRUE)

  usage_state <- shiny::reactiveVal(usage_empty())
  key <- shiny::reactive(key_state(input$provider))

  output$key_state_tile <- shiny::renderUI(key_state_tile(key()))
  output$usage_tile <- shiny::renderUI(usage_tile(usage_state()))

  list(
    provider = shiny::reactive(input$provider),
    model = shiny::reactive(input$model),
    mode = shiny::reactive(input$run_mode),
    temperature = shiny::reactive(input$temperature),
    max_tokens = shiny::reactive(input$max_tokens),
    reasoning_effort = shiny::reactive(input$reasoning_effort),
    key = key,
    can_run = shiny::reactive({
      identical(input$run_mode, "demo") || isTRUE(key()$found)
    }),
    set_plan = function(calls, label = "Next run") {
      usage_state(usage_set_plan(usage_state(), calls, label))
    },
    add_usage = function(tokens) {
      usage_state(usage_add(usage_state(), tokens))
    }
  )
}
