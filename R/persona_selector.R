#' Add a persona table to a Shiny app
#'
#' Pair the table with [persona_selector_server()] using the same ID.
#' Set the table height in the server function.
#'
#' @param id The Shiny module ID.
#' @return Shiny controls for a selection count and a `DT` table. If
#'   `DT` is missing, the app displays a message about installing it.
#' @export
persona_selector_ui <- function(id) {
  ns <- shiny::NS(id)
  if (!pkg_available("DT")) {
    return(shiny::tags$div(class = "text-muted",
      "Install the 'DT' package to browse and select personas."))
  }
  shiny::tagList(
    shiny::tags$p(
      class = "small text-body-secondary mb-2",
      role = "status",
      shiny::textOutput(ns("selection_count"), inline = TRUE)
    ),
    DT::DTOutput(ns("table"))
  )
}

#' Get the rows selected in a persona table
#'
#' The table starts in input order and includes up to 500 rows. The count
#' tells users when the table shows only part of the data. The selector
#' passes numbers to the table without display rounding. It sends
#' plain numeric columns of whole numbers as text if a value has
#' magnitude of at least 2^53. Supply IDs as text to keep leading zeros
#' and digits beyond the precision of R numbers.
#'
#' @param id The ID you gave [persona_selector_ui()].
#' @param data A data frame with one row per person, or a reactive
#'   expression that returns one.
#' @param overview A data frame in the same row order as `data`, or a
#'   function that builds one from `data`. The default uses
#'   [LLMR::llm_persona_overview()] when available. If LLMR is missing,
#'   the table shows the first six columns of `data`. If the default
#'   overview fails, the function warns and shows those columns.
#' @param page_length The number of rows per page. The default is 8.
#' @param height The height of the scrollable table body in CSS units.
#' @param empty_selection_note Text to show when the user selects no rows.
#'   The default says the app will draw a sample. The selector itself
#'   draws no sample. Set this to `NULL` to show only the count.
#' @return A reactive expression that returns the selected row numbers
#'   in `data` as integers. It returns `integer(0)` when the selection
#'   is empty or `DT` is missing.
#' @examples
#' people <- data.frame(id = c("001", "002"), age = c(24, 51))
#' ui <- shiny::fluidPage(persona_selector_ui("people"), shiny::tableOutput("chosen"))
#' server <- function(input, output, session) {
#'   selected <- persona_selector_server("people", people, overview = people,
#'                                       empty_selection_note = NULL)
#'   output$chosen <- shiny::renderTable(people[selected(), , drop = FALSE])
#' }
#' app <- shiny::shinyApp(ui, server)
#' @export
persona_selector_server <- function(id, data, overview = NULL,
                                    page_length = 8L, height = "260px",
                                    empty_selection_note =
                                      "A seeded sample of the requested size will be drawn.") {
  shiny::moduleServer(id, function(input, output, session) {
    if (!pkg_available("DT")) {
      return(shiny::reactive(integer(0)))
    }
    data_r <- if (shiny::is.reactive(data)) data else shiny::reactive(data)

    overview_r <- shiny::reactive({
      d <- data_r()
      if (is.null(d)) return(NULL)
      ov <- overview
      if (is.null(ov) && pkg_available("LLMR")) {
        ov <- tryCatch(LLMR::llm_persona_overview(d), error = function(e) {
          warning("The persona overview failed. The table shows up to six input columns. ",
                  conditionMessage(e), call. = FALSE)
          NULL
        })
      }
      if (is.null(ov)) ov <- d[, seq_len(min(6L, ncol(d))), drop = FALSE]
      if (is.function(ov)) ov <- ov(d)
      if (is.null(ov)) return(NULL)
      # JavaScript cannot distinguish every integer at or above 2^53 in magnitude.
      ov <- utils::head(as.data.frame(ov), 500L)
      for (i in seq_along(ov)) {
        x <- ov[[i]]
        if (is.double(x) && !is.object(x) && any(abs(x) >= 2^53, na.rm = TRUE) &&
            all(x == trunc(x), na.rm = TRUE)) {
          ov[[i]] <- ifelse(is.na(x), NA_character_, sprintf("%.0f", x))
        }
      }
      ov
    })

    selected_r <- shiny::reactive({
      sel <- input$table_rows_selected
      if (is.null(sel)) integer(0) else as.integer(sel)
    })

    output$selection_count <- shiny::renderText({
      d <- data_r()
      total <- if (is.null(d)) 0L else NROW(d)
      shown <- NROW(overview_r())
      selected <- length(selected_r())
      count <- paste0(selected, " of ", total, " selected.")
      if (shown < total) {
        count <- paste0("Showing ", shown, " of ", total, " rows. ", count)
      }
      if (!selected && length(empty_selection_note)) {
        count <- paste(count, empty_selection_note)
      }
      count
    })

    output$table <- DT::renderDT({
      ov <- shiny::req(overview_r())
      DT::datatable(
        ov, selection = "multiple", rownames = TRUE,
        options = list(pageLength = page_length, scrollX = TRUE,
                       scrollY = height, lengthChange = FALSE,
                       searchHighlight = TRUE))
    }, server = TRUE)

    selected_r
  })
}
