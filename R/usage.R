#' Start a session usage record
#'
#' [usage_add()] updates the record after a run. [usage_tile()] shows it
#' in the app.
#'
#' @return A named list. The token subtotals `sent`, `received`, and
#'   `total` start at zero as doubles. The integer counts `calls`,
#'   `result_rows`, `unknown`, `sent_unknown`, `received_unknown`, and
#'   `planned_calls` start at zero. `planned_label` is `"No pending run"`.
#' @export
usage_empty <- function() {
  list(calls = 0L, result_rows = 0L, sent = 0, received = 0, total = 0,
       unknown = 0L, sent_unknown = 0L, received_unknown = 0L,
       planned_calls = 0L, planned_label = "No pending run")
}

#' Show the expected call count for the next run
#'
#' @param state A usage record from [usage_empty()] or [usage_add()].
#' @param calls The number of calls you expect the next run to make.
#' @param label A short description of the run.
#' @return The usage record with `planned_calls` and `planned_label` set.
#' @export
usage_set_plan <- function(state, calls, label = "Next run") {
  state$planned_calls <- as.integer(calls %||% 0)
  state$planned_label <- label
  state
}

#' Add a run to a session usage record
#'
#' The function adds the reported counts and clears the pending run.
#' It keeps separate counts of replies with missing usage.
#'
#' @details
#' Missing token values leave the stored subtotals unchanged. If you omit
#' `total`, the function adds `sent` and `received` when both are known
#' and `unknown` is absent or zero. An explicit `NA` total stays unknown.
#' Token counts must be finite nonnegative whole numbers. An invalid
#' value gives a warning and counts as missing.
#'
#' Supply `unknown` to count replies with any missing token count. If you
#' omit it, the function uses `calls` when any token count is missing and
#' zero otherwise. It uses the same rule for `sent_unknown` and
#' `received_unknown`, checking each part separately. It never infers
#' missing counts from `result_rows`.
#'
#' Omitted call and row counts add zero. An explicit `NA` count gives a
#' warning and stays unknown. Other counts must be nonnegative whole
#' numbers that fit in an R integer. A saved record without counts for
#' missing usage starts them at zero.
#'
#' @param state A usage record. Use `NULL` to start with [usage_empty()].
#' @param tokens A named list, usually from [extract_token_counts()]. It
#'   may contain `calls`, `result_rows`, `sent`, `received`, `total`,
#'   `unknown`, `sent_unknown`, and `received_unknown`.
#' @return The updated record with double token subtotals and integer counts.
#'   `planned_calls` is zero and `planned_label` is `"No pending run"`.
#'   The record keeps any other fields.
#' @examples
#' state <- usage_set_plan(usage_empty(), calls = 2, label = "Survey")
#' state <- usage_add(state, list(calls = 2, sent = 120, received = 40))
#' state <- usage_add(state, list(calls = 1))
#' state[c("calls", "sent", "received", "total", "unknown")]
#' @export
usage_add <- function(state, tokens) {
  state <- state %||% usage_empty()
  calls <- count_field(tokens[["calls"]], "tokens$calls")
  rows <- count_field(tokens[["result_rows"]], "tokens$result_rows")
  sent <- token_field(tokens[["sent"]], "sent")
  received <- token_field(tokens[["received"]], "received")
  total <- token_field(tokens[["total"]], "total")
  if (is.null(tokens[["total"]]) &&
      (is.null(tokens[["unknown"]]) || isTRUE(tokens[["unknown"]] == 0)) &&
      !is.na(sent) && !is.na(received)) total <- sent + received
  subtotal <- list(sent = sent, received = received, total = total)
  missing <- list(unknown = anyNA(c(sent, received, total)),
                  sent_unknown = is.na(sent), received_unknown = is.na(received))
  counts <- list(calls = calls, result_rows = rows)
  for (name in names(missing)) {
    counts[[name]] <- if (!is.null(tokens[[name]])) {
      count_field(tokens[[name]], paste0("tokens$", name))
    } else if (missing[[name]]) calls else 0L
  }
  for (name in names(counts)) {
    state[[name]] <- as.integer(as.double(state[[name]] %||% 0L) + counts[[name]])
  }
  for (name in names(subtotal)) {
    state[[name]] <- as.double(state[[name]] %||% 0) + sum(subtotal[[name]], na.rm = TRUE)
  }
  state$planned_calls <- 0L
  state$planned_label <- "No pending run"
  state
}

# Token counts can exceed the range of R integers.
token_field <- function(x, name) {
  if (!length(x)) return(NA_real_)
  if (length(x) == 1L && is.na(x) && !is.nan(x)) return(NA_real_)
  if (length(x) == 1L && is.numeric(x) && is.finite(x) &&
      x >= 0 && x == trunc(x)) {
    return(as.numeric(x))
  }
  warning(sprintf("`tokens$%s` must be one finite nonnegative whole number; it is treated as unknown.",
                  name), call. = FALSE)
  NA_real_
}

#' Display session usage
#'
#' The box shows recorded calls and any result rows counted separately.
#' It shows the next run if the expected call count is positive.
#'
#' The box checks missing counts separately for sent and received tokens.
#' It shows each complete subtotal as a number. When some counts are
#' missing, it shows "at least" before a positive subtotal and "unknown"
#' for zero. An `NA` subtotal also displays as "unknown". If both parts
#' are unknown, the box says "Token usage unknown". A separate line gives
#' the number of replies with incomplete usage.
#'
#' The box treats missing count fields in saved records as zero. It shows
#' an explicit `NA` call or row count as unknown.
#'
#' @param state A usage record from [usage_add()], or `NULL` for an empty record.
#' @return A value box from [bslib::value_box()].
#' @export
usage_tile <- function(state) {
  state <- state %||% usage_empty()
  calls <- as.integer(state$calls %||% 0L)
  result_rows <- as.integer(state$result_rows %||% 0L)
  unknown <- as.integer(state$unknown %||% 0L)
  some_unknown <- is.na(unknown) || unknown > 0L
  sent <- state$sent %||% 0L
  received <- state$received %||% 0L
  bound <- function(v, missing) {
    if (is.na(v)) return("unknown")
    value <- format(v, scientific = FALSE, trim = TRUE)
    if (isTRUE(missing == 0L)) return(value)
    if (v == 0) "unknown" else paste("at least", value)
  }
  sent <- bound(sent, state$sent_unknown %||% 0L)
  received <- bound(received, state$received_unknown %||% 0L)
  token_line <- if (identical(sent, "unknown") && identical(received, "unknown")) {
    "Token usage unknown"
  } else {
    paste0("Sent ", sent, " / Received ", received, " tokens")
  }
  unknown_line <- if (some_unknown) {
    text <- if (is.na(unknown)) "Usage was not reported for some replies." else
      paste("Usage was not reported for", unknown, if (unknown == 1L) "reply." else "replies.")
    shiny::tags$p(class = "small text-body-secondary", text)
  }
  realized <- c(
    if (is.na(calls)) "Unknown number of calls" else
      paste(calls, if (calls == 1L) "call" else "calls"),
    if (is.na(result_rows)) "unknown result rows" else if (result_rows > 0L)
      paste(result_rows, if (result_rows == 1L) "result row" else "result rows")
  )
  planned <- as.integer(state$planned_calls %||% 0L)
  planned_line <- if (isTRUE(planned > 0L)) {
    label <- sub("[.]+$", "", state$planned_label %||% "Next run")
    shiny::tags$p(paste(planned, "planned", if (planned == 1L) "call." else "calls.",
                        paste0(label, ".")))
  } else shiny::tags$p("No pending run")
  bslib::value_box(
    title = "Session usage",
    value = paste(realized, collapse = " | "),
    showcase = shiny::tags$span("Usage"),
    shiny::tags$p(token_line),
    unknown_line,
    shiny::tags$p(class = "small text-body-secondary", "Calls are API requests."),
    planned_line
  )
}
