#' Get the demo notice
#'
#' @return The string that [demo_runner()] puts in the `demo_notice` column.
#' @export
demo_notice <- function() {
  "DEMO RESULT -- offline stub, not a model, not a finding"
}

#' Build a configuration from the sidebar settings
#'
#' The function passes the settings to [LLMR::llm_config()]. It leaves
#' out blank settings (`NULL`, `NA`, or an empty string). A temperature
#' of zero is an explicit setting. The model may use some of its output
#' tokens for reasoning. Check [diagnostics_table()] after a run to see
#' which settings LLMR left out of the request.
#'
#' @param provider,model The provider ID and model ID.
#' @param ... Other arguments for [LLMR::llm_config()].
#' @param temperature The sampling temperature.
#' @param max_tokens The limit on output tokens.
#' @param reasoning_effort The effort level to request. The sidebar offers
#'   `"none"`, `"minimal"`, `"low"`, `"medium"`, `"high"`, `"xhigh"`,
#'   and `"max"`. Support depends on the model. A blank leaves the choice
#'   to the model.
#' @return An `llm_config` object. Building it makes no model call.
#' @examples
#' if (requireNamespace("LLMR", quietly = TRUE)) {
#'   config <- build_llm_config("groq", provider_default_model("groq"),
#'                              temperature = NA, reasoning_effort = "low")
#'   config$model_params
#' }
#' @export
build_llm_config <- function(provider, model, ..., temperature = NULL,
                             max_tokens = NULL, reasoning_effort = NULL) {
  if (!pkg_available("LLMR")) stop("Install LLMR to build a live config.", call. = FALSE)
  model_params <- list(...)
  settings <- list(temperature = temperature, max_tokens = max_tokens,
                   reasoning_effort = reasoning_effort)
  for (name in names(settings)) {
    x <- settings[[name]]
    if (length(x) == 1L && !is.na(x) && nzchar(trimws(x))) model_params[[name]] <- x
  }
  do.call(
    LLMR::llm_config,
    c(list(provider = provider, model = model), model_params)
  )
}

#' Create an offline runner for demo results
#'
#' The runner reads one text per row and calls `responder` on each text
#' in order. You can pass it to a function that takes a `.runner` argument.
#' The runner makes no model calls.
#'
#' @param responder A function that takes one string and returns one string.
#'   The default returns `"demo response"` for every row.
#' @param text_cols Column names to try in order. The runner uses the first
#'   one it finds and treats missing text as an empty string. If none
#'   match, it joins the contents of each row's `messages` field with
#'   spaces, or uses an empty string if that field is absent.
#' @return A function of class `llmrshiny_demo_runner`. It takes a request
#'   data frame and returns it with `response_text`, `success`, `response_id`
#'   and simulated counts in `sent_tokens`, `rec_tokens` and `total_tokens`.
#'   [annotate_demo_result()] adds the demo labels. The print method
#'   shows [demo_notice()] once and returns the result invisibly.
#' @examples
#' echo <- demo_runner(function(text) text)
#' echo(data.frame(text = c("More buses", "Safer crossings")))
#' @export
demo_runner <- function(responder = NULL,
                        text_cols = c("text", "unit", "document", "prompt", "input")) {
  responder <- responder %||% function(t) "demo response"

  runner <- function(experiments, ...) {
    df <- as.data.frame(experiments, stringsAsFactors = FALSE)
    n <- NROW(df)
    text_col <- intersect(text_cols, names(df))[1]
    texts <- if (!is.na(text_col)) as.character(df[[text_col]]) else {
      if ("messages" %in% names(df)) {
        vapply(df$messages, function(m) paste(unlist(m), collapse = " "), character(1))
      } else rep("", n)
    }
    texts[is.na(texts)] <- ""

    response <- vapply(texts, function(t) as.character(responder(t %||% "")),
                       character(1), USE.NAMES = FALSE)

    df$response_text <- response
    # A zero-row data frame needs a zero-length column.
    df$success <- rep(TRUE, n)
    df$sent_tokens <- pmax(1L, nchar(texts) %/% 4L)
    df$rec_tokens <- pmax(1L, nchar(response) %/% 4L)
    df$total_tokens <- df$sent_tokens + df$rec_tokens
    # By default, paste0() recycles a zero-length argument as an empty string.
    df$response_id <- if (n > 0) paste0("demo-", seq_len(n)) else character(0)
    annotate_demo_result(df)
  }
  structure(runner, class = c("llmrshiny_demo_runner", "function"))
}

#' Choose a demo or live runner
#'
#' Demo runs use [demo_runner()]. Live runs need LLMR and a data frame
#' with two list-columns. Each row needs an `llm_config` in `config` and
#' its messages in `messages`. Use [build_llm_config()] for the settings.
#'
#' @param mode Use `"demo"` for offline results or `"live"` to send requests.
#' @param responder A function for demo replies. See [demo_runner()].
#' @param log Optional file path for this run. When logging is active,
#'   LLMR keeps its destination and reuse setting. The runner copies
#'   only the records appended during each call. Otherwise LLMR logs
#'   directly to this file and keeps draw counts between calls.
#' @param in_process Set this to `TRUE` to run live calls in the current R
#'   process. This requires the future package. The runner restores your
#'   worker settings even if a call fails. By default LLMR chooses the workers.
#' @return A function that takes a request data frame. In live mode it
#'   passes the data and any extra arguments to [LLMR::call_llm_par()]
#'   and returns an `llmr_experiment` data frame. Check `success` for each
#'   row. In demo mode it returns a data frame labeled by [demo_runner()].
#' @examples
#' run <- build_runner("demo")
#' result <- run(data.frame(text = "More buses"))
#' is_demo_result(result)
#' run_here <- build_runner("live", in_process = TRUE)
#' @export
build_runner <- function(mode, responder = NULL, in_process = FALSE, log = NULL) {
  if (!identical(mode, "demo") && !identical(mode, "live")) {
    stop("`mode` must be \"demo\" or \"live\", not ", deparse(mode), ".", call. = FALSE)
  }
  if (!is.null(log)) {
    if (!is.character(log) || length(log) != 1L || is.na(log) || !nzchar(log) || dir.exists(log))
      stop("`log` must be the path of one file.", call. = FALSE)
    if (!file.exists(log) && !file.create(log)) stop("Cannot create the file in `log`.", call. = FALSE)
    log <- normalizePath(log, mustWork = TRUE)
    private <- log
  }
  if (identical(mode, "demo")) return(demo_runner(responder))
  if (!isTRUE(in_process) && !isFALSE(in_process)) {
    stop("`in_process` must be TRUE or FALSE.", call. = FALSE)
  }

  function(experiments, ...) {
    if (!pkg_available("LLMR")) stop("Install LLMR to run live calls.", call. = FALSE)
    if (!is.data.frame(experiments) || !all(c("messages", "config") %in% names(experiments)) ||
        !is.list(experiments$config) || !is.list(experiments$messages) ||
        !all(vapply(experiments$config, inherits, logical(1), "llm_config"))) {
      stop("`experiments` needs the list-columns `config` and `messages`, with an `llm_config` in each row.",
           call. = FALSE)
    }
    if (!is.null(log)) {
      path <- LLMR::llm_log_active()$path
      if (is.null(path)) {
        messages <- options("llmr.log_messages")
        on.exit(options(messages))
        on.exit(private <<- LLMR::llm_log_disable(), add = TRUE, after = FALSE)
        LLMR::llm_log_enable(private)
      } else if (path != log) {
        # Hold the same file open across the call, even if the path moves.
        if (!file.exists(path)) stop("The active LLMR log is missing: ", path, call. = FALSE)
        input <- file(path, "rb")
        on.exit(close(input))
        seek(input, 0, origin = "end")
        start <- seek(input)
        on.exit(tryCatch({
          if (!file.exists(path)) stop("The active log moved during the call.")
          size <- file.size(path) - start
          if (size < 0) stop("The active log was truncated.")
          if (size > 0) {
            bytes <- readBin(input, "raw", size)
            if (length(bytes) != size) stop("Cannot read the appended records.")
            output <- file(log, "ab")
            tryCatch(writeBin(bytes, output), finally = close(output))
          }
        }, error = function(e) warning("Run log may be incomplete. ", conditionMessage(e),
                                      call. = FALSE)), add = TRUE, after = FALSE)
      }
    }
    if (in_process) {
      if (!requireNamespace("future", quietly = TRUE)) {
        stop("Install future to run calls in this process.", call. = FALSE)
      }
      # LLMR can start workers on a default sequential plan. Disabling
      # cleanup preserves the caller's workers while this plan is active.
      previous <- future::plan(future::sequential, gc = FALSE, .cleanup = FALSE)
      on.exit(future::plan(previous, .cleanup = FALSE, .init = FALSE), add = TRUE)
    }
    LLMR::call_llm_par(experiments, ...)
  }
}

#' Label a data frame as demo output
#'
#' [demo_runner()] labels its output automatically. Use this function
#' when you make demo results yourself.
#'
#' @param x A data frame of results.
#' @return The data frame with class `llmrshiny_demo_result`. The function
#'   sets `run_mode` to `"demo"` and `demo_notice` to [demo_notice()] in
#'   every row.
#' @examples
#' annotate_demo_result(data.frame(response_text = "Transit"))
#' @export
annotate_demo_result <- function(x) {
  n <- NROW(x)
  x$run_mode <- rep("demo", n)
  x$demo_notice <- rep(demo_notice(), n)
  class(x) <- unique(c("llmrshiny_demo_result", class(x)))
  x
}

#' Check whether a result contains demo output
#'
#' @param x A result object.
#' @return `TRUE` if `x` has class `llmrshiny_demo_result` or if a list or
#'   data frame has any `run_mode` value equal to `"demo"`. A mixed data
#'   frame can contain live rows even when this function returns `TRUE`.
#'   The function also recognizes demo metadata in panel results and
#'   focus group sessions.
#' @export
is_demo_result <- function(x) {
  inherits(x, "llmrshiny_demo_result") ||
    (is.list(x) && (any(x[["run_mode"]] %in% "demo") ||
      (inherits(x, "panel_responses") && identical(x$meta$mode, "demo")) ||
      (inherits(x, "focus_group_result") && identical(x$metadata$run_mode, "demo")))) ||
    (inherits(x, "FocusGroup") && identical(x$records$info$extra$run_mode, "demo"))
}

#' @param x A demonstration result.
#' @param ... Passed to the next print method.
#' @rdname demo_runner
#' @export
print.llmrshiny_demo_result <- function(x, ...) {
  cat(demo_notice(), "\n", sep = "")
  shown <- x
  shown$demo_notice <- NULL
  class(shown) <- setdiff(class(shown), "llmrshiny_demo_result")
  print(shown, ...)
  invisible(x)
}

#' Label demo results in a Shiny app
#'
#' @return A warning card that displays [demo_notice()].
#' @export
demo_banner_ui <- function() {
  bslib::card(
    class = "border-warning",
    bslib::card_body(shiny::tags$strong(demo_notice()))
  )
}

#' Count calls and tokens in a result
#'
#' The function sums the reported counts for [usage_add()]. It includes
#' usage from attempted calls that failed. Demo rows, skipped requests
#' and replies read from a log contribute only to `result_rows`.
#'
#' @details
#' **Token counts.** The function uses each row's `total_tokens`, or adds
#' `sent_tokens` and `rec_tokens` if the total is missing and both are
#' known. A missing column counts as missing data. The function warns once
#' per column with nonnumeric, negative, fractional or nonfinite counts
#' and treats those values as missing. A logical column of `NA` values
#' needs no conversion and gives no warning.
#'
#' `unknown` counts live rows missing any count after this calculation.
#' `sent_unknown` and `received_unknown` count rows missing sent and
#' received counts, respectively.
#' When rows share a request, the first row can hold usage for all of them.
#' The function excludes later rows (`rowpack_row > 1`) from these counts
#' only if a live row with the same `rowpack_id` and `rowpack_row == 1`
#' is present.
#'
#' **Call counts.** The function tries `call_id`, `request_id`, then
#' `response_id`. It uses the first column with complete IDs on at least
#' one live row and on every live row that did not fail. Each distinct
#' ID counts once. A list-column can hold several IDs per row. An empty
#' entry or a missing ID makes a row incomplete. Each failed row
#' (`success = FALSE`) with incomplete IDs adds one call.
#'
#' If all live rows failed, the function counts one call per row when an
#' ID column has no complete IDs and no other ID column qualifies.
#' Otherwise, when no column qualifies, it counts result rows and warns
#' if any row that did not fail has incomplete IDs.
#'
#' `run_mode = "demo"` marks demo rows. If `run_mode` is absent, the
#' `llmrshiny_demo_result` class marks the entire frame as demo output.
#'
#' @param x A result data frame or a list of data frames. For a list, the
#'   function prefers a frame with both IDs and token counts, then one
#'   with IDs alone, then one with counts alone, then any other frame.
#'   A tie gives a warning and the first tied frame wins.
#' @param fallback_calls The number of calls to count if `x` contains no
#'   data frame. Supply a nonnegative whole number that fits in an R
#'   integer. A positive count has unknown usage. `NA` stays unknown
#'   and gives a warning.
#' @return A named list with double subtotals `sent`, `received`, and
#'   `total`, and integer counts `unknown`, `sent_unknown`, and
#'   `received_unknown`. A subtotal with no reported values is `NA` if
#'   any usage is unknown and zero otherwise.
#'
#'   `calls` gives the number of calls when the IDs or fallback allow a
#'   count. Otherwise `result_rows` gives the row count. A mix of demo
#'   rows and identifiable live calls gives both fields.
#' @examples
#' calls <- data.frame(response_id = c("r1", "r2"),
#'                     sent_tokens = c(100L, 110L),
#'                     rec_tokens = c(20L, NA))
#' extract_token_counts(calls)
#' @export
extract_token_counts <- function(x, fallback_calls = 0L) {
  df <- find_call_frame(x)
  if (is.null(df)) {
    n <- count_field(fallback_calls, "fallback_calls")
    known <- if (identical(n, 0L)) 0 else NA_real_
    return(list(calls = n, sent = known, received = known, total = known,
                unknown = n, sent_unknown = n, received_unknown = n))
  }

  n <- NROW(df)
  excluded <- if ("run_mode" %in% names(df)) df$run_mode %in% "demo" else
    rep(inherits(df, "llmrshiny_demo_result"), n)
  if ("error_code" %in% names(df)) excluded <- excluded | df$error_code %in% "llmr_not_sent"
  if ("finish_reason" %in% names(df)) excluded <- excluded | df$finish_reason %in% "skipped"
  if ("reused" %in% names(df)) excluded <- excluded | df$reused %in% TRUE
  replies <- df[["response"]]
  if (is.list(replies)) excluded <- excluded | vapply(replies, function(r) is.list(r) && isTRUE(r$reused), TRUE)
  live <- !excluded
  sent <- token_column(df, "sent_tokens")[live]
  received <- token_column(df, "rec_tokens")[live]
  total <- token_column(df, "total_tokens")[live]
  total <- ifelse(is.na(total) & !is.na(sent) & !is.na(received),
                  sent + received, total)
  failed <- if ("success" %in% names(df)) df$success %in% FALSE else rep(FALSE, n)
  pack <- df[["rowpack_row"]]
  pack_id <- df[["rowpack_id"]]
  follow_on <- rep(FALSE, n)
  if (is.numeric(pack) && !is.null(pack_id)) {
    first <- pack_id[live & !is.na(pack) & pack == 1 & !is.na(pack_id)]
    follow_on <- !is.na(pack) & pack > 1 & !is.na(pack_id) & pack_id %in% first
  }
  unknown <- sum((is.na(sent) | is.na(received) | is.na(total)) &
                   !follow_on[live])
  sent_unknown <- sum(is.na(sent) & !follow_on[live])
  received_unknown <- sum(is.na(received) & !follow_on[live])
  observed <- function(v) {
    if (unknown && all(is.na(v))) NA_real_ else sum(as.double(v), na.rm = TRUE)
  }
  calls <- if (n && !any(live)) 0L else count_calls(df, live, failed)
  count <- list(calls = calls)
  if (is.null(calls)) count <- list(result_rows = n)
  else if (any(excluded)) count$result_rows <- sum(excluded)
  c(count, list(sent = observed(sent), received = observed(received),
                total = observed(total), unknown = as.integer(unknown),
                sent_unknown = as.integer(sent_unknown),
                received_unknown = as.integer(received_unknown)))
}

find_call_frame <- function(x) {
  if (is.data.frame(x)) return(x)
  if (!is.list(x)) return(NULL)
  positions <- which(vapply(x, is.data.frame, logical(1)))
  frames <- x[positions]
  if (!length(frames)) return(NULL)
  has_any <- function(cols) {
    vapply(frames, function(d) any(cols %in% names(d)), logical(1))
  }
  tokens <- has_any(c("sent_tokens", "rec_tokens", "total_tokens"))
  ids <- has_any(c("call_id", "request_id", "response_id"))
  rank <- ifelse(tokens & ids, 1L, ifelse(ids, 2L, ifelse(tokens, 3L, 4L)))
  best <- which(rank == min(rank))
  if (length(best) > 1L) {
    labels <- names(frames)
    if (is.null(labels)) labels <- rep("", length(frames))
    unnamed <- is.na(labels) | !nzchar(labels)
    labels[unnamed] <- as.character(positions[unnamed])
    warning("Several call frames have the same rank: ",
            paste(labels[best], collapse = ", "), "; using ", labels[best[1]],
            ".", call. = FALSE)
  }
  frames[[best[1]]]
}

# A logical column filled with NA can represent missing numeric counts.
token_column <- function(df, column) {
  v <- df[[column]]
  n <- NROW(df)
  if (is.null(v) || (is.logical(v) && all(is.na(v)))) return(rep(NA_real_, n))
  if (!is.numeric(v)) {
    warning(sprintf(
      "Token column `%s` is %s, not numeric; its counts are treated as unknown.",
      column, class(v)[[1]]
    ), call. = FALSE)
    return(rep(NA_real_, n))
  }
  invalid <- is.nan(v) | (!is.na(v) & (!is.finite(v) | v < 0 | v != trunc(v)))
  if (any(invalid)) {
    warning(sprintf(
      "Token column `%s` contains invalid counts; they are treated as unknown.",
      column), call. = FALSE)
    v[invalid] <- NA_real_
  }
  as.numeric(v)
}

# Failed rows without an ID count separately because the provider may
# have failed before assigning one.
count_calls <- function(df, rows, failed) {
  if (!any(rows)) return(NULL)
  complete <- function(id) {
    if (is.list(id)) return(length(id) > 0L && all(vapply(id, complete, logical(1))))
    id <- as.character(id)
    length(id) > 0L && all(!is.na(id) & nzchar(id))
  }
  partial <- NULL
  unidentified_failures <- FALSE
  for (column in intersect(c("call_id", "request_id", "response_id"), names(df))) {
    v <- df[[column]]
    ids <- lapply(v[rows], function(id) as.character(unlist(id, use.names = FALSE)))
    has <- vapply(v[rows], complete, logical(1))
    if (!any(has) && all(failed[rows])) {
      unidentified_failures <- TRUE
      next
    }
    if (all(has | failed[rows])) {
      return(as.integer(length(unique(unlist(ids[has]))) + sum(!has)))
    }
    if (is.null(partial)) partial <- c(column, sum(!(has | failed[rows])))
  }
  if (unidentified_failures) return(as.integer(sum(rows)))
  if (!is.null(partial)) {
    warning(sprintf(
      "%s of %d rows have no `%s`, so calls cannot be counted; counting result rows instead.",
      partial[[2]], sum(rows), partial[[1]]
    ), call. = FALSE)
  }
  NULL
}

# An omitted count adds zero. An explicit NA marks an unknown count.
count_field <- function(x, name) {
  if (!length(x)) return(0L)
  if (length(x) == 1L && is.na(x) && !is.nan(x)) {
    warning(sprintf("`%s` is NA; the count is recorded as unknown.", name),
            call. = FALSE)
    return(NA_integer_)
  }
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) ||
      x < 0 || x != round(x) || x > .Machine$integer.max) {
    stop(sprintf("`%s` must be one nonnegative whole number.", name),
         call. = FALSE)
  }
  as.integer(x)
}
