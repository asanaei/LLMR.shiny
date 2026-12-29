`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

pkg_available <- function(package) {
  requireNamespace(package, quietly = TRUE)
}

github_remote_for <- function(package) {
  remotes <- c(
    LLMRcontent = "asanaei/LLMRcontent",
    LLMRpanel = "asanaei/LLMRpanel",
    FocusGroup = "asanaei/FocusGroup"
  )
  if (package %in% names(remotes)) remotes[[package]] else NULL
}

#' Show how to install a missing package
#'
#' @param package The name of the missing package.
#' @param title The name to show in the card heading.
#' @return A [bslib::card()] with an installation command.
#' @export
install_guidance_ui <- function(package, title = package) {
  remote <- github_remote_for(package)
  command <- if (is.null(remote)) {
    paste0('install.packages("', package, '")')
  } else {
    paste0('remotes::install_github("', remote, '")')
  }
  bslib::card(
    class = "border-warning",
    bslib::card_header(paste("Install", title)),
    bslib::card_body(
      shiny::tags$p(
        paste0("Run the command below in R to install ", package, " for this workflow.")
      ),
      shiny::tags$pre(command)
    )
  )
}

#' Find the category of an error
#'
#' The function checks the error class first. For example,
#' `llmr_api_rate_limit_error` gives `"rate_limit"`. If the class has no
#' category, the function checks the `category` field and then the
#' attribute of the same name.
#'
#' @param e A condition, such as the `error` from [safe_llmr_call()].
#' @return The category as a string, or `NA` if the condition has none.
#' @export
condition_category <- function(e) {
  hit <- grep("^llmr_api_(.+)_error$", class(e), value = TRUE)
  if (length(hit) > 0) {
    return(sub("^llmr_api_(.+)_error$", "\\1", hit[[1]]))
  }
  e$category %||% attr(e, "category", exact = TRUE) %||% NA_character_
}

is_auth_error <- function(e) {
  inherits(e, "llmr_api_auth_error") || identical(condition_category(e), "auth")
}

# Authentication errors can include provider text that echoes a credential.
llmr_error_banner <- function(e, provider = NULL) {
  if (is_auth_error(e)) {
    provider <- provider %||% e[["provider"]]
    if (anyNA(provider)) provider <- NULL
    ks <- key_state(provider)
    if (!ks$found) return(live_run_blocker_ui(ks))
    return(bslib::card(
      class = "border-warning",
      bslib::card_header("API key rejected"),
      bslib::card_body(shiny::tags$p(paste0(
        ks$display, " rejected the API key in ", ks$env_var,
        ". Check that the key is valid and has access to the selected model."
      )))
    ))
  }

  bslib::card(
    class = "border-warning",
    bslib::card_header("Run stopped"),
    bslib::card_body(
      shiny::tags$p("The run ended before producing a result."),
      shiny::tags$pre(conditionMessage(e))
    )
  )
}

#' Run an expression and show errors in a banner
#'
#' The banner distinguishes a missing API key from one the provider rejected.
#' It omits the provider's authentication error text. Other errors show
#' their message. Use `ui` to show the banner. The `error` field keeps
#' the original condition, which may contain private details.
#'
#' A call can return a table with failed rows. Check its `success` column
#' even when `ok` is `TRUE`.
#'
#' @param expr An expression to evaluate.
#' @param provider The provider ID to use for an authentication error.
#'   The default uses the provider in the error, or Groq if none is given.
#' @return A list. On success, `ok` is `TRUE` and `value` holds the result.
#'   Both `error` and `ui` are `NULL`. On failure, `ok` is `FALSE` and
#'   `value` is `NULL`. The `error` field holds the condition and `ui`
#'   holds the banner.
#' @examples
#' answers <- data.frame(body = "More buses")
#' attempt <- safe_llmr_call(map_columns(answers, "answer"))
#' if (!attempt$ok) attempt$ui
#' @export
safe_llmr_call <- function(expr, provider = NULL) {
  tryCatch(
    list(ok = TRUE, value = eval.parent(substitute(expr)), error = NULL, ui = NULL),
    error = function(e) {
      list(ok = FALSE, value = NULL, error = e, ui = llmr_error_banner(e, provider))
    }
  )
}
