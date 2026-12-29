#' Look up providers and their default models
#'
#' The sidebar suggests a model for each provider. Users can type another
#' model ID. Set the `LLMR.shiny.default_models` option to change the
#' suggestions for your R session.
#'
#' The defaults are `openai/gpt-oss-20b` for Groq, `gpt-6-luna` for OpenAI,
#' `claude-haiku-5-5` for Anthropic, `Qwen/Qwen3.5-9B` for Together,
#' `deepseek-flash` for DeepSeek, and `gemini-3.5-flash-lite` for Gemini.
#'
#' @param default_models A character vector of model IDs named by provider.
#'   Providers you leave out keep their built-in defaults.
#' @return A data frame with one row per provider. `provider` is the ID,
#'   `display` is the name shown in the sidebar and `default_model` is the
#'   suggested model ID.
#' @examples
#' provider_registry(c(groq = "openai/gpt-oss-120b"))
#' @export
provider_registry <- function(
    default_models = getOption("LLMR.shiny.default_models", character())) {
  providers <- c(
    "groq", "openai", "anthropic", "together", "deepseek", "gemini"
  )
  defaults <- c(
    "openai/gpt-oss-20b",
    "gpt-6-luna",
    "claude-haiku-5-5",
    "Qwen/Qwen3.5-9B",
    "deepseek-flash",
    "gemini-3.5-flash-lite"
  )
  overrides <- unname(default_models[providers])
  has_override <- !is.na(overrides)
  defaults[has_override] <- overrides[has_override]
  data.frame(
    provider = providers,
    display = c(
      "Groq", "OpenAI", "Anthropic", "Together", "DeepSeek", "Gemini"
    ),
    default_model = defaults,
    stringsAsFactors = FALSE
  )
}

#' List provider choices for a Shiny menu
#'
#' @return A character vector of provider IDs named by display name.
#' @export
provider_choices <- function() {
  reg <- provider_registry()
  stats::setNames(reg$provider, reg$display)
}

#' Look up a provider's default model
#'
#' @param provider A provider ID from [provider_registry()].
#' @return The default model ID, or `""` for an unknown provider.
#' @export
provider_default_model <- function(provider) {
  reg <- provider_registry()
  hit <- reg$default_model[match(provider, reg$provider)]
  if (length(hit) != 1L || is.na(hit)) "" else hit
}

#' Look up a provider's display name
#'
#' @param provider A provider ID.
#' @return The display name, or the ID for an unknown provider.
#' @export
provider_display_name <- function(provider) {
  reg <- provider_registry()
  hit <- reg$display[match(provider, reg$provider)]
  if (length(hit) != 1L || is.na(hit)) provider else hit
}

#' Find the environment variable names for a provider
#'
#' @param provider A provider ID.
#' @return A character vector of variable names in lookup order. For the
#'   providers in [provider_registry()], [LLMR::llm_config()] supplies the
#'   names. For other providers or installations without LLMR, the function
#'   uses `<P>_API_KEY` then `<P>_KEY`, where `<P>` is the provider ID in
#'   capital letters.
#' @export
provider_env_vars <- function(provider) {
  id <- tolower(provider)
  reg <- provider_registry()
  row <- match(id, reg$provider)
  if (length(row) == 1L && !is.na(row) && pkg_available("LLMR")) {
    vars <- LLMR::llm_config(id, reg$default_model[row])$api_key$ref
    if (!length(vars) || anyNA(vars) || any(!nzchar(vars))) {
      stop("LLMR did not supply key variable names for ", id, ".", call. = FALSE)
    }
    return(vars)
  }
  p <- toupper(provider)
  c(paste0(p, "_API_KEY"), paste0(p, "_KEY"))
}

#' Check whether a provider key is present
#'
#' The function checks the variables from [provider_env_vars()] in order
#' and returns the name of the first nonempty one. It never returns the
#' value or makes a request to the provider.
#'
#' @param provider A provider ID.
#' @return A list with the provider ID (`provider`), display name (`display`)
#'   and variable names (`env_vars`). `found` is `TRUE` if a key is present.
#'   `env_var` gives the variable name or `NA` if the key is missing.
#' @export
key_state <- function(provider) {
  provider <- provider %||% "groq"
  env_vars <- provider_env_vars(provider)
  values <- Sys.getenv(env_vars, unset = "")
  found_idx <- which(nzchar(values))[1]

  list(
    provider = provider,
    display = provider_display_name(provider),
    env_vars = env_vars,
    found = length(found_idx) == 1 && !is.na(found_idx),
    env_var = if (length(found_idx) == 1 && !is.na(found_idx)) env_vars[[found_idx]] else NA_character_
  )
}

#' Show whether a key is present
#'
#' @param state A [key_state()] list.
#' @return A `bslib` value box or warning card.
#' @export
key_state_tile <- function(state) {
  if (isTRUE(state$found)) {
    return(
      bslib::value_box(
        title = "API key",
        value = paste("Key found in", state$env_var),
        showcase = shiny::tags$span("Ready"),
        theme = "success"
      )
    )
  }

  bslib::card(
    class = "border-warning",
    bslib::card_header("API key not found"),
    bslib::card_body(
      shiny::tags$p(
        paste0(
          "Live run is disabled for ", state$display, ". ",
          "Add a line like the one below to ~/.Renviron using ",
          paste(state$env_vars, collapse = " or "),
          ", then restart R. See https://asanaei.github.io/LLMR/articles/setup.html for the guide."
        )
      ),
      shiny::tags$pre(paste0(state$env_vars[[1]], "=your_key_here"))
    )
  )
}

#' Explain why a missing key blocks a live run
#'
#' @param state A [key_state()] result with `found = FALSE`.
#' @return A warning card.
#' @export
live_run_blocker_ui <- function(state) {
  bslib::card(
    class = "border-warning",
    bslib::card_header("Live run disabled"),
    bslib::card_body(
      shiny::tags$p(
        paste0(
          "No API key was found for ", state$display, ". Set ",
          paste(state$env_vars, collapse = " or "),
          " in ~/.Renviron and restart R."
        )
      )
    )
  )
}
