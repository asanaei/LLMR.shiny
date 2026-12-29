test_that("A model override changes only the selected provider", {
  withr::local_options(LLMR.shiny.default_models = NULL)
  reg <- provider_registry()
  expect_true(all(nzchar(reg$default_model, keepNA = TRUE)))
  expect_identical(provider_choices(), setNames(reg$provider, reg$display))
  withr::local_options(LLMR.shiny.default_models = c(groq = "test-model"))
  expect_identical(provider_default_model("groq"), "test-model")
  expect_identical(provider_default_model("openai"),
                   reg$default_model[reg$provider == "openai"])
  expect_identical(provider_default_model("other"), "")
  expect_identical(provider_display_name("other"), "other")
})

test_that("Each provider has an LLMR call method and follows its key lookup order", {
  skip_if_not_installed("LLMR")
  for (id in provider_registry()$provider) {
    config <- build_llm_config(id, provider_default_model(id))
    method <- utils::getS3method("call_llm", id, optional = TRUE,
                                envir = asNamespace("LLMR"))
    expect_true(is.function(method), info = id)
    expect_identical(provider_env_vars(id), config$api_key$ref)
  }
})

test_that("Live runs pass through explicit settings and omit blank ones", {
  skip_if_not_installed("LLMR")
  skip_if_not_installed("testthat", "3.2.0")
  local_mocked_bindings(
    call_llm_par = function(experiments, ...) experiments,
    .package = "LLMR"
  )
  requests <- data.frame(row = 1:2)
  requests$config <- list(
    build_llm_config("groq", "test-model", temperature = NA,
                     max_tokens = "", reasoning_effort = ""),
    build_llm_config("groq", "test-model", temperature = 0,
                     max_tokens = 300, reasoning_effort = "xhigh")
  )
  requests$messages <- list(c(user = "first"), c(user = "second"))
  run <- build_runner("live")
  expect_error(run(requests["messages"]))
  sent <- run(requests)
  expect_identical(sent$config[[1]]$model_params, list())
  expect_identical(sent$config[[2]]$model_params,
                   list(temperature = 0, max_tokens = 300, reasoning_effort = "xhigh"))
  expect_identical(sent$messages, requests$messages)
})

test_that("An in-process run restores the worker settings even on failure", {
  skip_if_not_installed("LLMR")
  skip_if_not_installed("future")
  skip_if_not_installed("testthat", "3.2.0")
  failure <- simpleError("Run failed")
  local_mocked_bindings(call_llm_par = function(...) stop(failure), .package = "LLMR")
  requests <- data.frame(row = 1)
  requests$config <- list(build_llm_config("groq", "test-model"))
  requests$messages <- list(c(user = "first"))
  original <- future::plan("list")
  run <- build_runner("live", in_process = TRUE)
  expect_identical(tryCatch(run(requests), error = identity), failure)
  expect_identical(future::plan("list"), original)
})

test_that("Demo replies stay in input order and carry a visible notice", {
  expect_error(build_runner("liv"))
  run <- build_runner("demo", responder = toupper)
  out <- run(data.frame(text = c("bus", NA, "park")))
  expect_identical(out$response_text, c("BUS", "", "PARK"))
  expect_true(all(out$success))
  expect_s3_class(out, "llmrshiny_demo_result")
  expect_identical(out$demo_notice, rep(demo_notice(), 3))
  expect_match(capture.output(print(out))[1], demo_notice(), fixed = TRUE)
  expect_match(as.character(demo_banner_ui()), demo_notice(), fixed = TRUE)
  expect_true(is_demo_result(data.frame(run_mode = out$run_mode)))
  expect_false(is_demo_result(data.frame(run_mode = "live")))
  expect_equal(nrow(demo_runner()(data.frame(text = character()))), 0)
})

test_that("A failed run returns its error and a banner without a result", {
  expect_identical(safe_llmr_call(42)$value, 42)
  failed <- safe_llmr_call(stop("Empty selection"))
  expect_false(failed$ok)
  expect_null(failed$value)
  expect_identical(condition_category(failed$error), NA_character_)
  expect_match(as.character(failed$ui), "Empty selection")
})

test_that("Key status and authentication banners keep private text out of the app", {
  withr::local_envvar(LLMRSHINYTEST_API_KEY = NA, LLMRSHINYTEST_KEY = NA)
  missing <- key_state("llmrshinytest")
  expect_false(missing$found)
  expect_match(as.character(live_run_blocker_ui(missing)), "LLMRSHINYTEST_API_KEY")
  error <- structure(simpleError("private detail"),
                     class = c("llmr_api_auth_error", "error", "condition"))
  expect_identical(condition_category(error), "auth")
  blocked <- safe_llmr_call(stop(error), provider = "llmrshinytest")
  expect_match(as.character(blocked$ui), "LLMRSHINYTEST_API_KEY")
  expect_no_match(as.character(blocked$ui), "private detail")

  withr::local_envvar(LLMRSHINYTEST_KEY = "private marker")
  found <- key_state("llmrshinytest")
  expect_identical(found$env_var, "LLMRSHINYTEST_KEY")
  expect_no_match(unlist(found), "private marker")
  expect_no_match(as.character(key_state_tile(found)), "private marker")
  rejected <- safe_llmr_call(stop(error), provider = "llmrshinytest")
  expect_match(as.character(rejected$ui), "rejected")
  expect_no_match(as.character(rejected$ui), "private")
})

test_that("The run log contains only records appended during the call", {
  skip_if_not_installed("LLMR")
  skip_if_not_installed("testthat", "3.2.0")
  path <- tempfile()
  log <- tempfile()
  previous <- LLMR::llm_log_enable(path, include_messages = FALSE)
  on.exit(LLMR::llm_log_enable(previous))
  writeLines("earlier", path)
  local_mocked_bindings(call_llm_par = function(...) {
    cat("this run\n", file = LLMR::llm_log_active()$path, append = TRUE)
  }, .package = "LLMR")
  run <- build_runner("live", log = log)
  run(data.frame(config = I(list(build_llm_config("groq", "example"))), messages = I(list("Hi"))))
  expect_identical(readLines(log), "this run")
  expect_identical(readLines(path), c("earlier", "this run"))
})
