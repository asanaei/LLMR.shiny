test_that("Sidebars start in demo mode and keep their settings and usage separate", {
  ui <- bslib::layout_sidebar(sidebar = shell_sidebar("panel"))
  expect_match(as.character(ui), 'name="panel-run_mode"[^>]*value="demo"[^>]*checked')
  withr::local_envvar(SIDEBARTEST_API_KEY = NA, SIDEBARTEST_KEY = NA)
  shiny::testServer(function(input, output, session) {
    main <- shell_context(input, output, session)
    panel <- shell_context(input, output, session, id = "panel")
  }, {
    session$setInputs(provider = "sidebartest", run_mode = "live",
                      `panel-provider` = "sidebartest", `panel-run_mode` = "demo",
                      `panel-model` = "custom", `panel-reasoning_effort` = "none")
    expect_false(main$can_run())
    expect_true(panel$can_run())
    expect_identical(panel$model(), "custom")
    expect_identical(panel$reasoning_effort(), "none")
    panel$set_plan(8L, "Survey")
    session$flushReact()
    expect_match(output[["panel-usage_tile"]]$html, "Survey")
    expect_no_match(output$usage_tile$html, "Survey")
  })
})

test_that("The persona selector reports its row limit and returns original row numbers", {
  skip_if_not_installed("DT")
  expect_match(as.character(persona_selector_ui("people")), "people-table")
  people <- data.frame(respondent = 1001:1501)
  shiny::testServer(persona_selector_server, args = list(id = "people", data = people), {
    session$setInputs(table_rows_selected = NULL)
    expect_identical(session$returned(), integer())
    expect_match(output$selection_count, "500.*501")
    session$setInputs(table_rows_selected = c(3, 499))
    expect_identical(session$returned(), c(3L, 499L))
  })
})

test_that("Experiment reports include the task and propagate missing data errors", {
  skip_if_not_installed("LLMR")
  x <- data.frame(model = "study-model", success = TRUE, finish_reason = "stop")
  class(x) <- c("llmr_experiment", "data.frame")
  expect_match(report_text(x, task = "to code survey answers"), "code survey answers")
  x$finish_reason <- NULL
  expect_error(report_text(x))
})

test_that("Results without methods show printed values and recorded request details", {
  x <- data.frame(item = "transit")
  expect_match(report_text(x), "transit")
  expect_null(diagnostics_table(x))
  changes <- data.frame(param = c("seed", "max_tokens"), action = c("dropped", "renamed"))
  x$response <- list(list(model_version = "served", adjustments = changes, reused = TRUE))
  expect_identical(diagnostics_table(x), data.frame(
    served_model = "served", not_sent = "seed", reused_calls = 1L
  ))
  partial <- rbind(x, x)
  partial$response[[2]] <- list()
  expect_identical(diagnostics_table(partial)$reused_calls, "at least 1")
})

test_that("Studio pages support keyboard help and scrollable reports", {
  expect_s3_class(llmr_theme("panel"), "bs_theme")
  expect_error(llmr_theme("panel", primary = "red"))
  tip <- as.character(help_tip("Choose a respondent"))
  expect_match(tip, 'aria-label="Choose a respondent"')
  expect_match(tip, 'tabindex="0"')
  report <- as.character(text_block_output("summary", "20rem"))
  expect_match(report, 'id="summary"')
  expect_match(report, "20rem")
})

test_that("Installation guidance gives an R command for the missing package", {
  expect_match(as.character(install_guidance_ui("LLMR")), 'install.packages("LLMR")',
               fixed = TRUE)
})

test_that("Settings that survive a partial drop or a later edit count as sent", {
  changes <- data.frame(param = c("tools", "temperature", "temperature", "seed", "top_p"),
                        action = c("dropped", "dropped", "added", "dropped", "dropped"),
                        sent = c("<list of 1>", NA, "0.3", NA, NA))
  attr(changes, "settings") <- list(top_p = 1)
  expect_identical(diagnostics_table(list(response = list(list(adjustments = changes))))$not_sent,
                   "seed")
})
