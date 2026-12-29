test_that("Shared requests count once when the first packed row carries usage", {
  d <- data.frame(request_id = c("a", "a", "b"), rowpack_id = c(1, 1, 2),
                  rowpack_row = c(1, 2, 1), sent_tokens = c(10, NA, 20),
                  rec_tokens = c(2, NA, 3), total_tokens = c(15, NA, NA))
  counts <- extract_token_counts(list(summary = data.frame(total_tokens = 35), runs = d))
  # The first request reports 15 tokens. The second gives only its two parts.
  expect_identical(counts, list(calls = 2L, sent = 30, received = 5, total = 38,
                                unknown = 0L, sent_unknown = 0L, received_unknown = 0L))
  expect_identical(extract_token_counts(d[2, ])$unknown, 1L)
})

test_that("Failed calls count even without an ID and retain any reported usage", {
  d <- data.frame(response_id = c("a", NA, NA), success = c(TRUE, FALSE, FALSE),
                  sent_tokens = c(10, 5, NA), rec_tokens = c(2, NA, NA))
  counts <- extract_token_counts(d)
  expect_identical(counts$calls, 3L)
  expect_identical(counts$sent, 15)
  expect_identical(counts$unknown, 2L)
  expect_identical(extract_token_counts(d[3, ])$total, NA_real_)

  d$success[2] <- TRUE
  expect_warning(rows <- extract_token_counts(d))
  expect_null(rows$calls)
  expect_identical(rows$result_rows, 3L)
})

test_that("Demo rows add neither live calls nor tokens to a mixed result", {
  demo <- annotate_demo_result(data.frame(response_id = "a", total_tokens = 50))
  live <- data.frame(response_id = "b", total_tokens = 20, run_mode = "live",
                     demo_notice = NA_character_)
  counts <- extract_token_counts(rbind(demo, live))
  expect_identical(counts$calls, 1L)
  expect_identical(counts$result_rows, 1L)
  expect_identical(counts$total, 20)
})

test_that("Invalid token counts and missing call counts stay unknown", {
  expect_warning(counts <- extract_token_counts(data.frame(sent_tokens = c(-1, 1.5))))
  expect_identical(counts$sent, NA_real_)
  expect_identical(counts$sent_unknown, 2L)
  expect_warning(missing <- extract_token_counts(NULL, fallback_calls = NA))
  expect_identical(missing$calls, NA_integer_)
  expect_error(usage_add(NULL, list(calls = -1)))
})

test_that("Session totals keep known zeros and flag partial counts after a run", {
  state <- usage_set_plan(usage_empty(), 2, "Survey")
  expect_identical(state$planned_calls, 2L)
  d <- data.frame(response_id = c("a", "b"), sent_tokens = 0, rec_tokens = c(5, NA))
  state <- usage_add(state, extract_token_counts(d))
  expect_identical(state$planned_calls, 0L)
  expect_identical(state$calls, 2L)
  expect_match(as.character(usage_tile(state)), "Sent 0 / Received at least 5")
  expect_match(as.character(usage_tile(usage_add(NULL, list(calls = 1)))), "usage unknown")
})

test_that("Saved usage records accept token totals above the integer limit", {
  saved <- list(calls = 1L, sent = 10L, received = 2L, total = 12L)
  state <- usage_add(saved, list(calls = 2, sent = 3e9, received = 5))
  expect_identical(state$total, 3000000017)
  expect_identical(state$calls, 3L)
  expect_identical(state$unknown, 0L)
})

test_that("Log reads and local rejections leave only sent requests in usage", {
  rows <- data.frame(request_id = 1:3, error_code = c(NA, NA, "llmr_not_sent"),
                     sent_tokens = c(2, 7, NA), rec_tokens = c(1, 5, NA))
  rows$response <- list(list(), list(reused = TRUE), NULL)
  counts <- extract_token_counts(rows)
  expect_equal(c(counts$calls, counts$result_rows, counts$total, counts$unknown), c(1, 2, 3, 0))
})
