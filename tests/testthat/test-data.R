test_that("CSV readers can keep leading zeros and literal NA answers", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Unit ID,Body", "001,NA", "01,yes"), path)
  inferred <- read_csv_path(path)
  expect_identical(inferred[["Unit ID"]], c(1L, 1L))
  expect_true(is.na(inferred$Body[1]))

  upload <- read_csv_upload(list(datapath = path), col_classes = "character",
                            na_strings = character(0))
  expect_identical(upload[["Unit ID"]], c("001", "01"))
  expect_identical(upload$Body, c("NA", "yes"))
  expect_identical(read_csv_path(path, "character", character(0)), upload)
  expect_error(read_csv_upload(NULL))
})

test_that("Column guesses skip assigned names and fall back to the first available column", {
  cols <- column_names_for_mapping(data.frame(year = 1, BODY = 2, Unit.ID = 3, Category = 4))
  expect_identical(guess_column(cols, "text"), "BODY")
  expect_identical(guess_column(cols, "id"), "Unit.ID")
  expect_identical(guess_column(cols, "label"), "Category")
  expect_identical(guess_column(cols, "text", exclude = "BODY"), "year")
  expect_null(guess_column(cols, "text", exclude = cols))
})

test_that("Mapping keeps labels with their text and renames conflicting columns", {
  d <- data.frame(body = c("bus", "park"), code = c(2, 1),
                  text = c("a", "b"), labels = c("x", "y"))
  mapped <- map_columns(d, "body", "code")
  expect_identical(mapped$text.original, d$text)
  expect_identical(mapped$labels.original, d$labels)
  expected <- data.frame(text = d$body, labels = c("2", "1"))
  expect_identical(mapped[c("text", "labels")], expected)
  expect_identical(map_columns(d, "body", "code", keep_original = FALSE), expected)
})

test_that("Mapping rejects missing selections and ambiguous headings", {
  d <- data.frame(body = "bus", code = 2)
  expect_true(validate_column_mapping(d, "body", ""))
  expect_error(validate_column_mapping(d, NULL))
  expect_error(validate_column_mapping(d, "body", "absent"))
  names(d) <- c("body", "body")
  expect_error(map_columns(d, "body"))
  names(d)[2] <- ""
  expect_error(map_columns(d, "body"))
})

test_that("Display tables round fractions while keeping identifiers and counts exact", {
  d <- data.frame(person_id = c(10001.25, 10001.26), votes = 123456, share = 0.12345)
  shown <- as_display_table(list(poll = d), component = "poll", max_rows = 1)
  expect_identical(shown, data.frame(person_id = 10001.25, votes = 123456, share = 0.123))
  expect_error(as_display_table(list(poll = d)))
  expect_error(as_display_table(d, digits = 0), "digits")
})
