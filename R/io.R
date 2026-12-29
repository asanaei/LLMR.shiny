#' Read a CSV uploaded in Shiny
#'
#' [utils::read.csv()] infers column types by default. In a column of
#' digits, the IDs `001` and `01` both become 1. Use
#' `col_classes = "character"` and `na_strings = character(0)` to keep
#' leading zeros and literal `"NA"` answers. You can convert individual
#' columns with [utils::type.convert()] after reading the file.
#'
#' @param file The value of [shiny::fileInput()] for one file.
#'   Its `datapath` field gives the path to the uploaded file.
#' @param col_classes Column types for the `colClasses` argument of
#'   [utils::read.csv()]. The default, `NA`, lets R choose each type.
#' @param na_strings Strings that R should read as missing. The default
#'   treats `"NA"` as missing.
#' @return A data frame with the CSV column names.
#' @examples
#' path <- tempfile(fileext = ".csv")
#' writeLines(c("id,answer", "001,NA", "01,More buses"), path)
#' upload <- list(datapath = path)
#' answers <- read_csv_upload(upload, col_classes = "character",
#'                            na_strings = character(0))
#' map_columns(answers, "answer")
#' unlink(path)
#' @export
read_csv_upload <- function(file, col_classes = NA, na_strings = "NA") {
  if (is.null(file) || is.null(file$datapath)) {
    stop("No CSV file was provided.", call. = FALSE)
  }
  utils::read.csv(file$datapath, stringsAsFactors = FALSE, check.names = FALSE,
                  colClasses = col_classes, na.strings = na_strings)
}

#' Read a CSV from a path
#'
#' @param path The path to a CSV file.
#' @inheritParams read_csv_upload
#' @return A data frame with the CSV column names.
#' @seealso [read_csv_upload()] for how to keep IDs with leading zeros.
#' @export
read_csv_path <- function(path, col_classes = NA, na_strings = "NA") {
  utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                  colClasses = col_classes, na.strings = na_strings)
}

#' List column names for a Shiny menu
#'
#' @param data A data frame.
#' @return A character vector of column names.
#' @export
column_names_for_mapping <- function(data) {
  names(as.data.frame(data))
}

#' Suggest a column for text, labels or IDs
#'
#' The function ignores case, spaces, and punctuation. It tries the names
#' for each role in the order below. If none match, it returns the first
#' available column.
#'
#' * Text uses `text`, `body`, `content`, `response`, `message`, or `utterance`.
#' * Labels use `label`, `labels`, `code`, `category`, or `class`.
#' * IDs use `id`, `doc_id`, or `unit_id`.
#'
#' @param cols A character vector of column names.
#' @param kind The role to look for. Choose `"text"`, `"label"`, or `"id"`.
#' @param exclude Column names that are already assigned to another role.
#' @return One column name, or `NULL` when no column remains.
#' @export
#' @examples
#' cols <- c("Unit ID", "Body", "rating")
#' guess_column(cols, "id")
#' guess_column(cols, "label", exclude = c("Unit ID", "Body"))
guess_column <- function(cols, kind = c("text", "label", "id"),
                         exclude = character()) {
  kind <- match.arg(kind)
  cols <- as.character(cols)
  remaining <- cols[!is.na(cols) & !cols %in% as.character(exclude)]
  if (!length(remaining)) {
    return(NULL)
  }

  variants <- list(
    text = c("text", "body", "content", "response", "message", "utterance"),
    label = c("label", "labels", "code", "category", "class"),
    id = c("id", "doc_id", "unit_id")
  )
  normalize <- function(x) {
    gsub("[^[:alnum:]]", "", tolower(trimws(x)))
  }
  matched <- match(normalize(variants[[kind]]), normalize(remaining), nomatch = 0L)
  matched <- matched[matched > 0L]
  if (length(matched)) {
    return(remaining[[matched[[1L]]]])
  }

  remaining[[1L]]
}

#' Check the columns selected for text and labels
#'
#' Each column must have a unique name. A name cannot be missing, empty
#' or all spaces.
#'
#' @param data A data frame.
#' @param text_col The name of the column that holds the text.
#' @param label_col The name of the label column. Use `NULL` or `""` to omit it.
#' @return `TRUE` if the names are valid. The function stops with an
#'   error if a name is invalid or a selected column is missing.
#' @export
validate_column_mapping <- function(data, text_col, label_col = NULL) {
  cols <- column_names_for_mapping(data)
  bad <- is.na(cols) | !nzchar(trimws(cols))
  if (any(bad)) {
    stop(sprintf("Column(s) %s have no name; name every column before mapping.",
                 paste(which(bad), collapse = ", ")), call. = FALSE)
  }
  dup <- unique(cols[duplicated(cols)])
  if (length(dup)) {
    stop(sprintf("The data have duplicate column names (%s); rename them before mapping.",
                 paste(dup, collapse = ", ")), call. = FALSE)
  }
  # Shiny can supply NULL or a zero-length value before a column is selected.
  if (is.null(text_col) || length(text_col) != 1L || is.na(text_col) ||
      !nzchar(text_col)) {
    stop("No text column is selected.", call. = FALSE)
  }
  if (!text_col %in% cols) {
    stop("The selected text column is not in the data.", call. = FALSE)
  }
  if (!is.null(label_col)) {
    if (length(label_col) != 1L || is.na(label_col)) {
      stop("Select one label column, or none.", call. = FALSE)
    }
    if (nzchar(label_col) && !label_col %in% cols) {
      stop("The selected label column is not in the data.", call. = FALSE)
    }
  }
  TRUE
}

#' Copy the selected columns into `text` and `labels`
#'
#' [validate_column_mapping()] checks the column names before copying.
#'
#' @inheritParams validate_column_mapping
#' @param keep_original Keep the input columns. If another column already
#'   has the target name, the function adds `.original` to that column's
#'   name and a number if needed. Set this to `FALSE` to keep only the
#'   mapped columns.
#' @return A data frame in input row order. The `text` column and the
#'   optional `labels` column are character vectors.
#' @export
map_columns <- function(data, text_col, label_col = NULL, keep_original = TRUE) {
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  validate_column_mapping(data, text_col, label_col)

  want_labels <- !is.null(label_col) && nzchar(label_col)
  out <- if (keep_original) data else data.frame(row.names = seq_len(nrow(data)))
  if (keep_original) {
    sources <- c(text = text_col, if (want_labels) c(labels = label_col))
    for (target in names(sources)) {
      if (target %in% names(out) && !identical(sources[[target]], target)) {
        names(out)[names(out) == target] <-
          make.unique(c(names(out), paste0(target, ".original")))[ncol(out) + 1L]
      }
    }
  }
  out$text <- as.character(data[[text_col]])
  if (want_labels) {
    out$labels <- as.character(data[[label_col]])
  }
  out
}

#' Prepare a result for display as a table
#'
#' The function takes the first rows of a data frame or matrix. For a list,
#' choose a component by name. For other objects, the `output` column holds
#' the text from [utils::str()].
#'
#' @param x Any object.
#' @param max_rows How many rows to show. The default is 500.
#' @param component The name of the list component to display.
#' @param digits How many significant digits to keep in numeric columns
#'   with fractions among the displayed rows. The default is 3. The
#'   function leaves whole-number columns and columns with a class alone.
#'   It also skips names it recognizes as IDs, such as `item_id` and
#'   `personID`. Store other identifiers as text to protect their digits.
#' @return A data frame.
#' @export
#' @examples
#' x <- data.frame(
#'   item_id = c(1000001, 1000002),
#'   share = c(0.123456, 0.987654),
#'   count = c(3L, 7L)
#' )
#' as_display_table(x)
as_display_table <- function(x, max_rows = 500L, component = NULL, digits = 3L) {
  if (length(digits) != 1L || !is.numeric(digits) || is.na(digits) ||
      !is.finite(digits) || digits < 1 || digits != as.integer(digits)) {
    stop("`digits` must be one positive whole number.", call. = FALSE)
  }

  prepare <- function(value) {
    out <- utils::head(as.data.frame(value), max_rows)
    column_names <- names(out)
    is_id <- grepl(
      "(^ids?$|(^|[._])(ids?|uuids?|guids?)$|identifier)",
      column_names,
      ignore.case = TRUE
    ) | grepl("(Id|ID|Uuid|UUID|Guid|GUID)s?$", column_names)
    # Counts can be stored as doubles. A fractional value marks a column
    # eligible for rounding.
    roundable <- vapply(
      out,
      function(column) {
        is.double(column) && is.null(attr(column, "class")) &&
          any(is.finite(column) & column != round(column))
      },
      logical(1)
    ) & !is_id
    out[roundable] <- lapply(out[roundable], signif, digits = as.integer(digits))
    out
  }

  if (is.data.frame(x)) return(prepare(x))
  if (is.matrix(x)) return(prepare(x))
  if (is.list(x)) {
    if (length(component) != 1L || !is.character(component) ||
        !component %in% names(x)) {
      stop("`component` must name one component of a list result.", call. = FALSE)
    }
    return(as_display_table(
      x[[component]],
      max_rows = max_rows,
      digits = digits
    ))
  }
  data.frame(
    output = paste(utils::capture.output(utils::str(x, max.level = 2)), collapse = "\n"),
    stringsAsFactors = FALSE
  )
}
