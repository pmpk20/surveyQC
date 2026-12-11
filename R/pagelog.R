# Supported raw/processed Qualtrics Timing suffixes; separators can vary.
qc_timing_columns <- function(x)grep("page[ _\\.]submit$",x,value=TRUE,ignore.case=TRUE)

#' Read Qualtrics Timing page-submit columns
#' @param responses Response data frame.
#' @param columns Column map.
#' @param timing_columns Timing columns; defaults to case-insensitive page_submit, Page Submit or page.submit suffixes.
#' @return Long tibble with respondent_id, page and seconds.
#' @examples
#' d <- data.frame(ResponseId = c("case1", "case2"),
#'                 Q1_page_submit = c(12, 20))
#' qc_page_times_qualtrics(d)
#' @export
qc_page_times_qualtrics <- function(responses, columns = qc_columns_qualtrics(), timing_columns = qc_timing_columns(names(responses))) {
  d <- qc_standardise(responses, columns)
  timing_columns <- intersect(timing_columns, names(responses))
  if (!length(timing_columns)) return(tibble::tibble(respondent_id = d$respondent_id[0], page = character(), seconds = double()))
  tibble::as_tibble(do.call(rbind, lapply(timing_columns, function(col) data.frame(respondent_id = d$respondent_id, page = sub("[ _\\.]?page[ _\\.]submit$", "", col,ignore.case=TRUE), seconds = qc_numeric_input(responses[[col]], col, "Page timing")))))
}

#' Parse the PageLog embedded-data field
#' @param responses Response data frame.
#' @param columns Column map.
#' @param log_column Embedded-data column name.
#' @return Long tibble with page, seconds, sequence, question_ids, hidden_seconds, direction, clicks, changes, first_click_seconds, loop and question_count. Supports v1 and v2 logs.
#' @examples
#' d <- data.frame(ResponseId = "case1",
#'                 PageLog = "1:QID1:12:0:n:2:1:3|2:QID2:20:2:n:1:1:4")
#' qc_page_times_pagelog(d)
#' @export
qc_page_times_pagelog <- function(responses, columns = qc_columns_qualtrics(), log_column = "PageLog") {
  d <- qc_standardise(responses, columns)
  empty <- tibble::tibble(respondent_id = d$respondent_id[0], page = character(), seconds = double(), sequence = integer(), question_ids = character(), hidden_seconds = double(), direction = character(), clicks = integer(), changes = integer(), first_click_seconds = double(), loop = integer(), question_count = integer())
  if (!log_column %in% names(responses)) return(empty)
  logs <- as.character(responses[[log_column]])
  valid <- which(!is.na(logs) & nzchar(logs))
  if (!length(valid)) return(empty)
  entries <- strsplit(logs[valid], "|", fixed = TRUE)
  respondent_rows <- rep(valid, lengths(entries))
  entries <- unlist(entries, use.names = FALSE)
  keep <- nzchar(entries)
  entries <- entries[keep]
  respondent_rows <- respondent_rows[keep]
  if (!length(entries)) return(empty)
  # Split each entry once, then convert each complete output column once.
  # Padding retains v1 and missing optional fields; non-numeric values error.
  split_parts <- strsplit(paste0(entries, "::::::::"), ":", fixed = TRUE)
  parts <- vapply(split_parts, function(x) x[seq_len(8L)], character(8L))
  parts[parts == ""] <- NA_character_
  numeric_fields <- c("sequence", "question_ids", "seconds", "hidden_seconds", "direction", "clicks", "changes", "first_click_seconds")
  number <- function(j) qc_numeric_input(parts[j, ], paste0(log_column, " (", numeric_fields[j], ")"), "Page timing")
  question_ids <- parts[2L, ]
  page <- gsub("(^|\\+)\\d+_", "\\1", question_ids)
  loop <- rep(NA_integer_, length(entries))
  has_loop <- !is.na(question_ids) & grepl("^\\d+_", question_ids)
  loop[has_loop] <- as.integer(sub("^(\\d+)_.*", "\\1", question_ids[has_loop]))
  question_count <- lengths(strsplit(page, "+", fixed = TRUE))
  question_count[is.na(page)] <- 0L
  tibble::tibble(respondent_id = d$respondent_id[respondent_rows], page = page,
    seconds = number(3L), sequence = as.integer(number(1L)),
    question_ids = question_ids, hidden_seconds = number(4L), direction = parts[5L, ],
    clicks = as.integer(number(6L)), changes = as.integer(number(7L)),
    first_click_seconds = number(8L), loop = loop,
    question_count = as.integer(question_count))
}

#' Get the Qualtrics PageLog header snippet
#' @param clipboard Copy to clipboard when TRUE; requires clipr.
#' @return JavaScript header as a single character string.
#' @examples
#' nchar(qc_pagelog_js())
#' @export
qc_pagelog_js <- function(clipboard = FALSE) {
  path <- system.file("js", "pagelog_header.html", package = "surveyQC")
  if (!nzchar(path)) path <- file.path("inst", "js", "pagelog_header.html")
  snippet <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  if (clipboard) {
    if (!requireNamespace("clipr", quietly = TRUE)) stop("Install clipr to copy the PageLog snippet.", call. = FALSE)
    clipr::write_clip(snippet)
  }
  snippet
}
