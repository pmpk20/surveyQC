# Local word-counting rules: inline tags do not
# split words; blocks do, piped text counts once, and symbol-only tokens do not.
qc_count_html_words <- function(text) {
  if (!length(text)) return(integer())
  text <- as.character(text); text[is.na(text)] <- ""
  text <- gsub("(?is)<(style|script)[^>]*>.*?</\\1>", " ", text, perl = TRUE)
  text <- gsub("\\$\\{[^}]*\\}", " PIPEDTEXT ", text, perl = TRUE)
  text <- gsub("(?i)<br\\s*/?>|</?(p|div|li|ul|ol|tr|td|th|table|h[1-6])(\\s[^>]*)?>", " ", text, perl = TRUE)
  text <- gsub("<[^>]*>", "", text)
  text <- gsub("&nbsp;|&#160;|&#xa0;", " ", text, ignore.case = TRUE)
  entities <- c("&amp;"="&", "&lt;"="<", "&gt;"=">", "&quot;"='"', "&apos;"="'", "&rsquo;"="'", "&lsquo;"="'", "&ldquo;"='"', "&rdquo;"='"')
  for (entity in names(entities)) text <- gsub(entity, entities[[entity]], text, fixed = TRUE)
  for (i in which(grepl("&#", text, fixed = TRUE))) {
    entities <- unique(regmatches(text[i], gregexpr("&#([0-9]+|[xX][0-9a-fA-F]+);", text[i], perl=TRUE))[[1]])
    for (entity in entities) {
      code <- substring(entity, 3, nchar(entity)-1)
      code <- if (grepl("^[xX]",code)) strtoi(substring(code,2),16L) else suppressWarnings(as.integer(code))
      replacement <- if (!is.na(code) && code > 0 && code <= 1114111 && !(code >= 55296 && code <= 57343)) intToUtf8(code) else " "
      text[i] <- gsub(entity, replacement, text[i], fixed=TRUE)
    }
  }
  text <- gsub("&[a-zA-Z]+;", " ", text)
  text <- gsub(intToUtf8(160), " ", text, fixed=TRUE)
  vapply(strsplit(trimws(text), "\\s+", perl=TRUE), function(tokens) as.integer(sum(grepl("[\\p{L}\\p{N}]",tokens,perl=TRUE))), 0L)
}

qc_qsf_labels <- function(items) {
  if (!length(items)) return(character())
  vapply(items, function(item) {
    if (!is.list(item)) return(paste(as.character(item),collapse=" "))
    for (field in c("Display","ChoiceText","Text")) if (!is.null(item[[field]])) return(paste(as.character(item[[field]]),collapse=" "))
    ""
  }, "")
}

qc_qsf_page_words <- function(qsf, page_times, responses) {
  if (!requireNamespace("surveyBurden", quietly=TRUE)) stop("Install surveyBurden to use QSF inputs.")
  if (!inherits(qsf,"qsf_raw")) {
    if (!is.character(qsf) || length(qsf)!=1L || !file.exists(qsf)) stop("qsf must be a local QSF path or a qsf_raw object; surveyQC is offline only.")
    qsf <- surveyBurden::read_qsf(qsf)
  }
  catalogue <- surveyBurden::parse_qsf(qsf)
  elements <- Filter(function(el) identical(el$Element,"SQ"),qsf$SurveyElements)
  questions <- lapply(elements, `[[`, "Payload")
  names(questions) <- vapply(questions,function(p) p$QuestionID,"")
  words <- lapply(seq_len(nrow(catalogue)),function(i) {
    id <- catalogue$question_id[i]; p <- questions[[id]]
    if (is.null(p)) return(list(total=NA_real_, stem=NA_real_, options=numeric(), column=character(), recodes=character(), labels=character()))
    stem <- sum(qc_count_html_words(p$QuestionText))
    choice_labels <- qc_qsf_labels(p$Choices)
    answer_labels <- qc_qsf_labels(p$Answers)
    choice_words <- qc_count_html_words(choice_labels)
    total <- if (p$QuestionType %in% c("Timing","Meta")) 0 else stem + sum(choice_words) + sum(qc_count_html_words(answer_labels))
    # Use the selected option for long single-choice lists, median if unavailable.
    long <- identical(catalogue$std_type[i],"single_choice") && length(choice_words)>=8
    names(choice_words) <- names(p$Choices)
    list(total=total,stem=stem,options=if(long) choice_words else numeric(),
      column=intersect(c(p$DataExportTag,id),names(responses)),
      recodes=if(is.null(p$RecodeValues)) character() else unlist(p$RecodeValues),
      labels=choice_labels)
  })
  names(words) <- catalogue$question_id
  # Vectorised: expand page keys into (page row, question id) pairs once.
  n_rows <- nrow(page_times)
  pages <- as.character(page_times$page)
  ids <- strsplit(ifelse(is.na(pages), "", pages), "+", fixed = TRUE)
  len <- lengths(ids)
  pair_row <- rep(seq_len(n_rows), len)
  pair_id <- unlist(ids, use.names = FALSE)
  value <- rep(NA_real_, length(pair_id))
  known <- pair_id %in% names(words)
  totals <- vapply(words, function(q) as.numeric(q$total), 0)
  has_options <- vapply(words, function(q) length(q$options) > 0, FALSE)
  plain <- known & !has_options[match(pair_id, names(words))]
  value[plain] <- totals[pair_id[plain]]
  resp_row <- match(page_times$respondent_id, responses$respondent_id)[pair_row]
  for (id in intersect(unique(pair_id[known]), names(words)[has_options])) {
    q <- words[[id]]; at <- which(pair_id == id)
    option <- rep(NA_integer_, length(at))
    if (length(q$column)) {
      response <- as.character(responses[[q$column[1]]][resp_row[at]])
      ok <- !is.na(resp_row[at]) & !is.na(response) & nzchar(response)
      # RecodeValues maps choice IDs to export codes; prefer it over IDs.
      if (length(q$recodes)) option[ok] <- match(names(q$recodes)[match(response[ok], as.character(q$recodes))], names(q$options))
      else option[ok] <- match(response[ok], names(q$options))
      retry <- ok & is.na(option)
      option[retry] <- match(response[retry], q$labels)
    }
    value[at] <- q$stem + ifelse(is.na(option), stats::median(q$options), unname(q$options)[option])
  }
  out <- rep(NA_real_, n_rows)
  if (length(pair_id)) {
    sums <- rowsum(value, pair_row, reorder = TRUE)
    out[as.integer(rownames(sums))] <- sums[, 1]
  }
  out[len == 0L] <- NA_real_
  out
}
