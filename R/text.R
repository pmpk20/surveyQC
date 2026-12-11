qc_normalise_text <- function(x) {
  x <- tolower(trimws(ifelse(is.na(x), "", as.character(x))))
  trimws(gsub("[^[:alnum:]]+", " ", x))
}

qc_text_similarity <- function(text, eligible) {
  n <- length(text); result <- numeric(n)
  index <- which(eligible)
  if (length(index) < 2) return(result)
  tokens <- strsplit(text[index], " +")
  vocab <- unique(unlist(tokens, use.names = FALSE))
  if (!length(vocab)) return(result)
  counts <- matrix(0, length(index), length(vocab))
  for (i in seq_along(tokens)) counts[i, ] <- tabulate(match(tokens[[i]], vocab), nbins = length(vocab))
  idf <- log((1 + length(index)) / (1 + colSums(counts > 0))) + 1
  tfidf <- sweep(counts, 2, idf, "*")
  norms <- sqrt(rowSums(tfidf ^ 2)); norms[norms == 0] <- 1
  tfidf <- tfidf / norms
  result[index] <- .Call(C_qc_text_similarity,tfidf)
  result
}

#' Check open-text quality and repetition
#'
#' These offline heuristics are review signals, not AI-authorship detectors.
#' Similarity compares answers to the same question across different respondents,
#' using base-R TF-IDF cosine similarity. Defaults follow the build specification.
#' @param responses Data frame with canonical respondent_id.
#' @param open_text Character vector of open-text columns.
#' @param filler Answers excluded from duplicate comparisons, after normalisation.
#' @param praise_phrases Short praise phrases excluded from duplicate comparisons when matched as complete normalised words and the answer is at most four words longer than the phrase. Use character() to disable.
#' @param question_text Named character vector of question wording, keyed by column.
#' @param lexicon User-supplied words or phrases indicating unexpected language.
#' @param junk_answers Minimum junk answers for a flag (default 2).
#' @param similarity_threshold Minimum cosine similarity (default 0.8).
#' @param duplicate_min_words Minimum normalised word count for duplicate comparisons (default 4).
#' @param style_signals Minimum AI-style heuristics for a flag (default 2).
#' @param long_words Word count above which lowercase unpunctuated text is suspicious (default 25).
#' @param length_percentile Answered, non-empty answer-length percentile (default 0.95).
#' @details Missing, empty and whitespace-only answers are excluded from junk and style checks and from length percentile calculations. Answers of 6 words or fewer containing a filler or praise phrase (e.g. "i have no further comments") are excluded from the duplicate check.
#' @param stock_phrases Stock phrases, matched without case.
#' @return Tibble with identifiers, measures and logical flags.
#' @examples
#' d <- data.frame(respondent_id = c("case1", "case2"),
#'                 comment = c("Frequent bus services help.", "The station is nearby."))
#' qc_text(d, open_text = "comment")
#' @export
qc_text <- function(responses, open_text = character(), filler = c("none", "n/a", "na", "n a", "no", "nope", "no comment", "no comments", "no further comments", "nothing", "nothing to add", "nothing else", "don't know", "dont know", "don t know", "not sure", "thank you", "thanks", "no thanks", "all good", "good survey", "too long", "not applicable"), question_text = character(), lexicon = character(), junk_answers = 2, similarity_threshold = .8, duplicate_min_words = 4, style_signals = 2, long_words = 25, length_percentile = .95, stock_phrases = "thank you for this thoughtful survey", praise_phrases = c("the survey was good", "good survey", "enjoyed the survey", "enjoyed taking the survey", "the survey was interesting", "interesting survey", "happy to share my views", "thank you")) {
  n <- nrow(responses)
  out <- tibble::tibble(respondent_id = responses$respondent_id, junk_answer_count = integer(n), maximum_text_similarity = numeric(n), ai_style_signal_count = integer(n))
  open_text <- intersect(open_text, names(responses))
  style <- matrix(FALSE, n, 4)
  fillers <- qc_normalise_text(filler)
  praise <- unique(qc_normalise_text(praise_phrases))
  praise <- praise[nzchar(praise)]
  # Short sign-offs ("i have no further comments", "thanks for the survey") are common
  # honest closers, so they never count as duplicated text.
  closers <- unique(c(fillers[lengths(strsplit(fillers, " +")) >= 2 | fillers %in% c("thanks", "nothing", "none")], praise))
  closers <- closers[nzchar(closers)]
  praise_words <- lengths(strsplit(praise, " +"))
  contains <- function(x, phrases) {
    if (!length(phrases)) return(rep(FALSE, length(x)))
    Reduce(`|`, lapply(phrases, function(p) grepl(tolower(p), tolower(x), fixed = TRUE)))
  }
  for (col in open_text) {
    raw <- as.character(responses[[col]]); raw[is.na(raw)] <- ""
    answered <- nzchar(trimws(raw))
    if(!any(answered)) next
    text <- qc_normalise_text(raw)
    repeated_question <- if (col %in% names(question_text)) text == qc_normalise_text(question_text[[col]]) else rep(FALSE, n)
    junk <- answered & (nchar(text) < 2 | !grepl("[aeiou]", text) | grepl("^(asdf|qwerty|zxcv|(.)\\2{2,})$", text, perl = TRUE) | repeated_question)
    out$junk_answer_count <- out$junk_answer_count + junk
    words <- lengths(strsplit(text, " +")); words[!nzchar(text)] <- 0L
    praise_filler <- rep(FALSE, n)
    for (j in seq_along(praise)) {
      praise_filler <- praise_filler | (words <= praise_words[j] + 4L &
        grepl(paste0(" ", praise[j], " "), paste0(" ", text, " "), fixed = TRUE))
    }
    padded <- paste0(" ", text, " ")
    closer <- words <= 6 & Reduce(`|`, lapply(closers, function(p) grepl(paste0(" ", p, " "), padded, fixed = TRUE)), FALSE)
    similarity <- qc_text_similarity(text, answered & words >= duplicate_min_words & !text %in% fillers & !praise_filler & !closer)
    out$maximum_text_similarity <- pmax(out$maximum_text_similarity, similarity)
    cutoff <- if (any(answered)) as.numeric(stats::quantile(nchar(raw[answered]), length_percentile)) else Inf
    style[, 1] <- style[, 1] | (answered & words > long_words & raw == tolower(raw) & !grepl(".", raw, fixed = TRUE))
    style[, 2] <- style[, 2] | (answered & nchar(raw) > cutoff)
    style[, 3] <- style[, 3] | (answered & contains(raw, lexicon))
    style[, 4] <- style[, 4] | (answered & contains(raw, stock_phrases))
  }
  out$ai_style_signal_count <- rowSums(style)
  out$flag_junk_text <- out$junk_answer_count >= junk_answers
  out$flag_duplicate_text <- out$maximum_text_similarity >= similarity_threshold
  out$flag_ai_style <- out$ai_style_signal_count >= style_signals
  out
}
