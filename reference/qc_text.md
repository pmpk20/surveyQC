# Check open-text quality and repetition

These offline heuristics are review signals, not AI-authorship
detectors. Similarity compares answers to the same question across
different respondents, using base-R TF-IDF cosine similarity. Defaults
follow the build specification.

## Usage

``` r
qc_text(
  responses,
  open_text = character(),
  filler = c("none", "n/a", "na", "n a", "no", "nope", "no comment", "no comments",
    "no further comments", "nothing", "nothing to add", "nothing else", "don't know",
    "dont know", "don t know", "not sure", "thank you", "thanks", "no thanks",
    "all good", "good survey", "too long", "not applicable"),
  question_text = character(),
  lexicon = character(),
  junk_answers = 2,
  similarity_threshold = 0.8,
  duplicate_min_words = 4,
  style_signals = 2,
  long_words = 25,
  length_percentile = 0.95,
  stock_phrases = "thank you for this thoughtful survey",
  praise_phrases = c("the survey was good", "good survey", "enjoyed the survey",
    "enjoyed taking the survey", "the survey was interesting", "interesting survey",
    "happy to share my views", "thank you")
)
```

## Arguments

- responses:

  Data frame with canonical respondent_id.

- open_text:

  Character vector of open-text columns.

- filler:

  Answers excluded from duplicate comparisons, after normalisation.

- question_text:

  Named character vector of question wording, keyed by column.

- lexicon:

  User-supplied words or phrases indicating unexpected language.

- junk_answers:

  Minimum junk answers for a flag (default 2).

- similarity_threshold:

  Minimum cosine similarity (default 0.8).

- duplicate_min_words:

  Minimum normalised word count for duplicate comparisons (default 4).

- style_signals:

  Minimum AI-style heuristics for a flag (default 2).

- long_words:

  Word count above which lowercase unpunctuated text is suspicious
  (default 25).

- length_percentile:

  Answered, non-empty answer-length percentile (default 0.95).

- stock_phrases:

  Stock phrases, matched without case.

- praise_phrases:

  Short praise phrases excluded from duplicate comparisons when matched
  as complete normalised words and the answer is at most four words
  longer than the phrase. Use character() to disable.

## Value

Tibble with identifiers, measures and logical flags.

## Details

Missing, empty and whitespace-only answers are excluded from junk and
style checks and from length percentile calculations. Answers of 6 words
or fewer containing a filler or praise phrase (e.g. "i have no further
comments") are excluded from the duplicate check.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2"),
                comment = c("Frequent bus services help.", "The station is nearby."))
qc_text(d, open_text = "comment")
#> # A tibble: 2 × 7
#>   respondent_id junk_answer_count maximum_text_similarity ai_style_signal_count
#>   <chr>                     <int>                   <dbl>                 <dbl>
#> 1 case1                         0                       0                     1
#> 2 case2                         0                       0                     0
#> # ℹ 3 more variables: flag_junk_text <lgl>, flag_duplicate_text <lgl>,
#> #   flag_ai_style <lgl>
```
