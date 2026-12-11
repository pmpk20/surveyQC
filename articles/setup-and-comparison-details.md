# Setup and comparison details

This reference collects the rules
[`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md),
the reports and the comparisons use. For a guided walk-through, see
[`vignette("checking-a-panel-wave")`](https://pmpk20.github.io/surveyQC/articles/checking-a-panel-wave.md).

## What `qc_setup()` proposes

Read the printed proposal before the second line. It identifies
agreement/attitude batteries, excludes likelihood/frequency/change and
mode-satisfaction batteries, finds essays or requests for
reasons/comments/explanations, applies QSF label recodes and missing
codes, derives device when needed, and selects PageLog or Timing fields.
Verify source, grid suitability and item polarity. Add
`source = "panel_column"` or a single panel label if required. Only
questions in live survey-flow blocks are proposed; trashed/inactive
copies are ignored. Matrix exports use display position when choice-ID
columns are incomplete and all position columns exist; the proposal
records the fallback. Only explicitly annotated reversed items are
proposed; supply `reversed =` when polarity is not in the definition. No
answers or respondent IDs are printed.

For a location check, replace these illustrative bounds with the study
area:
`qc_report(cfg, out, identity = list(bounding_box = c(latitude_min = 49, latitude_max = 61, longitude_min = -9, longitude_max = 3)))`.

CSV input/output requires **data.table** (`fread()`/`fwrite()`). If
needed, run `install.packages("data.table")` before installing the local
source archive. surveyQC calls it directly; no separate
[`library(data.table)`](https://r-datatable.com) call is needed. IDs
stay character on import, including leading zeros.

Install optional **qualtRics** to read Qualtrics exports with
`read_survey()`; otherwise the base reader strips the detected ImportId
metadata rows. QSF paths use optional **surveyBurden**. Raw QSFs retain
export tags and exact recodes; a parsed catalogue can lose those and is
explicitly treated as guessed metadata.

Local Excel exports (`.xlsx`/`.xls`) use optional **readxl**; CSV still
uses **data.table**. Qualtrics metadata rows are removed on either path.
[`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md)
excludes explicit `Finished`/`finished = FALSE` (or `0`) by default; use
`include_unfinished = TRUE` to retain them. Missing or unknown
completion states remain. The proposal and report record the number
excluded.

For a generic CSV:

``` r

cfg <- qc_setup("panel.csv", columns = qc_columns(respondent_id = "case_id"),
                source = "panel", labels = c(Low = 1, Medium = 2, High = 3, "Very high" = 4))
report <- qc_report(cfg, file.path(tempdir(), "qc-generic-out"))
```

Shared-name batteries (at least three items and 4 to 11 distinct
substantive values) and text fields with at least 30% distinct answers
and a mean of at least 3 words are **guessed**, not validated survey
definitions. Battery suffixes `_Item1` and `_Item1_Label` also work;
stems containing quiz/check/test/attention are skipped. Numeric
batteries of at least four items within 0-100 with an observed maximum
above 11 are proposed as sliders for **straightlining only**. Verify
their scale; keep the `straightlining_only` attribute on `cfg$grids` to
preserve this restriction. Common English agreement wording uses a
proposed five- or seven-point coding; use `labels =` for another scale.
`missing_codes = c(-99, -98, -97)` is the default. Check every guess:
numeric frequency grids cannot be identified from answers alone. Guessed
numeric grids starting at zero with zero as a most frequent answer are
skipped as possible counts; supply `grids =` for a known scale. Inferred
open text needs at least 20 answered respondents or 1% of rows,
whichever is larger, on both paths. Explicit `open_text =` can retain a
known sparse field. A known attitude scale with fewer than four observed
values generally needs explicit `grids =`. Text-entry FORM,
content-validated, hidden/script, Other/specify and identifying fields
are excluded from QSF proposals. Candidates with at least 80% numeric
answers are excluded on both paths, with a note. Processed exports can
use `_page_submit`, `Page Submit` or `page.submit` timings
(case-insensitive) and snake_case fraud/device/location fields; numeric
scores, durations and coordinates are converted explicitly. Conditional
display logic is not treated as always hidden. Use explicit `grids`,
`open_text`, `reversed`, `page_times` or `columns` to correct any
proposal. Explicit
[`qc_run()`](https://pmpk20.github.io/surveyQC/reference/qc_run.md)/[`qc_report()`](https://pmpk20.github.io/surveyQC/reference/qc_report.md)
arguments override config values, including empty lists and NULL.
Unmapped text in a declared grid or page timing column is an error
naming the column, never a silently dropped check.

SurveyEngine `PAGE_DISPLAY_n`/`PAGE_SUBMIT_n` elapsed timestamps are
detected in responses or a wide `page_times =` data frame. `RID` and
`DURATION` are recognised. Use `qc_page_times_surveyengine(timestamps)`
directly to inspect the long table. Entirely empty pages are skipped;
elapsed timing does not establish tab visibility.

An IP value or complete device fingerprint covering more than half the
observed rows is treated as anonymised. Its matching checks are disabled
with a note in `check_availability`; independent platform fields remain
eligible.

See the vignette, “Checking a panel wave”, for inputs, decisions and
timing setup. All examples and tests use synthetic data. No external
APIs are called.

## Reports

Use a fresh directory outside a Git working tree for permanent reports
(a cloud-synced folder is fine). The example uses temporary storage.
Existing report files are never overwritten. Both report PDFs use source
aliases; the local source key identifies which panel each alias
represents. The audit has counts only; respondent IDs and all flags stay
in the private all-respondent ledger. Never upload the whole folder.

`responses` can also be a local CSV path. Qualtrics metadata rows are
detected from their ImportId row; use `format = "generic"` to bypass
that handling. A generic export needs a `qc_columns(...)` map. Use
`page_times = "PageLog"` for an embedded PageLog field,
`page_times = "qualtrics"` for Timing questions, or supply a long table.

Weighting is optional. With no weighting inputs, the data and report are
explicitly **unweighted**, and no weight column is invented. For
existing ID-keyed weights use
`weighting = list(weights = weights_table)` with `respondent_id` and
`weight` columns. Response probabilities use
`weighting = list(probability = probability_table)` with `respondent_id`
and `response_probability`; these reuse
[`qc_weights()`](https://pmpk20.github.io/surveyQC/reference/qc_weights.md).
Calibration optionally takes `sample_margins` and `population_margins`
in that list. Margins alone use equal base weights and are labelled as
calibration, not a fitted nonresponse model. Never infer a target
population from the export alone.

The methods text, citations, complete settings, sample/duration cutoffs
and flag counts describe the same QC run as the data and ledger. The
default retains review cases pending adjudication;
`review_action = "exclude"` changes retention only, not QC decisions.
Input rows are scored as supplied: eligibility and completion are not
automatically inferred. Select attitude/agreement grids on substantive
grounds. A QC removal is a decision under the chosen policy, not a
confirmed-fraud label. The one-page audit shows all contributing
evidence-family combinations by panel, with a separate overlapping
per-flag count table. The private ledger keeps every exact reason. The
methods paragraph is at most 150 words; detailed settings remain in
threshold_register.csv and the other register files.

## Evidence for each respondent, including comparisons

``` r

qc <- qc_run(cfg)
surveydata <- qc$data    # ALL input rows, with decision, reasons and flag_* fields
surveydata[c("respondent_id", "decision", "decision_explanation",
             "evidence_family_count", "context_count")]
```

The existing `keep`/`review`/`remove` column is `decision`. `reasons`
retains exact flag names; `decision_explanation` explains the rule and
observed signals in plain language. `evidence_timing`,
`evidence_content`, `evidence_platform` and their family count show
substantive support. Alternative speeding rules and correlated flags are
not separate votes. Counts are descriptive, not fraud probabilities or
sampling weights. A keep decision means the configured review/removal
rule was not met.

Comparisons run locally by default and add five `flag_context_*` fields:

- **Batch:** contrasts a source with the rest of the sample on arrivals,
  operating systems, private browsing and lowercase/unpunctuated text.
  At least two metrics must exceed the default concentration (.8) and
  excess (.35), with 20 usable observations in both the batch and its
  comparison group. Recruitment or device restrictions can produce
  genuine concentrations: these prompt review only.
- **Duplicate candidates:** compares declared grid answers for complete
  matching device/linkage fields and nearby starts (default 24 hours).
  At least 20 shared answers, agreement \>=.95, and agreement above the
  sampled reference’s 99th percentile are required. The reference needs
  100 usable pairs; default sampling uses up to 1,000 draws with a fixed
  seed and restores the caller’s RNG state. This is an empirical
  comparison, not a probability that two people are identical.
- **Session overlap:** reports overlapping elapsed windows for those
  candidates. End timestamps are used where present; otherwise start +
  elapsed duration is explicitly labelled estimated. Hidden-tab time
  prevents interpreting this as proof of simultaneous active answering.
  Overlap alone does not trigger review.
- **Shared wording:** records uncommon phrases of at least three words
  in answers of at least four words, excluding fillers/praise. Phrases
  must occur in at least two and no more than 10% of answered cases.
  Shared long words (at least eight characters) are descriptive clues
  only; neither words nor phrases are evidence of AI authorship.
- **Across waves:** compares only explicitly linked cases and
  user-declared stable fields. Missing values are not contradictions.
  Household/car changes are not automatically treated as suspicious;
  specify fields appropriate to the survey.

Batch anomalies, duplicate candidates and declared wave contradictions
can turn a keep into review. An uncommon phrase shared by the **same
matched pair** whose sessions overlap can also prompt review; overlap
with A plus a phrase shared with B cannot. The derived
`flag_context_overlap_phrase` records this joint condition; it is not a
third independent signal. These contextual signals **never contribute to
automatic removal**, even alongside one timing flag. The established
substantive removal policy is unchanged. Set `comparison = NULL` to
disable the new comparisons while retaining the existing QC checks.

``` r

qc <- qc_run(cfg, comparison = list(
  batch = "source",                  # or a predeclared recruitment-batch column
  match_on = c("device_fingerprint"), # optional explicit, non-network linkage fields
  exclude_pairs = household_pairs    # columns: respondent_id, other_id
))
qc$comparisons$pairs                 # agreement, elapsed overlap, shared_phrase/overlap_phrase
qc$comparisons$batches               # observed rates, comparators and signal counts
qc$comparisons$phrases               # private wording/word clues
qc$comparisons$coverage              # availability, reference size and truncation

qc <- qc_run(cfg, comparison = list(
  previous = prior_wave,             # unique respondent_id in the prior table
  links = wave_links,                # respondent_id, previous_id; no inferred matches
  stable = c(birth_year = "birth_year")
))
qc$comparisons$waves                 # private side-by-side values and differences
```

Default pair candidates use resolution, OS, browser and version
together. A device fingerprint is not a person; missing fingerprint
fields disable those comparisons. Pairs outside the start window are not
checked. Known household/referral pairs can be excluded in either
orientation. Complete device/linkage groups larger than `max_group = 10`
are skipped before pair generation: common phone models and anonymised
fingerprints are not useful pair evidence. Coverage records
`skipped_groups` and `skipped_respondents`, and each case has
`comparison_group_skipped`. The candidate cap is 50,000; truncation
warns and is recorded. Inspect coverage before interpreting an absence
of flags. Use comparable items and a suitable cohort/reference; routing
and common answers can make apparent similarity uninformative. These
defaults have synthetic validation, not demonstrated general real-survey
accuracy.

`qc_report(cfg, output_dir)` writes **annotated_data.csv for every
respondent**, alongside the retained dataset and private case ledger.
Pair, batch, phrase, wave and reference tables are separate PRIVATE
local files. The public audit includes an explicit ‘Context only’ review
category where no substantive family fired. No new IP/VPN/network
enrichment or matching is performed. Existing QC interfaces remain
available; this release does not change their pre-existing IP options.

## PageLog page timer for Qualtrics

The snippet ships with the package: run
[`qc_pagelog_js()`](https://pmpk20.github.io/surveyQC/reference/qc_pagelog_js.md)
to print it. Declare `PageLog` as embedded data at the top of Survey
Flow, then paste the snippet below into Look & Feel \> General \> Header
in source view. Include paradata in your privacy notice. Re-test after
layout changes: the script uses `.QuestionOuter` and `.QuestionBody`. It
records times, clicks, answer changes, Back use and hidden-tab time,
never answers. Radio picks produce about two clicks; use changes to
count answers. R users can parse exports with
[`qc_page_times_pagelog()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_pagelog.md).
