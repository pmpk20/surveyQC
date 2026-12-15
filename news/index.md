# Changelog

## surveyQC (development version)

- PageLog script v3 records mouse movement per page (movements,
  direction changes, peak speed), the pointer type (mouse or touch) and
  events created by script.
  [`qc_page_times_pagelog()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_pagelog.md)
  reads v1, v2 and v3 logs.
- New mouse check in
  [`qc_timing()`](https://pmpk20.github.io/surveyQC/reference/qc_timing.md):
  `flag_mouse_sparse` marks respondents whose typical page has fewer
  than a third of the page’s median mouse movements
  (`mouse_rule = "fraction"`), or the fewest 10%
  (`mouse_rule = "fewest"`). Touch-screen respondents are never flagged.
  It counts as timing and behaviour evidence.
- New fast-first-click check in
  [`qc_timing()`](https://pmpk20.github.io/surveyQC/reference/qc_timing.md):
  `flag_fast_first_click` marks respondents whose typical page gets its
  first click in under a third of that page’s median (by device). Works
  with PageLog v2 and v3. It counts as timing and behaviour evidence.
- reCAPTCHA scores are rounded to two decimals before comparison,
  because Qualtrics stores 0.9 as 0.8999999761; stricter `recaptcha_min`
  values now behave as written. The default stays at 0.5.
- README: why AI agents matter now (Westwood 2025; Prolific 2026) and
  recommendations for catching them.

## surveyQC 0.4.3

- [`library(surveyQC)`](https://github.com/pmpk20/surveyQC) shows a
  short banner with the version, documentation link and citation.
- Clarify the package title and description, and add the author’s ORCID
  to package metadata.
- Add a pkgdown website, function groups, both vignette guides and
  documentation links for language models.
- Add contribution guidance and the Contributor Covenant Code of
  Conduct.
- Omit empty batch contrasts from decision explanations.

## surveyQC 0.4.2

- About 1.7x faster on large survey exports, with identical results: the
  setup summary prints in one call, and setup, missing-code and
  open-text checks work on distinct values.
- Rewritten README; new vignette “Setup and comparison details”;
  citation files.
- Leaner tests: 24 readable assertions (from 50), one per behaviour;
  heavy simulation, audit and one-page checks stay in the release proof
  scripts. Shared fixtures live in `tests/testthat/helper-fixtures.R`.

## surveyQC 0.4.1

- Ignore dominant anonymised identifiers; filter explicitly unfinished
  responses by default; support optional Excel import and SurveyEngine
  page times; broaden conservative grid and short-text proposals, with
  inferred sliders checked for straightlining only.
- Night-start check uses respondents’ local time: export zone from the
  Qualtrics ImportId row, `export_time_zone =` or `time_zone =`;
  respondent zones from coordinates (optional lutz) or `time_zone =`. It
  is switched off with a note when either zone is unknown.
- Straightlined guessed slider batteries set
  `flag_straightlining_slider`, which triggers review only, never
  removal (sliders may be untouched defaults).
- Short sign-offs such as “i have no further comments” no longer count
  as duplicated text.
- Qualtrics Excel exports with only a question-text header row,
  `_ItemN_<word>` battery names and invalid SurveyEngine page pairs are
  handled.

## surveyQC 0.4.0

- Prepare public release documentation; remove the thin
  `qc_predict_nonresponse()` wrapper (call `nonResponder` directly);
  retain probability weighting and raking.

## surveyQC 0.3.3

- Require data.table for faster CSV input/output; accelerate labels,
  exact comparisons and phrase matching.

## surveyQC 0.3.2

- Select live questionnaire items, recover positional matrix exports and
  avoid count-grid and sparse-text guesses.

## surveyQC 0.3.1

- Require same-pair comparative evidence and skip oversized device
  groups.

## surveyQC 0.3.0

- Add contextual comparisons across respondents and explicit wave links.

## surveyQC 0.2.1

- Refine automatic text, grid and timing-field proposals.

## surveyQC 0.2.0

- Add local preparation of questionnaire exports with
  [`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md).

## surveyQC 0.1.7

- Improve audit summaries and shorten generated methods text.

## surveyQC 0.1.6

- Add local datasets, disposition flow charts, methods text and
  reconciled audit reports.

## surveyQC 0.1.5

- Improve robustness when reading survey exports.

## surveyQC 0.1.4

- Improve runtime of response-pattern and text comparisons.

## surveyQC 0.1.3

- Consolidate correlated device evidence and improve runtime.

## surveyQC 0.1.2

- Handle skipped text, active page time and contextual platform
  evidence.

## surveyQC 0.1.1

- Improve realistic simulation and decision-level validation.

## surveyQC 0.1.0

- Introduce offline timing, grid, text and platform checks with
  synthetic examples.
