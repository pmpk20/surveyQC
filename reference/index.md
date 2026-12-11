# Package index

## One-call workflow

Prepare an export, run checks and write an auditable report.

- [`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md)
  [`print(`*`<qc_config>`*`)`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md)
  : Propose and prepare survey QC inputs locally
- [`qc_report()`](https://pmpk20.github.io/surveyQC/reference/qc_report.md)
  [`print(`*`<qc_report>`*`)`](https://pmpk20.github.io/surveyQC/reference/qc_report.md)
  : Produce a local QC dataset, disposition flow, methods and reconciled
  audit
- [`qc_run()`](https://pmpk20.github.io/surveyQC/reference/qc_run.md) :
  Check a panel wave offline

## Individual checks

Inspect timing, grids, response patterns, text, identity and
comparisons.

- [`qc_timing()`](https://pmpk20.github.io/surveyQC/reference/qc_timing.md)
  : Check response timing and page engagement
- [`qc_grids()`](https://pmpk20.github.io/surveyQC/reference/qc_grids.md)
  : Check grid response consistency
- [`qc_patterning()`](https://pmpk20.github.io/surveyQC/reference/qc_patterning.md)
  : Find respondents with matching closed responses
- [`qc_text()`](https://pmpk20.github.io/surveyQC/reference/qc_text.md)
  : Check open-text quality and repetition
- [`qc_identity()`](https://pmpk20.github.io/surveyQC/reference/qc_identity.md)
  : Check platform fraud and identity signals
- [`qc_compare()`](https://pmpk20.github.io/surveyQC/reference/qc_compare.md)
  : Compare respondents using local survey evidence

## Decisions

Combine independent evidence and summarise keep, review and remove
decisions.

- [`qc_decide()`](https://pmpk20.github.io/surveyQC/reference/qc_decide.md)
  : Combine quality signals into decisions
- [`qc_summary()`](https://pmpk20.github.io/surveyQC/reference/qc_summary.md)
  [`print(`*`<qc_summary>`*`)`](https://pmpk20.github.io/surveyQC/reference/qc_summary.md)
  : Summarise flags and decisions by fieldwork group
- [`qc_speeder_table()`](https://pmpk20.github.io/surveyQC/reference/qc_speeder_table.md)
  : Compare speeder rules overall and by source

## Page timings

Collect and read page-level timing evidence.

- [`qc_page_times_pagelog()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_pagelog.md)
  : Parse the PageLog embedded-data field
- [`qc_page_times_qualtrics()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_qualtrics.md)
  : Read Qualtrics Timing page-submit columns
- [`qc_page_times_surveyengine()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_surveyengine.md)
  : Convert SurveyEngine display/submit timestamps to page times
- [`qc_pagelog_js()`](https://pmpk20.github.io/surveyQC/reference/qc_pagelog_js.md)
  : Get the Qualtrics PageLog header snippet

## Columns and helpers

Map export columns, calculate weights and generate synthetic examples.

- [`qc_columns()`](https://pmpk20.github.io/surveyQC/reference/qc_columns.md)
  : Map response columns to standard roles
- [`qc_columns_qualtrics()`](https://pmpk20.github.io/surveyQC/reference/qc_columns_qualtrics.md)
  : Standard Qualtrics column map
- [`qc_weights()`](https://pmpk20.github.io/surveyQC/reference/qc_weights.md)
  : Compute response-probability weights and optional raking
- [`qc_simulate()`](https://pmpk20.github.io/surveyQC/reference/qc_simulate.md)
  : Simulate a survey panel with planted quality problems
