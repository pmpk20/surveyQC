# Produce a local QC dataset, disposition flow, methods and reconciled audit

Calls \[qc_run()\] once, preserving its flags and decisions. Reports and
private respondent files stay in a caller-chosen local directory outside
Git (a cloud-synced folder is allowed). No service or API is contacted.

## Usage

``` r
qc_report(
  responses,
  output_dir,
  columns = qc_columns_qualtrics(),
  grids = list(),
  reversed = list(),
  open_text = character(),
  page_times = NULL,
  qsf = NULL,
  timing = list(),
  grid_options = list(),
  content = list(),
  identity = list(),
  patterning = list(),
  decision = list(),
  weighting = NULL,
  review_action = c("retain", "exclude"),
  format = c("auto", "qualtrics", "generic"),
  methods_citation = NULL,
  comparison = list()
)

# S3 method for class 'qc_report'
print(x, ...)
```

## Arguments

- responses:

  Data frame, local CSV/RDS/XLSX/XLS path, or qc_config from qc_setup().

- output_dir:

  Local output directory outside a Git tree (cloud-synced folders
  allowed). Existing report files are never overwritten.

- columns:

  Column map, as in \[qc_run()\].

- grids, reversed, open_text:

  Grid, reversed-item and text definitions passed to \[qc_run()\].

- page_times:

  Long timing table, NULL, the name of a PageLog column, or "qualtrics"
  to read Timing page-submit columns with the same column map.

- qsf:

  Optional local QSF path or parsed surveyBurden QSF object.

- timing, grid_options, content, identity, patterning, decision:

  Named lists passed unchanged to \[qc_run()\].

- weighting:

  NULL for explicitly unweighted data. Otherwise a named list containing
  weights OR probability, optional trim for probabilities, and/or
  sample_margins plus population_margins for survey::rake. Values can be
  a numeric vector aligned to all input rows, a named numeric vector
  keyed by respondent IDs, a numeric column name, or an ID-keyed data
  frame with weight or response_probability. Weights are fitted/applied
  to retained cases only.

- review_action:

  "retain" (default) keeps review cases with their flags; "exclude"
  omits them from retained data without changing their QC decision.

- format:

  "auto", "qualtrics" or "generic" export import. Auto strips up to two
  Qualtrics metadata rows only when an ImportId row and ResponseId
  exist.

- methods_citation:

  Optional companion-note reference supplied by the caller. No DOI or
  publication status is invented if it is absent.

- comparison:

  Named qc_compare() options; NULL disables comparative checks.

- x:

  An object returned by qc_report().

- ...:

  Additional printing arguments.

## Value

A qc_report object containing flags/annotated (all respondents), private
comparisons, summary, cleaned retained data, full ledger, flow,
audit_counts, audit_mapping, weighting diagnostics, methods,
parameter/cutoff registers, layout metadata and named local file paths.

The print method returns its input invisibly.

## Details

The audit uses anonymised source aliases S01 etc.; the local source key
maps them to source names. Decision-family combinations are counted
without collapsing categories. Every keep/review/remove row remains in
the private ledger. Raw flags in a reason string can be inactive weak
evidence; they are not independent votes. Input rows are scored as
supplied: eligibility/completion are not inferred. The one-page audit
uses at least 9 pt type and errors if an unusual number of
sources/combinations cannot fit without truncation. Use
attitude/agreement grids; frequency/change grids may be legitimately
straightlined.

Supplied weights are preserved unless calibration is requested.
Probability weights reuse \[qc_weights()\]. Margins alone calibrate
equal base weights, explicitly labelled as such. Without weighting
inputs, no weight column is fabricated and all outputs state unweighted.
Choose output_dir with the data's privacy rules in mind: only the
audit/flow PDFs and aggregate methods/citation are intended for public
review; the remaining files can contain private data and belong wherever
the respondent data themselves may be stored.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2"),
                duration_seconds = c(600, 660))
out <- tempfile("survey-qc-", tmpdir = tempdir())
report <- qc_report(d, out, columns = qc_columns(), comparison = NULL)
#> surveyQC report: 2 input, 2 retained; unweighted.
#> Audit and flow PDFs plus private data/ledger files written locally. Review
#> cases: 0.
report$weighting$status
#> [1] "unweighted"
```
