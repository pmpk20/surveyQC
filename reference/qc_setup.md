# Propose and prepare survey QC inputs locally

Review the printed proposal before running QC. Generic guesses cannot
establish item polarity or substantive suitability for straightlining.
Inferred text needs at least max(20, 1 that coverage rule. Generic text
requires at least 30 mean of 3 words. Zero-modal count-like grids are
not guessed. ItemN/ItemN_Label suffixes are recognised;
quiz/check/test/attention stems are excluded. Numeric batteries with at
least 4 items, values within 0-100 and a maximum above 11 are guessed as
sliders for straightlining only; verify the actual response scale. Raw
QSF proposals use live survey-flow questions and record positional
matrix column fallbacks when choice-ID columns are incomplete.

## Usage

``` r
qc_setup(
  responses,
  qsf = NULL,
  source = NULL,
  missing_codes = c(-99, -98, -97),
  labels = NULL,
  ...,
  columns = NULL,
  grids = NULL,
  reversed = NULL,
  open_text = NULL,
  page_times = NULL,
  include_unfinished = FALSE,
  time_zone = NULL,
  export_time_zone = NULL
)

# S3 method for class 'qc_config'
print(x, ...)
```

## Arguments

- responses:

  Data frame or local CSV/RDS/XLSX/XLS export path (RDS must contain a
  data frame). Excel input requires optional readxl. Qualtrics metadata
  rows are removed.

- qsf:

  Local QSF path, qsf_raw or surveyBurden parsed catalogue. A raw QSF
  retains export tags and exact recodes; parsed catalogues can lack
  these.

- source:

  Source column name, or one panel label. NULL preserves the mapped
  source; if absent an explicit unspecified group is proposed.

- missing_codes:

  Codes treated as missing, default -99, -98 and -97.

- labels:

  Optional named numeric vector mapping other response labels.

- ...:

  Reserved; unknown arguments are rejected.

- columns:

  Optional qc_columns() map; inferred from standard names otherwise.

- grids, reversed, open_text, page_times:

  Optional explicit overrides of proposed inputs. SurveyEngine
  display/submit columns are detected in responses or a wide page_times
  data frame. Reversed items require explicit knowledge, never guessed
  from values.

- include_unfinished:

  Keep explicitly unfinished responses when TRUE. The default excludes
  Finished/finished values FALSE (or 0); missing/unknown values remain.

- time_zone:

  Respondents' time zone (Olson name, e.g. "Europe/London"), used for
  the night-start check when coordinates cannot give one. With the
  optional lutz package and latitude/longitude, each respondent's zone
  comes from their coordinates and time_zone fills gaps.

- export_time_zone:

  Time zone of the exported start times. Defaults to the zone in a
  Qualtrics ImportId row, then to time_zone. If the export zone or the
  respondents' zone is unknown, the night-start check is switched off
  with a note. Date-times already parsed (POSIXct) keep their own zone;
  qualtRics::read_survey() labels times UTC unless its time_zone
  argument is set.

- x:

  An object returned by qc_setup().

## Value

A qc_config list containing prepared responses, columns, grids,
reversed, open_text, page_times, qsf, and a field-only proposal.
Inferred slider grids carry a straightlining_only attribute; preserve it
to exclude other grid checks. qc_run() and qc_report() accept the
object; explicitly supplied arguments override its settings.

The print method returns its input invisibly.

## Examples

``` r
d <- data.frame(respondent_id = paste0("case", 1:40),
                attitude_1 = rep(1:5, 8), attitude_2 = rep(5:1, 8),
                attitude_3 = rep(1:5, 8))
cfg <- qc_setup(d)
#> QC setup proposal: 40 rows; check before running.
#> Grid "attitude": 3 items; guessed grid: shared column stem and small common response set (3 items); check frequency/change/satisfaction exclusions.
#> source: guessed: source unavailable; unspecified group, check panel mapping
#> device: skipped: operating system and mapped device unavailable
#> attitude: guessed grid: shared column stem and small common response set (3 items); check frequency/change/satisfaction exclusions
#> page_times: skipped: no PageLog or Page Submit fields; reading-speed checks unavailable
#> start_time: night-start check off: no start time column
#> CHECK: grid suitability, label order, missing codes, source/device, timing coverage and open-text privacy. Declare reversed items explicitly when unknown.
names(cfg$grids)
#> [1] "attitude"
```
