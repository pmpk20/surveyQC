# Checking a panel wave

``` r

options(encoding = "UTF-8")
library(surveyQC)
```

    ## 
    ##   surveyQC 0.4.3   survey Quality Control
    ##   [ ][x][ ][ ]  (+) keep
    ##   [x][x][x][x]  (?) review
    ##   [ ][ ][ ][x]  (x) remove
    ## 
    ## Transparent Quality Checks for Online Survey Data
    ## Docs: https://pmpk20.github.io/surveyQC/
    ## 
    ## Please cite: King P (2026). surveyQC: Transparent Quality Checks for
    ## Online Survey Data. R package version 0.4.3,
    ## https://github.com/pmpk20/surveyQC.
    ## Use citation("surveyQC") for BibTeX.

``` r

sim <- qc_simulate(seed = 1)
qc <- qc_run(sim$responses, columns = qc_columns(), grids = sim$grids,
             reversed = sim$reversed, open_text = sim$open_text,
             page_times = sim$page_times)
qc$summary
```

    ## Survey QC: 126 fieldwork groups, 500 responses.

    ## # A tibble: 126 × 39
    ##    source device  day            n flag_speeder_33pct_m…¹ flag_speeder_48pct_m…²
    ##  * <chr>  <chr>   <chr>      <int>                  <dbl>                  <dbl>
    ##  1 A      desktop 2026-01-01     7                  0.143                  0.429
    ##  2 A      desktop 2026-01-02     3                  0                      0    
    ##  3 A      desktop 2026-01-03     6                  0                      0    
    ##  4 A      desktop 2026-01-04     4                  0                      0.25 
    ##  5 A      desktop 2026-01-05     6                  0                      0.167
    ##  6 A      desktop 2026-01-06     1                  0                      0    
    ##  7 A      desktop 2026-01-07     1                  0                      0    
    ##  8 A      desktop 2026-01-08     5                  0                      0    
    ##  9 A      desktop 2026-01-09     4                  0                      0    
    ## 10 A      desktop 2026-01-10     6                  0                      0    
    ## # ℹ 116 more rows
    ## # ℹ abbreviated names: ¹​flag_speeder_33pct_median, ²​flag_speeder_48pct_median
    ## # ℹ 33 more variables: flag_speeder_fastest_10pct <dbl>,
    ## #   flag_speeder_custom <dbl>, flag_relative_speed <dbl>,
    ## #   flag_reading_speed <dbl>, flag_page_engagement <dbl>,
    ## #   flag_night_start <dbl>, flag_longstring <dbl>,
    ## #   flag_random_responding <dbl>, flag_straightlining <dbl>, …

``` r

qc_speeder_table(qc)
```

    ## # A tibble: 16 × 5
    ##    source  rule                           n n_flagged percent_flagged
    ##    <chr>   <chr>                      <int>     <int>           <dbl>
    ##  1 overall flag_speeder_33pct_median    500         4           0.8  
    ##  2 overall flag_speeder_48pct_median    500        33           6.6  
    ##  3 overall flag_speeder_fastest_10pct   500        52          10.4  
    ##  4 overall flag_speeder_custom          500         0           0    
    ##  5 A       flag_speeder_33pct_median    178         2           1.12 
    ##  6 A       flag_speeder_48pct_median    178        13           7.30 
    ##  7 A       flag_speeder_fastest_10pct   178        18          10.1  
    ##  8 A       flag_speeder_custom          178         0           0    
    ##  9 B       flag_speeder_33pct_median    176         1           0.568
    ## 10 B       flag_speeder_48pct_median    176         8           4.55 
    ## 11 B       flag_speeder_fastest_10pct   176        19          10.8  
    ## 12 B       flag_speeder_custom          176         0           0    
    ## 13 C       flag_speeder_33pct_median    146         1           0.685
    ## 14 C       flag_speeder_48pct_median    146        12           8.22 
    ## 15 C       flag_speeder_fastest_10pct   146        15          10.3  
    ## 16 C       flag_speeder_custom          146         0           0

``` r

table(qc$flags$true_type, qc$flags$decision)
```

    ##                 
    ##                  keep remove review
    ##   bot               0     20      0
    ##   duplicate_text    0      0     20
    ##   genuine         353      1     26
    ##   junk_text         0      0     20
    ##   random            0      0     20
    ##   speeder           1      0     19
    ##   straightliner     0      0     20

``` r

qc_weights(rep(.7, nrow(sim$responses)))$summary
```

    ## # A tibble: 1 × 2
    ##   kish_design_effect effective_sample_size
    ##                <dbl>                 <dbl>
    ## 1                  1                   500

A single substantive signal sends a respondent to review; it does not
remove them. The default decision combines timing, content and
platform/identity families. Night starts and AI-style text contribute
only alongside a non-weak signal in their own family. The weak evidence
groups are same device, private browsing and device cluster. Shared IP,
Qualtrics duplicate-respondent and ballot-box cookie combine into the
single `flag_same_device`; their raw flags remain visible for reporting.
Multiple same-device flags never corroborate one another. One weak group
alone is inactive; two different groups count as one Platform/Identity
signal. With a strong signal, weak groups count individually. Set
`identity = list(duplicate_respondent_strong = TRUE)` to opt into
treating Qualtrics duplicate-respondent as strong (upgrading its group
without counting it twice). This setting is carried into decisions; when
combining flags manually, pass it explicitly to
[`qc_decide()`](https://pmpk20.github.io/surveyQC/reference/qc_decide.md)
if metadata has been discarded. Review the reasons and compare speeder
rules before setting exclusion rules for your study. Threshold defaults
follow the package build specification: configurable timing rules,
Leiner (2019) relative speed, SurveyEngine engagement heuristics and
Qualtrics fraud thresholds. These heuristics need validation for each
population; synthetic recovery is not external validation.

Column maps support other providers; missing columns disable their
checks. Use
`qc_columns(respondent_id = "id", duration_seconds = "elapsed")` to map
inputs. Supply a `timing` argument list to
[`qc_run()`](https://pmpk20.github.io/surveyQC/reference/qc_run.md) to
change timing thresholds, `content` for text thresholds, `identity` for
fraud and location thresholds, `patterning` for agreement thresholds,
and `decision` for decision thresholds. Use `grid_options` for grid
thresholds, or configure
[`qc_grids()`](https://pmpk20.github.io/surveyQC/reference/qc_grids.md)
directly. Bounding boxes use named latitude_min, latitude_max,
longitude_min and longitude_max bounds.

## Timing every page in Qualtrics

1.  Declare an embedded-data field `PageLog` at the top of the Survey
    Flow.
2.  Paste
    [`qc_pagelog_js()`](https://pmpk20.github.io/surveyQC/reference/qc_pagelog_js.md)
    into Look & Feel \> General \> Header (source view).
3.  Export the data and read it with
    [`qc_page_times_pagelog()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_pagelog.md).

``` r

example <- data.frame(ResponseId = "synthetic", PageLog = "1:QID1:12:0:n:2:1:3")
qc_page_times_pagelog(example)
```

    ## # A tibble: 1 × 17
    ##   respondent_id page  seconds sequence question_ids hidden_seconds direction
    ##   <chr>         <chr>   <dbl>    <int> <chr>                 <dbl> <chr>    
    ## 1 synthetic     QID1       12        1 QID1                      0 n        
    ## # ℹ 10 more variables: clicks <int>, changes <int>, first_click_seconds <dbl>,
    ## #   mouse_moves <int>, mouse_turns <int>, mouse_peak_speed <dbl>,
    ## #   pointer <chr>, untrusted_events <int>, loop <int>, question_count <int>

The script records only times, clicks, answer changes, Back use and time
with the tab hidden (no answers). A radio pick logs about two clicks, so
count answers with `changes`. It depends on Qualtrics page classes
`.QuestionOuter` and `.QuestionBody`; re-test after Qualtrics layout
changes. Mention paradata in the privacy notice.

[`qc_page_times_qualtrics()`](https://pmpk20.github.io/surveyQC/reference/qc_page_times_qualtrics.md)
reads Timing question page-submit columns instead. Direct long tables
require respondent_id, page and seconds, with optional words. With a
QSF, [`qc_run()`](https://pmpk20.github.io/surveyQC/reference/qc_run.md)
wraps
[`surveyBurden::parse_qsf()`](https://pmpk20.github.io/surveyBurden/reference/parse_qsf.html)
and counts full question stems, choice labels and grid answer labels for
question IDs joined by `+` in each page key. For single-choice lists of
eight or more options, the count is the stem plus the selected option
(list-adjusted rule); if the answer is unavailable, the median option
length is used. These are static display counts, not a reconstruction of
respondent-specific display logic or piped values. Supplied
`page_times$words` takes precedence.

## Choose grids before checking straightlining

Use attitude/agreement grids only. Frequency, mode-satisfaction and
“change since” items may legitimately have the same answer on every row.
Choose relevant batteries on substantive grounds; a straightline is a
signal to review, not proof of invalid answers.

## Optional text and platform signals

Unanswered, empty and whitespace-only text is excluded from junk, style
and answer-length percentiles. Common filler replies are excluded from
similarity, and duplicate comparisons require at least four normalised
words by default (`content = list(duplicate_min_words = 4)`). Short
praise is also excluded when it contains a complete normalised
`praise_phrases` phrase and is at most four words longer. Use
`content = list(praise_phrases = character())` to disable this rule.
Longer substantive answers remain eligible. An answered junk string
remains eligible for junk detection even if other questions were
skipped.

`Q_PrivateBrowserDetected` supplies private-browser flags. Device
clusters require all four columns `MetaInfo_Resolution`,
`MetaInfo_Operating System`, `MetaInfo_Browser`, `MetaInfo_Version`, a
source and start time. Five completes sharing the fingerprint within a
rolling 24-hour window are flagged; both limits are configurable in the
`identity` argument list. Missing fields disable clustering. Shared
devices, households and mobile networks are not proof of duplicate
people.

An optional offline IPv4 range table enables a strong hosting-IP signal.
The package ships no table and never downloads one:

``` r

ranges <- data.frame(start = "192.0.2.0", end = "192.0.2.255", is_hosting = TRUE)
qc_identity(sim$responses, asn_table = ranges)$flag_hosting_ip[1:5]
```

    ## [1] FALSE FALSE FALSE FALSE FALSE

``` r

# Or: qc_run(..., identity = list(asn_table = ranges))
```

Ranges are inclusive. IPv6 and invalid/unknown respondent addresses do
not flag; invalid range tables are rejected. A hosting range wins if
supplied ranges contradict each other. Table quality and freshness
remain the user’s responsibility.

Relative speed uses visible page seconds (`seconds - hidden_seconds`)
when hidden time is available and page medians within device. Negative
active time is clamped to zero and excluded from this index; missing
hidden time falls back to elapsed seconds. Reading speed and engagement
retain elapsed time. Repeated visits sum before scoring. These choices
can differ from other pipelines, so compare matching definitions before
interpreting differences in flag rates.

## Produce a local report

A single reporting call uses exactly the same flags and decisions as
[`qc_run()`](https://pmpk20.github.io/surveyQC/reference/qc_run.md):

``` r

report <- qc_report(
  sim$responses, output_dir = tempfile("panel-qc-"), columns = qc_columns(),
  grids = sim$grids, reversed = sim$reversed, open_text = sim$open_text,
  page_times = sim$page_times
)
```

    ## surveyQC report: 500 input, 479 retained; unweighted.

    ## Audit and flow PDFs plus private data/ledger files written locally. Review
    ## cases: 125.

``` r

report$weighting$status
```

    ## [1] "unweighted"

``` r

nrow(report$cleaned)
```

    ## [1] 479

``` r

report$flow[c("panel", "input", "keep", "review", "remove", "retained")]
```

    ##   panel input keep review remove retained
    ## 1   S01   178  126     44      8      170
    ## 2   S02   176  120     49      7      169
    ## 3   S03   146  108     32      6      140

This example is explicitly **unweighted**. No response model, population
target or constant weight column is silently inferred. Supply existing
weights or probabilities as an ID-keyed table in the `weighting`
argument; all retained IDs must match. Use `sample_margins` and
`population_margins` for optional calibration. Supplied weights are
preserved unless calibrated; probability-derived weights use
[`qc_weights()`](https://pmpk20.github.io/surveyQC/reference/qc_weights.md)
trimming and normalisation. Kish design effect and effective sample size
are recorded. Calibration problems raise an error rather than a success
claim.

The local files include retained data, an all-respondent ledger, a
one-page audit, a disposition-flow PDF, deterministic methods text, a
software citation and policy/cutoff registers. The methods text is
generated locally without an LLM; a companion citation is included only
if the caller supplies it. Numeric settings and overlapping flag counts
are filled from the actual run. The PDF source aliases are decoded in
the local source key. The PDFs do not contain respondent IDs.

Every input row occurs once in the private ledger, including keep cases,
with respondent_id, source, decision, reasons and every flag column. The
public audit shows remove and review by panel and contributing Timing,
Content and Platform/Identity family combinations, with no collapsing. A
separate per-flag table is labelled overlapping: a respondent can appear
in several rows. The methods paragraph is at most 150 words and refers
to threshold_register.csv. No ledger detail is dropped. The
source/decision totals and every displayed group must reconcile. Raw
diagnostic flags can be weak/inactive, so a reason string is not a count
of independent evidence.

The default review policy retains unresolved review cases with their
flags; it does not call them adjudicated clean.
`review_action = "exclude"` excludes them from the retained data while
preserving their review decision in the ledger. The flow counts raw
imported respondent rows: eligibility and completion are not inferred.

For a permanent report choose a fresh local, non-synchronised output
directory outside Git. Existing report artefacts are not overwritten.
Retained data, ledger, detailed working registers and source key are
private. Do not upload the whole report directory or return real
respondent files to an AI assistant. The one-page layout is tested at
1,500 respondents and nine sources; unusual audits that cannot fit at 9
pt error instead of silently truncating or creating more pages.
Practitioner timing and real-data comparison are follow-up evaluations,
not claims established by this reporting release.
