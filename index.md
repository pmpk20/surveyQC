# surveyQC

[![R-CMD-check](https://github.com/pmpk20/surveyQC/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pmpk20/surveyQC/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![ORCID](https://img.shields.io/badge/ORCID-0000--0001--8550--466X-A6CE39?logo=orcid)](https://orcid.org/0000-0001-8550-466X)

surveyQC (survey Quality Control) is an R package that finds the
responses in an online survey that need a second look. You give it a
survey export, and it checks every respondent for speeding,
straightlining, junk or copied text, duplicate and automated
participation, and the platform’s own fraud signals. It then sorts each
respondent into **keep**, **review** or **remove**, explains every
decision in plain language, and writes an audit, a participant-flow
chart and a methods paragraph you can put in a paper.

Most data cleaning in online surveys rests on single rules, such as
“drop the fastest 10%” or “drop anyone who failed an attention check”.
Each rule on its own catches real people: the fast reader, the person
who genuinely agrees with every statement, the respondent who honestly
types “no further comments”. surveyQC does not remove anyone on one kind
of evidence. A respondent is removed only when independent kinds of
evidence agree, for example answering implausibly fast **and** giving
copied text. One kind of evidence sends the case to review, where a
person decides.

Everything runs on your own computer. No responses are sent anywhere,
and the reports keep respondent IDs in a private file, separate from the
shareable audit.

## Why this matters now

AI agents can now take online surveys from start to finish. [Westwood
(2025, *PNAS*)](https://doi.org/10.1073/pnas.2518075122) built one that
passed standard attention checks and wrote convincing human answers.
[Prolific (Gordon,
2026)](https://www.prolific.com/resources/authenticity-checks-how-we-tested-the-most-accurate-method-for-identifying-agentic-ai)
then raced five agents against 125 people on one Qualtrics survey. Its
proprietary check caught every agent, but that check only covers people
recruited through Prolific. Among the open methods, mouse tracking
caught 94% of agents while passing 96% of people, and reCAPTCHA with a
0.9 cut-off caught 96% while passing 93%. Attention checks caught only
32% of agents. surveyQC brings the open methods to any survey, from any
panel.

## A worked example

The package can simulate a survey with known problems planted in it.
Here are 500 synthetic respondents: 380 genuine, 20 bots, and 20 each of
speeders, straightliners, random responders, duplicated text and junk
text.

``` r

library(surveyQC)

sim <- qc_simulate(seed = 1)
report <- qc_report(sim$responses, output_dir = tempfile("qc-"),
                    columns = qc_columns(), grids = sim$grids, reversed = sim$reversed,
                    open_text = sim$open_text, page_times = sim$page_times)
```

| Planted type      | keep | review | remove |
|-------------------|-----:|-------:|-------:|
| genuine           |  353 |     26 |      1 |
| bot               |    0 |      0 |     20 |
| speeder           |    1 |     19 |      0 |
| straightliner     |    0 |     20 |      0 |
| random responding |    0 |     20 |      0 |
| duplicated text   |    0 |     20 |      0 |
| junk text         |    0 |     20 |      0 |

All 20 bots are removed, because several kinds of evidence point the
same way. The single-problem respondents go to review rather than
removal, because one kind of evidence is not enough. 1 of 380 genuine
respondents is removed. Each decision comes with its reasons:

    remove: 2 substantive evidence families; 0 comparative flags. Removal rule met.
    Observed flags: reading speed; private browser; shared ip; same device.

and the report writes a methods paragraph to match:

> Offline quality checks used surveyQC 0.4.3 (King, 2026). Of 500 input
> responses, 354 were kept, 125 required review and 21 were removed.
> Available checks covered timing, content, platform/identity. Removal
> required 2 evidence families or a strong platform flag with another
> effective signal; otherwise 1 within-family signal triggered review,
> subject to weak-signal safeguards. …

These are synthetic data, so they show how the rules behave, not how
accurate they are on a real survey (see [Limitations](#limitations)).

## Installation

Install the development version from GitHub.

``` r

# install.packages("pak")
pak::pak("pmpk20/surveyQC")

# or, with remotes
# install.packages("remotes")
remotes::install_github("pmpk20/surveyQC")
```

Loading the package with
[`library(surveyQC)`](https://github.com/pmpk20/surveyQC) prints:

``` text
  surveyQC 0.4.3   survey Quality Control
  [ ][x][ ][ ]  (+) keep
  [x][x][x][x]  (?) review
  [ ][ ][ ][x]  (x) remove

Transparent Quality Checks for Online Survey Data
Docs: https://pmpk20.github.io/surveyQC/

Please cite: King P (2026). surveyQC: Transparent Quality Checks for
Online Survey Data. R package version 0.4.3,
https://github.com/pmpk20/surveyQC.
Use citation("surveyQC") for BibTeX.
```

surveyQC depends on `data.table`, `tibble`, `cli`, `careless` and
`survey`. Optional extras: - `surveyBurden` reads Qualtrics survey files
(`.qsf`); - `qualtRics` reads Qualtrics exports; - `readxl` reads Excel
exports; - `lutz` gives each respondent’s time zone from their
coordinates.

## Quick start with a Qualtrics survey

Two calls.
[`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md)
reads the export and the survey file and **proposes** which questions
are attitude grids, which are open text and which columns hold timings,
device and fraud scores. It prints that proposal for you to check.
[`qc_report()`](https://pmpk20.github.io/surveyQC/reference/qc_report.md)
runs the checks and writes the report.

``` r

cfg <- qc_setup("export.csv", qsf = "survey.qsf", source = "panel")
report <- qc_report(cfg, "qc-report")
```

Read the printed proposal before running the report. It tells you, for
example, that a frequency grid was left out of the straightlining check,
or that a free-text “Other, please specify” field was not treated as
open text. Anything it got wrong you can correct with `grids =`,
`open_text =`, `reversed =` or `columns =`.

To add a location check, give the study area:

``` r

report <- qc_report(cfg, "qc-report",
  identity = list(bounding_box = c(latitude_min = 49.9, latitude_max = 60.9,
                                   longitude_min = -8.6, longitude_max = 1.8)))
```

## Surveys from other platforms

Any CSV, RDS or Excel export works. Tell surveyQC which columns hold the
respondent ID, duration and so on, and give a numeric coding for any
text answer scale.

``` r

cfg <- qc_setup("panel.csv",
                columns = qc_columns(respondent_id = "case_id", duration_seconds = "duration"),
                labels = c(Low = 1, Medium = 2, High = 3))
report <- qc_report(cfg, "qc-report")
```

SurveyEngine page timestamps (`PAGE_DISPLAY_n` / `PAGE_SUBMIT_n`) are
recognised automatically.

## Where to start

| What you have | Start with | What you get |
|----|----|----|
| A Qualtrics export and its `.qsf` | `qc_setup(export, qsf)` then [`qc_report()`](https://pmpk20.github.io/surveyQC/reference/qc_report.md) | proposed inputs, then the full report |
| An export from any platform | `qc_setup(export, columns = qc_columns(...))` | the same, with columns you name |
| Your own prepared data frame | `qc_run(data, columns, grids, open_text, ...)` | flags and decisions, without writing files |
| Two waves of a panel | `qc_run(cfg, comparison = list(previous, links, stable))` | contradictions in answers that should not change |
| Only flags from your own pipeline | `qc_decide(flags)` | keep / review / remove under the same rule |
| No data yet | [`qc_simulate()`](https://pmpk20.github.io/surveyQC/reference/qc_simulate.md) | a synthetic survey to try everything on |
| A Qualtrics survey before fieldwork | [`qc_pagelog_js()`](https://pmpk20.github.io/surveyQC/reference/qc_pagelog_js.md) | a page-timer and mouse-tracking script to paste into the survey header |

[`vignette("checking-a-panel-wave")`](https://pmpk20.github.io/surveyQC/articles/checking-a-panel-wave.md)
walks through a complete wave.
[`vignette("setup-and-comparison-details")`](https://pmpk20.github.io/surveyQC/articles/setup-and-comparison-details.md)
documents every rule
[`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md)
and the comparisons use.

## Recommendations for catching AI agents

**1. Record behaviour during fieldwork, because it cannot be added
afterwards.** Paste the PageLog script into your Qualtrics survey header
before launch, and add an embedded-data field named `PageLog` at the top
of the Survey Flow. The script is
[`inst/js/pagelog_header.html`](https://github.com/pmpk20/surveyQC/blob/HEAD/inst/js/pagelog_header.html),
or run:

``` r

qc_pagelog_js(clipboard = TRUE)
```

For every page it records time on the page, time with the tab hidden,
clicks, answer changes, mouse movement (how often the mouse moved, how
often it changed direction and its top speed), whether a mouse or a
touch screen was used, and any clicks or key presses created by a script
rather than a person. Nothing is sent anywhere except the response’s own
`PageLog` field.

**2. Judge mouse movement against the survey, not a fixed number.**
There is no universal count of mouse movements that marks a bot: a long
page needs more movement than a short one. surveyQC therefore treats
mouse movement like speeding. Each page is compared with its own median
among respondents who used a mouse, and a respondent is flagged when
their typical page has fewer than a third of the median movements
(`mouse_rule = "fraction"`, the default). Alternatively,
`mouse_rule = "fewest"` flags the 10% with the least movement. People on
phones and tablets have no mouse, so this check never flags them.

``` r

pt <- qc_page_times_pagelog(export)   # reads PageLog v1, v2 and v3
flags <- qc_timing(export, page_times = pt, mouse_rule = "fraction", mouse_fraction = 1/3)
```

The same logic applies to how quickly someone first clicks on a page:
people read before they answer, while agents often click almost at once.
`flag_fast_first_click` marks respondents whose typical page gets its
first click in under a third of that page’s median time, with medians by
device. It works with older PageLog logs too. On one UK panel wave it
caught 6 of 20 AI-written responses while flagging 1.2% of desktop and
5.7% of mobile respondents who passed quality control.

A sparse-mouse or fast-first-click flag counts as timing and behaviour
evidence. On its own it sends a respondent to review. Together with
evidence from another family, it removes them.

**3. Do not rely on attention checks to catch AI.** Attention checks
were built to catch bored people. Agents follow instructions well, so
most pass. surveyQC keeps attention checks as evidence of inattention
only.

**4. Keep the reCAPTCHA cut-off at 0.5 unless your own data support a
stricter one.** Prolific found a 0.9 cut-off worked well on its own
platform. We checked it on two waves of a UK panel survey recruited
through eight panel suppliers. A 0.9 cut-off would have flagged 9.2%
(437 of 4,758) of respondents who passed quality control in wave 1 and
4.7% (62 of 1,314) in wave 2, yet it caught only 4 of 20 AI-written
responses identified by other evidence. The default therefore stays at
0.5 (`recaptcha_min`). Qualtrics stores scores as rounded floating-point
numbers (0.9 arrives as 0.8999999761), and surveyQC rounds them to two
decimals before comparing, so a stricter cut-off behaves as written.

## How decisions are made

``` mermaid
flowchart LR
    exp["Survey export<br>(+ .qsf)"] --> setup["qc_setup()<br>proposes inputs"]
    setup --> checks["Checks, grouped into<br>three kinds of evidence"]
    checks --> rule{"How many kinds<br>agree?"}
    rule -->|"none"| keep["keep"]
    rule -->|"one"| review["review"]
    rule -->|"two or more"| remove["remove"]
    keep --> out["audit, flow chart,<br>methods text, private ledger"]
    review --> out
    remove --> out
```

Every check belongs to one of three kinds of evidence:

| Kind | Checks | Needs |
|----|----|----|
| **Timing and behaviour** | speeding against the median and fastest share; speed relative to others on the same page; reading speed; engagement across pages; sparse mouse movement and fast first clicks relative to others on the same page | duration; page times for the page-level checks; PageLog v3 for mouse movement |
| **Content** | straightlining; long identical strings; random responding; response patterns repeated across people; junk, duplicated and AI-style open text | attitude grids; open-text fields |
| **Platform and identity** | reCAPTCHA and RelevantID scores; duplicate-respondent and ballot-box flags; private browsing; shared IP or device; location outside the study area | the platform’s fraud fields; IP and coordinates |

- **One kind** sends a respondent to review. **Two or more kinds**
  remove them.
- A strong platform signal (for example a failed reCAPTCHA) removes a
  respondent when one other signal agrees.
- **Weak signals cannot act alone:** a night-time start, AI-style
  wording, or a single device match. Nor can comparisons across
  respondents, such as two people answering suspiciously alike; these
  can trigger review, never removal.
- **Correlated flags count once.** Three speeding rules firing together
  are still one kind of evidence.
- **Checks switch off when they would mislead,** with a note in the
  report: no page times, an anonymised IP column, an unknown time zone.

## What you get

[`qc_report()`](https://pmpk20.github.io/surveyQC/reference/qc_report.md)
writes one folder:

| File | What it is | Share it? |
|----|----|----|
| `audit.pdf` | one page of counts by panel and evidence combination | yes |
| `flow.pdf` | participant-flow chart from input to retained sample | yes |
| `methods.txt`, `citation.bib` | a methods paragraph of at most 150 words, and references | yes |
| `threshold_register.csv` and other registers | every setting used | yes |
| `retained_data.csv` | your data minus removed respondents | as your data allow |
| `PRIVATE_respondent_ledger.csv` | every respondent’s decision and exact reasons | no |
| `annotated_data.csv` | all rows with every flag | no |

Review cases are kept, with their flags, until you decide.
`review_action = "exclude"` drops them instead.

## Limitations

- **Validated on synthetic data, not on real surveys with known
  answers.** On a public set of 100 known AI-agent interviews, the
  default settings sent 69 to review and removed none. Capable agents
  can look like careful people. The interviews come from [Martherus et
  al. (2025)](https://doi.org/10.29115/SP-2025-0016).
- **Proposals are guesses.**
  [`qc_setup()`](https://pmpk20.github.io/surveyQC/reference/qc_setup.md)
  guesses grids and open text from names and answers. Counts,
  frequencies, times and satisfaction scales can look like attitude
  grids. Always read the proposal.
- **A removal is a decision under a stated rule, not proof of fraud.** A
  keep is not a verification.
- **Checks depend on what the export contains.** Without page times,
  device or IP fields, those checks cannot run. Without two kinds of
  evidence, nobody can be removed.
- **Some checks need care with particular groups,** for example fast
  readers, people sharing a household connection, or respondents writing
  in a second language. The report names the flags behind every decision
  so these can be reviewed.

## Related packages

[surveyBurden](https://github.com/pmpk20/surveyBurden) measures how much
work a survey asks of respondents before it goes into the field.
surveyQC checks the responses that come back.

## Contributing

Bug reports, questions and pull requests are welcome through [GitHub
issues](https://github.com/pmpk20/surveyQC/issues). surveyQC is an
independent project, separate from Qualtrics, SurveyEngine and every
other survey platform.

Read the [contribution
guide](https://github.com/pmpk20/surveyQC/blob/HEAD/.github/CONTRIBUTING.md)
and [Code of
Conduct](https://pmpk20.github.io/surveyQC/CODE_OF_CONDUCT.md) before
contributing. Use synthetic examples and never share real respondent
data.

## Citation

Run `citation("surveyQC")`, or see
[`CITATION.cff`](https://github.com/pmpk20/surveyQC/blob/HEAD/CITATION.cff).

## Licence

MIT. Peter King, Institute for Transport Studies, University of Leeds.
