# Check response timing and page engagement

Check response timing and page engagement

## Usage

``` r
qc_timing(
  responses,
  columns = qc_columns(),
  page_times = NULL,
  by = c("source", "device"),
  fastest_percent = 10,
  custom_fraction = NULL,
  minimum_seconds = NULL,
  relative_threshold = 2,
  reading_threshold = 1000,
  reading_mean = 300,
  reading_sd = 100,
  reading_z = 2,
  minimum_words = 20,
  minimum_pages = 5,
  engagement_threshold = 0,
  night_hours = 1:5,
  mouse_rule = c("fraction", "fewest"),
  mouse_fraction = 1/3,
  mouse_fewest_percent = 10,
  mouse_minimum_pages = 3,
  first_click_fraction = 1/3,
  first_click_minimum_pages = 3
)
```

## Arguments

- responses:

  Response data frame.

- columns:

  Column map from \[qc_columns()\].

- page_times:

  Optional long page table with respondent_id, page, seconds and words.

- by:

  Standard roles used for within-group duration medians.

- fastest_percent:

  Percentage flagged by the rank rule (default 10).

- custom_fraction, minimum_seconds:

  Optional custom fraction of median and absolute minimum; either rule
  can flag.

- relative_threshold:

  Relative speed threshold, default 2 (Leiner, 2019).

- reading_threshold, reading_mean, reading_sd, reading_z:

  Reading speed parameters: 1000 words/minute, reference mean 300, SD
  100, z threshold 2 (SurveyEngine methods).

- minimum_words, minimum_pages:

  Minimum words for reading speed and pages for engagement slope.

- engagement_threshold:

  Maximum slope flagged, default zero (SurveyEngine).

- night_hours:

  Inclusive local start hours, default 1 through 5.

- mouse_rule:

  Mouse check rule: "fraction" (default) flags respondents whose typical
  page has fewer mouse movements than mouse_fraction of that page's
  median; "fewest" flags the mouse_fewest_percent of respondents with
  the fewest movements relative to each page's median.

- mouse_fraction, mouse_fewest_percent:

  Mouse thresholds: default one third of the page median, or the fewest
  10 percent.

- mouse_minimum_pages:

  Minimum mouse-recorded pages before a respondent can be flagged,
  default 3.

- first_click_fraction, first_click_minimum_pages:

  Fast-first-click check: flag respondents whose typical page gets its
  first click in less than this fraction of the page's median time to
  first click (default one third, as for the mouse and speeding checks),
  over at least this many pages (default 3). On one UK panel wave this
  flagged 1.2 percent of retained desktop and 5.7 percent of retained
  mobile respondents, and 6 of 20 AI-written responses; 0.4 flagged 2.1
  percent, 7.6 percent and 11 of 20.

## Value

Tibble with respondent IDs, measures and flags. Missing inputs disable
checks. With PageLog v3 page times (mouse_moves and pointer columns),
mouse_relative_moves and flag_mouse_sparse are added. With PageLog v2 or
v3 page times (first_click_seconds), first_click_relative and
flag_fast_first_click are added.

## Details

Duration fractions are configurable package defaults. Fastest-rank ties
are broken by input order. The fastest-rank flag is named
flag_speeder_fastest\_\<p\>pct using fastest_percent (including decimal
percentages). Repeated visits are summed. Relative speed uses seconds
minus hidden_seconds (clamped at zero), with page medians by device.
Missing hidden time falls back to elapsed time; zero active time is
excluded from relative speed. Reading and engagement retain elapsed
seconds. Engagement uses centred OLS with an intercept; constant elapsed
page times give an exact zero slope. Local hours use the time zone of
start_time (UTC for character values), unless a local_start_hour column
from \[qc_setup()\] is present. The mouse check works like relative
speed: there is no universal number of movements, so each page is
compared with its own median among respondents who used a mouse on it.
Repeated visits are summed. A respondent's measure is the median, over
their mouse pages, of their movements divided by the page median (pages
whose median is zero are skipped). Pages with no mouse seen (touch
screens) are left out, so phone and tablet respondents are never flagged
by this check. Agents that drive a browser by script typically make a
handful of straight movements per page, while people make dozens
(Gordon, 2026, Prolific). The fast-first-click check works the same way
on the time from page load to the first click, with page medians by
device; the first visit to a page is used. People read before they
answer; agents often click almost at once.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2", "case3"),
                duration_seconds = c(300, 600, 660))
qc_timing(d)
#> # A tibble: 3 × 17
#>   respondent_id duration_seconds duration_group_median_…¹ flag_speeder_33pct_m…²
#>   <chr>                    <dbl>                    <dbl> <lgl>                 
#> 1 case1                      300                      600 FALSE                 
#> 2 case2                      600                      600 FALSE                 
#> 3 case3                      660                      600 FALSE                 
#> # ℹ abbreviated names: ¹​duration_group_median_seconds,
#> #   ²​flag_speeder_33pct_median
#> # ℹ 13 more variables: flag_speeder_48pct_median <lgl>,
#> #   flag_speeder_fastest_10pct <lgl>, flag_speeder_custom <lgl>,
#> #   relative_speed_index <dbl>, reading_words_per_minute <dbl>,
#> #   reading_speed_z <dbl>, page_engagement_slope <dbl>,
#> #   flag_relative_speed <lgl>, flag_reading_speed <lgl>, …
```
