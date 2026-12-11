# Combine quality signals into decisions

Combine quality signals into decisions

## Usage

``` r
qc_decide(
  flags,
  speeder_rule = "48pct_median",
  remove_families = 2,
  review_flags = 1,
  duplicate_respondent_strong = isTRUE(attr(flags, "duplicate_respondent_strong"))
)
```

## Arguments

- flags:

  Data frame of quality flags.

- speeder_rule:

  Speeder suffix: 48pct_median (default), 33pct_median, custom, or
  fastest\_\<p\>pct matching the timing flag.

- remove_families:

  Minimum flagged families for removal.

- review_flags:

  Minimum substantive flags within a family for review (default 1 since
  v0.1.1). Weak night/AI flags cannot trigger review alone. Slider
  straightlining (flag_straightlining_slider) triggers review only and
  never counts towards removal.

- duplicate_respondent_strong:

  Whether Qualtrics duplicate-respondent is strong; defaults to the
  qc_identity attribute, otherwise FALSE.

## Value

Input with decision and reasons columns.

## Details

A lone weak signal is ignored. Weak Platform/Identity evidence has three
groups: same device (shared IP OR duplicate respondent OR ballot-box
cookie), private browser, and device cluster. At least two different
groups count as one platform signal. Underlying same-device reporting
flags never count independently. Alongside a strong signal, weak groups
count individually. The duplicate-respondent strong override upgrades
the same-device group rather than counting it twice. When
flag_same_device is absent, it is derived from the underlying columns.

## Examples

``` r
flags <- data.frame(flag_speeder_48pct_median = c(FALSE, TRUE))
qc_decide(flags)[c("decision", "reasons")]
#> # A tibble: 2 × 2
#>   decision reasons                    
#>   <chr>    <chr>                      
#> 1 keep     ""                         
#> 2 review   "flag_speeder_48pct_median"
```
