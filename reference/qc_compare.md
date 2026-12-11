# Compare respondents using local survey evidence

Comparative flags are contextual, never independent removal votes. No
IP, network, VPN or external lookup is used. A matched device is not a
person.

## Usage

``` r
qc_compare(
  responses,
  grids = list(),
  open_text = character(),
  batch = "source",
  match_on = c("MetaInfo_Resolution", "MetaInfo_Operating System", "MetaInfo_Browser",
    "MetaInfo_Version"),
  exclude_pairs = NULL,
  previous = NULL,
  links = NULL,
  stable = character(),
  minimum_batch = 20,
  concentration = 0.8,
  excess = 0.35,
  arrival_hours = 24,
  min_shared = 20,
  agreement = 0.95,
  null_pairs = 1000,
  null_quantile = 0.99,
  max_pairs = 50000,
  max_group = 10,
  phrase_words = 3,
  phrase_fraction = 0.1
)
```

## Arguments

- responses:

  Standardised response data with unique respondent_id.

- grids, open_text:

  Declared comparable grid columns and open-text fields.

- batch:

  Batch/source column, NULL disables batch checks.

- match_on:

  Complete, exactly matching device/linkage columns for pair candidates.
  IP/network fields are rejected. NULL disables pair checks.

- exclude_pairs:

  Optional local two-column respondent_id/other_id table of known
  household/referral pairs. Excluded pairs never trigger pair flags.

- previous:

  Optional previous-wave data; no automatic linkage is inferred.

- links:

  Explicit respondent_id/previous_id mapping, one link per current
  respondent. Previous IDs must be unique. Partial linkage is allowed.

- stable:

  Named character vector current-field = previous-field. Use only fields
  you explicitly expect to be stable; change is not evidence of fraud.

- minimum_batch:

  Minimum batch and comparison-group sizes.

- concentration:

  Minimum batch proportion for a concentration signal.

- excess:

  Minimum excess proportion against all other batches.

- arrival_hours:

  Arrival concentration window and device candidate start gap.

- min_shared:

  Minimum answered grid items for a pair comparison.

- agreement:

  Minimum answer agreement; also must exceed the empirical null
  quantile. This is not an estimated probability of duplicate identity.

- null_pairs:

  Maximum deterministic, seeded reference-pair sample size.

- null_quantile:

  Reference agreement quantile, default .99.

- max_pairs:

  Candidate-pair cap. Truncation warns and is recorded in coverage.

- max_group:

  Maximum complete fingerprint/linkage group size (default 10). Larger
  groups are skipped before enumerating any pairs; coverage records
  them.

- phrase_words:

  Shared phrase length, at least three words.

- phrase_fraction:

  Maximum fraction of answered respondents sharing a phrase. The
  respondent flag requires wording shared within an eligible matched
  pair. Filler/short answers are excluded. Global word/phrase tables
  remain descriptive; shared wording is not AI detection.

## Value

List: flags (one row per case), pairs, batches, waves, phrases, coverage
and null_reference. All are private local evidence tables.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2", "case3"),
                device_key = c("device1", "device1", "device2"),
                start_time = as.POSIXct("2026-01-01 12:00:00", tz = "UTC") + c(0, 30, 600),
                duration_seconds = 120, item_1 = c(1, 1, 3), item_2 = c(2, 2, 4))
evidence <- qc_compare(d, grids = list(attitude = c("item_1", "item_2")),
                       batch = NULL, match_on = "device_key", min_shared = 2)
evidence$pairs
#> # A tibble: 1 × 12
#>   respondent_id other_id shared agreement reference_cutoff null_tail
#>   <chr>         <chr>     <dbl>     <dbl>            <dbl>     <dbl>
#> 1 case1         case2         2         1                1     0.341
#> # ℹ 6 more variables: overlap_seconds <dbl>, end_basis <chr>, excluded <lgl>,
#> #   duplicate_candidate <lgl>, shared_phrase <lgl>, overlap_phrase <lgl>
```
