# Check grid response consistency

Straightlining is flagged when a respondent straightlines at least
\`straightlining_share\` of the grids they answered (rounded up), and at
least \`straightlining_grids\` grids, or every supplied grid. With 3
grids this is 2 of 3; with 10 grids it is 5 of 10. Set
\`straightlining_share = 0\` for the fixed-count rule of v0.1.7 and
earlier. IRV and longstring thresholds are sample percentiles from the
build specification. Reverse items are paired in order with non-reversed
items; both responses above the scale midpoint count as inconsistent
agreement.

## Usage

``` r
qc_grids(
  responses,
  grids = list(),
  reversed = list(),
  straightlining_grids = 2,
  straightlining_share = 0.5,
  irv_percentile = 0.95,
  inconsistent_pairs = 2,
  longstring_percentile = 0.99,
  scale_range = NULL
)
```

## Arguments

- responses:

  Data frame with a canonical respondent_id column.

- grids:

  Named list of item-column vectors. The straightlining_only attribute
  from \[qc_setup()\] names inferred slider grids excluded from IRV,
  reverse-pair, longstring, Mahalanobis and between-respondent checks.

- reversed:

  Named list of reversed-item columns within each grid.

- straightlining_grids:

  Minimum number of straightlined grids (default 2).

- straightlining_share:

  Minimum share of answered grids that must be straightlined (default
  0.5).

- irv_percentile:

  IRV quantile threshold (default 0.95).

- inconsistent_pairs:

  Minimum inconsistent reverse pairs (default 2).

- longstring_percentile:

  Longstring quantile threshold (default 0.99).

- scale_range:

  Optional two-number response scale bounds; otherwise inferred from all
  grid answers.

## Value

Tibble of respondent identifiers, measures and logical flags.

## Details

Use attitude/agreement batteries only. Frequency grids, mode
satisfaction and change-since items can legitimately have identical
answers across rows. Select grids on substantive grounds before
examining flags.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2", "case3"),
                item_1 = c(1, 2, 3), item_2 = c(1, 3, 4), item_3 = c(1, 4, 5))
qc_grids(d, grids = list(attitude = c("item_1", "item_2", "item_3")))
#> # A tibble: 3 × 9
#>   respondent_id straightlining_count grid_irv inconsistent_pair_count
#>   <chr>                        <int>    <dbl>                   <int>
#> 1 case1                            1        0                       0
#> 2 case2                            0        1                       0
#> 3 case3                            0        1                       0
#> # ℹ 5 more variables: longest_string <dbl>, mahalanobis_distance <dbl>,
#> #   flag_longstring <lgl>, flag_random_responding <lgl>,
#> #   flag_straightlining <lgl>
```
