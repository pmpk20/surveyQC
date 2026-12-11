# Find respondents with matching closed responses

Find respondents with matching closed responses

## Usage

``` r
qc_patterning(responses, grids = list(), agreement = 0.95, min_shared = 20)
```

## Arguments

- responses:

  Responses with standard respondent_id column.

- grids:

  Named list of closed-item column vectors.

- agreement:

  Minimum agreement proportion; default 0.95 (SurveyEngine).

- min_shared:

  Minimum jointly answered items; default 20 (SurveyEngine).

## Value

Tibble containing maximum agreement, matching-pair count and a flag.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2", "case3"),
                item_1 = c(1, 1, 3), item_2 = c(2, 2, 4))
qc_patterning(d, grids = list(attitude = c("item_1", "item_2")), min_shared = 2)
#> # A tibble: 3 × 4
#>   respondent_id maximum_closed_agreement matching_response_count flag_patterning
#>   <chr>                            <dbl>                   <int> <lgl>          
#> 1 case1                                1                       1 TRUE           
#> 2 case2                                1                       1 TRUE           
#> 3 case3                                0                       0 FALSE          
```
