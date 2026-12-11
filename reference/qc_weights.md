# Compute response-probability weights and optional raking

Compute response-probability weights and optional raking

## Usage

``` r
qc_weights(
  probability,
  respondent_id = seq_along(probability),
  trim = c(0.01, 0.99),
  data = NULL,
  sample_margins = NULL,
  population_margins = NULL
)
```

## Arguments

- probability:

  Numeric response probabilities in (0, 1\].

- respondent_id:

  Respondent identifiers, default row numbers.

- trim:

  Lower and upper trimming quantiles; default first and ninety-ninth
  percentiles.

- data:

  Optional data frame for raking variables, aligned to probability.

- sample_margins, population_margins:

  Optional lists passed to survey::rake.

## Value

List with a weights tibble and a summary tibble containing Kish design
effect and effective sample size.

## Examples

``` r
qc_weights(c(0.5, 0.8, 1))$summary
#> # A tibble: 1 × 2
#>   kish_design_effect effective_sample_size
#>                <dbl>                 <dbl>
#> 1               1.09                  2.76
```
