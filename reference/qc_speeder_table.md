# Compare speeder rules overall and by source

Compare speeder rules overall and by source

## Usage

``` r
qc_speeder_table(flags, responses = NULL, columns = qc_columns())
```

## Arguments

- flags:

  Timing flags, or a qc_run result.

- responses:

  Optional responses supplying source when absent from flags.

- columns:

  Column map for responses.

## Value

Tibble with source, rule, n, n_flagged and percent_flagged.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2", "case3"),
                duration_seconds = c(300, 600, 660), source = "example")
qc_speeder_table(qc_timing(d), responses = d)
#> # A tibble: 8 × 5
#>   source  rule                           n n_flagged percent_flagged
#>   <chr>   <chr>                      <int>     <int>           <dbl>
#> 1 overall flag_speeder_33pct_median      3         0             0  
#> 2 overall flag_speeder_48pct_median      3         0             0  
#> 3 overall flag_speeder_fastest_10pct     3         1            33.3
#> 4 overall flag_speeder_custom            3         0             0  
#> 5 example flag_speeder_33pct_median      3         0             0  
#> 6 example flag_speeder_48pct_median      3         0             0  
#> 7 example flag_speeder_fastest_10pct     3         1            33.3
#> 8 example flag_speeder_custom            3         0             0  
```
