# Read Qualtrics Timing page-submit columns

Read Qualtrics Timing page-submit columns

## Usage

``` r
qc_page_times_qualtrics(
  responses,
  columns = qc_columns_qualtrics(),
  timing_columns = qc_timing_columns(names(responses))
)
```

## Arguments

- responses:

  Response data frame.

- columns:

  Column map.

- timing_columns:

  Timing columns; defaults to case-insensitive page_submit, Page Submit
  or page.submit suffixes.

## Value

Long tibble with respondent_id, page and seconds.

## Examples

``` r
d <- data.frame(ResponseId = c("case1", "case2"),
                Q1_page_submit = c(12, 20))
qc_page_times_qualtrics(d)
#> # A tibble: 2 × 3
#>   respondent_id page  seconds
#>   <chr>         <chr>   <dbl>
#> 1 case1         Q1         12
#> 2 case2         Q1         20
```
