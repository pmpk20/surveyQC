# Parse the PageLog embedded-data field

Parse the PageLog embedded-data field

## Usage

``` r
qc_page_times_pagelog(
  responses,
  columns = qc_columns_qualtrics(),
  log_column = "PageLog"
)
```

## Arguments

- responses:

  Response data frame.

- columns:

  Column map.

- log_column:

  Embedded-data column name.

## Value

Long tibble with page, seconds, sequence, question_ids, hidden_seconds,
direction, clicks, changes, first_click_seconds, loop and
question_count. Supports v1 and v2 logs.

## Examples

``` r
d <- data.frame(ResponseId = "case1",
                PageLog = "1:QID1:12:0:n:2:1:3|2:QID2:20:2:n:1:1:4")
qc_page_times_pagelog(d)
#> # A tibble: 2 × 12
#>   respondent_id page  seconds sequence question_ids hidden_seconds direction
#>   <chr>         <chr>   <dbl>    <int> <chr>                 <dbl> <chr>    
#> 1 case1         QID1       12        1 QID1                      0 n        
#> 2 case1         QID2       20        2 QID2                      2 n        
#> # ℹ 5 more variables: clicks <int>, changes <int>, first_click_seconds <dbl>,
#> #   loop <int>, question_count <int>
```
