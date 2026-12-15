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
direction, clicks, changes, first_click_seconds, mouse_moves,
mouse_turns, mouse_peak_speed, pointer, untrusted_events, loop and
question_count. Supports v1, v2 and v3 logs; fields a log does not
record are NA. pointer is m (mouse), t (touch or pen only) or n (none).

## Examples

``` r
d <- data.frame(ResponseId = "case1",
                PageLog = "1:QID1:12:0:n:2:1:3|2:QID2:20:2:n:1:1:4")
qc_page_times_pagelog(d)
#> # A tibble: 2 × 17
#>   respondent_id page  seconds sequence question_ids hidden_seconds direction
#>   <chr>         <chr>   <dbl>    <int> <chr>                 <dbl> <chr>    
#> 1 case1         QID1       12        1 QID1                      0 n        
#> 2 case1         QID2       20        2 QID2                      2 n        
#> # ℹ 10 more variables: clicks <int>, changes <int>, first_click_seconds <dbl>,
#> #   mouse_moves <int>, mouse_turns <int>, mouse_peak_speed <dbl>,
#> #   pointer <chr>, untrusted_events <int>, loop <int>, question_count <int>
```
