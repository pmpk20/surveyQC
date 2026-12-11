# Convert SurveyEngine display/submit timestamps to page times

Convert SurveyEngine display/submit timestamps to page times

## Usage

``` r
qc_page_times_surveyengine(timestamps, id = "RID")
```

## Arguments

- timestamps:

  Data frame containing paired PAGE_DISPLAY_n and PAGE_SUBMIT_n columns,
  measured in seconds since the session began. Numeric strings work.

- id:

  Respondent identifier column, default RID.

## Value

A tibble with respondent_id, page and seconds. Pages empty for every
respondent are omitted; incomplete pairs within a page retain missing
seconds. Negative or nonfinite elapsed times become missing, with a
message; unpaired columns are errors. These elapsed times do not measure
whether the browser tab was visible.

## Examples

``` r
d <- data.frame(RID = c("001", "002"), PAGE_DISPLAY_1 = c(0, 0),
                PAGE_SUBMIT_1 = c(20, 30))
qc_page_times_surveyengine(d)
#> # A tibble: 2 × 3
#>   respondent_id page   seconds
#>   <chr>         <chr>    <dbl>
#> 1 001           PAGE_1      20
#> 2 002           PAGE_1      30
```
