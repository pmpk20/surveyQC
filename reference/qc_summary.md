# Summarise flags and decisions by fieldwork group

Summarise flags and decisions by fieldwork group

## Usage

``` r
qc_summary(flags, grids = list(), variance_threshold = 2)

# S3 method for class 'qc_summary'
print(x, ...)
```

## Arguments

- flags:

  Response-level output from qc_run, or a data frame with decisions.

- grids:

  Named list of grid columns for variance checks.

- variance_threshold:

  Number of between-group standard deviations.

- x:

  An object returned by qc_summary().

- ...:

  Additional printing arguments.

## Value

A tibble with group rates; variance checks are in its variance_check
attribute.

The print method returns its input invisibly.

## Examples

``` r
flags <- data.frame(source = "example", device = "desktop",
                    decision = c("keep", "review"), flag_example = c(FALSE, TRUE))
qc_summary(flags)
#> Survey QC: 1 fieldwork groups, 2 responses.
#> # A tibble: 1 × 8
#>   source  device  day       n flag_example rate_keep rate_review rate_remove
#> * <chr>   <chr>   <chr> <int>        <dbl>     <dbl>       <dbl>       <dbl>
#> 1 example desktop NA        2          0.5       0.5         0.5           0
```
