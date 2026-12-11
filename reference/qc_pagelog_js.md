# Get the Qualtrics PageLog header snippet

Get the Qualtrics PageLog header snippet

## Usage

``` r
qc_pagelog_js(clipboard = FALSE)
```

## Arguments

- clipboard:

  Copy to clipboard when TRUE; requires clipr.

## Value

JavaScript header as a single character string.

## Examples

``` r
nchar(qc_pagelog_js())
#> [1] 2171
```
