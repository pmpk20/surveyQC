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

## Details

Paste the snippet into the Qualtrics survey header (Look & Feel \>
General \> Header, source view) and add an embedded-data field named
PageLog at the top of the Survey Flow. Version 3 records, per page:
time, hidden time, clicks, answer changes, time to first click, mouse
movement (samples, direction changes, peak speed), the pointer type, and
events created by script. Nothing is sent anywhere except the PageLog
field of the response.

## Examples

``` r
nchar(qc_pagelog_js())
#> [1] 4079
```
