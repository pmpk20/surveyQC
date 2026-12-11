# Map response columns to standard roles

Map response columns to standard roles

## Usage

``` r
qc_columns(
  respondent_id = "respondent_id",
  duration_seconds = "duration_seconds",
  start_time = "start_time",
  source = "source",
  device = "device",
  ip_address = "ip_address",
  latitude = "latitude",
  longitude = "longitude"
)
```

## Arguments

- respondent_id, duration_seconds, start_time, source, device,
  ip_address, latitude, longitude:

  Column names, or NULL for unavailable roles.

## Value

A named list of column names.

## Examples

``` r
qc_columns(respondent_id = "case_id", duration_seconds = "elapsed")
#> $respondent_id
#> [1] "case_id"
#> 
#> $duration_seconds
#> [1] "elapsed"
#> 
#> $start_time
#> [1] "start_time"
#> 
#> $source
#> [1] "source"
#> 
#> $device
#> [1] "device"
#> 
#> $ip_address
#> [1] "ip_address"
#> 
#> $latitude
#> [1] "latitude"
#> 
#> $longitude
#> [1] "longitude"
#> 
```
