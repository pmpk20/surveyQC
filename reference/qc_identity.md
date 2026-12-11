# Check platform fraud and identity signals

Check platform fraud and identity signals

## Usage

``` r
qc_identity(
  responses,
  bounding_box = NULL,
  recaptcha_min = 0.5,
  duplicate_score_min = 75,
  fraud_score_min = 30,
  shared_ip_min = 2,
  duplicate_respondent_strong = FALSE,
  device_cluster_min = 5,
  device_cluster_hours = 24,
  asn_table = NULL
)
```

## Arguments

- responses:

  Responses with standard column names.

- bounding_box:

  Optional named numeric vector with latitude_min, latitude_max,
  longitude_min and longitude_max.

- recaptcha_min:

  Minimum acceptable reCAPTCHA score; default 0.5 (Qualtrics).

- duplicate_score_min:

  RelevantID duplicate threshold; default 75 (Qualtrics).

- fraud_score_min:

  RelevantID fraud threshold; default 30 (Qualtrics).

- shared_ip_min:

  Minimum completes sharing an IP; default 2.

- duplicate_respondent_strong:

  Whether Q_DuplicateRespondent is a strong signal rather than weak
  (default FALSE). The setting is attached to the result for qc_decide.

- device_cluster_min:

  Minimum complete matching device fingerprints within source (default
  5).

- device_cluster_hours:

  Maximum span in hours for a qualifying device cluster (default 24).

- asn_table:

  Optional offline data frame of IPv4 start/end ranges and logical
  is_hosting. No table is shipped or downloaded; IPv6 and unknown
  addresses do not flag.

## Value

Tibble of respondent IDs, measures and flags. Input rows are treated as
completes. flag_same_device combines shared IP, duplicate respondent and
ballot-box cookie; the underlying flags remain for reporting only.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2"),
                Q_RecaptchaScore = c(0.2, 0.9))
qc_identity(d)[c("respondent_id", "flag_recaptcha")]
#> # A tibble: 2 × 2
#>   respondent_id flag_recaptcha
#>   <chr>         <lgl>         
#> 1 case1         TRUE          
#> 2 case2         FALSE         
```
