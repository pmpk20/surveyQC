# Contributing to surveyQC

Report bugs and suggest improvements through [GitHub
issues](https://github.com/pmpk20/surveyQC/issues). Include the package
version, [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html),
what you expected and a minimal reproducible example using synthetic
data, such as
[`qc_simulate()`](https://pmpk20.github.io/surveyQC/reference/qc_simulate.md).

Never attach real respondent data, exports, identifiers or private
reports. Recreate the problem with invented values and check that any
logs are safe to share.

For a local checkout, install the development dependencies and run the
tests and package check:

``` r

pak::pak(c("pmpk20/surveyBurden", "devtools", "local::."))
devtools::test()
devtools::check()
```

Keep changes focused and document any changed behaviour. Participation
follows the [Code of
Conduct](https://github.com/pmpk20/surveyQC/blob/HEAD/CODE_OF_CONDUCT.md).
