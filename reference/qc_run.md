# Check a panel wave offline

Check a panel wave offline

## Usage

``` r
qc_run(
  responses,
  columns = qc_columns_qualtrics(),
  grids = list(),
  reversed = list(),
  open_text = character(),
  page_times = NULL,
  qsf = NULL,
  timing = list(),
  grid_options = list(),
  content = list(),
  identity = list(),
  patterning = list(),
  decision = list(),
  comparison = list()
)
```

## Arguments

- responses:

  Response data frame or qc_config from qc_setup().

- columns:

  Column map.

- grids:

  Named list of grid columns.

- reversed:

  Reversed items within each named grid.

- open_text:

  Open-text column names.

- page_times:

  Long page timing table.

- qsf:

  Optional QSF accepted by surveyBurden::parse_qsf; matches page
  question IDs.

- timing, grid_options, content, identity, patterning, decision:

  Named argument lists for the corresponding check functions (content
  applies to qc_text).

- comparison:

  Named qc_compare() options, list() enables defaults; NULL disables
  comparative checks.

## Value

List with flags/data (all annotated rows), summary and private
comparisons.

## Examples

``` r
d <- data.frame(respondent_id = c("case1", "case2"),
                duration_seconds = c(600, 660))
qc <- qc_run(d, columns = qc_columns(), comparison = NULL)
qc$flags[c("respondent_id", "decision")]
#> # A tibble: 2 × 2
#>   respondent_id decision
#>   <chr>         <chr>   
#> 1 case1         keep    
#> 2 case2         keep    
```
