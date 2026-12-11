# Simulate a survey panel with planted quality problems

Simulate a survey panel with planted quality problems

## Usage

``` r
qc_simulate(n = 500, seed = 1, difficulty = c("realistic", "easy"))
```

## Arguments

- n:

  Number of respondents (at least 50).

- seed:

  Random seed.

- difficulty:

  Realistic (default) or easy planted problems. Easy retains the
  original extreme single-problem cases and adds bots.

## Value

List containing responses, grids, reversed, open_text and page_times.

## Examples

``` r
sim <- qc_simulate(n = 50, seed = 1)
nrow(sim$responses)
#> [1] 50
```
