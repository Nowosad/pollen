# Pollen season methods

Each row describes one method accepted by
[`pollen_season()`](https://jakubnowosad.com/pollen/reference/pollen_season.md).

## Usage

``` r
pollen_season_methods
```

## Format

A data frame with eight columns.

- method:

  Method name passed to
  [`pollen_season()`](https://jakubnowosad.com/pollen/reference/pollen_season.md).

- basis:

  Thresholds are `"relative"` to the annual pollen sum or `"absolute"`
  values independent of that sum.

- start_type, end_type:

  Criterion used for each season limit.

- requires_threshold:

  Logical indicating whether the user must supply the `threshold`
  argument.

- start_rule, end_rule:

  Rules for selecting the first and last days of the season.

- reference:

  Citation key in the package bibliography.

## Details

A `"daily"` criterion uses a single day's concentration. A
`"cumulative"` criterion uses the sum from the start of the calendar
year. A `"combined"` criterion requires several conditions to hold. All
percentages refer to the sum of the supplied concentrations within each
calendar year. Driessen defines only the start, so both end columns are
`NA`.

## Examples

``` r
pollen_season_methods
#> # A tibble: 7 × 8
#>   method   basis    start_type end_type   requires_threshold start_rule end_rule
#>   <chr>    <chr>    <chr>      <chr>      <lgl>              <chr>      <chr>   
#> 1 90       relative cumulative cumulative FALSE              First day… First d…
#> 2 95       relative cumulative cumulative FALSE              First day… First d…
#> 3 98       relative cumulative cumulative FALSE              First day… First d…
#> 4 Mesa     absolute daily      daily      FALSE              First day… Last da…
#> 5 Jager    relative combined   cumulative FALSE              First day… First d…
#> 6 Lejoly   relative combined   combined   FALSE              First day… Last da…
#> 7 Driessen absolute cumulative NA         TRUE               First day… NA      
#> # ℹ 1 more variable: reference <chr>
subset(pollen_season_methods, !requires_threshold)$method
#> [1] "90"     "95"     "98"     "Mesa"   "Jager"  "Lejoly"
```
