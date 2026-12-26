# Base temperature estimation types

Each row describes one type accepted by
[`base_temp()`](https://jakubnowosad.com/pollen/reference/base_temp.md).

## Usage

``` r
base_temp_types
```

## Format

A data frame with six character columns.

- type:

  Value passed to the `type` argument of
  [`base_temp()`](https://jakubnowosad.com/pollen/reference/base_temp.md).

- statistic:

  Statistic used to estimate the base temperature.

- quantity:

  Quantity analysed, either `"gdd"` or `"equivalent_days"`.

- description:

  How the base temperature is selected.

- reference:

  Citation key for the formula in the package bibliography.

- reference_case:

  Corresponding equation in the cited paper.

## Details

All four methods use the linear model `(tavg - tbase) * d` for each
planting, without the daily temperature adjustments used by
[`gdd()`](https://jakubnowosad.com/pollen/reference/gdd.md).

`sd_day` converts the standard deviation of accumulated GDD to
equivalent days by dividing it by `mean(tavg) - tbase`. The formula
corrects the denominator in Equation 12 of Yang et al. (1995) to
minimize the quantity defined in Equation 10. The historical name
`cv_day` refers to the coefficient of variation of accumulated GDD.

## Examples

``` r
base_temp_types
#> # A tibble: 4 × 6
#>   type   statistic                quantity  description reference reference_case
#>   <chr>  <chr>                    <chr>     <chr>       <chr>     <chr>         
#> 1 sd_gdd standard_deviation       gdd       Minimize t… yangMath… Eq. 9         
#> 2 sd_day standard_deviation       equivale… Minimize t… yangMath… Eq. 12 (corre…
#> 3 cv_day coefficient_of_variation gdd       Minimize t… yangMath… Eq. 15        
#> 4 y_i    regression_slope         gdd       Set the re… yangMath… Eq. 17        
subset(base_temp_types, statistic == "standard_deviation")
#> # A tibble: 2 × 6
#>   type   statistic          quantity        description reference reference_case
#>   <chr>  <chr>              <chr>           <chr>       <chr>     <chr>         
#> 1 sd_gdd standard_deviation gdd             Minimize t… yangMath… Eq. 9         
#> 2 sd_day standard_deviation equivalent_days Minimize t… yangMath… Eq. 12 (corre…
```
