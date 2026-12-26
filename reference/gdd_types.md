# Growing degree day calculation types

Each row describes one calculation accepted by
[`gdd()`](https://jakubnowosad.com/pollen/reference/gdd.md).

## Usage

``` r
gdd_types
```

## Format

A data frame with seven character columns.

- type:

  Short code for the calculation.

- alias:

  Descriptive name accepted in place of the code.

- method:

  How daily temperature is estimated.

- upper_cutoff:

  Upper threshold rule. Only `"none"` omits the upper threshold.

- description:

  How the calculation treats temperature thresholds.

- reference:

  Citation key in the package bibliography, or `NA` for a
  package-specific rule.

- reference_case:

  Corresponding method in the cited paper.

## Details

Each calculation type combines a `method` for estimating daily heat
accumulation and an `upper_cutoff` for handling the upper temperature
threshold.

The `"extrema"` method adjusts the daily minimum and maximum
temperatures before averaging them (McMaster and Wilhelm, 1997).

The `upper_cutoff` determines how the upper threshold is applied.

- `"none"`:

  No upper threshold is applied.

- `"cap"`:

  Each temperature above the upper threshold is set to that threshold
  before averaging.

- `"exclude_day"`:

  No heat is accumulated for the entire day if the daily maximum exceeds
  the upper threshold.

## Examples

``` r
gdd_types
#> # A tibble: 3 × 7
#>   type  alias           method upper_cutoff description reference reference_case
#>   <chr> <chr>           <chr>  <chr>        <chr>       <chr>     <chr>         
#> 1 B     extrema         extre… none         Raise both… mcmaster… Method 2      
#> 2 C     extrema_capped  extre… cap          Limit both… mcmaster… Method 2 with…
#> 3 D     extrema_exclud… extre… exclude_day  Use type B… NA        NA            
subset(gdd_types, upper_cutoff == "none")
#> # A tibble: 1 × 7
#>   type  alias   method  upper_cutoff description        reference reference_case
#>   <chr> <chr>   <chr>   <chr>        <chr>              <chr>     <chr>         
#> 1 B     extrema extrema none         Raise both daily … mcmaster… Method 2      
```
