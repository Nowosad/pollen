# A Pollen Index Function

This function calculates the Pollen Index (PI), which is implemented as
the average amount of annual pollen collected based on the input data

## Usage

``` r
pollen_index(value, date, na.rm = FALSE)
```

## Arguments

- value:

  pollen concentration values

- date:

  unique dates, one per observation

- na.rm:

  If `TRUE`, omit missing concentrations and exclude years with no
  observed values from the average.

## Examples

``` r
data(pollen_count)
df <- subset(pollen_count, site == 'Oz')
pollen_index(value = df$birch, date = df$date)
#> [1] 5185.955
```
