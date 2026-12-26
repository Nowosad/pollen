# Calculation of growing degree days (GDD) in the pollen package

Growing degree days (GDD) are a measure of heat accumulation used to
predict plant and animal development rates. It can be, however,
calculated using several approaches. The **pollen** package allows for
three different versions of the GDD calculations. The goal of this
vignette is to describe and show examples of calculating GDD using
different methods.

Let’s start with attaching a set of package used in this vignette:

``` r

library(pollen)
library(ggplot2)
library(tidyr)
```

Next, we will use the `gdd_data` dataset - a data frame with three
columns:

- `day` - this could be a date in real data
- `tmax` - this value would represent a maximum temperature in real data
- `tmin` - this value would represent a minimum temperature in real data

``` r

data("gdd_data", package = "pollen")
head(gdd_data)
#>   day tmax tmin
#> 1   1    2    2
#> 2   2    2    2
#> 3   3    2    2
#> 4   4    2    2
#> 5   5    2    2
#> 6   6    2    2
```

We can vizualize the `gdd_data` dataset using the **ggplot2** package:

``` r

df_plot1 <- pivot_longer(gdd_data, tmax:tmin)
p1 <- ggplot(df_plot1) +
  geom_line(aes(day, value, color = name))
p1
```

![](gdd_files/figure-html/unnamed-chunk-3-1.png)

The [`gdd()`](https://jakubnowosad.com/pollen/reference/gdd.md) function
in **pollen** returns cumulative growing degree days (GDD). This
function accepts up to five arguments:

- `tmax` - daily maximum temperature
- `tmin` - daily minimum temperature
- `tbase` - base temperature
- `tbase_max` - upper temperature threshold, required for types `"C"`
  and `"D"`
- `type` - a code or descriptive alias from `gdd_types`. The default is
  `"C"` (`"extrema_capped"`).

Figure 1 in Baskerville and Emin (1969) inspired the threshold options
in [`gdd()`](https://jakubnowosad.com/pollen/reference/gdd.md).
Baskerville and Emin used a sinusoidal approximation of daily
temperature variation. The
[`gdd()`](https://jakubnowosad.com/pollen/reference/gdd.md) function
averages the adjusted daily minimum and maximum temperatures and
subtracts `tbase`. Types `"B"` and `"C"` follow Method 2 of McMaster and
Wilhelm (1997).

- Type `"B"` raises both temperatures to at least `tbase` before
  averaging.
- Type `"C"` also caps both temperatures at `tbase_max`.
- Type `"D"` uses type `"B"` and adds no heat on days when `tmax`
  exceeds `tbase_max`.

``` r

gdd_data$type_b <- gdd(tmax = gdd_data$tmax, tmin = gdd_data$tmin, 
                       tbase = 5, type = "B")
gdd_data$type_c <- gdd(tmax = gdd_data$tmax, tmin = gdd_data$tmin, 
                       tbase = 5, tbase_max = 20, type = "C")
gdd_data$type_d <- gdd(tmax = gdd_data$tmax, tmin = gdd_data$tmin, 
                       tbase = 5, tbase_max = 20, type = "D")
gdd_data[30:32, ]
#>    day tmax tmin type_b type_c type_d
#> 30  30   20   15    134    134    134
#> 31  31   25   23    153    149    134
#> 32  32   25   23    172    164    134
```

Finally, let’s compare these three types:

``` r

df_plot2 <- pivot_longer(gdd_data, type_b:type_d)
p2 <- ggplot(df_plot2) +
  geom_line(aes(day, value, color = name))
p2
```

![](gdd_files/figure-html/unnamed-chunk-5-1.png)

The above figure clearly shows that the selection of the calculation
method (`type`) can make a large difference in the output values.
Therefore, it is crucial to select the `type` and other parameters
(`tbase` and `tbase_max`) that are appropriate for the studied phase in
the plant or animal development.

## References

Baskerville, G. L., and P. Emin. 1969. “Rapid Estimation of Heat
Accumulation from Maximum and Minimum Temperatures.” *Ecology* 50 (3):
514–17. <https://doi.org/10.2307/1933912>.

McMaster, Gregory S., and Wallace Wilhelm. 1997. “Growing Degree-Days:
One Equation, Two Interpretations.” *Agricultural and Forest
Meteorology* 87 (4): 291–300.
<https://doi.org/10.1016/S0168-1923(97)00027-0>.
