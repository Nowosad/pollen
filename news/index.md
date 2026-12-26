# Changelog

## pollen 0.90.0

### New features and improvements

- `gdd_types`, `base_temp_types` and `pollen_season_methods` describe
  the available methods and cite their sources.
- [`gdd()`](https://jakubnowosad.com/pollen/reference/gdd.md) accepts
  descriptive names such as `"extrema_capped"` alongside the existing
  letter codes.
- Set `na.rm = TRUE` in
  [`pollen_season()`](https://jakubnowosad.com/pollen/reference/pollen_season.md),
  [`pollen_index()`](https://jakubnowosad.com/pollen/reference/pollen_index.md)
  or
  [`outliers_replacer()`](https://jakubnowosad.com/pollen/reference/outliers_replacer.md)
  to omit missing pollen concentrations from calculations. By default,
  [`outliers_replacer()`](https://jakubnowosad.com/pollen/reference/outliers_replacer.md)
  leaves years with missing concentrations unchanged.
- [`pollen_season()`](https://jakubnowosad.com/pollen/reference/pollen_season.md)
  returns `NA` for dates it cannot determine and lists the affected
  years in a warning.

### Input changes

- [`pollen_season()`](https://jakubnowosad.com/pollen/reference/pollen_season.md),
  [`pollen_index()`](https://jakubnowosad.com/pollen/reference/pollen_index.md)
  and
  [`outliers_replacer()`](https://jakubnowosad.com/pollen/reference/outliers_replacer.md)
  now reject missing or duplicate dates. For
  [`outliers_replacer()`](https://jakubnowosad.com/pollen/reference/outliers_replacer.md),
  supply `Date` values or `YYYY-MM-DD` strings.

### Bug fixes

- [`outliers_replacer()`](https://jakubnowosad.com/pollen/reference/outliers_replacer.md)
  now uses `threshold` only to detect outliers. Replacing them with the
  weighted average of the four neighbouring days can lower annual pollen
  sums and change estimated season dates.
- In
  [`pollen_season()`](https://jakubnowosad.com/pollen/reference/pollen_season.md),
  `"Jager"` now tests whether the daily pollen concentration exceeds 1%
  of the annual sum. It also requires another positive concentration
  within the next seven days. `"Lejoly"` now uses the current day and
  the two preceding days to determine the season end.
- The `"90"`, `"95"`, `"98"`, `"Mesa"` and `"Driessen"` methods now
  include days that exactly meet their thresholds.
- [`base_temp()`](https://jakubnowosad.com/pollen/reference/base_temp.md)
  now uses the corrected `"sd_day"` formula and returns `NA` for
  undefined estimates.
