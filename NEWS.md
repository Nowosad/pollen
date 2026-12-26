# pollen 0.90.0

## New features and improvements

* `gdd_types`, `base_temp_types` and `pollen_season_methods` describe the available methods and cite their sources.
* `gdd()` accepts descriptive names such as `"extrema_capped"` alongside the existing letter codes.
* Set `na.rm = TRUE` in `pollen_season()`, `pollen_index()` or `outliers_replacer()` to omit missing pollen concentrations from calculations.
  By default, `outliers_replacer()` leaves years with missing concentrations unchanged.
* `pollen_season()` returns `NA` for dates it cannot determine and lists the affected years in a warning.

## Input changes

* `pollen_season()`, `pollen_index()` and `outliers_replacer()` now reject missing or duplicate dates.
  For `outliers_replacer()`, supply `Date` values or `YYYY-MM-DD` strings.

## Bug fixes

* `outliers_replacer()` now uses `threshold` only to detect outliers.
  Replacing them with the weighted average of the four neighbouring days can lower annual pollen sums and change estimated season dates.
* In `pollen_season()`, `"Jager"` now tests whether the daily pollen concentration exceeds 1% of the annual sum.
  It also requires another positive concentration within the next seven days.
  `"Lejoly"` now uses the current day and the two preceding days to determine the season end.
* The `"90"`, `"95"`, `"98"`, `"Mesa"` and `"Driessen"` methods now include days that exactly meet their thresholds.
* `base_temp()` now uses the corrected `"sd_day"` formula and returns `NA` for undefined estimates.
