# pollen (development version)

## `outliers_replacer()`

* Outliers are now replaced with the weighted average of the four neighbouring days.
  This correction can lower pollen totals and change estimated season dates.
* Set `na.rm = TRUE` to process years with missing concentrations.
