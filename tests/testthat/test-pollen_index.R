test_that("pollen index averages annual sums for matching values and dates", {
  dates <- as.Date("2023-12-31") + 0:2
  expect_equal(pollen_index(c(6, 3, 1), dates), 5)
  expect_error(pollen_index(1, dates), "length")
  expect_error(pollen_index(1:3, replace(dates, 2, NA)), "date")
  expect_error(pollen_index(1, dates[1] + Inf), "date")
  expect_error(pollen_index(1, dates[1] + 0.5), "date")
  expect_error(pollen_index(1:3, dates[c(1, 2, 1)]), "one observation per date")
})

test_that("pollen index checks calendar days in the supplied time zone", {
  expect_error(pollen_index(1:2, c("2024-01-03", "2024-1-3")), "one observation per date")
  times <- as.POSIXct(c("2023-12-31 23:30", "2024-01-01 00:30", "2024-01-01 12:00"),
                      tz = "Europe/Berlin")
  expect_equal(pollen_index(c(6, 4), times[1:2]), 5)
  expect_error(pollen_index(1:2, times[2:3]), "one observation per date")
})

test_that("na.rm counts years with observed zeros and skips entirely missing years", {
  dates <- as.Date(c("2022-12-31", "2023-01-01", "2024-01-01", "2024-01-02"))
  expect_equal(pollen_index(c(NA, 0, 10, NA), dates, na.rm = TRUE), 5)
  expect_identical(pollen_index(NA, dates[1], na.rm = TRUE), NA_real_)
})

test_that("pollen concentrations must be finite and non-negative or missing", {
  date <- as.Date("2024-01-01")
  expect_identical(pollen_index(NA_real_, date), NA_real_)
  expect_true(is.na(pollen_index(NaN, date)))
  expect_error(pollen_index(-1, date), "value")
  expect_error(pollen_index(Inf, date), "value")
})
