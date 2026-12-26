test_that("pollen index averages annual sums for matching values and dates", {
  dates <- as.Date("2023-12-31") + 0:2
  expect_equal(pollen_index(c(6, 3, 1), dates), 5)
  expect_error(pollen_index(1, dates), "length")
  expect_error(pollen_index(1:3, replace(dates, 2, NA)), "date")
})

test_that("pollen concentrations must be finite and non-negative or missing", {
  date <- as.Date("2024-01-01")
  expect_identical(pollen_index(NA_real_, date), NA_real_)
  expect_true(is.na(pollen_index(NaN, date)))
  expect_error(pollen_index(-1, date), "value")
  expect_error(pollen_index(Inf, date), "value")
})
