test_that("pollen index averages annual sums for matching values and dates", {
  dates <- as.Date("2023-12-31") + 0:2
  expect_equal(pollen_index(c(6, 3, 1), dates), 5)
  expect_error(pollen_index(1, dates), "length")
  expect_error(pollen_index(1:3, replace(dates, 2, NA)), "date")
})
