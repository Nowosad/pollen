test_that("outlier cutoffs must be valid single numbers", {
  date <- as.Date("2024-01-01")
  expect_error(outliers_replacer(1, date, threshold = 0.5), "threshold")
  expect_error(outliers_replacer(1, date, threshold = c(2, 3)), "threshold")
  expect_error(outliers_replacer(1, date, sum_percent = 0), "sum_percent")
  expect_error(outliers_replacer(1, date, sum_percent = Inf), "sum_percent")
})

test_that("outliers are replaced by the weighted background in input order", {
  dates <- format(as.Date("2024-01-01") + c(2, 0, 1, 3, 4))
  result <- outliers_replacer(c(100, 3, 6, 6, 3), dates)
  expect_equal(result, data.frame(value = c(5, 3, 6, 6, 3), date = dates))
})

test_that("na.rm affects the annual sum but still requires four neighbours", {
  dates <- as.Date("2024-01-01") + 0:8
  values <- c(1, 1, 100, 1, 1, NA, 100, 1, 1)
  expect_equal(outliers_replacer(values, dates)$value, values)
  expect_equal(outliers_replacer(values, dates, na.rm = TRUE)$value,
               c(1, 1, 1, 1, 1, NA, 100, 1, 1))
})

test_that("values equal to either outlier cutoff are retained", {
  dates <- as.Date("2024-01-01") + 0:7
  values <- c(7.3, 7.3, 36.5, 7.3, 7.3)
  expect_equal(outliers_replacer(values, dates[1:5])$value, values)
  values <- c(65.1, 140.7, 0, 0, 2.1, 0, 0, 2.1)
  expect_equal(outliers_replacer(values, dates)$value, values)
})

test_that("outlier windows cannot cross years or gaps", {
  dates <- as.Date("2023-12-30") + c(0:4, 6:8)
  values <- c(1, 1, 100, 1, 100, 1, 1, 1)
  expect_equal(outliers_replacer(values, dates)$value, values)
})

test_that("empty inputs preserve both columns", {
  empty <- data.frame(value = numeric(), date = as.Date(character()))
  expect_identical(outliers_replacer(empty$value, empty$date), empty)
})
