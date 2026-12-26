test_that("unknown season methods point to the available methods", {
  expect_error(pollen_season(1, as.Date("2024-01-01"), "Mes"), "pollen_season_methods")
})

test_that("empty inputs preserve the season columns for each method", {
  dates <- as.Date(character())
  expect_identical(pollen_season(numeric(), dates, "95"),
                   data.frame(year = numeric(), start = dates, end = dates))
  expect_identical(pollen_season(numeric(), dates, "Driessen", 50),
                   data.frame(year = numeric(), start = dates))
  expect_error(pollen_season(numeric(), dates, "Driessen"), "threshold")
})

test_that("percentage methods use the first dates reaching both limits", {
  dates <- as.Date("2024-01-01") + 0:6
  values <- c(0.18, 0.27, 0.45, 16.2, 0.45, 0.27, 0.18)
  methods <- c("98", "95", "90")
  for (i in seq_along(methods)) {
    expect_equal(pollen_season(values, dates, methods[i]),
                 data.frame(year = 2024, start = dates[i], end = dates[7 - i]))
  }
})

test_that("Mesa and Driessen include exact threshold hits", {
  dates <- as.Date("2024-01-01") + 0:5
  thirty <- 5.1 / 0.17  # Rounds slightly below 30.
  values <- c(0.9, 16.2, thirty, NA, thirty, 0)
  expect_equal(pollen_season(rev(values), rev(dates), "Mesa"),
               data.frame(year = 2024, start = dates[3], end = dates[5]))
  expect_equal(pollen_season(values, dates, "Driessen", 17.1),
               data.frame(year = 2024, start = dates[2]))
  expect_error(pollen_season(values, dates, "Driessen"), "threshold")
})

test_that("Jager onset and Lejoly end exclude exactly one percent", {
  dates <- as.Date("2024-01-01") + 0:3
  values <- c(2.1, 65.1, 140.7, 2.1)
  expect_equal(pollen_season(values, dates, "Jager")$start, dates[2])
  expect_equal(pollen_season(values, dates, "Lejoly")$end, dates[3])
})

test_that("Jager requires another positive observation within seven days", {
  dates <- as.Date("2024-01-01") + c(0:2, 10:11, 18:20)
  values <- c(1, 1, 3, 1, 4, 85, 5, 0)
  expect_equal(pollen_season(values, dates, "Jager")$start, dates[5])
})

test_that("Lejoly includes the final day when the three-day sum reaches 3%", {
  dates <- as.Date("2024-01-01") + 0:7
  values <- c(0, 4, 1, 92, 0, 0, 1, 2)
  expect_equal(pollen_season(values, dates, "Lejoly"),
               data.frame(year = 2024, start = dates[3], end = dates[8]))
})

test_that("missing and undetected seasons do not abort other years", {
  dates <- as.Date(c("2022-01-01", "2023-01-01", "2024-01-01"))
  expect_warning(result <- pollen_season(c(NA, 10, 31), dates, "Mesa"), "2022")
  expect_equal(result$start, dates[c(NA, NA, 3)])
  expect_equal(result$end, result$start)
})

test_that("na.rm preserves calendar gaps and years with no observations", {
  dates <- as.Date("2023-12-31") + 0:5
  values <- c(NA, 0, 0, 90, NA, 10)
  expect_warning(result <- pollen_season(values, dates, "Lejoly", na.rm = TRUE), "2023")
  expect_equal(result$start, dates[c(NA, 4)])
  expect_equal(result$end, result$start)
})

test_that("a season cannot start after its end", {
  dates <- as.Date("2024-01-01") + c(0, 8, 9)
  expect_warning(result <- pollen_season(c(96, 2, 2), dates, "Jager"), "2024")
  expect_true(is.na(result$start) && is.na(result$end))
})
