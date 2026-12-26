test_that("unknown base temperature types point to the available types", {
  expect_error(base_temp(c(20, 15), c(10, 15), "sd"), "base_temp_types")
})

test_that("all methods recover a known base temperature", {
  tavg <- c(25, 20, 15, 10)
  d <- 300 / (tavg - 5)
  for (type in c("sd_gdd", "sd_day", "cv_day", "y_i")) {
    expect_equal(base_temp(tavg, d, type), 5)
  }
})

test_that("equal durations give an undefined base temperature", {
  expect_identical(base_temp(c(10.1, 10.2), c(55, 55), "sd_day"), NA_real_)
})

test_that("rounding cannot turn a zero denominator into a finite estimate", {
  for (type in c("sd_day", "cv_day", "y_i")) {
    expect_identical(base_temp(rep(10.2, 3), c(10, 13, 15), type), NA_real_)
    expect_identical(base_temp(c(15.1, 16.1, 17.1), c(30, 40, 30), type), NA_real_)
  }
  expect_equal(base_temp(rep(10.2, 3), c(10, 13, 15), "sd_gdd"), 10.2)
})

test_that("integer inputs do not overflow", {
  tavg <- rep(c(20L, 15L), 60)
  d <- rep(c(100L, 150L), 60)
  expect_equal(base_temp(tavg, d, "sd_gdd"), 5)
})
