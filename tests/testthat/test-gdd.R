test_that("GDD types and aliases apply the correct cutoffs", {
  tmax <- c(3, 10, 20, 25, 30)
  tmin <- c(1, 0, 10, 15, 22)
  for (type in c("A", "B", "extrema")) {
    expect_equal(gdd(tmax, tmin, 5, type = type), c(0, 2.5, 12.5, 27.5, 48.5))
  }
  for (type in c("C", "extrema_capped")) {
    expect_equal(gdd(tmax, tmin, 5, 20, type), c(0, 2.5, 12.5, 25, 40))
  }
  for (type in c("D", "extrema_exclude_day")) {
    expect_equal(gdd(tmax, tmin, 5, 20, type), c(0, 2.5, 12.5, 12.5, 12.5))
  }
})

test_that("GDD accepts daily cutoffs and rejects mismatched lengths", {
  tmax <- c(10, 20)
  tmin <- c(2, 8)
  expect_equal(gdd(tmax, tmin, c(4, 6), c(12, 16)), c(3, 9))
  expect_error(gdd(tmax, tmin, 1:4, type = "B"), "tbase")
  expect_error(gdd(11:14, 6:9, 5, c(15, 16)), "tbase_max")
})

test_that("GDD rejects invalid types, temperatures and cutoffs", {
  expect_error(gdd(25, 0, 5, 20, "extrema_c"), "type")
  expect_error(gdd(c(10, 15), 5, 5, 20), "length")
  expect_error(gdd(8, 10, 5, 20), "tmax")
  expect_error(gdd(10, 8, 20, 5), "tbase_max")
})
