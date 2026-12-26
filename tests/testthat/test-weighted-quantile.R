test_that("zero-weight observations do not change weighted quantiles", {
  x <- c(-10, 1, 3, 5, 100)
  w <- c(0, 1, 0, 1, 0)
  for (type in c(1, 2, 4)) {
    expect_equal(
      weighted.quantile(x, w, type = type),
      weighted.quantile(c(1, 5), c(1, 1), type = type)
    )
  }
  expect_equal(weighted.median(c(0, 10, 30), c(0, 1, 0)), 10)
  expect_error(weighted.quantile(x, w * 0), "All weights are zero")
})
