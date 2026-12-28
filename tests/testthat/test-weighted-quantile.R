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

test_that("weighted.quantile() checks its inputs", {
  expect_error(
    weighted.quantile(1:3, 1:3, type = 3),
    "must equal 1, 2 or 4"
  )
  expect_error(
    weighted.quantile(c(NA, NA), c(1, 1)),
    "At least one non-NA value is required"
  )
  expect_error(
    weighted.quantile(1:3, 1:2),
    "length\\(x\\) == length\\(w\\)"
  )
  expect_equal(weighted.quantile(numeric(0), numeric(0)), NA)
})

test_that("weighted.quantile() removes NA values", {
  # observations with an NA weight are removed
  expect_equal(
    unname(weighted.quantile(c(1, 2, 3), c(1, NA, 1))),
    c(1, 1, 1, 2, 3)
  )
})
