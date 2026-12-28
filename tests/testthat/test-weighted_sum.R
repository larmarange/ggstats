test_that("weighted.sum() works", {
  expect_equal(weighted.sum(c(1, 2, 3), c(1, 1, 1)), 6)
  expect_equal(weighted.sum(c(1, 2, 3), c(2, 0.5, 0.5)), 4.5)
})

test_that("weighted.sum() handles NA and empty inputs", {
  expect_equal(weighted.sum(c(1, 2, NA), c(1, 1, 1)), 3)
  expect_equal(weighted.sum(c(1, NA), c(1, 1), na.rm = FALSE), NA_real_)
  expect_equal(weighted.sum(numeric(0), numeric(0)), 0)
  expect_equal(weighted.sum(c(NA, NA), c(1, 1)), 0)
})
