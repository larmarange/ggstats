test_that("label_number_abs() and label_percent_abs() return absolute values", {
  expect_equal(
    label_number_abs(accuracy = 0.01)(c(-0.5, 0.25)),
    c("0.50", "0.25")
  )
  expect_equal(
    label_percent_abs(accuracy = 1)(c(-0.5, 0.25)),
    c("50%", "25%")
  )
})

test_that("label_*_abs() hide_below argument masks small values", {
  expect_equal(
    label_percent_abs(accuracy = 1, hide_below = 0.1)(c(0.05, 0.5)),
    c("", "50%")
  )
  expect_equal(
    label_percent_abs(accuracy = 1, hide_below = 0.1)(c(NA, 0.5)),
    c(NA, "50%")
  )
  expect_equal(
    label_number_abs(accuracy = 0.01, hide_below = 0.1)(c(0.05, 0.5)),
    c("", "0.50")
  )
  expect_equal(
    label_number_abs(accuracy = 0.01, hide_below = 0.1)(c(NA, 0.5)),
    c(NA, "0.50")
  )
})
