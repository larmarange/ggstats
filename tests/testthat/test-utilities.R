test_that("signif_stars() works", {
  x <- c(0.5, 0.1, 0.05, 0.01, 0.001)
  expect_equal(
    signif_stars(x),
    c("", ".", "*", "**", "***")
  )
  expect_equal(
    signif_stars(x, one = .15, point = NULL),
    c("", "*", "*", "**", "***")
  )
})

test_that("symmetric_limits() works", {
  expect_equal(
    symmetric_limits(c(-1, 5)),
    c(-5, 5)
  )
  expect_equal(
    symmetric_limits(c(-8, 5)),
    c(-8, 8)
  )
})

test_that("round_any() works", {
  expect_equal(round_any(1.865, accuracy = 0.25), 1.75)
  expect_equal(round_any(2.6, accuracy = 1), 3)
  expect_equal(round_any(2.6, accuracy = 1, f = floor), 2)
  expect_equal(round_any(2.4, accuracy = 1, f = ceiling), 3)
  expect_equal(round_any(c(1.1, 2.7), accuracy = 0.5), c(1, 2.5))
})

test_that("round_any() works with POSIXct", {
  x <- as.POSIXct("2026-12-28 13:45:37", tz = "UTC")
  expect_equal(
    round_any(x, accuracy = 60),
    as.POSIXct("2026-12-28 13:46:00", tz = "UTC")
  )
  expect_equal(
    round_any(x, accuracy = 3600, f = floor),
    as.POSIXct("2026-12-28 13:00:00", tz = "UTC")
  )
  expect_equal(format(round_any(x, accuracy = 60), "%Z"), "UTC")
})
