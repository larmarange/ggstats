test_that("likert_pal() works", {
  pal <- likert_pal()(5)
  expect_length(pal, 5)
  # the default cutoff is n / 2; a different cutoff changes the colors
  expect_false(identical(pal, likert_pal(cutoff = 1)(5)))
  expect_length(likert_pal(cutoff = 2.5)(5), 5)
})

test_that("likert_pal() checks the cutoff", {
  expect_error(likert_pal(cutoff = -1)(5), "should be positive")
  expect_error(likert_pal(cutoff = 10)(5), "higher than the number")
})
