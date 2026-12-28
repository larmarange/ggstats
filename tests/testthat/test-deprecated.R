test_that("ggcoef_multicomponents() is deprecated", {
  expect_error(
    ggcoef_multicomponents(NULL),
    class = "lifecycle_error_deprecated"
  )
})

test_that("ggcoef_multinom() is deprecated", {
  expect_error(
    ggcoef_multinom(NULL),
    class = "lifecycle_error_deprecated"
  )
})
