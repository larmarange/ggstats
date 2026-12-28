test_that("ggcoef_multicomponents() is deprecated", {
  expect_error(
    ggcoef_multicomponents(NULL),
    "ggcoef_multicomponents",
    class = "lifecycle_error_deprecated"
  )
  # the deprecation message suggests the right replacement
  expect_error(
    ggcoef_multicomponents(NULL, type = "faceted"),
    "ggcoef_faceted",
    class = "lifecycle_error_deprecated"
  )
  expect_error(
    ggcoef_multicomponents(NULL, type = "table"),
    "ggcoef_table",
    class = "lifecycle_error_deprecated"
  )
})

test_that("ggcoef_multinom() is deprecated", {
  expect_error(
    ggcoef_multinom(NULL),
    "ggcoef_multinom",
    class = "lifecycle_error_deprecated"
  )
  expect_error(
    ggcoef_multinom(NULL, type = "faceted"),
    "ggcoef_faceted",
    class = "lifecycle_error_deprecated"
  )
  expect_error(
    ggcoef_multinom(NULL, type = "table"),
    "ggcoef_table",
    class = "lifecycle_error_deprecated"
  )
})
