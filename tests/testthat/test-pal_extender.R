test_that("pal_extender() works", {
  skip_if_not_installed("scales")
  pal <- scales::pal_brewer(palette = "PiYG")
  pal_e <- pal_extender(pal = pal)

  expect_equal(pal(5), pal_e(5))
  expect_false(any(is.na(pal_e(20))))
  expect_length(pal_e(20), 20L)
})

test_that("scale_fill_extended() and scale_colour_extended() work", {
  sc <- scale_colour_extended()
  expect_s3_class(sc, "ScaleDiscrete")
  expect_equal(sc$aesthetics, "colour")

  sf <- scale_fill_extended(pal = scales::brewer_pal(palette = "PiYG"))
  expect_s3_class(sf, "ScaleDiscrete")
  expect_equal(sf$aesthetics, "fill")
})
