test_that("ggcascade() works", {
  skip_on_cran()
  library(ggplot2)

  p <- ggplot2::diamonds |>
    ggcascade(
      all = TRUE,
      big = carat > .5,
      "big & ideal" = carat > .5 & cut == "Ideal"
    )

  expect_doppelganger(
    "ggcascade diamonds",
    p
  )

  p <- ggplot2::mpg |>
    ggcascade(
      all = TRUE,
      recent = year > 2000,
      "recent & economic" = year > 2000 & displ < 3,
      .by = cyl,
      .ncol = 3,
      .arrows = FALSE
    )
  expect_doppelganger(
    "ggcascade mpg by, no arrow and ncol",
    p
  )

  p <- ggplot2::mpg |>
    ggcascade(
      all = TRUE,
      recent = year > 2000,
      "recent & economic" = year > 2000 & displ < 3,
      .by = pick(cyl, drv),
      .add_n = FALSE,
      .text_size = 2
    )
  expect_doppelganger(
    "ggcascade mpg py pick, no n, text_size",
    p
  )

  d <- as.data.frame(Titanic)
  p <- d |>
    ggcascade(
      all = TRUE,
      female = Sex == "Female",
      "female & survived" = Sex == "Female" & Survived == "Yes",
      .weights = Freq,
      .by = Class
    )
  expect_doppelganger(
    "ggcascade titanic weights",
    p
  )
})

test_that("compute_cascade() returns the expected structure", {
  res <- compute_cascade(
    ggplot2::diamonds,
    all = TRUE,
    big = carat > .5,
    "big & ideal" = carat > .5 & cut == "Ideal"
  )
  expect_s3_class(res, "tbl")
  expect_named(res, c("x", "n"))
  expect_s3_class(res$x, "factor")
  expect_true(is.ordered(res$x))
  # statuses are kept in the order in which they are given
  expect_equal(levels(res$x), c("all", "big", "big & ideal"))
  expect_equal(res$n, c(53940, 35008, 12400))
})

test_that("compute_cascade() works with .by", {
  res <- compute_cascade(
    ggplot2::mpg,
    all = TRUE,
    recent = year > 2000,
    .by = drv
  )
  expect_named(res, c("drv", "x", "n"))
  expect_equal(dplyr::group_vars(res), "drv")
  # results are ordered by status within each group
  expect_equal(res$drv, c("4", "4", "f", "f", "r", "r"))
  expect_equal(res$x, factor(
    c("all", "recent", "all", "recent", "all", "recent"),
    levels = c("all", "recent"),
    ordered = TRUE
  ))
  expect_equal(res$n, c(103, 54, 106, 49, 25, 14))
})

test_that("compute_cascade() works with weights", {
  d <- as.data.frame(Titanic)
  res <- compute_cascade(
    d,
    all = TRUE,
    female = Sex == "Female",
    "female & survived" = Sex == "Female" & Survived == "Yes",
    .weights = Freq,
    .by = Class
  )
  expect_equal(res$n[res$x == "all" & res$Class == "1st"], 325)
  expect_equal(res$n[res$x == "female & survived" & res$Class == "1st"], 141)
})

test_that("compute_cascade() checks .weights", {
  expect_error(
    compute_cascade(ggplot2::mpg, all = TRUE, .weights = c(cyl, drv)),
    "should select only one column"
  )
})

test_that("compute_cascade() handles conditions matching no observation", {
  res <- compute_cascade(ggplot2::mpg, all = TRUE, none = FALSE)
  expect_equal(res$n[[2]], 0)
})

test_that("plot_cascade() works", {
  res <- compute_cascade(
    ggplot2::diamonds,
    all = TRUE,
    big = carat > .5
  )

  p <- plot_cascade(res)
  expect_s3_class(p, "ggplot")
  expect_s3_class(p$facet, "FacetNull")

  # faceted when grouping variables are present
  res_by <- compute_cascade(
    ggplot2::mpg,
    all = TRUE,
    recent = year > 2000,
    .by = drv
  )
  p_by <- plot_cascade(res_by, .by = drv)
  expect_s3_class(p_by$facet, "FacetWrap")

  # optional layers can be turned off
  expect_length(plot_cascade(res, .add_n = FALSE, .arrows = FALSE)$layers, 2)
  expect_length(plot_cascade(res, .arrows = FALSE)$layers, 3)
})
