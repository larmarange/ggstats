test_that("gglikert()", {
  skip_on_cran()
  skip_if_not_installed("labelled")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")

  likert_levels <- c(
    "Strongly disagree",
    "Disagree",
    "Neither agree nor disagree",
    "Agree",
    "Strongly agree"
  )
  set.seed(42)
  df <-
    dplyr::tibble(
      q1 = sample(likert_levels, 150, replace = TRUE),
      q2 = sample(likert_levels, 150, replace = TRUE, prob = 5:1),
      q3 = sample(likert_levels, 150, replace = TRUE, prob = 1:5),
      q4 = sample(likert_levels, 150, replace = TRUE, prob = 1:5),
      q5 = sample(c(likert_levels, NA), 150, replace = TRUE),
      q6 = sample(likert_levels, 150, replace = TRUE, prob = c(1, 0, 1, 1, 0))
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      ~ factor(.x, levels = likert_levels)
    ))

  likert_levels_dk <- c(
    "Strongly disagree",
    "Disagree",
    "Neither agree nor disagree",
    "Agree",
    "Strongly agree",
    "Don't know"
  )
  df_dk <-
    dplyr::tibble(
      q1 = sample(likert_levels_dk, 150, replace = TRUE),
      q2 = sample(likert_levels_dk, 150, replace = TRUE, prob = 6:1),
      q3 = sample(likert_levels_dk, 150, replace = TRUE, prob = 1:6),
      q4 = sample(likert_levels_dk, 150, replace = TRUE, prob = 1:6),
      q5 = sample(c(likert_levels_dk, NA), 150, replace = TRUE),
      q6 = sample(
        likert_levels_dk, 150,
        replace = TRUE, prob = c(1, 0, 1, 1, 0, 1)
      )
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      ~ factor(.x, levels = likert_levels_dk)
    ))

  expect_doppelganger(
    "gglikert() mod simple",
    gglikert(df)
  )

  expect_no_error(
    d <- gglikert_data(df)
  )
  expect_equal(levels(d$.answer), likert_levels)

  expect_doppelganger(
    "gglikert() include and width",
    gglikert(df, include = q1:q3, width = .5)
  )

  expect_doppelganger(
    "gglikert() variable_labels",
    gglikert(df, variable_labels = c(q2 = "second question"))
  )

  expect_doppelganger(
    "gglikert() sort prop asc",
    gglikert(df, sort = "asc")
  )

  expect_doppelganger(
    "gglikert() sort prop desc",
    gglikert(df, sort = "desc")
  )

  expect_doppelganger(
    "gglikert() sort prop_lower asc",
    gglikert(df, sort = "asc", sort_method = "prop_lower")
  )

  expect_doppelganger(
    "gglikert() sort prop_lower desc",
    gglikert(df, sort = "desc", sort_method = "prop_lower")
  )

  expect_doppelganger(
    "gglikert() sort mean asc",
    gglikert(df, sort = "asc", sort_method = "mean")
  )

  expect_doppelganger(
    "gglikert() sort mean desc",
    gglikert(df, sort = "desc", sort_method = "mean")
  )

  expect_doppelganger(
    "gglikert() sort median asc",
    gglikert(df, sort = "asc", sort_method = "median")
  )

  expect_doppelganger(
    "gglikert() sort median desc",
    gglikert(df, sort = "desc", sort_method = "median")
  )

  expect_doppelganger(
    "gglikert() sort prop asc include_center",
    gglikert(df, sort = "asc", sort_prop_include_center = TRUE)
  )

  expect_doppelganger(
    "gglikert() exclude_fill_values",
    gglikert(df, exclude_fill_values = "Neither agree nor disagree")
  )

  expect_doppelganger(
    "gglikert() add_labels",
    gglikert(df, add_labels = FALSE)
  )

  expect_doppelganger(
    "gglikert() customize labels",
    gglikert(df, labels_size = 5, labels_hide_below = .3, labels_accuracy = .1)
  )

  expect_doppelganger(
    "gglikert() add_totals",
    gglikert(df, add_totals = FALSE)
  )

  expect_doppelganger(
    "gglikert() customize totals",
    gglikert(
      df,
      totals_size = 5,
      totals_fontface = "italic",
      totals_include_center = TRUE,
      totals_hjust = 0
    )
  )

  expect_doppelganger(
    "gglikert() colors",
    gglikert(df, labels_color = "red", totals_color = "blue")
  )

  expect_doppelganger(
    "gglikert() labels_type count",
    gglikert(df, labels_type = "count", add_totals = FALSE)
  )

  expect_doppelganger(
    "gglikert() labels_type ratio",
    gglikert(df, labels_type = "ratio", add_totals = FALSE)
  )

  expect_doppelganger(
    "gglikert() totals_type count",
    gglikert(df, totals_type = "count")
  )

  expect_doppelganger(
    "gglikert() totals_type ratio",
    gglikert(df, totals_type = "ratio")
  )

  expect_doppelganger(
    "gglikert() append_n_to_question",
    gglikert(df, append_n_to_question = "unweighted")
  )

  expect_doppelganger(
    "gglikert() reverse",
    gglikert(df, y_reverse = TRUE, reverse_likert = TRUE)
  )

  expect_doppelganger(
    "gglikert() variable labels and y_label_wrap",
    df |>
      labelled::set_variable_labels(
        q1 = "first question",
        q2 = "second question",
        q3 = "third question with a very very very veru very very long label"
      ) |>
      gglikert(
        variable_labels = c(
          q2 = "question 2",
          q4 = "another question with a long long long long long long label"
        ),
        y_label_wrap = 20
      )
  )

  expect_doppelganger(
    "gglikert() cutoff 0",
    gglikert(df, cutoff = 0)
  )

  expect_doppelganger(
    "gglikert() cutoff 1",
    gglikert(df, cutoff = 1)
  )

  expect_doppelganger(
    "gglikert() cutoff 1 symmetric",
    gglikert(df, cutoff = 1, symmetric = TRUE)
  )

  expect_doppelganger(
    "gglikert() cutoff 1.5",
    gglikert(df, cutoff = 1.5)
  )

  expect_doppelganger(
    "gglikert() cutoff 5",
    gglikert(df, cutoff = 5)
  )

  expect_doppelganger(
    "gglikert_stacked()",
    gglikert_stacked(df)
  )

  expect_doppelganger(
    "gglikert_stacked() add_median_line",
    gglikert_stacked(df, add_median_line = TRUE)
  )

  expect_doppelganger(
    "gglikert_stacked() labels_color red",
    gglikert_stacked(df, labels_color = "red")
  )

  expect_doppelganger(
    "gglikert_stacked() labels_color auto",
    gglikert_stacked(df, labels_color = "auto")
  )

  expect_doppelganger(
    "gglikert_stacked() labels_color black",
    gglikert_stacked(df, labels_color = "black")
  )

  expect_doppelganger(
    "gglikert_stacked() labels_type count",
    gglikert_stacked(df, labels_type = "count")
  )

  expect_doppelganger(
    "gglikert_stacked() labels_type ratio",
    gglikert_stacked(df, labels_type = "ratio")
  )

  df_group <- df
  df_group$group1 <- sample(c("A", "B"), 150, replace = TRUE)
  df_group$group2 <- sample(c("a", "b", "c"), 150, replace = TRUE)

  expect_doppelganger(
    "gglikert() facet_cols",
    gglikert(df_group, q1:q6, facet_cols = vars(group1))
  )

  expect_doppelganger(
    "gglikert() facet_rows",
    gglikert(df_group, q1:q2, facet_rows = vars(group1, group2))
  )

  expect_doppelganger(
    "gglikert() facet_rows and facet_cols",
    gglikert(
      df_group, q3:q6,
      facet_cols = vars(group1), facet_rows = vars(group2)
    )
  )

  expect_doppelganger(
    "gglikert() facet_rows with group on y",
    gglikert(df_group, q1:q6, y = "group1", facet_rows = vars(.question))
  )

  f <- function(d) {
    d$.question <- forcats::fct_relevel(d$.question, "q5", "q2")
    d
  }
  expect_doppelganger(
    "gglikert() with data_fun",
    gglikert(df_group, q1:q6, data_fun = f)
  )
  expect_error(gglikert(df_group, data_fun = "text"))

  # testing compatibility with survey object
  skip_if_not_installed("survey")
  set.seed(42)
  df$w <- .5 + stats::runif(n = nrow(df))
  ds <- survey::svydesign(ids = ~ 1, weights = ~ w, data = df)
  expect_no_error(
    df |> gglikert_data(include = q1:q4, weights = w)
  )
  expect_no_error(
    ds |> gglikert_data(include = q1:q4)
  )
  expect_error(
    ds |> gglikert_data(include = q1:q4, weights = w)
  )
  expect_doppelganger(
    "gglikert() survey",
    gglikert(ds, q1:q4)
  )
  expect_doppelganger(
    "gglikert_stacked() survey",
    gglikert_stacked(ds, q1:q4)
  )
})

test_that("hex_bw()", {
  expect_equal(hex_bw("#FFFFFF"), "#000000")
  expect_equal(hex_bw("#BBBBBB"), "#000000")
  expect_equal(hex_bw("#000000"), "#ffffff")
  expect_equal(hex_bw("#444444"), "#ffffff")
})

test_that("hex_bw_threshold()", {
  # one hex color code per value
  expect_equal(
    hex_bw_threshold(c("#FFFFFF", "#000000"), c(0.5, 2), threshold = 1),
    c("#000000", "#ffffff")
  )
  # values below the threshold are always black, regardless of the color
  expect_equal(
    hex_bw_threshold(c("#000000", "#000000"), c(0.5, 2), threshold = 1),
    c("#000000", "#ffffff")
  )
})

test_that("gglikert() and gglikert_side() check their inputs", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("N", "A", "A", "SA", "SD"), levels = likert_levels)
  )

  expect_error(
    gglikert(df, y = dplyr::everything()),
    "should select only one column"
  )
  expect_error(
    gglikert(df, weights = q1),
    "should correspond to a numerical variable"
  )
  expect_error(
    gglikert(df, weights = c(q1, q2)),
    "should select only one column"
  )
  expect_error(
    gglikert(df, factor_to_sort = c(".question", ".answer")),
    "should select only one column"
  )
  expect_error(
    gglikert_side(df, side_values = 1:2),
    "should be character"
  )
})

test_that(".sort_mean() and .sort_median() work", {
  x <- factor(c("SD", "D", "N", "A", "SA"),
    levels = c("SD", "D", "N", "A", "SA")
  )
  w <- rep(1, 5)

  expect_equal(.sort_mean(x, w), 3)
  expect_equal(.sort_mean(x, w, exclude_fill_values = "SD"), 2.5)

  expect_equal(.sort_median(x, w), 3)
  expect_equal(.sort_median(x, w, exclude_fill_values = "SD"), 2.5)
})

test_that("gglikert() works with add_totals = \"left\" or \"right\"", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("N", "A", "A", "SA", "SD"), levels = likert_levels)
  )

  expect_s3_class(gglikert(df, add_totals = "left"), "ggplot")
  expect_s3_class(gglikert(df, add_totals = "right"), "ggplot")
})

test_that("gglikert_side() works with two side values", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("N", "A", "A", "SA", "SD"), levels = likert_levels)
  )

  expect_s3_class(
    gglikert_side(df, side_values = c("left", "right")),
    "patchwork"
  )
})

test_that("gglikert_side()", {
  skip_on_cran()
  skip_if_not_installed("labelled")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")

  likert_levels <- c(
    "Strongly disagree",
    "Disagree",
    "Neither agree nor disagree",
    "Agree",
    "Strongly agree"
  )
  set.seed(42)
  df <-
    dplyr::tibble(
      q1 = sample(likert_levels, 150, replace = TRUE),
      q2 = sample(likert_levels, 150, replace = TRUE, prob = 5:1),
      q3 = sample(likert_levels, 150, replace = TRUE, prob = 1:5),
      q4 = sample(likert_levels, 150, replace = TRUE, prob = 1:5),
      q5 = sample(c(likert_levels, NA), 150, replace = TRUE),
      q6 = sample(likert_levels, 150, replace = TRUE, prob = c(1, 0, 1, 1, 0))
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      ~ factor(.x, levels = likert_levels)
    ))

  likert_levels_dk <- c(
    "Strongly disagree",
    "Disagree",
    "Neither agree nor disagree",
    "Agree",
    "Strongly agree",
    "Don't know"
  )
  df_dk <-
    dplyr::tibble(
      q1 = sample(likert_levels_dk, 150, replace = TRUE),
      q2 = sample(likert_levels_dk, 150, replace = TRUE, prob = 6:1),
      q3 = sample(likert_levels_dk, 150, replace = TRUE, prob = 1:6),
      q4 = sample(likert_levels_dk, 150, replace = TRUE, prob = 1:6),
      q5 = sample(c(likert_levels_dk, NA), 150, replace = TRUE),
      q6 = sample(
        likert_levels_dk, 150,
        replace = TRUE, prob = c(1, 0, 1, 1, 0, 1)
      )
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::everything(),
      ~ factor(.x, levels = likert_levels_dk)
    ))

  expect_doppelganger(
    "gglikert_side() simple",
    gglikert_side(df, side_values = "Neither agree nor disagree")
  )

  expect_doppelganger(
    "gglikert_side() coord_ratio",
    gglikert_side(
      df,
      side_values = "Neither agree nor disagree",
      coord_ratio = 1 / 3
    )
  )

  expect_doppelganger(
    "gglikert_side() with options",
    gglikert_side(
      df,
      side_values = "Neither agree nor disagree",
      cutoff = 0,
      add_totals = FALSE
    )
  )

  expect_doppelganger(
    "gglikert_side() labels_type ratio",
    gglikert_side(
      df,
      side_values = "Neither agree nor disagree",
      labels_type = "ratio"
    )
  )
})

test_that("gglikert() accepts custom variable labels", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("N", "A", "A", "SA", "SD"), levels = likert_levels)
  )

  expect_s3_class(
    gglikert(df, variable_labels = list(q1 = "Ma question")),
    "ggplot"
  )
})

test_that(".prop_*(), .count_*() and .sort_*() accept non-factor input", {
  w <- c(1, 1, 1)

  expect_equal(.prop_higher(c(1, 2, 3), w), 0.5)
  expect_equal(.prop_lower(c(1, 2, 3), w), 0.5)
  expect_equal(.count_higher(c(1, 2, 3), w), 1.5)
  expect_equal(.count_lower(c(1, 2, 3), w), 1.5)
  expect_equal(.sort_mean(c(1, 2, 3), w), 2)
  expect_equal(.sort_median(c(1, 2, 3), w), 2)
})

test_that(".count_lower() and .count_higher() work", {
  likert_levels <- c("SD", "D", "N", "A", "SA")
  x <- factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels)

  # centered (cutoff = 2.5): half of the central level on each side
  expect_equal(.count_lower(x, rep(1, 5)), 2.5)
  expect_equal(.count_higher(x, rep(1, 5)), 2.5)
  expect_equal(.count_lower(x, rep(1, 5), include_center = FALSE), 2)
  expect_equal(.count_higher(x, rep(1, 5), include_center = FALSE), 2)

  # cutoff = 2: the split is 2 vs 3 (the central level is not involved)
  expect_equal(.count_lower(x, rep(1, 5), cutoff = 2), 2)
  expect_equal(.count_higher(x, rep(1, 5), cutoff = 2), 3)

  # weights
  w <- c(1, 1, 2, 1, 1)
  expect_equal(.count_lower(x, w), 3)
  expect_equal(.count_higher(x, w), 3)

  # missing answers are not counted
  x_na <- factor(c("SD", "D", NA, "A", "SA"), levels = likert_levels)
  w_na <- c(1, 2, 100, 1, 1)
  expect_equal(.count_lower(x_na, w_na), 3)
  expect_equal(.count_higher(x_na, w_na), 2)

  # excluded fill values (the cutoff is computed on the remaining levels:
  # 4 levels here, so 2 answers are lower and 2 are higher)
  expect_equal(.count_lower(x, rep(1, 5), exclude_fill_values = "SA"), 2)
  expect_equal(.count_higher(x, rep(1, 5), exclude_fill_values = "SA"), 2)
})

test_that(".prop_*() are consistent with .count_*() / N", {
  likert_levels <- c("SD", "D", "N", "A", "SA")
  x <- factor(c("SD", "D", "N", "A", "SA", NA), levels = likert_levels)
  w <- c(1, 2, .5, 1, 3, 100)
  N <- sum(w[!is.na(x)])
  expect_equal(N, 7.5)

  expect_equal(.prop_lower(x, w), .count_lower(x, w) / N)
  expect_equal(.prop_higher(x, w), .count_higher(x, w) / N)
  expect_equal(
    .prop_lower(x, w, include_center = FALSE),
    .count_lower(x, w, include_center = FALSE) / N
  )
  expect_equal(
    .prop_higher(x, w, include_center = FALSE),
    .count_higher(x, w, include_center = FALSE) / N
  )
  expect_equal(
    .prop_lower(x, w, cutoff = 1.5),
    .count_lower(x, w, cutoff = 1.5) / N
  )
  expect_equal(
    .prop_higher(x, w, cutoff = 1.5),
    .count_higher(x, w, cutoff = 1.5) / N
  )
  expect_equal(
    .prop_lower(x, w, exclude_fill_values = "N"),
    .count_lower(x, w, exclude_fill_values = "N") / N
  )
  expect_equal(
    .prop_higher(x, w, exclude_fill_values = "N"),
    .count_higher(x, w, exclude_fill_values = "N") / N
  )
})

test_that(".label_ratio_abs() works", {
  expect_equal(.label_ratio_abs()(45, 150), "45/150")
  expect_equal(
    .label_ratio_abs()(c(0, 3, 45), 150),
    c("0/150", "3/150", "45/150")
  )
  # hide_below is applied to the count
  expect_equal(
    .label_ratio_abs(hide_below = .05)(c(0, 3), 150),
    c("", "3/150")
  )
  # weighted counts are rounded to integers
  expect_equal(.label_ratio_abs()(7.8, 13.6), "8/14")
  # custom accuracy
  expect_equal(.label_ratio_abs(accuracy = .1)(2.34, 5.67), "2.3/5.7")
})

test_that("gglikert() labels_type works", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(
      c("SD", "SD", "D", "N", "A", "SA"),
      levels = likert_levels
    )
  )

  layer_labels <- function(plot, i = 2) {
    sort(ggplot2::ggplot_build(plot)$data[[i]]$label)
  }

  # prop (default)
  expect_equal(
    layer_labels(gglikert(df, labels_accuracy = 1)),
    c("17%", "17%", "17%", "17%", "33%")
  )
  # count
  expect_equal(
    layer_labels(gglikert(df, labels_type = "count")),
    c("1", "1", "1", "1", "2")
  )
  # ratio
  expect_equal(
    layer_labels(gglikert(df, labels_type = "ratio")),
    c("1/6", "1/6", "1/6", "1/6", "2/6")
  )
  # a fixed color does not change the labels
  expect_equal(
    layer_labels(
      gglikert(df, labels_type = "count", labels_color = "red")
    ),
    c("1", "1", "1", "1", "2")
  )
  # zero counts are hidden by default, shown with hide_below = NULL
  df2 <- dplyr::tibble(
    q1 = factor(c("SD", "SD", "N", "A", "SA", "SA"), levels = likert_levels)
  )
  expect_equal(
    layer_labels(
      gglikert(df2, labels_type = "count", labels_hide_below = NULL)
    ),
    c("0", "1", "1", "2", "2")
  )
  expect_equal(
    layer_labels(gglikert(df2, labels_type = "count")),
    c("", "1", "1", "2", "2")
  )
  # weighted counts are rounded to integers
  dfw <- dplyr::tibble(
    q1 = factor(
      c("SD", "SD", "D", "N", "A", "SA"),
      levels = likert_levels
    ),
    w = c(1.5, 1.5, 1, 1, 1, 1)
  )
  expect_equal(
    layer_labels(
      gglikert(dfw, include = q1, weights = w, labels_type = "count")
    ),
    c("1", "1", "1", "1", "3")
  )
  expect_equal(
    layer_labels(
      gglikert(dfw, include = q1, weights = w, labels_type = "ratio")
    ),
    c("1/7", "1/7", "1/7", "1/7", "3/7")
  )
  # ratios are computed within each facet
  # (SD and D are not observed in group B: their zero counts are hidden)
  dff <- dplyr::tibble(
    q1 = factor(
      c("SD", "D", "N", "A", "SA", "SD", "SA", "A", "N"),
      levels = likert_levels
    ),
    grp = c(rep("A", 6), rep("B", 3))
  )
  expect_equal(
    layer_labels(
      gglikert(dff, include = q1, labels_type = "ratio",
        facet_cols = vars(grp)
      )
    ),
    c("", "", "1/3", "1/3", "1/3", "1/6", "1/6", "1/6", "1/6", "2/6")
  )
  # invalid value
  expect_error(gglikert(df, labels_type = "counts"))
})

test_that("gglikert() totals_type works", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(
      c("SD", "SD", "D", "N", "A", "SA"),
      levels = likert_levels
    )
  )

  totals_labels <- function(plot) {
    sort(ggplot2::ggplot_build(plot)$data[[3]]$label)
  }

  # prop (default): lower = SD + D = 3/6, higher = A + SA = 2/6
  expect_equal(
    totals_labels(gglikert(df)),
    c("33%", "50%")
  )
  # count
  expect_equal(
    totals_labels(gglikert(df, totals_type = "count")),
    c("2", "3")
  )
  # ratio
  expect_equal(
    totals_labels(gglikert(df, totals_type = "ratio")),
    c("2/6", "3/6")
  )
  # totals_type defaults to labels_type (as totals_size does)
  expect_equal(
    totals_labels(gglikert(df, labels_type = "count")),
    c("2", "3")
  )
  # ...and can be overridden
  expect_equal(
    totals_labels(
      gglikert(df, labels_type = "count", totals_type = "prop")
    ),
    c("33%", "50%")
  )
  # weighted totals
  dfw <- dplyr::tibble(
    q1 = factor(
      c("SD", "SD", "D", "N", "A", "SA"),
      levels = likert_levels
    ),
    w = c(1.5, 1.5, 1, 1, 1, 1)
  )
  expect_equal(
    totals_labels(
      gglikert(dfw, include = q1, weights = w, totals_type = "count")
    ),
    c("2", "4")
  )
  expect_equal(
    totals_labels(
      gglikert(dfw, include = q1, weights = w, totals_type = "ratio")
    ),
    c("2/7", "4/7")
  )
})

test_that("gglikert_stacked() and gglikert_side() handle numeric y", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("N", "A", "A", "SA", "SD"), levels = likert_levels)
  )
  # a numeric column left out of `include` stays numeric after the pivot
  df_grp <- dplyr::tibble(
    q1 = factor(c("SD", "D", "N", "A", "SA"), levels = likert_levels),
    grp = c(1, 2, 3, 4, 5)
  )

  expect_error(
    gglikert_stacked(df, y = dplyr::everything()),
    "should select only one column"
  )
  # non-factor y columns are converted to factors
  expect_s3_class(
    gglikert_stacked(df_grp, include = q1, y = grp),
    "ggplot"
  )
  # coord_ratio is computed from unique values for non-factors
  expect_s3_class(
    gglikert_side(df_grp, side_values = "x", include = q1, y = grp),
    "patchwork"
  )
})

test_that("gglikert_stacked() labels_type works", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(
      c("SD", "SD", "D", "N", "A", "SA"),
      levels = likert_levels
    )
  )

  layer_labels <- function(plot, i = 2) {
    sort(ggplot2::ggplot_build(plot)$data[[i]]$label)
  }

  # prop (default)
  expect_equal(
    layer_labels(gglikert_stacked(df, labels_accuracy = 1)),
    c("17%", "17%", "17%", "17%", "33%")
  )
  # count
  expect_equal(
    layer_labels(gglikert_stacked(df, labels_type = "count")),
    c("1", "1", "1", "1", "2")
  )
  # ratio
  expect_equal(
    layer_labels(gglikert_stacked(df, labels_type = "ratio")),
    c("1/6", "1/6", "1/6", "1/6", "2/6")
  )
  # a fixed color does not change the labels
  expect_equal(
    layer_labels(
      gglikert_stacked(df, labels_type = "count", labels_color = "red")
    ),
    c("1", "1", "1", "1", "2")
  )
  # zero counts are hidden by default, shown with hide_below = NULL
  df2 <- dplyr::tibble(
    q1 = factor(c("SD", "SD", "N", "A", "SA", "SA"), levels = likert_levels)
  )
  expect_equal(
    layer_labels(
      gglikert_stacked(df2, labels_type = "count", labels_hide_below = NULL)
    ),
    c("0", "1", "1", "2", "2")
  )
  expect_equal(
    layer_labels(gglikert_stacked(df2, labels_type = "count")),
    c("", "1", "1", "2", "2")
  )
  # invalid value
  expect_error(gglikert_stacked(df, labels_type = "counts"))
})

test_that("gglikert_side() forwards labels_type and totals_type", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(
      c("SD", "SD", "D", "N", "A", "SA"),
      levels = likert_levels
    )
  )

  # p[[1]] is the left plot, p[[2]] the right one (side values)
  layer_labels <- function(plot, i = 2) {
    sort(ggplot2::ggplot_build(plot)$data[[i]]$label)
  }
  totals_labels <- function(plot) {
    sort(ggplot2::ggplot_build(plot)$data[[3]]$label)
  }

  # prop (default): the left plot excludes the side value ("N")
  p <- gglikert_side(df, side_values = "N", labels_accuracy = 1)
  expect_s3_class(p, "patchwork")
  expect_equal(layer_labels(p[[1]]), c("17%", "17%", "17%", "33%"))
  expect_equal(layer_labels(p[[2]]), "17%")
  expect_equal(totals_labels(p[[1]]), c("33%", "50%"))

  # count
  p <- gglikert_side(df, side_values = "N", labels_type = "count")
  expect_equal(layer_labels(p[[1]]), c("1", "1", "1", "2"))
  expect_equal(layer_labels(p[[2]]), "1")
  expect_equal(totals_labels(p[[1]]), c("2", "3"))

  # ratio
  p <- gglikert_side(df, side_values = "N", labels_type = "ratio")
  expect_equal(layer_labels(p[[1]]), c("1/6", "1/6", "1/6", "2/6"))
  expect_equal(layer_labels(p[[2]]), "1/6")
  expect_equal(totals_labels(p[[1]]), c("2/6", "3/6"))

  # totals_type can be overridden independently of labels_type
  p <- gglikert_side(
    df,
    side_values = "N",
    labels_type = "count",
    totals_type = "ratio"
  )
  expect_equal(layer_labels(p[[1]]), c("1", "1", "1", "2"))
  expect_equal(totals_labels(p[[1]]), c("2/6", "3/6"))

  # invalid value
  expect_error(
    gglikert_side(df, side_values = "N", labels_type = "counts")
  )
})

test_that("gglikert_data() append_n_to_question works", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("SA", "A", "N", "D", "SD", "SD"), levels = likert_levels),
    q3 = factor(rep(NA_character_, 6), levels = likert_levels),
    w = c(1.5, 1.5, 1, 1, 1, 1)
  )

  # default: labels are unchanged
  expect_equal(
    levels(gglikert_data(df, include = q1:q3)$.question),
    c("q1", "q2", "q3")
  )

  # unweighted: number of non-missing answers
  d <- gglikert_data(df, include = q1:q3, append_n_to_question = "unweighted")
  expect_equal(
    levels(d$.question),
    c("q1 (n = 6)", "q2 (n = 6)", "q3 (n = 0)")
  )

  # weighted: sum of the weights of non-missing answers
  d <- gglikert_data(
    df,
    include = q1:q3,
    weights = w,
    append_n_to_question = "weighted"
  )
  expect_equal(
    levels(d$.question),
    c("q1 (n = 7)", "q2 (n = 7)", "q3 (n = 0)")
  )

  # the append comes after data_fun: custom functions based on the
  # original question labels still work
  f <- function(d) {
    d$.question <- forcats::fct_relevel(d$.question, "q3", "q1")
    d
  }
  expect_no_warning(
    d <- gglikert_data(
      df,
      include = q1:q3,
      data_fun = f,
      append_n_to_question = "unweighted"
    )
  )
  expect_equal(
    levels(d$.question),
    c("q3 (n = 0)", "q1 (n = 6)", "q2 (n = 6)")
  )

  # question labels not found in the data keep their label
  f2 <- function(d) {
    d$.question <- forcats::fct_expand(d$.question, "qX")
    d
  }
  d <- gglikert_data(
    df,
    include = q1:q2,
    data_fun = f2,
    append_n_to_question = "unweighted"
  )
  expect_equal(
    levels(d$.question),
    c("q1 (n = 6)", "q2 (n = 6)", "qX")
  )

  # invalid value
  expect_error(
    gglikert_data(df, append_n_to_question = "counts")
  )
})

test_that("gglikert*() forward append_n_to_question", {
  skip_if_not_installed("labelled")
  likert_levels <- c("SD", "D", "N", "A", "SA")
  df <- dplyr::tibble(
    q1 = factor(c("SD", "SD", "D", "N", "A", "SA"), levels = likert_levels),
    q2 = factor(c("SA", "A", "N", "D", "SD", "SD"), levels = likert_levels)
  )

  # gglikert(): y_reverse = TRUE by default, levels are reversed
  p <- gglikert(df, append_n_to_question = "unweighted")
  expect_equal(
    levels(p$data$.question),
    c("q2 (n = 6)", "q1 (n = 6)")
  )
  # default: unchanged
  expect_equal(
    levels(gglikert(df)$data$.question),
    c("q2", "q1")
  )

  # for gglikert_stacked()
  expect_equal(
    levels(
      gglikert_stacked(df, append_n_to_question = "unweighted")$data$.question
    ),
    c("q2 (n = 6)", "q1 (n = 6)")
  )

  # gglikert_side(): both panels
  p_side <- gglikert_side(
    df,
    side_values = "N",
    append_n_to_question = "unweighted"
  )
  expect_equal(
    levels(p_side[[1]]$data$.question),
    c("q2 (n = 6)", "q1 (n = 6)")
  )
  expect_equal(
    levels(p_side[[2]]$data$.question),
    c("q2 (n = 6)", "q1 (n = 6)")
  )

  # weighted
  dfw <- df
  dfw$w <- c(1.5, 1.5, 1, 1, 1, 1)
  p <- gglikert(
    dfw,
    include = q1:q2,
    weights = w,
    append_n_to_question = "weighted"
  )
  expect_equal(
    levels(p$data$.question),
    c("q2 (n = 7)", "q1 (n = 7)")
  )

  # invalid value
  expect_error(gglikert(df, append_n_to_question = "counts"))
})
