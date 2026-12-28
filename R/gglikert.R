#' Plotting Likert-type items
#'
#' Combines several factor variables using the same list of ordered levels
#' (e.g. Likert-type scales) into a unique data frame and generates a centered
#' bar plot.
#'
#' You could use `gglikert_data()` to just produce the dataset to be plotted.
#'
#' If variable labels have been defined (see [labelled::var_label()]), they will
#' be considered. You can also pass custom variable labels with the
#' `variable_labels` argument.
#'
#' `r lifecycle::badge("experimental")` `gglikert_side()` allows you to display
#' certain values (e.g. don't knows) on the side.
#'
#' @param data a data frame, a data frame extension (e.g. a tibble),
#' or a survey design object
#' @param include variables to include, accepts [tidy-select][dplyr::select]
#' syntax
#' @param weights optional variable name of a weighting variable,
#' accepts [tidy-select][dplyr::select] syntax
#' @param y name of the variable to be plotted on `y` axis (relevant when
#' `.question` is mapped to "facets"; see examples),
#' accepts [tidy-select][dplyr::select] syntax
#' @param variable_labels a named list or a named vector of custom variable
#' labels
#' @param sort should the factor defined by `factor_to_sort` be sorted according
#' to the answers (see `sort_method`)? One of "none" (default), "ascending" or
#' "descending"
#' @param sort_method method used to sort the variables: `"prop"` sort according
#' to the proportion of answers higher than the centered level, `"prop_lower"`
#' according to the proportion lower than the centered level, `"mean"`
#' considers the answer as a score and sorts according to the mean score,
#' `"median"` uses the median and the majority judgment rule for tie-breaking.
#' @param sort_prop_include_center when sorting with `"prop"` and if the number
#' of levels is uneven, should half of the central level be taken into account
#' to compute the proportion?
#' @param factor_to_sort name of the factor column to sort if `sort` is not
#' equal to `"none"`; by default the list of questions passed to `include`;
#' should be one factor column of the tibble returned by `gglikert_data()`;
#' accepts [tidy-select][dplyr::select] syntax
#' @param exclude_fill_values Vector of values that should not be displayed
#' (but still taken into account for computing proportions),
#' see [position_likert()]
#' @param cutoff number of categories to be displayed negatively (i.e. on the
#' left of the x axis or the bottom of the y axis), could be a decimal value:
#' `2` to display the first two categories negatively, `2.5` to display
#' the first two categories and half of the third negatively, `2.2` to display
#' the first two categories and a fifth of the third negatively (see examples).
#' By default (`NULL`), it will be equal to the number of categories divided
#' by 2, i.e. it will be centered.
#' @param data_fun for advanced usage, custom function to be applied to the
#' generated dataset at the end of `gglikert_data()`
#' @param append_n_to_question append the number of respondents to the
#' question labels, e.g. `"q1 (n = 45)"`: `"unweighted"` counts the
#' non-missing answers, `"weighted"` sums their weights; `"none"` (the
#' default) does not append anything. The number of respondents is computed
#' over the whole dataset, i.e. the same value is displayed in every facet
#' panel. The labels are modified at the very end of `gglikert_data()`,
#' after `data_fun`.
#' @param add_labels should percentage labels be added to the plot?
#' @param labels_type what to display in the labels: proportions (`"prop"`,
#' the default), weighted counts (`"count"`), or the ratio `count/denominator`
#' (`"ratio"`, e.g. `"45/150"`)? Note that bars are always displayed as
#' proportions, and the x axis is not affected by this argument.
#' @param labels_size size of the percentage labels
#' @param labels_color color of the percentage labels (`"auto"` to use
#' `hex_bw()` to determine a font color based on background color)
#' @param labels_accuracy accuracy of the percentages, see
#' [scales::label_percent()] (only used when `labels_type = "prop"`)
#' @param labels_suffix text displayed after the percentages, see
#' [scales::label_percent()] (only used when `labels_type = "prop"`)
#' @param labels_hide_below if provided, values below will be masked, see
#' [label_percent_abs()]; applied to proportions when `labels_type = "prop"`,
#' and to counts otherwise
#' @param add_totals should the total proportions of negative and positive
#' answers be added to plot? You could also use `"left"` or `"right"` to display
#' totals only on one side.
#' @param totals_type what to display in the totals (`"prop"`, `"count"` or
#' `"ratio"`, see `labels_type`); defaults to `labels_type`
#' @param totals_size size of the total proportions
#' @param totals_color color of the total proportions
#' @param totals_accuracy accuracy of the total proportions, see
#' [scales::label_percent()]
#' @param totals_suffix text displayed after the total proportions, see
#' [scales::label_percent()]
#' @param totals_fontface font face of the total proportions
#' @param totals_include_center if the number of levels is uneven, should half
#' of the center level be added to the total proportions?
#' @param totals_hjust horizontal adjustment of totals labels on the x axis
#' @param y_reverse should the y axis be reversed?
#' @param y_label_wrap number of characters per line for y axis labels, see
#' [scales::label_wrap()]
#' @param reverse_likert if `TRUE`, will reverse the default stacking order,
#' see [position_likert()]
#' @param width bar width, see [ggplot2::geom_bar()]
#' @param facet_rows,facet_cols A set of variables or expressions quoted by
#' [ggplot2::vars()] and defining faceting groups on the rows or columns
#' dimension (see examples)
#' @param facet_label_wrap number of characters per line for facet labels, see
#' [ggplot2::label_wrap_gen()]
#' @param symmetric should the x-axis be symmetric?
#' @return A `ggplot2` plot or a `tibble`.
#' @seealso `vignette("gglikert")`, [position_likert()], [stat_prop()]
#' @export
#' @examples
#' library(ggplot2)
#' library(dplyr)
#'
#' likert_levels <- c(
#'   "Strongly disagree",
#'   "Disagree",
#'   "Neither agree nor disagree",
#'   "Agree",
#'   "Strongly agree"
#' )
#' set.seed(42)
#' df <-
#'   tibble(
#'     q1 = sample(likert_levels, 150, replace = TRUE),
#'     q2 = sample(likert_levels, 150, replace = TRUE, prob = 5:1),
#'     q3 = sample(likert_levels, 150, replace = TRUE, prob = 1:5),
#'     q4 = sample(likert_levels, 150, replace = TRUE, prob = 1:5),
#'     q5 = sample(c(likert_levels, NA), 150, replace = TRUE),
#'     q6 = sample(likert_levels, 150, replace = TRUE, prob = c(1, 0, 1, 1, 0))
#'   ) |>
#'   mutate(across(everything(), ~ factor(.x, levels = likert_levels)))
#'
#' gglikert(df)
#'
#' \donttest{
#' gglikert(df, include = q1:3) +
#'   scale_fill_likert(pal = scales::brewer_pal(palette = "PRGn"))
#'
#' gglikert(df, sort = "ascending")
#'
#' gglikert(df, sort = "ascending", sort_prop_include_center = TRUE)
#'
#' gglikert(df, sort = "ascending", sort_method = "mean")
#'
#' gglikert(df, reverse_likert = TRUE)
#'
#' gglikert(df, add_totals = FALSE, add_labels = FALSE)
#'
#' # Counts or ratios instead of proportions (labels and totals)
#' gglikert(df, labels_type = "count")
#'
#' gglikert(df, labels_type = "ratio", labels_size = 2.5)
#'
#' gglikert(
#'   df,
#'   labels_type = "count",
#'   totals_type = "ratio",
#'   totals_include_center = TRUE
#' )
#'
#' gglikert(
#'   df,
#'   totals_include_center = TRUE,
#'   totals_hjust = .25,
#'   totals_size = 4.5,
#'   totals_fontface = "italic",
#'   totals_accuracy = .01,
#'   labels_accuracy = 1,
#'   labels_size = 2.5,
#'   labels_hide_below = .25,
#'   labels_suffix = " %"
#' )
#'
#' gglikert(df, exclude_fill_values = "Neither agree nor disagree")
#'
#' if (require("labelled")) {
#'   df |>
#'     set_variable_labels(
#'       q1 = "First question",
#'       q2 = "Second question"
#'     ) |>
#'     gglikert(
#'       variable_labels = c(
#'         q4 = "a custom label",
#'         q6 = "a very very very very very very very very very very long label"
#'       ),
#'       y_label_wrap = 25
#'     )
#' }
#'
#' # Facets
#' df_group <- df
#' df_group$group <- sample(c("A", "B"), 150, replace = TRUE)
#'
#' gglikert(df_group, q1:q6, facet_rows = vars(group))
#'
#' gglikert(df_group, q1:q6, facet_cols = vars(group))
#'
#' gglikert(df_group, q1:q6, y = "group", facet_rows = vars(.question))
#'
#' # Custom function to be applied on data
#' f <- function(d) {
#'   d$.question <- forcats::fct_relevel(d$.question, "q5", "q2")
#'   d
#' }
#' gglikert(df, include = q1:q6, data_fun = f)
#'
#' # Append the number of respondents to the question labels
#' gglikert(df, append_n_to_question = "unweighted")
#'
#' # Custom center
#' gglikert(df, cutoff = 2)
#'
#' gglikert(df, cutoff = 1)
#'
#' gglikert(df, cutoff = 1, symmetric = TRUE)
#'
#' }
gglikert <- function(data,
                     include = dplyr::everything(),
                     weights = NULL,
                     y = ".question",
                     variable_labels = NULL,
                     sort = c("none", "ascending", "descending"),
                     sort_method = c("prop", "prop_lower", "mean", "median"),
                     sort_prop_include_center = totals_include_center,
                     factor_to_sort = ".question",
                     exclude_fill_values = NULL,
                     cutoff = NULL,
                     data_fun = NULL,
                     append_n_to_question = c(
                       "none", "unweighted", "weighted"
                     ),
                     add_labels = TRUE,
                     labels_type = c("prop", "count", "ratio"),
                     labels_size = 3.5,
                     labels_color = "auto",
                     labels_accuracy = 1,
                     labels_suffix = "%",
                     labels_hide_below = .05,
                     add_totals = TRUE,
                     totals_type = labels_type,
                     totals_size = labels_size,
                     totals_color = "black",
                     totals_accuracy = labels_accuracy,
                     totals_suffix = labels_suffix,
                     totals_fontface = "bold",
                     totals_include_center = FALSE,
                     totals_hjust = .1,
                     y_reverse = TRUE,
                     y_label_wrap = 50,
                     reverse_likert = FALSE,
                     width = .9,
                     facet_rows = NULL,
                     facet_cols = NULL,
                     facet_label_wrap = 50,
                     symmetric = FALSE) {
  labels_type <- match.arg(labels_type)
  totals_type <- match.arg(totals_type, c("prop", "count", "ratio"))

  data <-
    gglikert_data(
      data,
      {{ include }},
      weights = {{ weights }},
      variable_labels = variable_labels,
      sort = sort,
      sort_method = sort_method,
      sort_prop_include_center = sort_prop_include_center,
      factor_to_sort = {{ factor_to_sort }},
      exclude_fill_values = exclude_fill_values,
      cutoff = cutoff,
      data_fun = data_fun,
      append_n_to_question = append_n_to_question
    )

  y <- data |> dplyr::select({{ y }}) |> colnames()
  if (length(y) != 1) cli::cli_abort("{.arg y} should select only one column.")

  if (!is.factor(data[[y]])) {
    data[[y]] <- factor(data[[y]])
  }

  if (y_reverse) {
    data[[y]] <- data[[y]] |> forcats::fct_rev()
  }

  p <- ggplot(data) +
    aes(
      y = .data[[y]],
      fill = .data[[".answer"]],
      by = .data[[y]],
      weight = .data[[".weights"]]
    ) +
    geom_bar(
      position = position_likert(
        reverse = reverse_likert,
        exclude_fill_values = exclude_fill_values,
        cutoff = cutoff
      ),
      stat = StatProp,
      complete = "fill",
      width = width
    )

  if (add_labels) {
    label_mapping <- switch(labels_type,
      prop = aes(
        label = label_percent_abs(
          hide_below = labels_hide_below,
          accuracy = labels_accuracy,
          suffix = labels_suffix
        )(after_stat(prop))
      ),
      count = aes(
        label = label_number_abs(
          hide_below = labels_hide_below,
          accuracy = 1
        )(after_stat(count))
      ),
      ratio = aes(
        label = .label_ratio_abs(
          hide_below = labels_hide_below,
          accuracy = 1
        )(after_stat(count), after_stat(denominator))
      )
    )

    if (labels_color == "auto") {
      p <- p +
        geom_text(
          mapping = aes(
            !!!label_mapping,
            color = after_scale(hex_bw(.data$fill))
          ),
          stat = StatProp,
          complete = "fill",
          position = position_likert(
            vjust = .5,
            reverse = reverse_likert,
            exclude_fill_values = exclude_fill_values,
            cutoff = cutoff
          ),
          size = labels_size
        )
    } else {
      p <- p +
        geom_text(
          mapping = label_mapping,
          stat = StatProp,
          complete = "fill",
          position = position_likert(
            vjust = .5,
            reverse = reverse_likert,
            exclude_fill_values = exclude_fill_values,
            cutoff = cutoff
          ),
          size = labels_size,
          color = labels_color
        )
    }
  }

  if (!isFALSE(add_totals)) {
    d <- data
    if (reverse_likert) d$.answer <- forcats::fct_rev(d$.answer)
    dtot <- d |>
      dplyr::group_by(.data[[y]], !!!facet_rows, !!!facet_cols) |>
      dplyr::summarise(
        prop_lower = .prop_lower(
          .data$.answer,
          .data$.weights,
          include_center = TRUE,
          exclude_fill_values = exclude_fill_values,
          cutoff = cutoff
        ),
        prop_higher = .prop_higher(
          .data$.answer,
          .data$.weights,
          include_center = TRUE,
          exclude_fill_values = exclude_fill_values,
          cutoff = cutoff
        ),
        n = sum(
          as.integer(!is.na(.data$.answer)) * .data$.weights
        ),
        count_lower = .count_lower(
          .data$.answer,
          .data$.weights,
          include_center = totals_include_center,
          exclude_fill_values = exclude_fill_values,
          cutoff = cutoff
        ),
        count_higher = .count_higher(
          .data$.answer,
          .data$.weights,
          include_center = totals_include_center,
          exclude_fill_values = exclude_fill_values,
          cutoff = cutoff
        )
      ) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        label_lower = switch(
          totals_type,
          prop = label_percent_abs(
            accuracy = totals_accuracy,
            suffix = totals_suffix
          )(.data$count_lower / .data$n),
          count = label_number_abs(accuracy = 1)(.data$count_lower),
          ratio = .label_ratio_abs(accuracy = 1)(
            .data$count_lower,
            .data$n
          )
        ),
        label_higher = switch(
          totals_type,
          prop = label_percent_abs(
            accuracy = totals_accuracy,
            suffix = totals_suffix
          )(.data$count_higher / .data$n),
          count = label_number_abs(accuracy = 1)(.data$count_higher),
          ratio = .label_ratio_abs(accuracy = 1)(
            .data$count_higher,
            .data$n
          )
        ),
        x_lower = dplyr::if_else(
          symmetric,
          -1 * max(.data$prop_lower, .data$prop_higher) - totals_hjust,
          -1 * max(.data$prop_lower) - totals_hjust
        ),
        x_higher = dplyr::if_else(
          symmetric,
          max(.data$prop_higher, .data$prop_lower) + totals_hjust,
          max(.data$prop_higher) + totals_hjust
        )
      ) |>
      dplyr::group_by(!!!facet_rows, !!!facet_cols)
    dtot <- dplyr::bind_rows(
      dtot |>
        dplyr::select(
          dplyr::all_of(c(y, x = "x_lower", label = "label_lower")),
          dplyr::group_cols()
        ),
      dtot |>
        dplyr::select(
          dplyr::all_of(c(y, x = "x_higher", label = "label_higher")),
          dplyr::group_cols()
        )
    )

    if (identical(add_totals, "left"))
      dtot <- dtot |> dplyr::filter(.data$x < 0)
    if (identical(add_totals, "right"))
      dtot <- dtot |> dplyr::filter(.data$x > 0)

    p <- p +
      geom_text(
        mapping = aes(
          y = .data[[y]],
          x = .data[["x"]],
          label = .data[["label"]],
          fill = NULL,
          by = NULL,
          weight = NULL
        ),
        data = dtot,
        size = totals_size,
        color = totals_color,
        fontface = totals_fontface
      )
  }

  if (symmetric) {
    p <- p +
      scale_x_continuous(
        labels = label_percent_abs(suffix = labels_suffix),
        limits = symmetric_limits
      )
  } else {
    p <- p +
      scale_x_continuous(labels = label_percent_abs(suffix = labels_suffix))
  }

  p <- p +
    labs(x = NULL, y = NULL, fill = NULL) +
    scale_y_discrete(labels = scales::label_wrap(y_label_wrap)) +
    theme_light() +
    theme(
      legend.position = "bottom",
      panel.grid.major.y = element_blank()
    ) +
    scale_fill_likert(cutoff = cutoff) +
    guides(fill = guide_legend(reverse = reverse_likert))

  p + facet_grid(
    rows = facet_rows, cols = facet_cols,
    labeller = ggplot2::label_wrap_gen(facet_label_wrap)
  )
}

#' @rdname gglikert
#' @export
gglikert_data <- function(data,
                          include = dplyr::everything(),
                          weights = NULL,
                          variable_labels = NULL,
                          sort = c("none", "ascending", "descending"),
                          sort_method = c(
                            "prop", "prop_lower", "mean", "median"
                          ),
                          sort_prop_include_center = TRUE,
                          factor_to_sort = ".question",
                          exclude_fill_values = NULL,
                          cutoff = NULL,
                          data_fun = NULL,
                          append_n_to_question = c(
                            "none", "unweighted", "weighted"
                          )) {
  rlang::check_installed("labelled")

  # hidden feature to bypass the computation of data
  if (identical(data_fun, "as_is")) return(data)

  if (inherits(data, "survey.design")) {
    survey_weights <- stats::weights(data)
    data <- data$variables
    weights <- enquo(weights)
    if (!rlang::quo_is_null(weights))
      cli::cli_abort(paste(
        "{.arg data} is a survey object:",
        "you can't pass a {.arg weights} argument.",
        "Survey weights from the survey object will automatically be retrieved."
      ))
    data$survey_weights <- survey_weights
    weights <- "survey_weights"
  }

  sort <- match.arg(sort)
  sort_method <- match.arg(sort_method)
  append_n_to_question <- match.arg(append_n_to_question)

  variables <- data |> dplyr::select({{ include }}) |> colnames()

  weights_var <- data |> dplyr::select({{ weights }}) |> colnames()
  if (length(weights_var) > 1)
    cli::cli_abort("{.arg weights} should select only one column.")
  if (length(weights_var) == 0) {
    data$.weights <- 1
  } else {
    data$.weights <- data[[weights_var]]
  }
  if (!is.numeric(data$.weights)) {
    cli::cli_abort("{.arg weights} should correspond to a numerical variable.")
  }

  if (is.list(variable_labels)) {
    variable_labels <- unlist(variable_labels)
  }
  data_labels <- data |>
    labelled::var_label(unlist = TRUE, null_action = "fill")
  if (!is.null(variable_labels)) {
    data_labels[names(variable_labels)] <- variable_labels
  }
  data_labels <- data_labels[variables]

  data <- data |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(variables), .fns = labelled::to_factor)
    )

  data <- data |>
    dplyr::mutate(
      dplyr::bind_cols(forcats::fct_unify(data[, variables, drop = FALSE]))
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(variables),
      names_to = ".question",
      values_to = ".answer"
    )

  data$.question <- data_labels[data$.question] |>
    forcats::fct_inorder()

  factor_to_sort <- data |> dplyr::select({{ factor_to_sort }}) |> colnames()
  if (length(factor_to_sort) != 1)
    cli::cli_abort("{.arg factor_to_sort} should select only one column.")

  if (sort == "ascending" && sort_method == "prop") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .prop_higher,
        include_center = sort_prop_include_center,
        exclude_fill_values = exclude_fill_values,
        cutoff = cutoff,
        .na_rm = FALSE,
        .desc = FALSE
      )
  }
  if (sort == "descending" && sort_method == "prop") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .prop_higher,
        include_center = sort_prop_include_center,
        exclude_fill_values = exclude_fill_values,
        cutoff = cutoff,
        .na_rm = FALSE,
        .desc = TRUE
      )
  }
  if (sort == "ascending" && sort_method == "prop_lower") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .prop_lower,
        include_center = sort_prop_include_center,
        exclude_fill_values = exclude_fill_values,
        cutoff = cutoff,
        .na_rm = FALSE,
        .desc = FALSE
      )
  }
  if (sort == "descending" && sort_method == "prop_lower") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .prop_lower,
        include_center = sort_prop_include_center,
        exclude_fill_values = exclude_fill_values,
        cutoff = cutoff,
        .na_rm = FALSE,
        .desc = TRUE
      )
  }
  if (sort == "ascending" && sort_method == "mean") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .sort_mean,
        exclude_fill_values = exclude_fill_values,
        .na_rm = FALSE,
        .desc = FALSE
      )
  }
  if (sort == "descending" && sort_method == "mean") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .sort_mean,
        exclude_fill_values = exclude_fill_values,
        .na_rm = FALSE,
        .desc = TRUE
      )
  }
  if (sort == "ascending" && sort_method == "median") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .sort_median,
        exclude_fill_values = exclude_fill_values,
        .na_rm = FALSE,
        .desc = FALSE
      )
  }
  if (sort == "descending" && sort_method == "median") {
    data[[factor_to_sort]] <- data[[factor_to_sort]] |>
      forcats::fct_reorder2(
        data$.answer,
        data$.weights,
        .fun = .sort_median,
        exclude_fill_values = exclude_fill_values,
        .na_rm = FALSE,
        .desc = TRUE
      )
  }

  if (!is.null(data_fun)) {
    if (!is.function(data_fun))
      cli::cli_abort("{arg data_fun} should be a function.")
    data <- data_fun(data)
  }

  # appending n must come after data_fun so that custom functions based on
  # the original question labels still work
  if (append_n_to_question != "none") {
    data <- .append_n_to_question(data, append_n_to_question)
  }

  names(data$.question) <- NULL

  data
}

# Append the number of respondents to the question labels,
# e.g. "q1" becomes "q1 (n = 45)"
# `type` is "unweighted" (number of non-missing answers) or "weighted"
# (sum of the weights of the non-missing answers)
.append_n_to_question <- function(data, type) {
  if (type == "weighted") {
    n <- data |>
      dplyr::group_by(.data$.question) |>
      dplyr::summarise(
        n = sum(.data$.weights[!is.na(.data$.answer)]),
        .groups = "drop"
      )
  } else {
    n <- data |>
      dplyr::group_by(.data$.question) |>
      dplyr::summarise(
        n = sum(!is.na(.data$.answer)),
        .groups = "drop"
      )
  }

  q <- data$.question
  lv <- if (is.factor(q)) levels(q) else unique(as.character(q))
  new_lv <- lv
  idx <- match(as.character(lv), as.character(n$.question))
  ok <- !is.na(idx)
  new_lv[ok] <- paste0(
    lv[ok],
    " (n = ",
    scales::label_number(accuracy = 1)(n$n[idx[ok]]),
    ")"
  )
  data$.question <- factor(q, levels = lv, labels = new_lv)

  data
}

# Compute the (weighted) number of answers being higher than the center
# Option to include the centre (if yes, only half taken into account)
.count_higher <- function(x, w, include_center = TRUE,
                          exclude_fill_values = NULL,
                          cutoff = NULL) {
  if (!is.factor(x)) x <- factor(x)
  if (!is.null(exclude_fill_values)) {
    l <- levels(x)
    l <- l[!l %in% exclude_fill_values]
    x <- factor(x, levels = l)
  }
  if (is.null(cutoff)) cutoff <- length(levels(x)) / 2
  x <- as.numeric(x)
  m <- ceiling(cutoff)
  sum(
    w * as.integer(x >= cutoff + 1),
    include_center * w * (x == m) * (m - cutoff),
    na.rm = TRUE
  )
}

# Compute the proportion being higher than the center
# Option to include the centre (if yes, only half taken into account)
.prop_higher <- function(x, w, include_center = TRUE,
                         exclude_fill_values = NULL,
                         cutoff = NULL) {
  N <- sum(as.integer(!is.na(x)) * w)
  .count_higher(x, w, include_center, exclude_fill_values, cutoff) / N
}

# Compute the (weighted) number of answers being lower than the center
# Option to include the centre (if yes, only half taken into account)
.count_lower <- function(x, w, include_center = TRUE,
                         exclude_fill_values = NULL,
                         cutoff = NULL) {
  if (!is.factor(x)) x <- factor(x)
  if (!is.null(exclude_fill_values)) {
    l <- levels(x)
    l <- l[!l %in% exclude_fill_values]
    x <- factor(x, levels = l)
  }
  if (is.null(cutoff)) cutoff <- length(levels(x)) / 2
  x <- as.numeric(x)
  m <- ceiling(cutoff)
  sum(
    w * as.integer(x <= cutoff),
    include_center * w * (x == m) * (cutoff %% 1),
    na.rm = TRUE
  )
}

# Compute the proportion being lower than the center
# Option to include the centre (if yes, only half taken into account)
.prop_lower <- function(x, w, include_center = TRUE,
                        exclude_fill_values = NULL,
                        cutoff = NULL) {
  N <- sum(as.integer(!is.na(x)) * w)
  .count_lower(x, w, include_center, exclude_fill_values, cutoff) / N
}

#' @importFrom stats weighted.mean
.sort_mean <- function(x, w, exclude_fill_values = NULL) {
  if (!is.factor(x)) x <- factor(x)
  if (!is.null(exclude_fill_values)) {
    l <- levels(x)
    l <- l[!l %in% exclude_fill_values]
    x <- factor(x, levels = l)
  }
  x <- as.integer(x)
  stats::weighted.mean(x, w, na.rm = TRUE)
}

.sort_median <- function(x, w, exclude_fill_values = NULL) {
  if (!is.factor(x)) x <- factor(x)
  if (!is.null(exclude_fill_values)) {
    l <- levels(x)
    l <- l[!l %in% exclude_fill_values]
    x <- factor(x, levels = l)
  }
  x <- as.integer(x)
  med <- weighted.median(x, w, na.rm = TRUE)
  med +
    stats::weighted.mean(x > med, w, na.rm = TRUE) -
    stats::weighted.mean(x < med, w, na.rm = TRUE)
}

# Label the ratio "count/denominator" (e.g. "45/150")
# `hide_below` is applied to the count
.label_ratio_abs <- function(hide_below = NULL, accuracy = 1) {
  function(count, denominator) {
    res <- paste0(
      scales::label_number(accuracy = accuracy)(count), "/",
      scales::label_number(accuracy = accuracy)(denominator)
    )
    if (!is.null(hide_below)) {
      res[count < hide_below] <- ""
    }
    res
  }
}

#' @rdname gglikert
#' @param add_median_line add a vertical line at 50%?
#' @param reverse_fill if `TRUE`, will reverse the default stacking order,
#' see [ggplot2::position_fill()]
#' @export
#' @examples
#' gglikert_stacked(df, q1:q6)
#'
#' gglikert_stacked(df, q1:q6, add_median_line = TRUE, sort = "asc")
#'
#' gglikert_stacked(df, q1:q6, labels_type = "ratio")
#'
#' \donttest{
#' gglikert_stacked(df_group, q1:q6, y = "group", add_median_line = TRUE) +
#'   facet_grid(rows = vars(.question))
#' }
gglikert_stacked <- function(data,
                             include = dplyr::everything(),
                             weights = NULL,
                             y = ".question",
                             variable_labels = NULL,
                             sort = c("none", "ascending", "descending"),
                             sort_method = c(
                               "prop", "prop_lower", "mean", "median"
                             ),
                             sort_prop_include_center = FALSE,
                             factor_to_sort = ".question",
                             data_fun = NULL,
                             append_n_to_question = c(
                               "none", "unweighted", "weighted"
                             ),
                             add_labels = TRUE,
                             labels_type = c("prop", "count", "ratio"),
                             labels_size = 3.5,
                             labels_color = "auto",
                             labels_accuracy = 1,
                             labels_suffix = "%",
                             labels_hide_below = .05,
                             add_median_line = FALSE,
                             y_reverse = TRUE,
                             y_label_wrap = 50,
                             reverse_fill = TRUE,
                             width = .9) {
  labels_type <- match.arg(labels_type)

  data <-
    gglikert_data(
      data,
      {{ include }},
      weights = {{ weights }},
      variable_labels = variable_labels,
      sort = sort,
      sort_method = sort_method,
      sort_prop_include_center = sort_prop_include_center,
      factor_to_sort = {{ factor_to_sort }},
      exclude_fill_values = NULL,
      data_fun = data_fun,
      append_n_to_question = append_n_to_question
    )

  y <- data |> dplyr::select({{ y }}) |> colnames()
  if (length(y) != 1) cli::cli_abort("{.arg y} should select only one column.")

  if (!is.factor(data[[y]])) {
    data[[y]] <- factor(data[[y]])
  }

  if (y_reverse) {
    data[[y]] <- data[[y]] |> forcats::fct_rev()
  }

  p <- ggplot(data) +
    aes(
      y = .data[[y]],
      fill = .data[[".answer"]],
      by = .data[[y]],
      weight = .data[[".weights"]]
    ) +
    geom_bar(
      position = position_fill(reverse = reverse_fill),
      stat = StatProp,
      complete = "fill",
      width = width
    )

  if (add_labels) {
    label_mapping <- switch(labels_type,
      prop = aes(
        label = label_percent_abs(
          hide_below = labels_hide_below,
          accuracy = labels_accuracy,
          suffix = labels_suffix
        )(after_stat(prop))
      ),
      count = aes(
        label = label_number_abs(
          hide_below = labels_hide_below,
          accuracy = 1
        )(after_stat(count))
      ),
      ratio = aes(
        label = .label_ratio_abs(
          hide_below = labels_hide_below,
          accuracy = 1
        )(after_stat(count), after_stat(denominator))
      )
    )

    if (labels_color == "auto") {
      p <- p +
        geom_text(
          mapping = aes(
            !!!label_mapping,
            color = after_scale(hex_bw(.data$fill))
          ),
          stat = StatProp,
          complete = "fill",
          position = position_fill(
            vjust = .5,
            reverse = reverse_fill
          ),
          size = labels_size
        )
    } else {
      p <- p +
        geom_text(
          mapping = label_mapping,
          stat = StatProp,
          complete = "fill",
          position = position_fill(
            vjust = .5,
            reverse = reverse_fill
          ),
          size = labels_size,
          color = labels_color
        )
    }
  }

  if (add_median_line) {
    p <- p +
      ggplot2::geom_vline(xintercept = .5)
  }

  p <- p +
    labs(x = NULL, y = NULL, fill = NULL) +
    scale_x_continuous(labels = label_percent_abs()) +
    scale_y_discrete(labels = scales::label_wrap(y_label_wrap)) +
    theme_light() +
    theme(
      legend.position = "bottom",
      panel.grid.major.y = element_blank()
    ) +
    scale_fill_extended() +
    guides(fill = guide_legend(reverse = !reverse_fill))

  p
}

#' @rdname gglikert
#' @param side_values values to be displayed on the side
#' @param coord_ratio aspect ratio between x and y axis.
#' @export
#' @examples
#' gglikert_side(df, side_values = "Neither agree nor disagree")
#'
#' gglikert_side(
#'   df,
#'   side_values = "Neither agree nor disagree",
#'   coord_ratio = 1/3
#' )
#'
#' gglikert_side(
#'   df,
#'   side_values = "Neither agree nor disagree",
#'   cutoff = 0,
#'   add_totals = FALSE
#' )
#'
#' gglikert_side(
#'   df,
#'   side_values = "Neither agree nor disagree",
#'   labels_type = "ratio"
#' )
gglikert_side <- function(
  data,
  include = dplyr::everything(),
  side_values,
  weights = NULL,
  y = ".question",
  variable_labels = NULL,
  sort = c("none", "ascending", "descending"),
  sort_method = c("prop", "prop_lower", "mean", "median"),
  sort_prop_include_center = totals_include_center,
  factor_to_sort = ".question",
  cutoff = NULL,
  data_fun = NULL,
  append_n_to_question = c("none", "unweighted", "weighted"),
  add_labels = TRUE,
  labels_type = c("prop", "count", "ratio"),
  labels_size = 3.5,
  labels_color = "auto",
  labels_accuracy = 1,
  labels_suffix = "%",
  labels_hide_below = .05,
  add_totals = TRUE,
  totals_type = labels_type,
  totals_size = labels_size,
  totals_color = "black",
  totals_accuracy = labels_accuracy,
  totals_suffix = labels_suffix,
  totals_fontface = "bold",
  totals_include_center = FALSE,
  totals_hjust = .1,
  y_reverse = TRUE,
  y_label_wrap = 50,
  reverse_likert = FALSE,
  width = .9,
  facet_rows = NULL,
  facet_cols = NULL,
  facet_label_wrap = 50,
  symmetric = FALSE,
  coord_ratio = NULL
) {
  labels_type <- match.arg(labels_type)
  totals_type <- match.arg(totals_type, c("prop", "count", "ratio"))

  if (!is.character(side_values))
    cli::cli_abort("{.arg side_values} should be character.")

  data <-
    gglikert_data(
      data,
      {{ include }},
      weights = {{ weights }},
      variable_labels = variable_labels,
      sort = sort,
      sort_method = sort_method,
      sort_prop_include_center = sort_prop_include_center,
      factor_to_sort = {{ factor_to_sort }},
      exclude_fill_values = side_values,
      cutoff = cutoff,
      data_fun = data_fun,
      append_n_to_question = append_n_to_question
    )

  y <- data |> dplyr::select({{ y }}) |> colnames()

  if (is.null(coord_ratio)) {
    if (is.factor(data[[y]])) {
      coord_ratio <- 1 / length(levels(data[[y]]))
    } else {
      coord_ratio <- 1 / length(unique(data[[y]]))
    }
  }

  # left plot
  lp <-
    data |>
    gglikert(
      weights = {{ weights }},
      y = {{ y }},
      exclude_fill_values = side_values,
      cutoff = cutoff,
      data_fun = "as_is",
      add_labels = add_labels,
      labels_type = labels_type,
      labels_size = labels_size,
      labels_color = labels_color,
      labels_accuracy = labels_accuracy,
      labels_suffix = labels_suffix,
      labels_hide_below = labels_hide_below,
      add_totals = add_totals,
      totals_type = totals_type,
      totals_size = totals_size,
      totals_color = totals_color,
      totals_accuracy = totals_accuracy,
      totals_suffix = totals_suffix,
      totals_fontface = totals_fontface,
      totals_include_center = totals_include_center,
      totals_hjust = totals_hjust,
      y_reverse = y_reverse,
      y_label_wrap = y_label_wrap,
      reverse_likert = reverse_likert,
      width = width,
      facet_rows = facet_rows,
      facet_cols = facet_cols,
      facet_label_wrap = facet_label_wrap,
      symmetric = symmetric
    ) +
    coord_fixed(ratio = coord_ratio)

  # right plot

  l <- levels(data$.answer)

  rp <-
    data |>
    gglikert(
      weights = {{ weights }},
      y = {{ y }},
      exclude_fill_values = l[!l %in% side_values],
      cutoff = 0,
      data_fun = "as_is",
      add_labels = add_labels,
      labels_type = labels_type,
      labels_size = labels_size,
      labels_color = labels_color,
      labels_accuracy = labels_accuracy,
      labels_suffix = labels_suffix,
      labels_hide_below = labels_hide_below,
      add_totals = FALSE,
      y_reverse = y_reverse,
      y_label_wrap = y_label_wrap,
      reverse_likert = reverse_likert,
      width = width,
      facet_rows = facet_rows,
      facet_cols = facet_cols,
      facet_label_wrap = facet_label_wrap,
      symmetric = symmetric
    ) +
    coord_fixed(ratio = coord_ratio) +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank()
    )

  suppressMessages(
    if (length(side_values) == 1) {
      rp <- rp + ggplot2::scale_fill_manual(values = "grey40")
    } else {
      rp <- rp + ggplot2::scale_fill_brewer(palette = "Greys")
    }
  )

  patchwork::wrap_plots(lp, rp, nrow = 1)
}
