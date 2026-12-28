#' Weighted Median and Quantiles
#'
#' Compute the median or quantiles of a set of numbers which have weights
#' associated with them.
#'
#' @param x a numeric vector of values
#' @param w a numeric vector of weights
#' @param probs probabilities for which the quantiles should be computed, a
#' numeric vector of values between 0 and 1
#' @param na.rm a logical indicating whether to ignore `NA` values
#' @param type Integer specifying the rule for calculating the median or
#' quantile, corresponding to the rules available for `stats::quantile()`.
#' The only valid choices are type=1, 2 or 4. See Details.
#' @details
#' The `i`th observation `x[i]` is treated as having a weight proportional to
#' `w[i]`.
#'
#' The weighted median is the weighted quantile at probability 0.5.
#' For probability `p`, the target is `p` times the total weight:
#'
#' - if `type = 1`, the first value whose cumulative weight reaches the target
#'   is returned;
#' - if `type = 2`, the same rule applies, except that at an exact interior
#'   boundary the two adjacent values are averaged, as in [stats::quantile()];
#' - if `type = 4`, linear interpolation is performed.
#'
#' Note that the default rule for `weighted.median()` is `type = 2`, consistent
#' with the traditional definition of the median, while the default for
#' `weighted.quantile()` is `type = 4`.
#' @source These functions are adapted from their homonyms developed by Adrian
#' Baddeley in the `spatstat` package.
#' @returns A numeric vector.
#' @export
#' @examples
#' x <- 1:20
#' w <- runif(20)
#' weighted.median(x, w)
#' weighted.quantile(x, w)
weighted.median <- function(x, w, na.rm = TRUE, type = 2) {
  unname(weighted.quantile(x,
    probs = 0.5, w = w, na.rm = na.rm,
    type = type
  ))
}

#' @export
#' @rdname weighted.median
weighted.quantile <- function(x, w, probs = seq(0, 1, 0.25),
                              na.rm = TRUE, type = 4) {
  x <- as.numeric(as.vector(x))
  w <- as.numeric(as.vector(w))
  if (length(x) == 0) {
    return(NA)
  }
  stopifnot(length(x) == length(w))
  if (is.na(m <- match(type, c(1, 2, 4)))) {
    cli::cli_abort("Argument 'type' must equal 1, 2 or 4", call. = FALSE)
  }
  type <- c(1, 2, 4)[m]
  if (anyNA(x) || anyNA(w)) {
    ok <- !(is.na(x) | is.na(w))
    x <- x[ok]
    w <- w[ok]
  }
  if (length(x) == 0) {
    cli::cli_abort("At least one non-NA value is required")
  }
  stopifnot(all(w >= 0))
  if (all(w == 0)) {
    cli::cli_abort("All weights are zero", call. = FALSE)
  }
  # Only observations with positive mass belong in the interpolation.
  positive <- w > 0
  x <- x[positive]
  w <- w[positive]
  oo <- order(x)
  x <- x[oo]
  w <- w[oo]
  if (type == 2) {
    # Accumulate whole and fractional parts separately. The whole
    # parts sum to at most 2^52, so their running sums are exact.
    scaled <- w / max(w) / (length(w) * .Machine$double.eps)
    whole <- floor(scaled)
    cw <- cumsum(whole) + cumsum(scaled - whole)
    Fx <- cw / cw[length(w)]
  } else {
    Fx <- cumsum(w) / sum(w)
  }
  if (length(x) > 1) {
    result <- switch(as.character(type),
      `1` = stats::approx(Fx, x,
        xout = probs, ties = "ordered", rule = 2,
        method = "constant",
        f = 1
      )$y,
      `2` = {
        # The two inverses agree except at an interior cumulative weight.
        breaks <- Fx[-length(Fx)]
        tol <- 4 * .Machine$double.eps * probs
        lo <- findInterval(probs - tol, breaks, left.open = TRUE) + 1L
        hi <- findInterval(probs + tol, breaks) + 1L
        lo[probs >= 1] <- length(x)
        hi[probs <= 0] <- 1L
        x[lo] / 2 + x[hi] / 2
      },
      `4` = stats::approx(Fx,
        x,
        xout = probs, ties = "ordered", rule = 2,
        method = "linear"
      )$y
    )
  } else {
    result <- rep.int(x, length(probs))
  }
  names(result) <- paste0(
    format(100 * probs, trim = TRUE),
    "%"
  )
  result
}
