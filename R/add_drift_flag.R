#' @title Flag sensor drift in optical measurements
#' @export
#'
#' @description
#' Identifies and flags periods when optical sensors show evidence of progressive drift,
#' which often indicates biofouling issues. The function analyzes time series
#' patterns to detect when measurements show a steady linear trend over time that is
#' unlikely to represent natural environmental conditions.
#'
#' The function only processes optical parameters prone to biofouling:
#' - Turbidity
#' - Chl-a Fluorescence
#'
#' For other parameters, the function returns the dataframe unchanged.
#' Previous versions included fDOM Fluorescence but additional work is required to address 
#' the different behavior of fDOM sensors and the pattern of drift.
#'
#' @param df A data frame containing water quality measurements for a single
#' site-parameter, sorted by `DT_round`. Must include columns:
#' - `parameter`: The measurement type (function checks if it's an optical parameter)
#' - `mean`: The calculated mean value of measurements
#' - `flag`: Existing quality flags (will be updated by this function)
#' - `DT_round`: Timestamp for rolling window analysis
#'
#' @return A data frame with the same structure as the input, but with the `flag`
#' column updated to include "drift" for periods showing evidence of sensor drift.
#'
#' @details
#' ## The procedure
#'
#' The data are first split into visit groups: a new group starts at every
#' site visit (a `flag` containing "site visit" or "sv"). Cleaning resets
#' biofouling, so no window is allowed to reach across a visit.
#'
#' Within each visit group, for every timestamp, a straight line
#' (`mean ~ position in window`) is fitted in four rolling time windows:
#' 1. 1-day window aligned to the right (the previous 1440 minutes)
#' 2. 1-day window centered (720 minutes either side)
#' 3. 3-day window aligned to the right (the previous 4320 minutes)
#' 4. 3-day window centered (2160 minutes either side)
#'
#' Windows are defined by time (`DT_round`), not by a count of rows, so a gap
#' in the data shortens a window rather than stretching it further back. Near
#' the start or end of a visit group the windows are partial.
#'
#' Each window gets the R-squared of its line, or 0 when the window has fewer
#' than 10 points, fewer than 90% non-missing values, or a slope of zero or
#' below (only upward trends are drift). The largest of the four R-squared
#' values is kept for each timestamp. A timestamp is flagged "drift" when the
#' average of that value over the previous day is 0.5 or more, i.e. the data
#' have followed a steady upward line for about a day.
#'
#' ## How it is calculated
#'
#' The previous version of this function computed each window with
#' `slider::slide_index_dbl()` and fitted every line with [stats::lm()]. That
#' is four model fits per timestamp, around 140,000 calls to `lm()` for a year
#' of 15-minute data, and it made this the slowest flag in the package.
#'
#' The current version follows exactly the same procedure, with the same
#' windows, rules and threshold, but computes it faster. A straight-line fit
#' only depends on six sums over the window: the number of points `n` and the
#' sums of `x`, `y`, `x^2`, `y^2` and `x*y`:
#'
#' \deqn{slope = \frac{n\sum xy - \sum x \sum y}{n\sum x^2 - (\sum x)^2}}{slope = (n*Sxy - Sx*Sy) / (n*Sxx - Sx^2)}
#' \deqn{R^2 = \frac{(n\sum xy - \sum x \sum y)^2}{(n\sum x^2 - (\sum x)^2)(n\sum y^2 - (\sum y)^2)}}{R^2 = (n*Sxy - Sx*Sy)^2 / ((n*Sxx - Sx^2) * (n*Syy - Sy^2))}
#'
#' The sum over any window can be read off a cumulative sum with one
#' subtraction (`sum(v[a:b]) = cumsum(v)[b] - cumsum(v)[a - 1]`), and the first
#' and last row of every time window are found at once with [findInterval()]
#' on `DT_round`. So the function takes six cumulative sums per visit group and
#' calculates every window's slope and R-squared in a few vectorised steps,
#' instead of fitting a model for each one. Missing values are left out of the
#' sums, as `lm(na.action = na.omit)` did, and `x` is the row position, as
#' `seq_along()` was in the `lm()` formula.
#'
#' On a year of 15-minute turbidity at one site this gives the same flags as
#' the previous version in a fraction of a second rather than about 15
#' seconds. `tests/testthat/test-add_drift_flag.R` checks the output against
#' the previous version on that data.
#'
#' @examples
#' # Examples are temporarily disabled
#' @seealso [add_flag()]

add_drift_flag <- function(df) {

  if (!unique(df$parameter) %in% c( "Turbidity", "Chl-a Fluorescence")) {
    return(df)
  }

  if (anyNA(df$DT_round) || is.unsorted(df$DT_round)) {
    cli::cli_abort("{.fn add_drift_flag} needs {.field DT_round} to be complete and sorted in ascending order.")
  }

  # Window sizes, in seconds
  min_s <- 60
  day_1 <- 1440 * min_s
  day_3 <- 4320 * min_s

  # Regex to identify site visit flags
  visit_regex <- "(site\\s*visit|\\bsv\\b)"

  new <- df %>%
    #check that the data are sorted by DT_round
    dplyr::arrange(DT_round) %>%
    # Split data by site visits to avoid crossing cleaning events
    dplyr::mutate(visit_group = cumsum(stringr::str_detect(tidyr::replace_na(flag, ""),
                                                           stringr::regex(visit_regex, ignore_case = TRUE)))) %>%
    dplyr::group_by(visit_group) %>%
    dplyr::mutate(
      # Take the maximum R-squared from the four window configurations
      tightest_r = pmax(
        .drift_rolling_r2(mean, DT_round, before = day_1),                       # 1 day, right
        .drift_rolling_r2(mean, DT_round, before = day_1 / 2, after = day_1 / 2), # 1 day, centred
        .drift_rolling_r2(mean, DT_round, before = day_3),                       # 3 days, right
        .drift_rolling_r2(mean, DT_round, before = day_3 / 2, after = day_3 / 2)  # 3 days, centred
      ),
      # Has R-squared been consistently high (mean >= 0.5) over the previous day?
      failed = .drift_rolling_mean(tightest_r, DT_round, before = day_1) >= 0.5
    ) %>%
    dplyr::ungroup() %>%
    data.table::data.table() %>%
    # Add drift flag for periods with consistent linear trends
    add_flag(failed, "drift") %>%
    dplyr::select(-visit_group, -tightest_r, -failed)

  return(new)
}

# ---- Helpers for add_drift_flag() -------------------------------------------

# First (lo) and last (hi) row of a time window around every row. `t` must be
# sorted. Matches previous version of slider::slide_index(.before, .after): rows with
# t - before <= DT_round <= t + after.
.drift_window_bounds <- function(t, before, after = 0) {
  t <- as.numeric(t)
  list(lo = findInterval(t - before, t, left.open = TRUE) + 1L,
       hi = findInterval(t + after, t))
}

# Sum of `v` over every window, from one cumulative sum
.drift_window_sum <- function(v, w) {
  cs <- c(0, cumsum(v))
  cs[w$hi + 1L] - cs[w$lo]
}

# R-squared of the line `y ~ row position` in every window, with the rules of
# the original lm() version: 0 when the window has < 10 rows, < 90% non-NA
# values, or a slope <= 0.
.drift_rolling_r2 <- function(y, t, before, after = 0) {
  w <- .drift_window_bounds(t, before, after)
  ok <- !is.na(y)

  # Centre x and y. This doesn't change slope or R-squared, but keeps the sums
  # small so the cumulative sums don't lose precision.
  x <- seq_along(y) - (length(y) + 1) / 2
  y_centre <- if (any(ok)) mean(y[ok]) else 0
  xz <- ifelse(ok, x, 0)
  yz <- ifelse(ok, y - y_centre, 0)

  rows <- w$hi - w$lo + 1L
  n    <- .drift_window_sum(ok, w)
  s_x  <- .drift_window_sum(xz, w)
  s_y  <- .drift_window_sum(yz, w)
  s_xx <- .drift_window_sum(xz^2, w)
  s_yy <- .drift_window_sum(yz^2, w)
  s_xy <- .drift_window_sum(xz * yz, w)

  num   <- n * s_xy - s_x * s_y
  den_x <- n * s_xx - s_x^2
  den_y <- n * s_yy - s_y^2

  r2 <- num^2 / (den_x * den_y)
  r2[rows < 10 | n < ceiling(0.9 * rows) | num <= 0 | den_x <= 0 | den_y <= 0] <- 0
  r2[!is.finite(r2)] <- 0
  pmin(r2, 1)
}

# Mean of `v` over every right-aligned time window, ignoring NAs
.drift_rolling_mean <- function(v, t, before) {
  w <- .drift_window_bounds(t, before)
  ok <- !is.na(v)
  .drift_window_sum(ifelse(ok, v, 0), w) / .drift_window_sum(ok, w)
}
