# Regression tests for the running-sum rewrite of add_drift_flag().
#
# `fixtures/drift/elc_2025_turbidity.rds` is the elc Turbidity record for 2025
# (from the apply_qaqc_flags() example data), after add_field_notes(),
# generate_summary_statistics() and add_field_flag(), keeping only the columns
# add_drift_flag() uses. It has 18 site visits and some missing values.
#
# `fixtures/golden/golden_add_drift_flag_elc_2025.rds` was captured once by
# running the *previous* add_drift_flag() (slider::slide_index_dbl() + lm() in
# every window) on that fixture. These tests confirm the running-sum version
# now in R/ produces identical output, so the suite never needs slider.

elc_2025 <- readRDS(test_path("fixtures", "drift", "elc_2025_turbidity.rds"))
golden <- readRDS(test_path("fixtures", "golden", "golden_add_drift_flag_elc_2025.rds"))

test_that("add_drift_flag() matches the previous slider + lm() output", {
  result <- add_drift_flag(elc_2025)
  expect_equal(result, golden)
})

test_that("add_drift_flag() handles an incomplete window at the end of the data", {
  # In a live run the newest data never fill a window. Cutting the record off
  # mid-year must still run, and flags can only change within the last 1.5
  # days (144 rows), how far the centred 3-day window looks ahead.
  cut <- 15000
  result <- add_drift_flag(elc_2025[1:cut, ])
  expect_equal(nrow(result), cut)
  settled <- 1:(cut - 144)
  expect_equal(result$flag[settled], golden$flag[settled])
})

test_that("add_drift_flag() returns other parameters unchanged", {
  ph <- dplyr::mutate(elc_2025, parameter = "pH")
  expect_identical(add_drift_flag(ph), ph)
})

test_that("add_drift_flag() stops when DT_round is not sorted", {
  expect_error(add_drift_flag(elc_2025[nrow(elc_2025):1, ]), "sorted")
})
