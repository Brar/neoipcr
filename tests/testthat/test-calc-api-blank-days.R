# The pipeline over datasets whose stay-level patient-day total is blank. The
# patient-day totals sum the days of the stays that record them: a department
# with a known total and blank stays beside them stands on its known days
# alone, and a department whose stays are all blank carries a missing total
# and stands out of the patient-day quartiles rather than coalescing to 0
# (§13.2). The day totals are the stay forms' `patient_days`; a blank imports
# as a missing integer.

make_blank_days_ds <- function(days) {
  # The calculation fixture's stays in order: the first two in department 1,
  # the third in department 2; their days 15, 16, and 16 without blanks.
  ds <- make_calc_test_ds()
  ds$surveillanceEndData$patient_days <- as.integer(days)
  ds
}

test_that("the reference pipeline runs a dataset with a blank stay-level total", {
  ds <- make_blank_days_ds(c(15L, NA, 16L))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  # The overall total and department 1's stand on the known 15 + 16 and 15
  # days; the quartiles run over the departments' 15 and 16, truncated.
  expect_equal(t$total, 31L)
  expect_equal(t$q1, 15L)
  expect_equal(t$q2, 15L)
  expect_equal(t$q3, 15L)
  expect_equal(t$pooled_mean, 16L)
  expect_equal(t$quartile_departments, 0L)
})

test_that("a department whose stay-days are all blank stands out of the patient-day quartiles", {
  ds <- make_blank_days_ds(c(15L, 16L, NA))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  # Department 2's total is left out, not coalesced to 0: the quartiles and
  # the pooled mean run over department 1's 31 days alone.
  expect_equal(t$total, 31L)
  expect_equal(t$q1, 31L)
  expect_equal(t$q2, 31L)
  expect_equal(t$q3, 31L)
  expect_equal(t$pooled_mean, 31L)
  expect_equal(t$quartile_departments, 0L)
})

test_that("a blank department at the head of the order stands out of the quartiles too", {
  ds <- make_blank_days_ds(c(NA, NA, 16L))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  expect_equal(t$total, 16L)
  expect_equal(t$q1, 16L)
  expect_equal(t$pooled_mean, 16L)
})

test_that("a dataset whose every stay-level total is blank runs with quartiles left empty", {
  ds <- make_blank_days_ds(c(NA, NA, NA))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  # No department stands in, so the quartile block has no number to show,
  # and no day total was recorded: the total is missing too.
  expect_true(is.na(t$total))
  expect_true(is.na(t$q1))
  expect_true(is.na(t$q2))
  expect_true(is.na(t$q3))
  expect_true(is.na(t$pooled_mean))
  expect_equal(t$quartile_departments, 0L)
})

test_that("the department frame runs the same blank-day datasets", {
  ds <- make_blank_days_ds(c(15L, NA, 16L))
  expect_no_warning(
    own <- calculate_department_data(ds, use_cache = FALSE))
  expect_equal(own$n_patient_days$total, 31L)
  all_blank <- make_blank_days_ds(c(NA, NA, NA))
  expect_no_warning(
    own_blank <- calculate_department_data(all_blank, use_cache = FALSE))
  expect_true(is.na(own_blank$n_patient_days$total))
  expect_true(is.na(own_blank$metadata$kish_effective_patients))
  # The use rates stand per patient-days, so the missing total leaves their
  # rows no interval (§13.1.4 item 2); the Access share's row stands beside
  # them and keeps its interval, its denominator being substance-days.
  util <- own_blank$antibiotic_utilization_table
  expect_gt(nrow(util), 0L)
  expect_true(all(is.na(util$ci_lower)))
  expect_true(all(is.na(util$ci_upper)))
})

test_that("the incidence-rate quartiles stand hidden on the blank-day dataset", {
  # The department quartile builder takes its departments by a denominator
  # above 0, so a department whose day total the blank leaves missing enters
  # no quartile here. The fixture's two departments stay under the five that
  # show the quartiles, so what the run pins is the pipeline reaching these
  # tables over the blank and leaving them hidden; a provisioned fixture of
  # five departments or more would pin the exclusion on the quartiles'
  # numbers themselves.
  ds <- make_blank_days_ds(c(15L, NA, 16L))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  idrt <- ref$incidence_density_rate_table
  expect_true(all(is.na(idrt$q1)))
  expect_equal(idrt$quartile_departments, rep(0L, nrow(idrt)))
})
