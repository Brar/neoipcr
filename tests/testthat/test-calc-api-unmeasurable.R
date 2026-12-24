# A stay whose surveillance-end form records no days (a missing `patient_days`)
# counts no measurable patient-days. §13.1.4 item 5 has such a record leave the
# figures that divide by days while §13.1.5 keeps it in every table, so these
# tests drive one such stay through `calculate_reference_data()` and the share
# tables directly.

# Two departments: the first of two patients of a hundred days each, the second
# of one stay of unknown days. The second department counts no measurable
# patient-days, so it stands apart from the patient-day figures of the first.
unknown_days_fixture <- function() {
  stays <- tibble::tibble(
    patient_key    = 1:3L,
    department_key = c(1L, 1L, 2L),
    patient_days   = c(100L, 100L, NA_integer_),
    cvc_days       = rep(0L, 3L),
    ab_days        = rep(0L, 3L))
  make_clustered_calc_test_ds(stays)
}

test_that("calculate_reference_data() completes on a stay of unknown days, leaving it out of the patient-days", {
  # A stay of unknown days counts no measurable patient-days, and the
  # reference's patient-day total stands on the days a stay records (§13.1.4
  # item 5). The first department's two stays give two
  # hundred measurable patient-days, the second none, so 1 department enters the
  # quartiles of a row over patient-days.
  ref <- calculate_reference_data(unknown_days_fixture(), use_cache = FALSE)
  days <- ref$n_patient_days
  expect_equal(days$total, 200L)
  expect_equal(days$quartile_departments, 1L)
})
