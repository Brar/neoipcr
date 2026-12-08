test_that("a procedure with an SSI present at surgery leaves the denominator with it", {
  # One procedure, one SSI recorded present at its surgery: the SSI and its
  # procedure leave, so nothing is left to take a rate.
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 5L, main = "PAK.FC.AA")),
    ssis = list(attrib_ssi(day = 10L, type = "1", present = TRUE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 0L)
  expect_identical(unname(overall$n_ssi), 0L)
  expect_true(is.na(overall$pooled))
  # The SSI present at surgery leaves the rate with its procedure but stands in
  # the table's count of them (§13.10.3).
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("only the present-at-surgery procedure leaves, its eligible peer stands", {
  # The day-5 procedure carries an eligible SSI; the day-20 one carries a
  # present-at-surgery SSI. The second leaves with its SSI; the first stays, so
  # the rate is the one eligible SSI over that one procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 20L, 10L, 25L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, TRUE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 1L)
  expect_identical(unname(overall$n_ssi), 1L)
  expect_equal(unname(overall$pooled), 100)
  # The eligible SSI's rate stands; the present-at-surgery one leaves but is
  # counted, so the row holds one SSI of each kind.
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("a same-date candidate of a present-at-surgery procedure leaves too", {
  # Two procedures of one date; the SSI present at surgery is shared by both,
  # so both candidates leave and their eligible SSI leaves with them.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, TRUE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 0L)
  expect_identical(unname(overall$n_ssi), 0L)
  # Only the SSI present at surgery counts here; the eligible one leaves with
  # its removed procedure but was never present at surgery, so the count is 1.
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("an unpaired procedure on the date of a death-form end leaves the denominator", {
  # §13.10.1 decision 5: a procedure on the date of a completed surveillance-end
  # form recording death leaves the rate. Here one such procedure carries no SSI
  # (unpaired to the attribution) and still leaves the denominator, while an
  # earlier procedure with its own eligible SSI stands.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 5L, main = "PAK.FC.AA"),
      attrib_procedure(day = 30L, main = "PAK.FC.AA")),
    ssis = list(attrib_ssi(day = 15L, type = "1", present = FALSE)),
    death = 30L)

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  # The death-date procedure leaves and the earlier one stands with its SSI, so
  # the rate is the one eligible SSI over the one remaining procedure.
  expect_identical(unname(overall$n_procedures), 1L)
  expect_identical(unname(overall$n_ssi), 1L)
  expect_equal(unname(overall$pooled), 100)
})
