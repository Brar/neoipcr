test_that("get_ssi_rate_table refuses a dataset that carries a cancelled stay", {
  # §13.10.1: a cancelled stay bases and judges nothing, so it must stand in no
  # numerator and no denominator alike. The SSI rate no longer singles a
  # cancelled stay out mid-calculation — every rate calculation refuses a dataset
  # that still carries one, so the two sides can never diverge. Here two
  # abdominal procedures, one on an uncancelled stay and one on a cancelled stay:
  # the whole dataset is refused, naming the entry point and the remedy.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  enst <- attrib_enrollment_status(c("COMPLETED", "CANCELLED"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L),
                                       status = enst),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))

  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ssi_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_cancelled_enrollments", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("get_ssi_rate_table refuses a dataset that asked for cancelled enrolments but carries no status", {
  # A dataset an earlier build stored keeps its options' ask for cancelled
  # enrolments but ships no `status` column, so it cannot tell a cancelled stay
  # from a completed one. The calculation gate reads the data and refuses such a
  # dataset rather than calculate it as though it held no cancelled stay; the
  # remedy is a re-import, not the drop, which has no status to drop by.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  enst <- attrib_enrollment_status(c("COMPLETED", "CANCELLED"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L),
                                       status = enst),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))
  ds$metadata$dataset_options$include_cancelled_enrollments <- TRUE
  ds$enrollments$status <- NULL

  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_cancelled_enrollments", fixed = TRUE)
  expect_match(conditionMessage(cnd), "import_dhis2", fixed = TRUE)
  # The drop names no remedy here: without a status the function cannot find the
  # cancelled stays, so the refusal must not send the caller to it.
  expect_no_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("get_ssi_rate_table refuses a dataset that carries a deleted stay", {
  # A deleted record stands in no numerator and no denominator just as a cancelled
  # stay does, so the same gate refuses a dataset that still carries one rather
  # than divide a numerator that counts it by a denominator that leaves it out
  # (§13.10.1). A deleted stay among two abdominal procedures: the whole dataset
  # is refused, naming the cleaning function and the option that kept the record.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      2, patient_keys = c(1L, 2L),
      status = attrib_enrollment_status(c("COMPLETED", "COMPLETED"))),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$enrollments$deleted <- c(FALSE, TRUE)

  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ssi_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
})

test_that("get_ssi_rate_table refuses a dataset that carries a deleted patient", {
  # The deleted branch reads every entity, not the stays alone: a deleted patient
  # is refused by the same gate, and the cleaning function is the remedy.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      2, patient_keys = c(1L, 2L),
      status = attrib_enrollment_status(c("COMPLETED", "COMPLETED"))),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- c(TRUE, FALSE)

  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
})

test_that("get_ssi_rate_table refuses a dataset that asked for deleted records but carries no column", {
  # A dataset an earlier build stored keeps its options' ask for deleted records
  # but ships no `deleted` column, so it cannot tell a deleted record from a live
  # one. The gate refuses it rather than calculate as though it held none; the
  # remedy is a re-import, not the drop, which has no column to drop by.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      2, patient_keys = c(1L, 2L),
      status = attrib_enrollment_status(c("COMPLETED", "COMPLETED"))),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- NULL
  ds$enrollments$deleted <- NULL
  ds$events$deleted <- NULL

  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
  expect_match(conditionMessage(cnd), "import_dhis2", fixed = TRUE)
  # Without the column the function cannot find the deleted records, so the
  # refusal must not send the caller to the drop.
  expect_no_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("get_ssi_rate_table refuses none on a dataset with neither cancelled stays nor deleted records", {
  # Neither a cancelled stay nor a deleted record, and no option asking for them:
  # the gate stays silent. Guards the refusals above against a gate that refuses
  # every dataset. Only the import-options refusal is asserted absent; the tiny
  # fixture's own result is not the point here.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      2, patient_keys = c(1L, 2L),
      status = attrib_enrollment_status(c("COMPLETED", "COMPLETED"))),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))
  ds$enrollments$deleted <- c(FALSE, FALSE)

  refused <- inherits(
    tryCatch(get_ssi_rate_table(ds),
             error = function(e) e),
    "neoipcr_unmet_import_options")
  expect_false(refused)
})

test_that("get_infectious_agent_resistance_rate_table refuses a dataset that carries a cancelled stay", {
  # The resistance table computes from the findings, so it carries the same gate
  # as its siblings (§13.10.1): it refuses a dataset that still holds a cancelled
  # stay, naming the entry point and the cleaning function, before it reads a
  # finding — so the rate can never divide a numerator counting a cancelled stay
  # by a denominator leaving it out.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  enst <- attrib_enrollment_status(c("COMPLETED", "CANCELLED"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L),
                                       status = enst),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))

  cnd <- expect_error(
    get_infectious_agent_resistance_rate_table(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_infectious_agent_resistance_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the fit gate does not refuse a dataset for an entity it left empty", {
  # The gate judges only a table that holds records. An entity the
  # import left with none has no cancellation or deletion its absent flag column
  # could tell apart, so an empty events table must not refuse the dataset. The
  # patient and enrolment tables, which hold records, carry the `deleted` column,
  # so only the empty events table could have. The gate is read directly, as
  # `get_ssi_rate_table()` would, apart from its own tier requirement.
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      2, patient_keys = c(1L, 2L),
      status = attrib_enrollment_status(c("COMPLETED", "COMPLETED"))),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)))
  ds$metadata$dataset_options$include_event <- "no"
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- c(FALSE, FALSE)
  ds$enrollments$deleted <- c(FALSE, FALSE)
  ds$events <- ds$events[0L, ]

  expect_no_error(neoipcr:::.assert_fit_for_calculation(ds, "get_ssi_rate_table"))
})

test_that("the fit gate still refuses a pseudonymized import that asked for deleted records", {
  # The exemption above is only for a table that holds no records. A
  # pseudonymized import holds records yet carries no `deleted` column below the
  # full tier, so it cannot tell a deleted record from a live one and the gate
  # refuses it; the remedy is a re-import, not the drop.
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      2, patient_keys = c(1L, 2L),
      status = attrib_enrollment_status(c("COMPLETED", "COMPLETED"))))
  ds$metadata$dataset_options$include_patient <- "pseudo"
  ds$metadata$dataset_options$include_deleted <- TRUE

  cnd <- expect_error(
    neoipcr:::.assert_fit_for_calculation(ds, "get_ssi_rate_table"),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
  expect_match(conditionMessage(cnd), "import_dhis2", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})
