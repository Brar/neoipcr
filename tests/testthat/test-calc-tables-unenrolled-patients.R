# A patient with no stay enters no numerator and no denominator, yet the
# case-mix figures of the birth-weight and gestational-age editions count it,
# so those figures and the stay-based ones disagree over the cohort. The calculation gate refuses a dataset that still
# carries such a patient, as it does a cancelled stay or a deleted record;
# `filter_for_calculation()` drops them for a dataset kept for the Validation
# Report. `make_unenrolled_patient_calc_ds()` is the cohort: three stays and a
# fourth patient that arrived with no stay, in department 1's low
# birth-weight bin.

test_that("get_ssi_rate_table refuses a dataset that carries a patient without a stay", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(3),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L),
                                        status = attrib_enrollment_status(
                                          c("COMPLETED", "COMPLETED"))),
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
  ds$metadata$dataset_options$include_unenrolled_patients <- TRUE

  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ssi_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_unenrolled_patients", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the refusal reads the data, not the option: it refuses a patient without a stay whatever the option says", {
  # The option only says such patients may be present; a hand-built or
  # serialized dataset carrying one is refused with the option unset too.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(3),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L),
                                        status = attrib_enrollment_status(
                                          c("COMPLETED", "COMPLETED"))),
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
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the gate refuses a reference dataset that carries a patient without a stay", {
  # The `ref` of the department edition passes through the same gate as the
  # department dataset, so a reference kept for the Validation Report is
  # refused before it can move the department's figures.
  ref <- make_unenrolled_patient_calc_ds()
  cnd <- expect_error(
    get_ref_surgery_rate_table(ref, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ref_surgery_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_unenrolled_patients", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("calculate_reference_data and calculate_department_data refuse a patient without a stay", {
  ds <- make_unenrolled_patient_calc_ds()
  cnd <- expect_error(
    calculate_reference_data(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "calculate_reference_data", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)

  cnd <- expect_error(
    calculate_department_data(ds, ref = NULL, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "calculate_department_data", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("calculate_unwithheld_reference_data refuses a patient without a stay", {
  # The twin shares the build and its gate with the published route, and its
  # refusal names the twin itself, not the route the caller did not call.
  ds <- make_unenrolled_patient_calc_ds()
  cnd <- expect_error(
    calculate_unwithheld_reference_data(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "calculate_unwithheld_reference_data",
               fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("get_secondary_bsi_rates refuses a dataset that carries a patient without a stay", {
  # These counts are what the secondary-BSI table is built from; the table's
  # refusal reaches them too now that they run the shared gate themselves.
  ds <- make_unenrolled_patient_calc_ds()
  cnd <- expect_error(
    get_secondary_bsi_rates(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_secondary_bsi_rates", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the gate refuses as unable to tell a dataset that kept unenrolled patients but lost the patient link", {
  # A dataset whose enrolments carry no patient link cannot tell which
  # patients have no stay, and its option says the import kept such patients.
  # The gate refuses it rather than calculate as though it held none; the
  # remedy is a re-import, not the drop, which has no link to drop by.
  ds <- make_unenrolled_patient_calc_ds()
  ds$enrollments$patient_key <- NULL

  cnd <- expect_error(
    calculate_department_data(ds, ref = NULL, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_unenrolled_patients", fixed = TRUE)
  expect_match(conditionMessage(cnd), "import_dhis2", fixed = TRUE)
  # The drop names no remedy here: without the link the function cannot find
  # the patients without a stay, so the refusal must not send the caller to it.
  expect_no_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)

  # The drop cannot tell them either, and must not pretend to: it hands on
  # every patient it holds, and the calculation on that result is still
  # refused, so no run through the filter makes the dataset look fit.
  kept <- filter_for_calculation(ds)
  expect_equal(nrow(kept$patients), 4L)
  cnd <- expect_error(
    calculate_department_data(kept, ref = NULL, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "import_dhis2", fixed = TRUE)
})

test_that("the gate accepts a pruned dataset with the option still recorded", {
  # Refusal reads the data, not the option: the cohort without the patient
  # but with `include_unenrolled_patients` recorded — the dataset
  # `filter_for_calculation()` hands on — is accepted.
  ds <- make_unenrolled_patient_calc_ds(without_stay = TRUE)
  expect_no_error(calculate_department_data(ds, ref = NULL, use_cache = FALSE))
})

test_that("an import without the option still calculates", {
  ds <- make_calc_test_ds()
  expect_no_error(calculate_department_data(ds, ref = NULL, use_cache = FALSE))
})

test_that("the Validation Report's import still reports the patient without a stay", {
  # The refusal stands at the calculations, not at the validation pass: rule 1
  # reports the patient with no enrolment on the very dataset the calculations
  # refuse.
  ds <- make_unenrolled_patient_calc_ds()
  result <- validate(ds, rules = 1L)
  expect_equal(nrow(result), 1L)
  expect_equal(result$patient_key, 4L)
})

test_that("filter_for_calculation hands on the figures of a cohort that never held the patient", {
  # The case-mix effect the unenrolled patient causes is what the refusal
  # refuses: with the patient dropped, every slot of the department edition
  # matches the same cohort built without it, while the unpruned dataset is
  # refused outright.
  with_patient <- make_unenrolled_patient_calc_ds()
  pruned <- filter_for_calculation(with_patient)
  clean <- make_unenrolled_patient_calc_ds(without_stay = TRUE)

  pruned_result <- calculate_department_data(pruned, ref = NULL, use_cache = FALSE)
  clean_result <- calculate_department_data(clean, ref = NULL, use_cache = FALSE)
  # Each call stamps the wall clock into its metadata; the comparison is of
  # the figures, which must match to the last digit a run time could move.
  pruned_result$metadata$calculated <- NULL
  clean_result$metadata$calculated <- NULL
  expect_equal(pruned_result, clean_result)
})
