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

# The shape an earlier build serialized: it asked for the open stays with
# `include_incomplete` and never named `include_cancelled_enrollments` (an option
# that build did not have), so it holds the cancelled stays the old incomplete
# reading kept yet carries no `status` column to tell them by.
.earlier_build_shape <- function(ds) {
  ds$metadata$dataset_options$include_enrollment <- "pseudo"
  ds$metadata$dataset_options$include_incomplete <- "enrollments"
  ds$metadata$dataset_options$include_cancelled_enrollments <- NULL
  ds$enrollments$status <- NULL
  ds
}

test_that("the gate refuses an earlier build's status-less pseudonymized dataset at get_ssi_rate_table()", {
  # The dataset cannot tell a cancelled stay from a completed one, so the gate
  # refuses it rather than calculate as though it held none; the remedy is a
  # re-import, not the drop, which has no status to drop by. The refusal must not
  # send the caller to `filter_for_calculation()`, which drops only what it can see.
  ds <- .earlier_build_shape(make_pseudo_calc_test_ds())
  cnd <- expect_error(
    get_ssi_rate_table(ds),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ssi_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "import_dhis2", fixed = TRUE)
  # The hint names the column a current import brings, not the two keeping options
  # this shape already left unset: it points at the re-import that clears it.
  expect_match(conditionMessage(cnd),
               "tells a cancelled stay from a completed one", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "include_cancelled_enrollments", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the gate refuses the same shape at calculate_reference_data() and calculate_department_data(), each naming itself", {
  # The two pipeline entries run the same gate last, after their own tier and
  # column checks, so the pseudonymized serialization stops there too, naming the
  # entry point that refused.
  cnd_ref <- expect_error(
    calculate_reference_data(.earlier_build_shape(make_pseudo_calc_test_ds()), use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd_ref), "calculate_reference_data", fixed = TRUE)

  cnd_dep <- expect_error(
    calculate_department_data(.earlier_build_shape(make_pseudo_calc_test_ds()), use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd_dep), "calculate_department_data", fixed = TRUE)
})

test_that("the gate passes a current pseudonymized import that kept incomplete enrolments", {
  # A current import asked for incomplete enrolments carries the `status` column
  # and its return-side filter dropped the cancelled stays, so it tells a cancelled
  # stay and is not refused. Guards the widened cannot-tell branch against catching
  # a current dataset it was never meant to catch.
  ds <- make_pseudo_calc_test_ds()
  ds$metadata$dataset_options$include_incomplete <- "enrollments"
  ds$metadata$dataset_options$include_cancelled_enrollments <- FALSE
  ds$enrollments$status <-
    attrib_enrollment_status(rep("COMPLETED", nrow(ds$enrollments)))
  expect_no_error(
    neoipcr:::.assert_fit_for_calculation(ds, "get_ssi_rate_table"))
})

test_that("a current build's schema carries the status column the cannot-tell hint promises", {
  # The cannot-tell hint promises that a re-import with the current build brings a
  # `status` column under `include_incomplete = "enrollments"`. Take the column from
  # the same schema the import compiles, so it stands by the option and not by a
  # hand-set value, then feed a dataset that carries it to the gate: a missing column
  # here would mean the hint promises what the build does not do.
  status_col <- make_test_enrollments(
    3, include_enrollment = "pseudo", include_patient = "pseudo",
    department_key = c(1L, 1L, 2L), include_hospital = "pseudo",
    include_country = "pseudo", include_world_bank_class = "pseudo",
    include_incomplete = "enrollments")$status
  expect_false(is.null(status_col))

  ds <- make_pseudo_calc_test_ds()
  ds$metadata$dataset_options$include_incomplete <- "enrollments"
  ds$metadata$dataset_options$include_cancelled_enrollments <- FALSE
  ds$enrollments$status <- status_col
  expect_no_error(
    neoipcr:::.assert_fit_for_calculation(ds, "get_ssi_rate_table"))
})

test_that("the gate passes a dataset asking for no incomplete or cancelled stay", {
  # Neither request: `include_incomplete` is empty and `include_cancelled_enrollments`
  # unset, so no `status` column is expected and its absence must not refuse the
  # dataset. The cannot-tell branch keys on the option that calls for the column.
  ds <- make_pseudo_calc_test_ds()
  ds$metadata$dataset_options$include_incomplete <- character()
  ds$metadata$dataset_options$include_cancelled_enrollments <- FALSE
  expect_no_error(
    neoipcr:::.assert_fit_for_calculation(ds, "get_ssi_rate_table"))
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

test_that("calculate_reference_data refuses a current import that keeps a cancelled stay, naming itself", {
  # Pins the fit gate at the reference entry point (`R/calc-api.R:155`). Drop that
  # gate and the cancelled stay is caught only later, by an inner table builder
  # that names itself, so asserting the entry point's own name here fails the
  # moment the gate is removed. A current import that keeps a cancelled stay: the
  # whole reference calculation refuses it, naming the drop.
  ds <- make_pseudo_calc_test_ds()
  st <- rep("COMPLETED", nrow(ds$enrollments))
  st[1L] <- "CANCELLED"
  ds$enrollments$status <- attrib_enrollment_status(st)
  cnd <- expect_error(
    calculate_reference_data(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "calculate_reference_data", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("get_usage_density_rate_table refuses a current import that keeps a cancelled stay, naming itself", {
  # Pins that `get_usage_density_rate_table()` refuses a cancelled stay naming
  # itself, through the gate centralized into `check_ds_and_try_get_table()`.
  # Without it the stay would enter the patient-day denominator unrefused (or be
  # caught under another name), so the suite stays green. The gate-before-cache-read
  # ordering is pinned by the test below.
  ds <- make_calc_test_ds()
  st <- rep("COMPLETED", nrow(ds$enrollments))
  st[1L] <- "CANCELLED"
  ds$enrollments$status <- attrib_enrollment_status(st)
  cnd <- expect_error(
    get_usage_density_rate_table(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_usage_density_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the fit gate refuses a cancelled stay before a cached table is served", {
  # The centralized gate runs before the cache read in
  # `check_ds_and_try_get_table()`. A clean import's first read caches the table
  # on the dataset, and a copy narrowed in place shares that `.cache` environment.
  # Asking again with the cache live and a cancelled stay added must refuse: the
  # gate runs before the read, so the table cached under the clean copy is never
  # served. Asserting the cached entry is present first keeps this from passing
  # when no entry survived the narrowing to be served.
  ds <- make_calc_test_ds()
  invisible(get_usage_density_rate_table(ds, use_cache = TRUE))
  expect_true(neoipcr:::.cache_key(ds, "usage_density_rate_table") %in%
                ls(ds$.cache))

  st <- rep("COMPLETED", nrow(ds$enrollments))
  st[1L] <- "CANCELLED"
  ds$enrollments$status <- attrib_enrollment_status(st)

  cnd <- expect_error(
    get_usage_density_rate_table(ds, use_cache = TRUE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_usage_density_rate_table", fixed = TRUE)
})
