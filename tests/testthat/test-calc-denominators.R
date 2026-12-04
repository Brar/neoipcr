# Tests for R/calc-denominators.R — the denominators of the rates:
# get_risk_time(), get_surgery_risk(), and the substance-day and AWaRe
# totals beneath them.

# --- The hierarchy pair and the stay's department ---

test_that("an enrolments table without any hierarchy key passes the renaming untouched", {
  # A dataset imported with every hierarchy option "no" holds none of the
  # hierarchy keys; `rename_with` gets one name for an empty selection and
  # aborts unless the renaming itself drops to zero names.
  enrollments <- tibble::tibble(
    enrollment_key = 1:2,
    patient_key = 1:2,
    program_start_date = as.Date(c("2024-01-01", "2024-01-05")))
  expect_identical(
    neoipcr:::.enrollment_hierarchy_cols(enrollments), enrollments)
})

test_that("a stay's days stay with its department when the patient record stands in another", {
  # Department 1's patient record moved to department 2's unit, as a
  # patient whose record was reassigned on paper is on a live DHIS2, while
  # the stay, its admission, and its surveillance end stay in department 1.
  # A denominator that let the patient record's own unit win would move
  # department 1's stay to department 2's rows.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "bsi"),
      department_key = c(1L, 2L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)),
    patient_days = c(45L, 70L))
  # The aware-days chain the risk-time denominators join through needs
  # substance days on the surveillance-end forms.
  end_key <- ds$events$event_key[ds$events$event_type_key == "end"]
  ds$substanceDays <- make_test_substance_days(end_key)
  ds$patients$department_key[1L] <- 2L

  population <- neoipcr:::get_risk_population(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(population$enrollment_department_key, c(1L, 2L))
  expect_equal(population$n_enrollments, c(1L, 1L))

  risk_time <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(risk_time$enrollment_department_key, c(1L, 2L))
  # The day values, not just the rows: department 1's stay keeps its own 45
  # days though its patient record stands in department 2, and does not
  # join department 2's 70.
  expect_equal(risk_time$patient_days, c(45L, 70L))
})

# --- Risk time over every surveillance end ---

test_that("a stay without an antibiotic entry counts in the pooled risk time", {
  ds <- make_risk_time_test_ds(patient_days = c(10L, 15L))
  rt <- neoipcr:::get_risk_time(ds, use_cache = FALSE)
  # The fixture's surveillance-end forms give every department the same
  # device and other exposure days; both stays count, whichever recorded
  # an antibiotic entry.
  expect_equal(rt$patient_days, 25L)
  expect_equal(rt$cvc_days, 6L)
  expect_equal(rt$ab_rate, 40)
})

test_that("a stay without an antibiotic entry counts in its department's risk time", {
  ds <- make_risk_time_test_ds(patient_days = c(10L, 15L))
  rt <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(nrow(rt), 2L)
  row1 <- rt[rt$enrollment_department_key == 1L, ]
  expect_equal(row1$patient_days, 10L)
  expect_equal(row1$inv_days, 1L)
  expect_equal(row1$probiotic_rate, 60)
})

test_that("the substance-day columns of a stay without an entry are 0", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L), entry_departments = 2L, entry_days = 5L)
  rt <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  rt <- rt[order(rt$enrollment_department_key), ]
  expect_equal(rt$patient_days, c(10L, 15L))
  expect_equal(rt$a_days, c(0L, 5L))
  expect_equal(rt$a_rate, c(0, 100 / 3))
})

test_that("the risk time's per-day rates stand empty over 0 patient-days", {
  # Every stay ends at 0 patient-days while its device and care days
  # stand: the divisions over a denominator of none read nothing, so
  # every per-day rate of the stay set stands empty, grouped and
  # ungrouped alike.
  ds <- make_risk_time_test_ds(patient_days = c(0L, 0L))
  rt <- neoipcr:::get_risk_time(ds, use_cache = FALSE)
  expect_equal(rt$patient_days, 0L)
  expect_equal(rt$cvc_days, 6L)
  expect_identical(rt$cvc_rate, NA_real_)
  expect_identical(rt$pvc_rate, NA_real_)
  expect_identical(rt$inv_rate, NA_real_)
  expect_identical(rt$a_rate, NA_real_)
  grouped <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(grouped$patient_days, c(0L, 0L))
  expect_identical(grouped$cvc_rate, rep(NA_real_, 2L))
  expect_identical(grouped$nc_rate, rep(NA_real_, 2L))
})

test_that("a procedure on a stay without an antibiotic entry counts in the surgical risk", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    extra_forms = c("pro"))
  # The procedure form of the first department's stay is the fixture's last
  # event, and the stay holds no antibiotic entry.
  proc_event <- nrow(ds$events)
  expect_equal(ds$events$event_department_key[proc_event], 1L)
  ds$surgeryData <- make_test_surgery_data(proc_event,
    main_procedure_code = "PAM.MK.AA")
  sr <- neoipcr:::get_surgery_risk(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(sr$enrollment_department_key, 1L)
  expect_equal(sr$n_procedures, 1L)
  expect_equal(sr$n_patients, 1L)
})

# --- Entries without days ---

test_that("an entry without days counts in the risk time with zero substance-days", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = 3L,
      substance_code = "J01CA04",
      days = NA_integer_))
  rt <- neoipcr:::get_risk_time(ds, use_cache = FALSE)
  expect_equal(rt$patient_days, 25L)
  expect_equal(rt$a_days, 0L)
})

test_that("the substance totals give an entry without days its zero known days", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = 3L,
      substance_code = "J01CA04",
      days = NA_integer_))
  sum_sub <- neoipcr:::summarise_substance_days(
    ds, level = "substance", use_cache = FALSE)
  expect_equal(sum_sub$code, "J01CA04")
  expect_equal(sum_sub$days, 0L)
  aw <- neoipcr:::summarise_substance_days(
    ds, level = "aware", use_cache = FALSE)
  expect_equal(sort(as.character(aw$code)), c("a", "nc", "r", "w"))
  row <- aw[aw$code == "a", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$days, 0L)
  expect_equal(aw$days[aw$code == "w"], 0L)
  expect_equal(aw$days[aw$code == "r"], 0L)
  expect_equal(aw$days[aw$code == "nc"], 0L)
})

test_that("all four AWaRe levels appear in the aware summary even when only one is used", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = 3L,
      substance_code = "J01CA04",
      days = 5L))
  aw <- neoipcr:::summarise_substance_days(
    ds, level = "aware", use_cache = FALSE)
  expect_equal(sort(as.character(aw$code)), c("a", "nc", "r", "w"))
  expect_equal(aw$days[aw$code == "a"], 5L)
  expect_equal(aw$days[aw$code == "w"], 0L)
  expect_equal(aw$days[aw$code == "r"], 0L)
  expect_equal(aw$days[aw$code == "nc"], 0L)
})

test_that("risk time has every AWaRe days column when only Access entries exist", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = 3L,
      substance_code = "J01CA04",
      days = 5L))
  rt <- neoipcr:::get_risk_time(ds, use_cache = FALSE)
  expect_true(all(c("a_days", "w_days", "r_days", "nc_days") %in% names(rt)))
  expect_equal(rt$w_days, 0L)
  expect_equal(rt$r_days, 0L)
  expect_equal(rt$nc_days, 0L)
})

test_that("known days still sum where one of several entries lacks its days", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = c(3L, 4L),
      substance_code = c("J01CA04", "J01CA04"),
      days = c(NA_integer_, 2L)))
  sum_sub <- neoipcr:::summarise_substance_days(
    ds, level = "substance", use_cache = FALSE)
  expect_equal(sum_sub$code, "J01CA04")
  expect_equal(sum_sub$days, 2L)
  aw <- neoipcr:::summarise_substance_days(
    ds, level = "aware", use_cache = FALSE)
  row <- aw[aw$code == "a", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$days, 2L)
})

test_that("an entry without days leaves the risk time of every department free of NA", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = 3L,
      substance_code = "J01CA04",
      days = NA_integer_))
  rt <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(nrow(rt), 2L)
  expect_false(any(is.na(rt$a_days)))
  expect_equal(sum(rt$a_days), 0L)
})

# --- A substance without an AWaRe category ---

test_that("a substance without an AWaRe category counts as not classified", {
  ds <- make_risk_time_test_ds(
    patient_days = c(10L, 15L),
    entry_rows = tibble::tibble(
      event_key = c(3L, 4L),
      substance_code = c("J01MA17", "J01CA04"),
      days = c(2L, 3L)))
  rt <- neoipcr:::get_risk_time(ds, use_cache = FALSE)
  expect_true("nc_days" %in% names(rt))
  expect_equal(rt$nc_days, 2L)
  expect_equal(rt$a_days, 3L)
  sum_sub <- neoipcr:::summarise_substance_days(
    ds, level = "substance", use_cache = FALSE)
  sum_sub <- sum_sub[order(sum_sub$code), ]
  expect_equal(sum_sub$code, c("J01CA04", "J01MA17"))
  expect_equal(sum_sub$days, c(3L, 2L))
  aw <- neoipcr:::summarise_substance_days(
    ds, level = "aware", use_cache = FALSE)
  row <- aw[aw$code == "nc", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$days, 2L)
})

# --- Patients receiving a substance, over the stays counted in the period ---

test_that("an entry without days still counts its patient among those receiving the substance", {
  # The API design's §13.7 gives a patient as receiving a substance where
  # an entry records it, whether or not the entry records its days: the
  # share of patients rests on the entries, not on the day totals. The
  # entry adds no days to the day totals, which stand at 0.
  ds <- make_patient_entry_test_ds(
    entries = tibble::tibble(patient_key = 1L, substance_code = "J01CA04",
                             days = NA_integer_))
  rec <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_equal(rec$code, "J01CA04")
  expect_equal(rec$patient_key, 1L)
  days <- neoipcr:::summarise_substance_days(
    ds, level = "substance", use_cache = FALSE)
  expect_equal(days$days, 0L)
})

test_that("the receiving counts group by the stay's department", {
  ds <- make_patient_entry_test_ds(
    n_dep = 2L,
    entries = tibble::tibble(
      patient_key = c(1L, 2L), substance_code = c("J01CA04", "J01CA04"),
      days = c(2L, 3L)))
  rec <- neoipcr:::get_substance_receiving_patients(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(rec$enrollment_department_key, c(1L, 2L))
  expect_equal(rec$code, c("J01CA04", "J01CA04"))
  expect_equal(rec$patient_key, c(1L, 2L))
})

test_that("an entry on a stay outside the surveillance period counts no patient", {
  # Department 1's stay ends on 2024-01-02 and department 2's on 2024-01-04;
  # a period ending on the second leaves department 2's stay out of the
  # dataset, and its entry's patient is no receiver of anything.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L,
    entries = tibble::tibble(
      patient_key = c(1L, 2L), substance_code = c("J01CA04", "J01CF04"),
      days = c(2L, 3L)))
  # Both stays are in the dataset before the period takes one out.
  raw_rec <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_equal(nrow(ds$substanceDays), 2L)
  expect_equal(sort(as.character(raw_rec$code)), c("J01CA04", "J01CF04"))
  opts <- dhis2_dataset_options(
    surveillance_end_to = as.Date("2024-01-02"),
    include_ineligible_patients = TRUE)
  kept <- neoipcr:::filter_dataset(ds, opts, remove_orphans = TRUE)
  expect_equal(nrow(kept$substanceDays), 1L)
  rec <- neoipcr:::get_substance_receiving_patients(kept, use_cache = FALSE)
  expect_equal(as.character(rec$code), "J01CA04")
  atc5 <- neoipcr:::get_substance_receiving_patients(
    kept, level = "atc5", use_cache = FALSE)
  expect_equal(as.character(atc5$code), NA_character_)
  # The stay that left the dataset leaves its risk time too.
  expect_equal(neoipcr:::get_risk_time(kept, use_cache = FALSE)$patient_days,
               10L)
})

test_that("a dataset without a period keeps both stays and their receivers", {
  # No period is set and both admissions carry their form, so both stays stay in.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L,
    entries = tibble::tibble(
      patient_key = c(1L, 2L), substance_code = c("J01CA04", "J01CF04"),
      days = c(2L, 3L)))
  opts <- dhis2_dataset_options(include_ineligible_patients = TRUE)
  kept <- neoipcr:::filter_dataset(ds, opts, remove_orphans = TRUE)
  expect_equal(nrow(kept$substanceDays), 2L)
  rec <- neoipcr:::get_substance_receiving_patients(kept, use_cache = FALSE)
  expect_equal(sort(as.character(rec$code)), c("J01CA04", "J01CF04"))
  expect_equal(neoipcr:::get_risk_time(kept, use_cache = FALSE)$patient_days,
               20L)
})

test_that("two entries of one substance on one stay count the patient once", {
  ds <- make_patient_entry_test_ds(
    entries = tibble::tibble(
      patient_key = c(1L, 1L),
      substance_code = c("J01CA04", "J01CA04"),
      days = c(NA_integer_, 3L)))
  rec <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_equal(nrow(rec), 1L)
})

test_that("an entry of a substance the metadata lacks counts no patient and adds no row", {
  # The receiving counts rest on entries that record a substance the
  # metadata knows, the same discipline the day totals keep; an unknown
  # code records no substance for this table.
  ds <- make_patient_entry_test_ds(
    entries = tibble::tibble(
      patient_key = 1L, substance_code = "J99XX99", days = 2L))
  rec <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_equal(nrow(rec), 0L)
  days <- neoipcr:::summarise_substance_days(
    ds, level = "substance", use_cache = FALSE)
  expect_equal(nrow(days), 0L)
})

test_that("the group row of no ATC5 code is carried at the ATC5 level", {
  # J01CA04 stands in no ATC5 group of the fixture's metadata: at the
  # ATC5 level its receiving patients belong to the group of no code, the
  # same row the day totals keep.
  ds <- make_patient_entry_test_ds(
    entries = tibble::tibble(
      patient_key = 1L, substance_code = "J01CA04", days = 2L))
  atc5 <- neoipcr:::get_substance_receiving_patients(
    ds, level = "atc5", use_cache = FALSE)
  expect_equal(nrow(atc5), 1L)
  expect_true(is.na(atc5$code))
  expect_equal(atc5$patient_key, 1L)
})

test_that("a patient receiving two substances of one group counts once in the group", {
  # J01CR02 and J01CR05 stand in the group J01CR of the fixture's
  # metadata: the patient of one stay with both entries is one receiver of
  # the group, and two of the substances.
  ds <- make_patient_entry_test_ds(
    entries = tibble::tibble(
      patient_key = c(1L, 1L),
      substance_code = c("J01CR02", "J01CR05"),
      days = c(2L, 3L)))
  atc5 <- neoipcr:::get_substance_receiving_patients(
    ds, level = "atc5", use_cache = FALSE)
  expect_equal(nrow(atc5), 1L)
  expect_equal(as.character(atc5$code), "J01CR")
  sub <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_equal(nrow(sub), 2L)
  expect_setequal(as.character(sub$code), c("J01CR02", "J01CR05"))
})

test_that("the receiving counts carry entries that record no days", {
  # The counts rest on entries: a stay whose only entry records no days
  # contributes its patient to the substance and to its group alike, while
  # the day totals of both stand at 0 known days.
  ds <- make_patient_entry_test_ds(
    entries = tibble::tibble(
      patient_key = 1L, substance_code = "J01CA04", days = NA_integer_))
  sub <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_equal(nrow(sub), 1L)
  atc5 <- neoipcr:::get_substance_receiving_patients(
    ds, level = "atc5", use_cache = FALSE)
  expect_equal(nrow(atc5), 1L)
})

test_that("a dataset without entries gives empty receiving counts", {
  ds <- make_patient_entry_test_ds()
  sub <- neoipcr:::get_substance_receiving_patients(ds, use_cache = FALSE)
  expect_s3_class(sub, "tbl_df")
  expect_equal(nrow(sub), 0L)
  expect_true(all(c("code", "patient_key") %in% names(sub)))
})
