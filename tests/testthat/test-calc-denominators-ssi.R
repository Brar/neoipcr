test_that("the SSI procedure denominator places each procedure in its group, stratum, and department", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L)),
    events = make_test_events(
      n = 5,
      enrollment_keys = c(1L, 1L, 1L, 2L, 2L),
      patient_keys    = c(1L, 1L, 1L, 2L, 2L),
      event_type_keys = rep("pro", 5),
      enrollment_department_key = c(1L, 1L, 1L, 2L, 2L)),
    surgeryData = make_test_surgery_data(
      1:5,
      main_procedure_code = c("PAM.MK.AA", "PAK.FC.AA", "PAK.FC.AA",
                              "PAK.FC.AA", "PAK.FC.AA"),
      wound_class       = wc(c("1", "1", "1", "2", "3")),
      primary_closure   = c(FALSE, FALSE, TRUE, TRUE, FALSE),
      implant           = c(FALSE, FALSE, TRUE, FALSE, FALSE)))

  cells <- neoipcr:::.surgery_procedure_cells(ds)

  expect_named(cells,
               c("event_key", "patient_key", "department_key",
                 "pro_cat", "pro_stratum"))
  expect_identical(
    cells$pro_cat,
    factor(c("inguinal_umbilical_hernia_repair",
             rep("abdominal_surgery", 4)),
           levels = c(.procedure_group_levels, "not_surgery", "no_group")))
  # event 1: class I, not closed primarily, no tract of its group opens: the
  # group's remainder (no stratum).  event 2: class I, not closed primarily:
  # remainder again.  event 3: class I closed primarily with an implant.
  # event 4: class II.  event 5: class III.
  expect_identical(
    as.character(cells$pro_stratum),
    c(NA, NA, "clean_with_implant", "clean_contaminated",
      "contaminated_or_dirty"))
  expect_identical(cells$department_key, c(1L, 1L, 1L, 2L, 2L))
})

test_that("an ACTIVE surgery form stands in no procedure cell of the SSI denominator", {
  # The attribution the rate's numerator rests on reads only completed forms, so
  # §13.10.1 holds the denominator to the same procedures: a surgery form not yet
  # completed, which no SSI can be attributed to, leaves the denominator rather
  # than dividing the rate by a procedure that can never carry an SSI.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "PAK.FC.AA"),
      attrib_procedure(day = 11L, main = "PAK.FC.AA")),
    event_st = c("COMPLETED", "ACTIVE"))

  cells <- neoipcr:::.surgery_procedure_cells(ds)

  # Only the completed form's procedure stands; the active one leaves.
  expect_identical(cells$event_key, 1L)
})

# --- The stored attribution slot ---------------------------------------------

test_that("the SSI numerator attributes over what a dataset without the stored attribution holds", {
  # A persisted dataset predating the slot is attributed as it always was,
  # on what it holds.
  # NEOIPC-PERMANENT(dataset-format): the fallback it pins is the reader
  # `.ssi_attribution_source()` in R/ssi-attribution.R.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)),
                  ssis = list(attrib_ssi(day = 15L)))
  expect_null(ds$ssiAttribution)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
})

test_that("the SSI numerator counts the stored attribution's rows the events do not carry", {
  # The SSI stands on a stay outside the dataset: only the slot row names it,
  # attributed to the one procedure the dataset holds.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
  expect_identical(unname(num$department_key), 1L)
  expect_identical(as.character(num$shared_group),
                   "inguinal_umbilical_hernia_repair")
})

test_that("the SSI numerator reads the stored shared verdict, not a recompute over what the dataset holds", {
  # The slot stores the shared group, stratum, and remainder the import computed
  # over the wide read (§13.10.1). A same-date candidate that stood on a stay the
  # period dropped is absent from the dataset's procedures, so recomputing
  # .ssi_shared_levels() over those procedures reads the dropped candidate's group
  # as NA and lets the SSI fall to the overall row alone. Reading the stored
  # verdict keeps it in the group the import placed it in. The stored
  # `same_date_keys` are candidate identifiers the reader no longer re-resolves
  # against the narrowed data; the key 99 names a procedure the dataset does not
  # hold.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(
      event_key = 2L, day = 15L, attributed_key = 1L) |>
    dplyr::mutate(
      same_date_keys = list(as.integer(c(1L, 99L))),
      shared_group = factor("inguinal_umbilical_hernia_repair",
                            levels = .procedure_group_levels),
      shared_stratum = factor(
        "clean",
        levels = c("clean", "clean_with_implant", "clean_contaminated",
                   "contaminated_or_dirty")),
      all_in_remainder = FALSE)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  # The recomputed group for the key 99 candidate is NA; the stored verdict is the
  # group. Reading NA here would place the SSI in no group row.
  expect_identical(as.character(num$shared_group),
                   "inguinal_umbilical_hernia_repair")
  expect_identical(as.character(num$shared_stratum), "clean")
})

test_that("the SSI numerator leaves out the stored attribution's ineligible and flagged rows", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- dplyr::bind_rows(
    # Voided, so ineligible: attributed but out of the rate.
    attrib_slot_row(event_key = 2L, day = 15L, attributed_key = 1L,
                    eligible = FALSE, voided = TRUE),
    # A repeat the import's pass flagged: out of the tables and the rate.
    attrib_slot_row(event_key = 3L, day = 40L, attributed_key = 1L,
                    flagged = 49L),
    # The plain row beside them: the two above leave this single one.
    attrib_slot_row(event_key = 4L, day = 20L, attributed_key = 1L))

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
  expect_identical(num$event_key[[1L]], 4L)
})
