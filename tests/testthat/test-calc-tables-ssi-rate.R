test_that("get_ssi_rate_table builds the overall, depth, group, stratum and remainder rows", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  # Five surgical procedures and four SSIs, all one patient and department.
  # P1-P3 are abdominal clean-contaminated procedures on day 5; P4 is an
  # abdominal remainder (wound class I, not closed primarily) on day 20; P5 is
  # an inguinal remainder on day 60. The two superficial SSIs on day 10 each
  # reach the day-5 procedures as their same-date candidates (P1-P3 share each,
  # counted once per SSI); the deep SSI on day 25 follows P4; the organ/space
  # SSI on day 65 follows P5. The clean-contaminated stratum therefore holds the
  # two day-10 SSIs, the abdominal remainder one, the inguinal remainder one.
  # Each SSI's attributed candidates share one group, so each reaches exactly
  # one group row.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 9, enrollment_keys = rep(1L, 9), patient_keys = rep(1L, 9),
      event_type_keys = c(rep("pro", 5), rep("ssi", 4)),
      occurredAt = as.Date("2024-01-01") +
        c(5L, 5L, 5L, 20L, 60L, 10L, 10L, 25L, 65L),
      enrollment_department_key = rep(1L, 9)),
    surgeryData = make_test_surgery_data(
      1:5,
      main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA", "PAK.FC.AA",
                              "PAK.FC.AA", "PAM.MK.AA"),
      wound_class       = wc(c("2", "2", "2", "1", "1")),
      primary_closure   = c(TRUE, TRUE, TRUE, FALSE, FALSE),
      implant           = rep(FALSE, 5)),
    ssiData = make_test_ssi_data(
      6:9, infection_type = attrib_ssi_type(c("1", "1", "2", "3")),
      infection_present = rep(FALSE, 4)))

  tbl <- get_ssi_rate_table(ds)

  # Every procedure group stands, in .procedure_group_levels order, the empty
  # ones at 0 procedures and no rate; only abdominal and inguinal carry a
  # stratum or remainder beneath them (§13.10.2, §13.10.4).
  expect_identical(
    tbl$row_kind,
    c("overall", "depth", "depth", "depth",
      "group", "group", "group",
      "group", "stratum", "remainder",
      "group",
      "group", "remainder",
      "group", "group"))
  expect_identical(
    as.character(tbl$level),
    c(NA_character_, "superficial_incisional", "deep_incisional", "organ_space",
      "neurosurgery", "cardiac_great_vessel_surgery", "non_cardiac_thoracic_surgery",
      "abdominal_surgery", "clean_contaminated", NA_character_,
      "abdominal_wall_surgery",
      "inguinal_umbilical_hernia_repair", NA_character_,
      "head_neck_upper_airway_surgery", "skin_soft_tissue_urogenital_surgery"))
  # Every row here is overall, a depth, a group, or a stratum/remainder whose
  # parent is its group; only a stratum or remainder names a parent group, and
  # both of those sit under abdominal and inguinal, already checked by level.
  expect_identical(
    as.character(tbl$parent_group),
    c(NA_character_, NA_character_, NA_character_, NA_character_,
      NA_character_, NA_character_, NA_character_,
      NA_character_, "abdominal_surgery", "abdominal_surgery",
      NA_character_,
      NA_character_, "inguinal_umbilical_hernia_repair",
      NA_character_, NA_character_))
  # overall: 5 procedures; depths ride them; abdominal 4 (3 clean-contaminated
  # + 1 remainder); inguinal 1 (a remainder); the other six groups empty.
  expect_identical(
    tbl$n_procedures,
    c(5L, 5L, 5L, 5L,
      0L, 0L, 0L,
      4L, 3L, 1L,
      0L,
      1L, 1L,
      0L, 0L))
  # 4 eligible SSIs: 2 superficial in the clean-contaminated stratum (the day-10
  # pair, each shared by the three day-5 procedures and counted once), 1 deep in
  # the abdominal remainder (the day-20 procedure), 1 organ/space in the
  # inguinal remainder (the day-60 procedure).
  expect_identical(
    tbl$n_ssi,
    c(4L, 2L, 1L, 1L,
      0L, 0L, 0L,
      3L, 2L, 1L,
      0L,
      1L, 1L,
      0L, 0L))
  # No SSI is present at surgery, so every row's present-at-surgery count is 0
  # (§13.10.3).
  expect_identical(tbl$n_present_at_surgery, rep(0L, 15L))
  # The overall rate is 4 SSIs per 5 procedures, per 100 (§13.10.3).
  expect_equal(tbl$pooled[[1]], 80)
  # A row the effective SSI count leaves below 16 carries the flag.
  expect_true(all(tbl$sparse_data))
})

test_that("a group with no procedure shows 0 procedures and no rate", {
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 1, enrollment_keys = 1L, patient_keys = 1L,
      event_type_keys = "pro", occurredAt = as.Date("2024-01-01"),
      enrollment_department_key = 1L),
    surgeryData = make_test_surgery_data(1L, main_procedure_code = "PAM.MK.AA"))

  tbl <- get_ssi_rate_table(ds)
  # The one inguinal procedure stands; a group with no procedure stands at 0
  # procedures, no SSI, and no rate: the pooled rate is NA, not 0, so no
  # interval prints for it (§13.10.4).
  empty <- tbl[tbl$row_kind == "group" & tbl$level == "neurosurgery", ]
  expect_identical(unname(empty$n_procedures), 0L)
  expect_identical(unname(empty$n_ssi), 0L)
  expect_true(is.na(empty$pooled))
  expect_true(is.na(empty$ci_lower) && is.na(empty$ci_upper))
})

test_that("an SSI whose candidates split across a group's strata reaches the group row alone", {
  # Two abdominal procedures on one day: one clean-contaminated (class II,
  # closed primarily), one in the remainder (class I, not closed primarily). A
  # superficial SSI ten days later reaches both as its same-date candidates, so
  # the candidates share the group but fall in two different levels: a stratum
  # and the remainder. The SSI counts in the abdominal group total and neither
  # of those rows: an SSI shared across strata rides the group row alone, and
  # only an SSI attributed to a remainder procedure reaches the remainder row
  # (§13.10.1).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 15L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "1")), primary_closure = c(TRUE, FALSE),
      implant = c(FALSE, FALSE)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" &
                 tbl$level == "abdominal_surgery", ]
  stratum <- tbl[tbl$row_kind == "stratum" &
                   tbl$parent_group == "abdominal_surgery", ]
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]

  expect_identical(unname(group$n_procedures), 2L)
  expect_identical(unname(group$n_ssi), 1L)
  # The shared SSI reaches neither the clean-contaminated stratum it touches by
  # one candidate nor the remainder it touches by the other.
  expect_identical(unname(stratum$n_ssi), 0L)
  expect_identical(unname(remainder$n_ssi), 0L)
})

test_that("an SSI shared across two groups rides the overall row alone, not either group", {
  # One day holds two procedures of different groups: an abdominal
  # clean-contaminated one and an inguinal one in its remainder. A superficial
  # SSI nine days later reaches both as its same-date candidates, so its
  # candidates share no group: it rides the overall row and neither group row.
  # The group rows therefore need not sum to the overall, and dropping the
  # overall SSI whose shared group is absent would go unseen without this test
  # (§13.10.1, §13.10.2).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 14L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAM.MK.AA"),
      wound_class = wc(c("2", "1")), primary_closure = c(TRUE, FALSE),
      implant = c(FALSE, FALSE)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  abdominal <- tbl[tbl$row_kind == "group" &
                     tbl$level == "abdominal_surgery", ]
  inguinal <- tbl[tbl$row_kind == "group" &
                    tbl$level == "inguinal_umbilical_hernia_repair", ]

  # The SSI counts once in the overall row and nowhere in the two group rows
  # whose shared group it lacks.
  expect_identical(unname(overall$n_ssi), 1L)
  expect_identical(unname(abdominal$n_ssi), 0L)
  expect_identical(unname(inguinal$n_ssi), 0L)
})

test_that("a department edition's figure keeps its interval on the fallback of a design effect of 1", {
  # One department, one patient. Three clean-contaminated procedures on day 5;
  # a superficial SSI on day 10 and a deep SSI on day 15, each reaching all
  # three day-5 procedures as its same-date candidates (counted once per SSI).
  # Three procedures, two SSIs, in one patient: the patient is the only cluster,
  # so the design effect cannot be estimated and the figure falls back to a
  # design effect of 1 (§13.1.4 item 4) — the gamma interval stands, it is not
  # dropped.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 5, enrollment_keys = rep(1L, 5), patient_keys = rep(1L, 5),
      event_type_keys = c(rep("pro", 3), rep("ssi", 2)),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 5L, 10L, 15L),
      enrollment_department_key = rep(1L, 5)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3),
      wound_class = wc(rep("2", 3)), primary_closure = rep(TRUE, 3),
      implant = rep(FALSE, 3)),
    ssiData = make_test_ssi_data(
      4:5, infection_type = attrib_ssi_type(c("1", "2")),
      infection_present = rep(FALSE, 2)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 3L)
  expect_identical(unname(overall$n_ssi), 2L)
  pooled <- unname(overall$pooled)
  expect_equal(pooled, 2 / 3 * 100)
  # The design effect cannot be estimated (one patient), so the figure stands on
  # the fallback of a design effect of 1: the interval is exactly the gamma
  # interval of 2 SSIs over 3 procedures per 100, not one widened by any effect
  # (§13.1.4 item 4). A design effect above 1 would move both bounds inward.
  expect_equal(unname(overall$ci_lower), 8.073642618, tolerance = 1e-6)
  expect_equal(unname(overall$ci_upper), 240.8229223, tolerance = 1e-6)
})
