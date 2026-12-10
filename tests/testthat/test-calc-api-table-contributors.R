# Tests for R/calc-api.R: the reference dataset's table_contributors slot, the
# departments and patients contributing to each pooled table's figures
# (API design §13.1.6), and the withholding marks that index accepts.

test_that("a reference dataset carries the contributors of its pooled tables", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true("table_contributors" %in% names(ref))
  contrib <- ref$table_contributors
  expect_s3_class(contrib, "data.frame")
  expect_named(contrib, c("table", "abr", "row", "n_departments", "n_patients"))
  expect_identical(contrib$n_departments, as.integer(contrib$n_departments))
  expect_identical(contrib$n_patients, as.integer(contrib$n_patients))
  # The pool is the dataset's own `*_table` slots: a pooled slot added later
  # under another name lands outside this test by design, as do the figures
  # and counts, which no pooled rate divides.
  pooled <- names(ref)[grepl("_table$", names(ref))]
  level <- contrib[is.na(contrib$abr) & is.na(contrib$row), ]
  expect_setequal(level$table, pooled)
  # Per-row entries stand only in the two tables of §13.8.5.
  per_row <- contrib[!is.na(contrib$row), ]
  expect_setequal(per_row$table,
                  c("abr_infection_rate_table",
                    "abr_infection_rate_ontology_table"))
})

test_that("a table's contributors are the departments and patients its pooled figure sums over", {
  ds <- make_calc_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  # The frames the builders pool over: the department-level and patient-level
  # risk time. A table whose rows all divide patient-days contributes over
  # every department and patient with days.
  dept <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE) |>
    dplyr::filter(.data$patient_days > 0)
  pat <- neoipcr:::get_risk_time(
    ds, group_cols = "patient_key", use_cache = FALSE) |>
    dplyr::filter(.data$patient_days > 0)
  for (slot in c("usage_density_rate_table",
                 "incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    e <- contrib[contrib$table == slot & is.na(contrib$row), ]
    expect_identical(nrow(e), 1L, info = slot)
    expect_identical(e$n_departments, nrow(dept) |> as.integer(), info = slot)
    expect_identical(e$n_patients, nrow(pat) |> as.integer(), info = slot)
  }
  # The device-associated table divides the days of the five devices: the
  # contributors are those with device-days, not patient-days.
  device_cols <- c("cvc_days", "pvc_days", "vs_days", "inv_days", "niv_days")
  dev_dept <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE) |>
    dplyr::filter(rowSums(dplyr::pick(dplyr::all_of(device_cols))) > 0)
  dev_pat <- neoipcr:::get_risk_time(
    ds, group_cols = "patient_key", use_cache = FALSE) |>
    dplyr::filter(rowSums(dplyr::pick(dplyr::all_of(device_cols))) > 0)
  e <- contrib[contrib$table == "dev_ass_incidence_density_rate_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, nrow(dev_dept) |> as.integer())
  expect_identical(e$n_patients, nrow(dev_pat) |> as.integer())
  # The utilization table's share rows divide the receiving patients, so the
  # contributors are the day contributors and the receiving patients joined.
  receiving <- neoipcr:::get_substance_receiving_patients(
    ds, level = "substance", group_cols = "enrollment_department_key",
    use_cache = FALSE)
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(
    e$n_departments,
    length(union(dept$enrollment_department_key,
                 unique(receiving$enrollment_department_key))) |>
      as.integer())
  expect_identical(
    e$n_patients,
    length(union(pat$patient_key, unique(receiving$patient_key))) |>
      as.integer())
  # The two tables whose pooled denominators are patients: every department
  # with a patient and every patient stands in a denominator.
  pop_dept <- neoipcr:::get_risk_population(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE) |>
    dplyr::filter(.data$n_patients > 0)
  pop <- neoipcr:::get_risk_population(ds, use_cache = FALSE)
  for (slot in c("patients_exposed_table", "surgery_rate_table")) {
    e <- contrib[contrib$table == slot & is.na(contrib$row), ]
    expect_identical(nrow(e), 1L, info = slot)
    expect_identical(e$n_departments, nrow(pop_dept) |> as.integer(),
                     info = slot)
    expect_identical(e$n_patients, sum(pop$n_patients) |> as.integer(),
                     info = slot)
  }
  # The secondary-BSI table: its rate divides the followed-up infections and
  # its follow-up share the infections of the type, so a positive denominator
  # of some row is an infection of one of these types.
  sec_dept <- neoipcr:::get_secondary_bsi_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE) |>
    dplyr::filter(.data$total_n > 0)
  sec_pat <- neoipcr:::get_secondary_bsi_rates(
    ds, group_cols = "patient_key", use_cache = FALSE) |>
    dplyr::filter(.data$total_n > 0)
  e <- contrib[contrib$table == "secondary_bsi_rate_table" & is.na(contrib$row), ]
  expect_identical(e$n_departments,
                   length(unique(sec_dept$enrollment_department_key)) |>
                     as.integer())
  expect_identical(e$n_patients,
                   length(unique(sec_pat$patient_key)) |> as.integer())
})

test_that("a patient record enrolled in two departments counts once, its two departments twice", {
  ref <- calculate_reference_data(make_two_department_patient_ds(),
                                  use_cache = FALSE)
  contrib <- ref$table_contributors
  level <- function(slot) contrib[contrib$table == slot & is.na(contrib$row), ]
  # The fixture's three stays separate the families: patient days over two
  # departments and one patient, device-days over one of each, receiving
  # patients over both patients.
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table")) {
    e <- level(slot)
    expect_identical(e$n_departments, 2L, info = slot)
    expect_identical(e$n_patients, 1L, info = slot)
  }
  e <- level("dev_ass_incidence_density_rate_table")
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  e <- level("antibiotic_utilization_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
  # The population tables count every department holding a patient and every
  # patient record, however short its stay.
  for (slot in c("patients_exposed_table", "surgery_rate_table")) {
    e <- level(slot)
    expect_identical(e$n_departments, 2L, info = slot)
    expect_identical(e$n_patients, 2L, info = slot)
  }
})

test_that("the testing tables' contributors are the departments and patients with tests to divide", {
  ds <- make_infectious_agent_calc_test_ds()
  # The fixture holds a code the bundled list lacks, which the calculation
  # warns for; the counts under test are unaffected by it.
  expect_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  contrib <- ref$table_contributors
  level <- function(slot) contrib[contrib$table == slot & is.na(contrib$row), ]
  # The detection tables divide infection counts, not patient-days. The two
  # per-agent tables divide the confirmed infections; the table by infection
  # type divides the infections of each type.
  detections <- neoipcr:::get_infectious_agent_detections(ds, use_cache = FALSE)
  confirmed_patients <- unique(
    ds$events$patient_key[match(detections$event_key, ds$events$event_key)])
  for (rows in c("groups", "ontology")) {
    slot <- if (rows == "groups")
      "infectious_agent_detection_rate_per_agent_table" else
      "infectious_agent_detection_rate_per_agent_ontology_table"
    total <- neoipcr:::get_infectious_agent_detection_rates(
      ds, rows = rows, use_cache = FALSE)$total
    e <- level(slot)
    expect_identical(e$n_departments,
                     length(unique(total$department_key)) |> as.integer(),
                     info = slot)
    expect_identical(e$n_patients, length(confirmed_patients) |> as.integer(),
                     info = slot)
  }
  inf_type <- neoipcr:::get_infectious_agent_detection_rates_per_inf_type(
    ds, use_cache = FALSE)
  inf_patients <- unique(
    ds$events$patient_key[
      ds$events$event_type_key %in% neoipcr:::testing_infection_types])
  e <- level("infectious_agent_detection_rate_per_inf_type_table")
  expect_identical(
    e$n_departments, length(unique(inf_type$department_key)) |> as.integer())
  expect_identical(e$n_patients, length(inf_patients) |> as.integer())
  # The completeness of testing: its rows divide the detections a row holds,
  # so a department contributes with any held detection and so does a patient
  # whose detection any category applies to.
  counts <- neoipcr:::get_resistance_test_counts(ds, use_cache = FALSE)
  applies <- as.matrix(
    detections[, paste0("applies_",
                        neoipcr:::infectious_agent_resistance_categories)])
  applicable <- rowSums(applies) > 0
  applicable_patients <- unique(
    ds$events$patient_key[match(detections$event_key[applicable],
                                ds$events$event_key)])
  e <- level("resistance_test_rate_table")
  expect_identical(e$n_departments,
                   length(unique(counts$department_key[counts$total > 0])) |>
                     as.integer())
  expect_identical(e$n_patients, length(applicable_patients) |> as.integer())
  # The resistance-rate tables count over the block members of their own
  # layout, not over a mask of the applies and tested slots: a separate
  # test below pins them on datasets where the two differ.
})

test_that("the writer emits the contributors with the reference dataset", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  contrib <- ref$table_contributors
  records <- jsonlite::parse_json(write_json(contrib))
  expect_identical(length(records), nrow(contrib))
  # The first record keeps the first row's values, not merely its columns.
  expect_identical(records[[1L]]$table, contrib$table[1L])
  expect_identical(as.integer(records[[1L]]$n_departments),
                   contrib$n_departments[1L])
  expect_identical(as.integer(records[[1L]]$n_patients),
                   contrib$n_patients[1L])
  dataset <- jsonlite::fromJSON(write_json(ref))
  expect_true("table_contributors" %in% names(dataset))
  expect_equal(nrow(dataset$table_contributors), nrow(contrib))
})

test_that("the resistant-agent density counts its contributors per row, leave-out included", {
  # The quartile fixture holds departments whose applicable detections of a
  # category carry no result: exactly the leave-out of §13.8.5. Its golden
  # counts are hand-derived from the fixture: 8 departments of positive
  # patient-days, 8 patients, one to a department. 3GCR, carbapenem and
  # colistin apply to the E. coli of departments 1 to 7 and not to
  # department 8's S. aureus, MRSA applies to that S. aureus alone, and VRE
  # to no detection here; of these detections the fixture records 3GCR for
  # departments 1 to 6 only, and leaves carbapenem, colistin, and MRSA
  # blank throughout. A Total therefore keeps the departments its category
  # does not exclude: 3GCR loses only department 7, whose E. coli stand
  # unanswered; carbapenem and colistin lose all seven E. coli departments,
  # whose detections are unanswered throughout, and keep only the S. aureus
  # department, which their leave-out never reaches; MRSA loses the
  # department whose S. aureus stands unanswered; VRE's category applies to
  # none, so no row's figure leaves any department out. A category's node
  # rows exclude the same departments as its Total, because each twin's
  # block of a category holds only the rows at or above a detection the
  # category applies to, here that category's one species of the fixture.
  # The fixture keeps one patient to a department, so a row's patient
  # number equals its department number.
  ds <- make_resistance_quartile_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  keep_by_abr <- c("3gcr" = 7L, car = 1L, cor = 1L, mrsa = 7L, vre = 8L)
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    tbl <- ref[[slot]]
    e <- contrib[contrib$table == slot, ]
    # `==` reads NA on the table-level entry's key columns and an `NA` index
    # would fetch a phantom row, so a hit must first be a keyed entry.
    keyed <- function(abr, row)
      e[!is.na(e$abr) & e$abr == abr & !is.na(e$row) & e$row == row, ]
    # One entry per table row: a Total per category, one per node per
    # category, and the table's own entry over every department with days.
    totals <- tbl[is.na(tbl$node_id), ]
    nodes <- tbl[!is.na(tbl$node_id), ]
    expect_gt(nrow(nodes), 0L)
    level_entry <- e[is.na(e$row), ]
    expect_identical(nrow(level_entry), 1L)
    expect_identical(level_entry$n_departments, 8L)
    expect_identical(level_entry$n_patients, 8L)
    # The golden map covers the table's categories exactly, so every row
    # below has its number and a new category cannot pass unnoticed.
    expect_setequal(as.character(unique(totals$abr)), names(keep_by_abr))
    for (row in seq_len(nrow(totals))) {
      abr <- as.character(totals$abr[row])
      hit <- keyed(abr, "Total")
      expect_identical(nrow(hit), 1L, info = paste(slot, abr, "Total"))
      expect_identical(hit$n_departments, keep_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
      expect_identical(hit$n_patients, keep_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
    }
    for (row in seq_len(nrow(nodes))) {
      abr <- as.character(nodes$abr[row])
      hit <- keyed(abr, as.character(nodes$node_id[row]))
      expect_identical(nrow(hit), 1L,
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_departments, keep_by_abr[[abr]],
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_patients, keep_by_abr[[abr]],
                        info = paste(slot, abr, nodes$node_id[row]))
    }
  }
})

test_that("the per-row counts tell patients from departments", {
  # Several patients to a department, so a row's patient number differs from
  # its department number wherever the leave-out is neither all nor none:
  # the fixture's hand-derived golden map below holds 2 departments and 3
  # patients for 3GCR, no contributor for carbapenem and colistin, and 3 and
  # 5 for MRSA and VRE. Replacing the patients' count with the kept
  # departments' would turn every two-of-three row red.
  ds <- make_resistance_multipatient_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  departments_by_abr <- c("3gcr" = 2L, car = 0L, cor = 0L, mrsa = 3L, vre = 3L)
  patients_by_abr <- c("3gcr" = 3L, car = 0L, cor = 0L, mrsa = 5L, vre = 5L)
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    tbl <- ref[[slot]]
    e <- contrib[contrib$table == slot, ]
    keyed <- function(abr, row)
      e[!is.na(e$abr) & e$abr == abr & !is.na(e$row) & e$row == row, ]
    totals <- tbl[is.na(tbl$node_id), ]
    nodes <- tbl[!is.na(tbl$node_id), ]
    level_entry <- e[is.na(e$row), ]
    expect_identical(nrow(level_entry), 1L)
    expect_identical(level_entry$n_departments, 3L)
    expect_identical(level_entry$n_patients, 5L)
    expect_setequal(as.character(unique(totals$abr)),
                    names(departments_by_abr))
    expect_identical(names(departments_by_abr), names(patients_by_abr))
    for (row in seq_len(nrow(totals))) {
      abr <- as.character(totals$abr[row])
      hit <- keyed(abr, "Total")
      expect_identical(nrow(hit), 1L, info = paste(slot, abr, "Total"))
      expect_identical(hit$n_departments, departments_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
      expect_identical(hit$n_patients, patients_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
    }
    for (row in seq_len(nrow(nodes))) {
      abr <- as.character(nodes$abr[row])
      hit <- keyed(abr, as.character(nodes$node_id[row]))
      expect_identical(nrow(hit), 1L,
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_departments, departments_by_abr[[abr]],
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_patients, patients_by_abr[[abr]],
                       info = paste(slot, abr, nodes$node_id[row]))
    }
  }
  # No substance entry: the antibiotic-utilization table has no row, and a
  # table without rows divides nothing and states no contributor, whatever
  # days the dataset holds.
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, 0L)
  expect_identical(e$n_patients, 0L)
})

test_that("the resistance tables count their contributors over the block members, per twin", {
  # An in-tree detection tested for 3GCR but standing beneath no node of
  # the category's block reaches no row's denominator: the department and
  # patient of that detection join no count, although a mask of the applies
  # and tested slots would carry them. Department 1's E. coli (1807) is a
  # block member, department 2's in-tree concept 17 is not.
  ds <- make_sepsis_findings_test_ds(
    findings = tibble::tibble(
      form = 1:2, pathogen_key = c(1807L, 17L), `3gcr` = c("no", "no")),
    department_key = c(1L, 2L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- ref$table_contributors[ref$table_contributors$table == slot &
                                  is.na(ref$table_contributors$row), ]
    expect_identical(e$n_departments, 1L, info = slot)
    expect_identical(e$n_patients, 1L, info = slot)
  }
  # With only the outside-block detection, neither table divides anything:
  # the entries state no contributor, where the mask counted one each.
  ds1b <- make_sepsis_findings_test_ds(
    findings = tibble::tibble(form = 1L, pathogen_key = 17L, `3gcr` = "no"))
  ref1b <- calculate_reference_data(ds1b, use_cache = FALSE)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- ref1b$table_contributors[ref1b$table_contributors$table == slot &
                                    is.na(ref1b$table_contributors$row), ]
    expect_identical(e$n_departments, 0L, info = slot)
    expect_identical(e$n_patients, 0L, info = slot)
  }
  # The quartile fixture's detections all sit within their categories'
  # blocks, so there the members span all eight departments of days. On the
  # bundled list the two twins' layouts hold the same members of every
  # category, so the two counts coincide on every bundled fixture and no
  # test there can tell them apart; each twin reads its own layout, and
  # these fixtures pin the shared count.
  refq <- calculate_reference_data(make_resistance_quartile_test_ds(),
                                   use_cache = FALSE)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- refq$table_contributors[refq$table_contributors$table == slot &
                                   is.na(refq$table_contributors$row), ]
    expect_identical(e$n_departments, 8L, info = slot)
    expect_identical(e$n_patients, 8L, info = slot)
  }
})

test_that("a blank day count contributes to no table", {
  # A blank day count leaves its group's sum `NA`, which is nowhere a
  # positive denominator. The level columns of the risk time hold no blanks
  # — the comment on them in `.table_contributors()` says why — so a blank
  # never hides a substance level there; the device columns keep their
  # blanks, and one blank takes that device's pooled figure from the whole
  # table, which the device test below counts through. The stay blanked
  # here holds no other device-days, so its device presence leaves either
  # way. An import computes the ventilator days from the entered invasive
  # and non-invasive ventilation days; what a blank form item leaves in the
  # dataset is the blank entered days and an NA computed from them, which is
  # what the fixture blanks here.
  ds <- make_two_department_patient_ds()
  ds$surveillanceEndData$niv_days[2] <- NA_integer_
  ds$surveillanceEndData$vs_days[2] <- NA_integer_
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  e <- ref$table_contributors[ref$table_contributors$table ==
                                "dev_ass_incidence_density_rate_table" &
                                is.na(ref$table_contributors$row), ]
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  # Patient 2's stay loses its patient-days to a blank, and department 2's
  # total with it: the builders of the day family sum the risk time by
  # department, so a department whose total the blank leaves `NA` is no
  # positive denominator and its rows are no figures to state contributors
  # under — department 2 leaves the day counts whole, patient 1's twelve
  # known days in it with the rest. The counts below are asserted for the
  # state the department leave-out produces, read from the slot's builder as
  # the reference slot calls it. Two refusals stand in its way today: the
  # reference pipeline's department quartiles take a quantile over the
  # totals the blank leaves `NA`, and the utilization table refuses this
  # state itself — its own condition reads the day count the blank leaves
  # `NA` — not only the reference pipeline. The usage table builds, every
  # patient-day row of it without a figure: its pooled column reads the
  # ungrouped risk time. The utilization counts are the state's, not
  # today's: its share rows divide the receiving patients, patient 2's entry
  # with no days of its own among them, so the table over the leave-out
  # holds both departments and both patients.
  # Patient 3 of the extended fixture holds six known days and nothing else,
  # all of them in the left-out department: neither day count names them,
  # while a count pooling patients across the left-out department would stand
  # patient 3 in the utilization table beside the two whose receiving entries
  # its rows divide.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$patient_days[3] <- NA_integer_
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  level <- function(slot)
    contrib[contrib$table == slot & is.na(contrib$row), ]
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_identical(level(slot)$n_departments, 1L, info = slot)
    expect_identical(level(slot)$n_patients, 1L, info = slot)
  }
  e <- level("antibiotic_utilization_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
  e <- level("dev_ass_incidence_density_rate_table")
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  # The day tables read this dataset without refusing it; the utilization
  # table and the reference pipeline's quartiles do.
  expect_no_error(get_usage_density_rate_table(ds, use_cache = FALSE))
  expect_error(
    get_antibiotic_utilization_table(ds, use_cache = FALSE),
    class = "purrr_error_indexed")
})

test_that("a blank device count keeps the stay's days of the other devices", {
  # The builder pools each device on its own column: stay 3's blank
  # non-invasive ventilation count (and the ventilator total computed from
  # it) leaves department 2's `niv` and `vs` rows without a figure, yet its
  # seven invasive days stand in the `inv` row's denominator. The stay
  # therefore stands in the table's contributors beside department 1's CVC
  # days; a sum over all five columns at once would drop the whole stay on
  # the one blank and state one department and one patient where the rows
  # divide the days of two of each.
  ds <- make_two_department_patient_ds()
  ds$surveillanceEndData$patient_days[3] <- 9L
  ds$surveillanceEndData$inv_days[3] <- 7L
  ds$surveillanceEndData$niv_days[3] <- NA_integer_
  ds$surveillanceEndData$vs_days[3] <- NA_integer_
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  e <- ref$table_contributors[ref$table_contributors$table ==
                                "dev_ass_incidence_density_rate_table" &
                                is.na(ref$table_contributors$row), ]
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
})

test_that("a device without a pooled figure leaves the count with its days", {
  # The builder pools each device over the departments' risk time: patient
  # 2's stay blanks non-invasive ventilation in department 2, and the
  # ventilator total the import computes from it, so neither device stands
  # anywhere in the table — patient 3's four known non-invasive days of the
  # same department divide a figure no longer there either. The
  # contributors count neither stay: the table's only figure is the central
  # venous catheter row, whose days patient 1 holds in department 1 alone.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$niv_days[3] <- NA_integer_
  ds$surveillanceEndData$vs_days[3] <- NA_integer_
  ds$surveillanceEndData$niv_days[4] <- 4L
  ds$surveillanceEndData$vs_days[4] <- 4L
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  e <- ref$table_contributors[ref$table_contributors$table ==
                                "dev_ass_incidence_density_rate_table" &
                                is.na(ref$table_contributors$row), ]
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  t <- ref$dev_ass_incidence_density_rate_table
  expect_false(is.na(t$pooled[t$dev == "cvc"]))
  expect_true(all(is.na(t$pooled[t$dev %in% c("pvc", "vs", "inv", "niv")])))
})

test_that("the utilization entry leaves a department with no day total and no receiving entry", {
  # The utilization departments leave by department, not by patient: with
  # patient 2's stay blanking department 2's day total and no substance
  # entry standing there either — patient 1's department-1 entry of the stay
  # ending on event 2 is the receiving frame's only row — department 2 and
  # its patients, patient 3's six known days among them, stand in the entry
  # nowhere. A count taken at the patients would still name patient 3,
  # whose only days leave with the department.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$patient_days[3] <- NA_integer_
  ds$substanceDays <- ds$substanceDays[
    ds$substanceDays$event_key == 2L, , drop = FALSE]
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
})

test_that("an entry outliving its stay chain keeps the rate rows' contributors", {
  # The table's rows come from the entries joined with the substance
  # metadata and read no patient-days: hang the only entry on an event key
  # no stay carries and the table stands with its rows over the dataset's
  # patient-days while no patient is reached. The entry then states the
  # departments and patients whose counted day totals those rows divide,
  # not 0 and 0 — the 0-and-0 entry is for the table without a row.
  ds <- make_risk_time_test_ds(
    n_dep = 2L, patient_days = c(100L, 100L),
    entry_departments = 1:2, entry_days = 3L)
  ds$substanceDays <- make_test_substance_days(
    999L, index = 1L, substance_code = "J01CA04", days = 3L)
  expect_gt(nrow(get_antibiotic_utilization_table(ds, use_cache = FALSE)), 0L)
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
})

test_that("a stay without patient-day but with antibiotic days stands in the usage table", {
  # The Access share divides Access substance-days by all substance-days
  # (§13.6.1), so department 2's stay of no patient-day but five antibiotic
  # days stands in that row's denominator and joins the table's
  # contributors; the incidence table, whose rows all divide patient-days,
  # keeps the plain day rule.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L, patients_per_department = 1L, stay_days = c(10L, 0L),
    entries = tibble::tibble(patient_key = 2L, substance_code = "J01CA04",
                             days = 5L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  level <- function(slot)
    ref$table_contributors[ref$table_contributors$table == slot &
                             is.na(ref$table_contributors$row), ]
  e <- level("usage_density_rate_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
  e <- level("incidence_density_rate_table")
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  e <- level("antibiotic_utilization_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
})

test_that("the infectious-agent tables count fewer than the whole dataset where a department has no infection", {
  # Three departments of 50 patient-days each, infections only in the
  # first two: a whole-dataset count — of its days or of its patients —
  # passes none of the infectious-agent assertions below.
  ds <- make_sec_bsi_departments_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  level <- function(slot)
    ref$table_contributors[ref$table_contributors$table == slot &
                             is.na(ref$table_contributors$row), ]
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table",
                 "dev_ass_incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_identical(level(slot)$n_departments, 3L, info = slot)
    expect_identical(level(slot)$n_patients, 3L, info = slot)
  }
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table",
                 "infectious_agent_detection_rate_per_inf_type_table",
                 "resistance_test_rate_table",
                 "infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table",
                 "secondary_bsi_rate_table")) {
    expect_identical(level(slot)$n_departments, 2L, info = slot)
    expect_identical(level(slot)$n_patients, 2L, info = slot)
  }
  for (slot in c("patients_exposed_table", "surgery_rate_table")) {
    expect_identical(level(slot)$n_departments, 3L, info = slot)
    expect_identical(level(slot)$n_patients, 3L, info = slot)
  }
})

test_that("the contributors' marks blank the patients, whole rows included, and keep the departments", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  slot <- "table_contributors"
  partial <- withhold_cells(
    ref, slot, part = "n_patients",
    keys = c(table = "usage_density_rate_table"))
  i <- which(partial[[slot]]$table == "usage_density_rate_table")
  expect_gt(length(i), 0L)
  expect_true(all(is.na(partial[[slot]]$n_patients[i])))
  expect_false(any(is.na(partial[[slot]]$n_departments[i])))
  whole <- withhold_cells(
    ref, slot, keys = c(table = "usage_density_rate_table"))
  j <- which(whole[[slot]]$table == "usage_density_rate_table")
  expect_true(all(is.na(whole[[slot]]$n_patients[j])))
  expect_true(all(is.na(whole[[slot]]$n_departments[j])))
  # A subset key on the §13.8.5 table names its whole set of entries — the
  # table-level one and every per-row one — as the machinery's roxygen
  # documents; only the full key reaches a single entry.
  abr <- "abr_infection_rate_table"
  multi <- withhold_cells(ref, slot, part = "n_patients", keys = c(table = abr))
  m <- which(multi[[slot]]$table == abr)
  expect_gt(length(m), 1L)
  expect_true(all(is.na(multi[[slot]]$n_patients[m])))
  expect_false(any(is.na(multi[[slot]]$n_departments[m])))
  one <- withhold_cells(
    ref, slot, part = "n_patients",
    keys = c(table = abr, abr = "3gcr", row = "Total"))
  s <- which(one[[slot]]$table == abr & !is.na(one[[slot]]$abr) &
               one[[slot]]$abr == "3gcr" & one[[slot]]$row == "Total")
  expect_identical(length(s), 1L)
  expect_true(is.na(one[[slot]]$n_patients[s]))
  kept <- setdiff(which(one[[slot]]$table == abr), s)
  expect_false(any(is.na(one[[slot]]$n_patients[kept])))
  # A mark on the contributors touches the slot it names and nothing else:
  # the remaining slots, classed dataset though it is, stand unchanged.
  expect_s3_class(whole, "neoipcr_ref_ds")
  others <- setdiff(names(ref), c(slot, "withheld"))
  for (name in others)
    expect_identical(whole[[name]], ref[[name]], info = name)
})

test_that("the contributors stay out of the rate-definition stamps and join no benchmark table", {
  # The stamp list names the tables get_benchmark_data() joins and the report
  # lists under §13.1.7; contributors are neither. The benchmark carries the
  # reference's frame unjoined under its name, so the Partner Report can
  # state contributors beside the figures it compares (§13.11.2), withheld
  # marks included; a department dataset has none, and their presence lists
  # nothing as incomparable.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_false("table_contributors" %in%
                 as.character(ref$metadata$rate_definitions$table))
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = ref))
  # The slot is the benchmark's own, keyed by dataset name; it joins none of
  # the compared tables, which is what the join loop below the slot shows.
  expect_true("table_contributors" %in% names(merged))
  expect_null(merged$table_contributors[["own"]])
  carried <- merged$table_contributors[["ref"]]
  expect_identical(nrow(carried), nrow(ref$table_contributors))
  expect_identical(carried, ref$table_contributors)
  expect_identical(nrow(merged$not_comparable), 0L)
  # A mark on the reference's contributors rides into the benchmark: the
  # blanked patients arrive blanked, the departments kept.
  marked <- withhold_cells(
    ref, "table_contributors", part = "n_patients",
    keys = c(table = "usage_density_rate_table"))
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = marked))
  carried <- merged$table_contributors[["ref"]]
  i <- which(carried$table == "usage_density_rate_table" & is.na(carried$row))
  expect_identical(length(i), 1L)
  expect_true(is.na(carried$n_patients[i]))
  expect_false(any(is.na(carried$n_patients[-i])))
  expect_false(any(is.na(carried$n_departments)))
  # A stale mark: the frame the dataset carries was computed again after the
  # mark was set and still holds its numbers, the way a dataset serialized
  # around a mark can. The benchmark blanks it all the same on its way out,
  # patients blanked and departments kept; the check guarding that blanking
  # over the carried frames never fires here, where the blanking pass runs
  # first — a test of its own drives it below.
  stale <- marked
  stale$table_contributors <- ref$table_contributors
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = stale))
  carried <- merged$table_contributors[["ref"]]
  i <- which(carried$table == "usage_density_rate_table" & is.na(carried$row))
  expect_identical(length(i), 1L)
  expect_true(is.na(carried$n_patients[i]))
  expect_false(any(is.na(carried$n_patients[-i])))
  expect_false(any(is.na(carried$n_departments)))
})

test_that(".assert_benchmark_cells_blank refuses a benchmark whose carried contributors frame shows a marked figure", {
  # The masking pass runs first, so the check never fires in the pipeline; it
  # is the backstop for a blanking regression over the carried frames, driven
  # directly: the frame under the dataset's name still shows counts a
  # whole-table mark covers, which must abort — as the merged-table backstop
  # is driven on its own figures in test-calc-api-withheld.R.
  ds <- list(
    withheld = neoipcr:::withheld_mark(NULL, "table_contributors"),
    table_contributors = tibble::tibble(
      table = "usage_density_rate_table", abr = NA_character_,
      row = NA_character_, n_departments = 1L, n_patients = 1L))
  benchmark <- list(
    table_contributors = list(
      ref = tibble::tibble(
        table = "usage_density_rate_table", abr = NA_character_,
        row = NA_character_, n_departments = 1L, n_patients = 3L)))
  expect_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, ds, "_ref", "ref"),
    class = "neoipcr_withheld_value")
  # Keyed marks, the coordinate §13.11.2 takes when it withholds one entry's
  # patients: a mark whose key matches a standing figure aborts — the
  # keyed-row branch reaching that row — and a mark whose key matches no row
  # holds nothing to keep missing, as the merged-table path's unmatched key
  # does.
  keyed <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_patients",
      keys = c(table = "usage_density_rate_table")),
    table_contributors = ds$table_contributors)
  expect_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, keyed, "_ref", "ref"),
    class = "neoipcr_withheld_value")
  unmatched <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_patients",
      keys = c(table = "resistance_test_rate_table")),
    table_contributors = ds$table_contributors)
  expect_no_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, unmatched, "_ref", "ref"))
})

test_that("the mask blanks the carried frame at a keyed part and only there", {
  # The blanking at the carry reads the dataset's slot, so the mask's branch
  # over the carried frame runs where that blanking missed — the guard's own
  # ground, driven on an unblanked frame of several entries: the keyed part
  # mark blanks its entry's `n_patients`, keeps that entry's
  # `n_departments`, and touches no other entry.
  entry <- function(table, d, p)
    tibble::tibble(table = table, abr = NA_character_, row = NA_character_,
                   n_departments = d, n_patients = p)
  carried <- dplyr::bind_rows(
    entry("usage_density_rate_table", 3L, 9L),
    entry("incidence_density_rate_table", 2L, 5L),
    entry("antibiotic_utilization_table", 1L, 4L))
  ds <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_patients",
      keys = c(table = "usage_density_rate_table")),
    table_contributors = carried)
  benchmark <- list(table_contributors = list(ref = carried))
  masked <- neoipcr:::.withheld_mask_benchmark(benchmark, ds, "", "ref")
  frame <- masked$table_contributors$ref
  i <- which(frame$table == "usage_density_rate_table")
  expect_identical(length(i), 1L)
  expect_true(is.na(frame$n_patients[i]))
  expect_identical(frame$n_departments[i], 3L)
  expect_false(any(is.na(frame$n_patients[-i])))
  expect_false(any(is.na(frame$n_departments[-i])))
})

test_that("the benchmark refuses an unnamed dataset that carries contributors", {
  # An unnamed dataset is filed under the empty name, which `[[""]]` reads
  # back as nothing: the masking and the check could not reach its frame and
  # a report could not retrieve it. The call refuses it; an unnamed dataset
  # carrying neither contributors nor marks stays allowed, its columns
  # taking no suffix.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_error(
    suppressWarnings(get_benchmark_data(own = own, ref)),
    class = "neoipcr_unnamed_benchmark_dataset")
  plain <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_no_error(suppressWarnings(get_benchmark_data(own = own, plain)))
})

test_that("the carried contributors path skips a part it holds no column for", {
  # A stored index outlives the columns it was written against — its marks
  # are live input, not a fresh refusal — and a part the carried frame holds
  # no column of must pass as the merged-table path's own no-match `next`
  # does. Indexing the frame with such a part would append it as a column of
  # `NA`s, and the check, reading what the mask had just added, would find
  # only blanks: a corrupted frame ships while both passes report success.
  ds <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_liquidations"),
    table_contributors = tibble::tibble(
      table = "usage_density_rate_table", abr = NA_character_,
      row = NA_character_, n_departments = 1L, n_patients = 1L))
  benchmark <- list(
    table_contributors = list(
      ref = tibble::tibble(
        table = "usage_density_rate_table", abr = NA_character_,
        row = NA_character_, n_departments = 1L, n_patients = 3L)))
  masked <- neoipcr:::.withheld_mask_benchmark(benchmark, ds, "", "ref")
  expect_false("n_liquidations" %in% names(masked$table_contributors$ref))
  expect_identical(masked$table_contributors$ref$n_patients, 3L)
  expect_no_error(
    neoipcr:::.assert_benchmark_cells_blank(masked, ds, "", "ref"))
})
