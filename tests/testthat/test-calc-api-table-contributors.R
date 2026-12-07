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
  # The resistance rates divide the tested detections and their Tested shares
  # the applicable ones, so either makes a department or patient a
  # contributor; both twins share the denominator.
  in_tree_det <- detections[detections$in_tree, ]
  divides_resistance <- rowSums(as.matrix(in_tree_det[c(
    paste0("applies_", neoipcr:::infectious_agent_resistance_categories),
    paste0("tested_", neoipcr:::infectious_agent_resistance_categories)
  )])) > 0
  resistance_departments <- length(unique(in_tree_det$department_key[divides_resistance]))
  resistance_patients <- unique(
    ds$events$patient_key[match(
      in_tree_det$event_key[divides_resistance], ds$events$event_key)])
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- level(slot)
    expect_identical(e$n_departments, resistance_departments |> as.integer(),
                     info = slot)
    expect_identical(e$n_patients,
                     length(resistance_patients) |> as.integer(),
                     info = slot)
  }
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
  # The quartile fixture holds departments whose applicable detections of the
  # 3GCR category carry no result: exactly the leave-out of §13.8.5.
  ds <- make_resistance_quartile_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    tbl <- ref[[slot]]
    e <- contrib[contrib$table == slot, ]
    # `==` reads NA on the table-level entry's key columns and an `NA` index
    # would fetch a phantom row, so a hit must first be a keyed entry.
    keyed <- function(abr, row)
      e[!is.na(e$abr) & e$abr == abr & !is.na(e$row) & e$row == row, ]
    # One entry per table row: a Total per category, one per node per category.
    totals <- tbl[is.na(tbl$node_id), ]
    nodes <- tbl[!is.na(tbl$node_id), ]
    expect_gt(nrow(nodes), 0L)
    for (row in seq_len(nrow(totals))) {
      hit <- keyed(totals$abr[row], "Total")
      expect_identical(nrow(hit), 1L,
                       info = paste(slot, totals$abr[row], "Total"))
    }
    for (row in seq_len(nrow(nodes))) {
      hit <- keyed(nodes$abr[row], nodes$node_id[row])
      expect_identical(nrow(hit), 1L,
                       info = paste(slot, nodes$abr[row], nodes$node_id[row]))
    }
    # A Total row's contributors are the departments with patient-days less
    # those its pooled figure leaves out: the departments whose applicable
    # detections of the category hold no recorded result (the leave-out the
    # table itself reads off the completeness counts). A node row leaves out
    # what the resistance rates' own `untested` marks name for its node.
    dept_days <- neoipcr:::get_risk_time(
      ds, group_cols = "enrollment_department_key", use_cache = FALSE) |>
      dplyr::filter(.data$patient_days > 0)
    untested <- neoipcr:::get_resistance_test_counts(ds, use_cache = FALSE) |>
      dplyr::filter(.data$cond == "routine", .data$total > 0L, .data$n == 0L)
    rows <- if (slot == "abr_infection_rate_table") "groups" else "ontology"
    node_untested <- neoipcr:::get_infectious_agent_resistance_rates(
      ds, rows = rows, use_cache = FALSE)$rows |>
      dplyr::filter(.data$untested)
    # The fixture must exercise the leave-out: some category must lose a
    # department that has patient-days, or the totals prove nothing, and
    # some node must, or the node rows prove nothing.
    bites <- 0L
    for (row in seq_len(nrow(totals))) {
      hit <- keyed(totals$abr[row], "Total")
      leave_out <- unique(untested$department_key[untested$abr == totals$abr[row]])
      lost <- intersect(dept_days$enrollment_department_key, leave_out)
      bites <- bites + (length(lost) > 0L)
      expect_identical(
        hit$n_departments,
        (nrow(dept_days) - length(lost)) |> as.integer(),
        info = paste(slot, totals$abr[row], "Total"))
    }
    expect_gt(bites, 0L)
    node_bites <- 0L
    for (row in seq_len(nrow(nodes))) {
      hit <- keyed(nodes$abr[row], nodes$node_id[row])
      leave_out <- unique(node_untested$department_key[
        node_untested$abr == nodes$abr[row] &
          node_untested$node_id == nodes$node_id[row]])
      lost <- intersect(dept_days$enrollment_department_key, leave_out)
      node_bites <- node_bites + (length(lost) > 0L)
      expect_identical(
        hit$n_departments,
        (nrow(dept_days) - length(lost)) |> as.integer(),
        info = paste(slot, nodes$abr[row], nodes$node_id[row]))
    }
    expect_gt(node_bites, 0L)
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

test_that("the contributors stay out of the rate-definition stamps and the benchmark", {
  # The stamp list names the tables get_benchmark_data() joins and the report
  # lists under §13.1.7; contributors are neither, so a benchmark of two
  # datasets carries no column of theirs and their absence lists nothing.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_false("table_contributors" %in%
                 as.character(ref$metadata$rate_definitions$table))
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = ref))
  expect_false("table_contributors" %in% names(merged))
  expect_identical(nrow(merged$not_comparable), 0L)
})
