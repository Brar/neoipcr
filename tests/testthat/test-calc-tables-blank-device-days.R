# The stay whose form leaves a device's or another factor's day count blank
# leaves that row, days and infections alike, as the stay of blank patient-days
# leaves the figures over patient-days (API design §13.1.6, §13.11.2). These
# tests cover the device-associated and usage tables of both editions and the
# contributors, over enough departments to enter a reference quartile.

# Seven stays over six departments: each of the first five departments keeps
# one stay of 100 patient-days and 100 CVC-days with one, two, three, four,
# and five CVC-associated infections; department 6 keeps patient 6's two
# stays, the first with 100 CVC-days and five infections, the second with a
# blank CVC-day count and two infections. The blank stay's patient-days are
# known.
blank_cvc_stays <- function() {
  tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
    1L, 1L, 100L, 100L,
    2L, 2L, 100L, 100L,
    3L, 3L, 100L, 100L,
    4L, 4L, 100L, 100L,
    5L, 5L, 100L, 100L,
    6L, 6L, 100L, 100L,
    6L, 6L, 100L, NA_integer_)
}

blank_cvc_forms <- function() {
  tibble::tibble(
    event_type_key = "bsi",
    stay = rep(1:7, c(1L, 2L, 3L, 4L, 5L, 5L, 2L)),
    dev_ass = "1")
}

make_blank_cvc_ds <- function() {
  make_clustered_calc_test_ds(blank_cvc_stays(), forms = blank_cvc_forms())
}

test_that("the stay of blank device-days leaves that device's reference row, its infections with it", {
  # Its two infections and its unknown days leave the CVC row; the same
  # patient's other stay and every other department count whole. The figures
  # therefore read 20 infections over the six departments' 600 known CVC-days
  # — 33 1/3 per 1000 — and department 6 enters the quartiles with its known
  # stay's rate of 50, not out of the table: without it, the third quartile
  # would be 40. All of it stands three times over, so that the row shows its
  # quartiles.
  ds <- repeat_departments(make_blank_cvc_ds())
  r <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  cvc <- r[r$dev == "cvc", ]
  expect_equal(cvc$n, 60L)
  expect_equal(cvc$pooled, 20 / 600 * 1000)
  expect_equal(c(cvc$q1, cvc$q2, cvc$q3), c(20, 35, 50))
  ci <- neoipcr:::.order_statistic_quartile_ci(
    rep(c(1, 2, 3, 4, 5, 5), 3), rep(100, 18), multiplier = 1000)
  limits <- paste0("q", rep(1:3, each = 2), c("_ci_lower", "_ci_upper"))
  expect_equal(unlist(cvc[limits]), unlist(ci[limits]))
  expect_equal(cvc$entering_departments, 18L)
  expect_equal(cvc$zero_departments, 0L)
  expect_equal(cvc$quartile_departments, 18L)
})

test_that("the stay of blank device-days leaves that device's row in the department's own edition too", {
  # The clustering reads the patients: patient 6 keeps its known stay's 100
  # CVC-days and five infections and stands in the row; only the blank stay's
  # two infections and no days leave. The whole dataset's own edition reads
  # the same 20 over 600 as the reference's pooled figure.
  ds <- make_blank_cvc_ds()
  own <- get_dev_ass_incidence_density_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  cvc <- own[own$dev == "cvc", ]
  expect_equal(cvc$n, 20L)
  expect_equal(cvc$pooled, 20 / 600 * 1000)
})

test_that("a blank device-day count reaches the reference dataset's contributors of both tables", {
  # The fixture's departments 3 times over. The sixth department keeps a known
  # stay with days of the device, so it contributes to the device's row and,
  # with its known patient-days, to the usage row; the blank stay itself
  # contributes to neither. Eighteen departments and 18 patients stand in both
  # entries, and the whole reference calculation runs to the end, its quartiles
  # over 18 departments included. A published reference withholds the usage
  # row's entry, which 3 departments' stays leave (§13.1.6), so the counts are
  # read before the withholding.
  ref <- calculate_unwithheld_reference_data(
    repeat_departments(make_blank_cvc_ds()), use_cache = FALSE)
  shown <- ref$dev_ass_incidence_density_rate_table
  expect_false(is.na(shown$q2[shown$dev == "cvc"]))
  contrib <- ref$table_contributors
  row_entry <- function(slot) {
    contrib[contrib$table == slot & !is.na(contrib$row) &
              contrib$row == "cvc", ]
  }
  for (slot in c("dev_ass_incidence_density_rate_table",
                 "usage_density_rate_table")) {
    e <- row_entry(slot)
    expect_identical(nrow(e), 1L, info = slot)
    expect_identical(e$n_departments, 18L, info = slot)
    expect_identical(e$n_patients, 18L, info = slot)
  }
})

test_that("the stay of blank factor-days leaves the usage row with its patient-days", {
  # The usage row divides factor-days by the patient-days of the stays that
  # answered that factor's count: the blank stay's 100 patient-days leave the
  # CVC row's denominator with its unknown days, while the row reads the
  # 600 known CVC-days over the 600 patient-days that stay — 100 per 100
  # patient-days. A factor no stay's form left blank keeps all seven stays'
  # 700 patient-days. The table takes these departments three times over.
  ds <- repeat_departments(make_blank_cvc_ds())
  u <- get_usage_density_rate_table(ds, use_cache = FALSE)
  cvc <- u[u$factor == "cvc", ]
  expect_equal(cvc$n, 1800L)
  expect_equal(cvc$pooled, 600 / 600 * 100)
  expect_equal(cvc$entering_departments, 18L)
  pvc <- u[u$factor == "pvc", ]
  expect_equal(pvc$pooled, 0)
})

# Seven stays over seven departments, one patient each: the first six keep
# 100 patient-days and 100 CVC-days with one CVC-associated infection; the
# seventh's form leaves the CVC-day count blank, so department 7 has no
# known days of the device at all.
blank_all_cvc_stays <- function() {
  tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
    1L, 1L, 100L, 100L,
    2L, 2L, 100L, 100L,
    3L, 3L, 100L, 100L,
    4L, 4L, 100L, 100L,
    5L, 5L, 100L, 100L,
    6L, 6L, 100L, 100L,
    7L, 7L, 100L, NA_integer_)
}

make_blank_all_cvc_ds <- function() {
  make_clustered_calc_test_ds(
    blank_all_cvc_stays(),
    forms = tibble::tibble(
      event_type_key = "bsi",
      stay = 1:6,
      dev_ass = "1"))
}

test_that("the department whose stays all leave the device's row stands in no count of it", {
  # Department 7's stay leaves the CVC row with its patient-days, so the row
  # divides the six departments' 600 known CVC-days over the 600 patient-days
  # of the stays that answered, and department 7 and patient 7 stand in no
  # CVC count. A factor no stay left blank — PVC — keeps all seven, and the
  # usage table's own entry counts every department with patient-days. The
  # seven departments stand three times over: 18 of the 21 enter the row.
  ds <- repeat_departments(make_blank_all_cvc_ds())
  u <- get_usage_density_rate_table(ds, use_cache = FALSE)
  cvc <- u[u$factor == "cvc", ]
  expect_equal(cvc$n, 1800L)
  expect_equal(cvc$pooled, 600 / 600 * 100)
  expect_equal(cvc$entering_departments, 18L)
  # No stay had a peripheral catheter: a known 0 over all 21 departments.
  pvc <- u[u$factor == "pvc", ]
  expect_equal(pvc$n, 0L)
  expect_equal(pvc$pooled, 0)
  # The entries before a published reference withholds the usage row's.
  ref <- calculate_unwithheld_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  entry_of <- function(slot, row) {
    e <- contrib[contrib$table == slot &
                   !is.na(contrib$row) & contrib$row == row, ]
    expect_identical(nrow(e), 1L, info = paste(slot, row))
    c(e$n_departments, e$n_patients)
  }
  expect_identical(entry_of("usage_density_rate_table", "cvc"), c(18L, 18L))
  expect_identical(entry_of("usage_density_rate_table", "pvc"), c(21L, 21L))
  expect_identical(
    entry_of("dev_ass_incidence_density_rate_table", "cvc"), c(18L, 18L))
  whole <- function(slot) {
    e <- contrib[contrib$table == slot & is.na(contrib$row), ]
    expect_identical(nrow(e), 1L, info = slot)
    c(e$n_departments, e$n_patients)
  }
  expect_identical(whole("dev_ass_incidence_density_rate_table"), c(18L, 18L))
  expect_identical(whole("usage_density_rate_table"), c(21L, 21L))
})

test_that("a blank count of a device beside a known one of the same patient leaves its own row, and a ventilation's that of any support", {
  # Six patients of a department each, with 60 invasive and 40 non-invasive
  # ventilation days and 50 days of a peripheral catheter, and one infection
  # associated with each. The sixth has a second stay of 50 invasive days with
  # the non-invasive count, and so the total, and the catheter's count blank,
  # and one infection associated with each again: its invasive days and pneumonia
  # stand in the invasive row, its non-invasive pneumonia and its sepsis leave
  # their rows, and both pneumonias leave the row of any support.
  blank <- c(rep(FALSE, 6), TRUE)
  known <- \(days) replace(rep(days, 7L), blank, NA_integer_)
  stays <- tibble::tibble(
    patient_key = c(1:6, 6L), department_key = c(1:6, 6L),
    patient_days = 100L, inv_days = c(rep(60L, 6), 50L),
    niv_days = known(40L), vs_days = known(100L), pvc_days = known(50L))
  ds <- make_clustered_calc_test_ds(
    stays,
    forms = tibble::tibble(
      event_type_key = rep(c("hap", "hap", "bsi"), 7L),
      stay = rep(1:7, each = 3L), dev_ass = rep(c("1", "2", "2"), 7L)))
  for (quartiles in c(TRUE, FALSE)) {
    r <- get_dev_ass_incidence_density_rate_table(
      ds, use_cache = FALSE, include_quartiles = quartiles)
    row <- function(dev) r[r$dev == dev, ]
    expect_equal(row("inv")$n, 7L)
    expect_equal(row("inv")$pooled, 7 / 410 * 1000)
    expect_equal(row("niv")$n, 6L)
    expect_equal(row("niv")$pooled, 25)
    expect_equal(row("vs")$n, 12L)
    expect_equal(row("vs")$pooled, 20)
    expect_equal(row("pvc")$n, 6L)
    expect_equal(row("pvc")$pooled, 20)
  }
})

test_that("a row that every stay leaves stands without a figure and without contributors", {
  # No form states a day count of the central venous catheter, though 21
  # infections are associated with one.
  stays <- blank_cvc_stays()
  stays$cvc_days <- NA_integer_
  ds <- make_clustered_calc_test_ds(stays, forms = blank_cvc_forms())
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  own <- calculate_department_data(ds, use_cache = FALSE)
  figures <- list(
    ref$usage_density_rate_table, ref$dev_ass_incidence_density_rate_table,
    dplyr::rename(own$usage_density_rate_table, pooled = "rate"),
    own$dev_ass_incidence_density_rate_table)
  for (tbl in figures) {
    row <- tbl[tbl[[1L]] == "cvc", ]
    expect_equal(nrow(row), 1L)
    expect_true(is.na(row$pooled))
    expect_true(row$no_interval)
    expect_true(row$sparse_data)
    expect_false(row$few_departments)
  }
  entries <- ref$table_contributors
  entries <- entries[entries$row %in% "cvc" &
                       entries$table %in% c(
                         "usage_density_rate_table",
                         "dev_ass_incidence_density_rate_table"), ]
  expect_equal(entries$n_departments, c(0L, 0L))
  expect_equal(entries$n_patients, c(0L, 0L))
})

test_that("a stay without a surveillance-end form leaves the figures over days in both editions", {
  # Patient 1 has two stays in department 1: one of 100 patient-days with one
  # CVC-associated sepsis, and one whose surveillance-end form is missing, with
  # two. The days of that stay are unknown, so its infections leave with it
  # (API design §13.1.4 item 5), whether the figure clusters by the patients,
  # one of whom holds both stays, or by the departments.
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = c(1L, 1L), department_key = 1L,
                   patient_days = 100L, cvc_days = 50L),
    forms = tibble::tibble(event_type_key = "bsi", stay = c(1L, 2L, 2L),
                           dev_ass = "1"))
  ds$surveillanceEndData <- ds$surveillanceEndData[1L, ]
  for (quartiles in c(TRUE, FALSE)) {
    incidence <- get_incidence_density_rate_table(
      ds, use_cache = FALSE, include_quartiles = quartiles)
    devices <- get_dev_ass_incidence_density_rate_table(
      ds, use_cache = FALSE, include_quartiles = quartiles)
    expect_equal(incidence$n[incidence$inf == "bsi"], 1L)
    expect_equal(incidence$pooled[incidence$inf == "bsi"], 1 / 100 * 1000)
    expect_equal(devices$n[devices$dev == "cvc"], 1L)
    expect_equal(devices$pooled[devices$dev == "cvc"], 1 / 50 * 1000)
  }
})
