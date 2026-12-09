# The ground the joint rule of API-DESIGN.md §13.11.2 decides a division
# over: the published editions by name, and the per-department denominators
# of each part of the division and its rest. The rest is the whole range less
# its two parts, so it holds the unrecorded birth weights and gestational
# ages by construction.

# Fixture: eight patients in two departments whose birth weights straddle the
# two birth-weight classes and the rest, and whose gestational age is 30+0
# everywhere, so 210 days — 30 completed weeks — inside 28–31 weeks alone.
make_division_test_ds <- function() {
  # The builders default every org-unit key to the row's own key, while the
  # metadata holds the two departments, hospitals and countries; the
  # narrowing's pre-filter would then drop every stay from 3 on for its
  # unknown country or department. All stay here in the two.
  orgs <- rep(c(1L, 2L), each = 4L)
  patients <- make_test_patients(
    n = 8L,
    department_key = orgs,
    hospital_key = orgs,
    country_key = orgs,
    world_bank_class_key = orgs,
    birth_weight = c(700L, 700L, 1200L, NA_integer_,
                     600L, 1300L, 1300L, 300L))
  enrollments <- make_test_enrollments(
    n = 8L,
    patient_keys = seq_len(8L),
    department_key = orgs,
    hospital_key = orgs,
    country_key = orgs,
    world_bank_class_key = orgs)
  adm_events <- make_test_events(
    n = 8L, enrollment_keys = seq_len(8L), patient_keys = seq_len(8L),
    event_type_keys = rep("adm", 8L))
  end_events <- make_test_events(
    n = 8L, enrollment_keys = seq_len(8L), patient_keys = seq_len(8L),
    event_type_keys = rep("end", 8L))
  end_events$event_key <- 8L + seq_len(8L)
  end_events$occurredAt <- as.Date("2024-01-15") + seq_len(8L) - 1L
  all_events <- dplyr::bind_rows(adm_events, end_events)
  md <- read_test_metadata()
  md$departments <- make_test_metadata_departments()
  md$hospitals <- make_test_metadata_hospitals()
  md$countries <- make_test_metadata_countries()
  md$worldBankClasses <- make_test_metadata_wb_classes()
  md$eventTypes <- make_test_metadata_event_types()
  md$users <- make_test_metadata_users()
  md$orgUnitAttributes <- tibble::tibble()
  md$departmentAttributeValues <- tibble::tibble()
  md$hospitalAttributeValues <- tibble::tibble()
  make_test_ds(
    metadata = md,
    patients = patients,
    enrollments = enrollments,
    events = all_events,
    admissionData = make_test_admission_data(adm_events$event_key),
    surveillanceEndData = make_test_surveillance_end_data(end_events$event_key),
    eventNotes = make_test_event_notes(all_events$event_key[1:2]))
}

test_that("the published editions are accepted by name", {
  expect_identical(neoipcr:::.edition_to_bounds("500–999 g"),
                   list(birth_weight_from = 500L, birth_weight_to = 999L))
  expect_identical(neoipcr:::.edition_to_bounds("1000–1499 g"),
                   list(birth_weight_from = 1000L, birth_weight_to = 1499L))
  expect_identical(neoipcr:::.edition_to_bounds("24–27 weeks"),
                   list(gestational_age_from = 24L, gestational_age_to = 27L))
  expect_identical(neoipcr:::.edition_to_bounds("28–31 weeks"),
                   list(gestational_age_from = 28L, gestational_age_to = 31L))
})

test_that("an unrecognized edition is refused naming the accepted names", {
  # A plain hyphen is not the en dash of the names, and the names stand
  # whole: no case, spacing, or word-order variant resolves.
  bad <- list("500-999 g", "600–999 g", " 500–999 g", "weeks 24–27",
              42, TRUE, c("500–999 g", "24–27 weeks"))
  for (value in bad) {
    expect_error(neoipcr:::.edition_to_bounds(value),
                 class = "neoipcr_invalid_edition")
    expect_error(neoipcr:::.edition_to_bounds(value), "500–999 g")
  }
})

test_that("calculate_reference_data accepts an edition name for its bounds", {
  x <- make_calc_test_ds()
  via_name <- calculate_reference_data(x, edition = "1000–1499 g",
                                       use_cache = FALSE)
  via_bounds <- calculate_reference_data(
    x, edition = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    use_cache = FALSE)
  via_name$metadata$calculated <- NULL
  via_bounds$metadata$calculated <- NULL
  expect_identical(via_name, via_bounds)
})

test_that("bounds match a published part exactly, whatever the key order", {
  expect_identical(
    neoipcr:::.published_part_of_bounds(
      list(birth_weight_to = 999L, birth_weight_from = 500L)),
    "500–999 g")
  expect_identical(
    neoipcr:::.published_part_of_bounds(
      list(gestational_age_from = 28L, gestational_age_to = 31L)),
    "28–31 weeks")
  # Bounds of no part of the table: accepted, and the joint rule withholds
  # nothing on them (API-DESIGN.md §13.11.2).
  expect_null(neoipcr:::.published_part_of_bounds(
    list(birth_weight_from = 500L, birth_weight_to = 998L)))
  expect_null(neoipcr:::.published_part_of_bounds(
    list(birth_weight_from = 500L)))
  expect_null(neoipcr:::.published_part_of_bounds(
    list(birth_weight_from = 500L, birth_weight_to = 999L,
         gestational_age_from = 24L)))
})

test_that("the birth-weight division partitions every department", {
  x <- make_division_test_ds()
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  c1 <- neoipcr:::.narrow_edition_import(
    x, neoipcr:::.reference_editions[["500–999 g"]])
  c2 <- neoipcr:::.narrow_edition_import(
    x, neoipcr:::.reference_editions[["1000–1499 g"]])

  # Every per-department denominator of a part sums to that part's pooled
  # denominator: the engine decides over what the part's own dataset holds.
  expect_equal(sum(den$n_patients[den$part == "500–999 g"]),
               get_risk_population(c1, use_cache = FALSE)$n_patients)
  expect_equal(sum(den$n_patients[den$part == "1000–1499 g"]),
               get_risk_population(c2, use_cache = FALSE)$n_patients)
  expect_equal(sum(den$patient_days[den$part == "500–999 g"]),
               get_risk_time(c1, use_cache = FALSE)$patient_days)

  # Hand-computed fixture: department 1 holds 2, 1, 1 patients in
  # 500–999 g, 1000–1499 g, and the rest; department 2 holds 1, 2, 1. The
  # rest takes the unrecorded patient of department 1 and the 300 g patient
  # of department 2.
  n <- function(dept, part)
    den$n_patients[den$enrollment_department_key == dept & den$part == part]
  expect_equal(n(1L, "500–999 g"), 2L)
  expect_equal(n(1L, "1000–1499 g"), 1L)
  expect_equal(n(1L, "rest"), 1L)
  expect_equal(n(2L, "500–999 g"), 1L)
  expect_equal(n(2L, "1000–1499 g"), 2L)
  expect_equal(n(2L, "rest"), 1L)

  # Per department the whole is its two parts plus the rest, whatever the
  # measure.
  whole <- get_risk_time(x, group_cols = "enrollment_department_key",
                         use_cache = FALSE)
  whole_pop <- get_risk_population(x, group_cols = "enrollment_department_key",
                                   use_cache = FALSE)
  sum_of <- function(dept, measure) {
    sub <- den[den$enrollment_department_key == dept, ]
    sum(sub[[measure]], na.rm = TRUE)
  }
  for (dept in c(1L, 2L)) {
    expect_equal(sum_of(dept, "patient_days"),
                 whole$patient_days[whole$enrollment_department_key == dept])
    expect_equal(sum_of(dept, "n_enrollments"),
                 whole_pop$n_enrollments[whole_pop$enrollment_department_key == dept])
    expect_equal(sum_of(dept, "n_patients"),
                 whole_pop$n_patients[whole_pop$enrollment_department_key == dept])
  }
})

test_that("the gestational-age division takes the fixture in 28–31 weeks", {
  x <- make_division_test_ds()
  den <- neoipcr:::.division_denominators(x, "gestational_age")
  # 210 days are 30 completed weeks: nothing falls in 24–27 weeks, and the
  # rest stands empty because 28–31 weeks takes every patient. The empty
  # rest stands per department: the rest is the whole less its two parts,
  # so the department rows of the whole stand there at 0.
  whole <- get_risk_time(x, group_cols = "enrollment_department_key",
                         use_cache = FALSE)
  whole_pop <- get_risk_population(x, group_cols = "enrollment_department_key",
                                   use_cache = FALSE)
  rows <- function(part, dept)
    den[den$part == part & den$enrollment_department_key == dept, ]
  for (dept in c(1L, 2L)) {
    c2 <- rows("28–31 weeks", dept)
    expect_equal(nrow(c2), 1L)
    expect_equal(c2$n_patients,
                 whole_pop$n_patients[whole_pop$enrollment_department_key == dept])
    expect_equal(c2$n_enrollments,
                 whole_pop$n_enrollments[whole_pop$enrollment_department_key == dept])
    expect_equal(c2$patient_days,
                 whole$patient_days[whole$enrollment_department_key == dept])
    expect_equal(nrow(rows("24–27 weeks", dept)), 0L)
    rest <- rows("rest", dept)
    expect_equal(nrow(rest), 1L)
    expect_equal(rest$n_patients, 0L)
    expect_equal(rest$n_enrollments, 0L)
    expect_equal(rest$patient_days, 0L)
  }
})
