test_that("edition normalizes to integer bounds", {
  expect_null(neoipcr:::.edition_to_bounds(NULL))

  bw <- neoipcr:::.edition_to_bounds(list(birth_weight_from = 500, birth_weight_to = 999))
  expect_identical(bw, list(birth_weight_from = 500L, birth_weight_to = 999L))

  # the forms a bound may be given in: a whole double and a numeric string both stand
  expect_identical(neoipcr:::.edition_to_bounds(list(gestational_age_from = 24))$gestational_age_from, 24L)
  expect_identical(neoipcr:::.edition_to_bounds(list(gestational_age_to = "31"))$gestational_age_to, 31L)
})

test_that("a malformed edition aborts with neoipcr_invalid_edition", {
  malformed <- list(
    "not a list"               = "500-999 g",
    "empty list"               = list(),
    "unnamed list"             = list(500, 999),
    "unrecognized name"        = list(foo = 1),
    "duplicate name"           = list(birth_weight_from = 500, birth_weight_from = 999),
    "fraction"                 = list(birth_weight_from = 500.5),
    "out of integer range"     = list(birth_weight_from = 2^31),
    "missing value"            = list(birth_weight_from = NA),
    "non-numeric string"       = list(birth_weight_to = "abc"),
    "a vector"                 = list(birth_weight_from = c(500, 999))
  )
  for (case in malformed)
    expect_error(neoipcr:::.edition_to_bounds(case), class = "neoipcr_invalid_edition")
})

test_that("a whole-range import passes and an already-bound one is refused", {
  x <- function(opts) structure(list(metadata = list(dataset_options = opts)),
                                class = "neoipcr_ds")
  whole <- function() list(birth_weight_from = NULL, birth_weight_to = NULL,
                           gestational_age_from = NULL, gestational_age_to = NULL)
  expect_invisible(neoipcr:::.assert_whole_range_import(x(whole())))

  bound <- whole(); bound$birth_weight_to <- 999L
  expect_error(neoipcr:::.assert_whole_range_import(x(bound)), class = "neoipcr_invalid_edition")
})

test_that("a birth-weight bound narrows a whole-range import inclusively and returns a fresh cache", {
  # Every fixture patient is 1500 g. filter_dataset also runs its post-filter,
  # which drops a patient of its own, so the raw count and a narrowed count differ
  # by the post-filter, not the bound: what proves the bound is that it is
  # inclusive, keeping every patient the un-narrowed filter keeps.
  whole <- make_populated_test_ds(n_patients = 3L)
  expect_gte(nrow(whole$patients), 1L)

  # Compute a cached denominator over the whole range, as a caller would, so its
  # entry genuinely occupies the dataset's cache before narrowing.
  neoipcr:::get_risk_time(whole)
  expect_false(is.null(neoipcr:::get_cached(whole, "risk_time")))

  baseline <- neoipcr:::.narrow_edition_import(whole, list())
  inside <- neoipcr:::.narrow_edition_import(whole, list(birth_weight_from = 1500L,
                                                         birth_weight_to = 1500L))
  expect_identical(inside$patients$patient_key, baseline$patients$patient_key)

  outside <- neoipcr:::.narrow_edition_import(whole, list(birth_weight_from = 1000L,
                                                          birth_weight_to = 1499L))
  expect_identical(nrow(outside$patients), 0L)

  # filter_dataset keeps x$.cache; a fresh cache forces the builders to recompute.
  expect_null(neoipcr:::get_cached(inside, "risk_time"))
})

test_that("narrowing a whole-range import to a class equals importing at that class bound", {
  # The engine builds a class dataset by narrowing a whole-range import.
  # This proves that narrowing reads the same as importing the class directly: the
  # class 1000-1499 g keeps the 1200 g patient (PAT_1) and drops the 900 g one
  # (PAT_2), and every survivor's enrollments, events and forms are those of the
  # kept patient on both paths. Keys are per-import pseudonyms, so the comparison
  # is on the stable public patient ids and the surviving row counts.
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")
  fx <- list(
    me                = read_fixture_text("me-nested.json"),
    metadata          = build_metadata_response("2.40.12.0",
                                                patient_eligibility = TRUE),
    organisationUnits = read_fixture_text("orgunits-departments.json"),
    trackedEntities   = read_fixture_text("tracker-trackedEntities-eligibility.json"),
    enrollments       = read_fixture_text("tracker-enrollments.json"),
    events            = read_fixture_text("tracker-events.json"))
  opts <- function(...) dhis2_dataset_options(
    include_patient             = "full",
    patient_columns             = c("id", "birth_weight"),
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = TRUE,
    ...)

  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  whole <- import_dhis2(conn, opts())
  expect_setequal(as.character(whole$patients$patient_id), c("PAT_1", "PAT_2"))

  narrowed <- neoipcr:::.narrow_edition_import(whole, list(birth_weight_from = 1000L,
                                                           birth_weight_to = 1499L))

  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  bounded <- import_dhis2(conn, opts(birth_weight_from = 1000, birth_weight_to = 1499))

  expect_setequal(as.character(narrowed$patients$patient_id),
                  as.character(bounded$patients$patient_id))
  expect_equal(as.character(narrowed$patients$patient_id), "PAT_1")
  expect_equal(nrow(narrowed$enrollments), nrow(bounded$enrollments))
  expect_equal(nrow(narrowed$events), nrow(bounded$events))
  expect_equal(nrow(narrowed$admissionData), nrow(bounded$admissionData))
})

test_that("calculate_reference_data accepts an edition, narrowing exactly as the manual path does", {
  # A class report runs the same reference calculation over the whole-range
  # import narrowed to the class. The result must equal the same calculation
  # over that narrowing done by hand, so `edition` is a route to the narrowing,
  # not a second computation. A malformed edition is refused, and so is a
  # non-NULL edition over an import that already carries a range bound.
  x <- make_calc_test_ds()
  class_bounds <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)

  via_edition <- calculate_reference_data(x, edition = class_bounds, use_cache = FALSE)
  by_hand <- calculate_reference_data(
    neoipcr:::.narrow_edition_import(x, class_bounds), use_cache = FALSE)
  # Each call stamps the moment it ran; the report itself is what must match.
  via_edition$metadata$calculated <- NULL
  by_hand$metadata$calculated <- NULL
  expect_identical(via_edition, by_hand)

  # A class report states its range: the result's stamped options carry the
  # class bounds the engine narrowed to, not the whole range the import came in.
  stamped <- via_edition$metadata$dataset_options
  expect_identical(stamped$birth_weight_from, 1000L)
  expect_identical(stamped$birth_weight_to, 1499L)

  default <- calculate_reference_data(x, use_cache = FALSE)
  explicit <- calculate_reference_data(x, edition = NULL, use_cache = FALSE)
  default$metadata$calculated <- NULL
  explicit$metadata$calculated <- NULL
  expect_identical(default, explicit)

  expect_error(
    calculate_reference_data(x, edition = list(birth_weight_from = "abc"),
                             use_cache = FALSE),
    class = "neoipcr_invalid_edition")
  expect_error(
    calculate_reference_data(x, edition = list(birth_weight_from = 1000.5),
                             use_cache = FALSE),
    class = "neoipcr_invalid_edition")

  bound <- x
  bound$metadata$dataset_options$birth_weight_to <- 1499L
  expect_error(
    calculate_reference_data(bound, edition = class_bounds, use_cache = FALSE),
    class = "neoipcr_invalid_edition")
})

test_that("an edition whose part needs a patient column the import lacks is refused", {
  # The check reads the patient TABLE, never the attached options, which an
  # older persisted dataset can misdescribe.
  ds <- function(patients, opts = list())
    structure(list(metadata = list(dataset_options = opts), patients = patients),
              class = "neoipcr_ds")
  bw_class <- list(birth_weight_from = 500L, birth_weight_to = 999L)
  ga_range <- list(gestational_age_from = 24L, gestational_age_to = 27L)

  only_key <- tibble::tibble(patient_key = 1:3)
  only_bw  <- tibble::tibble(patient_key = 1:3, birth_weight = c(800L, 1200L, 1500L))
  only_ga  <- tibble::tibble(patient_key = 1:3, total_gestation_days = c(200L, 300L, 400L))
  both     <- tibble::tibble(patient_key = 1:3, birth_weight = 1:3,
                             total_gestation_days = 1:3)

  # Eligibility active (the default): narrowing runs the eligibility filter, which
  # reads both columns whatever part the edition names, so both are needed even for
  # a birth-weight class; each one-sided table is refused for the column it lacks.
  for (case in list(
         list(tbl = only_bw,  lacks = "total_gestation_days"),
         list(tbl = only_ga,  lacks = "birth_weight"),
         list(tbl = only_key, lacks = "birth_weight"))) {
    bw_err <- expect_error(
      neoipcr:::.assert_edition_import_columns(ds(case$tbl), bw_class),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(bw_err), case$lacks, fixed = TRUE)
    expect_error(neoipcr:::.assert_edition_import_columns(ds(case$tbl), ga_range),
                 class = "neoipcr_unmet_import_options")
  }
  # A table missing both names both missing columns, and points at the attributes.
  both_err <- expect_error(
    neoipcr:::.assert_edition_import_columns(
      ds(only_key, opts = list(patient_columns = c("birth_weight", "gestational_age"))),
      bw_class),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(both_err), "birth_weight", fixed = TRUE)
  expect_match(conditionMessage(both_err), "total_gestation_days", fixed = TRUE)
  expect_match(conditionMessage(both_err), "gestational_age", fixed = TRUE)

  # Eligibility skipped (include_ineligible_patients = TRUE): each part is read by
  # its own bound alone, so the birth-weight class needs only birth_weight and the
  # gestational-age range only total_gestation_days.
  elig_off <- list(include_ineligible_patients = TRUE)
  expect_invisible(neoipcr:::.assert_edition_import_columns(ds(only_bw, elig_off), bw_class))
  expect_invisible(neoipcr:::.assert_edition_import_columns(ds(only_ga, elig_off), ga_range))
  # Both columns present satisfy either configuration.
  expect_invisible(neoipcr:::.assert_edition_import_columns(ds(both), bw_class))
  expect_invisible(neoipcr:::.assert_edition_import_columns(ds(both), ga_range))
})

test_that("calculate_reference_data refuses a class report whose column the import lacks", {
  # Removing the column stands for a patient_columns selection without the
  # attribute: the import carries only what the selection names. The refusal
  # must come before any narrowing, so an import whose other tables cannot
  # sustain the calculation still raises the import error, not a downstream one.
  x <- make_calc_test_ds()
  x$patients$birth_weight <- NULL
  expect_error(
    calculate_reference_data(x, edition = list(birth_weight_from = 500L,
                                               birth_weight_to = 999L),
                             use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
})
