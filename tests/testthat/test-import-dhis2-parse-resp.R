# A DHIS2 answer leaves out every field whose value is null, and it always
# carries `attributes` on a patient: that field is a list the server sends
# even when it holds no value. The cases below are therefore fields the
# answer omits, never an answer without `attributes`.
#
# End-to-end tests of the tracker answers a DHIS2 server may hand back at
# the boundary of what parse_resp and the readers of import_dhis2() expect:
# an answer that holds nothing, a field the answer omits on every row or on
# some rows, and a timestamp the answer holds unevenly. Each test feeds one
# such answer through import_dhis2() over the offline mock and asserts on
# the dataset the caller receives.
#
# The pseudonymous keys are assigned by a random shuffle within each import,
# so these tests never compare a table across two imports: rows are held by
# their dates, and what must survive the boundary — the links between the
# tables — is asserted as a relation inside the one import that read the
# edited answer.
#
# The boundary cases the suite already holds live in test-import-dhis2.R
# and are not repeated here: an event response whose forms all hold no
# data value, a not-yet-completed form that holds no data value, the empty
# schema-shaped attribute tables of a response carrying no attribute
# values, and the audit fields createdBy / updatedBy / storedBy absent on
# every record (the tests around the audit fixtures, which also cover the
# nested { "username": … } shape of createdBy and updatedBy on all rows).

# ---------------------------------------------------------------------------
# Harness: a small fixture set of its own, edited per test. The fixtures of
# test-import-dhis2.R build on builders local to that file; these tests
# instead take the committed tracker fixtures and edit one field out.
# ---------------------------------------------------------------------------

boundary_opts <- function(...) {
  defaults <- list(
    include_patient             = "full",
    patient_columns             = "id",
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = TRUE)
  do.call(dhis2_dataset_options, utils::modifyList(defaults, list(...)))
}

boundary_conn <- function()
  dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org")

# The unedited baseline answer set at a 2.40 server.
boundary_fixtures <- function() list(
  me                = read_fixture_text("me-nested.json"),
  metadata          = build_metadata_response("2.40.12.0"),
  organisationUnits = read_fixture_text("orgunits-departments.json"),
  trackedEntities   = read_fixture_text("tracker-trackedEntities.json"),
  enrollments       = read_fixture_text("tracker-enrollments.json"),
  events            = read_fixture_text("tracker-events.json"))

as_json <- function(x)
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))

# Import the baseline answers with the rows of one tracker endpoint passed
# through `edit`, a function over the parsed list of that endpoint's rows.
import_edited <- function(endpoint, edit, opts = boundary_opts()) {
  fixture_name <- switch(
    endpoint,
    trackedEntities = "tracker-trackedEntities.json",
    enrollments     = "tracker-enrollments.json",
    events          = "tracker-events.json")
  body <- jsonlite::fromJSON(read_fixture_text(fixture_name),
                             simplifyVector = FALSE)
  body[[endpoint]] <- edit(body[[endpoint]])
  edited <- list(as_json(body))
  names(edited) <- endpoint
  fixtures <- utils::modifyList(boundary_fixtures(), edited)
  m <- new_dhis2_mock(fixtures)
  httr2::local_mocked_responses(m$mock)
  import_dhis2(boundary_conn(), opts)
}

# ---------------------------------------------------------------------------

test_that("import_dhis2 completes on tracker answers that hold nothing and hands over schema-shaped empty tables", {
  # An empty instance, or a filter nothing matches: every tracker endpoint
  # answers with its empty array. The import runs through, and what the
  # caller receives is the empty of each table's own schema — zero rows,
  # every column of the compiled schema, the same set the full answers
  # produce.
  empties <- list(
    as_json(list(trackedEntities = list())),
    as_json(list(enrollments = list())),
    as_json(list(events = list())))
  names(empties) <- c("trackedEntities", "enrollments", "events")
  fixtures <- utils::modifyList(boundary_fixtures(), empties)
  m <- new_dhis2_mock(fixtures)
  httr2::local_mocked_responses(m$mock)
  ds_empty <- import_dhis2(boundary_conn(), boundary_opts())

  m2 <- new_dhis2_mock(boundary_fixtures())
  httr2::local_mocked_responses(m2$mock)
  ds_full <- import_dhis2(boundary_conn(), boundary_opts())

  for (tbl in c("patients", "enrollments", "events")) {
    expect_equal(nrow(ds_empty[[tbl]]), 0L, info = tbl)
    expect_identical(names(ds_empty[[tbl]]), names(ds_full[[tbl]]),
                     info = tbl)
  }
})

test_that("import_dhis2 links events without any tracked entity through their enrolment", {
  # An event response in which no event carries trackedEntity: the link to
  # the patient rides on the enrolment: each event pins the stay of its own
  # date, and the event's patient is that stay's patient.
  gone <- function(events) lapply(events, \(e) { e$trackedEntity <- NULL; e })
  ds <- import_edited("events", gone)

  expect_equal(nrow(ds$events), 2L)
  expect_equal(
    ds$events$patient_key,
    ds$enrollments$patient_key[
      match(ds$events$enrollment_key, ds$enrollments$enrollment_key)])
  # Each event names the stay of its own date, and the two stays name
  # different patients: nothing collapsed onto one row.
  by_date <- stats::setNames(ds$events$enrollment_key, format(ds$events$occurredAt))
  expect_equal(by_date[["2024-01-02"]],
               ds$enrollments$enrollment_key[
                 ds$enrollments$enrolledAt == as.Date("2024-01-01")])
  expect_equal(by_date[["2024-01-06"]],
               ds$enrollments$enrollment_key[
                 ds$enrollments$enrolledAt == as.Date("2024-01-05")])
  expect_false(identical(
    ds$enrollments$patient_key[1L], ds$enrollments$patient_key[2L]))
})

test_that("import_dhis2 keeps the patient link of an event that omits its tracked entity", {
  # One event of the answer without the key, its sibling untouched: the
  # link holds through the enrolment for the row that lost it too.
  gone <- function(events) {
    events[[2L]]$trackedEntity <- NULL
    events
  }
  ds <- import_edited("events", gone)

  expect_equal(nrow(ds$events), 2L)
  expect_false(anyNA(ds$events$patient_key))
  expect_false(identical(ds$events$patient_key[1L],
                         ds$events$patient_key[2L]))
  by_date <- stats::setNames(ds$events$enrollment_key, format(ds$events$occurredAt))
  expect_equal(by_date[["2024-01-02"]],
               ds$enrollments$enrollment_key[
                 ds$enrollments$enrolledAt == as.Date("2024-01-01")])
  expect_equal(by_date[["2024-01-06"]],
               ds$enrollments$enrollment_key[
                 ds$enrollments$enrolledAt == as.Date("2024-01-05")])
})

test_that("import_dhis2 keeps the patient link of an event whose tracked entity is null", {
  # The same row answering with an explicit null instead of omitting the
  # key. DHIS2 omits a null field from its answers, so this shape is one a
  # conforming server does not send; the import reads it as the absent key
  # is read, and the link again rides on the enrolment.
  null_te <- function(events) {
    events[[2L]]$trackedEntity <- NA
    events
  }
  ds <- import_edited("events", null_te)

  expect_equal(nrow(ds$events), 2L)
  expect_false(anyNA(ds$events$patient_key))
  expect_false(identical(ds$events$patient_key[1L],
                         ds$events$patient_key[2L]))
  by_date <- stats::setNames(ds$events$enrollment_key, format(ds$events$occurredAt))
  expect_equal(by_date[["2024-01-06"]],
               ds$enrollments$enrollment_key[
                 ds$enrollments$enrolledAt == as.Date("2024-01-05")])
})

test_that("import_dhis2 reads the completion dates an enrolment answer holds on only some rows", {
  # The realistic shape of an uneven field, with timestamps opted in: the
  # stay of 2024-01-01 carries completedAt, its sibling has no key at all.
  # The row that holds the date gets the parsed timestamp, the row without
  # it an absent value — the unevenness stays visible, the import does not
  # stop on it.
  uneven <- function(enrolments) {
    enrolments[[1L]]$completedAt <- "2024-01-05T12:00:00.000"
    enrolments
  }
  ds <- import_edited(
    "enrollments", uneven,
    opts = boundary_opts(include_timestamps = TRUE))

  en <- ds$enrollments
  completed <- stats::setNames(en$completedAt, format(en$enrolledAt))
  expect_equal(completed[["2024-01-01"]],
               as.POSIXct("2024-01-05 12:00:00", tz = "UTC"))
  expect_true(is.na(completed[["2024-01-05"]]))
})

test_that("import_dhis2 reads a completion date that is null on one row as the row not completed", {
  # The first row holding the date, the second answering with an explicit
  # null. A conforming DHIS2 omits the null instead of sending it; the
  # answer that does send one reads like the absent key reads: the parsed
  # date where it stands, an absent value where it does not.
  null_at <- function(enrolments) {
    enrolments[[1L]]$completedAt <- "2024-01-05T12:00:00.000"
    enrolments[[2L]]$completedAt <- NA
    enrolments
  }
  ds <- import_edited(
    "enrollments", null_at,
    opts = boundary_opts(include_timestamps = TRUE))

  en <- ds$enrollments
  completed <- stats::setNames(en$completedAt, format(en$enrolledAt))
  expect_equal(completed[["2024-01-01"]],
               as.POSIXct("2024-01-05 12:00:00", tz = "UTC"))
  expect_true(is.na(completed[["2024-01-05"]]))
})

test_that("import_dhis2 reads every missing completion date as absent when the answer holds none", {
  # completedAt absent from every row of the answer: the column stands
  # with its timestamp type and nothing but absent values, because the
  # schema keeps it while the parser never sees a date.
  ds <- import_edited(
    "enrollments", \(enrolments) enrolments,
    opts = boundary_opts(include_timestamps = TRUE))

  expect_equal(nrow(ds$enrollments), 2L)
  completed <- ds$enrollments$completedAt
  expect_s3_class(completed, "POSIXct")
  expect_true(all(is.na(completed)))
})
