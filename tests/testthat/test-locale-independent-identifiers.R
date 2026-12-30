# Tests for identifier folding under letter-case settings: the fold helpers of
# R/types-check.R (`.fold_identifier_lower()`, `.fold_identifier_upper()`) and
# their call sites in the import, the calculations, the exception list, and the
# query trace.
#
# Under a Turkish setting (`LC_CTYPE` `tr_TR.UTF-8`) R's `tolower()` maps "I"
# to the dotless "ı" and `toupper()` maps "i" to "İ", so every match, filter,
# and join that folds a DHIS2 code or identifier through those functions fails
# there without a word. These tests drive the package under that setting and
# guard `R/` against new such calls.
#
# Where the setting cannot be created — Windows, or a machine without the
# locale — the tests skip with a reason. A job that provides the setting
# declares it required through the environment variable
# NEOIPC_TURKISH_REQUIRED, and there a missing locale is a failure, never a
# pass by skipping. The file is listed first under Config/testthat/start-first
# in DESCRIPTION, which gives its session a worker of its own before the
# parallel pool: the tests here change the letter-case rules of their session.

# Whether this machine can run under tr_TR.UTF-8 in the sense that matters:
# R takes the setting AND its case rules follow it. Windows answers the probe
# `Sys.setlocale` with the name yet keeps the ASCII case rules, so the fold
# itself is what decides; observed on R 4.6.2, where `tolower("I")` stays "i".
can_run_turkish <- function() {
  before <- Sys.getlocale("LC_CTYPE")
  set <- Sys.setlocale("LC_CTYPE", "tr_TR.UTF-8")
  folds <- identical(tolower("I"), "\u0131")
  Sys.setlocale("LC_CTYPE", before)
  nzchar(set) && folds
}

expect_turkish_available <- function() {
  if (can_run_turkish())
    return(invisible(TRUE))
  if (Sys.getenv("NEOIPC_TURKISH_REQUIRED") == "true")
    rlang::abort(c(
      paste("The setting tr_TR.UTF-8 is required by NEOIPC_TURKISH_REQUIRED,",
            "but it is not settable here, or settable without its case rules."),
      i = paste("The job running these tests must generate the locale with",
                "`locale-gen`: tests under a setting that does not fold would",
                "prove nothing.")),
      .internal = TRUE)
  skip("the setting tr_TR.UTF-8 does not carry its case rules on this machine")
}

turkish <- list(LC_CTYPE = "tr_TR.UTF-8")
# The baselines are set explicitly, not inherited: the CI job starts the
# session under the Turkish setting itself, and a baseline that merely skipped
# the withr block would compare Turkish against Turkish.
plain <- list(LC_CTYPE = "C")

# The fold functions answer the ASCII letters under both settings. As their
# premise, the base functions break under the Turkish one.
test_that("the fold functions answer the ASCII letters under any setting", {
  expect_equal(neoipcr:::.fold_identifier_lower("I"), "i")
  expect_equal(neoipcr:::.fold_identifier_upper("i"), "I")
  expect_equal(
    neoipcr:::.fold_identifier_lower("NEOIPC_PATIENT_ID"),
    "neoipc_patient_id")
  expect_equal(
    neoipcr:::.fold_identifier_upper("neoipc_patient_id"),
    "NEOIPC_PATIENT_ID")

  expect_turkish_available()
  withr::with_locale(turkish, {
    expect_equal(neoipcr:::.fold_identifier_lower("I"), "i")
    expect_equal(neoipcr:::.fold_identifier_upper("i"), "I")
    expect_equal(
      neoipcr:::.fold_identifier_lower("NEOIPC_PATIENT_ID"),
      "neoipc_patient_id")
    # The premise of the whole file, asserted where it can fail: under this
    # setting the base functions are what breaks.
    expect_equal(tolower("I"), "\u0131")
    expect_equal(toupper("i"), "\u0130")
  })
})

# A mocked import of the tier network — a patient's attributes and one event of
# each form — under the Turkish setting. Folded with the base functions, the
# tracked-entity filter `normalized_code %in% allowed_codes` removes every
# attribute without a word, and the form items stop matching their folded stems.
test_that("the import reads attributes and form items under the Turkish setting", {
  expect_turkish_available()
  fixtures <- tier_fixtures()
  opts <- tier_opts("full")
  ds_c <- withr::with_locale(plain, import_tier(opts, fixtures))

  withr::with_locale(turkish, {
    ds <- import_tier(opts, fixtures)

    expect_identical(names(ds$patients), names(ds_c$patients))
    expect_gt(nrow(ds$patients), 0L)
    # The patient's attributes arrive: the identifier and the two the
    # eligibility reads are folded by the extraction that must not follow the
    # setting.
    expect_false(all(is.na(ds$patients$patient_id)))
    expect_true(all(grepl("^PAT_", stats::na.omit(ds$patients$patient_id))))
    expect_false(all(is.na(ds$patients$birth_weight)))

    # One event of each form arrived, and its data kept the items the folded
    # codes name: the admission form's type, and a sepsis form's slot.
    expect_setequal(unique(ds$events$event_type_key),
                    c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"))
    expect_gt(nrow(ds$admissionData), 0L)
    expect_false(all(is.na(ds$admissionData$type)))
    expect_identical(dim(ds$admissionData), dim(ds_c$admissionData))
    expect_gt(nrow(ds$infectiousAgentFindings), 0L)
    expect_false(all(is.na(ds$infectiousAgentFindings$pathogen_key)))
    expect_identical(dim(ds$infectiousAgentFindings),
                     dim(ds_c$infectiousAgentFindings))
  })
})

# The infectious-agent detection-rate table counts its slots through the
# pattern `sprintf("^NEOIPC_%s_...", .fold_identifier_upper(type))` in
# `calc-rates.R`. Folded with the base `toupper()`, the pattern carries "İ",
# matches nothing, the counts answer `Inf`, and the Total row's upper limit
# moves with them.
test_that("the detection-rate slot counts stand under the Turkish setting", {
  expect_turkish_available()
  opts <- tier_opts("full")
  ds_c <- withr::with_locale(plain, import_tier(opts))
  tbl_c <- withr::with_locale(plain, get_infectious_agent_detection_rate_per_agent_table(
    ds_c, include_quartiles = FALSE, use_cache = FALSE))
  total_c <- tbl_c[tbl_c$level == 0L, ]
  slots_c <- withr::with_locale(plain, neoipcr:::.infectious_agent_slot_counts(ds_c))
  # The premise: the C setting's slot counts are finite and its Total row
  # carries a number as upper limit, so an `Inf` or an `NA` under the setting
  # below can only come from the fold and cannot pass as equal.
  expect_false(any(is.infinite(slots_c)))
  expect_false(is.na(total_c$ci_upper))

  withr::with_locale(turkish, {
    ds_tr <- import_tier(opts)
    expect_equal(neoipcr:::.infectious_agent_slot_counts(ds_tr), slots_c)
    tbl_tr <- get_infectious_agent_detection_rate_per_agent_table(
      ds_tr, include_quartiles = FALSE, use_cache = FALSE)
    total_tr <- tbl_tr[tbl_tr$level == 0L, ]
    expect_equal(total_tr$ci_upper, total_c$ci_upper)
  })
})

# An exception list naming event types in capitals, read under the Turkish
# setting. Folded with the base `tolower()`, "BSI" leaves the vocabulary and
# the reader refuses the list over its event types.
test_that("the exception list reads its event types under the Turkish setting", {
  expect_turkish_available()
  rows <- tibble::tibble(
    RULE_ID           = c("3", "12"),
    DEPARTMENT_CODE   = c("DEPT_1", "DEPT_1"),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_1"),
    ENROLMENT_DATE    = c("2024-01-01", "2024-01-01"),
    EVENT_TYPE        = c("", "BSI"),
    EVENT_DATE        = c("", "2024-01-06"))
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(rows, path, na = "")
  # The premise on this very list: it reads in the C locale.
  expect_equal(suppressWarnings(withr::with_locale(
    plain, neoipcr::read_validation_exceptions(path)))$EVENT_TYPE[2], "BSI")

  withr::with_locale(turkish, {
    expect_no_error(neoipcr::read_validation_exceptions(path))
    # A type outside the vocabulary is still refused under the setting: the
    # repair folds, it does not widen what the reader accepts.
    bad <- withr::local_tempfile(fileext = ".csv")
    readr::write_csv(rows |> dplyr::mutate(EVENT_TYPE = c("", "NOSUCHTYPE")),
                     bad, na = "")
    expect_error(
      neoipcr::read_validation_exceptions(bad),
      class = "neoipcr_invalid_exception_list")
  })
})

# `token_refusal()` learns why the server refuses a token from the
# `ApiToken` challenge in the `WWW-Authenticate` header of the 401 answer,
# which it reads through a fold. Under the Turkish setting the mixed-case
# "ApiToken" folds to "apitoken" either way, so the recognition stands here
# by that property; an all-upper-case "API" does fold to "apı", which is what
# the fold helper guards. The test holds the invariant.
test_that("the ApiToken challenge is recognized under the Turkish setting", {
  expect_turkish_available()
  refusal_response <- function(req) {
    httr2::response(
      status_code = 401L,
      url = "https://dhis2.example.org/api/me?fields=id",
      headers = list("WWW-Authenticate" = "ApiToken realm=\"Dhis2\""),
      body = charToRaw(""))
  }
  ask <- function() {
    httr2::with_mocked_responses(
      refusal_response,
      neoipcr:::token_refusal("https://dhis2.example.org/api", "d2pat_alpha"))
  }
  # The premise on this mock: the C setting reads the refusal.
  verdict_c <- withr::with_locale(plain, ask())
  expect_true(is.list(verdict_c))

  withr::with_locale(turkish, {
    expect_identical(ask(), verdict_c)
  })
})

# The neoipcr-namespace log lines `expr` emits, with its threshold lowered to
# TRACE for the duration and restored after. test-log.R defines its own copy;
# each test file runs in a session of its own, so a definition there is not
# visible here.
with_trace_lines <- function(expr) {
  prev_threshold <- logger::log_threshold(namespace = "neoipcr")
  on.exit(
    logger::log_threshold(prev_threshold, namespace = "neoipcr"),
    add = TRUE)
  logger::log_threshold(logger::TRACE, namespace = "neoipcr")
  utils::capture.output(invisible(force(expr)), type = "message")
}

# The DHIS2 query trace keeps the enrolment ids out of what it logs, by a
# pattern with `ignore.case = TRUE` and by the ids removed with fixed
# matching. The letters of that pattern carry no "i", so no setting's case
# rules change the scrub; the test holds the invariant that the trace keeps
# its behaviour under the Turkish setting.
test_that("the query trace keeps enrolment ids out under the Turkish setting", {
  expect_turkish_available()
  withr::with_locale(turkish, {
    url <- paste0("https://dhis2.example.org/api/tracker/events?",
                  "enrollments=ENR_S01&ENROLLMENTS%3DTE_7")
    scrubbed <- neoipcr:::.without_url_enrolments(url, url)
    expect_no_match(scrubbed, "ENR_S01", fixed = TRUE)
    expect_no_match(scrubbed, "TE_7", fixed = TRUE)

    m <- new_dhis2_mock(tier_fixtures())
    lines <- with_trace_lines(
      httr2::with_mocked_responses(
        m$mock, import_dhis2(
          dhis2_connection_options(
            session_id = "test", hostname = "dhis2.example.org"),
          tier_opts("full", department_filter = "DEPT_02"))))
    expect_true(any(grepl("enrollments=ENR_", m$urls(), fixed = TRUE)))
    expect_no_match(lines, "\\b(ENR|TE|EVT|PAT)_")
  })
})

# The guard reads the sources only where they actually stand: the coverage run
# executes the tests from inside the installed package, whose folder named R
# holds the lazy-load database and no .R file, and a loop over it checks
# nothing. A folder counts as the sources where it holds at least one .R file,
# which the installed database folder never does and the sources always do.
.locate_r_sources <- function(from) {
  for (up in list("..", file.path("..", ".."), file.path("..", "..", ".."))) {
    cand <- normalizePath(file.path(from, up, "R"), mustWork = FALSE)
    if (length(list.files(cand, pattern = "[.]R$")) > 0L) return(cand)
  }
  NULL
}

test_that("the guard accepts as sources only a folder that holds .R files", {
  root <- withr::local_tempdir()
  installed <- file.path(root, "installed", "testthat")
  dir.create(installed, recursive = TRUE)
  db <- file.path(root, "installed", "R")
  dir.create(db)
  for (name in c("neoipcr", "neoipcr.rdb", "neoipcr.rdx", "sysdata.rdb", "sysdata.rdx"))
    writeLines("lazy-load database", file.path(db, name))
  expect_null(.locate_r_sources(installed))
  source <- file.path(root, "source", "testthat")
  dir.create(source, recursive = TRUE)
  dir.create(file.path(root, "source", "R"))
  file.create(file.path(file.path(root, "source", "R"), "other.R"))
  expect_equal(.locate_r_sources(source),
               normalizePath(file.path(root, "source", "R"), mustWork = FALSE))
})

# The guard: R/ calls none of the base functions whose case rules follow the
# session's setting, and carries the pattern option `ignore.case = TRUE` on no
# line but the one reviewed. It reads the sources through R's own parser, never
# a regex over their text. The fold helpers build their tables with `chartr()`,
# so no place in R/ has a reason to call these four.
# `stringr::str_to_lower()` and `str_to_upper()` are deliberately absent from
# the list: their `locale` argument decides the case rules and defaults to
# "en", not the session's setting.
test_that("R/ calls no locale-dependent case operation outside the fold helpers", {
  r_dir <- .locate_r_sources(normalizePath(getwd()))
  if (is.null(r_dir))
    skip("no folder of .R sources stands beside the test directory")

  # The enrolment-id sweep in R/log.R is the single reviewed exception to the
  # option rule: its pattern holds no letter i, so no setting's case rules can
  # unmatch it, and the Turkish-setting test above drives it.
  reviewed_option <- "log.R"

  flagged <- character()
  reviewed <- character()
  for (file in sort(list.files(r_dir, pattern = "[.]R$", full.names = TRUE))) {
    name <- basename(file)
    exprs <- parse(file, keep.source = TRUE)
    pd <- utils::getParseData(exprs)
    if (nrow(pd) == 0L) next

    # The base functions called bare or through a namespace: R's parser marks
    # the symbol of a call, in both shapes, SYMBOL_FUNCTION_CALL, and marks
    # nothing that is not called that way.
    called <- pd[pd$token == "SYMBOL_FUNCTION_CALL" &
                   pd$text %in% c("tolower", "toupper", "casefold", "toTitleCase"), ]
    for (i in seq_len(nrow(called)))
      flagged <- c(flagged, sprintf("%s:%d: %s()", name,
                                    called$line1[i], called$text[i]))

    # The option `ignore.case = TRUE` written as a literal argument: under the
    # SYMBOL_SUB `ignore.case` stand an EQ_SUB `'='` and then the expression
    # holding the NUM_CONST `TRUE`. `ignore.case = FALSE` passes, and a
    # computed value is not the literal the rule names.
    sub <- pd[pd$token == "SYMBOL_SUB" & pd$text == "ignore.case", ]
    for (i in seq_len(nrow(sub))) {
      kids <- pd[pd$parent == sub$parent[i], ]
      at <- which(kids$id == sub$id[i])
      if (length(at) != 1L || at + 2L > nrow(kids)) next
      if (kids$token[at + 1L] != "EQ_SUB" || kids$token[at + 2L] != "expr")
        next
      is_true <- any(pd$parent == kids$id[at + 2L] &
                       pd$token == "NUM_CONST" & pd$text == "TRUE")
      if (!is_true)
        next
      hit <- sprintf("%s:%d: ignore.case = TRUE", name, sub$line1[i])
      if (name == reviewed_option)
        reviewed <- c(reviewed, hit)
      else
        flagged <- c(flagged, hit)
    }
  }

  # The reviewed exception must actually be there, exactly once, as the parser
  # reads it: if the line changes its spelling or goes, the exception must not
  # linger as a silent licence, and a second site must not join it unnoticed.
  expect_length(reviewed, 1L)

  expect_equal(flagged, character(),
               info = paste(flagged, collapse = "\n"))
})
