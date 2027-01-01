# Tests for the shared log-capture helper (helper-capture-logs.R). The helper is
# the piece that turns neoipcr's logged warnings into expectations: a WARN line a
# test does not expect fails that test, and a line below WARN is ignored. These
# tests exercise the helper itself by logging through the same neoipcr-namespace
# logger the package logs with.

# Whether `expr` fails testthat expectations, however many of its own
# expectations pass along the way. testthat's expect_failure() insists on exactly
# one expectation in `expr`, which a call of the capture helper is not;
# capture_success_failure() counts both kinds without letting either reach the
# reporter. It is a testthat internal, present in testthat 3.3.2, the version
# these tests were run against.
logs_a_failure <- function(expr) {
  testthat:::capture_success_failure(force(expr))$n_failure > 0L
}

test_that("the capture returns the value and the WARN lines of the expression", {
  captured <- capture_neoipcr_log_warns({
    logger::log_warn("helper probe one", namespace = "neoipcr")
    logger::log_warn("helper probe two", namespace = "neoipcr")
    logger::log_warn("helper probe one", namespace = "neoipcr")
    42L
  }, expected = c("helper probe one", "helper probe two", "helper probe one"))
  expect_identical(captured$value, 42L)
  expect_identical(captured$messages,
                   c("helper probe one", "helper probe two", "helper probe one"))
})

test_that("an unexpected WARN line fails the capturing test", {
  expect_true(logs_a_failure(capture_neoipcr_log_warns(
    logger::log_warn("helper surprise", namespace = "neoipcr"),
    expected = character())))
})

test_that("an expected WARN line quiets the capturing test", {
  expect_false(logs_a_failure(capture_neoipcr_log_warns(
    logger::log_warn("helper expected", namespace = "neoipcr"),
    expected = "helper expected")))
})

test_that("an expected WARN line that never appears fails the capturing test", {
  expect_true(logs_a_failure(capture_neoipcr_log_warns(
    1L,
    expected = "helper never logged")))
})

test_that("a line below WARN is ignored", {
  expect_false(logs_a_failure(capture_neoipcr_log_warns(
    logger::log_info("helper below the floor", namespace = "neoipcr"),
    expected = character())))
})

test_that("an ERROR line is captured and must be expected too", {
  expect_true(logs_a_failure(capture_neoipcr_log_warns(
    logger::log_error("helper error line", namespace = "neoipcr"),
    expected = character())))
  expect_false(logs_a_failure(capture_neoipcr_log_warns(
    logger::log_error("helper expected error", namespace = "neoipcr"),
    expected = "helper expected error")))
})

test_that("each entry of expected takes one line, so repeated skips are named twice", {
  skip_line <- rule_skip_message(18L, "the preoperative antibiotics column")
  expect_false(logs_a_failure(capture_neoipcr_log_warns(
    {
      logger::log_warn(skip_line, namespace = "neoipcr")
      logger::log_warn(skip_line, namespace = "neoipcr")
    },
    expected = rep(skip_line, 2L))))
  expect_true(logs_a_failure(capture_neoipcr_log_warns(
    {
      logger::log_warn(skip_line, namespace = "neoipcr")
      logger::log_warn(skip_line, namespace = "neoipcr")
    },
    expected = skip_line)))
})

test_that("rule_skip_pattern takes a skip line whatever its reason text is", {
  expect_false(logs_a_failure(capture_neoipcr_log_warns(
    {
      logger::log_warn(rule_skip_message(18L, "the antibiotics column"),
                       namespace = "neoipcr")
      logger::log_warn(rule_skip_message(21L, "the procedure date column"),
                       namespace = "neoipcr")
    },
    expected = c(rule_skip_pattern(18L), rule_skip_pattern(21L)))))
  expect_true(logs_a_failure(capture_neoipcr_log_warns(
    logger::log_warn(rule_skip_message(22L, "a column nobody expected"),
                     namespace = "neoipcr"),
    expected = c(rule_skip_pattern(18L), rule_skip_pattern(21L)))))
})

test_that("expected may be a function of the value the expression computed", {
  expect_false(logs_a_failure(capture_neoipcr_log_warns(
    {
      logger::log_warn("helper derived line", namespace = "neoipcr")
      "helper derived line"
    },
    expected = function(value) value)))
  expect_true(logs_a_failure(capture_neoipcr_log_warns(
    {
      logger::log_warn("helper derived line", namespace = "neoipcr")
      "helper logged something else"
    },
    expected = function(value) value)))
})

test_that("rule_skips_of names one pattern per skipped rule the result reports", {
  result <- structure(list(), rules_skipped = c(18L, 21L))
  expect_identical(rule_skips_of(result),
                   c(rule_skip_pattern(18L), rule_skip_pattern(21L)))
  expect_identical(rule_skips_of(structure(list())), character())
})

test_that("the helper restores the threshold, layout, and appender it set", {
  old_threshold <- logger_setting("threshold", "neoipcr")
  old_layout <- logger_setting("layout", "neoipcr")
  old_appender <- logger_setting("appender", "neoipcr")
  withr::defer(restore_logger_setting("appender", "neoipcr", old_appender))
  withr::defer(restore_logger_setting("layout", "neoipcr", old_layout))
  withr::defer(restore_logger_setting("threshold", "neoipcr", old_threshold))

  invisible(capture_neoipcr_log_warns(
    logger::log_warn("helper restore probe", namespace = "neoipcr"),
    expected = "helper restore probe"))

  expect_identical(logger_setting("threshold", "neoipcr"), old_threshold)
  expect_identical(logger_setting("layout", "neoipcr"), old_layout)
  expect_identical(logger_setting("appender", "neoipcr"), old_appender)
})

test_that("an error thrown inside the capture propagates and the settings come back", {
  old_threshold <- logger_setting("threshold", "neoipcr")
  old_layout <- logger_setting("layout", "neoipcr")
  old_appender <- logger_setting("appender", "neoipcr")
  withr::defer(restore_logger_setting("appender", "neoipcr", old_appender))
  withr::defer(restore_logger_setting("layout", "neoipcr", old_layout))
  withr::defer(restore_logger_setting("threshold", "neoipcr", old_threshold))

  expect_error(capture_neoipcr_log_warns(stop("helper throws"),
                                         expected = character()),
               "helper throws")
  expect_identical(logger_setting("threshold", "neoipcr"), old_threshold)
  expect_identical(logger_setting("layout", "neoipcr"), old_layout)
  expect_identical(logger_setting("appender", "neoipcr"), old_appender)
})

test_that("the parser reads the pinned layout's line and passes others through", {
  parsed <- .log_line_level_message("WARN [2026-12-29 21:31:09] helper simple")
  expect_identical(parsed$level, "WARN")
  expect_identical(parsed$message, "helper simple")
  parsed <- .log_line_level_message("::warning title=WARN::helper gha")
  expect_identical(parsed$level, NA_character_)
  parsed <- .log_line_level_message("no record here")
  expect_identical(parsed$level, NA_character_)
})

test_that("rule_skip_message names a skipped rule the way the log does", {
  captured <- capture_neoipcr_log_warns(
    logger::log_warn(rule_skip_message(18L, "the probe column"), namespace = "neoipcr"),
    expected = rule_skip_message(18L, "the probe column"))
  expect_length(captured$messages, 1L)
})
