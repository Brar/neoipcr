# Shared capture of neoipcr's logged warnings. The package logs its diagnostics
# through the logger package (see R/log.R), so a logged warning is a log record,
# not an R condition: it cannot be caught with expect_warning(). Nor can a sink
# take it under a testthat reporter: testthat intercepts the message stream with
# condition handlers above any sink a test installs, so the capture replaces the
# `"neoipcr"` namespace's appender with one that collects the records instead of
# writing them, and pins the layout to layout_simple so the parsed shape is the
# same locally as on GitHub Actions (where refs/logger/R/zzz.R would otherwise
# pick logger's GitHub Actions layout at load). A WARN-or-above line a test does
# not expect fails that test; a line below WARN is ignored, as the Action log
# must read like an actionable warning to be worth its annotation. What no
# capture covers keeps printing as before.

# Read the neoipcr-namespace logger setting `name`, ready to hand back to its
# setter. logger's getters answer a generator's unevaluated call for the layouts
# and appenders configured as generators (logger:::log_config_setter), which no
# setter takes; evaluate one as logger would.
logger_setting <- function(name, namespace) {
  getter <- switch(name,
    threshold = logger::log_threshold,
    layout = logger::log_layout,
    appender = logger::log_appender)
  old <- getter(NULL, namespace = namespace)
  if (is.language(old))
    old <- eval(old, envir = asNamespace("logger"))
  old
}

# Hand the logger setting `name` back to its setter. An unset slot reads as
# NULL, which is the getter's call for a value, not a value to set; skip it so
# the slot keeps inheriting what it inherited before the capture.
restore_logger_setting <- function(name, namespace, old) {
  if (is.null(old))
    return(invisible())
  setter <- switch(name,
    threshold = logger::log_threshold,
    layout = logger::log_layout,
    appender = logger::log_appender)
  setter(old, namespace = namespace)
  invisible()
}

# Read the pinned layout_simple's line into its level and message:
# "<LEVEL> [<timestamp>] <message>".
.log_line_level_message <- function(line) {
  m <- regexec("^(TRACE|DEBUG|INFO|SUCCESS|WARN|ERROR|FATAL) \\[[^]]*\\] (.*)$",
               line)
  g <- regmatches(line, m)
  if (length(g[[1]]) == 3L)
    return(data.frame(level = g[[1]][2], message = g[[1]][3],
                      stringsAsFactors = FALSE))
  data.frame(level = NA_character_, message = line, stringsAsFactors = FALSE)
}

# Run `expr` with the `"neoipcr"` namespace's WARN-or-above log records captured,
# expecting the messages named in `expected`. An entry of `expected` is a regular
# expression matched against the whole message (`perl = TRUE`) and accounts for
# one logged line, so a test that runs the same skip twice names it twice. Where
# the expectation follows from what `expr` computes, `expected` may be a function
# of the computed value, called with it once `expr` has run. Returns a list of
# `value` (what `expr` computed), `messages` (the captured WARN-or-above
# messages, in order), and `levels`. Every captured line must be taken by one
# entry of `expected`, and every entry must take a line: a line no entry takes,
# or an entry no line takes, fails here, in the test that ran the call. Lines
# below WARN are ignored, and `expected` names none of them. The threshold,
# layout, and appender are as they were before, whatever the expression did.
# Where the expression re-sets the `"neoipcr"` appender itself, lines logged
# after that escape the capture; such a leak fails loudly only where `expected`
# named the line.
capture_neoipcr_log_warns <- function(expr, expected = character()) {
  old_threshold <- logger_setting("threshold", "neoipcr")
  old_layout <- logger_setting("layout", "neoipcr")
  old_appender <- logger_setting("appender", "neoipcr")
  withr::defer(restore_logger_setting("appender", "neoipcr", old_appender))
  withr::defer(restore_logger_setting("layout", "neoipcr", old_layout))
  withr::defer(restore_logger_setting("threshold", "neoipcr", old_threshold))
  collected <- new.env(parent = emptyenv())
  collected$lines <- character()
  logger::log_threshold(logger::WARN, namespace = "neoipcr")
  logger::log_layout(logger::layout_simple, namespace = "neoipcr")
  logger::log_appender(
    function(lines) collected$lines <- c(collected$lines, lines),
    namespace = "neoipcr")

  value <- force(expr)
  if (is.function(expected))
    expected <- expected(value)

  lines <- collected$lines
  parsed <- do.call(rbind, c(
    list(data.frame(level = character(), message = character())),
    lapply(lines, .log_line_level_message)))
  levels <- parsed$level
  warned <- parsed$message[parsed$level %in% c("WARN", "ERROR", "FATAL")]
  # Pair the expectations with the lines greedily, each entry taking one line:
  # a line no entry takes is unexpected, an entry no line takes is missing.
  # The entries' order matters only where two of them could take the same line.
  left <- warned
  met <- logical(length(expected))
  for (i in seq_along(expected)) {
    hit <- which(vapply(left, function(m) grepl(expected[i], m, perl = TRUE),
                        logical(1)))
    if (length(hit) > 0L) {
      left <- left[-hit[1L]]
      met[i] <- TRUE
    }
  }
  expect_equal(left, character(),
               label = "logged warnings the test did not expect",
               expected.label = "no unexpected logged warning")
  expect_equal(expected[!met], character(),
               label = "logged warnings the test expected but did not see",
               expected.label = "every expected logged warning")
  list(value = value, messages = warned, levels = parsed$level)
}

# The log line `.rule_skipped()` answers with for rule `rule_id`, as a pattern
# for `capture_neoipcr_log_warns()` that takes its line whatever the reason text
# is; tests that run the whole rule set on a fixture narrow in one column use
# this with the skipped ids `validate()` reports in `attr(valid, "rules_skipped")`.
rule_skip_pattern <- function(rule_id) {
  sprintf("^Validation rule %d skipped: dataset lacks .*\\.$", as.integer(rule_id))
}

# The log line `.rule_skipped()` answers with for rule `rule_id` lacking `what`,
# naming the reason once so a family of tests can hand it to
# `capture_neoipcr_log_warns()` everywhere at once.
rule_skip_message <- function(rule_id, what) {
  sprintf("Validation rule %d skipped: dataset lacks %s.", rule_id, what)
}

# The expected argument for a `validate()` call: one `rule_skip_pattern()` per
# rule `validate()` itself reports skipped in `attr(valid, "rules_skipped")`. A
# skip the result reports without a line, or a line without a reported skip,
# then fails the capturing test; what rules a fixture should skip stays the
# test's own assertion on the attribute.
rule_skips_of <- function(valid) {
  vapply(attr(valid, "rules_skipped") %||% integer(), rule_skip_pattern,
         character(1))
}

# The log line the reference calculation emits for a dataset whose metadata
# carry no countries, as a pattern for `capture_neoipcr_log_warns()`. A test
# that runs the reference build on a fixture deliberately built without
# country metadata hands this in so the line stands as asserted behaviour.
country_metadata_warn_pattern <- function() {
  paste0("^Data is missing country metadata; the resulting dataset cannot ",
         "be used to create reference reports\\.$")
}
