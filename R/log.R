#' Configure neoipcr's log verbosity
#'
#' Sets the log threshold for neoipcr's `"neoipcr"` logger namespace from a
#' verbosity level, controlling how much of the DHIS2 query trace and import
#' progress neoipcr emits. neoipcr logs through the \pkg{logger} package; this
#' is a thin convenience over [logger::log_threshold()] using neoipcr's
#' verbosity vocabulary.
#'
#' @param verbosity One of `"quiet"`, `"normal"`, `"verbose"`, `"debug"`
#'   (mapped to logger thresholds `WARN`, `INFO`, `DEBUG`, `TRACE`). When
#'   `NULL` (the default) the level is read from the `NEOIPC_LOG_LEVEL`
#'   environment variable, falling back to `"normal"`. neoipcr's per-request
#'   query trace is emitted at `DEBUG`, so `"verbose"` or `"debug"` reveals it.
#'   The trace holds the address of every request, but no id of a patient, an
#'   enrolment, or an event: where a request names enrolments, as with a
#'   `department_filter` or a `trial_filter`, it holds their number.
#'
#' @details
#' neoipcr is silent by default: it logs only at `DEBUG`/`TRACE`, and the
#' global logger threshold defaults to `INFO`. neoipcr's `"neoipcr"` namespace
#' threshold is set from `NEOIPC_LOG_LEVEL` in two places: once at package load
#' (`.onLoad`) and whenever `neoipcr_log_config()` is called with no argument. A
#' bare [import_dhis2()] therefore honours `NEOIPC_LOG_LEVEL` only when the
#' variable was set *before* the package was loaded; to pick up a change made in
#' an already-loaded session, call `neoipcr_log_config()`. An explicit
#' `neoipcr_log_config(verbosity=)` call sets the namespace threshold; otherwise
#' the namespace inherits the global logger threshold.
#'
#' @returns The applied logger threshold, invisibly.
#' @examples
#' neoipcr_log_config("debug")  # reveal the DHIS2 query trace
#' @export
neoipcr_log_config <- function(verbosity = NULL)
{
  if (is.null(verbosity))
    verbosity <- Sys.getenv("NEOIPC_LOG_LEVEL", unset = "normal")
  threshold <- neoipcr_log_threshold(verbosity)
  logger::log_threshold(threshold, namespace = "neoipcr")
  invisible(threshold)
}

# Map a neoipcr verbosity level to a logger threshold. Unknown values fall
# back to INFO — the silent-by-default level for neoipcr's DEBUG/TRACE logging.
neoipcr_log_threshold <- function(verbosity)
{
  switch(
    tolower(verbosity),
    quiet   = logger::WARN,
    normal  = logger::INFO,
    verbose = logger::DEBUG,
    debug   = logger::TRACE,
    logger::INFO)
}

# The ids of the enrolments that the address `url` names. An import that filters
# by department or trial asks for the events of the enrolments it read, each in
# an `enrollments` parameter; no other request names a record of a patient.
.url_enrolments <- function(url)
{
  if (is.na(url))
    return(character())
  query <- httr2::url_parse(url)$query
  as.character(unlist(query[names(query) == "enrollments"], use.names = FALSE))
}

# `text` without the ids of the enrolments that the address `url` names: an
# answer that refuses a request can repeat its address.
.without_url_enrolments <- function(text, url)
{
  for (id in .url_enrolments(url))
    text <- gsub(id, "[...]", text, fixed = TRUE)
  text
}

# Log a single DHIS2 request as URL + HTTP status + counts ONLY.
#
# Data-protection boundary (GDPR): DHIS2 responses carry surveillance data, so
# this helper must never log a response body. It records only the request URL
# (no credentials — auth travels in a redacted header or a cookie, never the
# URL), with the number of the enrolments it names in place of their ids, the
# HTTP status, and an optional row count of the parsed result.
#
# `x` is either an httr2 response or an httr2 error object: the
# parallel-perform sites that use `on_error = "continue"` pass one carrying
# the failed `$resp`, and a sequential caller that catches `httr2_error` may
# pass one without any response (a connection failure), in which case the URL
# and status log as `NA`. All are accepted so a failed request is still
# traced.
log_dhis2_request <- function(x, endpoint, n_rows = NULL)
{
  resp <- if (rlang::is_error(x)) x$resp else x
  url <- tryCatch(httr2::resp_url(resp), error = function(e) NA_character_)
  status <- tryCatch(httr2::resp_status(resp), error = function(e) NA_integer_)
  n_enrolments <- length(.url_enrolments(url))
  if (n_enrolments > 0L)
    url <- httr2::url_modify_query(url, enrollments = NULL)
  enrolments <- if (n_enrolments > 0L) paste0(" enrolments=", n_enrolments) else ""
  rows <- if (is.null(n_rows)) "" else paste0(" rows=", n_rows)
  logger::log_debug(
    "DHIS2 {endpoint}: status={status} {url}{enrolments}{rows}",
    endpoint = endpoint, status = status, url = url, enrolments = enrolments,
    rows = rows, namespace = "neoipcr")
}

# Package load hook: configure neoipcr's logger namespace. Per logger's package
# guidance the package sets only its formatter (so its glue-style messages
# interpolate regardless of the application's global formatter) and leaves the
# appender/layout to the application. It sets its own namespace threshold only
# when the pipeline's NEOIPC_LOG_LEVEL is present, so that env var governs
# neoipcr automatically (even a bare import_dhis2() honours a level set before
# the package is loaded); when it is absent the namespace inherits the global
# threshold (INFO) — silent by default. import_dhis2() never re-reads the env
# var, so a change made in an already-loaded session needs neoipcr_log_config().
.onLoad <- function(libname, pkgname)
{
  logger::log_formatter(logger::formatter_glue, namespace = "neoipcr")
  env_level <- Sys.getenv("NEOIPC_LOG_LEVEL", unset = "")
  if (nzchar(env_level))
    logger::log_threshold(
      neoipcr_log_threshold(env_level), namespace = "neoipcr")
}
