# A birth-weight class or gestational-age range report runs the reference
# calculation over a whole-range import narrowed to the bounds an `edition`
# names, on a fresh cache (API-DESIGN.md §13.11.2). The functions here validate
# an edition, assert the import can carry the narrowing, and narrow to the bounds.

# The four range bounds `edition` may name.
.edition_range_columns <- c("birth_weight_from", "birth_weight_to",
                            "gestational_age_from", "gestational_age_to")

# Normalize `edition` to a list of integer bounds, or `NULL`. `edition` is `NULL`
# (the overall report) or a named list of the four range options, each a single
# whole number: an integer, a whole double, or a numeric string. A bound is zero
# or above and a `from` never stands above its `to`; equal bounds stand, bounding
# one gram of birth weight or one completed week of gestational age. Anything
# else aborts, so a caller cannot reach a half-written or empty range by mistake.
.edition_to_bounds <- function(edition) {
  if (is.null(edition))
    return(NULL)
  if (!is.list(edition) || !length(edition))
    rlang::abort(
      gettextf("The edition must be NULL or a named list of the range options %s.",
               .edition_columns_phrase()),
      class = "neoipcr_invalid_edition")
  nms <- names(edition)
  if (is.null(nms) || !all(nms %in% .edition_range_columns) ||
      anyNA(nms) || any(nms == "") || anyDuplicated(nms))
    rlang::abort(
      gettextf("An edition bound must be named by one of the range options %s, once each.",
               .edition_columns_phrase()),
      class = "neoipcr_invalid_edition")
  bounds <- list()
  for (column in nms) {
    bounds[[column]] <- .edition_bound_value(edition[[column]], column)
  }
  # A `from` above its `to` bounds no patient yet reads like a real range, so it
  # is refused; equal bounds stand, one gram or one completed week wide.
  for (pair in list(c("birth_weight_from", "birth_weight_to"),
                    c("gestational_age_from", "gestational_age_to"))) {
    if (!is.null(bounds[[pair[1]]]) && !is.null(bounds[[pair[2]]]) &&
        bounds[[pair[1]]] > bounds[[pair[2]]])
      rlang::abort(
        gettextf("The edition bound `%s` must not be above `%s`.", pair[1], pair[2]),
        class = "neoipcr_invalid_edition")
  }
  bounds
}

# One whole-number bound, zero or above. A fraction or a non-number is refused,
# and so is a whole double beyond the integer range, whose `as.integer()` is `NA`.
# A negative bound is refused: no birth weight or completed week is negative,
# and one would silently select nobody while reading like a real bound.
.edition_bound_value <- function(value, column) {
  parsed <- if (is.character(value) && length(value) == 1L) {
    suppressWarnings(as.numeric(value))
  } else if (is.numeric(value) && length(value) == 1L) {
    value
  } else {
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number.", column),
      class = "neoipcr_invalid_edition")
  }
  whole <- if (is.na(parsed) || !is.finite(parsed) || parsed != floor(parsed)) {
    NA_integer_
  } else {
    suppressWarnings(as.integer(parsed))
  }
  if (is.na(whole))
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number.", column),
      class = "neoipcr_invalid_edition")
  if (whole < 0L)
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number, not negative.", column),
      class = "neoipcr_invalid_edition")
  whole
}

.edition_columns_phrase <- function() {
  paste0("`", paste(.edition_range_columns, collapse = "`, `"), "`")
}

# A non-NULL edition runs the engine over a whole-range import and narrows
# inside, so an import that already carries a birth-weight or gestational-age
# bound would narrow twice; it is refused with the reason named.
.assert_whole_range_import <- function(x, fn_name = "calculate_reference_data") {
  opts <- x$metadata$dataset_options
  bound <- .edition_range_columns[
    vapply(.edition_range_columns, function(column) !is.null(opts[[column]]), logical(1))]
  if (length(bound))
    rlang::abort(
      c(gettextf("%s cannot run a class or range report over an import already bound by %s.",
                  paste0("`", fn_name, "()`"),
                  paste0("`", paste(bound, collapse = "`, `"), "`")),
        "i" = gettext("Pass a whole-range import; the engine narrows to each part of the division.")),
      class = "neoipcr_invalid_edition")
  invisible(TRUE)
}

# Narrowing a whole-range import to a part runs `filter_patients()`, which reads
# `birth_weight` (the class bound and the eligibility test) and `total_gestation_days`
# (the range bound and the same eligibility test; the text `gest_age` only completes
# it where it stands beside it, R/filter.R:192-228). When the eligibility filter runs
# — every import that did not set `include_ineligible_patients`, which is the default
# — it reads both columns whatever part the edition names, so both are needed even for
# a birth-weight class. Only when that filter is skipped is each part read by its own
# bound alone. The columns arrive with the patient tier the import selected — the full
# tier with the attribute named in `patient_columns` — so an import that left one out
# has nothing to narrow on. It is refused here, naming the column and the option and
# attribute that bring it, rather than crashing unclassed on the missing column inside
# the narrowing. The patient table decides, not the attached options, which a dataset
# persisted by an earlier build can misdescribe.
.assert_edition_import_columns <- function(x, bounds,
                                           fn_name = "calculate_reference_data") {
  need <- character()
  eligibility <- !isTRUE(x$metadata$dataset_options$include_ineligible_patients)
  if (eligibility ||
      any(c("birth_weight_from", "birth_weight_to") %in% names(bounds)))
    need <- c(need, "birth_weight")
  if (eligibility ||
      any(c("gestational_age_from", "gestational_age_to") %in% names(bounds)))
    need <- c(need, "total_gestation_days")
  missing <- need[!need %in% names(x$patients)]
  if (length(missing)) {
    # Each column arrives through one patient attribute: `birth_weight` through
    # `birth_weight`, `total_gestation_days` through `gestational_age`. The hint
    # names the attribute of each missing column — the import's own selection is
    # the one that failed to carry it, so reading it back could only repeat the
    # mistake or fall back to re-selecting everything.
    attr_for <- c(birth_weight = "birth_weight",
                  total_gestation_days = "gestational_age")
    shown <- paste0("`", paste(unique(attr_for[missing]), collapse = "`, `"), "`")
    rlang::abort(
      c(gettextf("%s needs %s for this class or range report, which the import does not carry.",
                  paste0("`", fn_name, "()`"),
                  paste0("`", paste(missing, collapse = "`, `"), "`")),
        "i" = gettextf("Re-import with %s and %s in %s.",
                       "`include_patient = \"full\"`", shown, "`patient_columns`")),
      class = "neoipcr_unmet_import_options")
  }
  invisible(TRUE)
}

# Narrow a whole-range import to one part's bounds on a fresh cache. The cache
# holds the whole range's risk time and denominators; `filter_dataset()` keeps it
# (R/filter.R:26-61), so the same-named cache entries would stand for the narrowed
# range. A new cache makes the builders recompute over the part. The narrowed
# options are written back onto the dataset, which `filter_dataset()` leaves at the
# range it was handed: the result must state the part it reports, not the whole
# range it came in on.
.narrow_edition_import <- function(x, bounds) {
  opts <- x$metadata$dataset_options
  for (column in names(bounds))
    opts[[column]] <- bounds[[column]]
  out <- new_cache(filter_dataset(x, opts))
  out$metadata$dataset_options <- opts
  out
}
