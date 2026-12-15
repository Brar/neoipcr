# The department edition of the surgical site infection rate table: a
# department dataset now carries its own `ssi_rate_table`, and when it is given
# the whole-range reference the row's design effect follows §13.1.4 item 4's
# ladder — a row keeps its own effect where it rests on 8 or more degrees of
# freedom, and below that widens its interval to at least the network effect the
# reference stored for the row, or takes that effect outright where its own
# cannot be estimated (as for a row a single patient stands behind), falling back
# to 1 where the reference stores none. Without a reference
# the table keeps its own effect or 1, exactly as the single-dataset edition.
# These tests pin the carriage, the ladder's effect on the department's own
# interval, the refusals the reference argument owes, and that the cache key
# carries the reference's identity. The ladder's arithmetic is pinned at the
# engine in test-calc-rates-ssi.R.

test_that("the department result carries its own surgical site infection rate table", {
  own <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE)
  expect_true("ssi_rate_table" %in% names(own))
  expect_s3_class(own$ssi_rate_table, "neoipcr_tbl_ssi")
  expect_false("design_effect" %in% names(own$ssi_rate_table))
  expect_identical(
    names(own$ssi_rate_table),
    names(get_ssi_rate_table(make_ssi_department_ds(), use_cache = FALSE)))
})

test_that("without a reference the department table is the own-or-1 single-dataset table", {
  # calculate_department_data() with `ref = NULL` routes to the plain
  # get_ssi_rate_table(), applying no network effect: the department table carries
  # no `design_effect` column and equals the single-dataset table it delegates to.
  # The ladder's arithmetic itself is pinned at the engine (test-calc-rates-ssi.R).
  ds <- make_ssi_network_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  expect_false("design_effect" %in% names(own$ssi_rate_table))
  expect_equal(own$ssi_rate_table, get_ssi_rate_table(ds, use_cache = FALSE),
               ignore_attr = "class")
})

test_that("a reference takes effect on a department row whose own effect is not estimable", {
  dept_ds <- make_ssi_department_ds()
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref_de <- ref$ssi_rate_table$design_effect[ref$ssi_rate_table$row_kind == "overall"]
  # The reference must store a finite network effect for the overall row, or the
  # test would prove nothing about the ladder.
  expect_true(is.finite(ref_de))

  no_ref <- calculate_department_data(dept_ds, use_cache = FALSE)
  with_ref <- calculate_department_data(dept_ds, use_cache = FALSE, ref = ref)
  overall_no <- which(no_ref$ssi_rate_table$row_kind == "overall")
  overall_w <- which(with_ref$ssi_rate_table$row_kind == "overall")

  # Without a reference the single-patient row divides by 1; with the reference
  # it divides by the network effect §13.1.4 item 4 gives it.
  n_ssi <- no_ref$ssi_rate_table$n_ssi[overall_no]
  n_procedures <- no_ref$ssi_rate_table$n_procedures[overall_no]
  expect_equal(
    unname(with_ref$ssi_rate_table$ci_upper[overall_w]),
    neoipcr:::.gamma_rate_ci(n_ssi / ref_de, n_procedures / ref_de,
                             multiplier = 100)$upper)
  expect_equal(
    unname(no_ref$ssi_rate_table$ci_upper[overall_no]),
    neoipcr:::.gamma_rate_ci(n_ssi, n_procedures, multiplier = 100)$upper)
  expect_false(isTRUE(all.equal(
    unname(with_ref$ssi_rate_table$ci_upper[overall_w]),
    unname(no_ref$ssi_rate_table$ci_upper[overall_no]))))
})

test_that("a reference that is not a reference dataset is refused", {
  expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = make_ssi_department_ds()),
    "neoipcr_ref_ds")
})

test_that("a reference dataset without the surgical site infection table is refused, naming it", {
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref[["ssi_rate_table"]] <- NULL
  expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = ref),
    class = "neoipcr_table_not_in_dataset")
})

test_that("the department SSI cache carries the reference's identity", {
  dept_ds <- make_ssi_department_ds()
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = TRUE)
  de_overall <- function(t) t$design_effect[t$row_kind == "overall"]

  first <- calculate_department_data(dept_ds, use_cache = TRUE, ref = ref)
  upper_a <- unname(first$ssi_rate_table$ci_upper[
    first$ssi_rate_table$row_kind == "overall"])

  # A reference whose stored network effect differs must not answer from the
  # cache keyed to the first: the department's interval moves with it. Were the
  # key to ignore the reference's identity, the cached first build would answer
  # here and the interval would stand at `upper_a`.
  ref_b <- ref
  ref_b[["ssi_rate_table"]]$design_effect <-
    ref_b[["ssi_rate_table"]]$design_effect + 0.5
  expect_true(de_overall(ref_b[["ssi_rate_table"]]) !=
                de_overall(ref$ssi_rate_table))
  moved <- calculate_department_data(dept_ds, use_cache = TRUE, ref = ref_b)
  expect_false(isTRUE(all.equal(
    unname(moved$ssi_rate_table$ci_upper[moved$ssi_rate_table$row_kind == "overall"]),
    upper_a)))
})

test_that("the department edition refuses an enrolment tier below full that kept an incomplete stay, naming itself", {
  # calculate_department_data() takes the pseudonymized enrolment tier at its own
  # gate, but the surgical site infection table it carries needs the full tier once
  # the import kept an incomplete enrolment: that stay reaches the denominator as
  # completed without the status the full tier supplies. The fixture's tibbles are
  # full, so only the option precondition refuses it. The refusal names this entry
  # point, not the single-dataset builder the no-reference path would delegate to:
  # the option check stands ahead of that delegation.
  ds <- make_ssi_department_ds()
  ds$metadata$dataset_options$include_enrollment <- "pseudo"
  if (!"enrollments" %in% ds$metadata$dataset_options$include_incomplete)
    ds$metadata$dataset_options$include_incomplete <-
      c(ds$metadata$dataset_options$include_incomplete, "enrollments")
  cnd <- expect_error(
    calculate_department_data(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "calculate_department_data", fixed = TRUE)
  expect_match(conditionMessage(cnd),
               "`include_enrollment` is \"pseudo\"; need one of \"full\".",
               fixed = TRUE)
  expect_match(conditionMessage(cnd), "cancelled stay", fixed = TRUE)
})

test_that("the department edition checks the import tier before it reads the reference", {
  # The option check runs ahead of get_ref_ssi_rate_table(), so a below-tier
  # import is refused for its own tier even when the reference is also unusable:
  # the refusal is the unmet import option, not the missing table. Were the
  # reference read first, a reference predating the table would abort with
  # neoipcr_table_not_in_dataset before the tier could be reported.
  ds <- make_ssi_department_ds()
  ds$metadata$dataset_options$include_enrollment <- "pseudo"
  if (!"enrollments" %in% ds$metadata$dataset_options$include_incomplete)
    ds$metadata$dataset_options$include_incomplete <-
      c(ds$metadata$dataset_options$include_incomplete, "enrollments")
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref[["ssi_rate_table"]] <- NULL
  expect_error(
    calculate_department_data(ds, use_cache = FALSE, ref = ref),
    class = "neoipcr_unmet_import_options")
})

test_that("a reference whose import bounds a birth-weight range is refused, naming it", {
  # The §13.1.4 item 4 ladder reads the network design effect the reference
  # stores for a row over its whole range. A reference imported over one
  # birth-weight class stores that class's effect, not the whole-range one, so
  # the ladder would widen a department's row to the wrong figure silently. The
  # fixture's reference is whole-range, so only the bound triggers the refusal.
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref$metadata$dataset_options$birth_weight_from <- 1500L
  cnd <- expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = ref),
    class = "neoipcr_ref_not_whole_range")
  expect_match(conditionMessage(cnd), "`birth_weight_from` is `1500`.",
               fixed = TRUE)
  expect_match(conditionMessage(cnd), "whole range", fixed = TRUE)
})

test_that("a reference whose import bounds a gestational-age range is refused, naming it", {
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref$metadata$dataset_options$gestational_age_to <- 32L
  cnd <- expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = ref),
    class = "neoipcr_ref_not_whole_range")
  expect_match(conditionMessage(cnd), "`gestational_age_to` is `32`.",
               fixed = TRUE)
})

test_that("a whole-range reference is accepted for the ladder", {
  # The positive control: the same reference with no birth-weight or
  # gestational-age bound must reach the ladder, so the refusal keys on the
  # bound alone and not on every reference.
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  expect_no_error(calculate_department_data(make_ssi_department_ds(),
                                            use_cache = FALSE, ref = ref))
})
