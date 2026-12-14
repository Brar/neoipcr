# Tests for R/calc-api.R: the cascade that withholds the edition's other SSI
# figures where the SSI rate table withholds its overall cell. The withheld
# cell must not stay readable through the figures that count SSIs apart in
# the edition's other tables.

# The overall row of the SSI rate table, named by its full key.
.ssi_overall_key <- c(row_kind = "overall", level = NA, parent_group = NA)

.ssi_cascade_ds <- function() {
  calculate_reference_data(make_ssi_cascade_calc_ds(), use_cache = FALSE)
}

test_that("withholding the SSI overall cell withholds the figures that count SSIs apart", {
  ref <- .ssi_cascade_ds()
  per_inf_type <- ref$infectious_agent_detection_rate_per_inf_type_table
  secondary <- ref$secondary_bsi_rate_table
  counts <- ref$n_infections
  agents <- ref$infectious_agent_detection_rate_per_agent_table
  agents_ontology <- ref$infectious_agent_detection_rate_per_agent_ontology_table
  ssi_columns <- c("n_ssi", "total_ssi", "pooled_ssi",
                   "ci_lower_ssi", "ci_upper_ssi")

  # The cells the cascade must blank hold values before, or the NA below
  # proves nothing: a green run on empty fixture cells would not show blanking.
  # A row's interval columns stand empty wherever fewer than two departments
  # contribute to the row, so every column is shown to hold a value on the
  # Total, which the fixture's two departments contribute to.
  inf_ssi <- which(as.character(per_inf_type$inf) == "ssi")
  sec_ssi <- which(as.character(secondary$event_type_key) == "ssi")
  cnt_ssi <- which(as.character(counts$inf_type) == "ssi")
  expect_identical(length(inf_ssi), 1L)
  expect_identical(length(sec_ssi), 1L)
  expect_identical(length(cnt_ssi), 1L)
  expect_false(is.na(per_inf_type$total[inf_ssi]))
  expect_gte(secondary$total_n[sec_ssi], 1L)
  expect_gte(secondary$followup_n[sec_ssi], 1L)
  expect_false(is.na(secondary$pooled[sec_ssi]))
  expect_gte(counts$total[cnt_ssi], 1L)
  expect_false(any(is.na(unlist(
    counts[cnt_ssi, c("pooled_mean", "q1", "q2", "q3")]))))
  expect_true(all(ssi_columns %in% names(agents)))
  expect_true(all(ssi_columns %in% names(agents_ontology)))
  for (tbl in list(agents, agents_ontology)) {
    t <- which(tbl$level == 0L)
    expect_identical(length(t), 1L)
    for (column in ssi_columns)
      expect_false(
        is.na(tbl[[column]][t]),
        label = paste0("`", column, "` holds a value on the Total, ",
                       "so its blanking is not vacuous"))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "ssi_rate_table", keys = .ssi_overall_key))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "infectious_agent_detection_rate_per_inf_type_table",
    keys = c(inf = "ssi")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "secondary_bsi_rate_table", keys = c(event_type_key = "ssi")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "n_infections", keys = c(inf_type = "ssi")))
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table"))
    for (column in ssi_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))

  # The blanking reaches the marked cells and only them: every figure the
  # edition keeps stands as it printed.
  after_inf_type <- withheld$infectious_agent_detection_rate_per_inf_type_table
  i <- which(as.character(after_inf_type$inf) == "ssi")
  expect_true(all(is.na(unlist(
    after_inf_type[i, setdiff(names(after_inf_type), "inf")]))))
  expect_equal(as.character(after_inf_type$inf),
               as.character(per_inf_type$inf))

  after_secondary <- withheld$secondary_bsi_rate_table
  i <- which(as.character(after_secondary$event_type_key) == "ssi")
  expect_true(all(is.na(unlist(after_secondary[
    i, setdiff(names(after_secondary), "event_type_key")]))))
  expect_equal(after_secondary$n[-i], secondary$n[-i])

  after_counts <- withheld$n_infections
  i <- which(as.character(after_counts$inf_type) == "ssi")
  expect_true(all(is.na(unlist(
    after_counts[i, setdiff(names(after_counts), "inf_type")]))))
  expect_equal(after_counts$total[-i], counts$total[-i])

  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    after <- withheld[[slot]]
    expect_true(all(vapply(
      after[ssi_columns], function(column) all(is.na(column)), logical(1))),
      label = paste0("`", slot, "` withholds its every SSI column"))
    kept <- setdiff(names(after), ssi_columns)
    expect_equal(after[kept], ref[[slot]][kept], ignore_attr = TRUE)
  }
})

test_that("withholding another row of the SSI table sets the cascade off nowhere", {
  ref <- .ssi_cascade_ds()
  before <- ref$infectious_agent_detection_rate_per_inf_type_table
  i <- which(as.character(before$inf) == "ssi")
  expect_false(all(is.na(unlist(
    before[i, setdiff(names(before), "inf")]))))
  tbl <- ref$ssi_rate_table
  d <- which(as.character(tbl$row_kind) == "depth")[[1]]
  keys <- c(row_kind = "depth", level = as.character(tbl$level[d]),
            parent_group = NA)

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = keys)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "ssi_rate_table", keys = keys))
  for (slot in c("infectious_agent_detection_rate_per_inf_type_table",
                 "secondary_bsi_rate_table", "n_infections",
                 "infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table"))
    expect_false(any(index$table == slot),
                 label = paste0("no cascade coordinate for `", slot, "`"))
  expect_equal(withheld$infectious_agent_detection_rate_per_inf_type_table,
               ref$infectious_agent_detection_rate_per_inf_type_table,
               ignore_attr = TRUE)
  after <- withheld$ssi_rate_table
  expect_true(all(is.na(unlist(
    after[d, setdiff(names(after), c("row_kind", "level", "parent_group"))]))))
})

test_that("withholding the whole SSI table sets the cascade off too", {
  ref <- .ssi_cascade_ds()

  withheld <- withhold_cells(ref, "ssi_rate_table")
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(index, "n_infections",
                                             keys = c(inf_type = "ssi")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "infectious_agent_detection_rate_per_inf_type_table",
    keys = c(inf = "ssi")))
  after <- withheld$infectious_agent_detection_rate_per_inf_type_table
  i <- which(as.character(after$inf) == "ssi")
  expect_true(all(is.na(unlist(
    after[i, setdiff(names(after), "inf")]))))
  agents <- withheld$infectious_agent_detection_rate_per_agent_table
  expect_true(all(is.na(agents$n_ssi)))
})

test_that("the cascade marks nothing where the dataset lacks the slot", {
  # A stored dataset written before a table joined the edition carries no
  # slot; the cascade names no coordinate for a figure the dataset holds
  # nowhere, and the marking goes through for the figures it does hold.
  stripped <- .ssi_cascade_ds()
  stripped$secondary_bsi_rate_table <- NULL
  stripped <- withhold_cells(stripped, "ssi_rate_table",
                             keys = .ssi_overall_key)

  expect_false(any(stripped$withheld$table == "secondary_bsi_rate_table"))
  expect_true(any(stripped$withheld$table == "n_infections"))
  expect_true(any(stripped$withheld$table ==
                    "infectious_agent_detection_rate_per_agent_table"))
})

test_that("marking the overall cell twice leaves one set of cascade marks", {
  ref <- .ssi_cascade_ds()

  once <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  twice <- withhold_cells(once, "ssi_rate_table", keys = .ssi_overall_key)

  cascade_cells <- function(index) {
    other <- index[index$table != "ssi_rate_table", ]
    unique(other$cell)
  }
  expect_gte(length(cascade_cells(once$withheld)), 1L)
  expect_setequal(cascade_cells(twice$withheld), cascade_cells(once$withheld))
  # The SSI table's own overall row records a fresh cell each time, as any
  # repeated `withhold_cells()` does; the cascade adds none of its own.
  ssi_cells <- function(index) unique(index$cell[
    index$table == "ssi_rate_table"])
  expect_identical(length(ssi_cells(once$withheld)), 1L)
  expect_identical(length(ssi_cells(twice$withheld)), 2L)
})
