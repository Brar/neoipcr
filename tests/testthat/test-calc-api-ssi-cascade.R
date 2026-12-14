# Tests for R/calc-api.R: the cascade that withholds the edition's other SSI
# figures where the SSI rate table withholds its overall cell. The withheld
# cell must not stay readable through the figures that count SSIs apart in
# the edition's other tables.

# The overall row of the SSI rate table, named by its full key.
.ssi_overall_key <- c(row_kind = "overall", level = NA, parent_group = NA)

# The infectious-agent tables' figures over all infection types, which hold the
# SSIs: the measure block, the quartiles with their bootstrap intervals and the
# count of departments entering them, and the agents counted in the Total only.
# Withheld with the SSI overall cell: the still-printing columns of the other
# infection types give the SSIs back through these (§13.8.3's column for all
# types with its Total).
.ssi_alltypes_columns <- c(
  "n", "total", "pooled", "ci_lower", "ci_upper",
  "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
  "q2_ci_upper", "q3_ci_lower", "q3_ci_upper",
  "quartile_departments", "n_total_only")
# The all-types columns that hold a figure on the Total in this two-department
# fixture; the all-types quartiles stand empty below the five-department floor,
# so their blanking is shown by the mark, not the value.
.ssi_alltypes_valued <- c(
  "n", "total", "pooled", "ci_lower", "ci_upper",
  "quartile_departments", "n_total_only")
# The Tested share of the resistance-rate tables (§13.8.6) and the columns of
# the table of the completeness of antimicrobial susceptibility testing
# (§13.8.7): their denominators count the infections or the detections of every
# infection type, which the still-printing columns of the other types give the
# SSIs back from. The share has no quartiles (§13.8.6).
.tested_share_columns <- c("tested_n", "tested_total", "tested_pooled",
                           "tested_ci_lower", "tested_ci_upper")
# The measures of the completeness table that hold values in the two-department
# fixture; its quartile block stands empty below the five-department floor, so
# their blanking rests on the marks alone.
.completeness_valued <- c("n", "total", "pooled", "ci_lower", "ci_upper",
                          "quartile_departments")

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
  # The all-types row joins the withheld set; its own blanking has a test of
  # its own below.
  o <- which(as.character(after_counts$inf_type) == "overall")
  expect_equal(after_counts$total[-c(i, o)], counts$total[-c(i, o)])

  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    after <- withheld[[slot]]
    expect_true(all(vapply(
      after[ssi_columns], function(column) all(is.na(column)), logical(1))),
      label = paste0("`", slot, "` withholds its every SSI column"))
    kept <- setdiff(names(after), c(ssi_columns, .ssi_alltypes_columns))
    expect_equal(after[kept], ref[[slot]][kept], ignore_attr = TRUE)
  }
})

test_that("withholding the SSI overall cell withholds the figures over all infection types", {
  ref <- .ssi_cascade_ds()
  counts <- ref$n_infections
  agent_slots <- c("infectious_agent_detection_rate_per_agent_table",
                   "infectious_agent_detection_rate_per_agent_ontology_table")
  other_columns <- function(tbl)
    grep("_bsi$|_hap$|_nec$", names(tbl), value = TRUE)

  # The figures the cascade must withhold hold values before, on the Total or
  # somewhere else, or their blanking proves nothing: the all-types quartiles
  # stand empty in this fixture, whose two departments fall below the
  # five-department floor, so the mark, not the value, shows them withheld.
  cnt_overall <- which(as.character(counts$inf_type) == "overall")
  expect_identical(length(cnt_overall), 1L)
  expect_gte(counts$total[cnt_overall], 1L)
  for (slot in agent_slots) {
    tbl <- ref[[slot]]
    expect_true(all(.ssi_alltypes_columns %in% names(tbl)),
                label = paste0("`", slot, "` carries the all-types columns"))
    t <- which(tbl$level == 0L)
    expect_identical(length(t), 1L)
    for (column in .ssi_alltypes_valued)
      expect_false(
        is.na(tbl[[column]][t]),
        label = paste0("`", column, "` holds a value on the Total, ",
                       "so its blanking is not vacuous"))
    expect_gt(length(other_columns(tbl)), 0L)
    # BSI and HAP hold figures on the Total, so the unchanged print of the
    # other types' columns below is not vacuous; NEC is empty, which the
    # cascade leaves as it is.
    expect_false(any(is.na(unlist(
      tbl[t, c("n_bsi", "total_bsi", "n_hap", "total_hap")]))))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "n_infections", keys = c(inf_type = "overall")))
  for (slot in agent_slots)
    for (column in .ssi_alltypes_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))

  after_counts <- withheld$n_infections
  expect_true(all(is.na(unlist(
    after_counts[cnt_overall,
                 setdiff(names(after_counts), "inf_type")]))))
  expect_equal(as.character(after_counts$inf_type),
               as.character(counts$inf_type))
  for (slot in agent_slots) {
    after <- withheld[[slot]]
    expect_true(all(vapply(
      after[.ssi_alltypes_columns], function(column) all(is.na(column)),
      logical(1))),
      label = paste0("`", slot, "` withholds its every all-types column"))
    # The other types' columns still print: no printed figure of theirs gives
    # the SSIs back.
    columns <- other_columns(after)
    expect_false(any(index$part[index$table == slot] %in% columns),
                 label = paste0("no mark of a column of one type in `",
                                slot, "`"))
    t <- which(after$level == 0L)
    expect_equal(unname(unlist(after[t, columns])),
                 unname(unlist(ref[[slot]][t, columns])))
  }
})

test_that("withholding the SSI overall cell withholds the Tested share and the testing completeness", {
  ref <- .ssi_cascade_ds()
  resistance_slots <- c("infectious_agent_resistance_rate_table",
                        "infectious_agent_resistance_rate_ontology_table")
  completeness <- ref$resistance_test_rate_table
  measures <- setdiff(names(completeness), c("abr", "cond"))

  # The figures the cascade must withhold hold values before, or their
  # blanking proves nothing; the quartile block of the completeness table and
  # the all-types quartiles of the agents tables stand empty below the
  # five-department floor, so their blanking rests on the marks alone. The
  # resistance rates of both resistance tables print on, which the unchanged
  # figures below pin beside the prechecks of the figures that must go.
  expect_true(is.data.frame(completeness))
  expect_gt(nrow(completeness), 0L)
  expect_true(all(.completeness_valued %in% measures))
  for (column in .completeness_valued)
    expect_true(
      any(!is.na(completeness[[column]])),
      label = paste0("`", column, "` of the completeness table holds values, ",
                     "so its blanking is not vacuous"))
  for (slot in resistance_slots) {
    tbl <- ref[[slot]]
    expect_gt(nrow(tbl), 0L)
    expect_true(all(.tested_share_columns %in% names(tbl)),
                label = paste0("`", slot, "` carries the Tested share"))
    for (column in .tested_share_columns)
      expect_true(
        any(!is.na(tbl[[column]])),
        label = paste0("`", column, "` holds values in `", slot,
                       "` somewhere, so blanking the column is not vacuous"))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "resistance_test_rate_table"))
  for (slot in resistance_slots)
    for (column in .tested_share_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))

  after_completeness <- withheld$resistance_test_rate_table
  expect_true(all(is.na(unlist(after_completeness[measures]))))
  expect_equal(as.character(after_completeness$abr),
               as.character(completeness$abr))
  expect_equal(as.character(after_completeness$cond),
               as.character(completeness$cond))
  for (slot in resistance_slots) {
    res <- withheld[[slot]]
    expect_true(all(vapply(
      res[.tested_share_columns], function(column) all(is.na(column)),
      logical(1))),
      label = paste0("`", slot, "` withholds its every Tested share figure"))
    # The resistance rates themselves still print: no printed figure of
    # theirs gives the SSIs back.
    kept <- setdiff(names(res), .tested_share_columns)
    expect_equal(res[kept], ref[[slot]][kept])
  }
  # So does the density of infections with resistant infectious agents:
  # nothing printed gives its SSI part back.
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_false(any(index$table == slot),
                 label = paste0("no cascade coordinate for `", slot, "`"))
    expect_gt(nrow(ref[[slot]]), 0L)
    expect_equal(withheld[[slot]], ref[[slot]])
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
                 "infectious_agent_detection_rate_per_agent_ontology_table",
                 "infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table",
                 "resistance_test_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table"))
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
  expect_true(any(!is.na(
    ref$infectious_agent_detection_rate_per_agent_table$n)))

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
  expect_true(all(is.na(agents$n)))
})

test_that("the cascade marks nothing where the dataset lacks the slot", {
  # A stored dataset written before a table joined the edition carries no
  # slot; the cascade names no coordinate for a figure the dataset holds
  # nowhere, and the marking goes through for the figures it does hold.
  stripped <- .ssi_cascade_ds()
  stripped$secondary_bsi_rate_table <- NULL
  stripped$resistance_test_rate_table <- NULL
  stripped <- withhold_cells(stripped, "ssi_rate_table",
                             keys = .ssi_overall_key)

  expect_false(any(stripped$withheld$table == "secondary_bsi_rate_table"))
  expect_false(any(stripped$withheld$table == "resistance_test_rate_table"))
  expect_true(any(stripped$withheld$table == "n_infections"))
  expect_true(any(stripped$withheld$table ==
                    "infectious_agent_detection_rate_per_agent_table"))
})

test_that("the cascade marks no column the stored table lacks", {
  # A table stored before a figure joined the edition carries no column for
  # it; the cascade names no coordinate for a figure the dataset holds
  # nowhere, and marks the all-types columns it does hold.
  old <- .ssi_cascade_ds()
  old$infectious_agent_detection_rate_per_agent_table[
    c("q1", "n_total_only")] <- NULL
  old$infectious_agent_resistance_rate_table$tested_ci_lower <- NULL
  old <- withhold_cells(old, "ssi_rate_table", keys = .ssi_overall_key)
  marks <- old$withheld[
    old$withheld$table == "infectious_agent_detection_rate_per_agent_table", ]

  expect_false(any(c("q1", "n_total_only") %in% marks$part))
  expect_true(all(c("n", "q2", "quartile_departments") %in% marks$part))
  ontology <- old$withheld[
    old$withheld$table ==
      "infectious_agent_detection_rate_per_agent_ontology_table", ]
  expect_true("q1" %in% ontology$part)
  resistance <- old$withheld[
    old$withheld$table == "infectious_agent_resistance_rate_table", ]
  expect_false("tested_ci_lower" %in% resistance$part)
  expect_true(all(c("tested_n", "tested_pooled") %in% resistance$part))
  ontology_resistance <- old$withheld[
    old$withheld$table ==
      "infectious_agent_resistance_rate_ontology_table", ]
  expect_true("tested_ci_lower" %in% ontology_resistance$part)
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
