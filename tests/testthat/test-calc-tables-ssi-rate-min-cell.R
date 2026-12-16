# The minimum cell of the reference SSI rate table (§13.10.4): the cells below
# the minimum are suppressed with their counts, the groups below it are pooled
# into the one row of §13.10.2 item 3 where that pool forms, a pool holding
# every group with procedures forms no row of its own, and the suppressed cells
# stand in the dataset's withheld index by their own coordinates. These tests
# drive the reference edition through its public accessors, except the last
# three, which read the decision's internals directly.

# Neurosurgery (16 procedures), abdominal (10) and inguinal (6) over three
# departments: the overall row and the neurosurgery row meet the minimum, the
# abdominal and inguinal rows do not, and their union does without holding
# every group with procedures — the pool of §13.10.4 forms.
make_pool_ds <- function() {
  make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 16L), rep("PAK.FC.AA", 10L), rep("PAM.MK.AA", 6L)),
    department = c(rep(1L, 6L), rep(2L, 5L), rep(3L, 5L),
                   rep(1L, 5L), rep(2L, 3L), rep(3L, 2L),
                   rep(1L, 3L), rep(2L, 2L), rep(3L, 1L)),
    ssi_cases = c(17L, 18L, 22L, 27L, 30L))
}

# Only abdominal (9) and inguinal (13) procedures, both rows below the minimum;
# their union meets it but holds every group with procedures, so no pool row
# forms and both rows stay suppressed (§13.10.4).
make_all_groups_pool_ds <- function() {
  make_ssi_min_ds(
    code = c(rep("PAK.FC.AA", 9L), rep("PAM.MK.AA", 13L)),
    department = c(rep(1L, 6L), rep(2L, 3L), rep(1L, 3L), rep(2L, 6L),
                   rep(3L, 4L)),
    ssi_cases = c(1L, 2L, 13L))
}

test_that("the groups below the minimum are pooled into one row naming them", {
  tbl <- get_ref_ssi_rate_table(make_pool_ds())

  # The pool row stands directly ahead of the earliest pooled member; all
  # eight group rows of §13.9.2 stand as in the dataset edition, the pooled
  # members blanked but present.
  expect_identical(
    tbl$row_kind,
    c("overall", "depth", "depth", "depth",
      "group", "remainder",
      "group", "group",
      "pooled",
      "group", "remainder",
      "group",
      "group", "remainder",
      "group", "group"))
  # The pooled row names its members in the order of §13.9.2 and no other row
  # carries the column.
  pooled <- tbl[tbl$row_kind == "pooled", ]
  expect_identical(pooled$pooled_groups,
                   "abdominal_surgery,inguinal_umbilical_hernia_repair")
  expect_true(all(is.na(tbl$pooled_groups[tbl$row_kind != "pooled"])))
  # Every group of §13.9.2 stands, as in the dataset edition; the pool row
  # stands directly ahead of the abdominal row, its earliest member.
  expect_identical(
    as.character(tbl$level[tbl$row_kind == "group"]),
    c("neurosurgery", "cardiac_great_vessel_surgery",
      "non_cardiac_thoracic_surgery", "abdominal_surgery",
      "abdominal_wall_surgery", "inguinal_umbilical_hernia_repair",
      "head_neck_upper_airway_surgery", "skin_soft_tissue_urogenital_surgery"))
  expect_identical(which(tbl$row_kind == "pooled"),
                   min(which(tbl$row_kind == "group" &
                               as.character(tbl$level) == "abdominal_surgery")) - 1L)
  # The pool row holds the union of the pooled groups' counts: 16 procedures
  # and the five SSIs of the pooled rows (§13.10.2 item 3).
  expect_identical(pooled$n_procedures, 16L)
  expect_identical(pooled$n_ssi, 5L)
  expect_equal(pooled$pooled, 5 / 16 * 100)
  # The pooled groups and their remainders are suppressed cells: they keep
  # their rows and coordinates — those carry the withheld marks — but hold no
  # figures.
  members <- (tbl$row_kind == "group" &
                as.character(tbl$level) %in%
                  c("abdominal_surgery", "inguinal_umbilical_hernia_repair")) |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) %in%
         c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(members), 4L)
  expect_true(all(is.na(tbl$n_procedures[members])))
  expect_true(all(is.na(tbl$n_ssi[members])))
  expect_true(all(is.na(tbl$pooled[members])))
  # The rows that print keep their figures: the overall row over 32
  # procedures and 5 SSIs, its depths riding it, and the open neurosurgery row
  # and its remainder.
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(overall$n_procedures, 32L)
  expect_identical(overall$n_ssi, 5L)
  neuro <- tbl$level == "neurosurgery" & tbl$row_kind == "group"
  expect_identical(unname(tbl$n_procedures[neuro]), 16L)
  expect_false(any(is.na(tbl$pooled[neuro])))
})

test_that("the pooled groups stand in the withheld index by their own coordinates", {
  ds <- make_pool_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  idx <- ref$withheld[ref$withheld$table == "ssi_rate_table", ]
  # The index holds one cell per coordinate: the two pooled groups and their
  # two remainders, each keyed by the three registered columns.
  cells <- split(idx, idx$cell)
  expect_length(cells, 4L)
  coords <- lapply(cells, function(rows)
    stats::setNames(rows$key_value, rows$key_column))
  expect_true(all(vapply(coords, function(k)
    all(c("row_kind", "level", "parent_group") %in% names(k)), logical(1))))
  has <- function(kind, level, parent) any(vapply(coords, function(k)
    identical(k[["row_kind"]], kind) &&
      identical(k[["level"]], level) &&
      identical(k[["parent_group"]], parent), logical(1)))
  expect_true(has("group", "abdominal_surgery", NA_character_))
  expect_true(has("remainder", NA_character_, "abdominal_surgery"))
  expect_true(has("group", "inguinal_umbilical_hernia_repair", NA_character_))
  expect_true(has("remainder", NA_character_, "inguinal_umbilical_hernia_repair"))
  expect_false(has("overall", NA_character_, NA_character_))
  # The stored slot is the table the builder makes from the raw dataset, the
  # pool row included, and the suppressed coordinates ride no table a consumer
  # receives: the index is their only place. The marks stand the check every
  # calculated dataset is checked under.
  stored <- get_ref_ssi_rate_table(ref)
  expect_identical(ref$ssi_rate_table, get_ref_ssi_rate_table(ds, use_cache = FALSE))
  expect_null(attr(stored, "ssi_withheld"))
  expect_identical(sum(stored$row_kind == "pooled"), 1L)
})

test_that("a pool holding every group with procedures prints no row of its own", {
  tbl <- get_ref_ssi_rate_table(make_all_groups_pool_ds())
  # No pooled row: it would repeat the overall row's procedures and, beside
  # it, give back the shared SSIs (§13.10.4).
  expect_false("pooled" %in% tbl$row_kind)
  expect_true(all(is.na(tbl$pooled_groups)))
  # The overall row meets the minimum (22 procedures over three departments)
  # and prints with its depths; the two group rows and their remainders are
  # suppressed cells and hold no figures.
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(overall$n_procedures, 22L)
  expect_identical(overall$n_ssi, 3L)
  expect_false(is.na(overall$pooled))
  suppressed <- (tbl$row_kind == "group" &
                   as.character(tbl$level) %in%
                     c("abdominal_surgery", "inguinal_umbilical_hernia_repair")) |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) %in%
         c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(suppressed), 4L)
  expect_true(all(is.na(tbl$n_procedures[suppressed])))
  expect_true(all(is.na(tbl$n_ssi[suppressed])))
  expect_true(all(is.na(tbl$pooled[suppressed])))
  # The depths ride the printed overall row and keep their figures.
  depths <- tbl$row_kind == "depth"
  expect_identical(sum(depths), 3L)
  expect_true(all(!is.na(tbl$n_procedures[depths])))
  # A cell with no procedure stays empty and shows 0 procedures and no rate;
  # it is not a suppressed cell (§13.10.4).
  empties <- tbl$row_kind == "group" & !(as.character(tbl$level) %in%
    c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(empties), 6L)
  expect_true(all(tbl$n_procedures[empties] == 0L))
  expect_true(all(is.na(tbl$pooled[empties])))
})

test_that("a suppressed overall row withholds every row beneath it", {
  # One department's five procedures: the overall cell is below the minimum,
  # so the depths and the one group with procedures and its remainder are
  # suppressed with it; a printed row beneath it would give the suppressed
  # overall row's SSIs back less the rest (§13.10.4).
  tbl <- get_ref_ssi_rate_table(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 5L), department = rep(1L, 5L),
    ssi_cases = c(1L, 2L)))
  printed <- tbl$row_kind == "overall" | tbl$row_kind == "depth" |
    (tbl$row_kind == "group" & as.character(tbl$level) == "abdominal_surgery") |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) == "abdominal_surgery")
  expect_identical(sum(printed), 6L)
  expect_true(all(is.na(tbl$n_procedures[printed])))
  expect_true(all(is.na(tbl$n_ssi[printed])))
  expect_true(all(is.na(tbl$pooled[printed])))
  # The empty groups are no part of the suppression: they keep 0 procedures
  # and no rate. The fixture's five abdominal procedures fill one of the eight
  # groups, the table's groups being the eight of §13.9.2, so six of the
  # thirteen rows are suppressed and the other seven stand empty.
  empties <- !printed
  expect_identical(sum(empties), 7L)
  expect_true(all(tbl$n_procedures[empties] == 0L))
})

test_that("the suppressed overall row marks every non-empty row and no empty one", {
  # The stored dataset's index holds one coordinate per row that would have
  # printed: the overall row under its own coordinate, its three depths, the
  # one group with procedures and its remainder. The seven empty groups print
  # their zeros and stand marked nowhere (§13.10.4).
  ref <- calculate_reference_data(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 5L), department = rep(1L, 5L),
    ssi_cases = c(1L, 2L)), use_cache = FALSE)
  idx <- ref$withheld[ref$withheld$table == "ssi_rate_table", ]
  cells <- split(idx, idx$cell)
  expect_length(cells, 6L)
  coords <- lapply(cells, function(rows)
    stats::setNames(rows$key_value, rows$key_column))
  has <- function(kind, level, parent) any(vapply(coords, function(k)
    identical(k[["row_kind"]], kind) &&
      identical(k[["level"]], level) &&
      identical(k[["parent_group"]], parent), logical(1)))
  expect_true(has("overall", NA_character_, NA_character_))
  expect_true(all(vapply(c("superficial_incisional", "deep_incisional",
                           "organ_space"),
                         function(depth) has("depth", depth, NA_character_),
                         logical(1))))
  expect_true(has("group", "abdominal_surgery", NA_character_))
  expect_true(has("remainder", NA_character_, "abdominal_surgery"))
  empty_groups <- setdiff(neoipcr:::.procedure_group_levels,
                          "abdominal_surgery")
  expect_identical(length(empty_groups), 7L)
  expect_false(any(vapply(empty_groups, function(group)
    has("group", group, NA_character_), logical(1))))
  # The benchmark carries the coordinates and joins the table nowhere: the
  # slot travels with the dataset through its own accessors, never into the
  # joined comparison, and the carried index tells a withheld cell from one
  # the dataset lacks by its standing in the index alone (§13.10.4) — the
  # dataset that lacks the table stands unmarked and is refused by the
  # accessor, pinned in the reference-edition test file.
  bm <- get_benchmark_data(clinic = ref)
  expect_null(bm$ssi_rate_table)
  bm_idx <- bm$withheld[["clinic"]]
  expect_identical(bm_idx, ref$withheld)
  expect_identical(
    length(unique(bm_idx$cell[bm_idx$table == "ssi_rate_table"])), 6L)
})

# A procedure whose stay carries no department counts toward its cell's
# procedures but never toward a department (§13.10.4): such a cell stands below
# the minimum rather than empty, a table of nothing but unknowns suppresses its
# overall row instead of erroring, and a cell that the unknown bucket would
# carry through the department test stays below it.
make_unknown_dept_ds <- function() {
  make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 24L), rep("PAK.FC.AA", 8L)),
    department = rep(c(1L, 2L, 3L), length.out = 32L),
    stay_department = c(rep(c(1L, 2L, 3L), length.out = 24L),
                        rep(NA_integer_, 8L)),
    ssi_cases = 25L)
}

# The bucket as a third "department" would open the abdominal cell: 24
# procedures, the bucket's 12 at exactly half and the 6 beyond the two largest
# over 10% of it. Under §13.10.4 the two named departments do not reach three,
# so the cell stays below the minimum however full the bucket is.
make_bucket_ds <- function() {
  make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 24L), rep("PAK.FC.AA", 24L)),
    department = rep(c(1L, 2L, 3L), length.out = 48L),
    stay_department = c(rep(c(1L, 2L, 3L), length.out = 24L),
                        rep(NA_integer_, 12L), rep(1L, 6L), rep(2L, 6L)))
}

test_that("a group's no-department procedures hold it below the minimum", {
  tbl <- get_ref_ssi_rate_table(make_unknown_dept_ds())
  # The overall row counts all 32 procedures, the unknown ones included, and
  # meets the minimum on its three departments — its judged totals are the
  # printed ones.
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(overall$n_procedures, 32L)
  expect_identical(overall$n_ssi, 1L)
  # The abdominal row's 8 procedures come from no department: below the
  # minimum, blanked with its remainder.
  abdominal <- tbl$row_kind == "group" &
    as.character(tbl$level) == "abdominal_surgery"
  expect_true(all(is.na(tbl$n_procedures[abdominal])))
  abd_remainder <- tbl$row_kind == "remainder" &
    as.character(tbl$parent_group) == "abdominal_surgery"
  expect_true(all(is.na(tbl$n_procedures[abd_remainder])))
  # The neurosurgery row is open on its own 24 procedures over three
  # departments, but the printed overall row beside it states the withheld
  # abdominal group's 8: the cascade withholds the neurosurgery row, whose
  # tie key ranks the group ahead of its remainder, and that remainder with
  # it, a printed cell of a withheld one stating it (§13.10.4). Only the
  # overall row and its depths print.
  neuro <- tbl$row_kind == "group" &
    as.character(tbl$level) == "neurosurgery"
  expect_true(all(is.na(tbl$n_procedures[neuro])))
  neuro_remainder <- tbl$row_kind == "remainder" &
    as.character(tbl$parent_group) == "neurosurgery"
  expect_true(all(is.na(tbl$n_procedures[neuro_remainder])))
})

test_that("a table of no-department procedures suppresses its overall row", {
  # Sixteen procedures from no department: the overall row holds no
  # department, is below the minimum like any other such cell, and the cascade
  # takes the depths, the abdominal row and its remainder with it; no cell
  # errors (§13.10.4).
  tbl <- get_ref_ssi_rate_table(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 16L), department = rep(1L, 16L),
    stay_department = rep(NA_integer_, 16L),
    ssi_cases = c(1L, 2L)))
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_true(all(is.na(overall$n_procedures)))
  depths <- tbl$row_kind == "depth"
  expect_true(all(is.na(tbl$n_procedures[depths])))
  abdominal <- tbl$row_kind == "group" &
    as.character(tbl$level) == "abdominal_surgery"
  expect_true(all(is.na(tbl$n_procedures[abdominal])))
  empty <- tbl$row_kind == "group" &
    as.character(tbl$level) != "abdominal_surgery"
  expect_identical(unname(tbl$n_procedures[empty]), rep(0L, 7L))
})

test_that("no-department procedures cannot carry a cell through the department test", {
  # The abdominal cell holds 24 procedures, 12 of them from stays with no
  # department and 6 each from departments 1 and 2. Counted as a third
  # department, the bucket's 12 would carry the cell through the department
  # test: at exactly half of 24, within what the test allows, with 6 beyond
  # the two largest over 10% of it. Under §13.10.4 only the two named
  # departments count, three is not reached, and the cell stays below the
  # minimum however full the bucket is.
  tbl <- get_ref_ssi_rate_table(make_bucket_ds())
  # The overall row counts all 48 procedures and prints, so the withheld
  # abdominal procedures beside it set off the printed neurosurgery row: the
  # cascade withholds that row with its remainder, since a printed cell of a
  # withheld one states the withheld count back (§13.10.4).
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(overall$n_procedures, 48L)
  expect_false("pooled" %in% tbl$row_kind)
  abdominal <- tbl$row_kind == "group" &
    as.character(tbl$level) == "abdominal_surgery"
  expect_true(all(is.na(tbl$n_procedures[abdominal])))
  neuro <- tbl$row_kind == "group" &
    as.character(tbl$level) == "neurosurgery"
  expect_true(all(is.na(tbl$n_procedures[neuro])))
  neuro_remainder <- tbl$row_kind == "remainder" &
    as.character(tbl$parent_group) == "neurosurgery"
  expect_true(all(is.na(tbl$n_procedures[neuro_remainder])))
})

test_that("the whole reference build completes over stays without departments", {
  # The case-mix figures read the records the table reads: the min-cell
  # fixture, whose eight abdominal procedures lie in stays with no department,
  # builds end to end, where a build that let the unknown records stand in the
  # figures' department tests aborts. The unknown records are drawn and
  # counted, the trim and marks tests read the named departments alone, and
  # the table and its index are what the tests above give them.
  ds <- make_unknown_dept_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bw <- ref$birth_weight_figure
  expect_identical(bw$location_parameters$n, 32L)
  expect_identical(bw$location_parameters$n_unrecorded, 0L)
  # All values are the fixture's 1500 g, one bin: below its far edge the
  # named records, eight in each department, pass the test, at or above it
  # they do not, so the lower point does not lie below the upper and no curve
  # is stored; the bin spans three departments, so the marks stand at their
  # exact value.
  expect_equal(nrow(bw$density), 0L)
  expect_equal(bw$scale$min, 1475)
  expect_equal(bw$scale$max, 1525)
  expect_equal(bw$location_parameters$q2, 1500)
  # The gestational-age figure: every patient carries the fixture's 210 days
  # in one week, spanning three departments over the named records.
  ga <- ref$gestational_age_figure
  expect_equal(nrow(ga$density), 0L)
  expect_equal(ga$location_parameters$q2, 210)
  # The stored table is the builder's, and the index holds the four withheld
  # coordinates: the abdominal cell below the minimum with its remainder, and
  # the neurosurgery row the cascade takes down with its remainder (§13.10.4).
  expect_identical(ref$ssi_rate_table,
                   get_ref_ssi_rate_table(ds, use_cache = FALSE))
  idx <- ref$withheld[ref$withheld$table == "ssi_rate_table", ]
  cells <- split(idx, idx$cell)
  expect_length(cells, 4L)
  coords <- lapply(cells, function(rows)
    stats::setNames(rows$key_value, rows$key_column))
  has <- function(kind, level, parent) any(vapply(coords, function(k)
    identical(k[["row_kind"]], kind) &&
      identical(k[["level"]], level) &&
      identical(k[["parent_group"]], parent), logical(1)))
  expect_true(has("group", "abdominal_surgery", NA_character_))
  expect_true(has("remainder", NA_character_, "abdominal_surgery"))
  expect_true(has("group", "neurosurgery", NA_character_))
  expect_true(has("remainder", NA_character_, "neurosurgery"))
  expect_false(has("overall", NA_character_, NA_character_))
})

test_that("the whole reference build completes when every stay carries no department", {
  # Sixteen procedures, every stay without a department: the build completes,
  # its figures store no curve because no record reaches their department
  # tests, its marks take the centres of their bins, and the overall row is
  # suppressed with its depths, the abdominal row and its remainder, in the
  # index as well as the table (§13.10.4).
  ds <- make_ssi_min_ds(
    code = rep("PAK.FC.AA", 16L), department = rep(1L, 16L),
    stay_department = rep(NA_integer_, 16L),
    ssi_cases = c(1L, 2L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bw <- ref$birth_weight_figure
  expect_identical(bw$location_parameters$n, 16L)
  expect_equal(nrow(bw$density), 0L)
  expect_equal(bw$location_parameters$q2, 1500)
  # The gestational-age marks show the rounding: 210 days takes the centre of
  # its completed week, 213.5 days, no record standing in that week's test.
  ga <- ref$gestational_age_figure
  expect_equal(nrow(ga$density), 0L)
  expect_equal(ga$location_parameters$q2, 213.5)
  tbl <- ref$ssi_rate_table
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_true(all(is.na(overall$n_procedures)))
  idx <- ref$withheld[ref$withheld$table == "ssi_rate_table", ]
  coords <- lapply(split(idx, idx$cell), function(rows)
    stats::setNames(rows$key_value, rows$key_column))
  has <- function(kind, level, parent) any(vapply(coords, function(k)
    identical(k[["row_kind"]], kind) &&
      identical(k[["level"]], level) &&
      identical(k[["parent_group"]], parent), logical(1)))
  expect_length(coords, 6L)
  expect_true(has("overall", NA_character_, NA_character_))
})

test_that("the growing set leaves the unknown bucket out of its candidates' minimum check", {
  # The cascade and the pool check each candidate against the minimum through
  # `ssi_pick_to_meet`, which forwards the label: an aggregate holding 8
  # unknown and 6 named procedures can meet the minimum only through a
  # candidate that broadens the named departments, not through the one the
  # bucket alone would carry.
  aggregate <- c("no department" = 8L, "1" = 6L)
  narrow <- c("1" = 8L, "2" = 4L, "3" = 4L)
  broad <- c("1" = 10L, "2" = 10L, "3" = 10L)
  counts <- list(narrow, broad)
  # With the bucket unknown, the narrow candidate's union leaves 14 of its 22
  # procedures in one department, above half, so it does not meet and the pick
  # takes the broad one.
  expect_identical(
    neoipcr:::ssi_pick_to_meet(aggregate, c("narrow", "broad"), c(1, 2),
                               counts,
                               non_departments =
                                 neoipcr:::.ssi_unassigned_department),
    "broad")
  # Counted as a department, the bucket carries the narrow candidate through
  # the test and its smaller total wins the pick.
  expect_identical(
    neoipcr:::ssi_pick_to_meet(aggregate, c("narrow", "broad"), c(1, 2),
                               counts),
    "narrow")
})

test_that("an unnamed count is refused where a no-department entry is named", {
  # The bucket can only be recognized in a count named per department: an
  # unnamed entry with the label given would sit inside the department test
  # under no name, the misclassification the argument exists to prevent — the
  # fully unnamed count and the partially named one alike.
  expect_error(
    neoipcr:::ssi_cell_class(c(10L, 6L, 4L),
                             non_departments =
                               neoipcr:::.ssi_unassigned_department),
    class = "neoipcr_ssi_min_cell_count")
  expect_error(
    neoipcr:::ssi_cell_class(c("no department" = 10L, "1" = 6L, 4L),
                             non_departments =
                               neoipcr:::.ssi_unassigned_department),
    class = "neoipcr_ssi_min_cell_count")
})

test_that("the frame refuses a cell with more procedures after the exclusions than before", {
  # The two grids must cover one scope: the exclusions never add procedures,
  # so an after count above the before count means the caller built them over
  # different scopes.
  cells <- data.frame(key = "o", kind = "overall", parent = NA_character_,
                      order = 1, stringsAsFactors = FALSE)
  after <- data.frame(key = "o", department = "1", n_procedures = 10L)
  before <- data.frame(key = "o", department = "1", n_procedures = 5L)
  expect_error(neoipcr:::.ssi_disclosure_frame(cells, after, before),
               class = "neoipcr_ssi_min_rows")
})
