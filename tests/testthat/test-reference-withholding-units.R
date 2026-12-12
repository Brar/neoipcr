# The §13.11.2 rule of one device, the ventilatory support, or an exposure
# factor: a report withholds every figure of it where its departments with
# days of it, or those with patients exposed to it, fall short of the pooled
# rule of §13.10.4 — the days read as the usage-density and device-associated
# tables read them, a blank leaving the department out, and the exposed
# patients as the exposed-patients table reads them, over known days — and
# the parts that print it not, the rest always among them, must meet that
# rule together; the counts of a report carry into its exposed-patients rows
# and seed the choice, which runs once by the unit's days. The engine answers
# per part, the whole unit and the exposed-patients rows apart. Departments
# 1–5 stand in 500–999 g, 6–10 in 1000–1499 g, and 11–13 in the rest.
test_that("the exposed-patients denominator counts known days over a blank, as that table reads them", {
  # Department 1's second stay leaves cvc_days blank; get_patient_exposure_days
  # adds none of that stay, so the department holds its first stay's 8 known
  # days and one exposed patient — while the same blank leaves the whole
  # department out of the plain day sums the device tables read, as the blank
  # unit day field test in the cascade file pins.
  x <- make_row_test_ds(1:3,
                        birth_weights = c(700L, 700L, 1200L, 300L),
                        patients_per_department = c(2L, 1L, 1L),
                        end_data_overrides = list(
                          cvc_days = c(8L, NA_integer_, 0L, 0L)))
  den <- neoipcr:::.exposure_by_department(x, "birth_weight")
  part1 <- den[den$part == "500–999 g" &
                 den$enrollment_department_key == 1L, ]
  expect_identical(part1$known_days_cvc, 8L)
  expect_identical(part1$exposed_cvc, 1L)
  # The rest is the whole less the parts: department 3's 300 g stay is its
  # own, and department 1's 8 known days fall wholly to the 500–999 g part,
  # so the rest reads none — every rest department holds no day here.
  rest <- den[den$part == "rest", ]
  expect_identical(rest$known_days_cvc[rest$enrollment_department_key == 3L], 0L)
  expect_identical(rest$known_days_cvc[rest$enrollment_department_key == 1L], 0L)
})

test_that("a part whose departments with days of the unit fall short withholds the unit, its side meeting the rule again", {
  # The 500–999 g days stand in only 2 departments, so the part withholds the
  # unit; its side over the rest's 3 departments meets the rule again, and the
  # 1000–1499 g report, whose 3 departments pass, prints on.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 0L, 0L, 0L,
                                       30L, 20L, 15L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, FALSE))
})

test_that("a blank day leaves its department out of the unit's days, which can withhold the unit", {
  # The 500–999 g days read 30 and 20: department 3's stay with the blank
  # leaves its 15 out of the department's total, as the device tables read
  # them, so the part fails on 2 departments although its exposed patients,
  # read over known days, stand at 3 and pass.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        patients_per_department = c(1L, 1L, 2L, 1L, 1L,
                                                    rep(1L, 8)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, NA_integer_, 15L, 0L, 0L,
                                       30L, 20L, 15L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, FALSE))
})

test_that("the departments with patients exposed alone falling short withholds the unit", {
  # The 1000–1499 g days stand at 20 in each of 3 departments and pass; the
  # same days belong to 5, 1, and 1 exposed patients, so the exposed
  # departments fail the half rule and the report withholds the unit.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                          rep(1200L, 4), rep(300L, 3)),
                        patients_per_department = c(rep(1L, 5), 5L,
                                                    rep(1L, 4), rep(1L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 15L, 0L, 0L,
                                       4L, 4L, 4L, 4L, 4L, 20L, 20L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(decisions$exposure)), c(FALSE, TRUE))
})

test_that("the report that alone has a denominator of the unit withholds alone", {
  # Only the 500–999 g days stand, in 2 departments: the part fails and
  # withholds, and the 1000–1499 g report, which holds no day and no exposed
  # patient, shows no figure of the unit — no withheld row, and no candidate
  # to force.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 0L, 0L, 0L,
                                       rep(0L, 5), rep(0L, 3))))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, FALSE))
})

test_that("the choice takes the further report even where no choice completes the side", {
  # One 500–999 g department holds 300 days and fails; the 1000–1499 g part
  # passes on its own 40-day departments, but the side over the withheld
  # report and it never meets the rule, so the choice takes it by its days
  # anyway and both withhold.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(300L, 0L, 0L, 0L, 0L,
                                       40L, 40L, 40L, 0L, 0L,
                                       0L, 0L, 0L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("a withheld counts report carries into the exposed-patients rows, chosen once by the unit's days", {
  # Both parts meet the unit's own tests, so neither withholds the unit; the
  # 1000–1499 g counts stand withheld, which carries into its exposed-patients
  # rows of the unit — and there that part is the only report not printing
  # them while the 500–999 g report has a denominator, so the choice takes the
  # 500–999 g report by its 65 days and both reports withhold those rows,
  # while both print the unit's other figures.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 15L, 0L, 0L,
                                       20L, 20L, 20L, 0L, 0L,
                                       0L, 0L, 0L)))
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("the ventilatory support's days failing withhold both its answers", {
  # The support's days fail in the 1000–1499 g part on 2 departments, and the
  # side draws in the 500–999 g report by its days. §13.6.2 holds no support
  # rows, so its §13.6 block is the §13.6.1 rates over the unit's own days —
  # the same days the whole test already fails. The rule thus withholds the
  # support in both answers; each is asserted against its own value, as the
  # two are now computed independently and share no structural identity.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          vs_days = c(30L, 20L, 15L, 0L, 0L,
                                      50L, 40L, 0L, 0L, 0L,
                                      0L, 0L, 0L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "vs", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("an unknown unit is refused by name", {
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_error(
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "iv", counts),
    "no unit denominator")
  expect_error(
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "patient_days", counts),
    "no unit denominator")
  # The stay days are the row rule's denominator, not a unit's: `patient`
  # would name the `patient_days` column itself, which the unit guard holds
  # outside the units it decides.
  expect_error(
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "patient", counts),
    "no unit denominator")
})

test_that("a withheld family member draws in the printed member that gives it back", {
  # The support's days are the invasive plus the non-invasive days, so two
  # printed rows of the family give the withheld one back as their sum or
  # difference. In the 1000–1499 g part the non-invasive days stand in only
  # 2 departments and fall, while the days of the support and of the invasive
  # ventilation pass: §13.11.2 withholds, of the further rows that would give
  # it back, the one with the fewest days — the 64 invasive days before the
  # 114 support days, leaving only the support printed.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          inv_days = c(10L, 10L, 5L, 5L, 5L,
                                       8L, 8L, 8L, 20L, 20L, 5L, 5L, 5L),
                          niv_days = c(10L, 8L, 7L, 6L, 5L,
                                       30L, 20L, 0L, 0L, 0L, 5L, 5L, 5L),
                          vs_days = c(20L, 18L, 12L, 11L, 10L,
                                      38L, 28L, 8L, 20L, 20L, 10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(vs$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(inv$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(niv$whole)), c(FALSE, TRUE))
  # The exposure block runs the same family rule: the two rows of the
  # exposed-patients table give the support's block figures back alike.
  expect_equal(unname(as.logical(inv$exposure)), c(FALSE, TRUE))
})

test_that("the category withheld as a whole takes the same further row in every report", {
  # The Watch days meet the rule nowhere, even over every report, so the
  # joint rule withholds the category in both. The Access share prints, so
  # each report's further row comes back from the total it gives: §13.11.2
  # gives the reports of a category withheld in all of them the same further
  # rows — here the Reserve and the not-classified days stand equal over the
  # whole the parts and the rest partition, so the order of the table picks
  # the Reserve, and both reports withhold the Reserve rows. Were each report
  # to take its own fewest days, the 500–999 g report would instead withhold
  # the 9 not-classified days, and the two reports would print different rows.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(6L, 5L, 5L, 2L, 2L, 24L, 12L, 12L, 6L, 6L, 5L, 3L, 3L),
             c(11L, 1L, 1L, 1L, 1L, 11L, 1L, 1L, 1L, 1L, 5L, 1L, 1L),
             c(8L, 7L, 7L, 2L, 2L, 8L, 7L, 7L, 2L, 2L, 5L, 3L, 3L),
             c(4L, 2L, 1L, 1L, 1L, 18L, 10L, 10L, 5L, 5L, 2L, 2L, 2L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  not_classified <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(watch$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(reserve$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(reserve$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(not_classified$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, FALSE))
})

test_that("a withheld counts report carries into the support's rows, chosen once by its days", {
  # The support's days pass in both parts and the rest holds none, so the
  # whole figures print everywhere on their own test; the 1000–1499 g counts
  # stand withheld, which carries into the support's rows over patient-days
  # — and there the rest holds no day, so that part is the only report not
  # printing while the 500–999 g part has a denominator: the choice draws in
  # the 500–999 g report by the support's days, and both withhold those rows,
  # since the overall row less one part gives the other's back.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          vs_days = c(20L, 10L, 10L, 10L, 10L,
                                      20L, 10L, 10L, 10L, 10L, 0L, 0L, 0L)))
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "vs",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("a counts-withheld report withholds every category and the Access share", {
  # The division denominators carry the AWaRe days, which the risk time sums
  # from the substance entries, and the categories answer as units. Their
  # §13.6.1 rows are rates over patient-days and fall with the report's
  # withheld counts: the 1000–1499 g counts stand withheld, which carries
  # into every category row there, and the report withholds the Access row —
  # so it withholds the Access share too, whose count is that row's
  # substance-days, although it prints its patient-days.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 20L, 10L, 10L, 10L, 10L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 15L, 10L, 10L, 10L, 5L, 10L, 10L, 10L),
             c(12L, 8L, 8L, 8L, 6L, 12L, 8L, 8L, 8L, 6L, 10L, 10L, 10L),
             c(14L, 9L, 9L, 9L, 4L, 14L, 9L, 9L, 9L, 4L, 10L, 10L, 10L)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  expect_true(all(paste0(neoipcr:::aware_levels, "_days") %in% names(den)))
  expect_identical(sum(den$a_days[den$part == "500–999 g"]), 60L)
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "a",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(decisions$access_share)), c(FALSE, TRUE))
  watch <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "w",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(watch$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(watch$access_share)), c(FALSE, TRUE))
})

test_that("the withheld categories meeting the rule together stops the further rows", {
  # In the 1000–1499 g part the Watch days stand in only 2 departments and
  # fall; the Access share prints, so the withheld Watch must not come back
  # from the total the share gives: its days alone meet the rule nowhere,
  # and the printed category with the fewest days — the 40 not-classified
  # ones — falls with it. Their days, combined per department, now meet the
  # rule exactly at half, so the Access and the Reserve rows print on without
  # a further row.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 20L, 10L, 10L, 10L, 10L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 26L, 10L, 0L, 0L, 0L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 15L, 10L, 10L, 10L, 5L, 10L, 10L, 10L),
             c(8L, 5L, 5L, 5L, 3L, 12L, 10L, 8L, 5L, 5L, 5L, 5L, 5L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  nc <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "nc", counts)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(nc$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, FALSE))
})

test_that("a category cascade that withholds the Access row withholds the share and stops", {
  # The Watch days again fall in the 1000–1499 g part, and their combined
  # side still meets the rule nowhere. Of the printed categories the Access
  # and Reserve days stand equal at the fewest, so the order of the table
  # takes the Access rows over the patient-days — and with the share gone no
  # total of substance-days gives a withheld category back: the cascade
  # stops there, the other categories keep their rows and their whole
  # figures, and the report withholds the Access share too, whose count is
  # the withheld row's substance-days.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 6L, 6L, 4L, 2L, 2L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 30L, 10L, 0L, 0L, 0L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 6L, 6L, 4L, 2L, 2L, 10L, 10L, 10L),
             c(8L, 5L, 5L, 5L, 3L, 15L, 10L, 5L, 5L, 5L, 5L, 5L, 5L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  nc <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(access$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(nc$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, TRUE))
})

test_that("a department the import's own bounds drop stands in no exposed side", {
  # Department 13's stay ends on the 27th of January, past the bound the
  # dataset's own options serve, and its patient holds 5 known CVC days:
  # the exposed-patients denominators are cut from the same whole the rate
  # denominators are, so the department stands in the rest of neither.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                          rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(rep(0L, 12), 5L)))
  x$metadata$dataset_options$surveillance_end_to <- as.Date("2024-01-26")
  exposed <- neoipcr:::.exposure_by_department(x, "birth_weight")
  rest <- exposed[exposed$part == "rest", ]
  expect_false(13L %in% rest$enrollment_department_key)
  expect_identical(sort(unique(as.integer(rest$enrollment_department_key))),
                   1:12)
})
