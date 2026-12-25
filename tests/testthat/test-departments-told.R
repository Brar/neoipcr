# How many departments a finished reference tells of, and which design effects it
# stores by that (`.departments_told()` and `.settle_network_effects()`,
# API-DESIGN.md §13.1.4 item 4).

# A network of departments of 6 kinds, repeated 1, 2, 4, 8, 16, and 32 times, so
# that a number of departments says which kinds it counts: each kind has its own
# devices, substances, infections, infectious agents, and test results, drawn by
# `seed`, for 5 patients.
make_kinds_network_ds <- function(seed) {
  withr::local_seed(seed)
  n <- 5L
  has <- \(p) stats::runif(1L) < p
  days <- function(p) {
    if (!has(p)) return(rep(0L, n))
    of <- sample(c(0L, 0L, 6L, 12L, 20L), n, TRUE)
    if (any(of > 0L)) of else replace(of, 1L, 7L)
  }
  result <- function(agent, applies, p)
    dplyr::if_else(agent %in% applies & stats::runif(length(agent)) < p,
                   sample(c("yes", "no"), length(agent), TRUE), NA_character_)
  # Staphylococcus aureus, Escherichia coli, Klebsiella pneumoniae, an
  # Enterococcus, Staphylococcus epidermidis, Acinetobacter baumannii, a second
  # Enterococcus, a Micrococcus, and one that the laboratory could not identify.
  agents <- c(934L, 1807L, 390L, 503L, 810L, 1660L, 2345L, 100L, 3561L)
  kind <- function() {
    stays <- tibble::tibble(
      patient_days = 60L + sample(40L, n), cvc_days = days(.6),
      pvc_days = days(.5), inv_days = days(.6), niv_days = days(.5),
      ab_days = days(.7), human_milk_days = days(.5),
      kangaroo_care_days = days(.4), probiotic_days = days(.5)) |>
      dplyr::mutate(vs_days = .data$inv_days + .data$niv_days)
    type <- rep(c("bsi", "hap", "nec"), c(
      has(.8) * sample(6L, 1L), has(.6) * sample(3L, 1L),
      has(.6) * sample(3L, 1L)))
    drawn <- \(values) sample(values, length(type), TRUE)
    forms <- tibble::tibble(
      event_type_key = type, stay = drawn(seq_len(n)), dev_ass = drawn(0:2),
      no_pos_culture = dplyr::if_else(type == "bsi", drawn(1:3) == 1L, NA),
      sec_bsi = dplyr::if_else(type == "bsi", NA, drawn(c("1", "0", NA))))
    # An infection associated with a device stands on a stay with its days.
    device <- list(bsi = c("cvc_days", "pvc_days"),
                   hap = c("niv_days", "inv_days"))
    for (i in which(forms$dev_ass > 0L)) {
      with_days <- which(
        stays[[c(device[[type[[i]]]], "", "")[[forms$dev_ass[[i]]]]]] > 0L)
      if (length(with_days)) forms$stay[[i]] <- with_days[[1L]]
      else forms$dev_ass[[i]] <- 0L
    }
    forms$dev_ass <- dplyr::if_else(
      type == "nec", NA, as.character(forms$dev_ass))
    of_kind <- agents[stats::runif(length(agents)) < .45]
    share <- sample(c(0, .5, 1), 5L, TRUE)
    # Some positive cultures name no infectious agent.
    named <- which((forms$no_pos_culture %in% FALSE & drawn(1:6) > 1L) |
                     forms$sec_bsi %in% "1")
    agent <- sample(c(of_kind, agents[c(1L, 1L)[!length(of_kind)]]),
                    length(named), TRUE)
    findings <- tibble::tibble(
      form = named, pathogen_key = agent,
      secondary_bsi = type[named] != "bsi",
      `3gcr` = result(agent, c(1807L, 390L), share[[1L]]),
      car = result(agent, c(1807L, 390L, 1660L), share[[2L]]),
      cor = result(agent, c(1807L, 390L, 1660L), share[[3L]]),
      mrsa = result(agent, 934L, share[[4L]]),
      vre = result(agent, c(503L, 2345L), share[[5L]]))
    substances <- purrr::map(
      c("J01CA04", "J01MA09", "J01GB03"), \(code) tibble::tibble(
        stay = seq_len(n), substance_code = code, days = days(.55))) |>
      purrr::list_rbind()
    list(stays = stays, forms = forms, findings = findings,
         substances = substances[substances$days > 0L, ])
  }
  departments <- replicate(6L, kind(), simplify = FALSE)[
    rep(1:6, 2L^(0:5))]
  gather <- function(part) purrr::list_rbind(purrr::map(departments, part),
                                             names_to = "department_key")
  forms <- gather("forms")
  first_form <- c(0L, cumsum(purrr::map_int(departments, \(d) nrow(d$forms))))
  of_department <- \(frame) dplyr::mutate(
    frame, stay = .data$stay + (.data$department_key - 1L) * n)
  make_clustered_calc_test_ds(
    dplyr::mutate(gather("stays"), patient_key = dplyr::row_number()),
    forms = of_department(forms),
    findings = gather("findings") |>
      dplyr::mutate(form = .data$form + first_form[.data$department_key]) |>
      dplyr::select(!"department_key"),
    substances = dplyr::select(of_department(gather("substances")),
                               !"department_key"))
}

# The finished reference of the dataset `ds` with, in the place of each design
# effect, the number of departments with an event (`design_effect`), with a unit
# (`design_effect_uneven`), and with a unit without an event
# (`design_effect_rest_uneven`), and nothing settled.
reference_of_numbers <- function(ds) {
  number <- function(y, w, patient, estimation, family, over_days) {
    department <- estimation$department[match(patient, estimation$patient)]
    of <- \(v) as.numeric(length(unique(department[w > 0 & v > 0])))
    tibble::tibble(
      design_effect = of(y), design_effect_uneven = of(w),
      design_effect_rest_uneven = if (family == "binomial") of(w - y)
        else NA_real_)
  }
  local_mocked_bindings(.network_design_effect = number,
                        .settle_network_effects = identity)
  calculate_reference_data(ds, use_cache = FALSE)
}

# Each figure whose effect a reference stores, by row: the true numbers of
# departments with an event, with a unit, and with a unit without an event that
# `reference_of_numbers()` holds, beside those of which the finished reference
# tells.
numbers_told <- function(numbers) {
  figures <- neoipcr:::.network_effect_figures()
  finished <- numbers
  for (slot in unique(figures$slot))
    finished[[slot]] <- finished[[slot]][
      !grepl("design_effect", names(finished[[slot]]))]
  told <- neoipcr:::.departments_told(finished)
  rows <- purrr::pmap(
    figures[figures$slot != "ssi_rate_table", ],
    function(slot, prefix, suffix, ...) {
      row <- neoipcr:::.effect_rows(numbers[[slot]], slot)
      of <- function(of, column) {
        set <- neoipcr:::.effect_set(slot, row, of, prefix, suffix)
        tibble::tibble(
          set = set,
          number = numbers[[slot]][[paste0(prefix, column, suffix)]],
          told = unname(told[set]))
      }
      dplyr::bind_rows(of("events", "design_effect"),
                       of("units", "design_effect_uneven"),
                       of("rest", "design_effect_rest_uneven"))
    }) |>
    purrr::list_rbind()
  list(finished = finished, rows = rows[!is.na(rows$number), ])
}

# Every number of the finished reference that can count departments, by its
# place: each numeric column, and what enters a row's quartiles less what is 0
# there, but for the counts of events, units, and patients, the rates, and their
# limits.
published_numbers <- function(finished) {
  slots <- purrr::keep(unclass(finished), is.data.frame)
  slots <- slots[!names(slots) %in% c(
    "validationSummary", "reconciliationSummary", "withheld",
    "birth_weight_figure", "gestational_age_figure")]
  of_tables <- purrr::imap(slots, function(tbl, slot) {
    row <- do.call(paste, c(lapply(
      tbl[vapply(tbl, \(v) is.character(v) || is.factor(v), NA)],
      as.character), sep = "|"))
    if (length(row) == 0L) row <- as.character(seq_len(nrow(tbl)))
    for (zero in grep("zero_departments", names(tbl), value = TRUE))
      tbl[[paste("not", zero)]] <-
        tbl[[sub("zero_", "entering_", zero)]] - tbl[[zero]]
    columns <- names(tbl)[vapply(tbl, is.numeric, NA)]
    columns <- columns[
      grepl("departments", columns) |
        !grepl(paste0("^(n|total|tested|followup_n|level)(_|$)|_(n|total)$|",
                      "pooled|ci_(lower|upper)|(^|_)q[123](_|$)"), columns)]
    purrr::map(columns, \(column) tibble::tibble(
      place = paste(slot, column, row), value = as.numeric(tbl[[column]]))) |>
      purrr::list_rbind()
  })
  counts <- purrr::keep(unclass(finished), \(slot) is.numeric(slot) &&
                          length(slot) == 1L)
  dplyr::bind_rows(purrr::list_rbind(of_tables), tibble::tibble(
    place = names(counts), value = as.numeric(unlist(counts))))
}

# The sets of at least 5 departments of which the finished references `networks`
# do not tell, although a number of theirs is this set's in each of them.
unnoticed <- function(networks) {
  untold <- purrr::map(networks, \(network) network$rows |>
                         dplyr::filter(.data$number >= 5, .data$told < 5))
  numbers <- purrr::map(networks, \(network)
                        published_numbers(network$finished))
  sets <- purrr::reduce(purrr::map(untold, "set"), intersect)
  purrr::keep(sets, \(set) length(purrr::reduce(
    purrr::map2(untold, numbers, \(rows, places)
                places$place[places$value %in% rows$number[rows$set == set]]),
    intersect)) > 0L)
}

test_that("a finished reference gives the departments of no row away that it is not known to tell of", {
  # These two networks have no number in common by chance.
  numbers <- purrr::map(c(1L, 19L), \(seed)
                        reference_of_numbers(make_kinds_network_ds(seed)))
  networks <- purrr::map(numbers, numbers_told)
  for (network in networks) {
    more <- dplyr::filter(network$rows, .data$told > .data$number)
    expect_identical(more$set, character())
    expect_gt(sum(network$rows$told >= 5 & network$rows$told < 63), 200L)
  }
  expect_identical(unnoticed(networks), character())

  # A table that comes to count the departments of its rows is noticed, under
  # whatever name.
  with_column <- purrr::map2(networks, numbers, function(network, numbers) {
    network$finished$dev_ass_incidence_density_rate_table$affected <-
      numbers$dev_ass_incidence_density_rate_table$design_effect
    network
  })
  expect_match(unnoticed(with_column), "dev_ass_incidence_density_rate_table",
               fixed = TRUE)
})

# What the columns and slots `...` of a reference tell of the set `set`.
told_of <- function(set, ...)
  unname(neoipcr:::.departments_told(list(...))[set])

test_that("the numbers beside a row's quartiles tell how many departments have an event or none", {
  usage <- function(...) tibble::tibble(
    factor = "human_milk", n = 900L, pooled = 40, few_departments = FALSE,
    entering_departments = 20L, zero_departments = 8L, q1 = 0, q2 = 35,
    q3 = 80, quartile_departments = 20L, ...)
  of <- \(of) paste("usage_density_rate_table", of, "human_milk")
  told <- \(set, ...) told_of(of(set), usage_density_rate_table =
                                dplyr::mutate(usage(), ...))
  expect_equal(told("events"), 12)
  # Of 20 rates, the third quartile lies between the 15th and the 16th, the
  # median between the 10th and the 11th.
  expect_equal(told("rest"), 15)
  expect_equal(told("rest", q3 = 100), 10)
  expect_equal(told("rest", q3 = 100, q2 = 100, q1 = 100), 0)
  # An antibiotic's days stand per 1000 patient-days.
  expect_equal(
    told_of("antibiotic_utilization_table rest J01CA04",
            antibiotic_utilization_table = tibble::tibble(
              row_id = "J01CA04", atc5_group = "J01CA", n = 900L, q1 = 0,
              q2 = 120, q3 = 300, entering_departments = 20L,
              zero_departments = 8L, entering_departments_share = NA_integer_,
              zero_departments_share = NA_integer_)), 15)
  # A row without them tells nothing, and one of few departments so little.
  hidden <- \(set, ...) told(
    set, entering_departments = NA, zero_departments = NA, q1 = NA_real_,
    q2 = NA_real_, q3 = NA_real_, ...)
  expect_equal(hidden("events"), 0)
  expect_equal(hidden("units"), 20)
  expect_equal(hidden("units", quartile_departments = 3L), 5)
  expect_equal(hidden("units", quartile_departments = 3L,
                      few_departments = TRUE), 3)
  # A stored effect tells of 5.
  expect_equal(hidden("events", design_effect = 1.4), 5)
  expect_equal(hidden("events", design_effect = NA_real_), 0)
})

test_that("a row tells of the departments of another one as far as their counts reach", {
  density <- function(n_nec, n_surgical)
    tibble::tibble(inf = c("nec", "nec_surgical", "nec_medical"),
                   n = c(n_nec, n_surgical, n_nec - n_surgical),
                   n_agent_unclassified = NA_integer_)
  secondary <- tibble::tibble(
    event_type_key = "nec", n = 3L, followup_n = 10L, total_n = 20L)
  entries <- tibble::tibble(
    table = "secondary_bsi_rate_table", abr = NA_character_, row = "nec",
    n_departments = 9L)
  told <- function(row, n_nec, n_surgical, entries_ = entries)
    told_of(paste("incidence_density_rate_table events", row),
            incidence_density_rate_table = density(n_nec, n_surgical),
            secondary_bsi_rate_table = secondary, table_contributors = entries_)
  # Of the 20 NEC in 9 departments, 1 lies on a stay without patient-days, and 2
  # of the others are surgical.
  expect_equal(told("nec", 20L, 2L), 9)
  expect_equal(told("nec", 19L, 2L), 8)
  expect_equal(told("nec_medical", 19L, 2L), 6)
  expect_equal(told("nec_surgical", 19L, 2L), 0)
  expect_equal(told("nec_medical", 20L, 0L), 9)
  # A number that the reference withholds tells nothing.
  withheld <- dplyr::mutate(entries, n_departments = NA_integer_)
  expect_equal(told("nec", 20L, 2L, withheld), 0)
  # Ten of the 20 are followed up, 3 of these with a secondary BSI.
  of_secondary <- \(of, n_departments) told_of(
    paste("secondary_bsi_rate_table", of, "nec"),
    secondary_bsi_rate_table = secondary,
    table_contributors = dplyr::mutate(entries,
                                       n_departments = !!n_departments))
  expect_equal(of_secondary("units", 16L), 6)
  expect_equal(of_secondary("rest", 16L), 3)
  expect_equal(of_secondary("events", 16L), 0)
})

test_that("a row beside another one tells what this leaves over, but for infections with several infectious agents", {
  detected <- function(agents) tibble::tibble(
    node_id = c(NA, "gram_reaction|positive", "gram_reaction|negative",
                "bacteria"),
    parent_id = NA_character_, n = c(agents, 25L, 16L, 40L), total = 40L,
    entering_departments = c(NA, 18L, 18L, NA),
    zero_departments = c(NA, 1L, 9L, NA))
  told <- \(of, row, agents) told_of(
    paste("infectious_agent_detection_rate_per_agent_table", of, row),
    infectious_agent_detection_rate_per_agent_table = detected(agents))
  # The 16 infections with a Gram-negative infectious agent, in 9 departments,
  # have no Gram-positive one but for the 1 in which 2 were found.
  expect_equal(told("rest", "gram_reaction|positive", 41L), 8)
  expect_equal(told("rest", "gram_reaction|positive", 40L), 9)
  expect_equal(told("rest", "gram_reaction|negative", 40L), 17)
  # The bacteria are no value of the same attribute.
  expect_equal(told("rest", "bacteria", 40L), 0)
})

entry_of <- function(table, row, n_departments, abr = NA_character_)
  tibble::tibble(table = table, abr = abr, row = row,
                 n_departments = n_departments)

test_that("the days of a device or factor tell by the patients exposed and the infections' denominators", {
  factors <- c("cvc", "human_milk", "kangaroo_care")
  told <- told_of(
    paste("usage_density_rate_table events", c(factors, "pvc")),
    usage_density_rate_table = tibble::tibble(factor = c(factors, "pvc"),
                                              n = 100L),
    # Of 20 departments, 8 have no patient exposed; at least 5 have exposed
    # patients; 9 have at least 5 of them.
    patients_exposed_table = tibble::tibble(
      factor = rep(factors, 2L),
      measure = rep(c("patients_exposed", "mean_days"), each = 3L),
      pooled = 4, entering_departments = c(20L, NA, NA, NA, NA, NA),
      zero_departments = c(8L, NA, NA, NA, NA, NA),
      quartile_departments = c(20L, 0L, 0L, 0L, 0L, 9L),
      few_departments = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)),
    dev_ass_incidence_density_rate_table = tibble::tibble(dev = "pvc", n = 3L),
    table_contributors = entry_of("dev_ass_incidence_density_rate_table", "pvc",
                                  7L))
  expect_equal(told, c(12, 5, 9, 7))
})

test_that("the antibiotics and the operations tell by the patients who had them", {
  expect_equal(
    told_of("antibiotic_utilization_table events J01CA04",
            antibiotic_utilization_table = tibble::tibble(
              row_id = "J01CA04", atc5_group = "J01CA", n = 30L,
              entering_departments_share = 20L,
              zero_departments_share = 14L)), 6)
  # Ten departments operate, 7 of 18 on the abdomen, and 3 have procedures for
  # the SSI rate in neurosurgery.
  groups <- c("overall", "abdominal_surgery", "neurosurgery")
  expect_equal(
    told_of(paste("surgery_rate_table events_operations", groups),
            surgery_rate_table = tibble::tibble(
              pro_cat = groups, n_operations = c(40L, 20L, 5L),
              n_patients_operated = c(35L, 16L, 5L),
              entering_departments_share = c(NA, 18L, NA),
              zero_departments_share = c(NA, 11L, NA)),
            n_surgical_departments = 10L,
            table_contributors = entry_of("ssi_rate_table",
                                          "group|neurosurgery", 3L)),
    c(10, 7, 3))
})

test_that("the infections of a type tell of those of a device, tested, and without an infectious agent", {
  density <- tibble::tibble(
    inf = c("bsi", "bsi_clinical"), n = c(14L, 9L), n_agent_unclassified = 0L,
    entering_departments = c(NA, 16L), zero_departments = c(NA, 10L))
  testing <- tibble::tibble(
    inf = c("bsi", "hap"), n = c(3L, 4L), tested = c(14L, 8L),
    total = c(14L, 12L), quartile_departments = c(0L, 6L))
  told <- \(set) told_of(
    set, incidence_density_rate_table = density,
    dev_ass_incidence_density_rate_table = tibble::tibble(dev = "cvc", n = 13L),
    infectious_agent_detection_rate_per_inf_type_table = testing,
    table_contributors = entry_of(
      "infectious_agent_detection_rate_per_inf_type_table", "bsi", 9L))
  # All sepses but 1 of the 14 in 9 departments are associated with a catheter.
  expect_equal(told("dev_ass_incidence_density_rate_table events cvc"), 8)
  # Six departments have at least 5 pneumonias tested.
  expect_equal(told(paste("infectious_agent_detection_rate_per_inf_type_table",
                          "tested_events hap")), 6)
  # Three sepses have an infectious agent, so that at least 6 of the 9
  # departments have one without; 7 have one where 7 have a clinical sepsis.
  expect_equal(told(paste("infectious_agent_detection_rate_per_inf_type_table",
                          "rest bsi")), 6)
  density$zero_departments[[2L]] <- 9L
  expect_equal(told(paste("infectious_agent_detection_rate_per_inf_type_table",
                          "rest bsi")), 7)
})

test_that("a secondary BSI and a resistance found tell of the infections with an infectious agent", {
  # A NEC names an infectious agent only for its secondary BSI.
  expect_equal(
    told_of("infectious_agent_detection_rate_per_agent_table units_nec Total",
            infectious_agent_detection_rate_per_agent_table = tibble::tibble(
              node_id = NA_character_, parent_id = NA_character_, n = 50L,
              total = 45L, n_nec = 10L, total_nec = 9L),
            secondary_bsi_rate_table = tibble::tibble(
              event_type_key = "nec", n = 9L, followup_n = 20L, total_n = 25L,
              entering_departments = 15L, zero_departments = 8L)), 7)
  # The infectious agents resistant to third-generation cephalosporins are those
  # whose tests for carbapenems the conditional row counts.
  tests <- function(set) told_of(
    set,
    abr_infection_rate_table = tibble::tibble(
      abr = "3gcr", node_id = NA_character_, parent_id = NA_character_,
      n = 12L),
    resistance_test_rate_table = tibble::tibble(
      abr = c("3gcr", "car"), cond = c("routine", "if_3gcr"), n = c(3L, 4L),
      total = c(20L, 12L)),
    table_contributors = dplyr::bind_rows(
      entry_of("resistance_test_rate_table", "routine", 14L, "3gcr"),
      entry_of("resistance_test_rate_table", "if_3gcr", 6L, "car")))
  expect_equal(tests("abr_infection_rate_table events 3gcr|Total"), 6)
  expect_equal(tests("resistance_test_rate_table rest 3gcr|routine"), 11)
})

# A network of 8 departments with 20 sepses: 12 associated with a central venous
# catheter, `first` in department 1, `second` in department 2, and 1 each in 4
# others, and 8 without, 5 of them in department 1 and the rest in 2 further
# departments. Department 1 has more than half of all, whose number of
# departments the reference states.
make_uneven_sepses_ds <- function(first, second) {
  department <- c(rep(1:6, c(first, second, 1L, 1L, 1L, 1L)),
                  rep(c(1L, 7L, 8L), c(5L, 1L, 2L)))
  make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:104, department_key = rep(1:8, each = 13L),
                   patient_days = 50L, cvc_days = 20L),
    forms = tibble::tibble(
      event_type_key = "bsi", dev_ass = rep(c("1", "0"), c(12L, 8L)),
      stay = (department - 1L) * 13L +
        stats::ave(department, department, FUN = seq_along)))
}

test_that("an effect of events that lie mostly in 1 department stands where the reference tells of 5", {
  effect <- function(ref, slot, row)
    ref[[slot]]$design_effect[as.character(ref[[slot]][[1L]]) == row]
  density <- "incidence_density_rate_table"
  devices <- "dev_ass_incidence_density_rate_table"
  uneven <- calculate_reference_data(make_uneven_sepses_ds(7L, 1L),
                                     use_cache = FALSE)
  even <- calculate_reference_data(make_uneven_sepses_ds(6L, 2L),
                                   use_cache = FALSE)
  # `table_contributors` states the 8 departments with a sepsis, and with it
  # those of the kind that all 20 are of. Every infant has at most 1 sepsis.
  for (row in c("bsi", "bsi_recognized"))
    expect_equal(c(effect(uneven, density, row), effect(even, density, row)),
                 c(1.1, 1.1), label = row)
  # Nothing states the 6 with one associated with a catheter.
  expect_equal(uneven[[devices]]$n[uneven[[devices]]$dev == "cvc"], 12L)
  expect_identical(effect(uneven, devices, "cvc"), NA_real_)
  expect_equal(effect(even, devices, "cvc"), 1.1)
  for (ref in list(uneven, even))
    expect_false(any(grepl("uneven", unlist(lapply(ref, names)))))
})

# A reference table over 3 devices with an estimated effect, of which the row of
# any ventilatory support counts the infections of the other 2.
unsettled_devices <- function(inv_uneven)
  list(dev_ass_incidence_density_rate_table = tibble::tibble(
    dev = c("vs", "inv", "niv"), n = c(30L, 14L, 16L), pooled = 1,
    few_departments = FALSE, quartile_departments = 0L,
    design_effect = c(1.5, 1.3, 1.2),
    design_effect_uneven = c(TRUE, inv_uneven, TRUE),
    design_effect_rest_uneven = FALSE))

test_that("an effect that stands tells of 5 departments and lets that of a row above it stand", {
  settled <- function(inv_uneven)
    neoipcr:::.settle_network_effects(unsettled_devices(inv_uneven))[[1L]]
  expect_identical(settled(FALSE)$design_effect, c(1.5, 1.3, NA))
  expect_identical(settled(TRUE)$design_effect, rep(NA_real_, 3L))
  expect_identical(
    names(settled(TRUE)),
    setdiff(names(unsettled_devices(TRUE)[[1L]]),
            c("design_effect_uneven", "design_effect_rest_uneven")))
})

test_that("an effect that comes to stand by what is told tells in turn of the units without an event", {
  # The bacteria are found in most departments, and the units without one lie
  # evenly, so that their effect stands. This tells that at least 5 departments
  # have an infection without bacteria, and so without cocci.
  settled <- function(zero_departments)
    neoipcr:::.settle_network_effects(list(
      infectious_agent_detection_rate_per_agent_table = tibble::tibble(
        node_id = c("bacteria", "gram-positive-cocci"),
        parent_id = c(NA, "bacteria"), n = c(26L, 14L), total = 40L,
        entering_departments = c(18L, NA),
        zero_departments = c(zero_departments, NA), design_effect = c(1.2, 1.3),
        design_effect_uneven = c(TRUE, FALSE),
        design_effect_rest_uneven = c(FALSE, TRUE))))[[1L]]$design_effect
  expect_identical(settled(4L), c(1.2, 1.3))
  expect_identical(settled(14L), c(NA_real_, NA_real_))
})

test_that("a share's effect needs the units without an event told too, where 1 department has most of them", {
  settled <- function(total_n, n_departments, rest_uneven)
    neoipcr:::.settle_network_effects(list(
      secondary_bsi_rate_table = tibble::tibble(
        event_type_key = "nec", n = 14L, followup_n = total_n,
        total_n = total_n, design_effect = 1.2, design_effect_uneven = FALSE,
        design_effect_rest_uneven = rest_uneven),
      table_contributors = tibble::tibble(
        table = "secondary_bsi_rate_table", abr = NA_character_, row = "nec",
        n_departments = n_departments)))[[1L]]$design_effect
  expect_identical(settled(40L, 18L, FALSE), 1.2)
  # All 40 are followed up, in 19 departments, and 14 have a secondary BSI: at
  # least 5 departments have 1 without. In 18 departments they can be 4.
  expect_identical(settled(40L, 19L, TRUE), 1.2)
  expect_identical(settled(40L, 18L, TRUE), NA_real_)
})

test_that("what the reference withholds tells nothing", {
  # The last cells that a whole-range reference withholds, in these the row of
  # the sepses among the infections by type. It takes its entry in
  # `table_contributors` along, and no other number tells of the departments with
  # a sepsis.
  local_mocked_bindings(.withhold_usage_row_stays = \(ds, x, edition)
    withhold_cells(ds, "infectious_agent_detection_rate_per_inf_type_table",
                   keys = c(inf = "bsi")))
  effect <- function(calculate, first, second) {
    density <- calculate(make_uneven_sepses_ds(first, second),
                         use_cache = FALSE)$incidence_density_rate_table
    density$design_effect[density$inf == "bsi"]
  }
  expect_identical(effect(calculate_reference_data, 7L, 1L), NA_real_)
  # The dataset without what it withholds, for the audit, tells of them.
  expect_equal(effect(calculate_unwithheld_reference_data, 7L, 1L), 1.1)
})

test_that("the table of surgical site infections alone tells less than the whole reference", {
  # Twelve SSIs in 6 departments, 7 of them in the first, whose number the tables
  # of the infections by type state.
  ds <- make_ssi_min_ds(rep("PAK.FC.AA", 40L), rep(1:6, c(10L, rep(6L, 5L))),
                        ssi_cases = c(1:7, 11L, 17L, 23L, 29L, 35L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  overall <- \(tbl) unname(tbl$design_effect[tbl$row_kind == "overall"])
  expect_equal(overall(ref$ssi_rate_table), 1.1)
  alone <- get_ref_ssi_rate_table(ds)
  expect_identical(overall(alone), NA_real_)
  expect_identical(names(alone), names(ref$ssi_rate_table))
})
